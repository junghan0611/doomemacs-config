;;; agent-server.el --- Minimal Emacs daemon for OpenClaw agent -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Junghan Kim
;; Author: Junghan Kim <junghanacs@gmail.com>

;; This file is NOT part of GNU Emacs.

;;; Commentary:

;; Lightweight Emacs daemon for OpenClaw agent access via emacsclient.
;; Based on denote-export.el — loads only essential packages from Doom's
;; straight build directory. No UI, no themes, no keybindings.
;;
;; Architecture:
;;   [Docker: OpenClaw] → emacsclient (Nix store mount)
;;     → Unix socket /run/emacs/server
;;       → [Host: emacs --daemon=server --load agent-server.el]
;;
;; The agent uses `emacs_eval` (algal/openclaw-emacs-tools) to:
;;   1. Call predefined functions below
;;   2. Define new functions at runtime (self-extending REPL)
;;   3. Stable functions graduate into this file
;;
;; Usage:
;;   # Start daemon
;;   emacs --daemon=server --load ~/repos/gh/doomemacs-config/bin/agent-server.el
;;
;;   # Test from host
;;   emacsclient -s server --eval '(agent-server-status)'
;;
;;   # Test from Docker (with Nix store mount)
;;   /nix/store/.../emacsclient -s /run/emacs/server --eval '(agent-server-status)'
;;
;;   # Stop
;;   emacsclient -s server --eval '(kill-emacs)'

;;; Code:

;;;; Configuration

(defvar agent-server-name "server"
  "Server name for the agent daemon.")

(defvar agent-server-version "0.1.0"
  "Version of agent-server.el.")

(defvar agent-server-enable-socket t
  "When non-nil, start the Emacs server socket for agent-server.")

;; Minimize startup
(defvar agent-server--original-gc-threshold gc-cons-threshold)
(setq gc-cons-threshold most-positive-fixnum)
(setq load-prefer-newer t)

;; Headless — no UI
(setq use-dialog-box nil)
(setq inhibit-startup-screen t)
(setq inhibit-startup-echo-area-message user-login-name)

;; Safe file-local variables only
(setq enable-local-variables :safe)
(setq enable-local-eval nil)
(setq enable-dir-local-variables t)

;; No backup/auto-save files (Doom disables these, but we're not Doom)
(setq make-backup-files nil)
(setq auto-save-default nil)
(setq create-lockfiles nil)

;; org-element 캐시 비활성화 — 멀티 에이전트 환경
;; 인간(Doom)과 다른 에이전트가 같은 org 파일을 동시 접근.
;; persistent 캐시가 있으면 stale 데이터를 읽을 수 있음.
;; agent-server는 항상 디스크에서 최신 상태를 읽어야 한다.
(setq org-element-use-cache nil)
(setq org-element-cache-persistent nil)

(message "[agent-server] Starting v%s ..." agent-server-version)

;;;; Doom Straight Package Loading Infrastructure
;; Reused from denote-export.el — loads packages from Doom's build dir
;; without starting Doom itself.

(defvar doom-user-dir
  (let ((script-dir (file-name-directory (or load-file-name buffer-file-name))))
    (if script-dir
        (expand-file-name ".." script-dir)
      (expand-file-name "~/repos/gh/doomemacs-config"))))

(defvar doom-emacs-dir
  (or (getenv "EMACSDIR")
      (expand-file-name "~/.emacs.d")))

;; NOTE: doom.el, doom-start.el 로드하면 Doom 전체 초기화 실행 →
;; 기존 Doom GUI 서버와 충돌 ("Emacs server already running").
;; load-path만 필요하므로 doom 코어 로드하지 않음.
;; straight build 디렉토리에서 직접 load-path 구성.
(when (file-directory-p doom-emacs-dir)
  (setq user-emacs-directory doom-emacs-dir))

;; Disable package.el — Doom uses straight.el
(setq package-enable-at-startup nil)
(setq package-archives nil)
(fset 'package-initialize #'ignore)

;;;; Native Compilation

(when (featurep 'native-compile)
  (let ((doom-eln-dir (expand-file-name ".local/cache/eln/" doom-emacs-dir)))
    (when (file-directory-p doom-eln-dir)
      (let ((eln-subdirs (directory-files doom-eln-dir t "^[0-9]" t)))
        (dolist (dir eln-subdirs)
          (when (file-directory-p dir)
            (add-to-list 'native-comp-eln-load-path dir))))
      (message "[agent-server] ✓ native-comp eln paths added"))))

;;;; Load Path Setup

(defun agent-server--find-straight-build-dir ()
  "Find the straight build directory (version-agnostic)."
  (let ((base (expand-file-name ".local/straight/" doom-emacs-dir)))
    (when (file-directory-p base)
      (let ((dirs (seq-filter #'file-directory-p
                              (directory-files base t "^build-"))))
        (when dirs
          (car (sort dirs #'file-newer-than-file-p)))))))

(let ((build-dir (agent-server--find-straight-build-dir))
      (repos-dir (expand-file-name ".local/straight/repos/" doom-emacs-dir)))
  ;; Build dir first (has .elc/.eln)
  (when (and build-dir (file-directory-p build-dir))
    (message "[agent-server] Loading from: %s" build-dir)
    (dolist (pkg-dir (directory-files build-dir t "^[^.]" t))
      (when (and (file-directory-p pkg-dir)
                 (not (string-suffix-p ".el" pkg-dir)))
        (add-to-list 'load-path pkg-dir))))
  ;; Repos dir as fallback
  (when (file-directory-p repos-dir)
    (dolist (repo-dir (directory-files repos-dir t "^[^.]" t))
      (when (file-directory-p repo-dir)
        (add-to-list 'load-path repo-dir t)))))

;; Prioritize Doom's org over built-in
(let ((build-dir (agent-server--find-straight-build-dir)))
  (when build-dir
    (let ((org-dir (expand-file-name "org" build-dir)))
      (when (file-directory-p org-dir)
        (push org-dir load-path)))))

;;;; Essential Packages

(message "[agent-server] Loading packages...")

;; Core
(require 'org)
(require 'ox)
(require 'cl-lib)
(require 'seq)
(require 'json)

;; From Doom straight
(or (require 'dash nil t) (message "[agent-server] WARN: dash not found"))
(or (require 'denote nil t) (message "[agent-server] WARN: denote not found"))
(or (require 'citar nil t) (message "[agent-server] WARN: citar not found"))
(or (require 'parsebib nil t) (message "[agent-server] WARN: parsebib not found"))

;; Org-cite
(require 'oc nil t)
(require 'oc-basic nil t)
(require 'oc-csl nil t)

;; Denote extensions
(require 'denote-regexp nil t)
(condition-case nil (require 'denote-sequence) (error nil))  ; signature(==) 파일 지원
(when (featurep 'denote-sequence)
  (setq denote-sequence-scheme 'alphanumeric))  ; 힣 설정과 동일 (1j, 0zt 등)
(condition-case nil (require 'denote-org) (error nil))
(condition-case nil (require 'denote-explore) (error nil))

;; 워크플로우 공유: 인간(Doom)과 동일한 agenda 설정
;;
;; A headless daemon loads no Doom modules, so buffer-local org variables the
;; GUI gets for free must be applied explicitly here.  Without this an agent
;; writing `[[attachment:foo.png]]' or `[[download:foo.png]]' resolves it
;; against the wrong directory — the same class of drift that put broken
;; figures in the garden via the export daemon (see AGENTS.md § Things to
;; Watch).  Guarded by `fboundp' so an older workflow-shared still loads.
(let ((shared (expand-file-name "lisp/workflow-shared.el" doom-user-dir)))
  (when (file-exists-p shared)
    (load shared nil t)
    (when (fboundp 'my/apply-org-download-image-dir)
      (my/apply-org-download-image-dir))
    (when (fboundp 'my/apply-org-attach-id-dir)
      (my/apply-org-attach-id-dir))
    ;; Same Org template as the GUI — the template decides where Denote reads
    ;; a note's signature on rename, so the two must not differ (issue #11).
    (when (fboundp 'my/apply-denote-org-front-matter)
      (my/apply-denote-org-front-matter))
    (message "[agent-server] ✓ workflow-shared loaded")
    ;; Do NOT count `org-agenda-files' here.  In a headless daemon
    ;; `my/org-agenda-files-rebuild' is deferred to `emacs-startup-hook'
    ;; (denote's cache is not ready at load time), so a count taken at this
    ;; point reports the pre-rebuild value and never the real one — measured
    ;; 2026-09-02: 0 on the agent daemon, 1 under Doom (only botlog/agenda/,
    ;; `_aprj' still empty), while the settled value was 19 in both.  A boot
    ;; line that looks like a health number but is always wrong is worse than
    ;; no line, so report it after the rebuild has run.  Depth 90 keeps this
    ;; behind workflow-shared's own startup hook.
    (add-hook 'emacs-startup-hook
              (lambda ()
                (message "[agent-server] ✓ agenda-files: %d (+journals on first agenda call)"
                         (length org-agenda-files)))
              90)))

(message "[agent-server] ✓ Packages loaded (org %s, denote %s)"
         (org-version)
         (if (featurep 'denote) (denote-retrieve-title-or-filename
                                  (expand-file-name "~/org/") nil)
           "N/A"))

;;;; Directory & Bibliography Configuration

;; NOTE 2026-03-01: ~/org → ~/sync/org 심볼릭 링크 환경.
;; Doom은 find-file-visit-truename=t로 buffer-file-name이 실제 경로로 resolve됨.
;; agent-server는 Doom이 아니라 find-file-visit-truename=nil (기본값) →
;; buffer-file-name이 ~/org/... 그대로 → expand-file-name으로 충분.
;;
;; "워크플로우 공유(Workflow Sharing)":
;; 인간(Doom)과 에이전트(agent-server)가 동일한 ~/org를 읽고 쓴다.
;; botlog/는 에이전트 rw — 봇로그 문서, botlog/agenda/ reverse-datetree 기록.
;; 인간의 org-agenda가 botlog/agenda/를 포함하므로,
;; 에이전트 활동이 인간의 agenda 뷰에 자연스럽게 나타난다.
(defvar org-directory (expand-file-name "~/org"))
(setq denote-directory (expand-file-name "~/org/"))

;; INCIDENT 2026-07-01: 헤드리스 `--fg-daemon` 은 대화형 프롬프트에 답할 터미널이
;; 없다. org-agenda-files 에 리네임·삭제된 파일이 남으면 `org-check-agenda-file`
;; 이 "[R]emove from list or [A]bort?" 를 물어 데몬이 **영구 hang** → 이 데몬에
;; 의존하는 geworfen 전 페이지가 500/000. (그날 botlog 논문 파일 제목이
;; `§연구논문`→`§geworfen: 연구논문` 으로 바뀌며 denote 리네임 → org-agenda 가
;; 옛 이름을 stale 로 물고 프롬프트.) 기본값 nil → t 로 바꿔, 없는 파일은
;; 프롬프트 대신 조용히 건너뛴다. 이 hang 클래스를 뿌리째 제거.
(setq org-agenda-skip-unavailable-files t)

;; Load user info (+user-info.el)
(let ((user-info (expand-file-name "+user-info.el" doom-user-dir)))
  (when (file-exists-p user-info)
    (load user-info nil t)
    (message "[agent-server] ✓ User info loaded")))

;; Bibliography
(when (boundp 'config-bibfiles)
  (setq citar-bibliography config-bibfiles)
  (setq org-cite-global-bibliography config-bibfiles)
  (when (fboundp 'citar-refresh)
    (condition-case nil (citar-refresh) (error nil)))
  (message "[agent-server] ✓ Bibliography: %d files" (length config-bibfiles)))

;;;; Denote Silo (multi-directory support)

;; denote-silo-extras for multi-directory notes
(condition-case nil
    (progn
      (require 'denote-silo-extras nil t)
      (message "[agent-server] ✓ denote-silo loaded"))
  (error nil))

;;;; Security: Path Access Control
;; CRITICAL: emacs daemon runs on HOST — Docker ro mounts are bypassed.
;; All file operations must enforce access control here.

(defvar agent-server-read-paths
  '("/home/junghan/org/"
    "/home/junghan/repos/gh/"
    "/home/junghan/repos/work/"
    "/home/junghan/repos/3rd/")
  "Paths the agent can READ from.")

(defvar agent-server-write-paths
  '("/home/junghan/org/botlog/"
    "/home/junghan/repos/gh/self-tracking-data/"
    "/home/junghan/repos/gh/naver-saiculture/")
  "Paths the agent can WRITE to. Must match Docker rw mounts.")

(defvar agent-server-denote-rename-paths
  '("/home/junghan/org/")
  "Paths where denote rename (front-matter → filename sync) is allowed.
Rename only changes filename, not file content. Weaker than write.")

(defvar agent-server-dblock-paths
  '("/home/junghan/org/")
  "Paths where org dblock update is allowed.
Dblock update only modifies #+BEGIN: ~ #+END: regions. Safe for all org files.")

(defun agent-server--path-allowed-p (file mode)
  "Check if FILE access is allowed for MODE (read, write, or rename).
Returns t if allowed, signals error if not.

Dual-attempt symlink/truename handling: both FILE and each whitelist
PREFIX are normalized via `expand-file-name' AND `file-truename', and
the check passes if any input form prefix-matches any whitelist form.
Caller may pass either the symlink path (e.g. /home/junghan/org/...) or
its truename (e.g. /home/junghan/sync/org/...); whitelist defvars may
likewise be registered in either form without breaking access."
  (let* ((expanded (expand-file-name file))
         (truename (file-truename expanded))
         (paths (pcase mode
                  ('read (append agent-server-write-paths
                                 agent-server-denote-rename-paths
                                 agent-server-read-paths))
                  ('write agent-server-write-paths)
                  ('dblock (append agent-server-write-paths
                                   agent-server-dblock-paths))
                  ('rename (append agent-server-write-paths
                                   agent-server-denote-rename-paths))
                  (_ (error "Unknown mode: %s" mode)))))
    (unless (cl-some (lambda (prefix)
                       (let* ((p-exp (expand-file-name prefix))
                              (p-true (file-truename p-exp)))
                         (or (string-prefix-p p-exp expanded)
                             (string-prefix-p p-true expanded)
                             (string-prefix-p p-exp truename)
                             (string-prefix-p p-true truename))))
                     paths)
      (error "ACCESS DENIED: %s (truename: %s) not allowed for %s. Allowed: %S"
             expanded truename mode paths))
    t))

;; Override dangerous built-ins when called from agent context
;; NOTE: These protect against (write-region ... "/etc/passwd") via emacs_eval
(defvar agent-server--original-write-region (symbol-function 'write-region))
(defvar agent-server--write-guard-enabled t
  "When non-nil, write-region checks agent-server-write-paths.")

(defun agent-server--guarded-write-region (start end filename &rest args)
  "Write-region with path guard. Only allows writes to agent-server-write-paths."
  (when agent-server--write-guard-enabled
    (agent-server--path-allowed-p filename 'write))
  (apply agent-server--original-write-region start end filename args))

;; Install guard — uncomment to enforce globally (strict mode)
;; (fset 'write-region #'agent-server--guarded-write-region)
;; NOTE: Global override disabled for now — internal packages (org, denote)
;; also use write-region. Enable per-function guards instead.
;;
;; ⚠️ 활성화 시 주의: agent-denote-add-* 함수들이 save-buffer 호출 →
;; write-region 경유 → write 모드 체크. ~/org/notes/ 등은 write-paths에 없으므로
;; ERROR. 활성화하려면 guarded-write-region에서 denote-append-paths도 허용하거나,
;; agent-denote-add-* 내부에서 write-guard-enabled을 let-bind로 nil 처리해야 함.

;;;; Headless Buffer Safety
;; CRITICAL: 이 데몬에는 터미널이 없다. `yes-or-no-p' / `y-or-n-p' 가 뜨면
;; 영원히 멈춘다(bbot 입장에선 emacsclient 가 hang — issue #9).
;;
;; 노트가 out-of-band 로 수정된 채(에이전트 Write 도구, 실패한 denote rename,
;; 또는 인간 Doom) 그 파일의 버퍼가 데몬에 남아 있으면 두 가지로 터진다:
;;
;;   1. `find-file-noselect' 가 stale 버퍼를 돌려주고, 이어지는
;;      `insert' / `save-buffer' 가 `ask-user-about-supersession-threat'
;;      ("file changed on disk; really edit?")를 띄움 → hang.
;;   2. 프롬프트가 없더라도 stale 내용에 append 후 저장하면 디스크 변경을 덮어씀.
;;
;; 해결: 항상 디스크에서 새로 연다(`agent-server--find-file-fresh'). 그리고
;; 최후의 가드로, supersession 프롬프트를 signal 로 바꿔 빠져나간 케이스가
;; hang 대신 진단 문자열을 반환하게 한다.

(defun agent-server--discard-visiting-buffer (file)
  "FILE 을 visiting 하는 버퍼를 죽여 다음 open 이 현재 디스크 상태를 읽게 한다.
저장 안 된 편집은 버린다(에이전트 작업에선 디스크가 SSOT). modified/kill
프롬프트도 함께 눌러 헤드리스 데몬이 막히지 않게 한다.  `find-buffer-visiting'
은 truename 으로 매칭하므로 ~/org ↔ ~/sync/org 심볼릭도 처리된다."
  (when-let* ((buf (find-buffer-visiting file)))
    (with-current-buffer buf
      (set-buffer-modified-p nil))
    (let ((kill-buffer-query-functions nil))
      (kill-buffer buf))))

(defun agent-server--find-file-fresh (file)
  "`find-file-noselect' 와 같되 FILE 을 항상 현재 디스크에서 새로 읽는다.
근거는 `agent-server--discard-visiting-buffer' 참고 (issue #9)."
  (agent-server--discard-visiting-buffer file)
  (find-file-noselect file))

;; 최후 가드: supersession 프롬프트에서 막히지 말고 signal 하여, 감싸는
;; `condition-case' 가 "ERROR: ..." 문자열을 에이전트에게 돌려주게 한다.
(advice-add 'ask-user-about-supersession-threat :override
            (lambda (filename)
              (signal 'file-supersession
                      (list "stale agent buffer 위에서 디스크가 변경됨 — 다시 열고 재시도"
                            filename))))

;;;; Agent Functions
;; These are the stable API that the agent calls via emacs_eval.
;; New functions can be defined at runtime via emacs_eval — when stable,
;; they graduate into this section.

(defun agent-server-status ()
  "Return server status as a plist string."
  (format "(:version %S :server %S :org-version %S :denote-dir %S :packages (%s) :uptime %S)"
          agent-server-version
          agent-server-name
          (org-version)
          denote-directory
          (mapconcat #'symbol-name
                     (seq-filter (lambda (f) (featurep f))
                                 '(org denote citar oc oc-csl denote-sequence denote-org denote-explore))
                     " ")
          (emacs-uptime)))

(defun agent-org-read-file (file)
  "Read org FILE and return its contents as string.
FILE should be an absolute path."
  (agent-server--path-allowed-p file 'read)
  (if (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (buffer-string))
    (format "ERROR: File not found: %s" file)))

(defun agent-org-get-headings (file &optional max-level)
  "Return headings from org FILE as a list of (LEVEL TITLE) pairs.
MAX-LEVEL limits depth (default: all levels)."
  (agent-server--path-allowed-p file 'read)
  (when (file-exists-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (org-mode)
      (let (headings)
        (org-element-map (org-element-parse-buffer 'headline) 'headline
          (lambda (hl)
            (let ((level (org-element-property :level hl))
                  (title (org-element-property :raw-value hl)))
              (when (or (null max-level) (<= level max-level))
                (push (list level title) headings)))))
        (nreverse headings)))))

(defun agent-org-get-properties (file)
  "Return file-level properties (#+KEY: VALUE) from org FILE as alist."
  (agent-server--path-allowed-p file 'read)
  (when (file-exists-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (org-mode)
      (let (props)
        (dolist (key '("TITLE" "DATE" "FILETAGS" "IDENTIFIER" "REFERENCE"))
          (let ((val (org-with-point-at (point-min)
                       (when (re-search-forward
                              (format "^#\\+%s:\\s-+\\(.+\\)$" key) nil t)
                         (match-string-no-properties 1)))))
            (when val
              (push (cons key val) props))))
        (nreverse props)))))

;;;; Rename signature verdict (issue #11)
;; `denote-rename-file-using-front-matter' takes the signature from the front
;; matter when the file type's template declares `#+signature:' (an absent line
;; counts as ""), and from the file name otherwise.  So the same note keeps or
;; loses `==SIG' depending only on the template in effect, and the identifier
;; survives either way — a post-rename ID check cannot see the loss.  Every
;; rename path asks this verdict first, before any byte is written.

(defun agent-server--signature-verdict (declared fn-sig fm-sig)
  "Decide whether a front-matter rename may proceed, given its signature inputs.
DECLARED is t when the template declares a signature line, nil when it does
not, and `unknown' when that could not be determined.  FN-SIG is the file
name's signature and FM-SIG the front matter's value; nil and \"\" both mean
absent.  Return a cons (ACTION . NOTE): ACTION is `proceed' or `refuse', NOTE
a string for the caller's report, or nil when there is nothing to say."
  (let ((fn (if (and fn-sig (not (string-empty-p fn-sig))) fn-sig nil))
        (fm (if (and fm-sig (not (string-empty-p fm-sig))) fm-sig nil)))
    (cond
     ((null fn) '(proceed . nil))
     ((eq declared 'unknown)
      (cons 'refuse
            (format "signature mode undeterminable; refusing to rename signed file (==%s)"
                    fn)))
     ;; File-name mode: Denote keeps FN; a front-matter value is not read.
     ((null declared)
      (cons 'proceed
            (when (and fm (not (equal fm fn)))
              (format "WARN: #+signature ignored in file-name mode (fm=%s, kept ==%s)"
                      fm fn))))
     ;; Declared mode: Denote would take the front matter value.
     ((null fm)
      (cons 'refuse
            (format "signature would be dropped (==%s): template declares #+signature but the note has none"
                    fn)))
     ((equal fm fn) '(proceed . nil))
     ;; Denote would rename to FM's value.  An agent rename is driven by a
     ;; title/tag edit, never by a signature decision, so it must not apply
     ;; one silently; a human renaming from the GUI still gets Denote's rule.
     (t (cons 'refuse
              (format "signature conflict: front matter %s vs file name ==%s; not changing it implicitly"
                      fm fn))))))

(defun agent-server--rename-signature-verdict (file)
  "Return `agent-server--signature-verdict' for renaming FILE by its front matter.
Reads the inputs the way `denote-rename-file-using-front-matter' does.  If
Denote's internal template helpers are missing, the mode is `unknown', which
fails closed for signed files only."
  (let* ((type (denote-filetype-heuristics file))
         (declared
          (if (and (fboundp 'denote--front-matter)
                   (fboundp 'denote--get-front-matter-components-order))
              (and (memq 'signature
                         (denote--get-front-matter-components-order
                          (denote--front-matter type) type))
                   t)
            'unknown))
         (fn-sig (denote-retrieve-filename-signature file))
         ;; Read even in file-name mode: Denote ignores it there, and the
         ;; verdict reports a conflicting value instead of hiding it.
         (fm-sig (denote-retrieve-front-matter-signature-value file type)))
    (agent-server--signature-verdict
     declared fn-sig
     (and fm-sig (denote-sluggify-signature fm-sig)))))

(defun agent-denote-rename-by-front-matter (file)
  "FILE의 front-matter(#+title, #+filetags 등)를 읽어 파일명을 자동 변경.
`denote-rename-confirmations'를 nil로 바인딩하여 y-or-n-p 프롬프트 없이 실행.
에이전트가 headless 환경에서 안전하게 호출할 수 있다.

Rename 후 검증: front-matter의 #+title, #+filetags 와 파일명이 일치하는지 확인.
불일치 시 결과에 WARN 포함."
  (agent-server--path-allowed-p file 'rename)
  (if (not (file-exists-p file))
      (format "ERROR: File not found: %s" file)
    ;; 디스크에서 새로 읽기: stale 버퍼를 버려 denote 내부 save 가
    ;; hang 유발 supersession 프롬프트를 띄우지 못하게 한다. (issue #9)
    (agent-server--discard-visiting-buffer file)
    (let ((verdict (agent-server--rename-signature-verdict file))
          (denote-rename-confirmations nil)
          (denote-save-buffers t)
          (denote-kill-buffers 'on-rename)
          ;; `denote-rename-file-and-buffer' → `vc-rename-file' 는 현재
          ;; `default-directory' 를 cwd 로 `git mv' 를 돌리고 인자를
          ;; `file-relative-name' 로 만든다.  이 데몬에선 그 cwd 가
          ;; emacsclient 가 eval 한 자리 — ~/org repo 밖 — 라서 git 이
          ;; `../org/botlog/…' 상대경로 + .git 없는 cwd 를 받아 "status 128"
          ;; 으로 죽었다.  cwd 를 repo 안으로 고정한다. (issue #9)
          (default-directory (file-name-directory (expand-file-name file))))
      (if (eq (car verdict) 'refuse)
          (format "SKIP: %s — %s; file unchanged"
                  (file-name-nondirectory file) (cdr verdict))
      (condition-case err
          (let* ((id (denote-retrieve-filename-identifier file))
                 ;; `denote-rename-file-using-front-matter' returns the value of
                 ;; its final `denote-update-dired-buffers' (nil in a headless
                 ;; daemon), NOT the new path — trusting it reported "old → old"
                 ;; while the on-disk rename actually succeeded.  Re-resolve by ID
                 ;; from disk instead; `denote-get-path-by-id' globs fresh with no
                 ;; cache, and the identifier is invariant across rename. (issue #3)
                 (_ (denote-rename-file-using-front-matter file))
                 (result-file (or (and id (denote-get-path-by-id id)) file))
                 (result-name (file-name-nondirectory result-file))
                 ;; Post-rename verification
                 (warnings nil))
            ;; Check #+title matches filename title part
            (when (file-exists-p result-file)
              (with-temp-buffer
                (insert-file-contents result-file nil 0 4096)
                (goto-char (point-min))
                ;; Verify #+identifier matches filename ID
                (when (re-search-forward "^#\\+identifier:\\s-+\\([0-9T]+\\)" nil t)
                  (let ((fm-id (match-string 1))
                        (fn-id (denote-retrieve-filename-identifier result-file)))
                    (unless (equal fm-id fn-id)
                      (push (format "identifier mismatch: fm=%s fn=%s" fm-id fn-id)
                            warnings))))))
            (when (cdr verdict)
              (push (cdr verdict) warnings))
            (if warnings
                (format "OK(WARN): %s → %s | %s"
                        (file-name-nondirectory file) result-name
                        (string-join warnings "; "))
              (format "OK: %s → %s"
                      (file-name-nondirectory file) result-name)))
        (user-error (format "SKIP: %s — %s"
                            (file-name-nondirectory file)
                            (error-message-string err)))
        (error (format "ERROR: %s — %s"
                       (file-name-nondirectory file)
                       (error-message-string err))))))))

;;;; Set signature (issue #11)
;; The headless way to add, change or remove a note's signature.  It goes
;; through Denote's own `denote-rename-file' with `keep-current' for every
;; other component, so the file name and — when the template declares it —
;; the `#+signature:' line move together, exactly as Prot's command does.

(defun agent-server--header-signature-count (file)
  "Number of `#+signature:' lines in the leading `#+KEY:' header of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    ;; Some notes open with a file-level property drawer (gptel state).
    (when (and (looking-at ":PROPERTIES:[ \t]*$")
               (re-search-forward "^:END:[ \t]*$" nil t))
      (forward-line 1))
    (let ((n 0))
      (while (and (not (eobp)) (looking-at "#\\+[[:alnum:]_-]+:"))
        (when (looking-at "#\\+signature\\s-*:") (cl-incf n))
        (forward-line 1))
      n)))

(defun agent-server--strip-signature-lines (text)
  "TEXT without its `#+signature:' lines."
  (replace-regexp-in-string "^#\\+signature\\s-*:.*\n" "" text))

(defun agent-server--signature-change-problems (old-file new-file want)
  "Why renaming OLD-FILE to NEW-FILE is more than a signature change to WANT.
Compare identifier, title and keywords of the two file names, the new file
name's signature, and the contents with every `#+signature:' line removed.
OLD-FILE must still hold the original bytes (a copy is fine).  Return a list
of problem strings; nil means only the signature moved."
  (let ((text (lambda (f) (with-temp-buffer (insert-file-contents f) (buffer-string)))))
    (delq nil
          (list
           (unless (equal (denote-retrieve-filename-identifier old-file)
                          (denote-retrieve-filename-identifier new-file))
             "identifier")
           (unless (equal (denote-retrieve-filename-title old-file)
                          (denote-retrieve-filename-title new-file))
             "file-name title")
           (unless (equal (denote-retrieve-filename-keywords old-file)
                          (denote-retrieve-filename-keywords new-file))
             "file-name keywords")
           (unless (equal (or (denote-retrieve-filename-signature new-file) "") want)
             (format "file-name signature (got ==%s)"
                     (or (denote-retrieve-filename-signature new-file) "")))
           (unless (equal (agent-server--strip-signature-lines (funcall text old-file))
                          (agent-server--strip-signature-lines (funcall text new-file)))
             "contents beyond the #+signature: line")))))

(defun agent-denote-set-signature (id signature)
  "Set the Denote signature of note ID to SIGNATURE; \"\" removes it.
Goes through Denote's `denote-rename-file' with `keep-current' for the other
components, so the file name and the `#+signature:' line move together.

That call can also re-derive title, keywords and date from the front matter
and rewrite them.  So it is first replayed on a copy: when the replay would
change anything besides the signature (file-name title/keywords/identifier,
or any byte outside `#+signature:' lines), the request is refused and the
note is left untouched.

Refusals, all with no change written (\"SKIP: … no changes written\"): a
buffer visiting the note has unsaved edits; the template's signature mode
cannot be determined; the header carries several `#+signature:' lines; the
replay shows side effects.  SIGNATURE not being a string signals an error.

After the real call the same checks run again, plus front matter agreement
when the template declares a signature.  A failure there is reported as
\"ERROR(changed): …\" — the note HAS been modified and needs a look."
  (unless (stringp signature)
    (error "Signature must be a string (\"\" removes it): %S" signature))
  (let ((file (denote-get-path-by-id id)))
    (if (not file)
        (format "ERROR: No denote file for ID %s" id)
      (agent-server--path-allowed-p file 'rename)
      (let* ((type (denote-filetype-heuristics file))
             (declared
              (if (and (fboundp 'denote--front-matter)
                       (fboundp 'denote--get-front-matter-components-order))
                  (and (memq 'signature
                             (denote--get-front-matter-components-order
                              (denote--front-matter type) type))
                       t)
                'unknown))
             (want (denote-sluggify-signature signature))
             (skip (lambda (why)
                     (format "SKIP: %s — %s; no changes written" id why))))
        (cond
         ((let ((buf (find-buffer-visiting file)))
            (and buf (buffer-modified-p buf)))
          (funcall skip "a buffer has unsaved edits to this note"))
         ((eq declared 'unknown)
          (funcall skip "cannot determine whether the template declares #+signature"))
         ((> (agent-server--header-signature-count file) 1)
          (funcall skip "several #+signature: lines in the header"))
         (t
          (let ((denote-rename-confirmations nil)
                (denote-save-buffers t)
                (denote-kill-buffers 'on-rename)
                (enable-local-variables nil)
                (old-sig (or (denote-retrieve-filename-signature file) ""))
                (problems nil))
            ;; Preflight on a copy.
            (let* ((dir (file-name-as-directory (make-temp-file "agent-sig-" t)))
                   (copy (expand-file-name (file-name-nondirectory file) dir))
                   (orig (expand-file-name "orig" dir)))
              (unwind-protect
                  (condition-case err
                      (let ((denote-directory dir)
                            (denote-file-has-backlinks-function #'ignore)
                            (default-directory dir))
                        (copy-file file copy)
                        (make-directory orig)
                        (copy-file file (expand-file-name (file-name-nondirectory file) orig))
                        (let ((out (denote-rename-file copy 'keep-current 'keep-current
                                                       signature 'keep-current 'keep-current)))
                          (setq problems
                                (agent-server--signature-change-problems
                                 (expand-file-name (file-name-nondirectory file) orig)
                                 out want))))
                    (error (setq problems
                                 (list (format "replay failed: %s"
                                               (error-message-string err))))))
                (delete-directory dir t)))
            (if problems
                (funcall skip (format "the rename would also change %s"
                                      (string-join problems ", ")))
              (agent-server--discard-visiting-buffer file)
              (let* ((backup-dir (make-temp-file "agent-sig-orig-" t))
                     (backup (expand-file-name (file-name-nondirectory file) backup-dir)))
                (unwind-protect
                    (condition-case err
                        (let* ((default-directory (file-name-directory (expand-file-name file)))
                               (_ (copy-file file backup t))
                               (new-file (denote-rename-file file 'keep-current 'keep-current
                                                             signature 'keep-current 'keep-current))
                               (fm-sig (or (denote-retrieve-front-matter-signature-value
                                            new-file type)
                                           ""))
                               (post (append
                                      (agent-server--signature-change-problems
                                       backup new-file want)
                                      (when (and declared (not (equal fm-sig want)))
                                        (list (format "front matter has %S" fm-sig))))))
                          (format "%s: %s → %s (signature %S → %S)%s"
                                  (if post "ERROR(changed)" "OK")
                                  (file-name-nondirectory file)
                                  (file-name-nondirectory new-file)
                                  old-sig want
                                  (if post (concat " | " (string-join post "; ")) "")))
                      (error (format "ERROR(changed?): %s — %s; check the note"
                                     id (error-message-string err))))
                  (delete-directory backup-dir t)))))))))))

(defun agent-denote-rename-bulk (directory)
  "DIRECTORY 내 모든 denote 파일의 front-matter 기반 일괄 rename.
결과를 (renamed skipped errors) 카운트로 반환."
  (agent-server--path-allowed-p directory 'rename)
  (let ((files (directory-files-recursively directory "\\.org$"))
        (renamed 0) (skipped 0) (errors 0)
        (denote-rename-confirmations nil)
        (denote-save-buffers t)
        (denote-kill-buffers 'on-rename)
        ;; git cwd 를 repo 안으로 고정 — `vc-rename-file' → `git mv' 가 repo 를
        ;; 찾게 한다 (`agent-denote-rename-by-front-matter' 주석 참고). (issue #9)
        (default-directory (file-name-as-directory (expand-file-name directory))))
    (dolist (file files)
      (when (denote-file-has-identifier-p file)
        ;; Same signature contract as the single-file rename: skip only when
        ;; the rename would drop `==SIG'.  This replaces an older rule that
        ;; skipped every signed file lacking `#+signature:' — correct in
        ;; file-name mode, too, which left those files never renamed. (issue #11)
        (if (eq (car (agent-server--rename-signature-verdict file)) 'refuse)
            (cl-incf skipped)
          (condition-case nil
              (progn
                (agent-server--discard-visiting-buffer file)
                (denote-rename-file-using-front-matter file)
                (cl-incf renamed))
            (user-error (cl-incf skipped))
            (error (cl-incf errors))))))
    (format "Done: %d renamed, %d skipped, %d errors (total: %d files)"
            renamed skipped errors (length files))))

(defun agent-denote-search (query &optional type)
  "Search Denote notes by QUERY.
TYPE can be 'title, 'tag, or 'fulltext (default: 'title).
Returns list of (ID TITLE TAGS FILE)."
  (let ((files (denote-directory-files))
        (type (or type 'title))
        results)
    (dolist (file files)
      (let* ((id (denote-retrieve-filename-identifier file))
             (title (or (denote-retrieve-title-value file
                          (denote-filetype-heuristics file))
                        ""))
             (tags (denote-extract-keywords-from-path file))
             (match
              (pcase type
                ('title (string-match-p (regexp-quote query) title))
                ('tag (member query tags))
                ('fulltext
                 (when (file-exists-p file)
                   (with-temp-buffer
                     (insert-file-contents file nil 0 50000) ; first 50KB
                     (goto-char (point-min))
                     (search-forward query nil t)))))))
        (when match
          (push (list id title tags file) results))))
    (nreverse results)))

(defun agent-citar-lookup (query &optional max-results)
  "Search bibliography for QUERY. Returns up to MAX-RESULTS (default 10)."
  (if (not (featurep 'citar))
      "ERROR: citar not loaded"
    (let ((max-results (or max-results 10))
          (entries (citar--format-candidates))
          results)
      (maphash (lambda (key value)
                 (when (and (< (length results) max-results)
                            (string-match-p (regexp-quote query) key))
                   (push key results)))
               entries)
      (nreverse results))))

(defun agent-server--update-dblocks ()
  "Update dynamic blocks in the current buffer; return nil or a diagnostic."
  (let ((failed (make-symbol "dblock-failed")))
    (condition-case err
        (catch failed
          ;; Org's traversal logs ordinary callback errors and keeps going.
          ;; Catch at the callback boundary and exit before Org can swallow it.
          (org-map-dblocks
           (lambda ()
             (let ((line (line-number-at-pos nil t)))
               (condition-case err
                   (org-update-dblock)
                 (error (throw failed (format "line %d: %s"
                                              line (error-message-string err))))))))
          nil)
      (error (error-message-string err)))))

(defun agent-org-dblock-update (file)
  "Update all dynamic blocks in Org FILE.
If any update fails, return ERROR without saving FILE.  A writer that
successfully produces an empty block is not an error."
  (agent-server--path-allowed-p file 'dblock)
  (if (not (file-exists-p file))
      (format "ERROR: File not found: %s" file)
    (let ((buf (agent-server--find-file-fresh file)))
      (unwind-protect
          (with-current-buffer buf
            (unless (derived-mode-p 'org-mode) (org-mode))
            (save-excursion
              (goto-char (point-min))
              (if (re-search-forward "^#\\+BEGIN:" nil t)
                  (progn
                    (if-let* ((failure (agent-server--update-dblocks)))
                        (format "ERROR: Dynamic block update failed in %s — %s"
                                (file-name-nondirectory file) failure)
                      (save-buffer)
                      (format "OK: Updated dblocks in %s" (file-name-nondirectory file))))
                (format "SKIP: No dblocks in %s" (file-name-nondirectory file)))))
        (when (buffer-live-p buf)
          ;; This visit belongs to the RPC.  Discard unsaved partial output
          ;; without a kill query, including when an update was interrupted.
          (with-current-buffer buf (set-buffer-modified-p nil))
          (let ((kill-buffer-query-functions nil))
            (kill-buffer buf)))))))

(defun agent-being-data (&optional as-json)
  "Return current user 'being data' as a plist (or JSON with AS-JSON non-nil).
Delegates to `workflow-shared-being-data'; data is computed once at server
startup via `workflow-shared-compute-being-data' and then cached.

Example return value:
  (:notes 3328 :journal-days 1477 :garden 2178 :bib 671
   :notes-formatted \"3,328\" :journal-days-formatted \"1,477\"
   :garden-formatted \"2,178\" :bib-formatted \"671\"
   :computed-at \"2026-03-26 Thu 10:00\")

Usage:
  emacsclient -s server --eval '(agent-being-data)'
  emacsclient -s server --eval '(agent-being-data t)'  ; JSON"
  (if (fboundp 'workflow-shared-being-data)
      (workflow-shared-being-data as-json)
    (message "[agent-server] WARNING: workflow-shared not loaded")
    nil))

;;;; Org Agenda API

(defun agent-org-agenda--ensure-journal ()
  "현재 주 + 이전 2주 journal 파일을 org-agenda-files에 추가.
geworfen이 ±14일 지원하므로 3주치 필요 (현재 주 + 이전 2주).
org-journal 미로드 환경에서 직접 경로 계산.
~/org → ~/sync/org 심볼릭 링크 환경에서 중복 등록 방지."
  (let* ((now (current-time))
         (dow (string-to-number (format-time-string "%u" now)))) ; 1=Mon..7=Sun
    ;; 0, 7, 14일 전의 월요일 기준 journal 파일 등록
    (dolist (days-back '(0 7 14))
      (let* ((past (time-subtract now (days-to-time days-back)))
             (past-dow (string-to-number (format-time-string "%u" past)))
             (monday (time-subtract past (days-to-time (1- past-dow))))
             (week-file (format-time-string
                         "%Y%m%dT000000--%Y-%m-%d__journal_week%W.org" monday))
             (journal-path (expand-file-name
                            (concat "journal/" week-file) org-directory))
             (journal-true (file-truename journal-path))
             (already (cl-some (lambda (f) (string= (file-truename f) journal-true))
                               org-agenda-files)))
        (when (and (file-exists-p journal-path) (not already))
          (add-to-list 'org-agenda-files journal-path t)
          (message "[agent-server] journal added: %s"
                   (file-name-nondirectory journal-path)))))))

(defun agent-org-agenda--refresh-buffers ()
  "Agenda 파일 버퍼를 디스크에서 갱신. 외부 변경 반영.
버퍼가 없으면 열어서 최신 상태로 로드 (첫 호출 시 필요).
디렉토리 항목은 내부 .org 파일로 확장.
~/org → ~/sync/org symlink 환경: file-truename으로 버퍼 탐색.

revert-buffer는 buffer-local 변수(특히 `org-category')를 다시 채워주지
않는다. 매주 새 journal 파일에서 #+CATEGORY 가 인식되지 않아 agenda
prefix가 파일명으로 깨지던 사고(2026-04-27)를 막기 위해, revert 또는
첫 visit 직후 `org-set-regexps-and-options'를 명시 호출한다."
  (let ((files (cl-mapcan
                (lambda (entry)
                  (if (file-directory-p entry)
                      (directory-files entry t "\\.org$")
                    (list entry)))
                org-agenda-files)))
    (dolist (file files)
      (when (and (file-exists-p file)
                 (not (file-directory-p file)))
        (let* ((true-path (file-truename file))
               (buf (or (get-file-buffer file)
                        (get-file-buffer true-path))))
          (if buf
              (with-current-buffer buf
                (when (not (buffer-modified-p))
                  (revert-buffer t t t)
                  (org-set-regexps-and-options)))
            (with-current-buffer (find-file-noselect true-path)
              (org-set-regexps-and-options))))))))

(defun agent-org-agenda--agenda-files-expanded ()
  "Return `org-agenda-files' with directory entries expanded to .org files."
  (cl-mapcan (lambda (entry)
               (if (file-directory-p entry)
                   (directory-files entry t "\\.org$")
                 (list entry)))
             org-agenda-files))

(defun agent-org-agenda--skip-dont ()
  "Skip entries in DONT state.
DONT은 done-keyword지만 SCHEDULED가 붙으면 어젠다에 계속 노출된다.
agent용 어젠다에서만 가린다 — 인간 doom 어젠다는 영향 없음."
  (when (string= (org-get-todo-state) "DONT")
    (or (outline-next-heading) (point-max))))

(defun agent-org-agenda--normalize-timestamp (timestamp)
  "Normalize TIMESTAMP for compact plain-text output."
  (when timestamp
    (string-trim
     (replace-regexp-in-string
      "\\(<[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\) [A-Za-z]\\{3\\}\\(?: [0-9]\\{2\\}:[0-9]\\{2\\}\\)?\\(>\\)"
      "\\1\\2"
      timestamp))))

(defun agent-org-agenda--timestamp-at-point ()
  "Return SCHEDULED/DEADLINE/first active timestamp for current entry."
  (save-excursion
    (let ((end (save-excursion (org-end-of-subtree t t)))
          found)
      (when (re-search-forward
             "^[ 	]*\\(?:SCHEDULED:\\|DEADLINE:\\)[ 	]*\\(<[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}[^>\\n]*>\\(?:--<[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}[^>\\n]*>\\)?\\)"
             end t)
        (setq found (match-string-no-properties 1)))
      (or found
          (progn
            (goto-char (line-end-position))
            (when (re-search-forward
                   "\\(<[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}[^>\\n]*>\\(?:--<[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}[^>\\n]*>\\)?\\)"
                   end t)
              (match-string-no-properties 1)))))))

(defun agent-org-agenda--project-at-point ()
  "Return ancestor level-2 project heading name at point, or nil.
A project heading is a level-2 heading tagged with GH/WORK/3RD."
  (save-excursion
    (let ((project nil)
          (project-tags '("GH" "WORK" "3RD")))
      (while (and (not project) (org-up-heading-safe))
        (when (and (= (org-outline-level) 2)
                   (seq-some (lambda (tag)
                               (member tag (org-get-tags nil t)))
                             project-tags))
          (setq project (org-get-heading t t t t))))
      project)))

(defun agent-org-agenda--todo-item-at-point ()
  "Return plist describing current TODO entry, or nil if it is done."
  (let ((todo (org-get-todo-state)))
    (when (and todo (not (member todo org-done-keywords)))
      (list :todo todo
            :title (org-get-heading t t t t)
            :priority (or (org-entry-get nil "PRIORITY")
                          (char-to-string org-default-priority))
            :timestamp (agent-org-agenda--normalize-timestamp
                        (agent-org-agenda--timestamp-at-point))
            :tags (org-get-tags nil t)
            :project (agent-org-agenda--project-at-point)))))

(defun agent-org-agenda--collect-todos (&optional project priority)
  "Collect open TODO entries from `org-agenda-files'."
  (let ((files (agent-org-agenda--agenda-files-expanded))
        (wanted-project (and project (downcase project)))
        (wanted-priority (and priority (upcase priority)))
        items)
    (dolist (file files)
      (when (and (file-exists-p file) (not (file-directory-p file)))
        (let* ((true-path (file-truename file))
               (existing-buf (or (get-file-buffer file)
                                 (get-file-buffer true-path)))
               (buf (or existing-buf (find-file-noselect true-path))))
          (unwind-protect
              (with-current-buffer buf
                (org-with-wide-buffer
                 (goto-char (point-min))
                 (org-map-entries
                  (lambda ()
                    (when-let* ((item (agent-org-agenda--todo-item-at-point))
                                (item-project (plist-get item :project))
                                (item-priority (plist-get item :priority)))
                      (when (and (or (null wanted-project)
                                     (and item-project
                                          (string= (downcase item-project)
                                                   wanted-project)))
                                 (or (null wanted-priority)
                                     (string= (upcase item-priority)
                                              wanted-priority)))
                        (push item items))))
                  nil 'file)))
            (unless existing-buf
              (when (buffer-live-p buf)
                (kill-buffer buf)))))))
    items))

(defun agent-org-agenda--priority-rank (priority)
  "Return numeric sort rank for PRIORITY string."
  (cond ((string= priority "A") 0)
        ((string= priority "B") 1)
        ((string= priority "C") 2)
        ((string= priority "D") 3)
        (t 9)))

(defun agent-org-agenda--item< (a b)
  "Sort predicate for todo item plists A and B."
  (let ((a-project (or (plist-get a :project) "~"))
        (b-project (or (plist-get b :project) "~"))
        (a-priority (plist-get a :priority))
        (b-priority (plist-get b :priority))
        (a-ts (or (plist-get a :timestamp) ""))
        (b-ts (or (plist-get b :timestamp) ""))
        (a-title (plist-get a :title))
        (b-title (plist-get b :title)))
    (cond
     ((not (string= a-project b-project))
      (string< a-project b-project))
     ((/= (agent-org-agenda--priority-rank a-priority)
          (agent-org-agenda--priority-rank b-priority))
      (< (agent-org-agenda--priority-rank a-priority)
         (agent-org-agenda--priority-rank b-priority)))
     ((not (string= a-ts b-ts))
      (string< a-ts b-ts))
     (t
      (string< a-title b-title)))))

(defun agent-org-agenda--format-item (item &optional indent)
  "Format todo ITEM as one-line plain text."
  (let* ((prefix (or indent ""))
         (priority (plist-get item :priority))
         (title (plist-get item :title))
         (timestamp (plist-get item :timestamp))
         (tags (plist-get item :tags))
         (tags-text (when tags
                      (format "  :%s:" (string-join tags ":")))))
    (string-trim-right
     (format "%s[#%s] %s%s%s"
             prefix
             priority
             title
             (if timestamp (format "  %s" timestamp) "")
             (or tags-text "")))))

(defun agent-org-agenda-todos (&optional project priority)
  "프로젝트/우선순위로 필터링된 TODO 목록을 반환.
PROJECT: heading 이름 (andenken, blog 등). nil이면 전체.
PRIORITY: A, B, C. nil이면 전체.

프로젝트 구분은 분신 어젠다 파일 내 level-2 heading의 태그(:GH:, :WORK:, :3RD:)가 달린
heading 이름을 기준으로 합니다. 예: '** andenken :GH:' → project = andenken

반환 형식은 기존 `agent-org-agenda-day'와 동일하게 plain text string."
  (when (fboundp 'my/org-agenda-files-rebuild)
    (my/org-agenda-files-rebuild))
  (agent-org-agenda--ensure-journal)
  (agent-org-agenda--refresh-buffers)
  (set-frame-width nil 300)
  (let* ((items (sort (agent-org-agenda--collect-todos project priority)
                      #'agent-org-agenda--item<))
         (buf (get-buffer-create " *agent-org-agenda-todos*")))
    (with-current-buffer buf
      (erase-buffer)
      (if project
          (if items
              (dolist (item items)
                (insert (agent-org-agenda--format-item item) "\n"))
            (insert (format "No TODOs for project: %s" project)))
        (if items
            (let ((groups (sort (seq-group-by (lambda (item)
                                                (or (plist-get item :project) "기타"))
                                              items)
                                (lambda (a b) (string< (car a) (car b))))))
              (dolist (group groups)
                (insert (format "%s (%d)\n" (car group) (length (cdr group))))
                (dolist (item (cdr group))
                  (insert (agent-org-agenda--format-item item "  ") "\n"))
                (unless (eq group (car (last groups)))
                  (insert "\n"))))
          (insert "No open TODOs"))))
    (with-current-buffer buf
      (let ((content (buffer-substring-no-properties (point-min) (point-max))))
        (kill-buffer buf)
        content))))

(defun agent-org-agenda-day (&optional date)
  "오늘(또는 DATE) 일간 agenda 뷰를 clean text로 반환.
DATE는 \"-1\" (어제), \"+3\" (3일 후), \"2026-03-01\" 등.
Human + Agent + Diary 통합 타임라인.

호출마다:
  1. journal 파일을 org-agenda-files에 추가 (없으면)
  2. 열린 버퍼를 디스크에서 갱신 (외부 변경 반영)
  3. wide window에서 agenda 생성 (텍스트 잘림 방지)"
  ;; 1. journal 등록 + 버퍼 갱신
  (agent-org-agenda--ensure-journal)
  (agent-org-agenda--refresh-buffers)
  ;; 2. agenda 생성 — headless에서 frame-width=80이라 텍스트 잘림 방지
  (set-frame-width nil 300)
  (let ((org-agenda-sticky nil)
        (org-agenda-window-setup 'current-window)
        (org-agenda-tags-column 140)  ;; 태그를 140컬럼에 좌측정렬 (일관된 위치)
        ;; #+filetags(상속) + heading tags(자체)가 함께 표시되면 두 그룹 사이에
        ;; 빈 slot이 끼어 `::` 가 박힘. agent용 텍스트 출력에서는 노이즈이고
        ;; 후속 파서(geworfen parse-tags)에 빈 element가 섞이므로 끈다.
        (org-agenda-show-inherited-tags nil)
        (org-agenda-skip-function-global #'agent-org-agenda--skip-dont)
        ;; 카테고리 전체 출력: Agent(T), Agent(O), Human 등
        (org-agenda-prefix-format
         '((agenda  . " %i %-10:c%?-12t% s")
           (todo    . " %i %-10:c")
           (tags    . " %i %-10:c")
           (search  . " %i %-10:c")))
        (day (cond
              ((null date) nil)
              ((string-match "^[+-]?[0-9]+$" date)
               (+ (org-today) (string-to-number date)))
              (t (org-time-string-to-absolute date)))))
    (org-agenda-list nil day 1)
    (let ((content (buffer-substring-no-properties (point-min) (point-max))))
      (kill-buffer)
      content)))

(defun agent-org-agenda-week (&optional date)
  "DATE 기준 주간 agenda 뷰를 clean text로 반환."
  (agent-org-agenda--ensure-journal)
  (agent-org-agenda--refresh-buffers)
  (set-frame-width nil 300)
  (let ((org-agenda-sticky nil)
        (org-agenda-window-setup 'current-window)
        (org-agenda-tags-column -300)
        ;; inherited filetags + heading tags 빈 slot `::` 제거 (issue #7).
        (org-agenda-show-inherited-tags nil)
        (org-agenda-skip-function-global #'agent-org-agenda--skip-dont)
        (org-agenda-prefix-format
         '((agenda  . " %i %-10:c%?-12t% s")
           (todo    . " %i %-10:c")
           (tags    . " %i %-10:c")
           (search  . " %i %-10:c")))
        (day (cond
              ((null date) nil)
              ((string-match "^[+-]?[0-9]+$" date)
               (+ (org-today) (string-to-number date)))
              (t (org-time-string-to-absolute date)))))
    (org-agenda-list nil day 7)
    (let ((content (buffer-substring-no-properties (point-min) (point-max))))
      (kill-buffer)
      content)))

(defun agent-org-agenda-tags (match)
  "태그 MATCH 조건으로 필터링된 agenda 뷰 반환.
예: \"commit\", \"pi|botlog\", \"+emacs-draft\"."
  (let ((org-agenda-sticky nil)
        (org-agenda-window-setup 'current-window)
        ;; inherited filetags + heading tags 빈 slot `::` 제거 (issue #7).
        (org-agenda-show-inherited-tags nil)
        (org-agenda-skip-function-global #'agent-org-agenda--skip-dont))
    (org-tags-view nil match)
    (let ((content (buffer-substring-no-properties (point-min) (point-max))))
      (kill-buffer)
      content)))

;;;; Denote Operations
;; Structured append-only operations for denote files.
;; Counterpart: emacs skill (SKILL.md) documents these for agents.
;; See: [[denote:20260322T080400][에이전트 denote 오퍼레이션 프로토콜 설계]]

(defvar agent-server-denote-append-paths
  '("/home/junghan/org/")
  "Paths where agent-denote-add-* functions can APPEND content.
Separate from `agent-server-write-paths' — append-only is safer than overwrite.")

(defun agent-server--denote-append-allowed-p (file)
  "Check if FILE allows denote append operations.
FILE must be a denote file (has identifier) under `agent-server-denote-append-paths'.

Dual-attempt symlink/truename handling — see `agent-server--path-allowed-p'.
Both FILE and each whitelist PREFIX are checked via `expand-file-name' and
`file-truename' to absorb /home/junghan/org/ ↔ /home/junghan/sync/org/."
  (let* ((expanded (expand-file-name file))
         (truename (file-truename expanded)))
    (unless (and (denote-file-has-identifier-p expanded)
                 (cl-some (lambda (prefix)
                            (let* ((p-exp (expand-file-name prefix))
                                   (p-true (file-truename p-exp)))
                              (or (string-prefix-p p-exp expanded)
                                  (string-prefix-p p-true expanded)
                                  (string-prefix-p p-exp truename)
                                  (string-prefix-p p-true truename))))
                          agent-server-denote-append-paths))
      (error "APPEND DENIED: %s (truename: %s) is not a denote file under allowed paths: %S"
             expanded truename agent-server-denote-append-paths))
    t))

(defun agent-denote-keywords ()
  "Return sorted list of all denote keywords currently in use.
Agents should query this before creating new tags to avoid fragmentation.
Note: scans all files — may be slow on first call (3000+ notes)."
  (denote-keywords))

(defun agent-denote-add-history (id content)
  "Add a timestamped entry to the History section of denote file ID.

ID is a denote identifier (e.g. \"20260302T191200\").
CONTENT is the text after the timestamp (e.g. \"@pi-claude — 작업 완료\").

The entry is inserted as the first item under the '* 히스토리' or '* History'
heading, so the newest entry is always on top.

Returns OK/ERROR string.  Creates the heading if CREATE-IF-MISSING."
  (let* ((file (denote-get-path-by-id id)))
    (if (not file)
        (format "ERROR: No denote file for ID %s" id)
      (agent-server--denote-append-allowed-p file)
      (condition-case err
          (let ((buf (agent-server--find-file-fresh file))
                (timestamp (format-time-string "[%Y-%m-%d %a %H:%M]"))
                (history-re "^\\* \\(?:히스토리\\|History\\)"))
            (unwind-protect
                (with-current-buffer buf
                  (unless (derived-mode-p 'org-mode) (org-mode))
                  (save-excursion
                    (goto-char (point-min))
                    (if (not (re-search-forward history-re nil t))
                        ;; No history heading — create one after front-matter
                        (progn
                          (goto-char (point-min))
                          ;; Skip front-matter (find first blank line after keywords)
                          (if (re-search-forward "^$" nil t)
                              (forward-line 1)
                            (goto-char (point-max)))
                          (insert (format "\n* 히스토리\n- %s %s\n" timestamp content))
                          (save-buffer)
                          (format "OK: Created 히스토리 heading + entry in %s"
                                  (file-name-nondirectory file)))
                      ;; Found history heading — insert after it
                      (forward-line 1)
                      (insert (format "- %s %s\n" timestamp content))
                      (save-buffer)
                      (format "OK: Added history entry to %s"
                              (file-name-nondirectory file)))))
              (when (buffer-live-p buf)
                (kill-buffer buf))))
        (error (format "ERROR: %s — %s" id (error-message-string err)))))))

(defconst agent-server--heading-tags-re
  "\\`[A-Z][A-Z0-9]*\\(?::[A-Z][A-Z0-9]*\\)*\\'"
  "Regexp matching the optional TAGS argument of `agent-denote-add-heading'.
Anchored to the whole string: one or more ALL-CAPS words joined by `:',
e.g. \"LLMLOG\" or \"LLMLOG:ARCHIVE\".

Matching is case-SENSITIVE — `agent-server--parse-add-heading-args' binds
`case-fold-search' to nil around it.  Without that binding the default
`case-fold-search' of t makes `[A-Z]' match lowercase too, so a one-word
body like \"body\" was read as a tag and the content silently became the
empty string.  Measured on the live \"server\" daemon 2026-09-04.")

(defun agent-server--parse-add-heading-args (args)
  "Parse the &rest ARGS of `agent-denote-add-heading'.
Return an alist with keys `:tags', `:content' and `:after-heading'.

ARGS is one of, where TAGS matches `agent-server--heading-tags-re':

  (CONTENT)
  (CONTENT AFTER-HEADING)
  (TAGS CONTENT)
  (TAGS CONTENT AFTER-HEADING)

An integer in the AFTER-HEADING slot is ignored (it used to be a heading
index); it is kept only so old call sites do not error."
  (let ((tags nil)
        (content "")
        (rest args))
    (when (and (stringp (car rest))
               (let ((case-fold-search nil))
                 (string-match-p agent-server--heading-tags-re (car rest))))
      (setq tags (pop rest)))
    (cond
     ((stringp (car rest)) (setq content (pop rest)))
     ((car rest)           (setq content (format "%s" (pop rest)))))
    (list (cons :tags tags)
          (cons :content content)
          ;; Anything non-string here (notably the legacy integer index) is
          ;; dropped, which appends at end of file.
          (cons :after-heading (and (stringp (car rest)) (car rest))))))

(defun agent-denote-add-heading (id heading &rest args)
  "Add a level-1 heading to denote file ID.

HEADING is the heading text (without the leading `* ').

All four argument forms work:

  (agent-denote-add-heading ID HEADING CONTENT)
  (agent-denote-add-heading ID HEADING CONTENT AFTER-HEADING)
  (agent-denote-add-heading ID HEADING TAGS CONTENT)
  (agent-denote-add-heading ID HEADING TAGS CONTENT AFTER-HEADING)

TAGS is optional and detected by shape: an ALL-CAPS string, optionally
colon-separated (`agent-server--heading-tags-re').  Detection is
case-sensitive, so a lowercase one-word CONTENT stays content.  TAGS are
appended as org tags: `* heading :TAG1:TAG2:'.

AFTER-HEADING is a level-1 heading title; the new heading is inserted
after that heading's whole subtree.  It combines freely with TAGS — a
tagged report heading can still be placed before a trailing archive
section.  Omit it to append at end of file.  A legacy integer in that
slot is ignored.

Returns OK/ERROR string."
  (let* ((parsed (agent-server--parse-add-heading-args args))
         (tags (alist-get :tags parsed))
         (content (alist-get :content parsed))
         (after-heading (alist-get :after-heading parsed))
         (heading-text (if tags
                           (format "%s :%s:" heading
                                   (mapconcat #'identity
                                              (split-string tags ":" t)
                                              ":"))
                         heading))
         (file (denote-get-path-by-id id)))
    (if (not file)
        (format "ERROR: No denote file for ID %s" id)
      (agent-server--denote-append-allowed-p file)
      (condition-case err
          (let ((buf (agent-server--find-file-fresh file)))
            (unwind-protect
                (with-current-buffer buf
                  (unless (derived-mode-p 'org-mode) (org-mode))
                  (save-excursion
                    (if after-heading
                        ;; Find the target heading and go to end of its subtree
                        (let ((re (format "^\\* %s\\(?:[ \t]\\|$\\)"
                                          (regexp-quote after-heading))))
                          (goto-char (point-min))
                          (if (not (re-search-forward re nil t))
                              (error "Heading not found: %s" after-heading)
                            (org-end-of-subtree t)
                            (unless (bolp) (insert "\n"))))
                      ;; No after-heading — go to end of file
                      (goto-char (point-max))
                      (unless (bolp) (insert "\n")))
                    (insert (format "\n* %s\n\n%s\n" heading-text content))
                    (save-buffer)
                    (format "OK: Added heading '%s' to %s"
                            heading-text (file-name-nondirectory file))))
              (when (buffer-live-p buf)
                (kill-buffer buf))))
        (error (format "ERROR: %s — %s" id (error-message-string err)))))))

(defconst agent-server-front-matter-spec
  '((:title . ("TITLE" . "#+title:      %s"))
    (:filetags . ("FILETAGS" . "#+filetags:   %s"))
    (:hugo_lastmod . ("HUGO_LASTMOD" . "#+hugo_lastmod: %s"))
    (:date . ("DATE" . "#+date:       %s"))
    (:description . ("DESCRIPTION" . "#+description: %s"))
    (:reference . ("REFERENCE" . "#+reference:  %s")))
  "Supported front-matter keys for `agent-denote-set-front-matter'.")

(defun agent-server--front-matter-end ()
  "Return end position of front matter / pre-heading region."
  (save-excursion
    (goto-char (point-min))
    (if (re-search-forward "^\\* " nil t)
        (line-beginning-position)
      (point-max))))

(defun agent-server--front-matter-line-regexp (key)
  "Return regexp matching front matter line for KEY."
  (format "^#\\+%s:.*$" (regexp-quote key)))

(defun agent-server--front-matter-find-key (key)
  "Return cons of line-beginning and line-end for front matter KEY, or nil."
  (let ((end (agent-server--front-matter-end)))
    (save-excursion
      (goto-char (point-min))
      (when (re-search-forward (agent-server--front-matter-line-regexp key) end t)
        (cons (line-beginning-position) (line-end-position))))))

(defun agent-server--normalize-filetags (value)
  "Normalize filetags VALUE to denote/org format :tag1:tag2:."
  (let* ((raw-tags (cond
                    ((null value) nil)
                    ((stringp value)
                     ;; POSIX whitespace + 콜론/콤마. 이전 "[: ,\\t\\n]+" 는
                     ;; Emacs regex 의 `[...]` 안에서 글자 t/n/\ 를 구분자로 취급해
                     ;; information/testing 같은 태그가 :es:forma:g:i:io: 로 파괴됨.
                     (split-string value "[[:space:]:,]+" t))
                    ((listp value)
                     (mapcar (lambda (x) (format "%s" x)) value))
                    (t (list (format "%s" value)))))
         (tags (sort (delete-dups (mapcar #'downcase raw-tags)) #'string<)))
    (dolist (tag tags)
      (unless (string-match-p "\\`[a-z0-9]+\\'" tag)
        (error "Invalid filetag: %s" tag)))
    (if tags
        (format ":%s:" (string-join tags ":"))
      "")))

(defun agent-server--normalize-reference (value)
  "Normalize reference VALUE to semicolon-separated string."
  (let* ((parts (cond
                 ((null value) nil)
                 ((stringp value)
                  (split-string value "[;,]\\s-*" t "\\s-*"))
                 ((listp value)
                  (mapcar (lambda (x) (string-trim (format "%s" x))) value))
                 (t (list (format "%s" value)))))
         (refs (delete-dups (seq-filter (lambda (s) (not (string-empty-p s))) parts))))
    (string-join refs ";")))

(defun agent-server--front-matter-format-value (keyword value)
  "Format VALUE for front matter KEYWORD."
  (pcase keyword
    (:filetags (agent-server--normalize-filetags value))
    (:reference (agent-server--normalize-reference value))
    (_ (format "%s" value))))

(defun agent-server--set-front-matter-line (keyword value)
  "Set front matter KEYWORD to VALUE, creating the line if needed."
  (let* ((spec (alist-get keyword agent-server-front-matter-spec))
         (key (car spec))
         (template (cdr spec))
         (line (format template (agent-server--front-matter-format-value keyword value)))
         (existing (agent-server--front-matter-find-key key)))
    (if existing
        (save-excursion
          (goto-char (car existing))
          (delete-region (car existing) (cdr existing))
          (insert line))
      (let* ((keys (mapcar #'car agent-server-front-matter-spec))
             (inserted nil)
             (target-index (cl-position keyword keys)))
        (dotimes (i target-index)
          (let* ((prev-keyword (nth (- target-index i 1) keys))
                 (prev-spec (alist-get prev-keyword agent-server-front-matter-spec))
                 (prev-key (car prev-spec))
                 (prev-existing (agent-server--front-matter-find-key prev-key)))
            (when (and (not inserted) prev-existing)
              (goto-char (cdr prev-existing))
              (insert "\n" line)
              (setq inserted t))))
        (unless inserted
          (goto-char (point-min))
          (insert line "\n"))))))

(defconst agent-server--front-matter-control-keys '(:rename)
  "Control keywords accepted by `agent-denote-set-front-matter' that are not
front matter fields themselves.
:rename — non-nil → denote-rename-file-using-front-matter 를 FM 갱신 후 자동 실행.")

(defun agent-denote-set-front-matter (id &rest plist)
  "Set selected front matter keys of denote file ID.

Supported front matter keys:
  :title, :filetags, :description, :reference, :date, :hugo_lastmod.
Missing keys are created. Existing keys are replaced.

Control keys (not front matter fields):
  :rename — non-nil 이면 FM 갱신 후 파일명을 front matter 에 맞게 자동 재생성.
            rename 실패는 FM 성공을 덮지 않음 → OK + WARN 병합 반환.
            단, rename 이 파일명 signature(==SIG)를 떨어뜨릴 것으로 판정되면
            (`agent-server--signature-verdict') FM 도 쓰지 않고 SKIP — 변경 0."
  (let ((supported (mapcar #'car agent-server-front-matter-spec))
        (control agent-server--front-matter-control-keys)
        (seen nil)
        (rest plist))
    (when (or (null plist) (null (cdr plist)))
      (error "No front matter updates provided"))
    (while rest
      (let ((keyword (car rest)))
        (unless (keywordp keyword)
          (error "Front matter keys must be keywords: %s" keyword))
        (unless (or (memq keyword supported) (memq keyword control))
          (error "Unsupported front matter key: %s" keyword))
        (when (memq keyword supported)
          (push keyword seen))
        (setq rest (cddr rest))))
    (when (null seen)
      (error "No front matter fields to update (only control keys provided)"))
    (let ((file (denote-get-path-by-id id))
          (rename-p (plist-get plist :rename)))
      (if (not file)
          (format "ERROR: No denote file for ID %s" id)
        (agent-server--denote-append-allowed-p file)
        ;; Signature is not a key this function writes, so the front-matter
        ;; edit cannot change the rename's signature outcome: decide it now,
        ;; before the first byte is written, and refuse the whole request.
        (if-let* ((verdict (and rename-p
                                (agent-server--rename-signature-verdict file)))
                  ((eq (car verdict) 'refuse)))
            (format "SKIP: %s — %s; no changes written" id (cdr verdict))
        (condition-case err
            (let* ((buf (agent-server--find-file-fresh file))
                   (fm-result
                    (unwind-protect
                        (with-current-buffer buf
                          (unless (derived-mode-p 'org-mode)
                            (org-mode))
                          (save-excursion
                            (dolist (keyword (mapcar #'car agent-server-front-matter-spec))
                              (when (plist-member plist keyword)
                                (agent-server--set-front-matter-line
                                 keyword
                                 (plist-get plist keyword))))
                            (save-buffer)
                            (format
                             "OK: Updated front matter (%s) in %s"
                             (string-join
                              (mapcar (lambda (k) (substring (symbol-name k) 1))
                                      (nreverse seen))
                              ", ")
                             (file-name-nondirectory file))))
                      (when (buffer-live-p buf)
                        (kill-buffer buf)))))
              (if rename-p
                  ;; ID 는 rename 해도 불변 — 현재 경로 재조회 후 rename 시도.
                  ;; 실패해도 FM 는 이미 저장됨 → 분리 보고.
                  (let* ((current-file (denote-get-path-by-id id))
                         (rename-result
                          (condition-case rerr
                              (agent-denote-rename-by-front-matter current-file)
                            (error (format "WARN: rename failed — %s"
                                           (error-message-string rerr))))))
                    (format "%s; %s" fm-result rename-result))
                fm-result))
          (error
           (format "ERROR: %s — %s" id (error-message-string err)))))))))

(defconst agent-server--related-notes-heading-re
  "^\\*+ \\(?:관련노트\\|관련 노트\\|관련\\|Related\\)\\(?:[ \t]+:[[:alnum:]_@#%:]+:\\)?[ \t]*$"
  "Regexp matching a related-notes section heading.
Anchored to the *entire* heading title (with optional trailing org
tags), so only an exact '관련노트' / '관련 노트' / '관련' / 'Related' matches.
This is deliberate: sibling sections '관련메타' (auto-magnet, the most
common heading in the corpus), '관련링크', and '관련 레퍼런스' must NOT be
captured — appending denote links into them was the 2026-07 regression,
caused by the old `관련' + whitespace pattern that both missed the
standard no-space '관련노트' and false-matched '관련 <other>'.
Keep in sync with the copy in tests/test-agent-denote-link.el.")

(defun agent-denote-add-link (id target-id description)
  "Add a denote link to file ID, pointing to TARGET-ID.

Looks for the standard '관련노트' section (also '관련 노트', '관련',
'Related').  Match is anchored to the whole heading title, so sibling
headings like '관련메타', '관련링크', or '관련 레퍼런스' are never touched.
If found, appends the link as the last item there.  If not, creates a
top-level '* 관련노트' at end of file.

DESCRIPTION is the link text.  Returns OK/ERROR string."
  (let* ((file (denote-get-path-by-id id)))
    (if (not file)
        (format "ERROR: No denote file for ID %s" id)
      (agent-server--denote-append-allowed-p file)
      ;; Verify target exists
      (let ((target-file (denote-get-path-by-id target-id)))
        (if (not target-file)
            (format "ERROR: Target denote file not found for ID %s" target-id)
          (condition-case err
              (let ((buf (agent-server--find-file-fresh file)))
                (unwind-protect
                    (with-current-buffer buf
                      (unless (derived-mode-p 'org-mode) (org-mode))
                      (save-excursion
                        (goto-char (point-min))
                        (let ((link-text (format "- [[denote:%s][%s]]\n" target-id description))
                              (related-re agent-server--related-notes-heading-re))
                          (if (re-search-forward related-re nil t)
                              ;; Found related heading — append after last item
                              (progn
                                (org-end-of-subtree t)
                                (unless (bolp) (insert "\n"))
                                (insert link-text))
                            ;; No related heading — create the standard section
                            (goto-char (point-max))
                            (unless (bolp) (insert "\n"))
                            (insert (format "\n* 관련노트\n%s" link-text)))
                          (save-buffer)
                          (format "OK: Added link to %s in %s"
                                  target-id (file-name-nondirectory file)))))
                  (when (buffer-live-p buf)
                    (kill-buffer buf))))
            (error (format "ERROR: %s — %s" id (error-message-string err)))))))))

;;;; EKG Read API
;; Issue #12: the Oracle care bots read GLG's EKG notes here.  Tags combine
;; as clues — `(agent-ekg-notes '("과학" "무엇"))' returns notes carrying both.
;; Logic lives in lisp/ekg-agent-read.el; these are the stable doors.  No
;; door here saves, tags, or deletes a note.

(let ((reader (expand-file-name "lisp/ekg-agent-read.el" doom-user-dir)))
  (when (file-exists-p reader)
    (load reader nil t)))

(defun agent-ekg-notes (tags &optional limit offset)
  "Return EKG notes carrying every tag in TAGS, newest first.
TAGS is a tag string or a list of them, matched exactly and combined
with AND: '(\"과학\" \"무엇\").  A day's notes are its date tag:
\"date/2026-10-31\" — the tag EKG adds at capture, not the creation time.

Only text notes are listed — exactly the ids `agent-ekg-read' accepts;
a tagged subject that never had text is left out.  Notes tagged with
any of `:hidden-tags' (EKG's trash and draft) are left out unless that
hidden tag is itself requested — EKG's own rule.
LIMIT is 1..100 (default 20), OFFSET is >= 0 (default 0); anything else
is an `invalid-argument' failure, never silently clamped.  Order is
creation time descending, ties by printed id.  `:total' counts every
match, not just this page.  Each entry has :id :tags :created :modified,
a raw-text :preview, and the full :length; use `agent-ekg-read' for the
whole text.

Returns (:ok t :tags :match :total :limit :offset :notes :source).
An empty result is (:ok t :total 0 :notes nil).  A failure is
\(:ok nil :error KIND :message M :source S) where KIND is one of
store-missing, store-invalid, package-unavailable, invalid-argument,
read-failed.  `:source' names the DB, host, file mtime/size, read time,
EKG version and the hidden tags — freshness of this host's copy, not
proof that Syncthing has finished.

Usage:
  emacsclient -s server --eval '(agent-ekg-notes \"date/2026-10-31\")'
  emacsclient -s server --eval '(agent-ekg-notes (list \"과학\" \"무엇\") 10 0)'"
  (my/ekg-agent-notes tags limit offset))

(defun agent-ekg-read (id)
  "Return the EKG note with ID exactly as stored.
ID keeps its type: an integer note id and a string id (EKG uses URLs
and file paths as ids) are different, and \"4242\" never means 4242.
The :text is the raw saved text; inline commands are not run and no
resource is fetched.  A note hidden from listings (trash, draft) is
still returned for an explicit id, with :hidden t.

Returns (:ok t :note (:id :text :mode :tags :created :modified :hidden
:inline-count) :source).  Failures as in `agent-ekg-notes', plus
not-found (no such subject) and not-a-note (the id names something
else, such as a tag).

Usage:
  emacsclient -s server --eval '(agent-ekg-read 4242)'"
  (my/ekg-agent-read id))

(defun agent-ekg-tags (&optional limit offset)
  "Return EKG content tags with their note counts, most used first.
The hidden tags themselves (trash, draft) are not listed.  :count is
the number of text notes `agent-ekg-notes' returns for that one tag;
:hidden-count is how many more carry it but are hidden.  Ties sort by
tag.  LIMIT is 1..500 (default 100), OFFSET >= 0; `:total' counts all
tags.  This is material for spotting typos or gaps with GLG, not a
corrector: Korean, coined, and question-form tags are all valid.

Returns (:ok t :total :limit :offset :count-rule :tags ((:tag :count
:hidden-count) ...) :source).  Failures as in `agent-ekg-notes'.

Usage:
  emacsclient -s server --eval '(agent-ekg-tags)'"
  (my/ekg-agent-tags limit offset))

;;;; Memory Management

(setq gc-cons-threshold (* 128 1024 1024)) ; 128MB — lighter than export server
(garbage-collect)
(message "[agent-server] gc-cons-threshold: 128MB")

;;;; Server Ready

(setq agent-server-ready t)

(load (expand-file-name "agent-server-socket.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

(when (fboundp 'agent-server-start-socket)
  (agent-server-start-socket))

(provide 'agent-server)
;;; agent-server.el ends here
