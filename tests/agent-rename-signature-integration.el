;;; agent-rename-signature-integration.el --- Tier C: rename keeps ==SIG -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Junghan Kim

;; Author: Junghan Kim <junghanacs@gmail.com>
;; URL: https://github.com/junghan0611/doomemacs-config

;;; Commentary:

;; Tier C, opt-in (issue #11).  Drives the shipping agent-server rename paths
;; against the *installed* Denote, under both Org templates, on synthetic notes
;; in a fresh temporary directory.  No personal note is opened.
;;
;; Run separately from run-tests.sh, with Denote on the load-path:
;;
;;   emacs -Q --batch -L ~/.config/emacs/.local/straight/repos/denote \
;;     -l tests/test-helper.el -l tests/agent-rename-signature-integration.el \
;;     -f ert-run-tests-batch-and-exit
;;
;; Denote missing is a hard error here, not a skip: a green run must mean the
;; rename was actually exercised.

;;; Code:

(require 'test-helper)
(require 'cl-lib)
(require 'subr-x)
(require 'org)
(require 'denote)                       ; deliberately not guarded

(defconst test-rsigc/root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name)))))

(defconst test-rsigc/upstream-template denote-org-front-matter
  "Denote's own default Org template, captured before ours is applied.")

;; GLG's template, from the SSOT the daemon loads.
(load (expand-file-name "lisp/workflow-shared.el" test-rsigc/root) nil t)
(defconst test-rsigc/our-template my/denote-org-front-matter
  "GLG's SSOT template — declares `#+signature:' since 2026-12-13.")

(defconst test-rsigc/filename-template
  (replace-regexp-in-string "^#\\+signature:  %5\\$s\n" "" test-rsigc/our-template t t)
  "The pre-2026-12-13 SSOT: no signature line, so Denote keeps the file name's.
Still covered because a daemon or GUI may run an older config.")

(cl-assert (string-match-p "^#\\+signature:  %5\\$s$" test-rsigc/our-template) nil
           "SSOT template is expected to declare the signature")

;; Shipping forms, read out of bin/agent-server.el (no drift-prone copy).
(let ((coding-system-for-read 'utf-8))
  (with-temp-buffer
    (insert-file-contents (expand-file-name "bin/agent-server.el" test-rsigc/root))
    (dolist (name '("agent-server--discard-visiting-buffer"
                    "agent-server--find-file-fresh"
                    "agent-server--signature-verdict"
                    "agent-server--rename-signature-verdict"
                    "agent-denote-rename-by-front-matter"
                    "agent-denote-rename-bulk"
                    "agent-server-front-matter-spec"
                    "agent-server--front-matter-end"
                    "agent-server--front-matter-line-regexp"
                    "agent-server--front-matter-find-key"
                    "agent-server--normalize-filetags"
                    "agent-server--normalize-reference"
                    "agent-server--front-matter-format-value"
                    "agent-server--set-front-matter-line"
                    "agent-server--front-matter-control-keys"
                    "agent-denote-set-front-matter"
                    "agent-server--header-signature-count"
                    "agent-server--strip-signature-lines"
                    "agent-server--signature-change-problems"
                    "agent-denote-set-signature"))
      (goto-char (point-min))
      (re-search-forward (format "^(def[a-z]+ %s\\_>" (regexp-quote name)))
      (goto-char (match-beginning 0))
      (eval (read (current-buffer)) t))))

(defconst test-rsigc/name "20261201T110001==1j2a--ejemplo__meta.org")

(defun test-rsigc/content (sig-line)
  "Front matter + body; SIG-LINE nil means no `#+signature:' line at all."
  (concat "#+title:      ejemplo nuevo\n"
          "#+filetags:   :meta:\n"
          "#+identifier: 20261201T110001\n"
          (if sig-line (concat sig-line "\n") "")
          "\nbody\n"))

(defun test-rsigc/bytes (file)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(cl-defun test-rsigc/run (&key template sig-line fn)
  "Create one note with SIG-LINE under TEMPLATE, call FN with (DIR FILE).
Return (RESULT FILES-AFTER BYTES-BEFORE BYTES-AFTER)."
  (let* ((dir (file-name-as-directory (make-temp-file "rsig-" t)))
         (file (expand-file-name test-rsigc/name dir))
         (denote-directory dir)
         (denote-org-front-matter template))
    (unwind-protect
        (progn
          (with-temp-file file (insert (test-rsigc/content sig-line)))
          (let* ((before (test-rsigc/bytes file))
                 (result (cl-letf (((symbol-function 'agent-server--path-allowed-p)
                                    #'ignore)
                                   ((symbol-function 'agent-server--denote-append-allowed-p)
                                    #'ignore))
                           (funcall fn dir file)))
                 (files (directory-files dir nil "\\`[^.].*\\.org\\'")))
            (list result files before
                  (test-rsigc/bytes (expand-file-name (car files) dir)))))
      (delete-directory dir t))))

(defun test-rsigc/standalone (dir file)
  (ignore dir)
  (agent-denote-rename-by-front-matter file))

(defun test-rsigc/bulk (dir _file)
  (agent-denote-rename-bulk dir))

(defconst test-rsigc/states
  '((missing . nil)
    (empty . "#+signature:")
    (match . "#+signature:  1j2a")
    (conflict . "#+signature:  9z")))

;;;; Both rename paths, both templates, four front-matter states

(defun test-rsigc/expect (template state)
  "Expected file name after renaming, or `unchanged' for a refusal."
  (pcase (cons template state)
    (`(filename . ,_) "20261201T110001==1j2a--ejemplo-nuevo__meta.org")
    ;; Declared templates (ours since the transition, and Denote's default):
    ;; proceed only when the front matter already agrees with the file name.
    (`(,_ . match) "20261201T110001==1j2a--ejemplo-nuevo__meta.org")
    (_ 'unchanged)))

(defun test-rsigc/check-path (fn)
  (dolist (tpl `((filename . ,test-rsigc/filename-template)
                 (ours . ,test-rsigc/our-template)
                 (upstream . ,test-rsigc/upstream-template)))
    (dolist (st test-rsigc/states)
      (pcase-let* ((`(,result ,files ,before ,after)
                    (test-rsigc/run :template (cdr tpl) :sig-line (cdr st) :fn fn))
                   (want (test-rsigc/expect (car tpl) (car st))))
        (ert-info ((format "%s/%s → %S" (car tpl) (car st) result))
          (if (eq want 'unchanged)
              (progn
                (should (equal files (list test-rsigc/name)))
                (should (equal before after))
                (should (string-match-p "SKIP\\|1 skipped" result)))
            (should (equal files (list want)))
            (should-not (string-match-p "\\`\\(ERROR\\|SKIP\\)" result)))
          (when (and (eq fn #'test-rsigc/standalone)
                     (eq (car tpl) 'filename)
                     (eq (car st) 'conflict))
            (should (string-match-p "WARN: #\\+signature ignored" result))))))))

(ert-deftest test-rsigc/standalone-rename ()
  (test-rsigc/check-path #'test-rsigc/standalone))

(ert-deftest test-rsigc/bulk-rename-same-contract ()
  (test-rsigc/check-path #'test-rsigc/bulk))

(ert-deftest test-rsigc/upstream-template-really-drops-without-guard ()
  "Control: the hazard the verdict guards against is real in installed Denote."
  (pcase-let ((`(,_ ,files . ,_)
               (test-rsigc/run
                :template test-rsigc/upstream-template :sig-line nil
                :fn (lambda (_dir file)
                      (let ((denote-rename-confirmations nil)
                            (denote-save-buffers t))
                        (denote-rename-file-using-front-matter file))))))
    (should (equal files '("20261201T110001--ejemplo-nuevo__meta.org")))))

;;;; agent-denote-set-front-matter :rename t — preflight before any write

(defun test-rsigc/set-fm (_dir _file)
  (agent-denote-set-front-matter "20261201T110001"
                                 :title "otro titulo" :rename t))

(ert-deftest test-rsigc/set-fm-declared-loss-writes-nothing ()
  (dolist (sig-line '(nil "#+signature:"))
    (pcase-let ((`(,result ,files ,before ,after)
                 (test-rsigc/run :template test-rsigc/upstream-template
                                 :sig-line sig-line :fn #'test-rsigc/set-fm)))
      (ert-info ((format "%S → %S" sig-line result))
        (should (string-prefix-p "SKIP: 20261201T110001" result))
        (should (string-match-p "no changes written" result))
        (should (equal files (list test-rsigc/name)))
        (should (equal before after))))))

(ert-deftest test-rsigc/set-fm-file-name-mode-renames-and-keeps ()
  (pcase-let ((`(,result ,files ,_ ,after)
               (test-rsigc/run :template test-rsigc/filename-template
                               :sig-line nil :fn #'test-rsigc/set-fm)))
    (should (string-prefix-p "OK: Updated front matter (title)" result))
    (should (equal files '("20261201T110001==1j2a--otro-titulo__meta.org")))
    (should (string-match-p "^#\\+title: +otro titulo$" after))))

(ert-deftest test-rsigc/set-fm-ssot-migrated-note-renames-and-keeps ()
  "After the transition: a migrated note (FM signature present) renames fine."
  (pcase-let ((`(,result ,files ,_ ,after)
               (test-rsigc/run :template test-rsigc/our-template
                               :sig-line "#+signature:  1j2a" :fn #'test-rsigc/set-fm)))
    (should (string-prefix-p "OK: Updated front matter (title)" result))
    (should (equal files '("20261201T110001==1j2a--otro-titulo__meta.org")))
    (should (string-match-p "^#\\+signature: +1j2a$" after))))

;;;; agent-denote-set-signature

(defconst test-rsigc/declared-template test-rsigc/our-template
  "GLG's template after the transition: signature declared.")

(defconst test-rsigc/fm-head
  "#+title:      ejemplo\n#+filetags:   :meta:\n#+date:       [2026-12-01 Tue 11:00]\n#+identifier: 20261201T110001\n")

(cl-defun test-rsigc/set-sig (&key name content sig before-fn)
  "Write NAME with CONTENT, call set-signature with SIG.
BEFORE-FN, if given, runs with the file path first.  Return
(RESULT FILES BYTES-BEFORE BYTES-AFTER)."
  (let* ((dir (file-name-as-directory (make-temp-file "rsig-set-" t)))
         (file (expand-file-name name dir))
         (denote-directory dir)
         (denote-org-front-matter test-rsigc/declared-template))
    (unwind-protect
        (progn
          (with-temp-file file (insert content))
          (when before-fn (funcall before-fn file))
          (let* ((before (test-rsigc/bytes file))
                 (result (cl-letf (((symbol-function 'agent-server--path-allowed-p)
                                    #'ignore))
                           (agent-denote-set-signature "20261201T110001" sig)))
                 (files (directory-files dir nil "\\`[^.].*\\.org\\'")))
            (list result files before
                  (test-rsigc/bytes (expand-file-name (car files) dir)))))
      (when-let* ((buf (find-buffer-visiting file)))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf))
      (delete-directory dir t))))

(defun test-rsigc/fm-sig-lines (bytes)
  (seq-filter (lambda (l) (string-prefix-p "#+signature:" l))
              (split-string (decode-coding-string bytes 'utf-8) "\n")))

(ert-deftest test-rsigc/set-signature-add-change-remove ()
  ;; add on an unsigned note
  (pcase-let ((`(,r ,files ,_ ,after)
               (test-rsigc/set-sig :name "20261201T110001--ejemplo__meta.org"
                                   :content (concat test-rsigc/fm-head "\nbody\n")
                                   :sig "1j2a")))
    (should (string-prefix-p "OK:" r))
    (should (equal files '("20261201T110001==1j2a--ejemplo__meta.org")))
    (should (equal (test-rsigc/fm-sig-lines after) '("#+signature:  1j2a"))))
  ;; change: file name and front matter move together
  (pcase-let ((`(,r ,files ,_ ,after)
               (test-rsigc/set-sig :name "20261201T110001==1j2a--ejemplo__meta.org"
                                   :content (concat test-rsigc/fm-head "#+signature:  1j2a\n\nbody\n")
                                   :sig "9z")))
    (should (string-prefix-p "OK:" r))
    (should (equal files '("20261201T110001==9z--ejemplo__meta.org")))
    (should (equal (test-rsigc/fm-sig-lines after) '("#+signature:  9z"))))
  ;; remove with ""
  (pcase-let ((`(,r ,files ,_ ,after)
               (test-rsigc/set-sig :name "20261201T110001==1j2a--ejemplo__meta.org"
                                   :content (concat test-rsigc/fm-head "#+signature:  1j2a\n\nbody\n")
                                   :sig "")))
    (should (string-prefix-p "OK:" r))
    (should (equal files '("20261201T110001--ejemplo__meta.org")))
    (should (null (test-rsigc/fm-sig-lines after)))
    (should (string-match-p "body" (decode-coding-string after 'utf-8)))))

(ert-deftest test-rsigc/set-signature-syncs-filename-only-and-conflict ()
  ;; pre-transition note: signature only in the file name
  (pcase-let ((`(,r ,files ,before ,after)
               (test-rsigc/set-sig :name "20261201T110001==1j2a--ejemplo__meta.org"
                                   :content (concat test-rsigc/fm-head "\nbody\n")
                                   :sig "1j2a")))
    (should (string-prefix-p "OK:" r))
    (should (equal files '("20261201T110001==1j2a--ejemplo__meta.org")))
    (should (equal (replace-regexp-in-string "#\\+signature:  1j2a\n" "" after) before)))
  ;; front matter disagreed: an explicit value settles both sides
  (pcase-let ((`(,r ,files ,_ ,after)
               (test-rsigc/set-sig :name "20261201T110001==1j2a--ejemplo__meta.org"
                                   :content (concat test-rsigc/fm-head "#+signature:  9z\n\nbody\n")
                                   :sig "1j2a")))
    (should (string-prefix-p "OK:" r))
    (should (equal files '("20261201T110001==1j2a--ejemplo__meta.org")))
    (should (equal (test-rsigc/fm-sig-lines after) '("#+signature:  1j2a")))))

(ert-deftest test-rsigc/set-signature-refusals-write-nothing ()
  (let ((name "20261201T110001==1j2a--ejemplo__meta.org"))
    ;; wrong type
    (should-error (agent-denote-set-signature "20261201T110001" 42))
    ;; duplicate header lines
    (pcase-let ((`(,r ,files ,before ,after)
                 (test-rsigc/set-sig
                  :name name
                  :content (concat test-rsigc/fm-head "#+signature:  1j2a\n#+signature:  9z\n\nbody\n")
                  :sig "7")))
      (should (string-match-p "\\`SKIP: .*several #\\+signature" r))
      (should (equal files (list name)))
      (should (equal before after)))
    ;; unsaved edits in a visiting buffer
    (pcase-let ((`(,r ,files ,before ,after)
                 (test-rsigc/set-sig
                  :name name
                  :content (concat test-rsigc/fm-head "#+signature:  1j2a\n\nbody\n")
                  :sig "7"
                  :before-fn (lambda (f)
                               (with-current-buffer (find-file-noselect f)
                                 (goto-char (point-max))
                                 (insert "unsaved\n"))))))
      (should (string-match-p "\\`SKIP: .*unsaved edits" r))
      (should (equal files (list name)))
      (should (equal before after)))))

(ert-deftest test-rsigc/set-signature-refuses-side-effects ()
  "Denote's rename would also rewrite title/date here: refuse, touch nothing."
  ;; front-matter title disagrees with the file name
  (pcase-let ((`(,r ,files ,before ,after)
               (test-rsigc/set-sig
                :name "20261201T110001==1j2a--ejemplo__meta.org"
                :content "#+title:      otro\n#+filetags:   :meta:\n#+date:       [2026-12-01 Tue 11:00]\n#+identifier: 20261201T110001\n\nbody\n"
                :sig "9z")))
    (should (string-match-p "\\`SKIP: .*file-name title.*no changes written" r))
    (should (equal files '("20261201T110001==1j2a--ejemplo__meta.org")))
    (should (equal before after)))
  ;; no #+date line: Denote would add one besides the signature
  (pcase-let ((`(,r ,files ,before ,after)
               (test-rsigc/set-sig
                :name "20261201T110001==1j2a--ejemplo__meta.org"
                :content "#+title:      ejemplo\n#+filetags:   :meta:\n#+identifier: 20261201T110001\n\nbody\n"
                :sig "9z")))
    (should (string-match-p "\\`SKIP: .*contents beyond.*no changes written" r))
    (should (equal files '("20261201T110001==1j2a--ejemplo__meta.org")))
    (should (equal before after))))

(ert-deftest test-rsigc/set-signature-unknown-template-refuses ()
  (cl-letf (((symbol-function 'denote--get-front-matter-components-order) nil))
    (pcase-let ((`(,r ,_ ,before ,after)
                 (test-rsigc/set-sig :name "20261201T110001--ejemplo__meta.org"
                                     :content (concat test-rsigc/fm-head "\nbody\n")
                                     :sig "1j2a")))
      (should (string-match-p "\\`SKIP: .*cannot determine" r))
      (should (equal before after)))))

(ert-deftest test-rsigc/set-signature-path-guard-before-reading ()
  (let* ((dir (file-name-as-directory (make-temp-file "rsig-guard-" t)))
         (file (expand-file-name "20261201T110001--ejemplo__meta.org" dir))
         (denote-directory dir)
         (read-called nil))
    (unwind-protect
        (progn
          (with-temp-file file (insert test-rsigc/fm-head "\nbody\n"))
          (cl-letf (((symbol-function 'agent-server--path-allowed-p)
                     (lambda (&rest _) (error "ACCESS DENIED")))
                    ((symbol-function 'agent-server--header-signature-count)
                     (lambda (&rest _) (setq read-called t) 0)))
            (should-error (agent-denote-set-signature "20261201T110001" "1j2a")))
          (should-not read-called))
      (delete-directory dir t))))

(provide 'agent-rename-signature-integration)
;;; agent-rename-signature-integration.el ends here
