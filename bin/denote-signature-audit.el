;;; $DOOMDIR/bin/denote-signature-audit.el --- Read-only signature migration audit -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Junghan Kim

;; Author: Junghan Kim <junghanacs@gmail.com>
;; URL: https://github.com/junghan0611/doomemacs-config

;;; Commentary:

;; Issue #11, standard-front-matter transition.  Two entry points:
;; `denote-signature-audit-batch' (step b, dry run) is READ-ONLY on the corpus;
;; `denote-signature-audit-apply-batch' (step c) writes, under the guards
;; described in § Apply below.
;;
;; For every Org note under ROOT whose file name carries a Denote signature
;; (`==SIG'), it reports:
;;
;;   state  — the note's `#+signature:' in its leading `#+KEY:' header:
;;            missing / empty / match / conflict; ambiguous when the header
;;            has several, or none while the body has one (Denote reads the
;;            first match anywhere); no-fm when there is no front matter.
;;   sim    — only for `missing': the would-be migration replayed on a COPY
;;            in a fresh temp directory, using Denote's own API
;;            `(denote-rename-file COPY 'keep-current 'keep-current SIG
;;            'keep-current 'keep-current)' under GLG's template with its
;;            signature line (added to the SSOT itself after this ran).  `ok' means the copy kept its exact file name
;;            and its bytes differ from the original by exactly the one added
;;            `#+signature:' line.  Anything else is named (`path-changed',
;;            `bytes-changed', `error') and must not be migrated by the API.
;;
;; `denote-rename-file' also re-derives title, keywords and date, so a note
;; whose front matter disagrees with its file name in any of those would be
;; rewritten — that is exactly what the copy replay exists to catch before
;; any original is touched.
;;
;; Scope: regular files only.  Symlinked files and directories are not
;; followed (`directory-files-recursively' INCLUDE-SYMLINKS nil) and `.git'
;; plus `denote-excluded-directories-regexp' are skipped.
;;
;; Usage:
;;   emacs -Q --batch -L <path-to>/denote -l bin/denote-signature-audit.el \
;;     -f denote-signature-audit-batch [ROOT]      ; default ~/org/
;;
;; Output: TSV (relative-path, state, sim, detail) then a summary line.  It
;; contains personal file names: keep it local, never paste it publicly.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'denote)

;;;; Template used for the replay

(defvar denote-signature-audit--root-dir
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name)))))

(load (expand-file-name "lisp/workflow-shared.el" denote-signature-audit--root-dir)
      nil t)

(defun denote-signature-audit--declared-template ()
  "GLG's SSOT Org template with a signature line after the identifier.
Idempotent: once the SSOT itself declares `#+signature:' (after the
transition), it is returned unchanged rather than given a second line."
  (let ((tpl my/denote-org-front-matter))
    (cond
     ((string-match-p "^#\\+signature:" tpl) tpl)
     ((string-match-p "^#\\+identifier: %4\\$s\n" tpl)
      (replace-regexp-in-string "^#\\+identifier: %4\\$s\n"
                                "#+identifier: %4$s\n#+signature:  %5$s\n"
                                tpl t t))
     (t (error "SSOT template has no identifier line to anchor the signature")))))

;;;; Classification

(defun denote-signature-audit--bytes (file)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defconst denote-signature-audit--signature-re
  "^#\\+signature\\s-*:[ \t]*\\(.*?\\)[ \t]*$"
  "A `#+signature:' line, with the same key regexp Denote uses for Org.")

(defun denote-signature-audit--goto-header-start ()
  "Move to the first `#+KEY:' line, past a file-level property drawer.
Measured 2026-12-13: 34 signed notes open with a `:PROPERTIES:' drawer
(gptel session state) before `#+title:'."
  (goto-char (point-min))
  (when (looking-at ":PROPERTIES:[ \t]*$")
    (if (re-search-forward "^:END:[ \t]*$" nil t)
        (forward-line 1)
      (goto-char (point-min)))))

(defun denote-signature-audit--header-end ()
  "End of the leading run of `#+KEY:' lines in the current buffer.
Denote itself has no front-matter boundary: its retrievers take the first
key match anywhere in the file.  The audit uses this header run instead, so a
`#+signature:' in a source block or body is not mistaken for front matter."
  (save-excursion
    (denote-signature-audit--goto-header-start)
    (while (and (not (eobp)) (looking-at "#\\+[[:alnum:]_-]+:"))
      (forward-line 1))
    (point)))

(defun denote-signature-audit--count (re beg end)
  "Number of matches of RE between BEG and END."
  (save-excursion
    (goto-char beg)
    (let ((n 0))
      (while (re-search-forward re end t) (cl-incf n))
      n)))

(defun denote-signature-audit--insert (file snap)
  "Insert FILE's text: from SNAP (raw bytes) when given, else from disk."
  (if snap
      (insert (decode-coding-string snap 'utf-8))
    (insert-file-contents file)))

(defun denote-signature-audit--state (file fn-sig &optional snap)
  "Classify the `#+signature:' of FILE against file-name signature FN-SIG.
Return (STATE . DETAIL).  STATE is `missing', `empty', `match', `conflict',
`ambiguous' (several header lines, or none in the header while Denote would
pick one up from the body), or `no-fm' (no front-matter component at all)."
  (with-temp-buffer
    (denote-signature-audit--insert file snap)
    (let* ((type (denote-filetype-heuristics file))
           (start (save-excursion (denote-signature-audit--goto-header-start) (point)))
           (end (denote-signature-audit--header-end))
           (in-header (denote-signature-audit--count
                       denote-signature-audit--signature-re start end))
           (in-drawer (denote-signature-audit--count
                       denote-signature-audit--signature-re (point-min) start))
           (in-body (denote-signature-audit--count
                     denote-signature-audit--signature-re end (point-max))))
      (cond
       ((null (denote--get-front-matter-components-order
               (buffer-substring-no-properties start end) type))
        (cons 'no-fm nil))
       ((> in-drawer 0) (cons 'ambiguous "signature line inside the property drawer"))
       ((> in-header 1)
        (cons 'ambiguous (format "duplicate: %d header lines" in-header)))
       ((and (zerop in-header) (> in-body 0))
        (cons 'ambiguous (format "body-only: %d line(s) Denote would read" in-body)))
       ((zerop in-header) (cons 'missing nil))
       (t
        (goto-char start)
        (re-search-forward denote-signature-audit--signature-re end)
        (let ((v (match-string 1)))
          (cond ((string-empty-p v) (cons 'empty nil))
                ((equal (denote-sluggify-signature v) fn-sig) (cons 'match nil))
                (t (cons 'conflict nil)))))))))

(defun denote-signature-audit--replay (file fn-sig &optional snap)
  "Replay the migration of FILE on a copy.  Return (SIM . DETAIL).
The copy is written from SNAP (raw bytes) when given, so the replay judges
exactly the bytes the apply step will later compare against."
  (let* ((dir (file-name-as-directory (make-temp-file "sig-audit-" t)))
         (name (file-name-nondirectory file))
         (copy (expand-file-name name dir))
         (denote-directory dir)
         (denote-org-front-matter (denote-signature-audit--declared-template))
         (denote-rename-confirmations nil)
         (denote-save-buffers t)
         (denote-kill-buffers t)
         (denote-file-has-backlinks-function #'ignore)
         ;; The copy is visited to rewrite it: never run its local variables
         ;; or modes (`eval:' forms included) from an audit.
         (enable-local-variables nil)
         (enable-dir-local-variables nil))
    (unwind-protect
        (condition-case err
            (progn
              (if snap
                  (let ((coding-system-for-write 'no-conversion))
                    (with-temp-file copy
                      (set-buffer-multibyte nil)
                      (insert snap)))
                (copy-file file copy))
              (let* ((before (denote-signature-audit--bytes copy))
                     (_ (denote-rename-file copy 'keep-current 'keep-current
                                            fn-sig 'keep-current 'keep-current))
                     (files (directory-files dir nil "\\`[^.]")))
                (if (not (equal files (list name)))
                    (cons 'path-changed (format "%s" (car files)))
                  (let* ((after (denote-signature-audit--bytes copy))
                         (line (encode-coding-string
                                (format "#+signature:  %s\n" fn-sig) 'utf-8))
                         (pos (string-search line after))
                         (without (and pos (concat (substring after 0 pos)
                                                   (substring after (+ pos (length line)))))))
                    (if (and without (equal without before))
                        (cons 'ok nil)
                      (cons 'bytes-changed
                            (format "%+d bytes" (- (length after) (length before)))))))))
          (error (cons 'error (error-message-string err))))
      (delete-directory dir t))))

(defun denote-signature-audit--files (root)
  "Signed Org notes under ROOT; regular files only, symlinks not followed."
  (let ((excluded (and (boundp 'denote-excluded-directories-regexp)
                       denote-excluded-directories-regexp)))
    (seq-filter
     (lambda (f)
       (and (file-regular-p f)
            (not (file-symlink-p f))
            (not (string-match-p "/\\.git/" f))
            (not (and excluded (string-match-p excluded (file-name-directory f))))
            (denote-retrieve-filename-signature f)))
     (directory-files-recursively root "==.*\\.org\\'" nil nil nil))))

(defun denote-signature-audit (root &optional snapshots)
  "Audit ROOT.  Return a list of (FILE STATE SIM DETAIL).
SNAPSHOTS, an alist FILE → raw bytes, makes classification and replay read
those bytes instead of the disk.  Denote may visit originals to read them;
never run their local variables."
  (let ((enable-local-variables nil)
        (enable-dir-local-variables nil))
    (mapcar
     (lambda (f)
       (let* ((sig (denote-retrieve-filename-signature f))
              (snap (cdr (assoc f snapshots)))
              (st (denote-signature-audit--state f sig snap))
              (sim (if (eq (car st) 'missing)
                       (denote-signature-audit--replay f sig snap)
                     (cons '- (cdr st)))))
         (list f (car st) (car sim) (cdr sim))))
     (denote-signature-audit--files root))))

(defun denote-signature-audit-batch ()
  "Batch entry: audit the root given on the command line (default ~/org/)."
  (let* ((root (file-name-as-directory
                (expand-file-name (or (car command-line-args-left) "~/org/"))))
         (rows (denote-signature-audit root))
         (count (lambda (key val)
                  (cl-count-if (lambda (r) (eq (nth key r) val)) rows))))
    (setq command-line-args-left nil)
    (dolist (r rows)
      (princ (format "%s\t%s\t%s\t%s\n"
                     (file-relative-name (nth 0 r) root)
                     (nth 1 r) (nth 2 r) (or (nth 3 r) ""))))
    (princ (format "# total=%d missing=%d empty=%d match=%d conflict=%d ambiguous=%d no-fm=%d | sim ok=%d path-changed=%d bytes-changed=%d error=%d\n"
                   (length rows)
                   (funcall count 1 'missing) (funcall count 1 'empty)
                   (funcall count 1 'match) (funcall count 1 'conflict)
                   (funcall count 1 'ambiguous) (funcall count 1 'no-fm)
                   (funcall count 2 'ok) (funcall count 2 'path-changed)
                   (funcall count 2 'bytes-changed) (funcall count 2 'error)))))

;;;; Apply — write the signature line into each `missing' note
;;
;; Approved by GLG 2026-12-13 for issue #11.  Only `missing' notes are
;; touched; every other state is reported and left alone.  Per note:
;;
;;   method  `api'    — replay was `ok': Denote's own `denote-rename-file'
;;           `insert' — replay drifted (title/keywords/date would also be
;;                      rewritten): insert the one line after `#+identifier:',
;;                      never renaming or normalising anything else.
;;   guards  the sha256 taken at audit time must still hold (concurrent
;;           edit), no Emacs lock file `.#NAME' may exist (an unsaved buffer
;;           somewhere), and the original is copied to BACKUP first.
;;   check   path unchanged, and the bytes equal the original with exactly
;;           one `#+signature:  SIG' line added.  A failed check restores the
;;           backup and aborts the whole run.
;;
;; The repository precondition (clean git tree at an expected HEAD) is checked
;; by `denote-signature-audit-apply-batch' before anything else.

(defun denote-signature-audit--sha (file)
  (secure-hash 'sha256 (denote-signature-audit--bytes file)))

(defun denote-signature-audit--one-line-added-p (before after line)
  "Non-nil when AFTER is BEFORE with exactly one LINE inserted."
  (let ((pos (string-search line after)))
    (and pos
         (not (string-search line after (1+ pos)))
         (not (string-search line before))
         (equal before (concat (substring after 0 pos)
                               (substring after (+ pos (length line))))))))

(defun denote-signature-audit--insert-line (file line)
  "Insert LINE after the header's `#+identifier:' line of FILE, bytes-exact."
  (let ((coding-system-for-read 'no-conversion)
        (coding-system-for-write 'no-conversion))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (denote-signature-audit--goto-header-start)
      (let ((done nil))
        (while (and (not done) (not (eobp)) (looking-at "#\\+[[:alnum:]_-]+:"))
          (if (looking-at "#\\+identifier\\s-*:")
              (progn (forward-line 1)
                     (insert line)
                     (setq done t))
            (forward-line 1)))
        (unless done
          (error "No #+identifier: line in the header of %s" file)))
      (let ((write-region-annotate-functions nil)
            (write-region-post-annotation-function nil))
        (write-region (point-min) (point-max) file nil 'silent)))))

(defun denote-signature-audit--apply-one (file sig sim sha backup-root root)
  "Migrate FILE (signature SIG, replay result SIM, audit-time SHA).
Return the method used.  Signal an error after restoring on any failure."
  (let* ((rel (file-relative-name file root))
         (backup (expand-file-name rel backup-root))
         (lock (expand-file-name (concat ".#" (file-name-nondirectory file))
                                 (file-name-directory file)))
         (line (encode-coding-string (format "#+signature:  %s\n" sig) 'utf-8)))
    (when (or (file-exists-p lock) (file-symlink-p lock))
      (error "Lock file present (unsaved buffer?): %s" rel))
    (unless (equal (denote-signature-audit--sha file) sha)
      (error "Changed since the audit: %s" rel))
    (make-directory (file-name-directory backup) t)
    (copy-file file backup nil t t t)
    (let ((before (denote-signature-audit--bytes file))
          (listing (directory-files (file-name-directory file) t))
          (method (if (eq sim 'ok) 'api 'insert))
          (new-name nil))
      (condition-case err
          (progn
            (if (eq method 'api)
                (let ((denote-directory root)
                      (denote-org-front-matter (denote-signature-audit--declared-template))
                      (denote-rename-confirmations nil)
                      (denote-save-buffers t)
                      (denote-kill-buffers t))
                  (setq new-name
                        (denote-rename-file file 'keep-current 'keep-current
                                            sig 'keep-current 'keep-current)))
              (denote-signature-audit--insert-line file line))
            (unless (file-exists-p file)
              (error "path changed"))
            (unless (denote-signature-audit--one-line-added-p
                     before (denote-signature-audit--bytes file) line)
              (error "bytes differ beyond the one signature line"))
            method)
        (error
         ;; Restore.  Delete nothing we cannot prove is our own output: only
         ;; the path Denote returned, when it differs from FILE, did not
         ;; exist before, and FILE itself is gone (i.e. it was a rename).
         (let ((ours (and new-name
                          (not (equal (expand-file-name new-name) file))
                          (file-exists-p new-name)
                          (not (member (expand-file-name new-name) listing))
                          (not (file-exists-p file))
                          (expand-file-name new-name))))
           (when (and (not (file-exists-p file)) (not ours))
             (error "%s: %s — original path gone and the result is unidentified; nothing deleted, backup kept at %s; run aborted"
                    rel (error-message-string err) backup))
           (when ours (delete-file ours))
           (copy-file backup file t t t t)
           (error "%s: %s — restored from backup%s, run aborted"
                  rel (error-message-string err)
                  (if ours (format " (removed own rename result %s)"
                                   (file-name-nondirectory ours))
                    ""))))))))

(defun denote-signature-audit-apply (root backup-root)
  "Audit ROOT, then migrate every `missing' note.  Return (APPLIED . SKIPPED).
APPLIED is a list of (FILE METHOD), SKIPPED of (FILE STATE)."
  (let* ((enable-local-variables nil)
         (enable-dir-local-variables nil)
         ;; Snapshot every candidate BEFORE the (long) audit; the audit reads
         ;; these bytes, and each write is gated on the disk still matching.
         (candidates (denote-signature-audit--files root))
         (snapshots (mapcar (lambda (f) (cons f (denote-signature-audit--bytes f)))
                            candidates))
         (shas (mapcar (lambda (c) (cons (car c) (secure-hash 'sha256 (cdr c))))
                       snapshots))
         (rows (denote-signature-audit root snapshots))
         applied skipped)
    (unless (equal (denote-signature-audit--files root) candidates)
      (error "The set of signed notes changed during the audit; nothing written"))
    (dolist (r rows)
      (pcase-let ((`(,file ,state ,sim ,_) r))
        (if (eq state 'missing)
            (push (list file (denote-signature-audit--apply-one
                              file (denote-retrieve-filename-signature file) sim
                              (cdr (assoc file shas)) backup-root root))
                  applied)
          (push (list file state) skipped))))
    (cons (nreverse applied) (nreverse skipped))))

(defun denote-signature-audit-apply-batch ()
  "Batch entry: ROOT EXPECTED-HEAD BACKUP-DIR.
Refuses unless ROOT is a git work tree with a clean status at EXPECTED-HEAD
and BACKUP-DIR does not exist yet."
  (pcase-let ((`(,root ,head ,backup) command-line-args-left))
    (setq command-line-args-left nil)
    (unless (and root head backup) (error "Usage: ROOT EXPECTED-HEAD BACKUP-DIR"))
    (let* ((root (file-name-as-directory (file-truename (expand-file-name root))))
           (backup (file-name-as-directory (expand-file-name backup)))
           (default-directory root))
      (unless (equal (denote-signature-audit--git root "rev-parse" "HEAD") head)
        (error "HEAD is not %s" head))
      (unless (string-empty-p (denote-signature-audit--git root "status" "--porcelain"))
        (error "Work tree is not clean"))
      (when (file-exists-p backup) (error "Backup dir already exists: %s" backup))
      (when (string-prefix-p root (file-name-as-directory
                                   (file-truename (file-name-directory
                                                   (directory-file-name backup)))))
        (error "Backup dir must be outside ROOT: %s" backup))
      (make-directory backup t)
      (denote-signature-audit--apply-report root backup))))

(defun denote-signature-audit--git (dir &rest args)
  "Run git ARGS in DIR; return trimmed stdout, or signal unless exit 0."
  (with-temp-buffer
    (let* ((default-directory dir)
           (status (apply #'call-process "git" nil (list t nil) nil args)))
      (unless (eql status 0)
        (error "git %s failed (exit %s)" (string-join args " ") status))
      (string-trim (buffer-string)))))

(defun denote-signature-audit--apply-report (root backup)
  "Apply under ROOT with BACKUP and print the per-file report."
    (pcase-let ((`(,applied . ,skipped) (denote-signature-audit-apply root backup)))
      (dolist (a applied)
        (princ (format "applied\t%s\t%s\n" (file-relative-name (car a) root) (cadr a))))
      (dolist (s skipped)
        (princ (format "skipped\t%s\t%s\n" (file-relative-name (car s) root) (cadr s))))
      (princ (format "# applied=%d (api=%d insert=%d) skipped=%d backup=%s\n"
                     (length applied)
                     (cl-count 'api applied :key #'cadr)
                     (cl-count 'insert applied :key #'cadr)
                     (length skipped) backup))))

(provide 'denote-signature-audit)
;;; denote-signature-audit.el ends here
