;;; denote-signature-audit-integration.el --- Tier C: signature audit fixtures -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Junghan Kim

;; Author: Junghan Kim <junghanacs@gmail.com>
;; URL: https://github.com/junghan0611/doomemacs-config

;;; Commentary:

;; Tier C, opt-in (issue #11).  Synthetic fixtures for the read-only audit in
;; bin/denote-signature-audit.el, against the installed Denote.  Every case
;; lives in a fresh temporary directory; no personal note is opened.
;;
;;   emacs -Q --batch -L ~/.config/emacs/.local/straight/repos/denote \
;;     -l tests/test-helper.el -l tests/denote-signature-audit-integration.el \
;;     -f ert-run-tests-batch-and-exit
;;
;; Denote missing is a hard error, not a skip.

;;; Code:

(require 'test-helper)
(require 'cl-lib)
(require 'denote)                       ; deliberately not guarded

(load (expand-file-name
       "bin/denote-signature-audit.el"
       (file-name-directory
        (directory-file-name
         (file-name-directory (or load-file-name buffer-file-name)))))
      nil t)

(defconst test-sigaudit/header
  "#+title:      ejemplo\n#+filetags:   :meta:\n#+date:       [2026-12-01 Tue 11:00]\n#+identifier: 20261201T110001\n")

(defun test-sigaudit/run (cases)
  "CASES is a list of (NAME . CONTENT).  Audit them; return alist NAME → row."
  (let ((dir (file-name-as-directory (make-temp-file "sigaudit-" t))))
    (unwind-protect
        (progn
          (pcase-dolist (`(,name . ,content) cases)
            (with-temp-file (expand-file-name name dir) (insert content)))
          (let ((sums (mapcar (lambda (c)
                                (denote-signature-audit--bytes
                                 (expand-file-name (car c) dir)))
                              cases))
                (rows (denote-signature-audit dir)))
            ;; The audit is read-only: every original is byte-identical after.
            (should (equal sums (mapcar (lambda (c)
                                          (denote-signature-audit--bytes
                                           (expand-file-name (car c) dir)))
                                        cases)))
            (mapcar (lambda (r) (cons (file-name-nondirectory (car r)) (cdr r)))
                    rows)))
      (delete-directory dir t))))

(defun test-sigaudit/name (n &optional title)
  (format "2026120%dT110001==1j2a--%s__meta.org" n (or title "ejemplo")))

(ert-deftest test-sigaudit/states ()
  (let* ((cases
          `((,(test-sigaudit/name 1) . ,(concat test-sigaudit/header "\nbody\n"))
            (,(test-sigaudit/name 2) . ,(concat test-sigaudit/header "#+signature:\n\nbody\n"))
            (,(test-sigaudit/name 3) . ,(concat test-sigaudit/header "#+signature:  1j2a\n\nbody\n"))
            (,(test-sigaudit/name 4) . ,(concat test-sigaudit/header "#+signature:  9z\n\nbody\n"))
            ;; duplicate field in the header
            (,(test-sigaudit/name 5)
             . ,(concat test-sigaudit/header "#+signature:  1j2a\n#+signature:  9z\n\nbody\n"))
            ;; header has none, but an example in a src block — Denote reads it
            (,(test-sigaudit/name 6)
             . ,(concat test-sigaudit/header
                        "\n* ex\n#+begin_src org\n#+signature:  9z\n#+end_src\n"))
            ;; header has one, body example as well — header decides
            (,(test-sigaudit/name 7)
             . ,(concat test-sigaudit/header "#+signature:  1j2a\n"
                        "\n#+begin_src org\n#+signature:  9z\n#+end_src\n"))
            ;; no front matter at all
            (,(test-sigaudit/name 8) . "* only a heading\nbody\n")
            ;; file-level property drawer before the header (gptel notes)
            (,(test-sigaudit/name 9)
             . ,(concat ":PROPERTIES:\n:GPTEL_MODEL: x\n:END:\n" test-sigaudit/header "\nbody\n"))))
         (rows (test-sigaudit/run cases))
         (state (lambda (n) (nth 1 (assoc (test-sigaudit/name n) rows)))))
    (should (eq (funcall state 1) 'missing))
    (should (eq (funcall state 2) 'empty))
    (should (eq (funcall state 3) 'match))
    (should (eq (funcall state 4) 'conflict))
    (should (eq (funcall state 5) 'ambiguous))
    (should (string-match-p "duplicate: 2"
                            (nth 3 (assoc (test-sigaudit/name 5) rows))))
    (should (eq (funcall state 6) 'ambiguous))
    (should (string-match-p "body-only"
                            (nth 3 (assoc (test-sigaudit/name 6) rows))))
    (should (eq (funcall state 7) 'match))
    (should (eq (funcall state 8) 'no-fm))
    (should (eq (funcall state 9) 'missing))
    ;; Only `missing' is replayed.
    (dolist (n '(2 3 4 5 6 7 8))
      (should (eq (nth 2 (assoc (test-sigaudit/name n) rows)) '-)))))

(ert-deftest test-sigaudit/replay-ok-and-drift ()
  (let* ((cases
          `((,(test-sigaudit/name 1) . ,(concat test-sigaudit/header "\nbody\n"))
            ;; FM title differs from the file name: the API would rename it
            (,(test-sigaudit/name 2)
             . "#+title:      otro\n#+filetags:   :meta:\n#+date:       [2026-12-02 Wed 11:00]\n#+identifier: 20261202T110001\n\nbody\n")
            ;; no #+date line: the API would add one besides the signature
            (,(test-sigaudit/name 3)
             . "#+title:      ejemplo\n#+filetags:   :meta:\n#+identifier: 20261203T110001\n\nbody\n")))
         (rows (test-sigaudit/run cases)))
    (should (eq (nth 2 (assoc (test-sigaudit/name 1) rows)) 'ok))
    (should (eq (nth 2 (assoc (test-sigaudit/name 2) rows)) 'path-changed))
    (should (eq (nth 2 (assoc (test-sigaudit/name 3) rows)) 'bytes-changed))))

(ert-deftest test-sigaudit/declared-template-idempotent ()
  (let ((once (denote-signature-audit--declared-template)))
    (should (= 1 (cl-count-if (lambda (l) (string-prefix-p "#+signature:" l))
                              (split-string once "\n"))))
    ;; After the transition the SSOT already declares it: no second line.
    (let ((my/denote-org-front-matter once))
      (should (equal (denote-signature-audit--declared-template) once)))
    (let ((my/denote-org-front-matter "#+title: %1$s\n"))
      (should-error (denote-signature-audit--declared-template)))))

;;;; Apply

(defun test-sigaudit/git-repo (cases)
  "Fresh git repo holding CASES ((NAME . CONTENT) ...), committed.  Return dir."
  (let ((dir (file-name-as-directory (make-temp-file "sigapply-" t))))
    (pcase-dolist (`(,name . ,content) cases)
      (with-temp-file (expand-file-name name dir) (insert content)))
    (let ((default-directory dir))
      (dolist (args '(("init" "-q") ("add" ".")
                      ("-c" "user.name=t" "-c" "user.email=t@t" "commit" "-qm" "fixture")))
        (should (zerop (apply #'call-process "git" nil nil nil args)))))
    dir))

(defun test-sigaudit/files (dir)
  (directory-files dir nil "\\`[^.].*\\.org\\'"))

(ert-deftest test-sigaudit/apply-api-and-insert ()
  (let* ((ok (test-sigaudit/name 1))
         (drift (test-sigaudit/name 2))
         (nodate (test-sigaudit/name 3))
         (match (test-sigaudit/name 4))
         (drawer (test-sigaudit/name 5))
         (cases `((,ok . ,(concat test-sigaudit/header "\nbody\n"))
                  (,drawer . ,(concat ":PROPERTIES:\n:GPTEL_MODEL: x\n:END:\n"
                                      (replace-regexp-in-string "20261201" "20261205" test-sigaudit/header)
                                      "\nbody\n"))
                  (,drift . "#+title:      otro\n#+filetags:   :meta:\n#+date:       [2026-12-02 Wed 11:00]\n#+identifier: 20261202T110001\n\nbody\n")
                  (,nodate . "#+title:      ejemplo\n#+filetags:   :meta:\n#+identifier: 20261203T110001\n\nbody\n")
                  (,match . ,(concat test-sigaudit/header "#+signature:  1j2a\n\nbody\n"))))
         (dir (test-sigaudit/git-repo cases))
         (backup (file-name-as-directory (make-temp-file "sigbackup-" t))))
    (unwind-protect
        (pcase-let ((`(,applied . ,skipped) (denote-signature-audit-apply dir backup)))
          (should (equal (mapcar (lambda (a) (cons (file-name-nondirectory (car a)) (cadr a)))
                                 applied)
                         `((,ok . api) (,drift . insert) (,nodate . insert)
                           (,drawer . ,(alist-get drawer (mapcar (lambda (a) (cons (file-name-nondirectory (car a)) (cadr a))) applied) nil nil #'equal)))))
          (should (equal (mapcar (lambda (x) (file-name-nondirectory (car x))) skipped)
                         (list match)))
          ;; No path moved, and every touched file is +1/-0 in git.
          (should (equal (test-sigaudit/files dir) (sort (mapcar #'car cases) #'string<)))
          (let ((default-directory dir))
            (should (equal (string-trim (shell-command-to-string "git diff --numstat | sort"))
                           (string-join (sort (mapcar (lambda (n) (format "1\t0\t%s" n))
                                                      (list ok drift nodate drawer))
                                              #'string<)
                                        "\n"))))
          ;; A second audit finds them all in agreement.
          (should (cl-every (lambda (r) (eq (nth 1 r) 'match)) (denote-signature-audit dir)))
          ;; Backups hold the originals.
          (should (equal (denote-signature-audit--bytes (expand-file-name drift backup))
                         (encode-coding-string (cdr (assoc drift cases)) 'utf-8))))
      (delete-directory dir t)
      (delete-directory backup t))))

(ert-deftest test-sigaudit/apply-aborts-on-lock-file ()
  (let* ((a (test-sigaudit/name 1))
         (cases `((,a . ,(concat test-sigaudit/header "\nbody\n"))))
         (dir (test-sigaudit/git-repo cases))
         (backup (file-name-as-directory (make-temp-file "sigbackup-" t))))
    (unwind-protect
        (progn
          (make-symbolic-link "user@host.1:1" (expand-file-name (concat ".#" a) dir))
          (should-error (denote-signature-audit-apply dir backup))
          (let ((default-directory dir))
            (should (string-empty-p (shell-command-to-string "git diff --stat")))))
      (delete-directory dir t)
      (delete-directory backup t))))

(ert-deftest test-sigaudit/apply-failure-restores-and-spares-strangers ()
  "A failed check restores the note and never deletes a file it did not make."
  (let* ((a (test-sigaudit/name 1))
         (cases `((,a . ,(concat test-sigaudit/header "\nbody\n"))))
         (dir (test-sigaudit/git-repo cases))
         (backup (file-name-as-directory (make-temp-file "sigbackup-" t)))
         (stranger (expand-file-name "20261209T090909--someone-else__meta.org" dir))
         (real-check (symbol-function 'denote-signature-audit--one-line-added-p)))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'denote-signature-audit--one-line-added-p)
                     (lambda (&rest args)
                       ;; another process drops a file meanwhile, then the check fails
                       (with-temp-file stranger (insert "#+title: x\n"))
                       (ignore (apply real-check args))
                       nil)))
            (should-error (denote-signature-audit-apply dir backup)))
          (should (file-exists-p stranger))
          (should (equal (denote-signature-audit--bytes (expand-file-name a dir))
                         (encode-coding-string (cdr (assoc a cases)) 'utf-8)))
          (should (file-exists-p (expand-file-name a backup))))
      (delete-directory dir t)
      (delete-directory backup t))))

(ert-deftest test-sigaudit/apply-detects-edit-during-audit ()
  (let* ((a (test-sigaudit/name 1))
         (cases `((,a . ,(concat test-sigaudit/header "\nbody\n"))))
         (dir (test-sigaudit/git-repo cases))
         (backup (file-name-as-directory (make-temp-file "sigbackup-" t)))
         (real-replay (symbol-function 'denote-signature-audit--replay)))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'denote-signature-audit--replay)
                     (lambda (file &rest rest)
                       (with-temp-buffer
                         (insert-file-contents file)
                         (goto-char (point-max))
                         (insert "edited by someone\n")
                         (write-region nil nil file nil 'silent))
                       (apply real-replay file rest))))
            (should-error (denote-signature-audit-apply dir backup)))
          ;; the concurrent edit survives; no signature line was written
          (let ((now (decode-coding-string
                      (denote-signature-audit--bytes (expand-file-name a dir)) 'utf-8)))
            (should (string-match-p "edited by someone" now))
            (should-not (string-match-p "#\\+signature" now))))
      (delete-directory dir t)
      (delete-directory backup t))))

(ert-deftest test-sigaudit/apply-aborts-when-candidates-change ()
  (let* ((a (test-sigaudit/name 1))
         (cases `((,a . ,(concat test-sigaudit/header "\nbody\n"))))
         (dir (test-sigaudit/git-repo cases))
         (backup (file-name-as-directory (make-temp-file "sigbackup-" t)))
         (real-replay (symbol-function 'denote-signature-audit--replay)))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'denote-signature-audit--replay)
                     (lambda (&rest args)
                       (with-temp-file (expand-file-name (test-sigaudit/name 2) dir)
                         (insert test-sigaudit/header))
                       (apply real-replay args))))
            (should-error (denote-signature-audit-apply dir backup)))
          (let ((default-directory dir))
            (should (string-empty-p (shell-command-to-string "git diff --stat")))))
      (delete-directory dir t)
      (delete-directory backup t))))

(ert-deftest test-sigaudit/git-helper-checks-exit-status ()
  (let ((dir (file-name-as-directory (make-temp-file "nogit-" t))))
    (unwind-protect
        (should-error (denote-signature-audit--git dir "rev-parse" "HEAD"))
      (delete-directory dir t))))

(provide 'denote-signature-audit-integration)
;;; denote-signature-audit-integration.el ends here
