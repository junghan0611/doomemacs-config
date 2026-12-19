;;; test-agent-org-dblock.el --- Agent dynamic block update tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Junghan Kim

;;; Commentary:

;; Issue #13: never save a partially regenerated file.  Exercise the shipping
;; RPC and its path/visit helpers with vanilla Org and temporary files only.

;;; Code:

(require 'test-helper)
(require 'cl-lib)
(require 'org)

(defvar agent-server-write-paths)
(defvar agent-server-dblock-paths)

;; Load the shipping definitions without booting a daemon or reading its config.
(with-temp-buffer
  (insert-file-contents
   (expand-file-name "../bin/agent-server.el" (file-name-directory load-file-name)))
  (goto-char (point-min))
  (while (re-search-forward
          "^(defun \\(agent-org-dblock-update\\|agent-server--\\(?:path-allowed-p\\|discard-visiting-buffer\\|find-file-fresh\\|update-dblocks\\)\\)\\_>"
          nil t)
    (goto-char (match-beginning 0))
    (eval (read (current-buffer)) t)))

(defun org-dblock-write:agent-test-success (_params)
  (insert "new α"))

(defun org-dblock-write:agent-test-throws (_params)
  (insert "partial β")
  (error "Synthetic writer failure"))

(defun org-dblock-write:agent-test-empty (_params)
  nil)

(defmacro test-dblock/with-file (contents &rest body)
  "Evaluate BODY with FILE visiting synthetic Org CONTENTS on demand."
  (declare (indent 1))
  `(test-helper/with-temp-dir
    (lambda (dir)
      (let* ((file (expand-file-name "sample.org" dir))
             (agent-server-write-paths nil)
             (agent-server-dblock-paths (list (file-name-as-directory dir)))
             (enable-local-variables nil)
             (make-backup-files nil)
             (create-lockfiles nil)
             (auto-save-default nil))
        (unwind-protect
            (progn
              (let ((coding-system-for-write 'utf-8-unix))
                (with-temp-file file (insert ,contents)))
              ,@body)
          (agent-server--discard-visiting-buffer file))))))

(defun test-dblock/bytes (file)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun test-dblock/call (file)
  "Run the actual RPC on FILE and return (RESPONSE SAVE-COUNT)."
  (let ((saves 0)
        (save (symbol-function 'save-buffer)))
    (cl-letf (((symbol-function 'save-buffer)
               (lambda (&rest args)
                 (cl-incf saves)
                 (apply save args))))
      (let ((response (agent-org-dblock-update file)))
        (should-not (find-buffer-visiting file))
        (list response saves)))))

(defun test-dblock/check-error (file diagnosis)
  (let* ((before (test-dblock/bytes file))
         (result (test-dblock/call file)))
    (should (equal (test-dblock/bytes file) before))
    (should (zerop (cadr result)))
    (should (string-prefix-p "ERROR:" (car result)))
    (should (string-match-p diagnosis (car result)))))

(ert-deftest test-dblock/missing-writer-does-not-save ()
  (test-dblock/with-file "#+BEGIN: agent-test-not-defined\nKeep 가.\n#+END:\n"
    (should-not (fboundp 'org-dblock-write:agent-test-not-defined))
    (test-dblock/check-error file "line 1.*agent-test-not-defined")))

(ert-deftest test-dblock/writer-error-does-not-save-partial-output ()
  (test-dblock/with-file "#+BEGIN: agent-test-throws\nKeep 가.\n#+END:\n"
    (test-dblock/check-error file "line 1.*Synthetic writer failure")))

(ert-deftest test-dblock/earlier-success-is-not-saved-after-failure ()
  (dolist (writer '("agent-test-throws" "agent-test-not-defined"))
    (test-dblock/with-file
        (format "#+BEGIN: agent-test-success\nold one\n#+END:\n#+BEGIN: %s\nold two\n#+END:\n" writer)
      (test-dblock/check-error file "line 4"))))

(ert-deftest test-dblock/retry-after-failure-saves-empty-and-nonempty-with-format ()
  (test-dblock/with-file
      (concat "#+title: 원본\n\n* Keep\n"
              "#+BEGIN: agent-test-success\nold one\n#+END:\n"
              "#+begin: agent-test-retry :fixture t\nold two\n#+end:\n"
              "\n* Tail\n  본문\n")
    (cl-letf (((symbol-function 'org-dblock-write:agent-test-retry)
               #'org-dblock-write:agent-test-throws))
      (test-dblock/check-error file "Synthetic writer failure"))
    (cl-letf (((symbol-function 'org-dblock-write:agent-test-retry)
               #'org-dblock-write:agent-test-empty))
      (pcase-let ((`(,response ,saves) (test-dblock/call file)))
        (should (string-prefix-p "OK:" response))
        (should (= saves 1))))
    (should (equal (test-dblock/bytes file)
                   (encode-coding-string
                    (concat "#+title: 원본\n\n* Keep\n"
                            "#+BEGIN: agent-test-success\nnew α\n#+END:\n"
                            "#+begin: agent-test-retry :fixture t\n\n#+end:\n"
                            "\n* Tail\n  본문\n")
                    'utf-8-unix)))))

(ert-deftest test-dblock/malformed-block-does-not-save ()
  (test-dblock/with-file
      "#+BEGIN: agent-test-success\nold one\n#+END:\n#+BEGIN: agent-test-empty\nold two\n"
    (test-dblock/check-error file "[Nn]ot terminated")))

(ert-deftest test-dblock/traversal-error-does-not-save ()
  (test-dblock/with-file "#+BEGIN: agent-test-success\nold\n#+END:\n"
    (cl-letf (((symbol-function 'org-map-dblocks)
               (lambda (&rest _) (error "Synthetic traversal failure"))))
      (test-dblock/check-error file "Synthetic traversal failure"))))

(ert-deftest test-dblock/quit-discards-visit-without-saving ()
  (test-dblock/with-file "#+BEGIN: agent-test-cancel\nold\n#+END:\n"
    (let ((before (test-dblock/bytes file)))
      (cl-letf (((symbol-function 'org-dblock-write:agent-test-cancel)
                 (lambda (_) (insert "partial") (signal 'quit nil))))
        (should (eq (condition-case nil (agent-org-dblock-update file)
                      (quit 'interrupted))
                    'interrupted)))
      (should-not (find-buffer-visiting file))
      (should (equal (test-dblock/bytes file) before)))))

(ert-deftest test-dblock/interactive-org-update-is-unchanged ()
  (with-temp-buffer
    (org-mode)
    (insert "#+BEGIN: agent-test-success\nold\n#+END:\n")
    (goto-char (point-min))
    (org-ctrl-c-ctrl-c)
    (should (equal (buffer-string) "#+BEGIN: agent-test-success\nnew α\n#+END:\n"))))

(ert-deftest test-dblock/no-block-skip-and-missing-file-error ()
  (test-dblock/with-file "#+title: 원본\n\n* Keep\n"
    (let ((before (test-dblock/bytes file)))
      (should (equal (test-dblock/call file) '("SKIP: No dblocks in sample.org" 0)))
      (should (equal (test-dblock/bytes file) before)))
    (delete-file file)
    (pcase-let ((`(,response ,saves) (test-dblock/call file)))
      (should (string-prefix-p "ERROR: File not found:" response))
      (should (zerop saves))
      (should-not (file-exists-p file)))))

(ert-deftest test-dblock/path-guard-still-runs-before-visiting ()
  (test-dblock/with-file "#+BEGIN: agent-test-success\nold\n#+END:\n"
    (let ((agent-server-dblock-paths nil))
      (should-error (agent-org-dblock-update file))
      (should-not (find-buffer-visiting file)))))

;;; test-agent-org-dblock.el ends here
