;;; test-agent-rename-signature.el --- Tier A: rename signature verdict -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Junghan Kim

;; Author: Junghan Kim <junghanacs@gmail.com>
;; URL: https://github.com/junghan0611/doomemacs-config

;;; Commentary:

;; Pure branch of the issue #11 fix: `agent-server--signature-verdict' in
;; bin/agent-server.el decides whether a front-matter rename may proceed
;; without dropping the file name's `==SIG'.  The form is read from the
;; shipping source and evaluated here, like test-agent-denote-heading.el.
;;
;; This covers the decision table only.  Whether installed Denote really
;; behaves as the table assumes is checked by the Tier C runner
;; tests/agent-rename-signature-integration.el.

;;; Code:

(require 'test-helper)

(defconst test-rsig/agent-server-file
  (expand-file-name
   "bin/agent-server.el"
   (file-name-directory
    (directory-file-name
     (file-name-directory (or load-file-name buffer-file-name)))))
  "Path to the shipping agent-server.el source.")

(let ((coding-system-for-read 'utf-8))
  (with-temp-buffer
    (insert-file-contents test-rsig/agent-server-file)
    (goto-char (point-min))
    (re-search-forward "^(defun agent-server--signature-verdict\\_>")
    (goto-char (match-beginning 0))
    (eval (read (current-buffer)) t)))

(defun test-rsig/action (declared fn fm)
  "Return only the ACTION of the verdict for DECLARED, FN and FM."
  (car (agent-server--signature-verdict declared fn fm)))

(ert-deftest test-rsig/unsigned-file-always-proceeds ()
  (dolist (declared '(t nil unknown))
    (dolist (fm '(nil "" "9z"))
      (should (equal (agent-server--signature-verdict declared nil fm)
                     '(proceed . nil)))
      (should (equal (agent-server--signature-verdict declared "" fm)
                     '(proceed . nil))))))

(ert-deftest test-rsig/file-name-mode-keeps-and-never-refuses ()
  "Template without a signature line (GLG's before 2026-12-13): FM is not read."
  (should (equal (agent-server--signature-verdict nil "1j2a" nil) '(proceed . nil)))
  (should (equal (agent-server--signature-verdict nil "1j2a" "") '(proceed . nil)))
  (should (equal (agent-server--signature-verdict nil "1j2a" "1j2a") '(proceed . nil)))
  (let ((v (agent-server--signature-verdict nil "1j2a" "9z")))
    (should (eq (car v) 'proceed))
    (should (string-match-p "\\`WARN: .*fm=9z.*==1j2a" (cdr v)))))

(ert-deftest test-rsig/declared-mode-refuses-loss-and-conflict ()
  "Upstream default template: proceed only when FM already agrees."
  (should (eq (test-rsig/action t "1j2a" nil) 'refuse))
  (should (eq (test-rsig/action t "1j2a" "") 'refuse))
  (should (string-match-p "would be dropped (==1j2a)"
                          (cdr (agent-server--signature-verdict t "1j2a" nil))))
  (should (equal (agent-server--signature-verdict t "1j2a" "1j2a") '(proceed . nil)))
  ;; A conflict is never resolved implicitly by an agent rename.
  (let ((v (agent-server--signature-verdict t "1j2a" "9z")))
    (should (eq (car v) 'refuse))
    (should (string-match-p "conflict: front matter 9z vs file name ==1j2a" (cdr v)))))

(ert-deftest test-rsig/unknown-mode-fails-closed-for-signed-only ()
  (dolist (fm '(nil "" "1j2a" "9z"))
    (should (eq (test-rsig/action 'unknown "1j2a" fm) 'refuse))))

(provide 'test-agent-rename-signature)
;;; test-agent-rename-signature.el ends here
