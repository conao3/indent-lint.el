;;; indent-lint-test.el --- Test definitions for indent-lint  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/indent-lint.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Test definitions for `indent-lint'.


;;; Code:

(require 'ert)
(require 'flycheck-indent)

(defconst indent-lint-test--root
  (file-name-directory (directory-file-name (file-name-directory load-file-name)))
  "Root directory of the checkout under test.")

(defun indent-lint-test--diagnostics ()
  "Return the public diagnostic result for the current buffer."
  (let (result)
    (promise-then (indent-lint-diagnostics) (lambda (value) (setq result value)))
    (with-timeout (10 (error "Indent Lint diagnostics timed out"))
      (while (not result)
        (accept-process-output nil 0.05)))
    result))

(defconst indent-lint-test--bad "(defun salut ()\n\t(message \"こんにちは\"))\n")
(defconst indent-lint-test--good "(defun salut ()\n  (message \"こんにちは\"))\n")

(defun indent-lint-test--check (&optional buffer)
  "Return the standalone check's status and report text for BUFFER."
  (let ((indent-lint-popup nil)
        result)
    (promise-then (indent-lint buffer) (lambda (res) (setq result res)))
    (with-timeout (10 (error "Indent Lint test timed out"))
      (while (not result)
        (accept-process-output nil 0.05)))
    (pcase-let ((`(,code ,report) result))
      (list code (when report
                   (unwind-protect
                       (with-current-buffer report (buffer-string))
                     (kill-buffer report)))))))

(defun indent-lint-test--wait-flycheck ()
  "Wait for the current Flycheck check and return its warning lines."
  (with-timeout (10 (error "Flycheck test timed out"))
    (while (flycheck-running-p)
      (accept-process-output nil 0.05)))
  (mapcar #'flycheck-error-line flycheck-current-errors))

(defun indent-lint-test--enable-flycheck ()
  "Set up Flycheck to run only the indentation checker on demand."
  (flycheck-indent-setup)
  (setq-local flycheck-checker 'indent-elisp
              flycheck-check-syntax-automatically nil)
  (flycheck-mode 1))

(ert-deftest indent-lint-test-resolves-missing-and-killed-buffers-without-starting ()
  (with-temp-buffer
    (let* ((dead (generate-new-buffer "indent-lint-dead"))
           (name (buffer-name dead))
           (request (list (buffer-chars-modified-tick)))
           (indent-lint-popup t)
           started displayed)
      (kill-buffer dead)
      (setq indent-lint--latest-request request)
      (cl-letf (((symbol-function 'indent-lint--start)
                 (lambda (&rest _) (setq started t)))
                ((symbol-function 'display-buffer)
                 (lambda (&rest _) (setq displayed t))))
        (dolist (source (list name dead))
          (let (result)
            (promise-then (indent-lint source) (lambda (value) (setq result value)))
            (should-not started)
            (with-timeout (1 (ert-fail "Unresolved buffer check"))
              (while (not result)
                (accept-process-output nil 0.01)))
            (should (equal result '(3 nil)))
            (should-not displayed)
            (should (eq indent-lint--latest-request request))))))))

(ert-deftest indent-lint-test-checks-a-narrowed-unsaved-snapshot-without-changing-it ()
  (with-temp-buffer
    (rename-buffer "語 %L ' example.el" t)
    (emacs-lisp-mode)
    (setq-local indent-tabs-mode nil)
    (insert indent-lint-test--bad)
    (narrow-to-region (point-max) (point-max))
    (pcase-let ((`(,code ,report) (indent-lint-test--check)))
      (should (equal code 1))
      (should (string-match-p (regexp-quote (concat (buffer-name) ":2: warning: Indent mismatch")) report))
      (should (string-match-p (regexp-quote "-\t(message \"こんにちは\"))") report)))
    (widen)
    (should (equal (buffer-string) indent-lint-test--bad))))

(ert-deftest indent-lint-test-honors-the-buffer-s-tab-indentation-and-tab-width ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local indent-tabs-mode t
                tab-width 2)
    (insert indent-lint-test--bad)
    (should (equal (car (indent-lint-test--check)) 0))
    (goto-char (point-min))
    (forward-line 1)
    (delete-char 1)
    (should (string-match-p (regexp-quote "+\t(message \"こんにちは\"))") (cadr (indent-lint-test--check))))
    (setq-local indent-tabs-mode nil)
    (should (string-match-p (regexp-quote "+  (message \"こんにちは\"))") (cadr (indent-lint-test--check))))))

(ert-deftest indent-lint-test-reads-macro-indentation-declarations-without-running-buffer-code ()
  (with-temp-buffer
    (let ((marker (make-temp-name
                   (expand-file-name "indent-lint-marker-" temporary-file-directory))))
      (emacs-lisp-mode)
      (setq-local indent-tabs-mode nil)
      (insert (format "(write-region \"executed\" nil %S)\n" marker)
              "(defmacro demo (binding &rest body)\n"
              "  (declare (indent 1))\n"
              "  (ignore binding body))\n"
              "(demo (x)\n  (message \"こんにちは\"))\n")
      (unwind-protect
          (progn
            (should (equal (car (indent-lint-test--check)) 0))
            (should (eq (file-exists-p marker) nil)))
        (when (file-exists-p marker)
          (delete-file marker))))))

(ert-deftest indent-lint-test-reads-literal-indentation-from-each-definition-form ()
  (dolist (definition
           '("(put 'demo 'lisp-indent-function 1)"
             "(put 'demo 'lisp-indent-function 'defun)"
             "(function-put 'demo 'lisp-indent-function 1)"
             "(defsubst demo (x y)\n  (declare (indent 1))\n  (ignore x y))"
             "(cl-defsubst demo (x y)\n  (declare (indent 1))\n  (ignore x y))"
             "(cl-defgeneric demo (x y)\n  (declare (indent 1)))"
             "(with-no-warnings\n  (defmacro demo (x &rest body)\n    (declare (indent 1))\n    (ignore x body)))"))
    (ert-info ((format "Checking %s" definition))
      (with-temp-buffer
        (emacs-lisp-mode)
        (setq-local indent-tabs-mode nil)
        (insert definition "\n(demo 1\n  (message \"body\"))\n")
        (should (equal (indent-lint-test--diagnostics)
                       '(:status 0 :diagnostics nil)))))))

(ert-deftest indent-lint-test-ignores-computed-and-quoted-indentation-properties ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local indent-tabs-mode nil)
    (insert "(put 'demo 'lisp-indent-function (kill-emacs 71))\n"
            "'(put 'demo 'lisp-indent-function 1)\n"
            "(demo 1\n      (message \"body\"))\n")
    (should (equal (indent-lint-test--diagnostics)
                   '(:status 0 :diagnostics nil)))))

(ert-deftest indent-lint-test-loads-a-mode-library-whose-directory-was-added-to-load-path ()
  (let* ((directory (make-temp-file "indent-lint-mode-" t))
         (load-path (cons directory load-path)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "site-start.el" directory)
            (insert "(kill-emacs 71)\n"))
          (with-temp-file (expand-file-name "indent-lint-test-helper.el" directory)
            (insert ";; -*- lexical-binding: t; -*-\n"
                    "(provide 'indent-lint-test-helper)\n"))
          (with-temp-file (expand-file-name "indent-lint-test-mode.el" directory)
            (insert ";; -*- lexical-binding: t; -*-\n"
                    "(define-derived-mode indent-lint-test-mode emacs-lisp-mode \"Test\"\n"
                    "  (require 'indent-lint-test-helper))\n"))
          (load "indent-lint-test-mode" nil t)
          (with-temp-buffer
            (funcall 'indent-lint-test-mode)
            (setq-local indent-tabs-mode nil)
            (insert indent-lint-test--bad)
            (should (equal (car (indent-lint-test--check)) 1))))
      (fmakunbound 'indent-lint-test-mode)
      (delete-directory directory t))))

(ert-deftest indent-lint-test-runs-the-configured-hook-with-the-original-and-indented-buffers ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert indent-lint-test--bad)
    (let ((indent-lint-before-indent-fn
           '(lambda (raw copy)
              (unless (and (eq copy (current-buffer))
                           (not (eq raw copy))
                           (equal (with-current-buffer raw (buffer-string))
                                  (buffer-string)))
                (error "Invalid hook buffers"))
              (setq indent-tabs-mode t tab-width 2))))
      (should (equal (car (indent-lint-test--check)) 0)))))

(ert-deftest indent-lint-test-cleans-up-the-worker-and-its-directory-when-indentation-fails ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (let* (result
           (indent-lint-before-indent-fn '(lambda (&rest _) (error "Test failure")))
           (job (indent-lint--start (current-buffer) nil
                                    (lambda (&rest args) (setq result args))))
           (process (indent-lint--job-process job))
           (directory (indent-lint--job-directory job)))
      (with-timeout (10 (error "Indent Lint test timed out"))
        (while (not result)
          (accept-process-output process 0.05)))
      (should (equal result '(3 "Test failure")))
      (should (eq (process-live-p process) nil))
      (should (eq (buffer-live-p (indent-lint--job-log job)) nil))
      (should (eq (file-exists-p directory) nil)))))

(ert-deftest indent-lint-test-stops-the-diff-process-when-a-check-is-interrupted ()
  (let* ((directory (make-temp-file "indent-lint-slow-diff-" t))
         (diff (expand-file-name "diff" directory))
         (exec-path (cons directory exec-path))
         (callback nil)
         job)
    (unwind-protect
        (with-temp-buffer
          (write-region "#!/bin/sh\nexec sleep 30\n" nil diff nil 'silent)
          (set-file-modes diff #o700)
          (emacs-lisp-mode)
          (insert indent-lint-test--bad)
          (setq job (indent-lint--start (current-buffer) nil
                                        (lambda (&rest args) (setq callback args))))
          (let ((worker (indent-lint--job-process job)))
            (with-timeout (10 (error "Diff process did not start"))
              (while (eq worker (indent-lint--job-process job))
                (accept-process-output nil 0.05))))
          (let ((process (indent-lint--job-process job)))
            (should (process-live-p process))
            (indent-lint--cancel job)
            (should (eq (process-live-p process) nil))
            (should (eq callback nil))
            (should (eq (file-exists-p (indent-lint--job-directory job)) nil))))
      (indent-lint--cancel job)
      (delete-directory directory t))))

(ert-deftest indent-lint-test-cancels-a-timed-out-batch-check-and-removes-its-temporary-directory ()
  (let* ((directory (make-temp-file "indent-lint-timeout-" t))
         (temporary-file-directory (file-name-as-directory directory))
         (file (expand-file-name "test.el" directory))
         (indent-lint-batch-timeout 0.05)
         (indent-lint-before-indent-fn '(lambda (&rest _) (sleep-for 30))))
    (unwind-protect
        (progn
          (write-region indent-lint-test--bad nil file nil 'silent)
          (should (equal (indent-lint--batch-check file) 100))
          (should (eq (directory-files directory nil "^emacs-indent-lint-") nil)))
      (when-let* ((buffer (get-file-buffer file)))
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest indent-lint-test-warns-on-an-unsaved-file-edit-and-clears-the-warning-before-saving ()
  (let ((file (make-temp-file "indent lint 日本語 " nil ".el"))
        buffer)
    (unwind-protect
        (progn
          (write-region indent-lint-test--good nil file nil 'silent)
          (setq buffer (find-file-noselect file))
          (with-current-buffer buffer
            (setq-local indent-tabs-mode nil)
            (indent-lint-test--enable-flycheck)
            (erase-buffer)
            (insert indent-lint-test--bad)
            (flycheck-buffer)
            (should (equal (indent-lint-test--wait-flycheck) '(2)))
            (should (eq (flycheck-error-buffer (car flycheck-current-errors)) buffer))
            (erase-buffer)
            (insert indent-lint-test--good)
            (flycheck-buffer)
            (should (eq (indent-lint-test--wait-flycheck) nil))
            (should (eq flycheck-last-status-change 'finished))
            (should (eq (buffer-modified-p) t))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-file file))))

(ert-deftest indent-lint-test-checks-fileless-lisp-buffers ()
  (with-temp-buffer
    (rename-buffer "new-lisp-buffer" t)
    (emacs-lisp-mode)
    (setq-local indent-tabs-mode nil)
    (insert indent-lint-test--bad)
    (indent-lint-test--enable-flycheck)
    (flycheck-buffer)
    (should (equal (indent-lint-test--wait-flycheck) '(2)))))

(ert-deftest indent-lint-test-discards-the-result-when-the-buffer-changed-during-a-check ()
  (dolist (edit '(nil t))
    (with-temp-buffer
      (insert indent-lint-test--bad)
      (let (complete deliveries)
        (cl-letf (((symbol-function 'indent-lint--start)
                   (lambda (_source _verbose callback) (setq complete callback))))
          (flycheck-indent--start
           'indent-elisp
           (lambda (status errors)
             (push (list status (mapcar #'flycheck-error-line errors)) deliveries))))
        (should-not deliveries)
        (when edit
          (erase-buffer)
          (insert indent-lint-test--good))
        (funcall complete 1 "2: warning: Indent mismatch\n")
        (should (equal deliveries (if edit '((finished nil)) '((finished (2))))))))))

(ert-deftest indent-lint-test-stops-the-running-checker-and-removes-its-files-when-the-buffer-is-killed ()
  (let ((buffer (generate-new-buffer "indent-lint-cancel-test"))
        process directory)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (emacs-lisp-mode)
            (setq-local indent-lint-before-indent-fn '(lambda (&rest _) (sleep-for 30)))
            (insert indent-lint-test--bad)
            (indent-lint-test--enable-flycheck)
            (flycheck-buffer)
            (let ((job (flycheck-syntax-check-context flycheck-current-syntax-check)))
              (setq process (indent-lint--job-process job)
                    directory (indent-lint--job-directory job)))
            (should (process-live-p process)))
          (kill-buffer buffer)
          (should (eq (process-live-p process) nil))
          (should (eq (process-buffer process) nil))
          (should (eq (file-exists-p directory) nil)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))


(ert-deftest indent-lint-test-accepts-valid-fixture ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local indent-tabs-mode nil)
    (insert-file-contents (expand-file-name "tests/fixtures/valid.el"
                                            indent-lint-test--root))
    (should (equal (indent-lint-test--diagnostics)
                   '(:status 0 :diagnostics nil)))))

(ert-deftest indent-lint-test-reports-malformed-indentation-at-eof ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local indent-tabs-mode nil)
    (insert-file-contents (expand-file-name "tests/fixtures/misaligned.el"
                                            indent-lint-test--root))
    (let ((before (buffer-string))
          (results (indent-lint-test--diagnostics)))
      (should (equal results
                     '(:status 1 :diagnostics
                               ((:line 3 :severity warning :message "Indent mismatch")))))
      (should (equal (buffer-string) before)))))

(ert-deftest indent-lint-test-returns-empty-diagnostics-for-empty-buffer ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (should (equal (indent-lint-test--diagnostics)
                   '(:status 0 :diagnostics nil)))))

(ert-deftest indent-lint-test-diagnostics-include-worker-error ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (let ((indent-lint-before-indent-fn '(lambda (&rest _) (error "Hook failed"))))
      (should (equal (indent-lint-test--diagnostics)
                     '(:status 3 :diagnostics nil :error "Hook failed"))))))

(ert-deftest indent-lint-test-diagnostics-include-diff-error ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil)))
      (should (equal (indent-lint-test--diagnostics)
                     '(:status 2 :diagnostics nil :error "Cannot find diff"))))))

(ert-deftest indent-lint-test-ignores-malformed-indent-declaration ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (setq-local indent-tabs-mode nil)
    (insert "(defmacro demo (&rest body)\n  (declare . typo)\n  body)\n")
    (should (equal (indent-lint-test--diagnostics)
                   '(:status 0 :diagnostics nil)))))

(ert-deftest indent-lint-test-batch-releases-only-buffers-it-opened ()
  (let ((file (make-temp-file "indent-lint-visit-" nil ".el"))
        visited)
    (unwind-protect
        (progn
          (should (equal (indent-lint--batch-result file) '(0 "")))
          (should-not (find-buffer-visiting file))
          (setq visited (find-file-noselect file))
          (should (equal (indent-lint--batch-result file) '(0 "")))
          (should (buffer-live-p visited)))
      (when (buffer-live-p visited) (kill-buffer visited))
      (delete-file file))))

(ert-deftest indent-lint-test-batch-json-preserves-file-order-and-exit-status ()
  (let ((default-directory (expand-file-name "tests/fixtures/" indent-lint-test--root))
        (emacs (expand-file-name invocation-name invocation-directory))
        (process-environment (copy-sequence process-environment)))
    (setenv "EMACSLOADPATH" (mapconcat #'identity
                                       (append (delq nil (copy-sequence load-path)) '(""))
                                       path-separator))
    (with-temp-buffer
      (should (= (call-process emacs nil (list (current-buffer) nil) nil
                               "-Q" "--batch" "-l" indent-lint--library
                               "-f" "indent-lint-batch" "--json" "--"
                               "valid.el" "misaligned.el" "missing.el")
                 3))
      (goto-char (point-min))
      (let ((json-array-type 'list)
            (json-object-type 'alist)
            reports)
        (while (not (eobp))
          (push (json-read) reports)
          (forward-line 1))
        (setq reports (nreverse reports))
        (should (equal (mapcar (lambda (report) (alist-get 'file report)) reports)
                       '("valid.el" "misaligned.el" "missing.el")))
        (should (equal (mapcar (lambda (report) (alist-get 'status report)) reports)
                       '(0 1 3)))
        (should (equal (alist-get 'diagnostics (nth 1 reports))
                       '(((line . 3) (severity . "warning") (message . "Indent mismatch")))))
        (should (equal (alist-get 'error (nth 2 reports)) "File is not readable"))))))

(ert-deftest indent-lint-test-self-lints ()
  (let ((indent-lint-before-indent-fn
         '(lambda (&rest _)
            ;; The isolated child needs the indentation rules for these macros.
            (require 'ert)
            (require 'flycheck))))
    (dolist (file '("indent-lint.el" "flycheck-indent.el" "tests/indent-lint-test.el"))
      (ert-info ((format "Checking %s" file))
        (should (equal (indent-lint--batch-result
                        (expand-file-name file indent-lint-test--root))
                       '(0 "")))))))

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; indent-lint-test.el ends here
