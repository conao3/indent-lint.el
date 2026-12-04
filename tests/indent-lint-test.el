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

(require 'buttercup)
(require 'flycheck-indent)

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

(describe "Indent Lint"
  (it "checks a narrowed unsaved snapshot without changing it"
    (with-temp-buffer
      (rename-buffer "語 %L ' example.el" t)
      (emacs-lisp-mode)
      (setq-local indent-tabs-mode nil)
      (insert indent-lint-test--bad)
      (narrow-to-region (point-max) (point-max))
      (pcase-let ((`(,code ,report) (indent-lint-test--check)))
        (expect code :to-equal 1)
        (expect report :to-match
                (regexp-quote (concat (buffer-name) ":2: warning: Indent mismatch")))
        (expect report :to-match (regexp-quote "-\t(message \"こんにちは\"))")))
      (widen)
      (expect (buffer-string) :to-equal indent-lint-test--bad)))

  (it "honors the buffer's tab indentation and tab width"
    (with-temp-buffer
      (emacs-lisp-mode)
      (setq-local indent-tabs-mode t
                  tab-width 2)
      (insert indent-lint-test--bad)
      (expect (car (indent-lint-test--check)) :to-equal 0)
      (goto-char (point-min))
      (forward-line 1)
      (delete-char 1)
      (expect (cadr (indent-lint-test--check)) :to-match
              (regexp-quote "+\t(message \"こんにちは\"))"))
      (setq-local indent-tabs-mode nil)
      (expect (cadr (indent-lint-test--check)) :to-match
              (regexp-quote "+  (message \"こんにちは\"))"))))

  (it "reads macro indentation declarations without running buffer code"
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
              (expect (car (indent-lint-test--check)) :to-equal 0)
              (expect (file-exists-p marker) :to-be nil))
          (when (file-exists-p marker)
            (delete-file marker))))))

  (it "loads a mode library whose directory was added to load-path"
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
              (expect (car (indent-lint-test--check)) :to-equal 1)))
        (fmakunbound 'indent-lint-test-mode)
        (delete-directory directory t))))

  (it "runs the configured hook with the original and indented buffers"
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
        (expect (car (indent-lint-test--check)) :to-equal 0))))

  (it "cleans up the worker and its directory when indentation fails"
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
        (expect result :to-equal '(3 "Test failure"))
        (expect (process-live-p process) :to-be nil)
        (expect (buffer-live-p (indent-lint--job-log job)) :to-be nil)
        (expect (file-exists-p directory) :to-be nil))))

  (it "stops the diff process when a check is interrupted"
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
              (expect (process-live-p process) :to-be-truthy)
              (indent-lint--cancel job)
              (expect (process-live-p process) :to-be nil)
              (expect callback :to-be nil)
              (expect (file-exists-p (indent-lint--job-directory job)) :to-be nil)))
        (indent-lint--cancel job)
        (delete-directory directory t))))

  (it "cancels a timed-out batch check and removes its temporary directory"
    (let* ((directory (make-temp-file "indent-lint-timeout-" t))
           (temporary-file-directory (file-name-as-directory directory))
           (file (expand-file-name "test.el" directory))
           (indent-lint-batch-timeout 0.05)
           (indent-lint-before-indent-fn '(lambda (&rest _) (sleep-for 30))))
      (unwind-protect
          (progn
            (write-region indent-lint-test--bad nil file nil 'silent)
            (expect (indent-lint--batch-check file) :to-equal 100)
            (expect (directory-files directory nil "^emacs-indent-lint-") :to-be nil))
        (when-let* ((buffer (get-file-buffer file)))
          (kill-buffer buffer))
        (delete-directory directory t)))))

(describe "Flycheck Indent"
  (it "warns on an unsaved file edit and clears the warning before saving"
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
              (expect (indent-lint-test--wait-flycheck) :to-equal '(2))
              (expect (flycheck-error-buffer (car flycheck-current-errors)) :to-be buffer)
              (erase-buffer)
              (insert indent-lint-test--good)
              (flycheck-buffer)
              (expect (indent-lint-test--wait-flycheck) :to-be nil)
              (expect flycheck-last-status-change :to-be 'finished)
              (expect (buffer-modified-p) :to-be t)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))
        (delete-file file))))

  (it "checks fileless Lisp buffers"
    (with-temp-buffer
      (rename-buffer "new-lisp-buffer" t)
      (emacs-lisp-mode)
      (setq-local indent-tabs-mode nil)
      (insert indent-lint-test--bad)
      (indent-lint-test--enable-flycheck)
      (flycheck-buffer)
      (expect (indent-lint-test--wait-flycheck) :to-equal '(2))))

  (it "discards the result when the buffer changed during a check"
    (with-temp-buffer
      (emacs-lisp-mode)
      (setq-local indent-tabs-mode nil
                  indent-lint-before-indent-fn '(lambda (&rest _) (sleep-for 0.1)))
      (insert indent-lint-test--bad)
      (indent-lint-test--enable-flycheck)
      (flycheck-buffer)
      (expect (flycheck-running-p) :to-be-truthy)
      (erase-buffer)
      (insert indent-lint-test--good)
      (expect (indent-lint-test--wait-flycheck) :to-be nil)
      (expect flycheck-last-status-change :to-be 'finished)))

  (it "stops the running checker and removes its files when the buffer is killed"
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
              (expect (process-live-p process) :to-be-truthy))
            (kill-buffer buffer)
            (expect (process-live-p process) :to-be nil)
            (expect (process-buffer process) :to-be nil)
            (expect (file-exists-p directory) :to-be nil))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; indent-lint-test.el ends here
