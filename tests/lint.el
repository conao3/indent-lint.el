;;; lint.el --- Batch package checks  -*- lexical-binding: t; -*-

(require 'package)
(require 'package-lint)
(require 'checkdoc)

(let ((failed nil)
      (package-user-dir
       (file-name-directory
        (directory-file-name (file-name-directory (locate-library "package-lint"))))))
  (package-initialize t)
  (with-current-buffer (find-file-noselect "indent-lint.el")
    (push (list 'indent-lint (package-buffer-info)) package-alist))
  (dolist (file command-line-args-left)
    (with-current-buffer (find-file-noselect file)
      (pcase-dolist (`(,line ,column ,type ,message) (package-lint-buffer))
        (message "%s:%d:%d: %s: %s" file line column type message)
        (setq failed t))
      (let ((checkdoc-diagnostic-buffer " *indent-lint checkdoc*")
            (checkdoc--batch-flag t)
            (checkdoc-pending-errors nil))
        (checkdoc-current-buffer t)
        (with-current-buffer checkdoc-diagnostic-buffer
          (when checkdoc-pending-errors
            (princ (buffer-string))
            (terpri)
            (setq failed t))
          (kill-buffer)))))
  (kill-emacs (if failed 1 0)))

;;; lint.el ends here
