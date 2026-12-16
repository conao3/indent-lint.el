;;; flycheck-indent.el --- Indent-lint frontend for flycheck  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 1.0.0
;; Keywords: tools
;; Package-Requires: ((emacs "27.1") (indent-lint "1.1.4") (flycheck "36"))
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

;; Call `flycheck-indent-setup' to add indentation checks to Flycheck's
;; Emacs Lisp checker chains.


;;; Code:

(require 'indent-lint)
(require 'flycheck)

(defgroup flycheck-indent nil
  "Asynchronous indentation checker."
  :prefix "flycheck-indent-"
  :group 'tools
  :link '(url-link :tag "GitHub" "https://github.com/conao3/indent-lint.el"))

(defun flycheck-indent--start (checker callback)
  "Run CHECKER on the current buffer and report through CALLBACK."
  (let ((source (current-buffer))
        (tick (buffer-chars-modified-tick)))
    (indent-lint--start
     source nil
     (lambda (code output)
       (when (buffer-live-p source)
         (with-current-buffer source
           (cond
            ((/= tick (buffer-chars-modified-tick))
             (funcall callback 'finished nil))
            ((> code 1)
             (funcall callback 'errored output))
            (t
             (funcall callback 'finished
                      (mapcar (lambda (diagnostic)
                                (flycheck-error-new-at
                                 (plist-get diagnostic :line)
                                 nil
                                 (plist-get diagnostic :severity)
                                 (plist-get diagnostic :message)
                                 :checker checker :buffer source))
                              (indent-lint--diagnostics output)))))))))))

(defun flycheck-indent--interrupt (_checker job)
  "Stop the indentation checker JOB."
  (indent-lint--cancel job))

(flycheck-define-generic-checker 'indent-elisp
  "Check the indentation of an Emacs Lisp buffer."
  :start #'flycheck-indent--start
  :interrupt #'flycheck-indent--interrupt
  :modes '(emacs-lisp-mode))

;;;###autoload
(defun flycheck-indent-setup ()
  "Register the indentation checker and add it to Elisp checker chains."
  (interactive)
  (add-to-list 'flycheck-checkers 'indent-elisp 'append)
  (flycheck-add-next-checker 'emacs-lisp 'indent-elisp 'append)
  (flycheck-add-next-checker 'emacs-lisp-checkdoc 'indent-elisp 'append)
  (when (require 'flycheck-package nil t)
    (flycheck-add-next-checker 'emacs-lisp-package 'indent-elisp 'append)))

(provide 'flycheck-indent)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; flycheck-indent.el ends here
