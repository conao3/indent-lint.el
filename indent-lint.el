;;; indent-lint.el --- Async indentation checker  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 1.1.4
;; Keywords: tools
;; Package-Requires: ((emacs "27.1") (promise "1.1"))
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

;; Indent Lint checks a buffer against its major mode's indentation rules.
;; It indents a copy in a separate Emacs process, then displays the
;; differences without editing the original buffer.  For Emacs Lisp it
;; reads literal indentation declarations in the snapshot.
;;
;; Run M-x indent-lint to check the current buffer.  Use indent-lint-batch
;; for command-line checks or enable flycheck-indent to report indentation
;; mismatches through Flycheck.


;;; Code:

(require 'cl-lib)
(require 'diff-mode)
(require 'json)
(require 'promise)
(require 'subr-x)

(defgroup indent-lint nil
  "Asynchronous indentation checker."
  :prefix "indent-lint-"
  :group 'tools
  :link '(url-link :tag "GitHub" "https://github.com/conao3/indent-lint.el"))

(defcustom indent-lint-before-indent-fn #'ignore
  "Function to call in the child Emacs before indenting.
It receives the original snapshot buffer and its editable copy.
Use a readable lambda or a function available in the child."
  :group 'indent-lint
  :type 'function)

(defcustom indent-lint-popup t
  "Whether to display the indentation diff buffer."
  :group 'indent-lint
  :type 'boolean)

(defcustom indent-lint-verbose t
  "Whether to include changed lines in indentation reports."
  :group 'indent-lint
  :type 'boolean)

(defcustom indent-lint-debug nil
  "Whether to report buffer-local variables the child cannot read."
  :group 'indent-lint
  :type 'boolean)

(defcustom indent-lint-batch-timeout 10
  "Maximum seconds per file in `indent-lint-batch'."
  :group 'indent-lint
  :type 'number)

(defconst indent-lint--library (expand-file-name load-file-name)
  "File to load in the child Emacs.")

(defconst indent-lint--mismatch "Indent mismatch"
  "Message used for each indentation mismatch.")

(defvar-local indent-lint--latest-request nil
  "Identity of the latest standalone check for this buffer.")

(defun indent-lint--read-data (file)
  "Read one Lisp object from the UTF-8 FILE."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix)
          (read-circle t))
      (insert-file-contents file)
      (read (current-buffer)))))

(defun indent-lint--write-data (file data)
  "Write Lisp DATA in readable form to the UTF-8 FILE."
  (let ((coding-system-for-write 'utf-8-unix)
        (print-length nil)
        (print-level nil)
        (print-circle t)
        (print-quoted t))
    (with-temp-file file
      (prin1 data (current-buffer)))))

(defun indent-lint--buffer-settings ()
  "Return readable indentation settings from the current buffer."
  (let ((settings (list (cons 'indent-tabs-mode indent-tabs-mode)
                        (cons 'tab-width tab-width)))
        (print-length nil)
        (print-level nil)
        (print-circle t)
        (print-quoted t)
        (read-circle t))
    (dolist (entry (buffer-local-variables))
      (when (and (consp entry)
                 (not (assq (car entry) settings))
                 (not (memq (car entry)
                            '(buffer-file-name
                              buffer-file-truename buffer-undo-list
                              buffer-read-only enable-multibyte-characters
                              default-directory major-mode)))
                 (let ((name (symbol-name (car entry))))
                   (or (string-match-p "indent" name)
                       (not (string-match-p "hook\\|function" name)))))
        (condition-case err
            (progn
              (read (prin1-to-string (cdr entry)))
              (push entry settings))
          (error
           (when indent-lint-debug
             (message "Indent Lint skipped %S: %s"
                      (car entry) (error-message-string err)))))))
    settings))

(defun indent-lint--read-lisp-indent (form)
  "Apply a literal indentation declaration from FORM, without evaluating it."
  (pcase form
    (`(,(or 'progn 'eval-and-compile 'eval-when-compile
            'with-no-warnings)
       . ,body)
     (when (proper-list-p body)
       (mapc #'indent-lint--read-lisp-indent body)))
    (`(,(or 'put 'function-put) ',name 'lisp-indent-function ,value)
     (let ((indent (pcase value (`',symbol symbol) (_ value))))
       (when (and (symbolp name) (or (eq indent 'defun) (natnump indent)))
         (put name 'lisp-indent-function indent))))
    (`(,(or 'defun 'defmacro 'defsubst
            'cl-defun 'cl-defmacro 'cl-defsubst 'cl-defgeneric)
       ,name ,_ . ,body)
     (when (and (symbolp name) (proper-list-p body))
       (dolist (expression body)
         (pcase expression
           (`(declare . ,properties)
            (when (proper-list-p properties)
              (pcase (assq 'indent properties)
                (`(indent ,indent)
                 (when (or (eq indent 'defun) (natnump indent))
                   (put name 'lisp-indent-function indent))))))))))))

(defun indent-lint--local-lisp-indents ()
  "Apply literal indentation declarations in the current Lisp buffer."
  (save-excursion
    (goto-char (point-min))
    (let ((read-circle nil))
      (condition-case nil
          (while t
            (indent-lint--read-lisp-indent (read (current-buffer))))
        ((end-of-file invalid-read-syntax) nil)))))

(defun indent-lint--child ()
  "Indent a saved buffer snapshot and write the result for the parent."
  (let* ((source (expand-file-name "source"))
         (destination (expand-file-name "indented"))
         (result (expand-file-name "result"))
         (coding-system-for-write 'utf-8-unix))
    (indent-lint--write-data
     result
     (condition-case err
         (pcase-let ((`(,contents ,mode ,library ,file ,directory
                                  ,settings ,before-indent)
                      (indent-lint--read-data "request")))
           (unless (fboundp mode)
             (unless library
               (error "Cannot locate the library defining %S" mode))
             (load library nil t))
           (with-temp-buffer
             (let ((raw (current-buffer)))
               (insert contents)
               (write-region nil nil source nil 'silent)
               (with-temp-buffer
                 (when directory
                   (setq default-directory directory))
                 (setq buffer-file-name file)
                 (funcall mode)
                 (dolist (entry settings)
                   (condition-case nil
                       (set (make-local-variable (car entry)) (cdr entry))
                     (setting-constant nil)))
                 (insert contents)
                 (when (derived-mode-p 'emacs-lisp-mode)
                   (indent-lint--local-lisp-indents))
                 (funcall before-indent raw (current-buffer))
                 (indent-region (point-min) (point-max))
                 (write-region nil nil destination nil 'silent))))
           nil)
       (error (list 3 (error-message-string err)))))))

(cl-defstruct (indent-lint--job (:constructor indent-lint--make-job))
  directory log process callback)

(defun indent-lint--finish (job &optional result)
  "Release JOB's resources and report RESULT when present."
  (when-let* ((process (indent-lint--job-process job)))
    (set-process-buffer process nil)
    (setf (indent-lint--job-process job) nil))
  (condition-case err
      (delete-directory (indent-lint--job-directory job) t)
    (file-error (message "Indent Lint could not clean up: %s"
                         (error-message-string err))))
  (kill-buffer (indent-lint--job-log job))
  (when result
    (apply (indent-lint--job-callback job) result)))

(defun indent-lint--cancel (job)
  "Stop JOB and remove its files without delivering a result."
  (when-let* ((process (and job (indent-lint--job-process job))))
    (set-process-sentinel process #'ignore)
    (delete-process process)
    (indent-lint--finish job)))

(defun indent-lint--start-diff (job diff verbose)
  "Compare JOB's files with DIFF, including changed lines if VERBOSE."
  (let ((default-directory (indent-lint--job-directory job))
        (log (indent-lint--job-log job)))
    (with-current-buffer log
      (erase-buffer))
    (condition-case err
        (progn
          (unless diff
            (error "Cannot find diff"))
          (setf (indent-lint--job-process job)
                (make-process
                 :name "indent-lint-diff" :buffer log :noquery t
                 :command (list diff
                                "--old-line-format"
                                (concat "%dn: warning: " indent-lint--mismatch
                                        "\n" (when verbose "-%L"))
                                "--new-line-format" (if verbose "+%L" "")
                                "--unchanged-line-format" "" "--text" "--"
                                "source" "indented")
                 :coding 'utf-8-unix :connection-type 'pipe
                 :sentinel
                 (lambda (process _event)
                   (when (memq (process-status process) '(exit signal))
                     (let ((code (process-exit-status process)))
                       (indent-lint--finish
                        job
                        (list (if (and (eq (process-status process) 'exit)
                                       (memq code '(0 1)))
                                  code
                                2)
                              (with-current-buffer log (buffer-string))))))))))
      (error
       (indent-lint--finish job (list 2 (error-message-string err)))))))

(defun indent-lint--worker-finished (job process diff verbose)
  "Run DIFF for JOB if the indentation PROCESS exits successfully.
Include changed lines if VERBOSE."
  (let ((failure
         (condition-case err
             (if (and (eq (process-status process) 'exit)
                      (zerop (process-exit-status process)))
                 (indent-lint--read-data
                  (expand-file-name "result" (indent-lint--job-directory job)))
               (list 3 (with-current-buffer (indent-lint--job-log job)
                         (buffer-string))))
           (error (list 3 (error-message-string err))))))
    (if failure
        (indent-lint--finish job failure)
      (indent-lint--start-diff job diff verbose))))

(defun indent-lint--start (buffer verbose callback)
  "Start checking BUFFER and return a job.
Include changed lines if VERBOSE, and call CALLBACK with status and text."
  (let* ((directory (file-name-as-directory
                     (make-temp-file "emacs-indent-lint-" t)))
         (job (indent-lint--make-job
               :directory directory
               :log (generate-new-buffer " *indent-lint-worker*")
               :callback callback)))
    (unwind-protect
        (with-current-buffer buffer
          (let* ((mode-function (symbol-function major-mode))
                 (library (if (autoloadp mode-function)
                              (nth 1 mode-function)
                            (symbol-file major-mode 'defun)))
                 (paths (delq nil
                              (mapcar (lambda (path)
                                        (let ((dir (expand-file-name
                                                    (or path default-directory))))
                                          (unless (file-remote-p dir) dir)))
                                      load-path)))
                 (source-directory (unless (file-remote-p default-directory)
                                     default-directory))
                 (diff (executable-find "diff"))
                 (default-directory directory)
                 (process-environment (copy-sequence process-environment))
                 (executable (expand-file-name invocation-name
                                               invocation-directory)))
            (save-restriction
              (widen)
              (indent-lint--write-data
               "request"
               (list (buffer-substring-no-properties (point-min) (point-max))
                     major-mode library
                     (and buffer-file-name
                          (not (file-remote-p buffer-file-name))
                          buffer-file-name)
                     source-directory
                     (indent-lint--buffer-settings)
                     indent-lint-before-indent-fn)))
            (setenv "EMACSLOADPATH" (mapconcat #'identity (append paths '(""))
                                               path-separator))
            (setf (indent-lint--job-process job)
                  (make-process
                   :name "indent-lint" :buffer (indent-lint--job-log job) :noquery t
                   :command (list executable "--batch" "-Q" "--no-site-file"
                                  "-l" indent-lint--library
                                  "-f" "indent-lint--child")
                   :coding 'utf-8-unix :connection-type 'pipe
                   :sentinel (lambda (process _event)
                               (when (memq (process-status process) '(exit signal))
                                 (indent-lint--worker-finished job process diff verbose)))))
            job))
      (unless (indent-lint--job-process job)
        (indent-lint--finish job)))))

(defun indent-lint--diagnostics (output)
  "Return diagnostic plists from a successful, non-verbose check OUTPUT."
  (let ((start 0)
        (pattern (concat "^\\([0-9]+\\): warning: "
                         (regexp-quote indent-lint--mismatch) "$"))
        diagnostics)
    (while (string-match pattern output start)
      (setq start (match-end 0))
      (push (list :line (string-to-number (match-string 1 output))
                  :severity 'warning :message indent-lint--mismatch)
            diagnostics))
    (nreverse diagnostics)))

(defun indent-lint--label-output (name output)
  "Prefix each diagnostic in OUTPUT with the buffer or file NAME."
  (replace-regexp-in-string "^[0-9]+: warning: "
                            (lambda (line) (concat name ":" line))
                            output t t))

;;;###autoload
(defun indent-lint (&optional buf)
  "Check BUF asynchronously in a clean Emacs and display its diff.
Return a promise for (STATUS OUTPUT-BUFFER).  BUF defaults to the
current buffer and may be a buffer or its name.  For a missing or
killed buffer, the promise resolves to (3 nil)."
  (interactive)
  (let ((source (get-buffer (or buf (current-buffer)))))
    (if (buffer-live-p source)
        (indent-lint--check-buffer source)
      (promise-resolve '(3 nil)))))

(defun indent-lint--check-buffer (source)
  "Check live buffer SOURCE and return a promise for its status and report."
  (let* ((name (buffer-name source))
         (tick (buffer-chars-modified-tick source))
         (request (list tick))
         (popup indent-lint-popup))
    (with-current-buffer source
      (setq indent-lint--latest-request request))
    (promise-new
     (lambda (resolve _reject)
       (condition-case err
           (indent-lint--start
            source indent-lint-verbose
            (lambda (code output)
              (let ((result
                     (cond
                      ((= code 3)
                       (message "Indent Lint could not indent %s: %s" name output)
                       nil)
                      (t
                       (with-current-buffer (generate-new-buffer "*indent-lint*")
                         (if (= code 2)
                             (insert output)
                           (insert (indent-lint--label-output name output)
                                   (format "\nDiff finished (%s).  %s\n"
                                           (if (= code 0) "no differences"
                                             "has differences")
                                           (current-time-string)))
                           (diff-mode)
                           (setq buffer-read-only t)
                           (goto-char (point-min)))
                         (current-buffer))))))
                (when (and result popup (< code 2)
                           (buffer-live-p source)
                           (with-current-buffer source
                             (and (eq indent-lint--latest-request request)
                                  (= tick (buffer-chars-modified-tick)))))
                  (display-buffer result))
                (funcall resolve (list code result)))))
         (error
          (message "Indent Lint could not start: %s" (error-message-string err))
          (funcall resolve '(3 nil))))))))

;;;###autoload
(defun indent-lint-diagnostics (&optional buffer)
  "Check BUFFER asynchronously without displaying or creating a report buffer.
BUFFER defaults to the current buffer and may be a buffer or its name.
Return a promise for a plist with :status and :diagnostics.  Each diagnostic
has a one-based :line, :severity (warning), and :message.  Status 0 means
clean and 1 means mismatches; on failure, status 2 or 3 is accompanied by
an :error string.  Line numbers refer to the snapshot taken at invocation."
  (promise-new
   (lambda (resolve _reject)
     (condition-case err
         (let ((source (get-buffer (or buffer (current-buffer)))))
           (unless (buffer-live-p source)
             (error "No such buffer: %s" buffer))
           (indent-lint--start
            source nil
            (lambda (code output)
              (funcall resolve
                       (if (< code 2)
                           (list :status code
                                 :diagnostics (indent-lint--diagnostics output))
                         (list :status code :diagnostics nil :error output))))))
       (error
        (funcall resolve (list :status 3 :diagnostics nil
                               :error (error-message-string err))))))))

;;;###autoload
(defun indent-lint-file (filepath)
  "Return a promise to check the file at FILEPATH."
  (if (not (and (file-readable-p filepath) (not (file-directory-p filepath))))
      (promise-reject (list 'fail-file-readable filepath))
    (indent-lint (find-file-noselect filepath))))

(defun indent-lint--batch-result (file)
  "Check FILE and return a list of its status and output."
  (condition-case err
      (progn
        (unless (and (file-readable-p file) (not (file-directory-p file)))
          (error "File is not readable"))
        (let* ((visited (find-buffer-visiting file))
               (buffer (or visited (find-file-noselect file 'nowarn)))
               result job)
          (unwind-protect
              (with-timeout (indent-lint-batch-timeout
                             (list 100 "Timed out"))
                (setq job (indent-lint--start
                           buffer nil
                           (lambda (code output) (setq result (list code output)))))
                (while (not result)
                  (accept-process-output nil 0.05))
                result)
            (indent-lint--cancel job)
            (unless visited
              (kill-buffer buffer)))))
    (error (list 3 (error-message-string err)))))

(defun indent-lint--batch-check (file &optional json)
  "Check FILE, print diagnostics as JSON when requested and return a status."
  (pcase-let ((`(,status ,output) (indent-lint--batch-result file)))
    (cond
     (json
      (princ (json-encode
              (append (list :file file :status status
                            :diagnostics (vconcat
                                          (when (< status 2)
                                            (indent-lint--diagnostics output))))
                      (when (> status 1) (list :error output)))))
      (terpri))
     ((< status 2)
      (princ (indent-lint--label-output file output)))
     ((= status 100)
      (message "Indent Lint timed out checking %s" file))
     (t
      (message "Indent Lint could not check %s: %s" file output)))
    status))

;;;###autoload
(defun indent-lint-batch ()
  "Check files in `command-line-args-left' and exit Emacs.
A leading --json emits one JSON object per file instead of text.
Use -- to end options.  Exit with 0 for clean files, 1 for mismatches,
2 for a diff error, 3 for an indentation error, or 100 for a timeout."
  (unless noninteractive
    (user-error "Use indent-lint-batch only with --batch"))
  (let* ((files command-line-args-left)
         (json (when (equal (car files) "--json") (pop files)))
         (status 0))
    (when (equal (car files) "--") (pop files))
    (dolist (file files)
      (setq status (max status (indent-lint--batch-check file json))))
    (kill-emacs status)))

(provide 'indent-lint)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; indent-lint.el ends here
