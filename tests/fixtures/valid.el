;;; valid.el --- Indentation fixture  -*- indent-tabs-mode: nil; -*-
(eval-and-compile
  (progn
    (defmacro indent-lint-fixture-demo (binding &rest body)
      "Evaluate BODY with BINDING."
      (declare (indent 1))
      `(let (,binding) ,@body))))
;; (put 'indent-lint-fixture-demo 'lisp-indent-function 0)
'(defmacro indent-lint-fixture-demo (&rest body)
   (declare (indent 0))
   body)

(indent-lint-fixture-demo (value "first
        content on line two")
  ;; This comment follows the macro's body indentation.
  (message "%s" value))
