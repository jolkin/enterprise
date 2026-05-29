(uiop:define-package #:rmpl/lang/conditionals
    (:use #:cl
          #:alexandria
          #:rmpl/doc
          #:rmpl/lang/noop
          #:rmpl/lang/primitives)
  (:shadowing-import-from #:rmpl/lang/symbol-defs
                          #:guard
                          ))

(in-package #:rmpl/lang/conditionals)

(defsection @rmpl/lang/conditionals (:title "Conditionals")
  "This section describes common conditional statements that decompose into primitive operators"
  (guard macro))

(defmacro guard (expr &body body)
  `(simple-guard ,expr ,@body))
