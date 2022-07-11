(uiop:define-package #:rmpl/lang/choice
    (:use #:cl
          #:rmpl/doc)
  (:import-from #:odo)
  (:import-from #:rmpl/lang/symbol-defs
                #:choose-one))

(in-package #:rmpl/lang/choice)

(defsection @rmpl/lang/choice (:title "Choice")
  (choose-one function))

(defun choose-one (&rest options)
  (odo:make-enumerated-variable :members options))
