(uiop:define-package #:rmpl/lang/package
    (:use #:cl
          #:rmpl/doc
          #:rmpl/environment)
  (:shadowing-import-from #:rmpl/lang/symbol-defs
                          #:defpackage
                          #:in-package)
  (:shadowing-import-from #:rmpl/package
                          #:ensure-package
                          #:find-package))

(cl:in-package #:rmpl/lang/package)

(defsection @rmpl/lang/package (:title "RMPL Packages")
  "This section describes the package capabilities of RMPL."
  (defpackage macro)
  (in-package macro))

(defmacro defpackage (package &rest options)
  "This currently a very simple defpackage form that expands to
~UIOP:DEFINE-PACKAGE~ with all options passed on and ~:RMPL/LANG~ added to the
use list. It is recommended to keep package forms simple for the time being,
as this may change in the future."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (funcall 'ensure-package ,@(uiop:parse-define-package-form package
                                                                (list* '(:use :rmpl/lang) options)))))

(defmacro in-package (package-designator)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf *package* (find-package ',package-designator))))
