(in-package #:mtk-executive)

(defsection @mtk-executive-clock-defs (:title "Basic Clock Definitions")
  (clock class)
  (clock-timestamp generic-function)
  (clock-sleep generic-function)
  (make-clock function))

(defclass clock ()
  ()
  (:documentation "Base class for clock implementations."))

(defgeneric clock-timestamp (clock)
  (:documentation
   "Return the wall time of CLOCK as a LOCAL-TIME:TIMESTAMP object."))

(defgeneric clock-sleep (clock seconds)
  (:documentation
   "Sleep for approximately SECONDS."))

(defun make-clock (clock-description)
  "Make a clock from the description.

+ If description is a symbol, MAKE-INSTANCE is called on it.

+ If description is a list, MAKE-INSTANCE is APPLY'ed to it.

+ Otherwise, CLOCK-DESCRIPTION is just returned.

If the class name is a keyword, the corresponding symbol is looked up in the
mtk-executive package."
  (cond
    ((null clock-description)
     (make-clock :wall-clock))
    ((or (symbolp clock-description)
         (listp clock-description))
     (destructuring-bind (name &rest args) (alex:ensure-list clock-description)
       (apply #'make-instance (if (keywordp name)
                                  (find-symbol (string name) :mtk-executive)
                                  name)
              args)))
    (t
     clock-description)))

(defun seconds-elapsed (start-timestamp stop-timestamp)
  "Return the seconds elapsed between two LOCAL-TIME:TIMESTAMP objects"
  (- (local-time:timestamp-to-unix stop-timestamp)
     (local-time:timestamp-to-unix start-timestamp)))
