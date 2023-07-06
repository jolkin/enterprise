(in-package #:mtk-executive)

(defsection @mtk-executive-clock-defs (:title "Basic Clock Definitions")
  (clock class)
  (clock-timestamp generic-function)
  (clock-sleep generic-function)
  (make-clock function))

(defclass clock ()
  ((tick-callbacks
    :initform nil
    :accessor tick-callbacks-of
    :documentation "A list of lambda functions to call when ticking")
   (should-tick
    :initform t
    :accessor should-tick-p
    :documentation "Whether the clock should run tick callbacks"))
  (:documentation "Base class for clock implementations."))

(defgeneric clock-timestamp (clock)
  (:documentation
   "Return the wall time of CLOCK as a LOCAL-TIME:TIMESTAMP object."))

(defgeneric clock-sleep (clock seconds)
  (:documentation
   "Sleep for approximately SECONDS."))

(defgeneric start-ticking (clock)
  (:documentation "When applicable, start running clock tick callbacks."))

(defgeneric stop-ticking (clock)
  (:documentation "When applicable, stop running clock tick callbacks."))

(defmethod register-tick ((my-clock clock) callback)
  (with-slots (tick-callbacks) my-clock
    (setf tick-callbacks (append tick-callbacks (list callback)))))

(defmethod tick ((my-clock clock))
  "Run all callbacks. If any returns `nil', ticks should stop"
  (unless (reduce #'(lambda (prev curr) (and prev curr))
                  (loop :for cb :in (tick-callbacks-of my-clock)
                        :collect (funcall cb)))
    (setf (should-tick-p my-clock) nil)))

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
