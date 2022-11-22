(in-package #:mtk-executive)

(defsection @mtk-executive-api-executive (:title "Executive API")
  "This section describes the various abstract classes and generic functions
meant for users of executives."
  (executive class)
  (define-executive-class macro)
  (executive-goal-types generic-function)
  (executive-name generic-function)
  (executive-version generic-function)
  (executive-of generic-function))

(defclass executive ()
  ()
  (:documentation
   "Abstract class defining an executive. Should not be instantiated
directly."))

(defmacro define-executive-class (name superclasses direct-slots &rest options)
  "Defines a new executive class and registers it.

In addition to the standard class OPTIONS, you can specify the following
options:

+ :GOAL-TYPES - A list of goal types this executive accepts.
+ :INITARG-TYPES - A list of pairs. Each pair is an initarg name and a
type. There is no need to specify initarg types for slot initargs if they have
a :TYPE defined."
  (let* ((goal-types (find :goal-types options :key #'car))
         (initarg-types (find :initarg-types options :key #'car))
         (options (set-difference options (list goal-types initarg-types))))
    `(progn
       (defclass ,name ,(or superclasses (list 'executive))
         ,direct-slots
         ,@options)
       ,@(unless (null goal-types)
           `((defmethod executive-goal-types ((executive ,name))
               (copy-list ',(cdr goal-types)))))
       ,@(unless (null initarg-types)
           (loop :for (initarg type) :in initarg-types
                 :collect `(defmethod class-initarg-type ((prototype ,name) (initarg (eql ,initarg)))
                             ',type)))
       (register-executive-class ',name))))

(defgeneric executive-goal-types (executive)
  (:documentation
   "Returns a list of class names for goal types that EXECUTIVE can support."))

(defgeneric executive-name (executive)
  (:documentation
   "Returns a string naming the executive."))

(defgeneric executive-version (executive)
  (:documentation
   "Returns a string with the version of the executive."))

(defgeneric executive-of (object)
  (:documentation
   "Returns the executive to which OBJECT is associated."))

(defgeneric observe-event! (executive event-id)
  (:documentation
  "Record the observation of a contingent event"))
