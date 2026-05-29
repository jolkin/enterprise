(in-package #:chance-constraint)

(defclass chance-constraint ()
  ((requirements
    :type (or list temporal-network)
    :initarg :requirements
    :accessor requirements)
   (max-prob-violation
    :type (real 0 1)
    :initarg :max-prob-violation
    :accessor max-prob-violation)
   (name
    :type string
    :initarg :name
    :reader name)
   (id
    :type symbol
    :initarg :id
    :initform (gensym "CHANCE-CONSTRAINT-")
    :reader id)
   (source
    :initarg :source
    :initform nil
    :reader source)))

(defclass relaxable-chance-constraint (chance-constraint)
  ((relaxable?
    :initarg :relaxable?
    :accessor cc-relaxable?
    :initform nil
    :documentation
    "Indicates if the chance constraint can be relaxed.")

   (cost-ratio
    :initarg :cost-ratio
    :accessor cc-cost-ratio
    :initform nil
    :documentation
    "A linear function gradient: indicates the ratio
   between cost and the relaxation of cc.")

   (relaxed?
    :initarg :relaxed?
    :accessor cc-relaxed?
    :initform nil
    :documentation
    "Indicates if cc has been relaxed.")

   (original-max-prob
    :initarg :original-max-prob
    :accessor cc-original-max-prob
    :initform nil
    :documentation
    "Stores the original value of cc."))

  (:documentation "This is the base object representing a relaxable cc constraint. It subclasses the chance-constraint class."))

(defclass chance-constraint-relaxation ()

  ((constraint
    :initarg :constraint
    :accessor ccr-constraint
    :initform nil
    :documentation
    "The relaxable-cc object this relaxation is being applied to.")

   (relaxing?
    :initarg :relaxing?
    :accessor ccr-relaxing?
    :initform nil
    :documentation
    "Indicate if the cc is being relaxed.")

   (relaxed-max-prob
    :initarg :relaxed-max-prob
    :accessor ccr-relaxed-max-prob
    :initform nil
    :documentation
    "The relaxed cc."))

  (:documentation
   "This object holds information about the relaxation to a relaxable-chance-constraint."))

(defmethod print-object ((relaxation chance-constraint-relaxation) stream)
  (print-unreadable-object (relaxation stream :type t)
    (when (ccr-relaxing? relaxation)
      (with-slots (original-max-prob) (ccr-constraint relaxation)
        (format stream "~a (~A-->~A)" (name (ccr-constraint relaxation)) original-max-prob (ccr-relaxed-max-prob relaxation))))))

