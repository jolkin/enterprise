(in-package #:odo/model-api)

(defsection @odo/model-api/chance-constraint (:title "Chance Constraints")
  "A chance constraint is a conjunction of constraints that must hold
with some allowed probability of failure.

If a disjunctive chance constraint is required, one of the constraints
can be a disjunction constraint.

#### Classes ####"
  (odo:chance-constraint class)
  (odo:odo-chance-constraint class)
  (odo:chance-constraint-p generic-function)
  (odo:odo-chance-constraint-p generic-function)
  (odo:temporal-chance-constraint class)
  (odo:temporal-chance-constraint-p generic-function)
  "#### Constructors ####"
  (odo:make-chance-constraint function)
  (odo:make-temporal-chance-constraint function)
  "#### Iterators ####"
  (odo:cc-constraint-iterator generic-function)
  "#### Properties ####"
  (odo:cc-name generic-function)
  (odo:cc-constraint-list generic-function)
  (odo:failure-probability generic-function)
  (odo:cc-failure-probability generic-function))



(defclass odo:chance-constraint (odo:object)
  ()
  (:documentation
   "Represents an object responding to the Odo chance constraint API."))

(utils:define-renamed-class odo:odo-chance-constraint odo:chance-constraint)

(defgeneric odo:chance-constraint-p (cc)
  (:documentation
   "Returns T iff `CC` is an Odo chance constraint.")
  (:method ((cc t))
    nil))

(utils:define-renamed-generic (odo:odo-chance-constraint-p odo:chance-constraint-p) (cc))



(defclass odo:temporal-chance-constraint (odo:chance-constraint)
  ()
  (:documentation
   "An Odo temporal chance constraint is a specialized chance constraint that applies to all the temporal requirement constraints in the problem."))

(defgeneric odo:temporal-chance-constraint-p (cc)
  (:documentation
   "Returns T iff `CC` is an Odo temporal chance constraint.")
  (:method ((cc t))
    nil))


(utils:define-renamed-generic (odo:cc-name odo:name) (cc))

(utils:define-renamed-generic (odo:cc-constraint-list odo:constraint-list) (cc))

(defgeneric odo:failure-probability (cc)
  (:documentation
   "Returns the allowed failure-probability of `CC`."))

(utils:define-renamed-generic (odo:cc-failure-probability odo:failure-probability :redirect t) (cc))


;;; Constructor
(defun odo:make-chance-constraint (&key
                                     name
                                     constraints
                                     failure-probability
                                     annotations
                                   &allow-other-keys)
  "Instantiate and return a new chance-constraint."
  (odo:make-instance 'odo:chance-constraint
                     :name (or name (gensym (uiop:standard-case-symbol-name 'chance-constraint)))
                     :constraints constraints
                     :failure-probability failure-probability
                     :annotations annotations))

(defun odo:make-temporal-chance-constraint (&key
                                       name
                                       failure-probability
                                       annotations
                                     &allow-other-keys)
  "Instantiate and return a new chance-constraint."
  (odo:make-instance 'odo:temporal-chance-constraint
                     :name (or name (gensym (uiop:standard-case-symbol-name 'chance-constraint)))
                     :failure-probability failure-probability
                     :annotations annotations))


;;; Iterators

(utils:define-renamed-generic (odo:cc-constraint-iterator odo:constraint-iterator) (cc))


;;; Equality and Copying

(defmethod odo:equal-p-by-type (left right
                                (left-type odo:chance-constraint)
                                (right-type odo:chance-constraint))
  (and
   (eq left-type right-type)
   (equal (odo:name left)
          (odo:name right))
   (odo:equal-p (odo:constraint-list left)
                (odo:constraint-list right))
   (eql (odo:failure-probability left)
        (odo:failure-probability right))
   (utils:plist-equal (odo:annotation-plist left)
                      (odo:annotation-plist right))))

(defmethod odo:copy-by-type (cc (type odo:chance-constraint) &key context)
  (odo:make-chance-constraint :name (odo:name cc)
                              :constraints (mapcar #'(lambda (c) (odo:copy c :context context))
                                                   (odo:constraint-list cc))
                              :failure-probability (odo:failure-probability cc)
                              :annotations (copy-list (odo:annotation-plist cc))))

(defmethod odo:copy-by-type (cc (type odo:temporal-chance-constraint) &key context)
  (declare (ignore context))
  (odo:make-temporal-chance-constraint :name (odo:name cc)
                                       :failure-probability (odo:failure-probability cc)
                                       :annotations (copy-list (odo:annotation-plist cc))))
