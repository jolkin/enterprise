(uiop:define-package #:opsat-v3/odo/relaxation
    (:use #:cl
          #:alexandria)
  (:import-from #:odo)
  (:export #:make-temporal-relaxation
           #:get-temporal-relaxation-value
           #:make-temporal-and-chance-constraint-relaxation
           #:get-chance-constraint-relaxation-value))

(in-package #:opsat-v3/odo/relaxation)

(defclass %constraint-relaxation ()
  ((constraint
    :reader odo:constraint-relaxation-constraint
    :initarg :constraint)))

(defclass %continuous-temporal-relaxation (%constraint-relaxation)
  ((bound
    :reader odo:constraint-relaxation-bound
    :initarg :bound)

   (value
    :reader odo:constraint-relaxation-value
    :initarg :value
    :initform 0)))

(defmethod print-object ((cr %continuous-temporal-relaxation) stream)
  (format stream "<Continuous Temporal Relaxation: ~A, ~A = ~A>"
          (odo:name (odo:constraint-relaxation-constraint cr))
          (odo:constraint-relaxation-bound cr)
          (odo:relaxation-cost cr)))

(defclass %constraint-suspension (%constraint-relaxation)
  ())

(defmethod print-object ((cr %constraint-suspension) stream)
  (format stream "<Constraint Suspension: ~A>"
          (odo:name (odo:constraint-relaxation-constraint cr))))

(defclass %chance-constraint-relaxation (%constraint-relaxation)
  ((value
    :reader odo:constraint-relaxation-value
    :initarg :value
    :initform 0)))

(defmethod print-object ((cr %chance-constraint-relaxation) stream)
  (format stream "<Chance Constraint Relaxation: ~A = ~A>"
          (odo:name (odo:constraint-relaxation-constraint cr))
          (odo:relaxation-cost cr)))

(defclass %relaxation ()
  ((constraint-relaxations
    :reader odo:relaxation-list
    :initarg :constraint-relaxations
    :initform nil)

   (constraint2relaxation
    :reader constraint2relaxation
    :initarg :constraint2relaxation
    :initform nil)

   (chance-constraint2relaxation
    :reader chance-constraint2relaxation
    :initarg :chance-constraint2relaxation
    :initform nil)))


(defun make-temporal-relaxation (constraint2relaxation)
  (let ((constraint-relaxations nil))
    (loop :for cr-info :in constraint2relaxation
          :for cr := (make-instance '%continuous-temporal-relaxation
                                    :constraint (car (car cr-info))
                                    :bound (cdr (car cr-info))
                                    :value (cdr cr-info))
          :do (push cr constraint-relaxations))
    (make-instance '%relaxation
                   :constraint-relaxations constraint-relaxations
                   :constraint2relaxation constraint2relaxation)))

(defun make-temporal-and-chance-constraint-relaxation (constraint2relaxation chance-constraint2relaxation)
  (let ((constraint-relaxations nil))
    (loop :for cr-info :in constraint2relaxation
          :for cr := (make-instance '%continuous-temporal-relaxation
                                    :constraint (car (car cr-info))
                                    :bound (cdr (car cr-info))
                                    :value (cdr cr-info))
          :do (push cr constraint-relaxations))
    (loop :for cr-info :in chance-constraint2relaxation
          :for cr := (make-instance '%chance-constraint-relaxation
                                    :constraint (car cr-info)
                                    :value (cdr cr-info))
          :do (push cr constraint-relaxations))
    (make-instance '%relaxation
                   :constraint-relaxations constraint-relaxations
                   :constraint2relaxation constraint2relaxation
                   :chance-constraint2relaxation chance-constraint2relaxation)))

(defun get-temporal-relaxation-value (relaxation constraint bound)
  (alexandria:assoc-value (constraint2relaxation relaxation) (cons constraint bound)
                          :test #'constraint-bound-type-comparator))

(defun constraint-bound-type-comparator (a b)
  (and ;; constraint the same
   (equal (odo:name (car a)) (odo:name (car b)))
   ;; bound type the same
   (eql (cdr a) (cdr b))))

(defun get-chance-constraint-relaxation-value (relaxation chance-constraint)
  (alexandria:assoc-value (chance-constraint2relaxation relaxation) chance-constraint
                          :test #'(lambda (a b) (equal (odo:name a) (odo:name b)))))


;; Implement Odo relaxation API

(defmethod odo:type ((cr %continuous-temporal-relaxation))
  (make-instance 'odo:continuous-temporal-relaxation))

(defmethod odo:type ((cr %constraint-suspension))
  (make-instance 'odo:constraint-suspension))

(defmethod odo:type ((cr %chance-constraint-relaxation))
  (make-instance 'odo:chance-constraint-relaxation))

(defmethod odo:type ((r %relaxation))
  (make-instance 'odo:relaxation))

(defmethod odo:relaxation-p ((r %relaxation))
  t)

(defmethod odo:constraint-relaxation-p ((cr %constraint-relaxation))
  t)

(defmethod odo:continuous-temporal-relaxation-p ((cr %continuous-temporal-relaxation))
  t)

(defmethod odo:constraint-suspension-p ((cr %constraint-suspension))
  t)

(defmethod odo:chance-constraint-relaxation-p ((cr %chance-constraint-relaxation))
  t)

(defmethod odo:relaxation-cost ((cr %continuous-temporal-relaxation))
  (get-temporal-relaxation-cost cr))

(defmethod odo:relaxation-cost ((cr %constraint-suspension))
  (let ((constraint (odo:constraint-relaxation-constraint cr)))
    (assert (and (odo:annotation constraint :relaxable-p)
                 (numberp (odo:annotation constraint :relaxation-cost))))
    (odo:annotation constraint :relaxation-cost)))

(defmethod odo:relaxation-cost ((cr %chance-constraint-relaxation))
  (get-chance-constraint-relaxation-cost cr))

(defmethod odo:relaxation-cost ((r %relaxation))
  (apply #'+ (mapcar #'odo:relaxation-cost (odo:relaxation-list r))))

(defun get-temporal-relaxation-cost (cr)
  (let* ((stc (odo:constraint-relaxation-constraint cr))
         (bound (odo:constraint-relaxation-bound cr))
         (val (odo:constraint-relaxation-value cr))
         (lb-relaxable-p (odo:annotation stc :lb-relaxable-p))
         (ub-relaxable-p (odo:annotation stc :ub-relaxable-p))
         (lb-cost-ratio (odo:annotation stc :lb-cost-ratio))
         (ub-cost-ratio (odo:annotation stc :ub-cost-ratio))
         (contingent-p (typep (odo:type stc)
                              'odo:contingent-constraint)))
    (unless (= val 0)
      (assert (and (or (not (equal bound :UB)) ub-relaxable-p)
                   (or (not (equal bound :LB)) lb-relaxable-p))))
    (let (cost)
      (if (equal bound :UB)
          (setf cost (* val ub-cost-ratio))
          (setf cost (* val lb-cost-ratio)))
      (if contingent-p
          (- cost)
          cost))))

(defun get-chance-constraint-relaxation-cost (cr)
  (let* ((cc (odo:constraint-relaxation-constraint cr))
         (val (odo:constraint-relaxation-value cr))
         (relaxation-p (odo:annotation cc :relaxable-p))
         (cost-ratio (odo:annotation cc :cost-ratio)))
    (assert relaxation-p)
    (* cost-ratio val)))
