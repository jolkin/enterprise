(uiop:define-package #:opsat-v3/subsolvers/temporal-networks/common
    (:use #:cl
          #:opsat-v3/odo/csp-view
          #:opsat-v3/odo/relaxation
          #:iterate)
  (:import-from #:temporal-networks)
  (:import-from #:itc-v2)
  (:import-from #:mtk-utils-infinity
                #:+inf+
                #:+-inf+)
  (:import-from #:odo)
  (:export #:get-constraints-handled-by-subsolver
           #:process-constraint
           #:reif-left
           #:stc-operator-p
           #:reif-operator-p
           #:lower-bound
           #:upper-bound))

(in-package #:opsat-v3/subsolvers/temporal-networks/common)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Generic (in the non-Lisp sense) sanity-checking function for making
;;; sure that a temporal network subsolver is capable of solving the problem
;;; handed to it by a search node.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun get-constraints-handled-by-subsolver (state-space pred)
  "Filter out the constraints in CSP that can be handled by the subsolver.
   The subsolver should provide PRED as a function, which given a constraint,
   should return whether the subsolver can handle it. For constraints
   that cannot be handled by the subsolver, two things should be true:
   a) Their scopes should have been fully assigned by the search process.
   b) They should already be satisfied."
  (let ((csp (make-csp-view-from-state state-space
              :default-view-type :canonical))
        (constraints))
    (iter (with it = (odo:constraint-iterator csp))
          (for c next (if (odo:it-done it) (terminate)
                                       (odo:it-next it)))
          (if (funcall pred c)
              (push c constraints)
              (let ((expr (odo:expression c)))
                (assert (every #'odo:assigned-p (odo:scope expr)))
                (assert (odo:eval-expression expr)))))
    constraints))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Function for turning Odo constraints into temporal-network constraints.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun process-constraint (constraint network relaxation
                           &key contingent-p uncontrollable-events)
  (let* ((expr (odo:expression constraint))
         (lb-relaxed-value 0)
         (ub-relaxed-value 0)
         (tn-constraint-class (if contingent-p
                                  'tn:simple-contingent-temporal-constraint
                                  'tn:simple-temporal-constraint)))
    (when relaxation
      (setf lb-relaxed-value
            (or (get-temporal-relaxation-value relaxation constraint :LB)
                0)))
    (when relaxation
      (setf ub-relaxed-value
            (or (get-temporal-relaxation-value relaxation constraint :UB)
                0)))
    (multiple-value-bind (stc-p from to lb ub)
        (%process-expression (odo:operator expr) expr)
      (when (and stc-p
                 contingent-p
                 uncontrollable-events)
        (if (gethash to uncontrollable-events)
            ;; Two contingent constraints both point to a same event, uncontrollable
            (return-from process-constraint :UNCONTROLLABLE)
            (setf (gethash to uncontrollable-events) t)))
      (when stc-p
        (when contingent-p
          ;; Contingent constraint must have its lower bound smaller or equal to its upper bound
          (assert (or (equal lb odo:+-infinity+)
                      (equal ub odo:+infinity+)
                      (>= (+ ub ub-relaxed-value)
                          (- lb lb-relaxed-value)))))
        (make-instance tn-constraint-class
                       :from-event (intern (format nil "~A" (odo:name from)))
                       :to-event (intern (format nil "~A" (odo:name to)))
                       :network network
                       :lower-bound (if (equal lb odo:+-infinity+)
                                        +-inf+
                                        (- lb lb-relaxed-value))
                       :upper-bound (if (equal ub odo:+infinity+)
                                        +inf+
                                        (+ ub ub-relaxed-value))
                       :name (odo:name constraint))))))

(defgeneric %process-expression (type expr)
  (:documentation "Given an Odo expression, make sure it implies a determined
STC constraint. Return from-event, to-event, lower-bound, and upper-bound."))

(defmethod %process-expression ((type (eql 'odo:simple-temporal)) expr)
  (values t
          (odo:argument-value expr 'from)
          (odo:argument-value expr 'to)
          (odo:argument-value expr 'lower-bound)
          (odo:argument-value expr 'upper-bound)))

(defmethod %process-expression ((type (eql 'odo:soft-simple-temporal)) expr)
  (let ((lb-slack (odo:argument-value expr 'lower-bound-slack))
        (ub-slack (odo:argument-value expr 'upper-bound-slack)))
    ;; For soft simple temporal constraints, make sure slack variables
    ;; are assigned.
    (when (odo:variable-p lb-slack)
      (assert (odo:assigned-p lb-slack))
      (setf lb-slack (odo:assigned-value lb-slack)))
    (when (odo:variable-p ub-slack)
      (assert (odo:assigned-p ub-slack))
      (setf ub-slack (odo:assigned-value ub-slack)))
    (values t
            (odo:argument-value expr 'from)
            (odo:argument-value expr 'to)
            (- (odo:argument-value expr 'lower-bound)
               lb-slack)
            (+ (odo:argument-value expr 'upper-bound)
               ub-slack))))

(defmethod %process-expression ((type (eql 'odo:->)) expr)
  ;; Canonicalization should have changed left into a boolean variable.
  (let ((boolean-left (odo:argument-value expr 'left))
        (stc-right (odo:argument-value expr 'right)))
    ;; For -> constraints, make sure left is assigned.
    (assert (odo:variable-p boolean-left))
    (assert (odo:assigned-p boolean-left))
    (if (eql (odo:assigned-value boolean-left) t)
        (%process-expression (odo:operator stc-right) stc-right)
        nil)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Function for retrieving a temporal constriant's guard. Used for
;;; conflict extraction.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun reif-left (constraint)
  "Get the left boolean variable if CONSTRAINT is a reif."
  (when (reif-operator-p constraint)
    (let ((left (odo:argument-value
                 (odo:expression constraint) 'left)))
      (assert (and (odo:variable-p left)
                   (odo:boolean-domain-p left)))
      left)))

(defun reif-operator-p (constraint)
  (let ((expr (if (odo:constraint-p constraint)
                  (odo:expression constraint)
                  constraint)))
    (and (odo:application-expression-p expr)
         (eql 'odo:-> (odo:operator expr)))))

(defun stc-operator-p (constraint)
  (let ((expr (if (odo:constraint-p constraint)
                  (odo:expression constraint)
                  constraint)))
    (and (odo:application-expression-p expr)
         (or (eql 'odo:simple-temporal (odo:operator expr))
             (eql 'odo:soft-simple-temporal (odo:operator expr))))))

(defun lower-bound (constraint)
  (let ((expr (if (odo:constraint-p constraint)
                  (odo:expression constraint)
                  constraint)))
    (when (reif-operator-p expr)
      (setf expr (odo:argument-value expr 'right)))
    (odo:argument-value expr 'lower-bound)))

(defun upper-bound (constraint)
  (let ((expr (if (odo:constraint-p constraint)
                  (odo:expression constraint)
                  constraint)))
    (when (reif-operator-p expr)
      (setf expr (odo:argument-value expr 'right)))
    (odo:argument-value expr 'upper-bound)))
