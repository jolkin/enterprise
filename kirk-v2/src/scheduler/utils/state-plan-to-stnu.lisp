(in-package #:%kirk-v2/scheduler/utils)

;; we're adapting some OpSAT code for going from constraints to temporal-networks
;; see https://git.mers.csail.mit.edu/mars-toolkit/opsat-v3/-/blob/master/src/subsolvers/temporal-networks/stnu.lisp
(defun state-plan-to-stnu (state-plan)
  "Extract a temporal-networks:stnu from an odo:state-plan. Assume the plan is already known to be
   controllable."
  ;; (handler-bind ((error #'invoke-debugger)) (error state-plan))
  (let* ((network (tn:make-simple-temporal-network-with-uncertainty (odo:name state-plan)))
         (stcs (odo:constraint-list state-plan))
         (episodes (odo:goal-episode-list state-plan))
         (uncontrollable-events (make-hash-table :test #'equal)))

    ;; convert and add STC constraints into a temporal network.
    (iter (for stc in stcs)
          (for contingent-p = (typep (odo:type stc)
                                     'odo:contingent-constraint))
          (let ((res (op:process-constraint stc network nil
                                         :contingent-p contingent-p
                                         :uncontrollable-events uncontrollable-events
                                         :risk-allocation nil)))
            (when (eql res :UNCONTROLLABLE)
              (error "scheduler received uncontrollable state plan"))))

    ;; pull STC constraints from episodes and add them into the same temporal network.
    (iter (for episode in episodes)
          (for temporal-constraint = (odo:temporal-constraint episode))
          ;; TODO I'm sure this can be simplified. look up how to use `for' with `typep'
          (when temporal-constraint
            ;; making a constraint doesn't seem necessary when compiling an STNU from RMPL
            (let* ((contingent-p (typep (odo:type temporal-constraint)
                                        'odo:contingent-constraint))
                   (res (op:process-constraint temporal-constraint network nil
                                            :contingent-p contingent-p
                                            :uncontrollable-events uncontrollable-events
                                            :risk-allocation nil)))
              (if (eql res :UNCONTROLLABLE)
                (error "scheduler received uncontrollable state plan")))))
    network))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Function for turning Odo constraints into temporal-network constraints.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; (defun process-constraint (constraint network
;;                            &key contingent-p uncontrollable-events)
;;   (let* ((expr (odo:expression constraint)))
;;     ;; (print expr)
;;     (multiple-value-bind (stc-p from to lb ub gamma- gamma+)
;;         (%process-expression (odo:operator expr) expr)
;;       (when (and stc-p
;;                  contingent-p
;;                  uncontrollable-events)
;;         (if (gethash to uncontrollable-events)
;;             ;; Two contingent constraints both point to a same event, uncontrollable
;;             (return-from process-constraint :UNCONTROLLABLE)
;;             (setf (gethash to uncontrollable-events) t)))
;;       (when stc-p
;;         (if contingent-p
;;             (progn
;;               ;; Contingent constraint must have its lower bound smaller or equal to its upper bound
;;               (assert (or (equal lb odo:+-infinity+)
;;                           (equal ub odo:+infinity+)
;;                           (>= ub lb)))

;;               (make-instance 'tn:simple-contingent-temporal-constraint
;;                              :from-event (intern (format nil "~A" (odo:name from)))
;;                              :to-event (intern (format nil "~A" (odo:name to)))
;;                              :network network
;;                              :lower-bound (if (equal lb odo:+-infinity+)
;;                                               +double-negative-inf+
;;                                               lb)
;;                              :upper-bound (if (equal ub odo:+infinity+)
;;                                               +double-inf+
;;                                               ub)
;;                              :min-observation-delay (if (equal gamma- odo:+-infinity+)
;;                                                         +double-negative-inf+
;;                                                         gamma-)
;;                              :max-observation-delay (if (equal gamma+ odo:+infinity+)
;;                                                         +double-inf+
;;                                                         gamma+)
;;                              :name (odo:name constraint)))

;;             (make-instance 'tn:simple-temporal-constraint
;;                            :from-event (intern (format nil "~A" (odo:name from)))
;;                            :to-event (intern (format nil "~A" (odo:name to)))
;;                            :network network
;;                            :lower-bound (if (equal lb odo:+-infinity+)
;;                                             +double-negative-inf+
;;                                             lb)
;;                            :upper-bound (if (equal ub odo:+infinity+)
;;                                             +double-inf+
;;                                             ub)
;;                            :name (odo:name constraint)))))))

;; (defgeneric %process-expression (type expr)
;;   (:documentation "Given an Odo expression, make sure it implies a determined
;; STC constraint. Return from-event, to-event, lower-bound, and upper-bound."))

;; (defmethod %process-expression ((type (eql 'odo:simple-temporal)) expr)
;;   (values t
;;           (odo:argument-value expr 'from)
;;           (odo:argument-value expr 'to)
;;           (odo:argument-value expr 'lower-bound)
;;           (odo:argument-value expr 'upper-bound)
;;           (odo:argument-value expr 'min-observation-delay)
;;           (odo:argument-value expr 'max-observation-delay)))

;; (defmethod %process-expression ((type (eql 'odo:soft-simple-temporal)) expr)
;;   (let ((lb-slack (odo:argument-value expr 'lower-bound-slack))
;;         (ub-slack (odo:argument-value expr 'upper-bound-slack)))
;;     ;; For soft simple temporal constraints, make sure slack variables
;;     ;; are assigned.
;;     (when (odo:variable-p lb-slack)
;;       (assert (odo:assigned-p lb-slack))
;;       (setf lb-slack (odo:assigned-value lb-slack)))
;;     (when (odo:variable-p ub-slack)
;;       (assert (odo:assigned-p ub-slack))
;;       (setf ub-slack (odo:assigned-value ub-slack)))
;;     (values t
;;             (odo:argument-value expr 'from)
;;             (odo:argument-value expr 'to)
;;             (- (odo:argument-value expr 'lower-bound)
;;                lb-slack)
;;             (+ (odo:argument-value expr 'upper-bound)
;;                ub-slack))))

;; (defmethod %process-expression ((type (eql 'odo:->)) expr)
;;   ;; Canonicalization should have changed left into a boolean variable.
;;   (let ((boolean-left (odo:argument-value expr 'left))
;;         (stc-right (odo:argument-value expr 'right)))
;;     ;; For -> constraints, make sure left is assigned.
;;     (assert (odo:variable-p boolean-left))
;;     (assert (odo:assigned-p boolean-left))
;;     (if (eql (odo:assigned-value boolean-left) t)
;;         (%process-expression (odo:operator stc-right) stc-right)
;;         nil)))

;; (defclass %relaxation ()
;;   ((constraint-relaxations
;;     :reader odo:relaxation-list
;;     :initarg :constraint-relaxations
;;     :initform nil)

;;    (constraint2relaxation
;;     :reader constraint2relaxation
;;     :initarg :constraint2relaxation
;;     :initform nil)

;;    (chance-constraint2relaxation
;;     :reader chance-constraint2relaxation
;;     :initarg :chance-constraint2relaxation
;;     :initform nil)))

;; (defun make-temporal-relaxation (constraint2relaxation)
;;   (let ((constraint-relaxations nil))
;;     (loop :for cr-info :in constraint2relaxation
;;           :for cr := (make-instance '%continuous-temporal-relaxation
;;                                     :constraint (car (car cr-info))
;;                                     :bound (cdr (car cr-info))
;;                                     :value (cdr cr-info))
;;           :do (push cr constraint-relaxations))
;;     (make-instance '%relaxation
;;                    :constraint-relaxations constraint-relaxations
;;                    :constraint2relaxation constraint2relaxation)))

;; (defun make-temporal-and-chance-constraint-relaxation (constraint2relaxation chance-constraint2relaxation)
;;   (let ((constraint-relaxations nil))
;;     (loop :for cr-info :in constraint2relaxation
;;           :for cr := (make-instance '%continuous-temporal-relaxation
;;                                     :constraint (car (car cr-info))
;;                                     :bound (cdr (car cr-info))
;;                                     :value (cdr cr-info))
;;           :do (push cr constraint-relaxations))
;;     (loop :for cr-info :in chance-constraint2relaxation
;;           :for cr := (make-instance '%chance-constraint-relaxation
;;                                     :constraint (car cr-info)
;;                                     :value (cdr cr-info))
;;           :do (push cr constraint-relaxations))
;;     (make-instance '%relaxation
;;                    :constraint-relaxations constraint-relaxations
;;                    :constraint2relaxation constraint2relaxation
;;                    :chance-constraint2relaxation chance-constraint2relaxation)))

;; (defun get-temporal-relaxation-value (relaxation constraint bound)
;;   (alexandria:assoc-value (constraint2relaxation relaxation) (cons constraint bound)
;;                           :test #'constraint-bound-type-comparator))

;; (defun constraint-bound-type-comparator (a b)
;;   (and ;; constraint the same
;;    (equal (odo:name (car a)) (odo:name (car b)))
;;    ;; bound type the same
;;    (eql (cdr a) (cdr b))))
