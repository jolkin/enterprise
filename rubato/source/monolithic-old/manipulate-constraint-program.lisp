(in-package #:rubato/monolithic-old)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; ADD-STNU-VARIABLES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun add-stnu-variables (constraint-program stnu
                           &key ((:mapping stnu-variables))
                                ((:initializing variable-assignments)))
  (do-constraints (constraint stnu)
    (when (typep constraint 'simple-contingent-temporal-constraint)
      (let* ((mean (/ (+ (lower-bound constraint)
                         (upper-bound constraint)) 2))
             (lb-variable (make-instance 'continuous-variable
                                         :lower-bound 0
                                         :upper-bound mean))
             (ub-variable (make-instance 'continuous-variable
                                         :lower-bound mean)))
        (add-variable! constraint-program lb-variable)
        (add-variable! constraint-program ub-variable)
        (setf (gethash (list constraint :lb) stnu-variables) lb-variable)
        (setf (gethash (list constraint :ub) stnu-variables) ub-variable)
        (setf (gethash lb-variable variable-assignments)
              (lower-bound constraint))
        (setf (gethash ub-variable variable-assignments)
              (upper-bound constraint))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; ADD-CHANCE-CONSTRAINT and helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun add-chance-constraint (constraint-program chance-constraint pstn
                              pstn-to-stnu stnu-variables)
  (let ((individual-risks))
    (do-prob-durs (ptc pstn)
      (push (make-risk-expression ptc pstn-to-stnu stnu-variables)
            individual-risks))
    (add-constraint! constraint-program
                     (make-instance 'expression-constraint
                                    :expression (apply #'e+ individual-risks)
                                    :upper-bound (max-prob-violation
                                                  chance-constraint)))))

(defun make-risk-expression (pstn-constraint pstn-to-stnu stnu-variables)
  (let* ((stnu-constraint (gethash pstn-constraint pstn-to-stnu))
         (lb-var (gethash (list stnu-constraint :lb) stnu-variables))
         (ub-var (gethash (list stnu-constraint :ub) stnu-variables))
         (distribution (make-distribution pstn-constraint)))
    (e- 1 (e- (ecdf distribution ub-var)
              (ecdf distribution lb-var)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; ADD-CYCLE-CONSTRAINT
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun add-cycle-constraint (constraint-program distance-graph-cycle
                             stnu-variables)
  (let ((cycle-weight 0))
    (dolist (edge distance-graph-cycle)
      (destructuring-bind (constraint direction) edge
        (let (edge-weight)
          (etypecase constraint
            (simple-temporal-constraint
             (ecase direction
               (:lb (setf edge-weight (e- (lower-bound constraint))))
               (:ub (setf edge-weight (upper-bound constraint)))))
            (simple-contingent-temporal-constraint
             (ecase direction
               (:lb (setf edge-weight (gethash edge stnu-variables)))
               (:ub (setf edge-weight (e- (gethash edge stnu-variables)))))))
          (setf cycle-weight (e+ cycle-weight edge-weight)))))
    (add-constraint! constraint-program
                     (make-instance 'expression-constraint
                                    :expression cycle-weight
                                    :lower-bound 0))))
