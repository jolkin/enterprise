(in-package #:rubato/monolithic-old)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; MAKE-STNU-FROM-PSTN and helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun make-stnu-from-pstn (pstn &key ((:mapping pstn-to-stnu)))
  (let ((stnu (make-simple-temporal-network-with-uncertainty "")))
    (do-constraints (constraint pstn)
      (let ((projected-constraint (project constraint stnu)))
        (setf (gethash constraint pstn-to-stnu) projected-constraint)))
    stnu))

(defun project (pstn-constraint stnu)
  (etypecase pstn-constraint
    (simple-temporal-constraint
     (copy-into-network pstn-constraint stnu
                        :type 'simple-temporal-constraint))
    (probabilistic-temporal-constraint
     (let ((parameters (dist-parameters pstn-constraint))
           (mean)
           (variance))
       (ecase (dist-type pstn-constraint)
         (uniform
          (setf mean (/ (+ (getf parameters :lower-bound)
                           (getf parameters :upper-bound)) 2))
          (setf variance (/ (expt (- (getf parameters :upper-bound)
                                     (getf parameters :lower-bound))
                                  2) 12)))
         (normal
          (setf mean (getf parameters :mean))
          (setf variance (getf parameters :variance))))
       (copy-into-network pstn-constraint stnu
                          :type 'simple-contingent-temporal-constraint
                          :lower-bound (- mean (sqrt variance))
                          :upper-bound (+ mean (sqrt variance)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; UPDATE-STNU
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun update-stnu (stnu-variables solution)
  ;; Hash table STNU-VARIABLES already contains references to
  ;; constraints inside the STNU.
  (maphash
   #'(lambda (distance-graph-edge risk-allocation-variable)
       (destructuring-bind (constraint direction) distance-graph-edge
         (let ((assignment (assignment solution risk-allocation-variable)))
           (ecase direction
             (:lb (setf (lower-bound constraint) assignment))
             (:ub (setf (upper-bound constraint) assignment))))))
   stnu-variables))
