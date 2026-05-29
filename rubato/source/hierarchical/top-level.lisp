(in-package #:rubato/hierarchical)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; MAPPINGS FROM RISK ALLOCATION SPACE TO ORIGINAL PROBLEM INPUTS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun map-assignment/risk-allocation-to-pstn/forward-implementation
       (assignment-ht ra-mappings &key pstn)
  (let ((risk-allocation-ht (make-hash-table :test #'eql)))
    (do-prob-durs (ptc pstn)
      (with-slots (pstn<=>ra-vars) ra-mappings
        (let* ((rv1 (bimap/map-forward pstn<=>ra-vars `(,ptc :lb)))
               (rv2 (bimap/map-forward pstn<=>ra-vars `(,ptc :ub)))
               (lb (gethash rv1 assignment-ht))
               (ub (gethash rv2 assignment-ht)))
          (setf (gethash ptc risk-allocation-ht) (list lb ub)))))
    risk-allocation-ht))

(defun map-assignment/risk-allocation-to-pstn/backward-implementation
       (assignment-ht ra-mappings)
  (let ((risk-allocation-ht (make-hash-table :test #'eql)))
    (iter
      (for (rv value) in-hashtable assignment-ht)
      (destructuring-bind (ptc bound-kw)
          (bimap/map-backward (pstn<=>ra-vars ra-mappings) rv)
        (symbol-macrolet ((ptc-bounds (gethash ptc risk-allocation-ht)))
          (multiple-value-bind (interval present-p)
              ptc-bounds
            (declare (ignore interval))
            (when (not present-p)
              (setf ptc-bounds (list nil nil)))
            (ecase bound-kw
              (:lb (setf (first ptc-bounds) value))
              (:ub (setf (second ptc-bounds) value)))))))
    risk-allocation-ht))

(defun map-assignment/risk-allocation-to-pstn
       (assignment-ht ra-mappings &key pstn (implementation :backward))
  (ecase implementation
    (:forward
     (assert (not (null pstn)))
     (map-assignment/risk-allocation-to-pstn/forward-implementation
      assignment-ht ra-mappings :pstn pstn))
    (:backward
     (map-assignment/risk-allocation-to-pstn/backward-implementation
      assignment-ht ra-mappings))))

(defun map-constraints/risk-allocation-to-cc-pstn
       (ra-constraints ra-mappings)
  (let ((original-subset))
    (dolist (rac ra-constraints)
      (with-slots (cc<=>rcc) ra-mappings
        (if (bimap/has-value cc<=>rcc rac)
            (push (bimap/map-backward cc<=>rcc rac) original-subset)
            (error "Not implemented!"))))
    original-subset))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; TOP-LEVEL FUNCTIONS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun run-top-level-subroutine (pstn cc &key policy-type)
  (multiple-value-bind (ra-vars rcc stnu! ra-maps)
      (reformulate-problem pstn cc)
    (let (status
          assignment-ht policy active-constraints
          infeasible-constraints
          srnc srnc-ra srnc-ra-res
          nc-maps)
      (ecase policy-type
        (:static
         (dsetq (values status
                        assignment-ht policy
                        infeasible-constraints
                        srnc srnc-ra srnc-ra-res
                        nc-maps)
                (run-level-2-subroutine pstn ra-vars rcc nil stnu! ra-maps
                                        :policy-type :static)))
        (:dynamic
         (dsetq (values status
                        assignment-ht policy active-constraints
                        infeasible-constraints
                        nc-maps)
                (run-level-3-subroutine pstn ra-vars rcc stnu! ra-maps))))
      (ecase status
        (:valid
         (values t
                 (map-assignment/risk-allocation-to-pstn
                  assignment-ht ra-maps)
                 stnu!
                 nil nil nil))
        (:infeasible
         (values nil
                 nil nil
                 ;; (map-constraints/risk-allocation-to-cc-pstn
                 ;;  infeasible-constraints ra-maps)
                 t
                 infeasible-constraints
                 (make-hash-table :test #'eql)))))))

(defmethod %run-static-rubato (pstn cc (implementation (eql :hierarchical)))
  (run-top-level-subroutine pstn cc :policy-type :static))

(defmethod %run-dynamic-rubato (pstn cc (implementation (eql :hierarchical)))
  (run-top-level-subroutine pstn cc :policy-type :dynamic))
