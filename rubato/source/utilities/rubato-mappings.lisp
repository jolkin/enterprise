(in-package #:rubato/utilities)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; RISK ALLOCATION
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defstruct (risk-allocation-mappings (:conc-name))
  (pstn<=>ra-vars (make-instance 'bimap :test #'equal) :type bimap)
  (cc<=>rcc (make-instance 'bimap :test #'equal) :type bimap)
  (pstn<=>stnu (make-instance 'bimap :test #'equal) :type bimap)
  (ra-vars<=>stnu (make-instance 'bimap :test #'equal) :type bimap))

(defun instantiate-risk-allocation-variables (pstn ra-mappings)
  (let ((ra-vars))
    (do-prob-durs (ptc pstn)
      (multiple-value-bind (lb ub mean variance cdf02 cdf98)
          (get-distribution-statistics ptc)
        (declare (ignore variance))
        (let ((rv-l (make-risk-allocation-variable :lower-bound lb
                                                   :upper-bound mean
                                                   :initial-point cdf02))
              (rv-u (make-risk-allocation-variable :lower-bound mean
                                                   :upper-bound ub
                                                   :initial-point cdf98)))
          (push rv-l ra-vars)
          (push rv-u ra-vars)
          (with-slots (pstn<=>ra-vars) ra-mappings
            (bimap/add-mapping! pstn<=>ra-vars
                                :key `(,ptc :lb) :value rv-l)
            (bimap/add-mapping! pstn<=>ra-vars
                                :key `(,ptc :ub) :value rv-u)))))
    (nreverse ra-vars)))

(defun reformulate-chance-constraint (cc pstn ra-mappings)
  (assert (eql (requirements cc) pstn))
  (let ((tail-expressions)
        (rcc))
    (do-prob-durs (ptc pstn)
      (with-slots (pstn<=>ra-vars) ra-mappings
        (let ((dist (make-distribution ptc))
              (rv-l (bimap/map-forward pstn<=>ra-vars `(,ptc :lb)))
              (rv-u (bimap/map-forward pstn<=>ra-vars `(,ptc :ub))))
          (push `(:cdf ,dist ,rv-l) tail-expressions)
          (push `(:- 1 (:cdf ,dist ,rv-u)) tail-expressions))))
    (setf rcc `(:<= (:+ ,@(nreverse tail-expressions))
                    ,(max-prob-violation cc)))
    (bimap/add-mapping! (cc<=>rcc ra-mappings) :key cc :value rcc)
    rcc))

(defun map-pstn-constraint-to-stnu (tc stnu)
  (etypecase tc
    (simple-temporal-constraint
     (copy-into-network tc stnu
                        :type 'simple-temporal-constraint))
    (probabilistic-temporal-constraint
     (copy-into-network tc stnu
                        :type 'simple-contingent-temporal-constraint
                        :lower-bound 0
                        :upper-bound +inf+))))

(defun instantiate-stnu (pstn ra-mappings)
  (let ((stnu! (make-simple-temporal-network-with-uncertainty 'template-stnu)))
    (do-constraints (c-p pstn)
      (let ((c-u (map-pstn-constraint-to-stnu c-p stnu!)))
        (with-slots (pstn<=>ra-vars ra-vars<=>stnu pstn<=>stnu) ra-mappings
          (bimap/add-mapping! pstn<=>stnu :key c-p :value c-u)
          (when (typep c-p 'probabilistic-temporal-constraint)
            (let ((rv-l (bimap/map-forward pstn<=>ra-vars `(,c-p :lb)))
                  (rv-u (bimap/map-forward pstn<=>ra-vars `(,c-p :ub))))
              (bimap/add-mapping! ra-vars<=>stnu
                                  :key rv-l :value `(,c-u :lb))
              (bimap/add-mapping! ra-vars<=>stnu
                                  :key rv-u :value `(,c-u :ub)))))))
    stnu!))

(defun reformulate-problem (pstn cc)
  (let* ((ra-mappings (make-risk-allocation-mappings))
         (ra-vars (instantiate-risk-allocation-variables pstn ra-mappings))
         (rcc (reformulate-chance-constraint cc pstn ra-mappings))
         (stnu! (instantiate-stnu pstn ra-mappings)))
    (values ra-vars rcc stnu! ra-mappings)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; NEGATIVE CYCLES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defstruct (negative-cycle-mappings (:conc-name))
  (negcycles '() :type list)
  (negcycles-ra '() :type list)
  (negcycles-ra-resolutions '() :type list)
  (nc<=>nc-ra (make-instance 'bimap :test #'eql) :type bimap)
  (nc-ra<=>nc-res (make-instance 'bimap :test #'eql) :type bimap)
  (srnc-res<=>svar (make-instance 'bimap :test #'eql) :type bimap))
