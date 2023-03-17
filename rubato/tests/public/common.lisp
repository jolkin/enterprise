(in-package #:rubato/tests/public)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; CC-PSTN TEST STATE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar *test-pstn* nil)
(defvar *test-cc* nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; FRAMEWORK FOR REPLICATING TESTS ACROSS IMPLEMENTATIONS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar *implementation*)
(defvar *test-bodies* (make-hash-table :test #'eql))

(defmacro def-test-body (name &body body)
  (setf (gethash name *test-bodies*) body)
  nil)

(defmacro make-tests-with-implementations (implementations)
  (let ((actual-tests))
    (dolist (impl implementations)
      (iter (for (oldname body) in-hashtable *test-bodies*)
            (for name = (intern (concatenate 'string (symbol-name impl) "/"
                                                     (symbol-name oldname))))
            (for test-form = `(def-test ,name ()
                                (let ((*implementation* ,impl))
                                  ,@body)))
            (push test-form actual-tests)))
    (setf *test-bodies* (make-hash-table :test #'eql))
    `(progn
       ,@(reverse actual-tests))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; VERIFICATION FUNCTIONS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun verify-chance-constraint (risk-allocation-ht pstn cc)
  (let ((duration-assumption-likelihoods))
    (do-prob-durs (ptc pstn)
      (let* ((distribution (make-distribution ptc))
             (interval (gethash ptc risk-allocation-ht))
             (lower-bound (first interval))
             (upper-bound (second interval)))
        ;; (format t "~%     [~s, ~s]" lower-bound upper-bound)
        (push (- (funcall (cdf distribution) upper-bound)
                 (funcall (cdf distribution) lower-bound))
              duration-assumption-likelihoods)))
    (is-true (<= (- 1 (apply #'* duration-assumption-likelihoods))
                 (max-prob-violation cc)))))

(defun run-and-check-output (expected-foundp &key policy-type)
  (multiple-value-bind (foundp
                        risk-allocation-ht stnu
                        conflict-set
                        infeasible-constraints infeasibility-variables-ht)
      (funcall (ecase policy-type
                 (:static #'run-static-rubato)
                 (:dynamic #'run-dynamic-rubato))
               *test-pstn* *test-cc* :implementation *implementation*)
    (ecase expected-foundp
      ((nil)
       (is-false foundp)
       (is (null risk-allocation-ht))
       (is (null stnu))
       (is (not (null conflict-set)))
       (is (not (null infeasible-constraints)))
       (is (typep infeasibility-variables-ht 'hash-table)))
      ((t)
       (is-true foundp)
       (is (typep risk-allocation-ht 'hash-table))
       (is (not (null stnu)))
       (is (null conflict-set))
       (is (null infeasible-constraints))
       (is (null infeasibility-variables-ht))
       (verify-chance-constraint risk-allocation-ht *test-pstn* *test-cc*)))))
