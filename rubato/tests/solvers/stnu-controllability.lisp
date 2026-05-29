(in-package #:rubato/tests/solvers)

(in-suite rubato/solvers/stnu-controllability)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; CYCLE VERIFICATION FUNCTIONS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun find-matching-spec (item spec-list &key type)
  (find-if (curry (ecase type
                    (:edge #'edge-match-p)
                    (:path #'path-match-p))
                  item)
           spec-list))

(defun spec-list-match-p (item-list spec-list &key type)
  (and
    (eql (length item-list) (length spec-list))
    (iter
      (for item in item-list)
      (for remaining-specs
           initially (copy-list spec-list)
           then (delete spec remaining-specs))
      (for spec = (find-matching-spec item remaining-specs :type type))
      (always spec))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun edge-match-p (edge edge-spec)
  (destructuring-bind (constraint bound direction weight) edge-spec
    (and (eql (edge/constraint edge) constraint)
         (eql (edge/bound edge) bound)
         (eql (edge/direction edge) direction)
         (eql (edge/weight edge) weight))))

(defun path-match-p (path path-spec)
  (and (spec-list-match-p (path/edges path)
                          (getf path-spec :edges)
                          :type :edge)
       (eql (path/weight path)
            (getf path-spec :weight))))

(defun path-list-match-p (path-list spec-list)
  (spec-list-match-p path-list spec-list :type :path))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun verify-nc (given expected)
  (is (typep given 'cycle))
  (is (path-match-p given expected)))

(defun verify-extension-subpaths (given expected)
  (is (path-list-match-p (srcycle/extensions given)
                         (getf expected :extensions))))

(defun verify-srnc (given expected)
  (is (typep given 'semi-reducible-cycle))
  (verify-nc given expected)
  (verify-extension-subpaths given expected))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; STRONG CONTROLLABILITY TESTS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def-test strong/simple ()
  (make-scenario 'strong/simple-1)
  (multiple-value-bind (controllablep negcycle)
      (call-stnu-checker *test-stnu* :controllability :strong)
    (is-true controllablep)
    (is-false negcycle))

  (make-scenario 'strong/simple-2)
  (multiple-value-bind (controllablep negcycle)
      (call-stnu-checker *test-stnu* :controllability :strong)
    (is-false controllablep)
    (is-true negcycle)
    (verify-nc negcycle *expected-conflict*))

  (make-scenario 'strong/simple-3)
  (multiple-value-bind (controllablep negcycle)
      (call-stnu-checker *test-stnu* :controllability :strong)
    (is-false controllablep)
    (is-true negcycle)
    (verify-nc negcycle *expected-conflict*)))

(def-test strong/cross-thread ()
  (make-scenario 'strong/cross-thread-1)
  (multiple-value-bind (controllablep negcycle)
      (call-stnu-checker *test-stnu* :controllability :strong)
    (is-true controllablep)
    (is-false negcycle))

  (make-scenario 'strong/cross-thread-2)
  (multiple-value-bind (controllablep negcycle)
      (call-stnu-checker *test-stnu* :controllability :strong)
    (is-false controllablep)
    (is-true negcycle)
    (verify-nc negcycle *expected-conflict*)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; DYNAMIC CONTROLLABILITY TESTS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def-test dynamic/simple-deadline ()
  (make-scenario 'dynamic/simple-deadline-1)
  (multiple-value-bind (controllablep srnc)
      (call-stnu-checker *test-stnu* :controllability :dynamic)
    (is-false controllablep)
    (is-true srnc)
    (verify-srnc srnc *expected-conflict*))

  (make-scenario 'dynamic/simple-deadline-2)
  (multiple-value-bind (controllablep srnc)
      (call-stnu-checker *test-stnu* :controllability :dynamic)
    (is-true controllablep)
    (is-false srnc)))

(def-test dynamic/two-activities ()
  (make-scenario 'dynamic/two-activities-1)
  (multiple-value-bind (controllablep srnc)
      (call-stnu-checker *test-stnu* :controllability :dynamic)
    (is-false controllablep)
    (is-true srnc)
    (verify-srnc srnc *expected-conflict*))

  (make-scenario 'dynamic/two-activities-2)
  (multiple-value-bind (controllablep srnc)
      (call-stnu-checker *test-stnu* :controllability :dynamic)
    (is-false controllablep)
    (is-true srnc)
    (verify-srnc srnc *expected-conflict*))

  (make-scenario 'dynamic/two-activities-3)
  (multiple-value-bind (controllablep srnc)
      (call-stnu-checker *test-stnu* :controllability :dynamic)
    (is-true controllablep)
    (is-false srnc)))

(def-test dynamic/non-simple-srnc ()
  (make-scenario 'dynamic/non-simple-srnc-1)
  (multiple-value-bind (controllablep srnc)
      (call-stnu-checker *test-stnu* :controllability :dynamic)
    (is-false controllablep)
    (is-true srnc)
    (verify-srnc srnc *expected-conflict*)))

(def-test dynamic/two-rovers ()
  (make-scenario 'dynamic/two-rovers-1)
  (multiple-value-bind (controllablep srnc)
      (call-stnu-checker *test-stnu* :controllability :dynamic)
    (is-true controllablep)
    (is-false srnc))

  (make-scenario 'dynamic/two-rovers-2)
  (multiple-value-bind (controllablep srnc)
      (call-stnu-checker *test-stnu* :controllability :dynamic)
    (is-false controllablep)
    (is-true srnc)
    (verify-srnc srnc *expected-conflict*)))
