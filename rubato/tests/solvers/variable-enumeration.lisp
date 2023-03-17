(in-package #:rubato/tests/solvers)

(in-suite rubato/solvers/variable-enumeration)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; ASSIGNMENT AND VERIFICATION FUNCTIONS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun make-assignment (variable value assignment-ht)
  (setf (gethash variable assignment-ht) value))

(defun unassign (variable assignment-ht)
  (remhash variable assignment-ht))

(defun hash-table-eql (given expected)
  (and
    (eql (hash-table-count given)
         (hash-table-count expected))
    (iter
      (for (var assignment) in-hashtable expected)
      (always (eql (gethash var given) assignment)))))

(defun verify-assignment (given expected)
  (is (hash-table-p given))
  (is (hash-table-eql given expected)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; TESTS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(def-test no-variables ()
  (let ((variables)
        (assignment-ht (make-hash-table :test #'eql)))
    (multiple-value-bind (next-assignment-p next-assignment-ht)
        (call-variable-enumerator variables assignment-ht)
      (declare (ignore next-assignment-ht))
      (is-false next-assignment-p))))

(def-test one-variable ()
  (let* ((v1 (make-search-variable :lower-bound 1
                                   :upper-bound 3))
         (variables `(,v1))
         (assignment-ht (make-hash-table :test #'eql))
         (expected-ht (make-hash-table :test #'eql)))
    (make-assignment v1 1 expected-ht)
    (multiple-value-bind (next-assignment-p next-assignment-ht)
        (call-variable-enumerator variables assignment-ht)
      (is-true next-assignment-p)
      (verify-assignment next-assignment-ht expected-ht))

    (make-assignment v1 2 assignment-ht)
    (make-assignment v1 3 expected-ht)
    (multiple-value-bind (next-assignment-p next-assignment-ht)
        (call-variable-enumerator variables assignment-ht)
      (is-true next-assignment-p)
      (verify-assignment next-assignment-ht expected-ht))

    (make-assignment v1 3 assignment-ht)
    (multiple-value-bind (next-assignment-p next-assignment-ht)
        (call-variable-enumerator variables assignment-ht)
      (declare (ignore next-assignment-ht))
      (is-false next-assignment-p))))

(def-test three-variables ()
  (let* ((v1 (make-search-variable :lower-bound 1
                                   :upper-bound 3))
         (v2 (make-search-variable :lower-bound 1
                                   :upper-bound 3))
         (v3 (make-search-variable :lower-bound 1
                                   :upper-bound 3))
         (variables `(,v1 ,v2 ,v3))
         (assignment-ht (make-hash-table :test #'eql))
         (expected-ht (make-hash-table :test #'eql)))
    (make-assignment v1 1 expected-ht)
    (make-assignment v2 1 expected-ht)
    (make-assignment v3 1 expected-ht)
    (multiple-value-bind (next-assignment-p next-assignment-ht)
        (call-variable-enumerator variables assignment-ht)
      (is-true next-assignment-p)
      (verify-assignment next-assignment-ht expected-ht))

    (make-assignment v1 2 assignment-ht)
    (make-assignment v2 3 assignment-ht)
    (unassign v3 assignment-ht)
    (make-assignment v1 2 expected-ht)
    (make-assignment v2 3 expected-ht)
    (make-assignment v3 1 expected-ht)
    (multiple-value-bind (next-assignment-p next-assignment-ht)
        (call-variable-enumerator variables assignment-ht)
      (is-true next-assignment-p)
      (verify-assignment next-assignment-ht expected-ht))

    (make-assignment v1 3 assignment-ht)
    (make-assignment v2 2 assignment-ht)
    (make-assignment v3 3 assignment-ht)
    (make-assignment v1 3 expected-ht)
    (make-assignment v2 3 expected-ht)
    (make-assignment v3 1 expected-ht)
    (multiple-value-bind (next-assignment-p next-assignment-ht)
        (call-variable-enumerator variables assignment-ht)
      (is-true next-assignment-p)
      (verify-assignment next-assignment-ht expected-ht))

    (make-assignment v1 1 assignment-ht)
    (make-assignment v2 3 assignment-ht)
    (make-assignment v3 3 assignment-ht)
    (make-assignment v1 2 expected-ht)
    (make-assignment v2 1 expected-ht)
    (make-assignment v3 1 expected-ht)
    (multiple-value-bind (next-assignment-p next-assignment-ht)
        (call-variable-enumerator variables assignment-ht)
      (is-true next-assignment-p)
      (verify-assignment next-assignment-ht expected-ht))

    (make-assignment v1 3 assignment-ht)
    (make-assignment v2 3 assignment-ht)
    (make-assignment v3 3 assignment-ht)
    (multiple-value-bind (next-assignment-p next-assignment-ht)
        (call-variable-enumerator variables assignment-ht)
      (declare (ignore next-assignment-ht))
      (is-false next-assignment-p))))
