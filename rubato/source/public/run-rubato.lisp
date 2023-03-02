(in-package #:rubato/public)

(defun check-inputs (pstn chance-constraint)
  ;; Make sure `pstn` is a valid pSTN.
  (check-type pstn temporal-network)
  (let ((pstn-features (features pstn)))
    (assert (find :simple-temporal-constraints pstn-features))
    (assert (find :probabilistic-temporal-constraints pstn-features))
    (assert (not (find :simple-contingent-temporal-constraints
                       pstn-features))))
  ;; Make sure `chance-constraint` is a global chance constraint.
  (check-type chance-constraint chance-constraint)
  (assert (eql pstn (requirements chance-constraint))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; STATIC RUBATO
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric %run-static-rubato (pstn chance-constraint implementation))

(defmethod %run-static-rubato :before (pstn chance-constraint implementation)
  (declare (ignore implementation))
  (check-inputs pstn chance-constraint))

(defun run-static-rubato (pstn chance-constraint
                          &key (implementation :hierarchical))
  (%run-static-rubato pstn chance-constraint implementation))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; DYNAMIC RUBATO
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric %run-dynamic-rubato (pstn chance-constraint implementation))

(defmethod %run-dynamic-rubato :before (pstn chance-constraint implementation)
  (declare (ignore implementation))
  (check-inputs pstn chance-constraint))

(defun run-dynamic-rubato (pstn chance-constraint
                          &key (implementation :hierarchical))
  (%run-dynamic-rubato pstn chance-constraint implementation))
