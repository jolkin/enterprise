(in-package #:rubato/solvers)

(defun check-inputs (variables current-assignment-ht)
  ;; Make sure assigned variables are in-bounds, and unassigned
  ;; variables appear only at the end.
  (iter
    (with unassigned-portion-p = nil)
    (for var in variables)
    (when (and (not unassigned-portion-p)
               (not (ht/present-p var current-assignment-ht)))
      (setf unassigned-portion-p t))
    (always (if unassigned-portion-p
                (not (ht/present-p var current-assignment-ht))
                (let ((value (gethash var current-assignment-ht)))
                  (and (>= value (s-var/lower-bound var))
                       (<= value (s-var/upper-bound var))))))))

(defun assigned-p (var assignment-ht)
  (ht/present-p var assignment-ht))

(defun max-value-p (var assignment-ht)
  (eql (gethash var assignment-ht) (s-var/upper-bound var)))

(defun increment-variable! (var assignment-ht)
  (incf (gethash var assignment-ht)))

(defun reset-subtree! (variables assignment-ht)
  (dolist (var variables)
    (setf (gethash var assignment-ht) (s-var/lower-bound var))))

(defun get-next-assignment! (variables assignment-ht)
  (let ((current-var (first variables))
        (descendants (rest variables)))
    (cond
      ;; No variables to assign, so no next assignment.
      ((null variables)
       nil)
      ;; Current variable and below are all unassigned, so assign them.
      ((not (assigned-p current-var assignment-ht))
       (reset-subtree! variables assignment-ht)
       t)
      ;; Advance descendants if possible.
      ((get-next-assignment! descendants assignment-ht)
       t)
      ;; Otherwise try to advance current variable.
      ((not (max-value-p current-var assignment-ht))
       (increment-variable! current-var assignment-ht)
       (reset-subtree! descendants assignment-ht)
       t)
      ;; If that fails, then the subtree rooted at the current variable
      ;; has been exhausted.
      (t
       nil))))

(defun call-variable-enumerator (variables current-assignment-ht)
  (check-inputs variables current-assignment-ht)
  (let* ((next-assignment-ht (copy-hash-table current-assignment-ht))
         (next-assignment-p (get-next-assignment! variables
                                                  next-assignment-ht)))
    (values next-assignment-p next-assignment-ht)))
