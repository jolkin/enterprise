(uiop:define-package #:opsat-v3/odo/problem-spec
    (:use #:cl
          #:opsat-v3/doc))

(in-package #:opsat-v3/odo/problem-spec)

(defsection @opsat-v3-dev/odo/problem-spec (:title "Problem Spec")
  (make-problem-spec function)
  (problem-spec/orig-csp function)
  (problem-spec/canonical-orig-csp function)
  (problem-spec/var-map function)
  (problem-spec/add-data function)
  (problem-spec/new-data-tail function)
  (problem-spec/constraint-system-desc function)

  (variable-added structure)
  (variable-added/var function)
  (variable-added/idx function)
  (make-variable-added function)

  (constraint-added structure)
  (constraint-added/c function)
  (make-constraint-added function))

(defstruct (problem-spec (:conc-name problem-spec/)
                         (:copier nil))
  ;; This slot holds the reference to the original, uncanonicalized
  ;; CSP.
  orig-csp
  ;; This slot holds the reference to the canonicalized version of the
  ;; original CSP.
  canonical-orig-csp
  ;; This slot holds a hash-table that maps variable names (using
  ;; EQUAL) to the integer that represents them in the internal
  ;; representation.
  var-map
  ;; This slot holds a pointer to the tail of a list detailing the
  ;; changes made to the problem since instantiation.
  (new-data-tail
   (cons nil nil)
   :type cons)
  ;; This slot holds the description of the constraint system used.
  constraint-system-desc)

(defun problem-spec/add-data (problem-spec data)
  (let ((new-cell (cons nil nil))
        (old-cell (problem-spec/new-data-tail problem-spec)))
    (setf (cdr old-cell) new-cell)
    (setf (car old-cell) data)
    (setf (problem-spec/new-data-tail problem-spec) new-cell)))


;;; Modifications to problem made during search!

(defstruct (variable-added (:conc-name variable-added/))
  var
  idx)

(defstruct (constraint-added (:conc-name constraint-added/))
  c)
