(uiop:define-package #:opsat-v3/odo/propagators
    (:use #:cl
          #:iterate
          #:opsat-v3/doc
          #:opsat-v3/odo/defs
          #:opsat-v3/propagation/all)
  (:import-from #:alexandria
                #:iota)
  (:import-from #:odo))

(in-package #:opsat-v3/odo/propagators)

(defsection @opsat-v3-dev/odo/propagators (:title "Odo propagators")
  (make-propagator function))

(defmethod %make-propagator ((type (eql :variable)) var &optional negated-p)
  (assert (odo:boolean-domain-p var))
  (make-propagator/boolean var negated-p))

(defmethod %make-propagator ((type (eql 'odo:all-diff)) pred &optional negated-p)
  (when negated-p
    (error "Cannot negate an all-diff!"))
  (make-propagator/all-diff (odo:argument-value pred 'odo:values)))

(defmethod %make-propagator ((type (eql 'odo:all-diff-except)) pred &optional negated-p)
  (when negated-p
    (error "Cannot negate an all-diff-except!"))
  (let ((values (odo:argument-value pred 'odo:values))
        (except (odo:argument-value pred 'odo:except)))
    (make-propagator/all-diff-except values except)))

(defmethod %make-propagator ((type (eql 'odo:circuit)) pred &optional negated-p)
  (when negated-p
    (error "Cannot negate a circuit!"))
  (let ((values (odo:argument-value pred 'odo:values))
        (sparse-vector-indices (odo:argument-value pred 'odo:sparse-vector-indices))
        (one-indexed-p (odo:argument-value pred 'odo:one-indexed-p)))
    (make-propagator/circuit values (make-vector-indices one-indexed-p sparse-vector-indices values))))

(defmethod %make-propagator ((type (eql 'odo:subcircuit)) pred &optional negated-p)
  (when negated-p
    (error "Cannot negate a subcircuit!"))
  (let ((values (odo:argument-value pred 'odo:values))
        (sparse-vector-indices (odo:argument-value pred 'odo:sparse-vector-indices))
        (one-indexed-p (odo:argument-value pred 'odo:one-indexed-p)))
    (make-propagator/subcircuit values (make-vector-indices one-indexed-p sparse-vector-indices values))))

(defmethod %make-propagator ((type (eql 'odo:element)) pred &optional negated-p)
  (let ((elements (odo:argument-value pred 'odo:elements))
        (index (odo:argument-value pred 'odo:index))
        (value (odo:argument-value pred 'odo:value))
        (sparse-vector-indices (odo:argument-value pred 'odo:sparse-vector-indices))
        (one-indexed-p (odo:argument-value pred 'odo:one-indexed-p)))
    (when negated-p
      (error "Cannot negate an element!"))
    (make-propagator/element elements index value
                             (make-vector-indices one-indexed-p sparse-vector-indices elements))))

(defun make-vector-indices (one-indexed-p sparse-vector-indices elements)
  (cond
    (one-indexed-p
     (coerce (iota (length elements) :start 1) 'vector))
    (sparse-vector-indices
     (coerce sparse-vector-indices 'vector))
    (t
     (coerce (iota (length elements)) 'vector))))

(defun collect-boolean-vars (vars)
  (iter
    (for v :in-sequence vars)
    (cond
      ((or (odo:conditional-variable-p v)
           (odo:variable-p v))
       (collect v :into positive))
      ((and (typep (odo:type v) 'odo:application-expression)
            (eql (odo:operator v) 'odo:not)
            (or (odo:variable-p (first (odo:arguments v)))
                (odo:conditional-variable-p (first (odo:arguments v)))))
       (collect (first (odo:arguments v)) :into negative))
      (t
       (error "Can't handle this in collect-boolean-vars")))
    (finally
     (return (values positive negative)))))

(defmethod %make-propagator ((type (eql 'odo:or)) pred &optional negated-p)
  (multiple-value-bind (positive negative)
      (collect-boolean-vars (odo:argument-value pred 'values))
    (if negated-p
        (make-propagator/boolean-and negative positive)
        (make-propagator/boolean-or positive negative))))

(defmethod %make-propagator ((type (eql 'odo:and)) pred &optional negated-p)
  (multiple-value-bind (positive negative)
      (collect-boolean-vars (odo:argument-value pred 'values))
    (if negated-p
        (make-propagator/boolean-or negative positive)
        (make-propagator/boolean-and positive negative))))

(defmethod %make-propagator ((type (eql 'odo:=)) pred &optional negated-p)
  (let* ((numbers (odo:argument-value pred 'odo:numbers))
         (left (first numbers))
         (right (second numbers)))
    (assert (= (length numbers) 2))
    (if negated-p
        (make-propagator/inequality left right)
        (make-propagator/equality left right))))

(defmethod %make-propagator ((type (eql 'odo:lt)) pred &optional negated-p)
  (let* ((numbers (odo:argument-value pred 'odo:numbers))
         (left (first numbers))
         (right (second numbers)))
    (assert (= (length numbers) 2))
    (if negated-p
        (make-propagator/le right left)
        (make-propagator/lt left right))))

(defmethod %make-propagator ((type (eql 'odo:le)) pred &optional negated-p)
  (let* ((numbers (odo:argument-value pred 'odo:numbers))
         (left (first numbers))
         (right (second numbers)))
    (assert (= (length numbers) 2))
    (if negated-p
        (make-propagator/lt right left)
        (make-propagator/le left right))))

(defmethod %make-propagator ((type (eql 'odo:gt)) pred &optional negated-p)
  (let* ((numbers (odo:argument-value pred 'odo:numbers))
         (left (first numbers))
         (right (second numbers)))
    (assert (= (length numbers) 2))
    (if negated-p
        (make-propagator/le left right)
        (make-propagator/lt right left))))

(defmethod %make-propagator ((type (eql 'odo:ge)) pred &optional negated-p)
  (let* ((numbers (odo:argument-value pred 'odo:numbers))
         (left (first numbers))
         (right (second numbers)))
    (assert (= (length numbers) 2))
    (if negated-p
        (make-propagator/lt left right)
        (make-propagator/le right left))))

(defmethod %make-propagator ((type (eql 'odo:ne)) pred &optional negated-p)
  (let* ((numbers (odo:argument-value pred 'odo:numbers))
         (left (first numbers))
         (right (second numbers)))
    (assert (= (length numbers) 2))
    (if negated-p
        (make-propagator/equality left right)
        (make-propagator/inequality left right))))

(defmethod %make-propagator ((type (eql 'odo:linear->=)) pred &optional negated-p)
  (let ((coeffs (odo:argument-value pred 'odo:c))
        (vars (odo:argument-value pred 'odo:x))
        (value (odo:argument-value pred 'odo:b)))
    (if negated-p
        (make-propagator/linear-lt coeffs vars value)
        (make-propagator/linear-ge coeffs vars value))))

(defmethod %make-propagator ((type (eql 'odo:linear->)) pred &optional negated-p)
  (let ((coeffs (odo:argument-value pred 'odo:c))
        (vars (odo:argument-value pred 'odo:x))
        (value (odo:argument-value pred 'odo:b)))
    (if negated-p
        (make-propagator/linear-le coeffs vars value)
        (make-propagator/linear-gt coeffs vars value))))

(defmethod %make-propagator ((type (eql 'odo:linear-<=)) pred &optional negated-p)
  (let ((coeffs (odo:argument-value pred 'odo:c))
        (vars (odo:argument-value pred 'odo:x))
        (value (odo:argument-value pred 'odo:b)))
    (if negated-p
        (make-propagator/linear-gt coeffs vars value)
        (make-propagator/linear-le coeffs vars value))))

(defmethod %make-propagator ((type (eql 'odo:linear-<)) pred &optional negated-p)
  (let ((coeffs (odo:argument-value pred 'odo:c))
        (vars (odo:argument-value pred 'odo:x))
        (value (odo:argument-value pred 'odo:b)))
    (if negated-p
        (make-propagator/linear-ge coeffs vars value)
        (make-propagator/linear-lt coeffs vars value))))

(defmethod %make-propagator ((type (eql 'odo:linear-=)) pred &optional negated-p)
  (let ((coeffs (odo:argument-value pred 'odo:c))
        (vars (odo:argument-value pred 'odo:x))
        (value (odo:argument-value pred 'odo:b)))
    (if negated-p
        (make-propagator/linear-ne coeffs vars value)
        (make-propagator/linear-eq coeffs vars value))))

(defmethod %make-propagator ((type (eql 'odo:linear-/=)) pred &optional negated-p)
  (let ((coeffs (odo:argument-value pred 'odo:c))
        (vars (odo:argument-value pred 'odo:x))
        (value (odo:argument-value pred 'odo:b)))
    (if negated-p
        (make-propagator/linear-eq coeffs vars value)
        (make-propagator/linear-ne coeffs vars value))))

(defmethod %make-propagator ((type (eql 'odo:normal-cdf-=)) pred &optional negated-p)
  (let ((mu (odo:argument-value pred 'odo:mu))
        (sigma (odo:argument-value pred 'odo:sigma))
        (var (odo:argument-value pred 'odo:x))
        (right (odo:argument-value pred 'odo:b)))
    (if negated-p
        (make-propagator/normal-cdf-neq mu sigma var right)
        (make-propagator/normal-cdf-eq mu sigma var right))))

(defmethod %make-propagator ((type (eql 'odo:equal)) pred &optional negated-p)
  (let* ((left (odo:argument-value pred 'odo:left))
         (right (odo:argument-value pred 'odo:right)))
    (if negated-p
        (make-propagator/inequality left right)
        (make-propagator/equality left right))))

(defmethod %make-propagator ((type (eql 'odo:not)) pred &optional negated-p)
  (let ((sub-pred (odo:argument-value pred 'odo:x)))
    (make-propagator sub-pred (not negated-p))))

(defun var-indicator-p (pred)
  (or (odo:variable-p pred)
      (odo:conditional-variable-p pred)
      (and (typep (odo:type pred) 'odo:application-expression)
           (eql 'odo:not (odo:operator pred))
           (let ((arg (odo:argument-value pred 'odo:x)))
             (or (odo:variable-p arg)
                 (odo:conditional-variable-p arg))))))

(defun extract-var (pred)
  (cond
    ((or (odo:variable-p pred)
         (odo:conditional-variable-p pred))
     pred)
    ((typep (odo:type pred) 'odo:application-expression)
     (assert (eql 'odo:not (odo:operator pred)))
     (let ((arg (odo:argument-value pred 'odo:x)))
       (assert (or (odo:variable-p arg)
                   (odo:conditional-variable-p arg)))
       (values arg t)))
    (t
     (error "Don't know how to extract a variable from this"))))

(defmethod %make-propagator ((type (eql 'odo:->)) pred &optional negated-p)
  (when negated-p
    (error "Cannot currently handle a negated half reif"))
  (let ((left (odo:argument-value pred 'odo:left))
        (right (odo:argument-value pred 'odo:right)))
    (if (var-indicator-p left)
        ;; The transformations we apply ensure at least ONE of left or
        ;; right will be a boolean.
        (multiple-value-bind (guard guard-negated-p) (extract-var left)
          (make-propagator/half-reif guard
                                     (make-reif-helper right)
                                     guard-negated-p))
        (multiple-value-bind (guard guard-negated-p) (extract-var right)
          (make-propagator/flah-reif guard
                                     (make-reif-helper left)
                                     guard-negated-p)))))

(defmethod %make-propagator ((type (eql 'odo:<->)) pred &optional negated-p)
  (when negated-p
    (error "Cannot currently handle a negated full reif"))
  (let ((left (odo:argument-value pred 'odo:left))
        (right (odo:argument-value pred 'odo:right)))
    (if (var-indicator-p left)
        ;; The transformations we apply ensure at least ONE of left or
        ;; right will be a boolean.
        (multiple-value-bind (guard guard-negated-p) (extract-var left)
          (make-propagator/full-reif guard
                                     (make-reif-helper right)
                                     guard-negated-p))
        (multiple-value-bind (guard guard-negated-p) (extract-var right)
          (make-propagator/full-reif guard
                                     (make-reif-helper left)
                                     guard-negated-p)))))

;; (defmethod %make-propagator ((type odo:half-reif-predicate) pred &optional negated-p)
;;   (let ((left (odo:predicate/antecedent pred))
;;         (right (odo:predicate/consequent pred)))
;;     (if (odo:boolean-predicate-p left)
;;         (make-propagator/half-reif (odo:predicate/variable left)
;;                                    (make-reif-helper right)
;;                                    (odo:predicate/negated-p left))
;;         (make-propagator/flah-reif (odo:predicate/variable right)
;;                                    (make-reif-helper left)
;;                                    (odo:predicate/negated-p right)))))

;; (defmethod %make-propagator ((type odo:full-reif-predicate) pred &optional negated-p)
;;   (let ((left (odo:predicate/left pred))
;;         (right (odo:predicate/right pred)))
;;     (if (odo:boolean-predicate-p left)
;;         (make-propagator/full-reif (odo:predicate/variable left)
;;                                    (make-reif-helper right)
;;                                    (odo:predicate/negated-p left))
;;         (make-propagator/full-reif (odo:predicate/variable right)
;;                                    (make-reif-helper left)
;;                                    (odo:predicate/negated-p right)))))



;; (defun make-reif-helper (constraint-or-variable &optional negated-p)
;;   (if (or (odo:variable-p constraint-or-variable)
;;           (odo:conditional-variable-p constraint-or-variable))
;;       (%make-reif-helper :variable constraint-or-variable negated-p)
;;       (let ((pred (odo:expression constraint-or-variable)))
;;         (if (or (odo:variable-p pred)
;;                 (odo:conditional-variable-p pred))
;;             (%make-reif-helper :variable pred negated-p)
;;             (%make-reif-helper (odo:operator pred) pred negated-p)))))

(defun make-reif-helper (pred &optional negated-p)
  (if (or (odo:variable-p pred)
          (odo:conditional-variable-p pred))
      (%make-reif-helper :variable pred negated-p)
      (%make-reif-helper (odo:operator pred) pred negated-p)))

(defgeneric %make-reif-helper (type pred &optional negated-p))

(defmethod %make-reif-helper ((type (eql 'odo:not)) pred &optional negated-p)
  (let ((sub-pred (odo:argument-value pred 'odo:x)))
    (make-reif-helper sub-pred (not negated-p))))

(defmethod %make-reif-helper ((type (eql 'odo:circuit)) pred &optional negated-p)
  (when negated-p
    (error "Cannot negate a circuit!"))
  (let ((values (odo:argument-value pred 'odo:values))
        (sparse-vector-indices (odo:argument-value pred 'odo:sparse-vector-indices))
        (one-indexed-p (odo:argument-value pred 'odo:one-indexed-p)))
    (make-predicate/circuit values (make-vector-indices one-indexed-p sparse-vector-indices values))))

(defmethod %make-reif-helper ((type (eql 'odo:subcircuit)) pred &optional negated-p)
  (when negated-p
    (error "Cannot negate a subcircuit!"))
  (let ((values (odo:argument-value pred 'odo:values))
        (sparse-vector-indices (odo:argument-value pred 'odo:sparse-vector-indices))
        (one-indexed-p (odo:argument-value pred 'odo:one-indexed-p)))
    (make-predicate/subcircuit values (make-vector-indices one-indexed-p sparse-vector-indices values))))

(defmethod %make-reif-helper ((type (eql 'odo:equal)) pred &optional negated-p)
  (let* ((left (odo:argument-value pred 'odo:left))
         (right (odo:argument-value pred 'odo:right)))
    (if negated-p
        (make-predicate/inequality left right)
        (make-predicate/equality left right))))

(defmethod %make-reif-helper ((type (eql 'odo:=)) pred &optional negated-p)
  (let* ((numbers (odo:argument-value pred 'odo:numbers))
         (left (first numbers))
         (right (second numbers)))
    (assert (= (length numbers) 2))
    (if negated-p
        (make-predicate/inequality left right)
        (make-predicate/equality left right))))

(defmethod %make-reif-helper ((type (eql 'odo:lt)) pred &optional negated-p)
  (let* ((numbers (odo:argument-value pred 'odo:numbers))
         (left (first numbers))
         (right (second numbers)))
    (assert (= (length numbers) 2))
    (if negated-p
        (make-predicate/le-bounds right left)
        (make-predicate/lt-bounds left right))))

(defmethod %make-reif-helper ((type (eql 'odo:le)) pred &optional negated-p)
  (let* ((numbers (odo:argument-value pred 'odo:numbers))
         (left (first numbers))
         (right (second numbers)))
    (assert (= (length numbers) 2))
    (if negated-p
        (make-predicate/lt-bounds right left)
        (make-predicate/le-bounds left right))))

(defmethod %make-reif-helper ((type (eql 'odo:gt)) pred &optional negated-p)
  (let* ((numbers (odo:argument-value pred 'odo:numbers))
         (left (first numbers))
         (right (second numbers)))
    (assert (= (length numbers) 2))
    (if negated-p
        (make-predicate/le-bounds left right)
        (make-predicate/lt-bounds right left))))

(defmethod %make-reif-helper ((type (eql 'odo:ge)) pred &optional negated-p)
  (let* ((numbers (odo:argument-value pred 'odo:numbers))
         (left (first numbers))
         (right (second numbers)))
    (assert (= (length numbers) 2))
    (if negated-p
        (make-predicate/lt-bounds left right)
        (make-predicate/le-bounds right left))))

(defmethod %make-reif-helper ((type (eql 'odo:ne)) pred &optional negated-p)
  (let* ((numbers (odo:argument-value pred 'odo:numbers))
         (left (first numbers))
         (right (second numbers)))
    (assert (= (length numbers) 2))
    (if negated-p
        (make-predicate/equality left right)
        (make-predicate/inequality left right))))

(defmethod %make-reif-helper ((type (eql 'odo:linear->=)) pred &optional negated-p)
  (let ((coeffs (odo:argument-value pred 'odo:c))
        (vars (odo:argument-value pred 'odo:x))
        (value (odo:argument-value pred 'odo:b)))
    (if negated-p
        (make-predicate/linear-lt-bounds coeffs vars value)
        (make-predicate/linear-ge-bounds coeffs vars value))))

(defmethod %make-reif-helper ((type (eql 'odo:linear->)) pred &optional negated-p)
  (let ((coeffs (odo:argument-value pred 'odo:c))
        (vars (odo:argument-value pred 'odo:x))
        (value (odo:argument-value pred 'odo:b)))
    (if negated-p
        (make-predicate/linear-le-bounds coeffs vars value)
        (make-predicate/linear-gt-bounds coeffs vars value))))

(defmethod %make-reif-helper ((type (eql 'odo:linear-<=)) pred &optional negated-p)
  (let ((coeffs (odo:argument-value pred 'odo:c))
        (vars (odo:argument-value pred 'odo:x))
        (value (odo:argument-value pred 'odo:b)))
    (if negated-p
        (make-predicate/linear-gt-bounds coeffs vars value)
        (make-predicate/linear-le-bounds coeffs vars value))))

(defmethod %make-reif-helper ((type (eql 'odo:linear-<)) pred &optional negated-p)
  (let ((coeffs (odo:argument-value pred 'odo:c))
        (vars (odo:argument-value pred 'odo:x))
        (value (odo:argument-value pred 'odo:b)))
    (if negated-p
        (make-predicate/linear-ge-bounds coeffs vars value)
        (make-predicate/linear-lt-bounds coeffs vars value))))

(defmethod %make-reif-helper ((type (eql 'odo:linear-=)) pred &optional negated-p)
  (let ((coeffs (odo:argument-value pred 'odo:c))
        (vars (odo:argument-value pred 'odo:x))
        (value (odo:argument-value pred 'odo:b)))
    (if negated-p
        (make-predicate/linear-ne-bounds coeffs vars value)
        (make-predicate/linear-eq-bounds coeffs vars value))))

(defmethod %make-reif-helper ((type (eql 'odo:linear-/=)) pred &optional negated-p)
  (let ((coeffs (odo:argument-value pred 'odo:c))
        (vars (odo:argument-value pred 'odo:x))
        (value (odo:argument-value pred 'odo:b)))
    (if negated-p
        (make-predicate/linear-eq-bounds coeffs vars value)
        (make-predicate/linear-ne-bounds coeffs vars value))))

(defmethod %make-reif-helper ((type (eql 'odo:element)) pred &optional negated-p)
  (let ((elements (odo:argument-value pred 'odo:elements))
        (index (odo:argument-value pred 'odo:index))
        (value (odo:argument-value pred 'odo:value))
        (sparse-vector-indices (odo:argument-value pred 'odo:sparse-vector-indices))
        (one-indexed-p (odo:argument-value pred 'odo:one-indexed-p)))
    (when negated-p
      (error "Cannot negate an element!"))
    (make-predicate/element elements index value
                            (make-vector-indices one-indexed-p sparse-vector-indices elements))))

(defmethod %make-reif-helper ((type (eql 'odo:normal-cdf-=)) pred &optional negated-p)
  (let ((mu (odo:argument-value pred 'odo:mu))
        (sigma (odo:argument-value pred 'odo:sigma))
        (var (odo:argument-value pred 'odo:x))
        (right (odo:argument-value pred 'odo:b)))
    (if negated-p
        (make-predicate/normal-cdf-neq mu sigma var right)
        (make-predicate/normal-cdf-eq mu sigma var right))))

(defmethod %make-reif-helper ((type (eql :variable)) pred &optional negated-p)
  (make-predicate/boolean pred negated-p))

(defmethod %make-reif-helper ((type (eql 'odo:and)) pred &optional negated-p)
  (multiple-value-bind (positive negative)
      (collect-boolean-vars (odo:argument-value pred 'values))
    (if negated-p
        (error "Cannot negate an AND in a reif yet")
        (make-predicate/boolean-and positive negative))))

(defmethod %make-reif-helper ((type (eql 'odo:or)) pred &optional negated-p)
  (multiple-value-bind (positive negative)
      (collect-boolean-vars (odo:argument-value pred 'values))
    (if negated-p
        (error "Cannot negate an OR in a reif yet")
        (make-predicate/boolean-or positive negative))))

(defmethod %make-reif-helper ((type (eql 'odo:simple-temporal)) pred &optional negated-p)
  (let ((from-event (odo:argument-value pred 'odo:from))
        (to-event (odo:argument-value pred 'odo:to))
        (lower-bound (or (odo:argument-value pred 'odo:lower-bound)
                         odo:+-infinity+))
        (upper-bound (or (odo:argument-value pred 'odo:upper-bound)
                         odo:+infinity+)))
    (if negated-p
        (error "Cannot negate a simple-temporal in a reif yet")
        (make-predicate/simple-temporal from-event to-event lower-bound upper-bound))))

(defmethod %make-reif-helper ((type (eql 'odo:probabilistic-duration)) pred &optional negated-p)
  (let ((from-event (odo:argument-value pred 'odo:from))
        (to-event (odo:argument-value pred 'odo:to))
        (distribution (odo:argument-value pred 'odo:distribution)))
    (if negated-p
        (error "Cannot negate a probabilistic-duration in a reif yet")
        (make-predicate/probabilistic-duration from-event to-event distribution))))

(defmethod %make-reif-helper ((type (eql 'odo:activep)) pred &optional negated-p)
  (let ((variable (odo:argument-value pred 'odo:x)))
    (if negated-p
        (error "Cannot negate variable activation in a reif yet")
        (make-predicate/variable-active variable))))
