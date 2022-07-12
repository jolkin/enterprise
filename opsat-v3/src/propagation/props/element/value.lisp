(uiop:define-package #:opsat-v3/propagation/props/element/value
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/propagation/props/equality/all
          #:opsat-v3/state-space/vars/defs
          #:alexandria
          #:anaphora
          #:iterate)
  (:import-from #:odo))

(in-package #:opsat-v3/propagation/props/element/value)

(defsection @opsat-v3-dev/propagation/props/element/value (:title "Element value propagator")
  (make-element-value-propagator function))

;;; Propagator

(define-propagator element-value
  (elements nil :type :variable-or-constant-vector :read-only t)
  (index-var nil :type :variable :read-only t)
  (value nil :type :variable-or-constant :read-only t)
  (sparse-vector-indices nil :type :constant-vector :read-only t))

(define-propagation-method ((p element-value))
    ()
  (block nil
    (when (odo:assigned-p -index-var-)
      ;; Index is assigned, just rewrite this with an equality propagator
      ;; and let it sort everything out.
      (let* ((index-value (odo:assigned-value -index-var-))
             (real-index (position index-value -sparse-vector-indices- :test #'=))
             (element (xref -elements- real-index)))
        (cond
          ((var-base-p element)
           (return
             (constraint-system/replace-propagator! -constraint-system- -state-space- p
                                                    (make-propagator/equality element -value-))))
          ((var-base-p -value-)
           (return
             (constraint-system/replace-propagator! -constraint-system- -state-space- p
                                                    (make-propagator/equality -value- element))))
          (t
           (unless (= element -value-)
             (return
               (fail)))))))
    (when (and (var-base-p -value-)
               (odo:assigned-p -value-))
      ;; The value is assigned. We can remove from the indices from index that
      ;; don't point to an element containing this value.
      (let* ((value (odo:assigned-value -value-))
             (to-remove nil))
        (iter
          (for index-val :in-domain -index-var-)
          (for real-index := (position index-val -sparse-vector-indices- :test #'=))
          (for element := (xref -elements- real-index))
          (unless (odo:in-domain-p element value)
            (push index-val to-remove)))
        (dolist (val to-remove)
          (assert! -index-var- :/= val))))
    ;; Iterate over all indices left in index. if element[index] is assigned and
    ;; its value is not contained in value's domain, remove it from index.
    (let* ((to-remove nil))
      (iter
        (for index-val :in-domain -index-var-)
        (for real-index := (position index-val -sparse-vector-indices- :test #'=))
        (for element := (xref -elements- real-index))
        (when (odo:assigned-p element)
          (let ((value (odo:assigned-value element)))
            (if (var-base-p -value-)
                (unless (odo:in-domain-p -value- value)
                  (push index-val to-remove))
                (unless (= value -value-)
                  (push index-val to-remove))))))
      (dolist (val to-remove)
        (assert! -index-var- :/= val)))

    nil))

(defun make-element-value-propagator (elements index value sparse-vector-indices)
  (unless (and (every (lambda (v)
                        (or (not (var-base-p v))
                            (eql (var-base/active-p v) t)))
                      elements)
               (or (not (var-base-p index))
                   (eql (var-base/active-p index) t))
               (or (not (var-base-p value))
                   (eql (var-base/active-p value) t)))
    (error "element/value can't handle conditional variables"))
  (cond
    ((not (var-base-p index))
     (make-propagator/equality (aref elements index) value))
    (t
     (make-element-value :elements elements
                         :index-var index
                         :value value
                         :sparse-vector-indices sparse-vector-indices))))

(define-propagator-subscriber ((p element-value))
  (subscribe! -constraint-system- -index-var- p :value)
  (when (var-base-p -value-)
    (subscribe! -constraint-system- -value- p :value))
  (iter
    (for var :in-opsat-v3-xvector -elements-)
    (when (var-base-p var)
      (subscribe! -constraint-system- var p :value))))
