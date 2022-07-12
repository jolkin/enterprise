(uiop:define-package #:opsat-v3/propagation/xvectors
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/state-space/defs
          #:opsat-v3/propagation/props/defs
          #:opsat-v3/state-space/vars/all
          #:iterate
          #:anaphora
          #:alexandria))

(in-package #:opsat-v3/propagation/xvectors)

(defsection @opsat-v3-dev/propagation/xvectors (:title "XVectors")
  "XVectors are used to expose vectors that may contain variables
within the propagation lexical environment. They are backed by the raw
vectors stored within the propagator structure but transparently do
the dereferencing when necessary."
  (make-xvector function)
  (copy-xvector function)
  (xvector/dirty-p function)
  (xvector/vector function)
  (xref function)
  (xlength function)
  (xposition function)
  (xsome function)
  (xevery function)
  (xnotevery function)
  (xnotany function)
  (xfind-if function)
  (xcount-if function)
  (xdelete function)
  (xvector-push-extend function))

(declaim (inline make-xvector))
(defstruct (xvector (:conc-name xvector/)
                    (:copier %copy-xvector))
  type
  state-space
  dirty-p
  vector)

(defun xref (xvector index)
  "Similar to `AREF`, but dereferences variables from their IDs."
  (ecase (xvector/type xvector)
    (:variable-vector
     (state-space/get-variable (xvector/state-space xvector)
                               (aref (xvector/vector xvector) index)))
    (:variable-or-constant-vector
     (let ((raw-value (aref (xvector/vector xvector) index)))
       ;; Check to see if the raw value is a boxed variable pointer
       (if (prop-var-ref-p raw-value)
           ;; Yep, boxed pointer. Deref it and return.
           (state-space/get-variable (xvector/state-space xvector)
                                     (prop-var-ref/index raw-value))
           ;; Nope, just return the raw value.
           raw-value)))))

(defun (setf xref) (value xvector index)
  (make-xvector-dirty! xvector)
  (ecase (xvector/type xvector)
    (:variable-vector
     (setf (aref (xvector/vector xvector) index) (var-base/index value)))))

(defun make-xvector-dirty! (xvector)
  "Mark the xvector as dirty and copy the backing vector."
  (unless (xvector/dirty-p xvector)
    (setf (xvector/dirty-p xvector) t)
    (setf (xvector/vector xvector) (copy-seq (xvector/vector xvector)))))

(defun xlength (xvector)
  "Return the length of the xvector."
  (length (xvector/vector xvector)))

(defun map-unboxed-variable (state-space var-index)
  (state-space/get-variable state-space var-index))

(defun xfind-if (predicate xvector &key key)
  "Similar to `FIND-IF`"
  (ecase (xvector/type xvector)
    (:variable-vector
     (let* ((state-space (xvector/state-space xvector)))
       (flet ((translation-key (var-index)
                (map-unboxed-variable state-space var-index)))
         (declare (dynamic-extent (function translation-key)))
         (let ((result-idx (find-if predicate (xvector/vector xvector)
                                    :key (if key
                                             (lambda (x)
                                               (funcall key (translation-key x)))
                                             #'translation-key))))
           (when result-idx
             (translation-key result-idx))))))))

(defun xcount-if (predicate xvector &key key)
  "Similar to `COUNT-IF`"
  (ecase (xvector/type xvector)
    (:variable-vector
     (let* ((state-space (xvector/state-space xvector)))
       (flet ((translation-key (var-index)
                (map-unboxed-variable state-space var-index)))
         (declare (dynamic-extent (function translation-key)))
         (count-if predicate (xvector/vector xvector)
                   :key (if key
                            (lambda (x)
                              (funcall key (translation-key x)))
                            #'translation-key)))))))

(defun xdelete (object xvector)
  "Deletes `OBJECT` from `XVECTOR` if it exists. `XVECTOR` is modified
in place."
  (make-xvector-dirty! xvector)
  (ecase (xvector/type xvector)
    (:variable-vector
     (setf (xvector/vector xvector)
           (delete (var-base/index object) (xvector/vector xvector) :test #'=))))
  xvector)

(defun xposition (item xvector)
  "Similar to `POSITION`"
  (ecase (xvector/type xvector)
    (:variable-vector
     (position (var-base/index item) (xvector/vector xvector)
               :test #'=))))

(defun xsome (pred xvector)
  "Similar to `SOME`"
  (ecase (xvector/type xvector)
    (:variable-vector
     (let ((ss (xvector/state-space xvector)))
       (some (lambda (x)
               (funcall pred (map-unboxed-variable ss x)))
             (xvector/vector xvector))))))

(defun xevery (pred xvector)
  "Similar to `EVERY`"
  (ecase (xvector/type xvector)
    (:variable-vector
     (let ((ss (xvector/state-space xvector)))
       (every (lambda (x)
                (funcall pred (map-unboxed-variable ss x)))
              (xvector/vector xvector))))))

(defun xnotevery (pred xvector)
  "Similar to `NOTEVERY`"
  (ecase (xvector/type xvector)
    (:variable-vector
     (let ((ss (xvector/state-space xvector)))
       (notevery (lambda (x)
                   (funcall pred (map-unboxed-variable ss x)))
                 (xvector/vector xvector))))))

(defun xnotany (pred xvector)
  "Similar to `NOTANY`"
  (ecase (xvector/type xvector)
    (:variable-vector
     (let ((ss (xvector/state-space xvector)))
       (notany (lambda (x)
                 (funcall pred (map-unboxed-variable ss x)))
               (xvector/vector xvector))))))

(defun copy-xvector (xvector &key unbox)
  "Return a copy of the XVector. If `UNBOX` is true, then a raw Lisp
Array is returned with all variables dereferenced."
  (if unbox
      (let ((result (make-array (xlength xvector))))
        (map-into result
                  (ecase (xvector/type xvector)
                    (:variable-vector
                     (curry #'map-unboxed-variable (xvector/state-space xvector)))
                    (:variable-or-constant-vector
                     (let ((state-space (xvector/state-space xvector)))
                       (lambda (raw-value)
                         ;; Check to see if the raw value is a boxed variable pointer
                         (if (prop-var-ref-p raw-value)
                             ;; Yep, boxed pointer. Deref it and return.
                             (state-space/get-variable state-space
                                                       (prop-var-ref/index raw-value))
                             ;; Nope, just return the raw value.
                             raw-value)))))
                  (xvector/vector xvector)))
      (aprog1 (copy-xvector xvector)
        (make-xvector-dirty! it))))

(defun xvector-push-extend (element xvector)
  (ecase (xvector/type xvector)
    (:variable-vector
     (let ((new-element (var-base/index element)))
       (vector-push-extend new-element (xvector/vector xvector) 16)))))

(defmacro-clause (for var :in-opsat-v3-xvector xvector)
  (let ((packed-object (gensym))
        (map-fun (gensym))
        (xvect (gensym)))
    `(progn
       (with ,xvect = ,xvector)
       (with ,map-fun = (ecase (xvector/type ,xvect)
                          (:variable-vector
                           (let ((state-space (xvector/state-space ,xvect)))
                             (lambda (x)
                               (state-space/get-variable state-space x))))
                          (:variable-or-constant-vector
                           (let ((state-space (xvector/state-space ,xvect)))
                             (lambda (raw-value)
                               ;; Check to see if the raw value is a boxed variable pointer
                               (if (prop-var-ref-p raw-value)
                                   ;; Yep, boxed pointer. Deref it and return.
                                   (state-space/get-variable state-space
                                                             (prop-var-ref/index raw-value))
                                   ;; Nope, just return the raw value.
                                   raw-value))))))
       (for ,packed-object :in-vector (xvector/vector ,xvect))
       (for ,var = (funcall ,map-fun ,packed-object)))))
