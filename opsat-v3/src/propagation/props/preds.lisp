(uiop:define-package #:opsat-v3/propagation/props/preds
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/state-space/vars/defs
          #:opsat-v3/propagation/props/defs
          #:opsat-v3/propagation/props/macros
          #:alexandria))

(in-package :opsat-v3/propagation/props/preds)

(defsection @opsat-v3-dev/propagation/props/preds (:title "Predicates")
  "placeholder"
  (define-predicate macro)
  (define-predicate-subscriber macro)
  (define-predicate-state-checker macro)
  (define-predicate-propagator-maker macro)
  (predicate-state generic-function)
  (make-propagator-for-predicate generic-function)
  (predicate-subscribe! generic-function)
  (safe-var-base/active-p function))

(defmacro define-predicate (name-and-options &rest slot-descriptions)
  `(define-propagator ,name-and-options ,@slot-descriptions))

(defmacro define-predicate-subscriber (((var predicate-type) prop-name) &body body)
  (let ((constraint-system-name (gensym))
        (state-space-name (gensym))
        predicate-type-for-env)
    (if (eql (assoc-value *propagator-parents* predicate-type) 'prop-base)
        (setf predicate-type-for-env predicate-type)
        (setf predicate-type-for-env (assoc-value *propagator-parents* predicate-type)))
    `(defmethod predicate-subscribe! ((,var ,predicate-type) ,prop-name ,constraint-system-name ,state-space-name)
       (with-propagation-lexical-env (,var ,predicate-type-for-env ,constraint-system-name ,state-space-name t)
         ,@body))))

(defmacro define-predicate-state-checker ((predicate-type) () &body body)
  (let ((constraint-system-name (gensym))
        (state-space-name (gensym))
        (var-name (gensym))
        predicate-type-for-env)
    (if (eql (assoc-value *propagator-parents* predicate-type) 'prop-base)
        (setf predicate-type-for-env predicate-type)
        (setf predicate-type-for-env (assoc-value *propagator-parents* predicate-type)))
    `(defmethod predicate-state ((,var-name ,predicate-type) ,constraint-system-name ,state-space-name)
       (with-propagation-lexical-env (,var-name ,predicate-type-for-env ,constraint-system-name ,state-space-name t)
         ,@body))))

(defmacro define-predicate-propagator-maker (((pred-name predicate-type) negated-p) () &body body)
  (let ((constraint-system-name (gensym))
        (state-space-name (gensym))
        predicate-type-for-env)
    (if (eql (assoc-value *propagator-parents* predicate-type) 'prop-base)
        (setf predicate-type-for-env predicate-type)
        (setf predicate-type-for-env (assoc-value *propagator-parents* predicate-type)))
    `(defmethod make-propagator-for-predicate ((,pred-name ,predicate-type) ,constraint-system-name ,state-space-name ,negated-p)
       (with-propagation-lexical-env (,pred-name ,predicate-type-for-env ,constraint-system-name ,state-space-name t)
         ,@body))))

(defgeneric predicate-state (pred constraint-system state-space))

(defgeneric make-propagator-for-predicate (pred constraint-system state-space negated-p))

(defgeneric predicate-subscribe! (pred prop constraint-system state-space))

(defun safe-var-base/active-p (obj)
  (if (var-base-p obj)
      (var-base/active-p obj)
      t))
