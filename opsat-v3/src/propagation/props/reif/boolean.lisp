(uiop:define-package #:opsat-v3/propagation/props/reif/boolean
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/preds
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/propagation/props/boolean/all
          #:opsat-v3/state-space/vars/defs
          #:alexandria
          #:iterate)
  (:import-from #:odo
                #:assigned-p
                #:assigned-value
                #:in-domain-p))

(in-package #:opsat-v3/propagation/props/reif/boolean)

(defsection @opsat-v3-dev/propagation/props/reif/boolean (:title "Boolean Reif")
  "placeholder"
  (make-predicate/boolean function)
  (make-predicate/boolean-and function)
  (make-predicate/boolean-or function))

(define-predicate boolean-pred
  (var nil :type :variable :read-only t)
  (negated-p nil :type :boolean :read-only t))

(defun make-predicate/boolean (var &optional negated-p)
  (make-boolean-pred :var var :negated-p negated-p))

(define-predicate-state-checker (boolean-pred) ()
  (if (odo:assigned-p -var-)
      (ecase (odo:assigned-value -var-)
        (t
         (if -negated-p-
             :unsat
             :sat))
        ((nil)
         (if -negated-p-
             :sat
             :unsat))
        (odo:+variable-inactive-value+
         :inactive))
      :unknown))

(define-predicate-propagator-maker ((pred boolean-pred) negated-p) ()
  (if (xor -negated-p- negated-p)
      (assert! -var- := nil)
      (assert! -var- := t))
  nil)

(define-predicate-subscriber ((pred boolean-pred) prop)
  (subscribe! -constraint-system- -var- prop :value))



(define-predicate boolean-and-pred
  (positive nil :type :variable-vector :read-only t)
  (negative nil :type :variable-vector :read-only t))

(defun make-predicate/boolean-and (positive negative)
  (make-boolean-and-pred :positive positive
                         :negative negative))

(define-predicate-state-checker (boolean-and-pred) ()
  (let ((a-var-is-not-inactive-p nil)
        (potential-failure-exists-p nil))
    (or
     ;; First, iterate over all the positive variables.
     (iter (for v :in-opsat-v3-xvector -positive-)
           (ecase (var-base/active-p v)
             ((t)
              (setf a-var-is-not-inactive-p t)
              (if (odo:assigned-p v)
                  (unless (odo:assigned-value v)
                    ;; Variable is active *and* assigned the value NIL. This
                    ;; predicate is never satisfiable, return :UNSAT.
                    (return :unsat))
                  ;; Variable is active and not assigned. There is a potential
                  ;; failure waiting to happen since NIL is still in the domain.
                  (setf potential-failure-exists-p t)))
             ;; Variable is inactive so we just ignore it.
             ((nil))
             (:unknown
              (setf a-var-is-not-inactive-p t)
              (when (odo:in-domain-p v nil)
                ;; Variable activation not determined yet. And NIL is in the
                ;; domain. That means the variable *could* still become active
                ;; and be assigned nil.
                (setf potential-failure-exists-p t)))))
     ;; Next, iterate over all the negative variables.
     (iter (for v :in-opsat-v3-xvector -negative-)
           (ecase (var-base/active-p v)
             ((t)
              (setf a-var-is-not-inactive-p t)
              (if (odo:assigned-p v)
                  (when (odo:assigned-value v)
                    ;; Variable is active *and* assigned the value T. This
                    ;; predicate is never satisfiable, return :UNSAT.
                    (return :unsat))
                  ;; Variable is active and not assigned. There is a potential
                  ;; failure waiting to happen since T is still in the domain.
                  (setf potential-failure-exists-p t)))
             ;; Variable is inactive so we just ignore it.
             ((nil))
             (:unknown
              (setf a-var-is-not-inactive-p t)
              (when (odo:in-domain-p v t)
                ;; Variable activation not determined yet. And T is in the
                ;; domain. That means the variable *could* still become active
                ;; and be assigned T.
                (setf potential-failure-exists-p t)))))
     ;; If some variable's activation status is T or :unknown, look to see if
     ;; potential failures exist. If so, return :UNKNOWN, otherwise we're :SAT.
     (if a-var-is-not-inactive-p
         (if potential-failure-exists-p
             :unknown
             :sat)
         ;; If we've fallen through to here, all variables are inactive so the
         ;; entire predicate is inactive.
         :inactive))))

(define-predicate-propagator-maker ((pred boolean-and-pred) negated-p) ()
  (if negated-p
      (make-propagator/boolean-or (copy-xvector -negative- :unbox t)
                                  (copy-xvector -positive- :unbox t))
      (make-propagator/boolean-and (copy-xvector -positive- :unbox t)
                                   (copy-xvector -negative- :unbox t))))

(define-predicate-subscriber ((pred boolean-and-pred) prop)
  (iter (for v :in-opsat-v3-xvector -positive-)
        (subscribe! -constraint-system- v prop :value))
  (iter (for v :in-opsat-v3-xvector -negative-)
        (subscribe! -constraint-system- v prop :value)))



(define-predicate boolean-or-pred
  (positive nil :type :variable-vector :read-only t)
  (negative nil :type :variable-vector :read-only t))

(defun make-predicate/boolean-or (positive negative)
  (make-boolean-or-pred :positive positive
                        :negative negative))

(define-predicate-state-checker (boolean-or-pred) ()
  (let ((a-var-is-not-inactive-p nil)
        (potential-failure-exists-p nil)
        (every-var-assigned-p t))
    (or
     ;; First, iterate over all the positive variables.
     (iter (for v :in-opsat-v3-xvector -positive-)
           (ecase (var-base/active-p v)
             ((t)
              (setf a-var-is-not-inactive-p t)
              (if (odo:assigned-p v)
                  (if (odo:assigned-value v)
                      ;; Variable is active *and* assigned the value T. This
                      ;; predicate is satisfied! Return :SAT.
                      (return :sat)
                      (setf potential-failure-exists-p t))
                  ;; Variable is active and not assigned. There is a potential
                  ;; failure waiting to happen since NIL is still in the domain.
                  (setf potential-failure-exists-p t
                        every-var-assigned-p nil)))
             ;; Variable is inactive so we just ignore it.
             ((nil))
             (:unknown
              (setf a-var-is-not-inactive-p t)
              (when (odo:in-domain-p v nil)
                ;; Variable activation not determined yet. And NIL is in the
                ;; domain. That means the variable *could* still become active
                ;; and be assigned nil.
                (setf potential-failure-exists-p t)))))
     ;; Next, iterate over all the negative variables.
     (iter (for v :in-opsat-v3-xvector -negative-)
           (ecase (var-base/active-p v)
             ((t)
              (setf a-var-is-not-inactive-p t)
              (if (odo:assigned-p v)
                  (if (odo:assigned-value v)
                      (setf potential-failure-exists-p t)
                      ;; Variable is active *and* assigned the value NIL. This
                      ;; predicate is satisfied! Return :SAT.
                      (return :sat))
                  ;; Variable is active and not assigned. There is a potential
                  ;; failure waiting to happen since T is still in the domain.
                  (setf potential-failure-exists-p t
                        every-var-assigned-p nil)))
             ;; Variable is inactive so we just ignore it.
             ((nil))
             (:unknown
              (setf a-var-is-not-inactive-p t)
              (when (odo:in-domain-p v t)
                ;; Variable activation not determined yet. And T is in the
                ;; domain. That means the variable *could* still become active
                ;; and be assigned T.
                (setf potential-failure-exists-p t)))))
     ;; If some variable's activation status is T or :unknown, look to see if
     ;; potential failures exist. If so, return :UNKNOWN, otherwise we're :SAT.
     (cond
       ((and a-var-is-not-inactive-p
             potential-failure-exists-p
             every-var-assigned-p)
        :unsat)
       ((and a-var-is-not-inactive-p
             potential-failure-exists-p)
        :unknown)
       (a-var-is-not-inactive-p
        :sat)
       (t
        ;; If we've fallen through to here, all variables are inactive so the
        ;; entire predicate is inactive.
        :inactive)))))

(define-predicate-propagator-maker ((pred boolean-or-pred) negated-p) ()
  (if negated-p
      (make-propagator/boolean-and (copy-xvector -negative- :unbox t)
                                   (copy-xvector -positive- :unbox t))
      (make-propagator/boolean-or (copy-xvector -positive- :unbox t)
                                  (copy-xvector -negative- :unbox t))))

(define-predicate-subscriber ((pred boolean-or-pred) prop)
  (iter (for v :in-opsat-v3-xvector -positive-)
        (subscribe! -constraint-system- v prop :value))
  (iter (for v :in-opsat-v3-xvector -negative-)
        (subscribe! -constraint-system- v prop :value)))
