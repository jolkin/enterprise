(uiop:define-package #:opsat-v3/state-space/vars/defs
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:alexandria)
  (:import-from #:odo))

(in-package #:opsat-v3/state-space/vars/defs)

(setup-logger)

(defsection @opsat-v3-dev/state-space/vars/defs
    (:title "Common Variable Implementation")
  "Variables are the primary movers and shakers in this propagation
framework. Constraint-system's variables offer two features beyond
what Odo's APIs call for.

1. Their domains can be modified in place using `ASSERT!`.

2. They expose functionality that allow functions to be called when
certain domain modifications take place.

##### Modification Events #####

Whenever a domain is modified through `ASSERT!`, it must return a
\"modification event\". This modification event describes how the
domain was changed by that action. Each variable implementation
defines its own modification events, but there are three special
events every variable must support:

+ `:NONE` - Simply put, no domain modification has actually occurred.

+ `:VALUE` - The domain of the variable has been changed to include
only one value.

+ `:FAIL` - The domain of the variable has been wiped out.

##### Propagation Conditions #####

Using the `SUBSCRIBE!` function, functions can be registered to run
when a \"propagation condition\" is met. Each variable implementation
defines the conditions it supports, as well as under what modification
events they are scheduled to run. There is one special propagation
condition that implementations must support:

+ `:VALUE` - Scheduled by the `:VALUE` modification event.

The variables themselves are not responsible for executing the
functions that are scheduled. That responsibility is delegated to the
propagation constraint-system attached to the variable's state space. A corollary
to this is that functions are not scheduled to be run if the variable
is not associated with a state space.

##### Defining a variable implementation #####"
  (var-base class)
  (var-base-p function)
  (var-base/index function)
  (var-base/meta function)
  (var-base/active-p function)
  (make-var-meta function)
  (define-variable-interface macro)

  "##### Introspection of implementations #####"
  (var-mod-events generic-function)
  (var-mod-combine generic-function)
  (var-propagation-conditions generic-function)
  (var-active-propagation-conditions generic-function)

  "##### Modification of domains #####"
  (assert! function)
  (assert-=! generic-function)
  (assert-/=! generic-function)
  (assert-<=! generic-function)
  (assert->=! generic-function)
  (assert-<! generic-function)
  (assert->! generic-function)
  (notify! function)
  (fail-or-deactivate! function)
  "##### Copy Support #####"
  (opsat-v3/copy-variable generic-function)
  "##### State Space Support #####"
  (register-listener function))

(defgeneric var-mod-events (variable-or-type)
  (:documentation "Return a list of modification events for VARIABLE-OR-TYPE."))

(defgeneric var-mod-combine (variable-or-type mod-event-1 mod-event-2)
  (:documentation "Given a `VARIABLE-OR-TYPE` return the modification
event that represents the combination of `MOD-EVENT-1` and
`MOD-EVENT-2`."))

(defgeneric var-active-propagation-conditions (variable-or-type mod-event)
  (:documentation "Given a `VARIABLE-OR-TYPE` and a `MOD-EVENT`,
determine which propagation conditions are active."))

(defgeneric var-propagation-conditions (variable-or-type)
  (:documentation "Return a list of propagation conditions defined for
`VARIABLE-OR-TYPE`."))

(defstruct (var-meta (:conc-name var-meta/))
  name
  annotations
  uncontrollable-p
  conditional-p)

(defstruct (var-base (:conc-name var-base/))
  "The base structure for propagation variables. Maintains the
variable's subscriptions, annotations, and the state spaces it is
associated with. Every variable implementation must subclass this
structure."
  meta
  (listeners nil
   :type list)
  (index 0
   :type (integer 0))
  (active-p t
   :type (or boolean
             (eql :unknown))))

(defmacro define-variable-interface (name () &rest options)
  "Define a new variable interface used for propagation. Defines a
structure as well as implementations of required generic functions for
introspection of the variable type and its capabilities.

`NAME` is the name of the generated structure. It is recommended that
names be prefixed with some descriptor followed by a slash and then
the name of the variable type. This is so that there are no symbol
collisions and it is very clear when using the debugger what
implementation is being used.

`OPTIONS` is a list of additional info about this variable. The
currently recognized options are:

+ `(:MOD-EVENTS &REST EVENT-DESCRIPTIONS)`
+ `(:MOD-COMBINATIONS COMBINATION-TABLE)`
+ `(:PROP-CONDITIONS &REST PROP-DESCRIPTIONS)`

```
EVENT-DESCRIPTIONS := (EVENT-NAME+)
```
"
  (let* ((mod-events (make-mod-event-list
                      (rest (find :mod-events options :key #'first))))
         (mod-combinations (rest (find :mod-combinations options :key #'first)))
         (propagation-condition-descs (rest (find :propagation-conditions options :key #'first)))
         (propagation-conditions (mapcar #'first propagation-condition-descs))
         (combine-body)
         (pc-lookup)
         (pc-body))
    (check-mod-combinations mod-combinations mod-events)
    (setf pc-lookup (make-pc-lookup propagation-condition-descs mod-events))
    (setf pc-body `((nth-value 0 (assoc-value ',pc-lookup mod-event))))
    (setf combine-body `((cond
                           ((or (eql mod-event-1 :fail)
                                (eql mod-event-2 :fail))
                            :fail)
                           ((or (eql mod-event-1 :value)
                                (eql mod-event-2 :value))
                            :value)
                           ((eql mod-event-1 :none)
                            mod-event-2)
                           ((eql mod-event-2 :none)
                            mod-event-1)
                           (t
                            (nth-value 0 (assoc-value (assoc-value ',mod-combinations mod-event-1)
                                                      mod-event-2))))))
    `(progn
       (defstruct (,name (:include var-base)
                         (:conc-name ,(concatenate 'string (string name) "/"))))
       (defmethod var-mod-events ((var ,name))
         ',mod-events)
       (defmethod var-mod-events ((var (eql ',name)))
         ',mod-events)
       (defmethod var-mod-combine ((var ,name) mod-event-1 mod-event-2)
         ,@combine-body)
       (defmethod var-mod-combine ((var (eql ',name)) mod-event-1 mod-event-2)
         ,@combine-body)
       (defmethod var-active-propagation-conditions ((var ,name) mod-event)
         ,@pc-body)
       (defmethod var-active-propagation-conditions ((var (eql ',name)) mod-event)
         ,@pc-body)
       (defmethod var-propagation-conditions ((var ,name))
         ',propagation-conditions)
       (defmethod var-propagation-conditions ((var (eql ',name)))
         ',propagation-conditions))))

(defun make-pc-lookup (prop-descriptions mod-events)
  (setf mod-events (remove :fail (remove :none mod-events)))
  (let ((output nil))
    (dolist (me mod-events)
      (push (cons me nil) output)
      (dolist (desc prop-descriptions)
        (when (member me (getf (rest desc) :scheduled-by))
          (push (first desc) (assoc-value output me)))))
    output))

(defun make-mod-event-list (mod-events)
  (unless (member :none mod-events)
    (push :none mod-events))
  (unless (member :value mod-events)
    (push :value mod-events))
  (unless (member :fail mod-events)
    (push :fail mod-events))
  mod-events)

(defun check-mod-combinations (table mod-events)
  (setf mod-events (remove :value (remove :fail (remove :none mod-events))))
  (check-type table list)
  (mapc #'(lambda (x) (check-type x list)) table)
  (assert (set-equal (mapcar #'car table) mod-events))
  (assert (every #'(lambda (x)
                     (set-equal (mapcar #'car x) mod-events))
                 (mapcar #'rest table)))
  (assert (every #'(lambda (x)
                     (every (rcurry #'member mod-events) (mapcar #'cdr x)))
                 (mapcar #'rest table))))


;;; Modifications

(defvar *domain-modification-functions* nil
  "A list of every known domain modification function useable during
propagation. This list must not be modified other than by
DEFINE-DOMAIN-MOD-GENERIC (or things will probably fail
spectacularly).")

(defmacro define-domain-mod-generic (name lambda-list &rest options)
  "Define and register a new domain modification generic function with
NAME. LAMBDA-LIST must be a regular lambda list with no key or
optional arguments. OPTIONS can be be :DOCUMENTATION or :METHOD (as in
DEFGENERIC)."
  (when (or (member '&key lambda-list)
            (member '&rest lambda-list)
            (member '&optional lambda-list)
            (member '&aux lambda-list))
    (error "Lambda list must be entirely required arguments."))
  (when (remove :method
                (remove :documentation options
                        :key #'first)
                :key #'first)
    (error "Unrecognized options."))
  (setf name (intern (concatenate 'string
                                  (string 'assert-)
                                  (string name))))
  `(progn
     (defgeneric ,name ,lambda-list
       ,@options)
     (eval-when (:load-toplevel :execute)
       (pushnew ',name *domain-modification-functions*))))

(defun notify! (var event)
  "Notify `VAR`'s listeners that modification event `EVENT` has
occurred."
  (mapc (rcurry #'funcall var event) (var-base/listeners var)))

(define-domain-mod-generic =! (variable value)
  (:documentation "Reduce VARIABLE's domain to contain only VALUE.

This function is not meant to be called directly. It must be
implemented by a variable supporting the `:=` assertion."))

(define-domain-mod-generic /=! (variable value)
  (:documentation "Modify VARIABLE's domain so that VALUE is
removed.

This function is not meant to be called directly. It must be
implemented by a variable supporting the `:/=` assertion."))

(define-domain-mod-generic <=! (numeric-var value)
  (:documentation "Modify NUMERIC-VAR's domain so that all values
greater than VALUE are removed.

This function is not meant to be called directly. It must be
implemented by a variable supporting the `:<=` assertion."))

(define-domain-mod-generic >=! (numeric-var value)
  (:documentation "Modify NUMERIC-VAR's domain so that all values less
than VALUE are removed.

This function is not meant to be called directly. It must be
implemented by a variable supporting the `:>=` assertion."))

(define-domain-mod-generic <! (numeric-var value)
  (:documentation "Modify NUMERIC-VAR's domain so that all values
greater than or equal to VALUE are removed.

This function is not meant to be called directly. It must be
implemented by a variable supporting the `:<` assertion."))

(define-domain-mod-generic >! (numeric-var value)
  (:documentation "Modify NUMERIC-VAR's domain so that all values less
than or equal to VALUE are removed.

This function is not meant to be called directly. It must be
implemented by a variable supporting the `:>` assertion."))

(define-domain-mod-generic active! (variable value)
  (:documentation "Modify the activation statis of `VARIABLE`. `VALUE` can
be T or NIL.

This function is not meant to be called directly. It must be implemented by all
variables."))

(defun assert! (var condition value)
  "Change `VAR`'s domain subject to `CONDITION` and `VALUE`.

The recognized conditions are:

+ `:=`
+ `:/=`
+ `:<=`
+ `:<`
+ `:>=`
+ `:>`
+ `:ACTIVE`

This function currently just delegates the real work to the
appropriate `ASSERT-*!` function, but that may change in the future."
  (ecase condition
    (:=
     (assert-=! var value))
    (:/=
     (assert-/=! var value))
    (:<=
     (assert-<=! var value))
    (:>=
     (assert->=! var value))
    (:<
     (assert-<! var value))
    (:>
     (assert->! var value))
    (:active
     (assert-active! var value))))

(defun register-listener (var listener)
  "Notifies `VAR` that `CONSTRAINT-SYSTEM` should receive any notifications
passed to it."
  (pushnew listener (var-base/listeners var) :test #'eq))

(defgeneric opsat-v3/copy-variable (var)
  (:documentation "return a copy of `VAR`. Does **not** copy `VAR`'s
subscriptions."))


;;; Modify activation status

(defun fail-or-deactivate! (var)
  (if (eql (var-base/active-p var) t)
      (notify! var :fail)
      (assert-active! var nil)))

(defmethod assert-active! ((var var-base) value)
  (check-type value boolean)
  (log-trace "Asserting ~S activation status as ~S" (odo:name var) value)
  (unless (or (eq (var-base/active-p var) :unknown)
              (eq (var-base/active-p var) value))
    (notify! var :fail))
  (setf (var-base/active-p var) value)
  (when value
    (if (odo:assigned-p var)
        (notify! var :value)
        (notify! var :bound)))
  (notify! var :activation))



;;; Implement Odo interface

(defmethod odo:name ((var var-base))
  (var-meta/name (var-base/meta var)))

(defmethod odo:domain-p ((var var-base))
  t)

(defmethod odo:variable-p ((var var-base))
  (not (var-meta/conditional-p (var-base/meta var))))

(defmethod odo:annotation ((var var-base) annotation-name &optional default-value)
  (getf (var-meta/annotations (var-base/meta var)) annotation-name default-value))

(defmethod odo:annotation-iterator ((var var-base))
  (let ((annotations (var-meta/annotations (var-base/meta var))))
    (odo:make-iterator :next-fun (lambda ()
                                   (values (pop annotations) (pop annotations)))
                       :done-fun (lambda ()
                                   (null annotations)))))

(defmethod print-object ((var var-base) stream)
  (odo:print-odo-variable var stream))

(defmethod odo:conditional-variable-p ((var var-base))
  (var-meta/conditional-p (var-base/meta var)))

(defmethod odo:type ((var var-base))
  (if (var-meta/uncontrollable-p (var-base/meta var))
      (if (var-meta/conditional-p (var-base/meta var))
          (make-instance 'odo:uncontrollable-conditional-variable)
          (make-instance 'odo:uncontrollable-variable))
      (if (var-meta/conditional-p (var-base/meta var))
          (make-instance 'odo:controllable-conditional-variable)
          (make-instance 'odo:controllable-variable))))

(defmethod odo:variable-activation-status ((var var-base))
  (ecase (var-base/active-p var)
    (t
     :active)
    ((nil)
     :inactive)
    (:unknown
     :unknown)))

(defmethod odo:assigned-p :around ((var var-base))
  (or (null (var-base/active-p var))
      (and (eq (var-base/active-p var)
               t)
           (call-next-method))))

(defmethod odo:assigned-value :around ((var var-base))
  (unless (odo:assigned-p var)
    (error "DOMAIN ERROR."))
  (if (var-base/active-p var)
      (call-next-method)
      odo:+variable-inactive-value+))
