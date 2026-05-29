;;;; Copyright (c) 2014 Massachusetts Institute of Technology

;;;; This software may not be redistributed, and can only be retained and used
;;;; with the explicit written consent of the author, subject to the following
;;;; conditions:

;;;; The above copyright notice and this permission notice shall be included in
;;;; all copies or substantial portions of the Software.

;;;; This software may only be used for non-commercial, non-profit, research
;;;; activities.

;;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESSED
;;;; OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;;;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
;;;; THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;;;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
;;;; FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
;;;; DEALINGS IN THE SOFTWARE.

(in-package :TPN)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Essential Elements for Temporal Plan Networks (TPNs)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-tn-feature :simple-guarded-temporal-constraints :requires :simple-temporal-constraints)

(define-tn-feature :simple-guarded-contingent-temporal-constraints :requires :simple-contingent-temporal-constraints)

(define-tn-feature :guarded-probabilistic-temporal-constraints :requires :probabilistic-temporal-constraints)

(define-tn-feature :simple-guarded-episodes)

(define-tn-feature :simple-guarded-contingent-episodes :requires :simple-guarded-episodes)

(define-tn-feature :guarded-probabilistic-episodes :requires :simple-guarded-episodes)

(define-tn-feature :guarded-events)

;; TODO - Relaxation features (when implemented)

(defparameter *tpn-features*  (list :simple-guarded-temporal-constraints
                                    :simple-guarded-episodes
                                    :guarded-events))

(defparameter *tpnu-features* (list :simple-guarded-temporal-constraints
                                    :simple-guarded-episodes
                                    :guarded-events
                                    :simple-guarded-contingent-temporal-constraints
                                    :simple-guarded-contingent-episodes))

(defparameter *ptpn-features* (list :simple-guarded-temporal-constraints
                                    :simple-guarded-episodes
                                    :guarded-events
                                    :simple-guarded-contingent-temporal-constraints
                                    :simple-guarded-contingent-episodes
                                    :guarded-probabilistic-temporal-constraints
                                    :guarded-probabilistic-episodes))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helper classes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defclass guarded-object ()
  ((guard
    :initarg :guard
    :initform (make-instance 'boolean-constant :value T)
    :type boolean-expression
    :accessor guard))
  (:documentation "Represents any temporal network member (event, constraint,
etc.) that has a guard."))


(defclass dispatchable-object ()
  ((dispatch
    :initarg :dispatch
    :initform nil
    :accessor dispatch))
  (:documentation "Represents any temporal network member (event, constraint,
etc.) that is dispatchable."))

(defmethod dispatch (obj)
  "Make non-dispatchable objects just return an empty dispatch string."
  "")


(defclass temporal-plan-network (temporal-network)
  ;; TODO - I think that TN's should also have an ID. We should talk about this,
  ;; and possibly add it to TN XSD's.
  ;;
  ;; This will probably be necessary once we start doing nested TPNs.
  ((id
    :initform (gensym "TPN")
    :accessor id
    :initarg :id
    :type symbol
    :documentation "Generated IDs start with \"TPN.\"")
   (start-event
    :initarg :start
    :accessor tpn-start-event
    :documentation "The start event of the TPN.  All of
its episodes should be reachable from START.")
   (end-event
    :initarg :end
    :accessor tpn-end-event
    :documentation "The end event of the TPN.")
   (decision-variable-by-id
    :initform (make-hash-table :test #'equal)
    :type hash-table
    :accessor decision-variable-by-id
    :documentation "A hash table mapping decision variable IDs (symbols) to
decision variable objects.")
   (state-variable-by-id
    :initform (make-hash-table :test #'equal)
    :type hash-table
    :accessor state-variable-by-id
    :documentation "A hash table mapping state variable IDs (symbols) to
state variable objects."))
  (:documentation  "A class representing a Temporal Plan Network (TPN)."))

(defmethod initialize-instance :after ((tpn temporal-plan-network) &key (default-event-type 'tpn-event))
  (setf (slot-value tpn 'default-event-type) default-event-type))

(defmethod number-of-decision-variables ((tpn temporal-plan-network))
  (hash-table-count (decision-variable-by-id tpn)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Events
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defclass tpn-event (temporal-event dispatchable-object guarded-object)
  ()
  (:documentation "A class representing an event in a TPN."))


(defmethod network-supports-object? and (network (e tpn-event))
  ;; Prevent guarded events from going into non-guarded temporal networks
  (member :guarded-events (features network)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Temporal constraints and episodes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defclass episode (temporal-constraint dispatchable-object)
  ((state-constraint
    :type boolean-expression
    :initarg :state-constraint
    :accessor episode-state-constraint
    :documentation "The state constraint encoded in this episode."))
  (:documentation "A mixin class for anything that is an episode (which has a state constraint)"))


(defclass simple-guarded-temporal-constraint (simple-temporal-constraint guarded-object)
  ()
  (:documentation "A simple temporal constraint with a guard."))

(defclass simple-guarded-contingent-temporal-constraint (simple-contingent-temporal-constraint guarded-object)
  ()
  (:documentation "A simple, contingent temporal constraint with a guard."))

(defclass guarded-probabilistic-temporal-constraint (probabilistic-temporal-constraint guarded-object)
  ()
  (:documentation "A probabilistic temporal constraint with a guard."))

(defclass simple-guarded-episode (simple-guarded-temporal-constraint episode)
  ()
  (:documentation "A guarded episode."))

(defclass simple-guarded-contingent-episode (simple-guarded-contingent-temporal-constraint episode)
  ()
  (:documentation "A contingent guarded episode."))

(defclass guarded-probabilistic-episode (guarded-probabilistic-temporal-constraint episode)
  ()
  (:documentation "A guarded episode with probabilistic duration."))

;; TODO: When we get to the point of not immediately expanding all macro TPNs,
;; we should rethink if this should inherit from SIMPLE-GUARDED-EPISODE. I (ET)
;; suspect we'll want to make it inherit from episode (if anything) and mix it
;; in with the dynamic-mixins system.
(defclass macro-episode (simple-guarded-episode)
  ((tpn-id
    :type symbol
    :initarg :macro-tpn-id
    :accessor macro-tpn-id
    :documentation "The ID of the TPN that this episode refers to."))
  (:documentation ""))

;; Allow methods to operate on TPN's with non-guarded elements
(defmethod guard (obj)
  ;; TODO - since this makes a new instance every time, may be inefficient.
  (make-instance 'boolean-constant :value T))

(defmethod network-supports-object? and (network (tc simple-guarded-temporal-constraint))
  ;; Ensure the new temporal constraint types and episodes can only be added if supported.
  (member :simple-guarded-temporal-constraints (features network)))

(defmethod network-supports-object? and (network (tcc simple-guarded-contingent-temporal-constraint))
  (member :simple-guarded-contingent-temporal-constraints (features network)))

(defmethod network-supports-object? and (network (te simple-guarded-episode))
  (member :simple-guarded-episodes (features network)))

(defmethod network-supports-object? and (network (tce simple-guarded-contingent-episode))
  (member :simple-guarded-contingent-episodes (features network)))




;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Decision Variables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass decision-variable (temporal-network-member guarded-object)
  ((domain
    :initform nil
    :initarg :domain
    :type list
    :accessor decision-variable-domain)
   (id
    :initform (gensym "DV") ;; Overrides the id provided by temporal-network-member to start with DV
    :documentation "Generated IDs start with \"DV.\"")
   (type
    :initform :controllable
    :initarg :type
    :accessor decision-variable-type
    :type symbol
    :documentation "The type; either :controllable, :uncontrollable, or :probabilistic.")
   (at-event
    :initform nil
    :initarg :at-event
    :accessor decision-variable-at-event
    :documentation "The event at which this choice takes place, if specified, otherwise nil if left unspecified."))
  (:documentation "Represents a decision variable. Note that it is guarded!"))


(defclass decision-variable-value ()
  ((name
    :initarg :name
    :accessor decision-variable-value-name)
   (utility
    :initarg :utility
    :accessor decision-variable-value-utility)
    (probability
     :initarg :probability
     :accessor decision-variable-value-probability)
   )
  (:documentation "Represents a value for a decision variable."))


(defmethod check-object-unique ((tpn temporal-plan-network) (dv decision-variable))
  (with-accessors ((decision-variable-by-id decision-variable-by-id)) tpn
    (let ((existing-dv (gethash (id dv) decision-variable-by-id)))
      (when existing-dv
        (error 'duplicate-object-id :existing-object existing-dv :new-object dv :network tpn)))))


(defmethod perform-add-object-to-network! ((tpn temporal-plan-network) (dv decision-variable))
  (with-accessors ((decision-variable-by-id decision-variable-by-id)) tpn
    (setf (gethash (id dv) decision-variable-by-id) dv)))


(defclass decision-variable-assignment (boolean-expression)
  ((decision-variable
    :initarg :variable
    :type decision-variable
    :initform (error "Must specify variable")
    :accessor decision-variable-assignment-variable)
   (value
    :initarg :value
    :accessor decision-variable-assignment-value))
  (:documentation ""))


(defmethod initialize-instance :after ((dv decision-variable) &rest init-args)
  "Ensures that the domain does not contain duplicate value names."
  (declare (ignore init-args))
  (with-slots (domain) dv
    (let* ((domain-values (mapcar #'decision-variable-value-name domain))
           (domain-values-unique (remove-duplicates domain-values)))
      (unless (= (length domain-values) (length domain-values-unique))
        (error "Domain contains duplicate value names")))))


(defmethod initialize-instance :after ((dva decision-variable-assignment) &rest init-args)
  "Ensures that the assigned value is in the variable's domain."
  ;; TODO - this method will be slow / inefficient for large domains.
  (declare (ignore init-args))
  (with-slots (decision-variable value) dva
    (with-slots (domain) decision-variable
      (unless (member value (mapcar #'decision-variable-value-name domain) :test #'equal)
        (error "Value \"~a\" is not part of decision variable's domain" value)))))



(defmethod network-supports-object? and ((tpn temporal-plan-network) (dv decision-variable))
  T)



(defgeneric find-decision-variable (network dv-spec)
  (:documentation "=> DECISION-VARIABLE or NIL

Find all decision variables in NETWORK that match DV-SPEC. Currently supported dv
specs are:

- Decision variable ID (symbol).

Returns NIL if no matching event is found."))

(defmethod find-decision-variable ((network temporal-plan-network) (id symbol))
  (with-accessors ((decision-variable-by-id decision-variable-by-id)) network
    ;; Look up the ID. Don't return secondary value as it's not part
    ;; of API that this uses a hash table.
    (nth-value 0 (gethash id decision-variable-by-id))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; State variables
;;
;; A state variable serves a different purpose than decision variables.
;; Each state variable has a "variable-domain" - either a "finite-variable-domain"
;; or a "continuous-variable-domain". These don't have utilities though, unlike
;; decision variables.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defclass state-variable (temporal-network-member)
  ((id
    :initform (gensym "SV")
    :documentation "Generated IDs start with \"SV\"")
   (domain
    :initarg :domain
    :type variable-domain
    :accessor state-variable-domain)
   (initial-value
    :initarg :initial-value
    :initform nil
    :type t ;; can be either a state-variable-constant or a continuous value
    :accessor state-variable-initial))
  (:documentation "Represents a state variable."))


(defclass state-variable-constant ()
  ((value
    :initarg :value
    :accessor state-variable-constant-value))
  (:documentation "Represents a constant value that is part of a state variable's
domain"))

(defclass variable-domain ()
  ()
  (:documentation "Super class for different types of variable domains."))


(defclass finite-variable-domain (variable-domain)
  ((values
    :initform nil
    :type list
    :initarg :values
    :accessor finite-variable-domain-values))
  (:documentation "Represents a finite variable domain."))


(defclass continuous-variable-domain (variable-domain)
  ((lowerbound
    :initform 0.0
    :initarg :lowerbound
    :accessor continuous-variable-domain-lowerbound)
   (upperbound
    :initform 0.0
    :initarg :upperbound
    :accessor continuous-variable-domain-upperbound))
  (:documentation "Represents a continuous range of values."))

(defclass state-variable-at-event ()
  ((state-variable
    :initarg :state-variable
    :type state-variable
    :accessor state-variable-at-event-state-variable)
   (event
    :initarg :event
    :type event
    :accessor state-variable-at-event-event))
  (:documentation "Represents an observation of the given state variable
at the given event."))


(defmethod print-object ((sv state-variable) s)
  (format s "~a" (id sv)))

(defmethod print-object ((svc state-variable-constant) s)
  (with-slots (value) svc
    (format s "~a" value)))

(defmethod print-object ((fvd finite-variable-domain) s)
  (with-slots (values) fvd
    (format s "#<FINITE-VARIABLE-DOMAIN: {~{~a~^, ~}}>" values)))

(defmethod print-object ((cvd continuous-variable-domain) s)
  (with-slots (lowerbound upperbound) cvd
    (format s "#<CONTINUOUS-VARIABLE-DOMAIN: [~a, ~a]>" lowerbound upperbound)))

(defmethod print-object ((sv@e state-variable-at-event) s)
  (with-slots (state-variable event) sv@e
    (format s "~a@~a" (id state-variable) (id event))))


(defmethod network-supports-object? and ((tpn temporal-plan-network) (sv state-variable))
  T)


(defmethod check-object-unique ((tpn temporal-plan-network) (sv state-variable))
  (with-accessors ((state-variable-by-id state-variable-by-id)) tpn
    (let ((existing-sv (gethash (id sv) state-variable-by-id)))
      (when existing-sv
        (error 'duplicate-object-id :existing-object existing-sv :new-object sv :network tpn)))))


(defmethod perform-add-object-to-network! ((tpn temporal-plan-network) (sv state-variable))
  (with-accessors ((state-variable-by-id state-variable-by-id)) tpn
    (setf (gethash (id sv) state-variable-by-id) sv)))


(defgeneric find-state-variable (network sv-spec)
  (:documentation "=> STATE-VARIABLE or NIL

Find all decision variables in NETWORK that match SV-SPEC. Currently supported sv
specs are:

- State variable ID (symbol).

Returns NIL if no matching event is found."))

(defmethod find-state-variable ((network temporal-plan-network) (id symbol))
  (with-accessors ((state-variable-by-id state-variable-by-id)) network
    ;; Look up the ID. Don't return secondary value as it's not part
    ;; of API that this uses a hash table.
    (nth-value 0 (gethash id state-variable-by-id))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Boolean expressions (used in guard & state constraints)
;;
;; Represents some boolean logic operations, such as AND, OR, and NOT. Also
;; represents other useful things, like assignments to decision variables,
;; conditions like EQUALITY(mode1, "on"), ABOVE(b1, b2), or other conditions:
;; CONDITION(sv@e, ..., ...). Note that that these types are, for simplicity,
;; reused across guard conditions and state constraints (though some, such as
;; decision variable assignments, are only valid in one or the other).
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass boolean-expression-timepoint ()
  ((timepoint
    :initarg :timepoint
    :type (member :start :end)
    :accessor boolean-expression-timepoint-timepoint)
   (offset
    :initform 0
    :initarg :offset
    :type real
    :accessor boolean-expression-timepoint-offset))
  (:documentation "A timepoint used in WFFs."))

(defclass boolean-expression-when ()
  ()
  (:documentation "Represents when boolean expressions are evaluated."))

(defclass boolean-expression-when-at (boolean-expression-when)
  ((time-point
    :initform (make-instance 'boolean-expression-timepoint :timepoint :end)
    :initarg :time
    :type boolean-expression-timepoint
    :accessor boolean-expression-when-at-time))
  (:documentation "Represents an expression evaluated at a specific time point."))

(defclass boolean-expression-when-between (boolean-expression-when)
  ((from-time
    :initform (make-instance 'boolean-expression-timepoint :timepoint :start)
    :initarg :from
    :type boolean-expression-timepoint
    :accessor boolean-expression-when-between-from)
   (to-time
    :initform (make-instance 'boolean-expression-timepoint :timepoint :end)
    :initarg :to
    :type boolean-expression-timepoint
    :accessor boolean-expression-when-between-to))
  (:documentation "Represents an expression evaluated at a range of time points."))

(defclass boolean-expression ()
  ()
  (:documentation "A generic super class representing some sort of boolean expression."))

(defclass boolean-negation (boolean-expression)
  ((expression
    :initarg :expression
    :accessor boolean-negation-expression
    :type boolean-expression))
  (:documentation "Represents a negation of the given expression."))

(defclass boolean-conjunction (boolean-expression)
  ((conjuncts
    :initform nil
    :initarg :expressions
    :accessor boolean-conjunction-conjuncts
    :type list))
  (:documentation "Represents the conjunction of the given expressions."))

(defclass boolean-disjunction (boolean-expression)
  ((disjuncts
    :initform nil
    :initarg :expressions
    :accessor boolean-disjunction-disjuncts
    :type list))
  (:documentation "Represents the disjunction of the given expressions."))

(defclass boolean-constant (boolean-expression)
  ((value
    :initform nil
    :initarg :value
    :type (or T nil)
    :accessor boolean-constant-value))
  (:documentation "Represents a Boolean constant: either True or False."))

(defclass condition-boolean-expression (boolean-expression)
  ((time-checked
    :initarg :when
    :initform (make-instance 'boolean-expression-when-between)
    :accessor condition-boolean-expression-when)
   (condition
    :initarg :condition
    :type string
    :accessor condition-boolean-expression-condition)
   (values
    :initarg :values
    :type list
    :accessor condition-boolean-expression-values))
  (:documentation "Represents a condition over a bunch of values. The
values can be made different things - constants, state variables, state
variable observations @ specific events, etc."))


;; Some printers for these objects
(defmethod print-object ((b boolean-constant) s)
  (with-slots (value) b
    (format s (if value
                  "True"
                  "False"))))

(defmethod print-object ((da decision-variable-assignment) s)
  (with-slots (decision-variable value) da
    (format s "~a = ~a" (name decision-variable) value)))

(defmethod print-object ((b boolean-conjunction) s)
  (with-slots (conjuncts) b
    (format s "(~{~a~^ ∧ ~})" conjuncts)))

(defmethod print-object ((b boolean-disjunction) s)
  (with-slots (disjuncts) b
    (format s "(~{~a~^ ∨ ~})" disjuncts)))

(defmethod print-object ((b boolean-negation) s)
  (with-slots (expression) b
    (format s "¬(~a)" expression)))

(defmethod print-object ((c condition-boolean-expression) s)
  (with-slots (condition values) c
    (format s "~a(~{~a~^, ~})" condition values)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Macros
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmacro do-decision-variables ((dv-var network &optional resultform) &body body)
  (let ((function-name (gensym))
        (key-name (gensym))
        (value-name (gensym)))
    `(flet ((,function-name (,key-name ,value-name)
              (declare (ignore ,key-name))
              (let ((,dv-var ,value-name))
                ,@body)))
       (maphash #',function-name (decision-variable-by-id ,network))
       ,resultform)))

(defmacro do-state-variables ((dv-var network &optional resultform) &body body)
  (let ((function-name (gensym))
        (key-name (gensym))
        (value-name (gensym)))
    `(flet ((,function-name (,key-name ,value-name)
              (declare (ignore ,key-name))
              (let ((,dv-var ,value-name))
                ,@body)))
       (maphash #',function-name (state-variable-by-id ,network))
       ,resultform)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Making TPN's
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun make-temporal-plan-network (name)
  "=> TEMPORAL-PLAN-NETWORK instance

Convenience method to construct a TPN with default features (all constraints
have bounded time)."
  (make-instance 'temporal-plan-network
                 :name name
                 :features *tpn-features*
                 :default-event-type 'tpn-event))
