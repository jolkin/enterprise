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


;; Define a package for XML parsing of TPN's. Uses TPN (which uses TN)
(uiop:define-package #:tpn/serialization/xml
  (:use :cl
        ;; :mtk-serialization.sxml
        :temporal-networks
        :tpn
        :iterate)
  (:export
   #:+positive-infinity+
   #:+negative-infinity+
   #:write-networks-to-xml-file
   #:write-networks-to-xml-stream))


(in-package #:tpn/serialization/xml)

(defvar *global-parser-state* nil "When parsing multiple TPNs, they need to
share the same parser state object.")

(defclass tpn-parser-state (parser-state)
  ((state-variable-ht
    :initform (make-hash-table)
    :reader state-variable-ht)))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Parsing
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric make-conjunction (guard1 guard2)
  (:documentation "Make a new guard that is the conjunction of guard1 and guard2.")
  (:method (guard1 guard2)
    (error "Don't know how to make a conjunction from these~
            types. Please extend MAKE-CONJUNCTION in tpn-serialization.lisp")))

(defmethod make-conjunction ((guard1 boolean-constant) (guard2 boolean-constant))
  (make-instance 'boolean-constant :value (and (boolean-constant-value guard1)
                                               (boolean-constant-value guard2))))

(defmethod copy-assignment ((assignment decision-variable-assignment))
  (make-instance 'decision-variable-assignment
                 :value (decision-variable-assignment-value assignment)
                 :variable (decision-variable-assignment-variable assignment)))

(defmethod copy-conjunction ((conjunction boolean-conjunction))
  (make-instance 'boolean-conjunction
                 :expressions (mapcar #'copy-assignment (boolean-conjunction-conjuncts conjunction))))

(defmethod make-conjunction ((guard1 boolean-constant) (guard2 boolean-conjunction))
  (if (boolean-constant-value guard1)
      (copy-conjunction guard2)
      (make-instance 'boolean-constant :value nil)))

(defmethod make-conjunction ((guard1 boolean-conjunction) (guard2 boolean-constant))
  (make-conjunction guard2 guard1))

(defmethod make-conjunction ((guard1 boolean-constant) (guard2 decision-variable-assignment))
  (if (boolean-constant-value guard1)
      (copy-assignment guard2)
      (make-instance 'boolean-constant :value nil)))

(defmethod make-conjunction ((guard1 decision-variable-assignment) (guard2 boolean-constant))
  (make-conjunction guard2 guard1))

(defmethod make-conjunction ((guard1 decision-variable-assignment) (guard2 decision-variable-assignment))
  (make-instance 'boolean-conjunction :expressions (list (copy-assignment guard1)
                                                         (copy-assignment guard2))))

(defmethod make-conjunction ((guard1 boolean-conjunction) (guard2 boolean-conjunction))
  (make-instance 'boolean-conjunction :expressions (nconc (boolean-conjunction-conjuncts (copy-conjunction guard1))
                                                          (boolean-conjunction-conjuncts (copy-conjunction guard2)))))

(defmethod make-conjunction ((guard1 boolean-conjunction) (guard2 decision-variable-assignment))
  (make-instance 'boolean-conjunction :expression (cons (copy-assignment guard2)
                                                        (boolean-conjunction-conjuncts (copy-conjunction guard1)))))

(defmethod make-conjunction ((guard1 decision-variable-assignment) (guard2 boolean-conjunction))
  (make-conjunction guard2 guard1))

(defun expand-macro-episode! (tpn episode child-tpn)
  "Modifies TPN and EPISODE in place and destroys the consistency of CHILD-TPN."
  ;; Now insert the child-tpn into the tpn.
  (do-events (event child-tpn)
    ;; First, set the network slot to the new network.
    (setf (slot-value event 'tn::network) tpn)
    ;; Now, make sure the ID is unique.
    (when (find-event tpn (id event))
      (setf (slot-value event 'tn::id) (gensym)))
    ;; Enter the ID of this event into TPN's ht.
    (setf (gethash (id event) (slot-value tpn 'tn::events-by-id)) event)
    ;; Update the guard of the event.
    (setf (guard event) (make-conjunction (guard event)
                                          (guard episode))))
  ;; Now insert the constraints into the TPN.
  (do-constraints (constraint child-tpn)
    ;; First, set the network slot to the new network.
    (setf (slot-value constraint 'tn::network) tpn)
    ;; Now, make sure the ID is unique.
    (when (find-temporal-constraint tpn (id constraint))
      (setf (slot-value constraint 'tn::id) (gensym)))
    ;; Enter the ID of this constraint into TPN's ht.
    (setf (gethash (id constraint) (slot-value tpn 'tn::constraints-by-id)) constraint)
    ;; Update the guard of the constraint.
    (setf (guard constraint) (make-conjunction (guard constraint)
                                               (guard episode))))
  ;; Now insert the decision variables into the TPN.
  (do-decision-variables (dv child-tpn)
    ;; First, set the network slot to the new network.
    (setf (slot-value dv 'tn::network) tpn)
    ;; Now, make sure the ID is unique.
    (when (find-decision-variable tpn (id dv))
      (setf (slot-value dv 'tn::id) (gensym)))
    ;; Enter the ID of this variable into TPN's ht.
    (setf (gethash (id dv) (slot-value tpn 'tpn::decision-variable-by-id)) dv))
  ;; Now insert the state variables into the TPN.
  (do-state-variables (sv child-tpn)
    ;; First, set the network slot to the new network.
    (setf (slot-value sv 'tn::network) tpn)
    ;; We don't need to check if IDs are unique because that is ensured by the
    ;; parser.
    ;;
    ;; Enter the ID of this variable into TPN's ht.
    (setf (gethash (id sv) (slot-value tpn 'tpn::state-variable-by-id)) sv))
  ;; Insert a [0,0] constraint between the from-event of the macro episode and
  ;; the start-event of child-tpn.
  (make-instance 'simple-guarded-episode
                 :from-event (from-event episode)
                 :to-event (tpn-start-event child-tpn)
                 :network tpn
                 :lower-bound 0
                 :upper-bound 0
                 :guard (guard episode)
                 :state-constraint (make-instance 'boolean-constant :value t))
  ;; Now the same with the end events.
  (make-instance 'simple-guarded-episode
                 :from-event (tpn-end-event child-tpn)
                 :to-event (to-event episode)
                 :network tpn
                 :lower-bound 0
                 :upper-bound 0
                 :guard (guard episode)
                 :state-constraint (make-instance 'boolean-constant :value t))
  ;; Last, change the class of the macro episode to remove the macro ID.
  ;;
  ;; Note: if we switch to dynamic-mixins, this call should be a simple one to
  ;; remove macro-episode from the mixin.
  (change-class episode 'simple-guarded-episode)
  tpn)

(defun flatten-tpn (top-level-tpn &rest macro-tpns)
  ;; Walk the constraints of top-level-tpn, replacing macro-episodes until there
  ;; are none remaining.
  (iter (for macros = (iter (for (nil episode) in-hashtable (tn::constraints-by-id top-level-tpn))
                            (when (typep episode 'tpn::macro-episode)
                              (collecting episode))))
        (until (null macros))
        (iter (for macro in macros)
              (for child-tpn = (find (tpn::macro-tpn-id macro) macro-tpns :key #'id))
              (expand-macro-episode! top-level-tpn macro child-tpn)
              ;; Remove the child tpn from the macro-tpns list. This gives us
              ;; some form of error checking to make sure there is no recursion
              ;; or other issues.
              (setf macro-tpns (delete child-tpn macro-tpns))))
  top-level-tpn)

(defmethod parse-network ((network-name (eql :|tpns|)) top-level-node &key id-package &allow-other-keys)
  "=> TEMPORAL-PLAN-NETWORK object

Attempts to read multiple TPNs from an XML document and flattens them into one
TPN."
  (let* ((*global-parser-state* (make-instance 'tpn-parser-state :id-package id-package))
         (tpns (mapcar #'(lambda (x) (parse-network (node-name x) x))
                       (node-children top-level-node)))
         ;; Find the top level TPN. Right now, the XSD spec doesn't let us
         ;; specify which is the top level TPN, so we assume the TPN was
         ;; generted from RMPL code and the top level TPN has the name
         ;; "Main.run"
         (top-level-tpn (or (find "run()" tpns :key #'name :test #'string=)
                            (first tpns))))
    (apply #'flatten-tpn top-level-tpn (remove top-level-tpn tpns))))

(defmethod parse-network ((network-name (eql :|tpn|)) top-level-node &key id-package &allow-other-keys)
  "=> TEMPORAL-PLAN-NETWORK object

Top level function for parsing a network from an XML file. Must specialize on
the name of the root node in the XML file."
  ;; We are parsing a plain old temporal constraint network. First, determine
  ;; the features this network will have.
  (let* ((top-level-node (node-children top-level-node))
         ;; Make a parser state
         (parser-state (or *global-parser-state* (make-instance 'tpn-parser-state :id-package id-package)))
         ;; Get the ID
         (id (parse-network-id top-level-node parser-state))
         ;; Then, determine the name.
         (name (parse-network-name top-level-node))
         ;; TODO - features in the XSD do not align with features in TN package. We
         ;; should probably talk and standardize these. For now, features ignored and using
         ;; default *tpn-feautres*
         ;;(features (parse-network-features top-level-node))
         ;; The start / end event ID's (will be resolved to event objects later)
         (start-event-id (parse-start-event-id top-level-node parser-state))
         (end-event-id (parse-end-event-id top-level-node parser-state))
         ;; Then find the list of events
         (events (find :|events| top-level-node :key #'node-name))
         ;; Then find the list of all decision variables
         (decision-variables (find :|decision-variables| top-level-node :key #'node-name))
         ;; Then find all the state variables
         (state-variables (find :|state-variables| top-level-node :key #'node-name))
         ;; Then find all the initial states
         (initial-states (find :|initial-state| top-level-node :key #'node-name))
         ;; Then find the list of temporal constraints ...
         (temporal-constraints (find :|temporal-constraints| top-level-node :key #'node-name))
         ;; ... and the list of episodes
         (episodes (find :|episodes| top-level-node :key #'node-name))

         ;; Last, instantiate the object to fill in.
         (network (make-instance 'temporal-plan-network
                                 :id id
                                 :name name
                                 :features *ptpn-features* ;; TODO should be parsed in somehow - see above
                                 :default-event-type 'tpn-event)))

    ;; Next, instantiate all decision variables.
    (parse-variables-into-network decision-variables state-variables network parser-state)

    ;; Next, store the initial state for the state-variables, if it exists
    (parse-initial-state-into-network initial-states network parser-state)

    ;; Next, instantiate all of the events.
    (do-node-children (event events)
      (parse-node-into-network event network parser-state))

    ;; Resolve the start and end events
    (setf (tpn-start-event network)
          (find-event network start-event-id))
    (setf (tpn-end-event network)
          (find-event network end-event-id))

    ;; Resolve the at-event's of any decision variables
    (do-decision-variables (dv network)
      (when (decision-variable-at-event dv)
        (setf (decision-variable-at-event dv)
              (find-event network (decision-variable-at-event dv)))))

    ;; Then instantiate all of the temporal constraints...
    (do-node-children (tc temporal-constraints)
      (parse-node-into-network tc network parser-state))

    ;; ... and all of the episodes.
    (do-node-children (ep episodes)
      (parse-node-into-network ep network parser-state))

    ;; Return the completed network
    network))

(defun parse-network-id (node parser-state)
  "Find the name node and parse it as a string."
  (symbol-for-id-string (node-value (find :|id| node :key #'node-name)) parser-state))

(defun parse-start-event-id (node parser-state)
  "Find the name node and parse it as a string."
  (symbol-for-id-string (node-value (find :|start-event| node :key #'node-name)) parser-state))

(defun parse-end-event-id (node parser-state)
  "Find the name node and parse it as a string."
  (symbol-for-id-string (node-value (find :|end-event| node :key #'node-name)) parser-state))

(defmethod %parse-node-into-network ((node-name (eql :|event|)) event (network temporal-plan-network) parser-state)
  (let (name id guard dispatch)
    (do-node-children (child event)
      (ecase (node-name child)
        (:|name|
          (setf name (node-value child)))
        (:|id|
          (setf id (symbol-for-id-string (node-value child) parser-state)))
        (:|guard|
          (setf guard (parse-guard child network parser-state)))
        (:|dispatch|
          (setf dispatch (if (node-has-value? child)
                             (node-value child)
                             nil)))))
    (log:debug "Parsed event " name id)
    (make-instance 'tpn-event ;; TODO external
                   :id id
                   :name name
                   :dispatch dispatch
                   :guard guard
                   :network network))
  (values))



(defmethod parse-variables-into-network (decision-variables-node state-variables-node (network temporal-plan-network) parser-state)
  ;; This has to bootstrap in an interesting way. First we need to load all decision variables.
  ;; But since decision variables have guards that may depend on other decision (or state) variables, we need
  ;; to instantiate them all in a first pass first, and then in a second pass actually process the guards.
  ;;
  ;; Phase I: Parse all decision variables, except for their guard conditions
  (do-node-children (decision-variable-node decision-variables-node)
    ;; Parse this decision variable node
    (let (id name domain at-event type)
      (do-node-children (child decision-variable-node)
        (ecase (node-name child)
          (:|id|
            (setf id (symbol-for-id-string (node-value child) parser-state)))
          (:|name|
            (setf name (node-value child)))
          (:|type|
            (setf type (parse-decision-variable-type (node-value child))))
          (:|domain|
            (setf domain (parse-decision-variable-values child)))
          (:|at-event|
            (setf at-event (symbol-for-id-string (node-value child) parser-state)))
          (:|guard|
            ;; Do nothing right now. Will be processed in the second pass.
            )))
      ;; TODO - throw an error if not all fields were defined
      (make-instance 'decision-variable
                     :id id
                     :name name
                     :type type
                     :domain domain
                     :at-event at-event
                     :network network)))


  ;; Next, parse all state variables
  (do-node-children (state-variable-node state-variables-node)
    ;; Parse this state variable node
    (let (id name domain)
      (do-node-children (child state-variable-node)
        (ecase (node-name child)
          (:|id|
            (setf id (symbol-for-id-string (node-value child) parser-state)))
          (:|name|
            (setf name (node-value child)))
          (:|domain|
            (setf domain (parse-state-variable-domain child)))))
      ;; TODO - throw an error if not all fields were defined
      (alexandria:if-let ((existing-state-var (gethash id (state-variable-ht parser-state))))
        ;; Bypass checking and add directly to network's HT.
        (setf (gethash id (tpn::state-variable-by-id network)) existing-state-var)
        ;; Else, make a new instance and add it the the parser state.
        (setf (gethash id (state-variable-ht parser-state))
              (make-instance 'state-variable :id id :name name :domain domain :network network)))))



  ;; Phase II: Parse guard variables
  (do-node-children (decision-variable-node decision-variables-node)
    (let (id g)
      (do-node-children (child decision-variable-node)
        (case (node-name child)
          (:|guard|
            (setf g (parse-guard child network parser-state)))
          (:|id|
            (setf id (symbol-for-id-string (node-value child) parser-state)))))
      ;; TODO - error check and make sure we got the guard
      (setf (guard (find-decision-variable network id)) g))))

(defmethod parse-decision-variable-values (domain-node)
  (let (domain)
    (do-node-children (domainval-node domain-node)
      (ecase (node-name domainval-node)
        (:|domainval|
          (let (name (utility 0.0) (probability 0.0))
            (do-node-children (child domainval-node)
              (ecase (node-name child)
                (:|value|
                  (setf name (node-value child)))
                (:|utility|
                  (setf utility (parse-number (node-value child))))
                (:|probability|
                    (setf probability (parse-number (node-value child))))))
            ;; TODO - throw an error if (not (and name utility)) is true (both weren't defined)
            (push (make-instance 'decision-variable-value
                                 :name name :utility utility :probability probability)
                  domain)))))
    domain))

(defmethod parse-decision-variable-type (type-string)
  (let ((type-string-clean (string-trim '(#\Space #\Newline) (string-downcase type-string))))
   (cond
     ((equalp type-string-clean "controllable")
      :controllable)
     ((equalp type-string-clean "uncontrollable")
      :uncontrollable)
     ((equalp type-string-clean "probabilistic")
      :probabilistic)
     (T
      (error "Unknown decision variable type: ~a" type-string)))))


(defmethod parse-state-variable-domain (domain-node)
  "Parses and returns a domain object."
  (let (domain)
    (do-node-children (child domain-node)
      (ecase (node-name child)
        (:|finite-domain|
          (setf domain (parse-finite-domain child)))
        (:|continuous-domain|
          (setf domain (parse-continuous-domain child)))))
    domain))


(defmethod parse-finite-domain (finite-domain-node)
  "Parses a finite domain (set of values), and returns it."
  (let (values)
    (do-node-children (domainval-node finite-domain-node)
      (ecase (node-name domainval-node)
        (:|value|
          (push (node-value domainval-node) values))))
    (make-instance 'finite-variable-domain :values values)))


(defmethod parse-continuous-domain (continuous-domain-node)
  "Parses a continuous domai, and returns it."
  (let (lowerbound upperbound)
    (do-node-children (range-node continuous-domain-node)
      (ecase (node-name range-node)
        (:|range|
          (do-node-children (child range-node)
            (ecase (node-name child)
              (:|lower-bound|
                (setf lowerbound (parse-number (node-value child))))
              (:|upper-bound|
                (setf upperbound (parse-number (node-value child)))))))))
    (make-instance 'continuous-variable-domain
                   :lowerbound lowerbound
                   :upperbound upperbound)))

(defmethod parse-initial-state-into-network (initial-state (network temporal-plan-network) parser-state)
  (do-node-children (assignment-node initial-state)
    (ecase (node-name assignment-node)
      (:|assignment|
        (let (state-variable-name state-variable initial-value)
          (do-node-children (child assignment-node)
            (ecase (node-name child)
              (:|state-variable|
                (setf state-variable-name (symbol-for-id-string (node-value child) parser-state))
                (when state-variable-name
                  (setf state-variable (gethash state-variable-name  (tpn::state-variable-by-id network)))))
              (:|value|
                (setf initial-value (symbol-for-id-string (node-value child) parser-state)))
              ))
          (when state-variable
            (setf (tpn::state-variable-initial state-variable) initial-value))))
      ))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Parsing guards
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod parse-guard (guard-node (network temporal-plan-network) parser-state)
  (let ((child (first (node-children guard-node))))
    (ecase (node-name child)
      (:|boolean-constant|
        (parse-guard-boolean-constant child))
      (:|decision-variable-equals|
        (parse-guard-decision-variable-equals child network parser-state))
      (:|state-variable-guard|
        (parse-guard-state-variable-guard child network parser-state))
      (:|and|
        (parse-guard-and child network parser-state))
      (:|or|
        (parse-guard-or child network parser-state))
      (:|not|
        (parse-guard-not child network parser-state))
      (:|boolean-expression|
        (parse-condition-boolean-expression child network parser-state))
      (:|wff| ;; Just unpack wff tags
        (parse-guard child network parser-state)))))

(defmethod parse-state-constraint (sc-node (network temporal-plan-network) parser-state)
  ;; Uses the same parsing code as guard's
  (parse-guard sc-node network parser-state))


(defmethod parse-guard-boolean-constant (boolean-constant-node)
  (let ((constant (string-downcase (node-value boolean-constant-node)))
        (value nil))
    (cond
      ((or (equal "true" constant)
           (equal "t" constant))
       (setf value T))
      ((or (equal "false" constant)
           (equal "f" constant))
       (setf value nil))
      (T
       (error "Unrecognized boolean constant: \"~a\"" constant)))
    (make-instance 'boolean-constant :value value)))


(defmethod parse-guard-decision-variable-equals (dve-node (network temporal-plan-network) parser-state)
  (let (variable-id value variable)
    (do-node-children (child dve-node)
      (ecase (node-name child)
        (:|variable|
          (setf variable-id (symbol-for-id-string (node-value child) parser-state)))
        (:|value|
          (setf value (node-value child)))))
    ;; Throw an error if both aren't set
    (unless (and variable-id value)
      (error "Malformed TPN: <decision-variable-equals> tag must contain both variable and value!"))
    ;; Attempt to look up the variable. Will return nil if not found.
    (setf variable (find-decision-variable network variable-id))
    (unless variable
      (error "Malformed TPN: <decision-variable-equals> tag references unknown variable \"~a\"!" variable-id))
    (make-instance 'decision-variable-assignment
                   :variable variable
                   :value value)))


(defmethod parse-guard-state-variable-guard (svg-node (network temporal-plan-network) parser-state)
  (parse-condition-boolean-expression svg-node network parser-state))


(defmethod parse-guard-and (and-node (network temporal-plan-network) parser-state)
  (make-instance 'boolean-conjunction
                 :expressions
                 (parse-guard-list and-node network parser-state)))


(defmethod parse-guard-or (or-node (network temporal-plan-network) parser-state)
  (make-instance 'boolean-disjunction
                 :expressions
                 (parse-guard-list or-node network parser-state)))

(defmethod parse-guard-not (not-node (network temporal-plan-network) parser-state)
  (make-instance 'boolean-negation
                 :expression (parse-guard (first (node-children not-node)) network parser-state)))

(defmethod parse-condition-boolean-expression (cbe-node (network temporal-plan-network) parser-state)
  (let (condition values expression-when)
    (do-node-children (child cbe-node)
      (ecase (node-name child)
        (:|condition|
          (setf condition (node-value child)))
        (:|value|
          (push (parse-condition-value child network parser-state) values))
        (:|when|
          (setf expression-when (parse-condition-boolean-when child network parser-state)))))
    (unless expression-when
      (setf expression-when (make-instance 'boolean-expression-when-between)))
    (make-instance 'condition-boolean-expression
                   :condition condition
                   :values (nreverse values)
                   :when expression-when)))


(defmethod parse-condition-value (val-node (network temporal-plan-network) parser-state)
  (let (value)
    (do-node-children (child val-node)
      (ecase (node-name child)
        (:|constant|
          (setf value (parse-constant child network parser-state)))
        (:|state-variable|
          (setf value (find-state-variable network (symbol-for-id-string (node-value child) parser-state))))
        (:|state-variable-at|
          (setf value (parse-state-value-at child network parser-state)))))
    value))

(defmethod parse-constant (const-node (network temporal-plan-network) parser-state)
  "Parse a constant by first seeing if it is a number. If so, parse value as a
number, otherwise as a symbol."
  (let ((value (ignore-errors (parse-number (node-value const-node)))))
    (unless value
      (setf value (symbol-for-id-string (node-value const-node) parser-state)))
    (make-instance 'state-variable-constant :value value)))


(defmethod parse-state-value-at (sva-node (network temporal-plan-network) parser-state)
  (let (sv event)
    (do-node-children (child sva-node)
      (ecase (node-name child)
        (:|variable|
          (setf sv (find-state-variable network (symbol-for-id-string (node-value child) parser-state))))
        (:|event|
          (setf event (find-event network (symbol-for-id-string (node-value child) parser-state))))))
    (make-instance 'state-variable-at-event :event event :state-variable sv)))


(defmethod parse-guard-list (guard-list-node (network temporal-plan-network) parser-state)
  (loop for child in (node-children guard-list-node)
       collecting (parse-guard child network parser-state)))

(defmethod parse-condition-boolean-when (node (network temporal-plan-network) parser-state)
  (assert (eql (node-name node) :|when|))
  (assert (= 1 (length (node-children node))))
  (let ((child (first (node-children node))))
    (ecase (node-name child)
      (:|at|
        (parse-condition-boolean-when-at child network parser-state))
      (:|between|
        (parse-condition-boolean-when-between child network parser-state)))))

(defmethod parse-condition-boolean-when-between (node (network temporal-network) parser-state)
  (assert (eql (node-name node) :|between|))
  (assert (= 2 (length (node-children node))))
  (let (from to)
    (do-node-children (child node)
      (ecase (node-name child)
        (:|from|
          (setf from (parse-boolean-expression-timepoint child network parser-state)))
        (:|to|
          (setf to (parse-boolean-expression-timepoint child network parser-state)))))
    (make-instance 'boolean-expression-when-between :to to :from from)))

(defmethod parse-condition-boolean-when-at (node (network temporal-network) parser-state)
  (assert (eql (node-name node) :|at|))
  (assert (= 1 (length (node-children node))))
  (do-node-children (child node)
    (ecase (node-name child)
      (:|at|
        (make-instance 'boolean-expression-when-at
                       :time (parse-boolean-expression-timepoint child
                                                                 network parser-state))))))

(defmethod parse-boolean-expression-timepoint (node (network temporal-plan-network) parser-state)
  (let (timepoint
        (offset 0))
    (do-node-children (child node)
      (ecase (node-name child)
        (:|timepoint|
          (setf timepoint (intern (string-upcase (node-value child)) :keyword)))
        (:|offset|
          (setf offset (parse-number (node-value child))))))
    (assert (member timepoint '(:start :end)))
    (make-instance 'boolean-expression-timepoint :timepoint timepoint :offset offset)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Parsing temporal constraints and episodes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod %parse-node-into-network ((node-name (eql :|temporal-constraint|)) constraint-node (network temporal-plan-network) parser-state)
  (let (id name to-event from-event param1 param2 duration-type guard)
    (do-node-children (child constraint-node)
      (ecase (node-name child)
        (:|name|
          (setf name (node-value child)))
        (:|id|
          (setf id (symbol-for-id-string (node-value child) parser-state)))
        (:|to-event|
          (setf to-event (symbol-for-id-string (node-value child) parser-state)))
        (:|from-event|
          (setf from-event (symbol-for-id-string (node-value child) parser-state)))
        (:|duration|
          (multiple-value-setq (param1 param2 duration-type) (parse-duration child network parser-state)))
        (:|guard|
          (setf guard (parse-guard child network parser-state)))))
    ;;(log:debug "Parsed simple temporal constraint " name id to-event from-event lower-bound upper-bound)
    (case duration-type
      (controllable
       (make-instance 'simple-guarded-temporal-constraint
                      :from-event from-event
                      :to-event to-event
                      :id id
                      :name name
                      :network network
                      :upper-bound param2
                      :lower-bound param1
                      :guard guard))

      (uncontrollable
       (make-instance 'simple-guarded-contingent-temporal-constraint
                      :from-event from-event
                      :to-event to-event
                      :id id
                      :name name
                      :network network
                      :upper-bound param2
                      :lower-bound param1
                      :guard guard))
      (probabilistic
       (make-instance 'guarded-probabilistic-temporal-constraint
                      :from-event from-event
                      :to-event to-event
                      :id id
                      :name name
                      :network network
                      :dist-type param1
                      :dist-parameters param2
                      :guard guard))))
  (values))


(defmethod %parse-node-into-network ((node-name (eql :|episode|)) episode-node (network temporal-plan-network) parser-state)
  (let (id name to-event from-event param1 param2 duration-type guard dispatch state-constraint macro-id)
    (do-node-children (child episode-node)
      (ecase (node-name child)
        (:|name|
          (setf name (node-value child)))
        (:|id|
          (setf id (symbol-for-id-string (node-value child) parser-state)))
        (:|to-event|
          (setf to-event (symbol-for-id-string (node-value child) parser-state)))
        (:|from-event|
          (setf from-event (symbol-for-id-string (node-value child) parser-state)))
        (:|duration|
          (multiple-value-setq (param1 param2 duration-type) (parse-duration child network parser-state)))
        (:|guard|
          (setf guard (parse-guard child network parser-state)))
        (:|dispatch|
          (setf dispatch (node-value child)))
        (:|state-constraint|
          (setf state-constraint (parse-state-constraint child network parser-state)))
        (:|macro-tpn-id|
          (setf macro-id (symbol-for-id-string (node-value child) parser-state)))))
    ;; (log:debug "Parsed episode" name id to-event from-event param1 param2 macro-id)
    (if macro-id
        (make-instance 'tpn::macro-episode
                       :from-event from-event
                       :to-event to-event
                       :id id
                       :name name
                       :network network
                       :upper-bound param2
                       :lower-bound param1
                       :dispatch dispatch
                       :guard guard
                       :state-constraint state-constraint
                       :macro-tpn-id macro-id)


        (case duration-type
          (controllable
            (make-instance 'simple-guarded-episode
                           :from-event from-event
                           :to-event to-event
                           :id id
                           :name name
                           :network network
                           :upper-bound param2
                           :lower-bound param1
                           :dispatch dispatch
                           :guard guard
                           :state-constraint state-constraint))
          (uncontrollable
            (make-instance 'simple-guarded-contingent-episode
                           :from-event from-event
                           :to-event to-event
                           :id id
                           :name name
                           :network network
                           :upper-bound param2
                           :lower-bound param1
                           :dispatch dispatch
                           :guard guard
                           :state-constraint state-constraint))
          (probabilistic
            (make-instance 'guarded-probabilistic-episode
                           :from-event from-event
                           :to-event to-event
                           :id id
                           :name name
                           :network network
                           :dist-type param1
                           :dist-parameters param2
                           :dispatch dispatch
                           :guard guard
                           :state-constraint state-constraint)))))
  (values))


;; TODO - this needs to be more generic, so that other types of durations are supported
;; per the XSD TPN specification. Perhaps via specialization and/or features?
(defmethod parse-duration (duration-node (network temporal-plan-network) parser-state)
  (declare (ignore parser-state))
  ;; Parse a requirement/contingent/probabilistic duration
  ;; for bounded duration, param1 and param2 are lb and ub
  ;; for probabilistic duration param1 is the distribution type, param2 is
  ;; the list of parameters
  (let (param1 param2 duration-type)
    (do-node-children (bounded-duration-node duration-node)
      (ecase (node-name bounded-duration-node)

        (:|bounded-duration|
          (setf duration-type 'controllable)
          (do-node-children (child bounded-duration-node)
            (ecase (node-name child)
              (:|lower-bound|
                (setf param1 (parse-number (node-value child))))
              (:|upper-bound|
                (setf param2 (parse-number (node-value child)))))))

        (:|set-bounded-uncertain-duration|
          (setf duration-type 'uncontrollable)
          (do-node-children (child bounded-duration-node)
            (ecase (node-name child)
              (:|lower-bound|
                (setf param1 (parse-number (node-value child))))
              (:|upper-bound|
                (setf param2 (parse-number (node-value child)))))))

        (:|probabilistic-uncertain-duration|
          (setf duration-type 'probabilistic)
          (do-node-children (child bounded-duration-node)
            (ecase (node-name child)
              (:|distribution-type|
                (setf param1
                      (tn:canonicalize-dist-name (node-value child))))
              (:|parameters|
                (do-node-children (parameter child)
                  (ecase (node-name parameter)
                    (:|parameter|
                      (push (parse-number (node-value parameter)) param2))))
                (setf param2 (nreverse param2)))))
          (if (not param1)
              (error "Not a recognised probability distribution."))
          (let ((dist-parameters-labels (tn:arguments-for-dist-name param1))
                dist-parameters)
            (if (not (eq (length dist-parameters-labels)
                         (length param2)))
                (error "Mismatch in number of distribution parameters."))
            (loop
               :for label :in dist-parameters-labels
               :for value :in param2
               :do
               (push value dist-parameters)
               (push label dist-parameters))
            (setf param2 dist-parameters))
          )))
    (values param1 param2 duration-type)))



;; TODO: Implement contingent temporal constraints





;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Writing
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun write-networks-to-xml-stream (networks stream)
  "=> boolean

Write NETWORK as an XML document to STREAM. Returns T if the write was successful,
NIL (or condition) if the write was unsuccessful."
  (when stream
    (format stream "~a" (s-xml:print-xml-string (write-networks networks) :pretty t :input-type :sxml))
    t))

(defun write-networks-to-xml-file (networks pathname &key (if-exists :error))
  (with-open-file (f pathname :direction :output :if-exists if-exists)
    (format f "<?xml version=\"1.0\" encoding=\"UTF-8\"?>")
    (write-networks-to-xml-stream networks f)))

(defun write-networks (networks)
  (make-node :|tpns|
             :attributes-plist
             (list :|xmlns| "http://mers.csail.mit.edu/tpn"
                   :|xsi:schemaLocation| "http://mers.csail.mit.edu/tpn http://mers.csail.mit.edu/tpn-1.0.xsd"
                   :|xmlns:xsi| "http://www.w3.org/2001/XMLSchema-instance")
             :children
             (mapcar (lambda (network)
                       (make-node :|tpn|
                                  :children
                                  (list (make-id-node network)
                                        (make-name-node network)
                                        ;; (make-features-node network) TODO: need to standardize features in this package vs. XSD features
                                        (make-node :|features|)
                                        (make-start-event-node network)
                                        (make-end-event-node network)
                                        (make-events-node network)
                                        (make-temporal-constaints-node network)
                                        (make-episodes-node network)
                                        (make-chance-constraints-node network)
                                        (make-decision-variables-node network)
                                        (make-state-variables-node network))))
                     networks)))

(defmethod write-network ((network temporal-plan-network))
  "=> Representation of NETWORK as SXML list."
  (make-node :|tpns|
             :attributes-plist
             (list :|xmlns| "http://mers.csail.mit.edu/tpn"
                   :|xsi:schemaLocation| "http://mers.csail.mit.edu/tpn http://mers.csail.mit.edu/tpn-1.0.xsd"
                   :|xmlns:xsi| "http://www.w3.org/2001/XMLSchema-instance")
             :children
             (list (make-node :|tpn|
                              :children
                              (list (make-id-node network)
                                    (make-name-node network)
                                    ;; (make-features-node network) TODO: need to standardize features in this package vs. XSD features
                                    (make-node :|features|)
                                    (make-start-event-node network)
                                    (make-end-event-node network)
                                    (make-events-node network)
                                    (make-temporal-constaints-node network)
                                    (make-episodes-node network)
                                    (make-chance-constraints-node network)
                                    (make-decision-variables-node network)
                                    (make-state-variables-node network))))))


;; TODO - Remove this if we define an ID for TN's
(defmethod make-id-node ((network temporal-plan-network))
  (make-node :|id| :value (id network)))


(defmethod make-start-event-node ((network temporal-plan-network))
  (make-node :|start-event| :value (id (tpn-start-event network))))


(defmethod make-end-event-node ((network temporal-plan-network))
  (make-node :|end-event| :value (id (tpn-end-event network))))


(defmethod make-event-node ((event tpn-event) (network temporal-plan-network))
  (make-node :|event|
             :children
             (list (make-node :|id| :value (id event))
                   (make-node :|name| :value (name event))
                   (make-guard-node (guard event) network)
                   (make-node :|dispatch| :value (dispatch event)))))


(defmethod make-temporal-constaints-node ((network temporal-plan-network))
  (let ((temp nil))
    (make-node :|temporal-constraints|
               :children
               (do-constraints (tc network temp)
                 (when (not (or (typep tc 'simple-guarded-episode)
                                (typep tc 'simple-guarded-contingent-episode)
                                (typep tc 'guarded-probabilistic-episode)))
                   (push (make-constraint-node tc network) temp))))))

(defmethod make-episodes-node ((network temporal-plan-network))
  (let ((temp nil))
    (make-node :|episodes|
               :children
               (do-constraints (ep network temp)
                 (when (or (typep ep 'simple-guarded-episode)
                           (typep ep 'simple-guarded-contingent-episode)
                           (typep ep 'guarded-probabilistic-episode)
                           (typep ep 'macro-episode))
                   (push (make-constraint-node ep network) temp))))))


(defmethod make-constraint-node ((tc simple-guarded-temporal-constraint) (network temporal-plan-network))
  (make-node :|temporal-constraint|
             :children
             (list (make-node :|id| :value (id tc))
                   (make-node :|name| :value (name tc))
                   (make-guard-node (guard tc) network)
                   (make-node :|to-event| :value (id (to-event tc)))
                   (make-node :|from-event| :value (id (from-event tc)))
                   (make-duration-node tc))))

(defmethod make-constraint-node ((tc simple-guarded-contingent-temporal-constraint) network)
  (make-node :|simple-contingent-temporal-constraint|
             :children
             (list (make-node :|id| :value (id tc))
                   (make-node :|name| :value (name tc))
                   (make-guard-node (guard tc) network)
                   (make-node :|to-event| :value (id (to-event tc)))
                   (make-node :|from-event| :value (id (from-event tc)))
                   (make-duration-node tc))))

(defmethod make-constraint-node ((tc guarded-probabilistic-temporal-constraint) network)
  (make-node :|probabilistic-temporal-constraint|
             :children
             (list (make-node :|id| :value (id tc))
                   (make-node :|name| :value (name tc))
                   (make-guard-node (guard tc) network)
                   (make-node :|to-event| :value (id (to-event tc)))
                   (make-node :|from-event| :value (id (from-event tc)))
                   (make-node :|distribution-type| :value (symbol-name (dist-type tc)))
                   (make-node :|parameters| :children
                              (loop :for parameter :in (arguments-for-dist-name (dist-type tc))
                                 :collecting
                                 (make-node :|parameter|
                                            :value (getf (dist-parameters tc)
                                                         parameter)))))))

(defmethod make-constraint-node ((ep simple-guarded-episode) (network temporal-plan-network))
  (make-node :|episode|
             :children
             (list (make-node :|id| :value (id ep))
                   (make-node :|name| :value (name ep))
                   (make-guard-node (guard ep) network)
                   (make-node :|to-event| :value (id (to-event ep)))
                   (make-node :|from-event| :value (id (from-event ep)))
                   (make-duration-node ep)
                   (make-node :|dispatch| :value (dispatch ep))
                   (make-state-constraint-node (episode-state-constraint ep) network))))

(defmethod make-constraint-node ((ep simple-guarded-contingent-episode) network)
  (make-node :|episode|
             :children
             (list (make-node :|id| :value (id ep))
                   (make-node :|name| :value (name ep))
                   (make-guard-node (guard ep) network)
                   (make-node :|to-event| :value (id (to-event ep)))
                   (make-node :|from-event| :value (id (from-event ep)))
                   (make-duration-node ep)
                   (make-node :|dispatch| :value (dispatch ep))
                   (make-state-constraint-node (episode-state-constraint ep) network))))

(defmethod make-constraint-node ((ep macro-episode) network)
  (make-node :|episode|
             :children
             (list (make-node :|id| :value (id ep))
                   (make-node :|name| :value (name ep))
                   (make-guard-node (guard ep) network)
                   (make-node :|to-event| :value (id (to-event ep)))
                   (make-node :|from-event| :value (id (from-event ep)))
                   (make-duration-node ep)
                   (make-node :|dispatch| :value (dispatch ep))
                   (make-node :|macro-tpn-id| :value (macro-tpn-id ep))
                   (make-state-constraint-node (episode-state-constraint ep) network))))

(defmethod make-constraint-node ((ep guarded-probabilistic-episode) network)
  (make-node :|episode|
             :children
             (list (make-node :|id| :value (id ep))
                   (make-node :|name| :value (name ep))
                   (make-guard-node (guard ep) network)
                   (make-node :|to-event| :value (id (to-event ep)))
                   (make-node :|from-event| :value (id (from-event ep)))
                   (make-duration-node ep)
                   (make-node :|dispatch| :value (dispatch ep))
                   (make-state-constraint-node (episode-state-constraint ep) network))))

(defmethod make-duration-node ((c simple-temporal-constraint))
  (make-node :|duration|
             :children
             (list (make-node :|bounded-duration|
                              :children
                              (list (make-node :|lower-bound| :value (float-to-xml-string (lower-bound c)))
                                    (make-node :|upper-bound| :value (float-to-xml-string (upper-bound c))))))))

(defmethod make-duration-node ((c simple-contingent-temporal-constraint))
  (make-node :|duration|
             :children
             (list (make-node :|set-bounded-uncertain-duration|
                              :children
                              (list (make-node :|lower-bound| :value (float-to-xml-string (lower-bound c)))
                                    (make-node :|upper-bound| :value (float-to-xml-string (upper-bound c))))))))

(defmethod make-duration-node ((c probabilistic-temporal-constraint))
  (make-node :|duration|
             :children
             (list (make-node :|probabilistic-uncertain-duration|
                              :children
                              (list (make-node :|distribution-type| :value (symbol-name (dist-type c)))
                                    (make-node :|parameters| :children
                                               (loop :for parameter :in (tn:arguments-for-dist-name (tn:dist-type c))
                                                  :collecting
                                                  (make-node :|parameter|
                                                             :value (float-to-xml-string (getf (tn:dist-parameters c)
                                                                                               parameter))))))))))


(defmethod make-decision-variables-node ((network temporal-plan-network))
  (make-node :|decision-variables|
             :children
             (loop for dv being the hash-values of (tpn::decision-variable-by-id network)
                  collecting (make-decision-variable-node dv network))))


(defmethod make-decision-variable-node ((dv decision-variable) (network temporal-plan-network))
  (make-node :|decision-variable|
             :children
             (list (make-node :|id| :value (id dv))
                   (make-node :|name| :value (name dv))
                   (make-guard-node (guard dv) network)
                   (make-node :|type| :value (ecase (decision-variable-type dv)
                                               (:controllable "controllable")
                                               (:uncontrollable "uncontrollable")
                                               (:probabilistic "probabalistic")))
                   (make-node :|domain|
                              :children
                              (loop for dval in (decision-variable-domain dv)
                                 collecting (make-node :|domainval|
                                                       :children
                                                       (list (make-node :|value|
                                                                        :value
                                                                        (decision-variable-value-name dval))
                                                             (make-node :|utility|
                                                                        :value
                                                                        (float-to-xml-string (decision-variable-value-utility dval)))
                                                             (make-node :|probability|
                                                                        :value
                                                                        (float-to-xml-string (decision-variable-value-probability dval))))))))))



(defmethod make-state-variables-node ((network temporal-plan-network))
  (make-node :|state-variables|
             :children
             (loop for sv being the hash-values of (tpn::state-variable-by-id network)
                  collecting (make-state-variable-node sv network))))

(defmethod make-state-variable-node ((sv state-variable) (network temporal-plan-network))
  (make-node :|state-variable|
             :children
             (list (make-node :|id| :value (id sv))
                   (make-node :|name| :value (name sv))
                   (make-node :|domain|
                              :children
                              (list (make-state-variable-domain-node (state-variable-domain sv)))))))


(defgeneric make-state-variable-domain-node (domain)
  (:documentation "Write a domain to an s-XML node."))

(defmethod make-state-variable-domain-node ((fvd finite-variable-domain))
  (make-node :|finite-domain|
             :children
             (loop for v in (finite-variable-domain-values fvd)
                  collecting (make-node :|value| :value v))))

(defmethod make-state-variable-domain-node ((cvd continuous-variable-domain))
  (make-node :|continuous-domain|
             :children
             (list (make-node :|range|
                              :children
                              (list (make-node :|lower-bound| :value (float-to-xml-string (continuous-variable-domain-lowerbound cvd)))
                                    (make-node :|upper-bound| :value (float-to-xml-string (continuous-variable-domain-upperbound cvd))))))))


(defmethod make-chance-constraints-node ((network temporal-plan-network))
  (make-node :|chance-constraints|))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Writing boolean constraints: guards and state constraints
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defmethod make-guard-node ((g boolean-expression) (network temporal-plan-network))
  (make-node :|guard|
             :children
             (list (make-boolean-expression-node g network :|guard|))))

(defmethod make-state-constraint-node ((sc boolean-expression) (network temporal-plan-network))
  (make-node :|state-constraint|
             :children
             (list (make-node :|wff|
                              :children
                              (list (make-boolean-expression-node sc network :|wff|))))))

(defgeneric make-boolean-expression-node (be network filler-tag))

(defmethod make-boolean-expression-node ((bc boolean-constant) (network temporal-plan-network) filler-tag)
  (declare (ignore filler-tag))
  (make-node :|boolean-constant|
             :value (if (boolean-constant-value bc)
                        "true"
                        "false")))

(defmethod make-boolean-expression-node ((dve decision-variable-assignment) (network temporal-plan-network) filler-tag)
  (declare (ignore filler-tag))
  (make-node :|decision-variable-equals|
             :children
             (list (make-node :|variable|
                              :value
                              (id (decision-variable-assignment-variable dve)))
                   (make-node :|value|
                              :value
                              (decision-variable-assignment-value dve)))))

(defmethod make-boolean-expression-node ((conj boolean-conjunction) (network temporal-plan-network) filler-tag)
  (make-node :|and|
             :children
             (loop for conjunct in (boolean-conjunction-conjuncts conj)
                  collect (make-node filler-tag
                                     :children
                                     (list (make-boolean-expression-node conjunct network filler-tag))))))

(defmethod make-boolean-expression-node ((disj boolean-disjunction) (network temporal-plan-network) filler-tag)
  (make-node :|or|
             :children
             (loop for disjunct in (boolean-disjunction-disjuncts disj)
                  collect (make-node filler-tag
                                     :children
                                     (list (make-boolean-expression-node disjunct network filler-tag))))))

(defmethod make-boolean-expression-node ((neg boolean-negation) (network temporal-plan-network) filler-tag)
  (make-node :|not|
             :children
             (list (make-node filler-tag
                              :children
                              (list (make-boolean-expression-node (boolean-negation-expression neg) network filler-tag))))))


(defmethod make-boolean-expression-timepoint-nodes ((tp boolean-expression-timepoint)
                                                    (network temporal-plan-network)
                                                    filler-tag)
  (list
   (make-node :|timepoint| :value (string-downcase (symbol-name (boolean-expression-timepoint-timepoint tp))))
   (make-node :|offset| :value (float-to-xml-string (boolean-expression-timepoint-offset tp)))))

(defmethod make-boolean-expression-when-node ((when-at boolean-expression-when-at)
                                              (network temporal-plan-network)
                                              filler-tag)
  (make-node :|at|
             :children (list (make-node :|at|
                                        :children (make-boolean-expression-timepoint-nodes (boolean-expression-when-at-time when-at) network filler-tag)))))

(defmethod make-boolean-expression-when-node ((when-b boolean-expression-when-between)
                                              (network temporal-plan-network)
                                              filler-tag)
  (make-node :|between|
             :children (list (make-node :|from|
                                        :children (make-boolean-expression-timepoint-nodes (boolean-expression-when-between-from when-b) network filler-tag))
                             (make-node :|to|
                                        :children (make-boolean-expression-timepoint-nodes (boolean-expression-when-between-to when-b) network filler-tag)))))

(defmethod make-boolean-expression-node ((cbe condition-boolean-expression) (network temporal-plan-network) filler-tag)
  (let (child-tags)
    (dolist (val (reverse (condition-boolean-expression-values cbe)))
      (push (make-node :|value|
                       :children
                       (list (make-condition-value-node val))) child-tags))
    (push (make-node :|condition| :value (condition-boolean-expression-condition cbe)) child-tags)

    (push (make-node :|when| :children (list (make-boolean-expression-when-node
                                              (condition-boolean-expression-when cbe)
                                              network
                                              filler-tag)))
          child-tags)
    (make-node (ecase filler-tag ;; The tag name for this condition type boolean expression depends on if we
                       ;; were called from (make-guard-node ...) or (make-state-constraint-node ...)
                       (:|wff| :|boolean-expression|)
                       (:|guard| :|state-variable-guard|))
                     :children child-tags))
  )

(defgeneric make-condition-value-node (obj))

(defmethod make-condition-value-node ((c state-variable-constant))
  (make-node :|constant| :value (state-variable-constant-value c)))

(defmethod make-condition-value-node ((sv@e state-variable-at-event))
  (make-node :|state-variable-at|
             :children
             (list (make-node :|variable| :value (id (state-variable-at-event-state-variable sv@e)))
                   (make-node :|event| :value (id (state-variable-at-event-event sv@e))))))

(defmethod make-condition-value-node ((sv state-variable))
  (make-node :|state-variable| :value (id sv)))


(defmethod float-to-xml-string (v)
  "Convert a float to an XML-friendly string."
  (cond
    ((equalp v float-features:double-float-negative-infinity) "INF")
    ((equalp v float-features:double-float-negative-infinity) "-INF")
    ((eql v :infinity) "INF")
    ((eql v :-infinity) "-INF")
    (T
     (format nil "~f" (coerce v 'single-float)))))


;;;;;;;;;;;;;;;
(eval-when (:load-toplevel :execute)
  (s-xml:register-namespace "http://mers.csail.mit.edu/tpn" "" :keyword))
