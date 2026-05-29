(uiop:define-package #:opsat-v3/constraint-system/simple-propagation-impl
    (:use #:cl
          #:opsat-v3/log
          #:opsat-v3/doc
          #:opsat-v3/conditions
          #:opsat-v3/constraint-system/defs
          #:opsat-v3/state-space/defs
          #:opsat-v3/state-space/vars/all
          #:opsat-v3/propagation/props/defs
          #:opsat-v3/odo/defs
          #:opsat-v3/odo/problem-spec
          #:alexandria
          #:anaphora)
  (:import-from #:odo))

(in-package #:opsat-v3/constraint-system/simple-propagation-impl)

(defsection @opsat-v3-dev/constraint-system/simple-propagation-impl
    (:title "Simple propagation")
  (copying-simple-cs/generation function)
  (copying-simple-cs/itc-index function)
  (copying-simple-cs/propagators function)
  (copy-constraint-system function)
  (copying-simple-constraint-system class)
  (init-copying-simple-constraint-system function)
  (schedule! function))

;; A copying simple propagator.

(defstruct (copying-simple-constraint-system (:conc-name copying-simple-cs/)
                                             (:copier nil))
  "A structure describing a simple rules based system for propagating
constraints."
  ;; The generation of this constraint system. It is incremented every time the
  ;; constraint system is copied and used to lazily copy the remaining data
  ;; structures as needed.
  (generation
   0
   :type fixnum)
  ;; A vector of propagator objects
  (propagators
   nil
   :type vector)
  variable-subscriptions
  (propagator-subscriptions
   nil
   :type vector)
  ;; A list of propagators that are currently scheduled
  (scheduled-propagators
   nil
   :type list)
  ;; The tail of the scheduled propagators list (for efficient insertion at the
  ;; end of the list for a FIFO queue)
  (scheduled-propagators-tail
   nil
   :type list)
  ;; The index of the currently running propagator (or -1 if no propagators
  ;; currently running).
  (active-index
   -1
   :type (integer -1))
  ;; A boolean to record if the currently running propagator tried to schedule
  ;; itself again.
  (active-tried-to-schedule-p
   nil
   :type boolean)
  ;; An easy way to look up which propagators are currently scheduled in O(1)
  ;; time. The key is the propagator object itself.
  (scheduled-propagators-set
   (make-hash-table :test #'eq
                    :rehash-size 2.0)
   :type hash-table)
  ;; Index of the itc propagator within propagators, (or -1 if none)
  (itc-index
   -1
   :type (integer -1)))

(defun init-copying-simple-constraint-system (state-space
                                              &key hint-number-of-propagators)
  (let ((var-subs (make-array (state-space/number-of-variables state-space)
                              :adjustable t
                              :fill-pointer t)))
    ;; Populate the vector of variable subscriptions
    (loop
       :for var-idx :below (state-space/number-of-variables state-space)
       :do
         (setf (aref var-subs var-idx)
               (list* 0 (mapcar #'list (var-propagation-conditions (state-space/get-variable state-space
                                                                                             var-idx))))))

    (aprog1 (make-copying-simple-constraint-system
             :generation 0
             :variable-subscriptions var-subs
             :propagator-subscriptions (make-array (or hint-number-of-propagators
                                                       10)
                                                   :fill-pointer 0
                                                   :adjustable t
                                                   :initial-element nil)
             :propagators (make-array (or hint-number-of-propagators
                                          10)
                                      :fill-pointer 0
                                      :adjustable t))
      (loop :with listener := (lambda (var event)
                                (constraint-system-listener it var event))
         :for var-idx :below (state-space/number-of-variables state-space)
         :for var := (state-space/get-variable state-space var-idx)
         :do (register-listener var listener)))))

(defun subscriptions-for-condition (cs index condition)
  (let ((subs (aref (copying-simple-cs/variable-subscriptions cs) index)))
    (assoc-value (rest subs) condition)))

(defun schedule! (cs prop-index)
  (if (= prop-index (copying-simple-cs/active-index cs))
      (setf (copying-simple-cs/active-tried-to-schedule-p cs) t)
      ;; Check the propagator is not already scheduled. If it is, just ignore
      ;; it.
      (let ((prop (aref (copying-simple-cs/propagators cs) prop-index)))
        (unless (gethash prop (copying-simple-cs/scheduled-propagators-set cs))
          (if (copying-simple-cs/scheduled-propagators cs)
              ;; We have some propagators already scheduled, so append
              ;; this propagator to the tail.
              (let ((new-cell (cons prop nil)))
                (setf (cdr (copying-simple-cs/scheduled-propagators-tail cs)) new-cell
                      (copying-simple-cs/scheduled-propagators-tail cs) new-cell))
              ;; Nothing scheduled yet, so need to populate the tail as well.
              (progn
                (push prop (copying-simple-cs/scheduled-propagators cs))
                (setf (copying-simple-cs/scheduled-propagators-tail cs)
                      (copying-simple-cs/scheduled-propagators cs))))
          (setf (gethash prop (copying-simple-cs/scheduled-propagators-set cs)) t)))))

(defun constraint-system-listener (cs var event)
  ;; Signal a domain wipeout if the variable reports one.
  (when (eql event :fail)
    ;;(break "wiped out on var")
    (error 'domain-wipeout))
  (let ((active-conditions (var-active-propagation-conditions var event)))
    (dolist (condition active-conditions)
      (dolist (propagator-index (subscriptions-for-condition cs (var-base/index var) condition))
        (schedule! cs propagator-index)))))

(defun subscriptions-generation (subs)
  (first subs))

(defun add-subscription-for-condition (cs index condition sub)
  (let ((subs (aref (copying-simple-cs/variable-subscriptions cs) index)))
    (when (/= (subscriptions-generation subs) (copying-simple-cs/generation cs))
      (setf subs (list* (copying-simple-cs/generation cs) (copy-alist (rest subs))))
      (setf (aref (copying-simple-cs/variable-subscriptions cs) index) subs))
    (push sub (assoc-value (rest subs) condition))))

(defun remove-subscription-for-condition (cs index condition sub)
  (let ((subs (aref (copying-simple-cs/variable-subscriptions cs) index)))
    (when (/= (subscriptions-generation subs) (copying-simple-cs/generation cs))
      (setf subs (list* (copying-simple-cs/generation cs) (copy-alist (rest subs))))
      (setf (aref (copying-simple-cs/variable-subscriptions cs) index) subs))
    (removef (assoc-value (rest subs) condition) sub :test #'=)))

(defun %unsubscribe! (cs variable-index propagator condition &optional ignore-prop-sub)
  ;; get the list of subscriptions for this variable and condition.
  (remove-subscription-for-condition cs variable-index condition (prop-base/index propagator))
  (unless ignore-prop-sub
    (removef (aref (copying-simple-cs/propagator-subscriptions cs) (prop-base/index propagator))
             (cons variable-index condition)
             :test #'equal)))

(defmethod cs/propagate! ((cs copying-simple-constraint-system) state-space)
  (let ((*active-constraint-system* cs)
        (*active-state-space* state-space))
    ;;(break "check wipeout prop")
    (if (state-space/wipeout-p state-space)
        nil
        (handler-case
            (progn
              (loop :for propagator := (pop (copying-simple-cs/scheduled-propagators cs))
                 :while propagator
                 :do
                 (setf (copying-simple-cs/active-index cs) (prop-base/index propagator)
                       (copying-simple-cs/active-tried-to-schedule-p cs) nil)
                 (remhash propagator (copying-simple-cs/scheduled-propagators-set cs))
                 (ecase (run-propagator! propagator cs state-space)
                   (:fixed-point)
                   (:replaced)
                   (:subsumed
                    ;; Remove all subscriptions.
                    (dolist (sub-spec (aref (copying-simple-cs/propagator-subscriptions cs) (prop-base/index propagator)))
                      (destructuring-bind (var-index . condition)
                          sub-spec
                        (%unsubscribe! cs var-index propagator condition t)))
                    (setf (aref (copying-simple-cs/propagator-subscriptions cs) (prop-base/index propagator)) nil
                          (aref (copying-simple-cs/propagators cs) (prop-base/index propagator)) nil))
                   ((nil)
                    (when (copying-simple-cs/active-tried-to-schedule-p cs)
                      (setf (copying-simple-cs/active-index cs) -1)
                      (schedule! cs (prop-base/index propagator)))))
                 (setf (copying-simple-cs/active-index cs) -1))
              ;;(break "left loop")
              t)
          (domain-wipeout ()
            ;;(break "domain wiped out")
            (setf (copying-simple-cs/active-index cs) -1)
            nil)
          (propagation-failure (f)
            (log-debug "Propagator ~S signaled failure.~%Prop description: ~A"
                       (copying-simple-cs/active-index cs)
                       (propagator-description
                        (aref (copying-simple-cs/propagators cs) (copying-simple-cs/active-index cs))))
            (setf (copying-simple-cs/active-index cs) -1)
            ;;(break "propagation failure")
            (when (propagation-failure/conflict f)
              ;;(break "found conflict")
              (add-conflict-to-problem cs state-space (propagation-failure/conflict f)))
            nil)))))

(defun add-conflict-to-problem (cs ss conflict)
  (declare (ignore cs))
  (assert (and (listp conflict)
               (eql 'and (first conflict))
               (every (compose (curry #'eql '=) #'first) (rest conflict))))
  (let ((assignments (mapcar (lambda (x)
                               (cons (second x) (third x)))
                             (rest conflict))))
    (assert (every (lambda (x)
                     (odo:boolean-domain-p (car x) t))
                   assignments))
    (let* ((positive-in-conflict (mapcar (compose #'odo:name #'car)
                                         (remove-if-not #'identity assignments :key #'cdr)))
           (negative-in-conflict (mapcar (compose #'odo:name #'car)
                                         (remove-if #'identity assignments :key #'cdr)))
           (csp (problem-spec/canonical-orig-csp (state-space/problem-spec ss)))
           (positive-in-conflict-csp-vars (mapcar (curry #'odo:state-space-get csp) positive-in-conflict))
           (negative-in-conflict-csp-vars (mapcar (curry #'odo:state-space-get csp) negative-in-conflict)))
      (odo:add-constraint!
       csp
       (odo:make-constraint (apply #'odo:or (append positive-in-conflict-csp-vars
                                                    (mapcar (lambda (x)
                                                              (odo:not x))
                                                            negative-in-conflict-csp-vars))))))))

(defmethod ensure-subscription! ((cs copying-simple-constraint-system) variable propagator condition)
  (unless (member (prop-base/index propagator)
                  (assoc-value (rest (aref (copying-simple-cs/variable-subscriptions cs)
                                           (var-base/index variable)))
                               condition)
                  :test #'=)
    (subscribe! cs variable propagator condition)))

(defmethod subscribe! ((cs copying-simple-constraint-system) variable propagator condition)
  ;; Add the propagator to the list of subscriptions for this variable.
  (add-subscription-for-condition cs (var-base/index variable) condition (prop-base/index propagator))
  (if (eql condition :value)
      (when (odo:assigned-p variable)
        (schedule! cs (prop-base/index propagator)))
      (schedule! cs (prop-base/index propagator)))
  ;; Add the variable to the list of variables this subscribes to.
  (push (cons (var-base/index variable) condition)
        (aref (copying-simple-cs/propagator-subscriptions cs) (prop-base/index propagator)))
  cs)

(defmethod post-propagator! ((cs copying-simple-constraint-system) state-space propagator)
  (let ((index (vector-push-extend propagator (copying-simple-cs/propagators cs))))
    ;; Make sure the subscription vector stays the same length.
    (vector-push-extend nil (copying-simple-cs/propagator-subscriptions cs))
    (setf (prop-base/index propagator) index)
    (propagator/subscribe! propagator cs state-space))
  cs)

(defun register-with-var (cs v)
  (register-listener v (lambda (var event)
                         (constraint-system-listener cs var event)))
  (values))

(defmethod constraint-system/add-new-variable! ((cs copying-simple-constraint-system) var)
  (register-with-var cs var)
  (vector-push-extend (list* (copying-simple-cs/generation cs) (mapcar #'list (var-propagation-conditions var)))
                      (copying-simple-cs/variable-subscriptions cs)))

(defun copy-subs (sub-vec)
  (let ((output (make-array (length sub-vec) :adjustable t :fill-pointer t)))
    (map-into output
              #'identity
              sub-vec)))

(defun copy-constraint-system (cs state-space)
  (let* ((propagators (map-into
                       (make-array (length (copying-simple-cs/propagators cs))
                                   :adjustable t
                                   :fill-pointer t)
                       #'identity
                       (copying-simple-cs/propagators cs)))
         (subs (copy-subs (copying-simple-cs/variable-subscriptions cs)))
         (propagator-subscriptions (map-into
                                    (make-array (length (copying-simple-cs/propagator-subscriptions cs))
                                                :adjustable t
                                                :fill-pointer t)
                                    #'identity
                                    (copying-simple-cs/propagator-subscriptions cs))))
    (aprog1 (make-copying-simple-constraint-system
             :propagators propagators
             :propagator-subscriptions propagator-subscriptions
             :variable-subscriptions subs
             :generation (1+ (copying-simple-cs/generation cs))
             :itc-index (copying-simple-cs/itc-index cs))
      (loop :with listener := (lambda (var event)
                                (constraint-system-listener it var event))
         :for var-idx :below (state-space/number-of-variables state-space)
         :do (register-listener (state-space/get-variable state-space var-idx) listener)))))

(defmethod constraint-system/replace-propagator! ((cs copying-simple-constraint-system)
                                                  state-space old-prop new-prop)
  (setf (copying-simple-cs/active-index cs) -1)
  (let ((index (prop-base/index old-prop)))
    ;; Remove all subscriptions.
    (dolist (sub-spec (aref (copying-simple-cs/propagator-subscriptions cs) (prop-base/index old-prop)))
      (destructuring-bind (var-index . condition)
          sub-spec
        (%unsubscribe! cs var-index old-prop condition t)))
    (setf (aref (copying-simple-cs/propagators cs) index) new-prop
          ;; Wipe out the old subscriptions
          (aref (copying-simple-cs/propagator-subscriptions cs) index) nil)
    (when new-prop
      (setf (prop-base/index new-prop) index)
      (propagator/subscribe! new-prop cs state-space)))
  :replaced)

(defmethod constraint-system/update-propagator-pointer! ((cs copying-simple-constraint-system)
                                                         index new-prop)
  (setf (aref (copying-simple-cs/propagators cs) index) new-prop))

(defmethod constraint-system/propagator-list ((cs copying-simple-constraint-system))
  (loop :for p :across (copying-simple-cs/propagators cs)
     :when p
     :collect p))
