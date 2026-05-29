(uiop:define-package #:opsat-v3/propagation/props/cs/itc
    (:use #:cl
          #:opsat-v3/constraint-system/simple-propagation-impl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:opsat-v3/state-space/defs
          #:opsat-v3/odo/problem-spec
          #:alexandria
          #:anaphora
          #:iterate)
  (:import-from #:itc)
  (:import-from #:odo)
  (:shadow #:copy-state-space)
  (:shadow #:median))

(in-package #:opsat-v3/propagation/props/cs/itc)

(defsection @opsat-v3-dev/propagation/props/cs/itc (:title "ITC propagation")
  (make-itc-propagator function)
  (add-constraint-to-itc! function))

(define-propagator cs-itc
  (itc nil :type :variable-or-constant)
  (all-events nil :type :variable-vector)
  (current-bounds nil :type :variable-or-constant)
  (all-guards nil :type :variable-vector)
  (current-guards nil :type :variable-or-constant)
  (all-slacks nil :type :variable-vector)
  (current-slacks nil :type :variable-or-constant)
  (slack-edge-map nil :type :variable-or-constant))

(defun negative-infinity-p (bound)
  (or (eql bound odo:+-infinity+)
      (= bound most-negative-double-float)
      (= bound most-negative-fixnum)
      (= bound most-negative-single-float)))

(defun positive-infinity-p (bound)
  (or (eql bound odo:+infinity+)
      (= bound most-positive-double-float)
      (= bound most-positive-fixnum)
      (= bound most-positive-single-float)))

(defun add-constraint-to-itc! (itc cs ss c)
  (with-propagation-lexical-env (itc cs-itc cs ss)
    (flet ((ensure-event (var)
             (let ((name (odo:name var))
                   (idx (var-base/index var)))
               (ensure-subscription! cs var itc :bound)
               (unless (gethash idx -current-bounds-)
                 ;; First time the variable has been seen. Record it in ITC.
                 (cs:new-variable -itc- :name idx :type :event :source name)
                 (let* ((lb (odo:min-val var))
                        (ub (odo:max-val var)))
                   (unless (and (eql lb odo:+-infinity+)
                                (eql ub odo:+infinity+))
                     (cs:insert-new-constraint -itc-
                                               :source `(bounds ,name)
                                               :start '%start
                                               :end idx
                                               :lb (if (negative-infinity-p lb)
                                                       :-infinity
                                                       lb)
                                               :ub (if (positive-infinity-p ub)
                                                       :infinity
                                                       ub))))
                 (setf (gethash idx -current-bounds-) t)
                 (xvector-push-extend var -all-events-))))
           (ensure-guard (var)
             (let ((name (odo:name var)))
               (multiple-value-bind (val exists-p) (gethash (var-base/index var) -current-guards-)
                 (declare (ignore val))
                 (ensure-subscription! cs var itc :value)
                 (unless exists-p
                   (setf (gethash (var-base/index var) -current-guards-) 'unassigned)
                   (xvector-push-extend var -all-guards-)
                   (cs:new-variable -itc-
                                    :name name
                                    :type :conditional
                                    :domain (list t nil)
                                    :source (var-base/index var)))))))
      ;; First, figure out if this is an implication or not.
      (let ((expr (odo:expression c)))
        (if (eql 'odo:-> (odo:operator expr))
            (let* ((var (odo:argument-value expr 'odo:left))
                   (var-name (odo:name var))
                   (stc-expr (odo:argument-value expr 'odo:right))
                   (from-event (odo:argument-value stc-expr 'odo:from))
                   (to-event (odo:argument-value stc-expr 'odo:to))
                   (lower-bound (or (odo:argument-value stc-expr 'odo:lower-bound)
                                    odo:+-infinity+))
                   (upper-bound (or (odo:argument-value stc-expr 'odo:upper-bound)
                                    odo:+infinity+)))
              (ensure-guard var)
              (ensure-event from-event)
              (ensure-event to-event)
              ;; Add the constraint to ITC
              (cs:insert-new-constraint -itc-
                                        :source (list
                                                 (odo:name c)
                                                 (odo:name from-event)
                                                 :->
                                                 (odo:name to-event))
                                        :start (var-base/index from-event)
                                        :end (var-base/index to-event)
                                        :lb (if (negative-infinity-p lower-bound)
                                                :-infinity
                                                lower-bound)
                                        :ub (if (positive-infinity-p upper-bound)
                                                :infinity
                                                upper-bound)
                                        :guard `((= ,var-name t))))

            (let* ((stc-expr expr)
                   (from-event (odo:argument-value stc-expr 'odo:from))
                   (to-event (odo:argument-value stc-expr 'odo:to))
                   (lower-bound (or (odo:argument-value stc-expr 'odo:lower-bound)
                                    odo:+-infinity+))
                   (upper-bound (or (odo:argument-value stc-expr 'odo:upper-bound)
                                    odo:+infinity+)))
              (ensure-event from-event)
              (ensure-event to-event)
              (cs:insert-new-constraint -itc-
                                        :source (list
                                                 (odo:name c)
                                                 (odo:name from-event)
                                                 :->
                                                 (odo:name to-event))
                                        :start (var-base/index from-event)
                                        :end (var-base/index to-event)
                                        :lb (if (negative-infinity-p lower-bound)
                                                :-infinity
                                                lower-bound)
                                        :ub (if (positive-infinity-p upper-bound)
                                                :infinity
                                                upper-bound)))))
      (schedule! cs (prop-base/index itc)))))

(defun make-itc-propagator (constraints)
  (let* ((itc (make-instance 'itc:itc-stn
                             :start-name '%start))
         (bounds (make-hash-table :test #'eql))
         (all-vars nil)
         (stcs (remove-if-not (lambda (c)
                                (let ((expr (odo:expression c)))
                                  (and (odo:application-expression-p expr)
                                       (eql 'odo:simple-temporal (odo:operator expr)))))
                              constraints))
         (soft-stcs (remove-if-not (lambda (c)
                                     (let ((expr (odo:expression c)))
                                       (and (odo:application-expression-p expr)
                                            (eql 'odo:soft-simple-temporal (odo:operator expr)))))
                                   constraints))
         (reifs (set-difference
                 (set-difference constraints stcs)
                 soft-stcs))
         (all-guards nil)
         (current-guards (make-hash-table :test #'eql))
         (all-slacks nil)
         (current-slacks (make-hash-table :test #'eql))
         (slack-edge-map (make-hash-table :test #'eql)))
    (flet ((ensure-event (var)
             (let ((name (odo:name var))
                   (idx (var-base/index var)))
               (unless (gethash idx bounds)
                 ;; First time this variable has been seen. Record it in ITC.
                 (cs:new-variable itc
                                  :name idx
                                  :type :event
                                  :source name)
                 ;; If it is the start event, add 0,0 link to %start.
                 (when (odo:annotation var :opsat/itc-start-event-p)
                   (cs:insert-new-constraint itc
                                             :source `(start-link ,name)
                                             :name `(start-link ,name)
                                             :start '%start
                                             :end idx
                                             :lb 0
                                             :ub 0))
                 (setf (gethash idx bounds) t)
                 (let* ((lb (odo:min-val var))
                        (ub (odo:max-val var)))
                   (unless (and (eql lb odo:+-infinity+)
                                (eql ub odo:+infinity+))
                     (cs:insert-new-constraint itc
                                               :source `(bounds ,name)
                                               :start '%start
                                               :end idx
                                               :lb (if (negative-infinity-p lb)
                                                       :-infinity
                                                       lb)
                                               :ub (if (positive-infinity-p ub)
                                                       :infinity
                                                       ub))))
                 (push var all-vars))))
           (ensure-guard (var)
             (let ((name (odo:name var)))
               (unless (member var all-guards)
                 (push var all-guards)
                 (setf (gethash (var-base/index var) current-guards) 'unassigned)
                 (cs:new-variable itc
                                  :name name
                                  :type :conditional
                                  :domain (list t nil)
                                  :source (var-base/index var)))))
           (numerical-max-val (var)
             (multiple-value-bind (val closed)
                 (odo:max-val var)
               (when (and (not (eql odo:+infinity+ val))
                          (not closed))
                 (setf val (- val 0.000001d0)))
               val)))
      (dolist (stc stcs)
        (let* ((expr (odo:expression stc))
               (from-event (odo:argument-value expr 'odo:from))
               (to-event (odo:argument-value expr 'odo:to))
               (lower-bound (or (odo:argument-value expr 'odo:lower-bound)
                                odo:+-infinity+))
               (upper-bound (or (odo:argument-value expr 'odo:upper-bound)
                                odo:+infinity+)))
          (ensure-event from-event)
          (ensure-event to-event)
          ;; Add this constraint to ITC.
          (cs:insert-new-constraint itc
                                    :source (list
                                             (odo:name stc)
                                             (odo:name from-event)
                                             :->
                                             (odo:name to-event))
                                    :start (var-base/index from-event)
                                    :end (var-base/index to-event)
                                    :lb (if (negative-infinity-p lower-bound)
                                            :-infinity
                                            lower-bound)
                                    :ub (if (positive-infinity-p upper-bound)
                                            :infinity
                                            upper-bound))))
      (dolist (stc soft-stcs)
        (let* ((expr (odo:expression stc))
               (from-event (odo:argument-value expr 'odo:from))
               (to-event (odo:argument-value expr 'odo:to))
               (lower-bound (or (odo:argument-value expr 'odo:lower-bound)
                                odo:+-infinity+))
               (upper-bound (or (odo:argument-value expr 'odo:upper-bound)
                                odo:+infinity+))
               (lb-slack (odo:argument-value expr 'odo:lower-bound-slack))
               (ub-slack (odo:argument-value expr 'odo:upper-bound-slack)))
          (ensure-event from-event)
          (ensure-event to-event)
          (let ((lb-slack-val 0)
                (ub-slack-val 0)
                soft-bound)
            (when (and (not (eql odo:+-infinity+ lower-bound))
                       lb-slack)
              (push lb-slack all-slacks)
              (setf (gethash (var-base/index lb-slack) slack-edge-map)
                    (list (cons from-event to-event) (cons lower-bound :lb)))
              (setf lb-slack-val (numerical-max-val lb-slack)))
            (when (and (not (eql odo:+infinity+ upper-bound))
                       ub-slack)
              (push ub-slack all-slacks)
              (setf (gethash (var-base/index ub-slack) slack-edge-map)
                    (list (cons from-event to-event) (cons upper-bound :ub)))
              (setf ub-slack-val (numerical-max-val ub-slack)))
            (setf soft-bound (cs:new-constraint itc
                                                :source (list
                                                         (odo:name stc)
                                                         (odo:name from-event)
                                                         :soft->
                                                         (odo:name to-event))
                                                :start (var-base/index from-event)
                                                :end (var-base/index to-event)
                                                :lb (if (negative-infinity-p lower-bound)
                                                        :-infinity
                                                        (- lower-bound lb-slack-val))
                                                :ub (if (positive-infinity-p upper-bound)
                                                        :infinity
                                                        (+ upper-bound ub-slack-val))))
            (cs:insert-constraint itc soft-bound)
            (when (and (not (eql odo:+-infinity+ lower-bound))
                       lb-slack)
              (setf (gethash (var-base/index lb-slack) current-slacks)
                    (cons (cons lb-slack-val :lb) (cons soft-bound (remove nil (list lb-slack ub-slack))))))
            (when (and (not (eql odo:+infinity+ upper-bound))
                       ub-slack)
              (setf (gethash (var-base/index ub-slack) current-slacks)
                    (cons (cons ub-slack-val :ub) (cons soft-bound (remove nil (list lb-slack ub-slack)))))))))
      (dolist (r reifs)
        ;; Currently reifs are guaranteed to be of the form b -> stc because we'll
        ;; error out before getting here if that's not the case. But still, assert
        ;; it just in case that gets fixed earlier but not here.
        (assert (and (eql 'odo:-> (odo:operator (odo:expression r)))
                     (or (eql 'odo:simple-temporal
                              (odo:operator
                               (odo:argument-value (odo:expression r)
                                                               'odo:right)))
                         (eql 'odo:soft-simple-temporal
                              (odo:operator
                               (odo:argument-value (odo:expression r)
                                                               'odo:right))))
                     (odo:boolean-domain-p (odo:argument-value (odo:expression r)
                                                                           'odo:left)
                                           t)))
        (let* ((var (odo:argument-value (odo:expression r)
                                                    'odo:left))
               (var-name (odo:name var))
               (stc-expr (odo:argument-value (odo:expression r)
                                                         'odo:right))
               (from-event (odo:argument-value stc-expr 'odo:from))
               (to-event (odo:argument-value stc-expr 'odo:to))
               (lower-bound (or (odo:argument-value stc-expr 'odo:lower-bound)
                                odo:+-infinity+))
               (upper-bound (or (odo:argument-value stc-expr 'odo:upper-bound)
                                odo:+infinity+)))
          (ensure-guard var)
          (ensure-event from-event)
          (ensure-event to-event)
          (if (eql 'odo:soft-simple-temporal (odo:operator stc-expr))
              (let ((lb-slack (odo:argument-value stc-expr 'odo:lower-bound-slack))
                    (ub-slack (odo:argument-value stc-expr 'odo:upper-bound-slack))
                    (lb-slack-val 0)
                    (ub-slack-val 0)
                    soft-bound)
                (when (and (not (eql odo:+-infinity+ lower-bound))
                           lb-slack)
                  (push lb-slack all-slacks)
                  (setf (gethash (var-base/index lb-slack) slack-edge-map)
                        (list (cons from-event to-event) (cons lower-bound :lb) var))
                  (setf lb-slack-val (numerical-max-val lb-slack)))
                (when (and (not (eql odo:+infinity+ upper-bound))
                           ub-slack)
                  (push ub-slack all-slacks)
                  (setf (gethash (var-base/index ub-slack) slack-edge-map)
                        (list (cons from-event to-event) (cons upper-bound :ub) var))
                  (setf ub-slack-val (numerical-max-val ub-slack)))
                (setf soft-bound (cs:new-constraint itc
                                                    :source (list
                                                             (odo:name r)
                                                             (odo:name from-event)
                                                             :->
                                                             (odo:name to-event))
                                                    :start (var-base/index from-event)
                                                    :end (var-base/index to-event)
                                                    :lb (if (negative-infinity-p lower-bound)
                                                            :-infinity
                                                            (- lower-bound lb-slack-val))
                                                    :ub (if (positive-infinity-p upper-bound)
                                                            :infinity
                                                            (+ upper-bound ub-slack-val))
                                                    :guard `((= ,var-name t))))
                (cs:insert-constraint itc soft-bound)
                (when (and (not (eql odo:+-infinity+ lower-bound))
                           lb-slack)
                  (setf (gethash (var-base/index lb-slack) current-slacks)
                        (cons (cons lb-slack-val :lb) (cons soft-bound (remove nil (list lb-slack ub-slack))))))
                (when (and (not (eql odo:+infinity+ upper-bound))
                           ub-slack)
                  (setf (gethash (var-base/index ub-slack) current-slacks)
                        (cons (cons ub-slack-val :ub) (cons soft-bound (remove nil (list lb-slack ub-slack)))))))
              (cs:insert-new-constraint itc
                                        :source (list
                                                 (odo:name r)
                                                 (odo:name from-event)
                                                 :->
                                                 (odo:name to-event))
                                        :start (var-base/index from-event)
                                        :end (var-base/index to-event)
                                        :lb (if (negative-infinity-p lower-bound)
                                                :-infinity
                                                lower-bound)
                                        :ub (if (positive-infinity-p upper-bound)
                                                :infinity
                                                upper-bound)
                                        :guard `((= ,var-name t)))))))
    (cs:initialize! itc)
    (make-cs-itc :itc itc
                 :all-events (coerce all-vars 'vector)
                 :current-bounds bounds
                 :all-guards (coerce all-guards 'vector)
                 :current-guards current-guards
                 :all-slacks all-slacks
                 :current-slacks current-slacks
                 :slack-edge-map slack-edge-map)))

(define-propagator-subscriber ((p cs-itc))
  (iter (for var :in-opsat-v3-xvector -all-events-)
        (subscribe! -constraint-system- var p :bound))
  (iter (for var :in-opsat-v3-xvector -all-guards-)
        (subscribe! -constraint-system- var p :value))
  (iter (for var :in-opsat-v3-xvector -all-slacks-)
        (subscribe! -constraint-system- var p :bound)))

(define-propagation-method (cs-itc) ()
  (iter (for var :in-opsat-v3-xvector -all-guards-)
        (for old-state = (gethash (var-base/index var) -current-guards- 'unassigned))
        (for current-state = (if (odo:assigned-p var)
                                 (odo:assigned-value var)
                                 'unassigned))
        (unless (eq old-state current-state)
          (let ((guard-name (odo:name var)))
            (ecase old-state
              (unassigned)
              ((t nil)
               (cs:unassign! -itc- guard-name old-state)))
            (ecase current-state
              (unassigned
               (setf (gethash (var-base/index var) -current-guards-) 'unassigned))
              ((t nil)
               (cs:assign! -itc- guard-name current-state)
               (setf (gethash (var-base/index var) -current-guards-) current-state))))))
  (cs:initialize! -itc-)
  (multiple-value-bind (consistent-p conflict)
      (cs:consistent? -itc- :initialize? nil
                            :return-conflict? t
                            :return-original-conflict? t)
    (unless consistent-p
      (if conflict
          (let* ((externalized-conflict-1
                   (mapcar (lambda (x)
                             (if (and (listp x)
                                      (eql '= (first x))
                                      (eql cs:+true+ (third x)))
                                 (list '=
                                       (state-space/get-variable -state-space-
                                                                 (cs:cs-variable-source
                                                                  (cs:cs-assignment-variable (second x))))
                                       (cs:cs-assignment-value (second x)))
                                 (let* ((spec (state-space/problem-spec -state-space-))
                                        (orig-csp (problem-spec/orig-csp spec))
                                        (canonical-csp (problem-spec/canonical-orig-csp spec))
                                        (name (first (cs:constraint-source x)))
                                        (constraint))
                                   (unless (eql name 'bounds)
                                     (setf constraint (odo:get-constraint canonical-csp
                                                                          name))
                                     (awhen (odo:annotation constraint :opsat-v3/original-constraint-name)
                                       (setf constraint (odo:get-constraint orig-csp it))))
                                   constraint)))
                           conflict))
                 (externalized-conflict (remove nil externalized-conflict-1))
                 (internal-conflict (remove-if-not #'listp externalized-conflict)))
            (fail (list* 'and internal-conflict) externalized-conflict))
          (fail))))
  ;; Now, read out all the slack variable bounds.
  (when -all-guards-
    (itc:apsp-floyd-warshall! -itc-)
    (let ((int-to-var-hash (cs:cs-ss-variable-ht (cs:cs-state-space -itc-))))
      (iter (for slack :in-opsat-v3-xvector -all-slacks-)
            (for slack-edge = (gethash (var-base/index slack) -slack-edge-map-))
            (for events = (first slack-edge))
            (for bounds = (second slack-edge))
            (for guard = (third slack-edge))
            (when (or (null guard)
                      (gethash (var-base/index guard) -current-guards-))
              (let* ((from-itc-event (gethash (var-base/index (car events)) int-to-var-hash))
                     (to-itc-event (gethash (var-base/index (cdr events)) int-to-var-hash)))
                (if (eql (cdr bounds) :lb)
                    (assert! slack :>= (- (car bounds)
                                             (itc:event-pair-tight-bound from-itc-event to-itc-event -itc-)))
                    (assert! slack :>= (+ (- (itc:event-pair-tight-bound to-itc-event from-itc-event -itc-))
                                             (- (car bounds)))))))))
    (itc:revert-to-itc-stn! -itc-))
  ;; Now, read out all the updated bounds.
  (maphash (lambda (k v)
             ;; Other things may be stored in the hash table of vars (like
             ;; propostions) so only continue if the name is an integer.

             (when (integerp k)
               (let ((var (state-space/get-variable -state-space- k))
                     (lower-bound (itc:event-lb v))
                     (upper-bound (itc:event-ub v)))
                 (unless (eql :-infinity lower-bound)
                   (assert! var :>= lower-bound))
                 (unless (eql :infinity upper-bound)
                   (assert! var :<= upper-bound)))))
           (cs:cs-ss-variable-ht (cs:cs-state-space -itc-)))
  :fixed-point)

(defmethod propagator/describe ((p cs-itc))
  `("ITC on vars:" ,@(loop :for var-index :across (%cs-itc/all-events p)
                        :appending (list " "
                                         (list :var var-index)))))
