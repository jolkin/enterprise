(uiop:define-package #:opsat-v3/ordering/time-theory/stn
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:abstract-data-types
          #:itc-v2
          #:opsat-v3/ordering/time-theory/apsp
          #:opsat-v3/ordering/utils)
  (:import-from #:temporal-networks
                #:odo)
  (:export :init-stn
           :add-st-constraint!
           :add-precedence!
           :remove-st-constraint!
           :stn-consistent?
           :stn-consistent-apsp?
           :get-apsp-cost
           :count-vertices))

(in-package #:opsat-v3/ordering/time-theory/stn)

(setup-logger)

(defsection @opsat-v3-dev/ordering/time-theory/stn (:title "simple temporal network"
                                                    :export-children t)
  (init-stn function)
  (stn-consistent? function)
  (stn-consistent-apsp? function)
  (count-vertices function)
  (get-apsp-cost function)
  (add-st-constraint! function)
  (add-precedence! function)
  (remove-st-constraint! function))

(defun init-stn (state-plan)

  ;; Add dummy start-event and include info in every `ODO-EVENT`'s `DOMAIN` into `STN`
  (let* ((stn (tn:make-simple-temporal-network (gensym (uiop:standard-case-symbol-name 'stn))))
         (0-point 'zero-point)
         event-domain-exists?)
    (loop
      :with event-it := (odo:event-iterator state-plan)
      :until (odo:it-done event-it)
      :for event := (odo:it-next event-it)
      :do
         (let* ((domain (mapcar #'(lambda (range)
                                   (list (if (equal (first range) :infinity) nil (first range))
                                         (if (equal (second range) :infinity) nil (second range))))
                                (odo:range-list event)))
                (lb (first (first domain)))
                (ub (second (first domain))))
           (assert (equal 1 (length domain)))
           (when (or (numberp lb) (numberp ub))
             (setf event-domain-exists? t))
           (add-st-constraint! stn
                               :id (odo:name event)
                               :from-event 0-point
                               :to-event (odo:name event)
                               :lb (if (numberp lb) lb *negative-inf*)
                               :ub (if (numberp ub) ub *positive-inf*)))
      :finally (unless event-domain-exists? ;;TODO
                 (error "Cannot Handle This STATE PLAN Because None of `EVENT-DOMAIN` is Provided.")))

    ;; Translate `ODO-TEMPORAL-CONSTRAINT` in `:odo` into `TEMPORAL-CONSTRAINT` in `:tn`
    ;; Note that: the precedent relations for the `FROM EVENT` `TO EVENT` in each `EPISODE`
    ;; has already been added as `TEMPORAL-CONSTRAINT`
    (loop
      :with tc-it := (odo:constraint-iterator state-plan)
      :until (odo:it-done tc-it)
      :for t-constraint := (odo:it-next tc-it)
      :do
         (let ((from-event (odo:name (odo:argument-value (odo:expression t-constraint) 'from)))
               (to-event (odo:name (odo:argument-value (odo:expression t-constraint) 'to)))
               (lb (odo:argument-value (odo:expression t-constraint) 'lower-bound))
               (ub (odo:argument-value (odo:expression t-constraint) 'upper-bound)))
           (when (or (numberp lb) (numberp ub))
             (add-st-constraint! stn
                                 :id (odo:name t-constraint)
                                 :from-event from-event
                                 :to-event to-event
                                 :lb (if (numberp lb) lb *negative-inf*)
                                 :ub (if (numberp ub) ub *positive-inf*)))
           t))

    ;; Initial consistency check
    (setf (tn:default-consistency-checker stn) 'itc-v2::itc-negative-cycle-detection)
    stn))

(defun stn-consistent? (stn)
  ;; TODO Handle conflict
  ;; TODO Incremental Test to MAKE SURE IT WORKS!
  (unless (eq (type-of stn) 'tn:temporal-network)
    (error "Only `Temporal Network` can be checked"))
  (let ((bfm-graph (itc-v2::itc-ncd-graph (tn:default-consistency-checker stn)))
        consistent? neg-cycle)
    (multiple-value-setq (consistent? neg-cycle)
      (itc-v2::check-consistency bfm-graph))
    (values consistent? neg-cycle)))

(defun stn-consistent-apsp? (stn)
  (unless (eq (type-of stn) 'tn:temporal-network)
    (error "Only `Temporal Network` can be checked"))
  (let* ((bfm-graph (itc-v2::itc-ncd-graph (tn:default-consistency-checker stn)))
         (num-vertices (adt:map-size (itc-v2::vertex-map bfm-graph)))
         (apsp-full-keyed (make-apsp-full-keyed num-vertices))
         apsp-keyed-sol neg-cycle)
    (multiple-value-setq (apsp-keyed-sol neg-cycle)
      (johnsons bfm-graph apsp-full-keyed :initialize? t :correct-cost-matrix? t))
    (values apsp-full-keyed apsp-keyed-sol neg-cycle)))

(defun count-vertices (stn)
  (let ((bfm-graph (itc-v2::itc-ncd-graph (tn:default-consistency-checker stn))))
    (adt:map-size (itc-v2::vertex-map bfm-graph))))

(defun get-apsp-cost (apsp-full-keyed from-event to-event)
  (get-cost-keyed apsp-full-keyed from-event to-event))

(defun add-st-constraint! (stn &key from-event to-event ub lb id)
  ;; Add simple temporal constraints into simple temporal networks
  (make-instance 'temporal-networks:simple-temporal-constraint
                 :network stn
                 :id id
                 :from-event from-event :to-event to-event
                 :upper-bound ub :lower-bound lb))

(defun add-precedence! (stn &key from-event to-event id)
  ;; Add a special kind of simple temporal constraints
  (add-st-constraint! stn
                      :from-event from-event
                      :to-event to-event
                      :id id
                      :lb 0
                      :ub *positive-inf*))

(defun remove-st-constraint! (stn id)
  ;; Add simple temporal constraints into simple temporal networks
  (temporal-networks:remove-temporal-constraint! stn id))
