(in-package #:%kirk-v2/scheduler/dynamic)

;;;; This implementation of a dynamic scheduler largely follows Nikhil's work with a delay
;;;; scheduler. It allows variable observation delay as well.
;;;; https://git.mers.csail.mit.edu/nkb/delay-executive

(defparameter +ZERO-POINT+ "++ZERO-POINT++"
  "Event ID to use for the zero point")

(defclass sched:dynamic-scheduler ()
  ((state-plan
    :initarg :state-plan
    :initform nil
    :accessor input-state-plan-of
    :documentation "Odo state plan given to scheduler from the dispatcher")
   (vdc-stnu
    :initform nil
    :initarg :vdc-stnu
    :accessor vdc-stnu-of
    :documentation "Input STNU with variable observation delay")
   (fdc-stnu
    :initform nil
    :accessor fdc-stnu-of
    :documentation "STNU with fixed observation delay that's being executed")
   (gamma
    :initform (make-hash-table :test #'equal)
    :accessor sched:gamma-of
    :documentation "Gamma function. Fixed observation delay by event-id")

   (distances
    :initform nil
    :accessor distances-of
    :documentation "Unlabeled distance graph as a hash table in the form of
                    { `(temporal-event temporal-event): number }")
   (events
    :initform nil
    :documentation "Hash table of all temporal events")
   (edges
    :initform nil
    :documentation "List of all d-edges")
   (executed-events
    :initform nil
    :accessor executed-events-of
    :documentation "Hash table of the temporal events executed so far")
   (zero-point
    :initform nil
    :documentation "Zero point of the distance graph")
   (zero-points
    :initform nil)

   (tolerance
    :initarg :tolerance
    :initform 0.1
    :reader tolerance-of
    :documentation
    "The scheduler and dispatcher aren't precise enough or fast enough to satisfy some constraints.
    For example, `actual-start-event - zero \in [0, 0]' can't be satisfied because a very small
    amount of time will pass between initializing the scheduler and dispatching the first event.
    Without tolerance, if, say, the first event doesn't get dispatched until 0.01 seconds, the
    scheduler will refuse to schedule `actual-start-event' because it violates the t < D(ZX)
    constraint and complain because the event is 'too late'")

   (output-command
    :initarg :output-command
    :initform #'format
    :accessor output-command-of
    :documentation "A function to call to write output")

   (verbose
    :initarg :verbose
    :initform nil
    :accessor verbosep
    :documentation "Display a lot of debug info"))

  (:documentation
   "Dynamically schedules events for online execution. Allows variable observation delay in the STNU"))

(defmethod sched:events-of ((scheduler sched:dynamic-scheduler))
  (slot-value scheduler 'events))

(defmethod sched:distances ((scheduler sched:dynamic-scheduler))
  (distances-of scheduler))

(defmethod initialize-instance :after ((scheduler sched:dynamic-scheduler) &key)
  "Initialize the scheduler's slots if possible"
  (let* ((state-plan (input-state-plan-of scheduler))
         (vdc-stnu (or (vdc-stnu-of scheduler)
                       (if (not (null state-plan))
                           (utils:state-plan-to-stnu state-plan)
                           nil))))

    (unless vdc-stnu
      (print-when-verbose scheduler "Scheduler is missing an input state-plan or VDC STNU. Cannot continue scheduling~%")
      (return-from initialize-instance))

    (multiple-value-bind (controllable-p fdc-stnu full-rev-graph gamma)
        (sched:is-delay-controllable scheduler vdc-stnu)

      (unless controllable-p
        (error "Uncontrollable variable-delay STNU passed to dynamic scheduler"))

      (setf (vdc-stnu-of scheduler) vdc-stnu)
      (setf (fdc-stnu-of scheduler) fdc-stnu)

      (when (verbosep scheduler)
        (sched:print-stnus scheduler))

      (set-slots! scheduler fdc-stnu full-rev-graph gamma))))

(defmethod sched:print-stnus ((scheduler sched:dynamic-scheduler))
  (with-slots (vdc-stnu fdc-stnu) scheduler
    (format t "~%VARIABLE-DELAY STNU:~%")
    (tn:do-constraints (constraint vdc-stnu)
      (format t "~A ~A ~A  [~A, ~A] ~A~%"
              (tn:name (tn:from-event constraint))
              (if (tn:controllable? (tn:to-event constraint)) "->" "=>")
              (tn:name (tn:to-event constraint))
              (tn:lower-bound constraint)
              (tn:upper-bound constraint)
              (if (tn:controllable? (tn:to-event constraint))
                  " "
                  (format nil "γ=[~A,~A]" (tn:min-observation-delay constraint) (tn:max-observation-delay constraint)))))

    (format t "~%FIXED-DELAY STNU:~%")
    (tn:do-constraints (constraint fdc-stnu)
      (format t "~A ~A ~A  [~A, ~A] ~A~%"
              (tn:name (tn:from-event constraint))
              (if (tn:controllable? (tn:to-event constraint)) "->" "=>")
              (tn:name (tn:to-event constraint))
              (tn:lower-bound constraint)
              (tn:upper-bound constraint)
              (if (tn:controllable? (tn:to-event constraint))
                  " "
                  (format nil "γ=~A" (tn:min-observation-delay constraint)))))))

(defmethod sched:is-delay-controllable ((scheduler sched:dynamic-scheduler) vdc-stnu)
  "Check delay controllability and return the FDC STNU, AllMax graph, and gamma"
  (let ((fixed-delay-stnu (tc:convert-variable-to-fixed-delay vdc-stnu)))
    (multiple-value-bind (controllable-p conflict orig-rev-graph gamma full-rev-graph normalized-stn)
        ;; NOTE at this point in Kirk's lifecycle, we will have already run a DC check with opsat.
        ;; This implies (1) the QSP is already known to be DC, and (2) it would be great to grab the
        ;; d-graph from opsat when it returns DC instead of re-running the DC check here just to
        ;; generate the d-graph again
        (tc:delay-controllable? fixed-delay-stnu)
      (declare (ignore conflict orig-rev-graph normalized-stn))

      (values controllable-p fixed-delay-stnu full-rev-graph gamma))))

(defmethod set-slots! ((scheduler sched:dynamic-scheduler) fixed-delay-stnu full-rev-graph gamma)
  "Prep for scheduling. This method needs to be called before any scheduling actually occurs"
  (let* ((allmax (loop :for end :being the hash-keys :in full-rev-graph
                         :using (hash-value edges)
                       :nconc (remove-if
                                 #'(lambda (x) (and (tc:d-edge-conditional? x)
                                                    (not (tc:d-edge-is-upper-case? x))))
                                 edges)))
         (events (get-events allmax))
         (executed-events (make-hash-table :test #'equal))
         (distances (get-distances allmax events))
         zero-points
         (zero-point (get-zero-points scheduler fixed-delay-stnu events allmax distances zero-points))
         (gamma-with-event-ids (rewrite-gamma gamma)))

    (setf (gethash (list +ZERO-POINT+ +ZERO-POINT+) distances) 0)
    (setf (gethash +ZERO-POINT+ executed-events) t)
    (setf (slot-value scheduler 'gamma) gamma-with-event-ids)
    (setf (slot-value scheduler 'distances) distances)
    (setf (slot-value scheduler 'edges) allmax)
    (setf (slot-value scheduler 'events) events)
    (setf (slot-value scheduler 'executed-events) executed-events)
    (setf (slot-value scheduler 'zero-point) zero-point)
    (setf (slot-value scheduler 'zero-points) zero-points)

    (when (verbosep scheduler)
      ;; (format t "~%Edges:~%")
      ;; (tc:print-edge-set allmax)

      ;; (format t "~%Distances~%")
      ;; (loop :for pair :being the hash-keys :in distances :using (hash-value distance)
      ;;       do (format t "~A to ~A: ~A~%" (first pair) (second pair) distance))

      (format t "READY!~%~%"))))

(defun get-events (edges)
  (let ((events (make-hash-table :test #'equal)))
    (dolist (edge edges)
      (let ((start (tn:name (tc:d-edge-from-node edge)))
            (end (tn:name (tc:d-edge-to-node edge))))
        (setf (gethash start events) t)
        (setf (gethash end events) t)))
    events))

(defun get-distances (edges events)
  (let ((distances (make-hash-table :test #'equal)))
  ;; initialize distance graph and nodes from allmax
    (dolist (edge edges)
      (let ((start (tn:name (tc:d-edge-from-node edge)))
            (end (tn:name (tc:d-edge-to-node edge))))
        (setf (gethash (list start end) distances) (tc:d-edge-weight edge))))

    ;; 0s on the diagonals
    (loop for n being the hash-keys in events do
      (setf (gethash (list n n) distances) 0))

    ;; triangle the rest of the distances
    (loop for n2 being the hash-keys in events do
      (loop for n1 being the hash-keys in events do
        (loop for n3 being the hash-keys in events do
          (let* ((dist-1-2-result (multiple-value-list (gethash (list n1 n2) distances)))
                 (dist-2-3-result (multiple-value-list (gethash (list n2 n3) distances)))
                 (dist-1-3-result (multiple-value-list (gethash (list n1 n3) distances))))
            (when (and (second dist-1-2-result)
                       (second dist-2-3-result)
                       (or (not (second dist-1-3-result))
                           (> (first dist-1-3-result)
                              (+ (first dist-1-2-result)
                                 (first dist-2-3-result)))))
              (setf (gethash (list n1 n3) distances)
                    (+ (first dist-1-2-result)
                       (first dist-2-3-result))))))))
    distances))

(defmethod get-zero-points ((scheduler sched:dynamic-scheduler) network events edges distances zero-points)
  "Determine zero point and zero points"
  (let ((zero-point (make-instance 'tn:temporal-event :network network :name +ZERO-POINT+)))
    (loop for start-id being the hash-keys in events do
      (let ((neg-link-found nil))
        (loop for end-id being the hash-keys in events do
          (let ((hash-result (multiple-value-list (gethash (list start-id end-id) distances))))
            (when (and (second hash-result) ; a distance was found
                       (< (first hash-result) 0))
              (setf neg-link-found t)
              (return))))
        (when (not neg-link-found)
          (let ((e2 (tc:create-edge-from-constraint :start (find-event scheduler start-id)
                                                    :end zero-point
                                                    :weight 0)))
            (setf edges (cons e2 edges)))
          (setf zero-points (cons start-id zero-points)))))

    (dolist (z zero-points)
      (loop for n being the hash-keys in events do
        (let ((zero-hash (multiple-value-list (gethash (list +ZERO-POINT+ n) distances)))
              (hash-result (multiple-value-list (gethash (list z n) distances))))
          (if (and (second hash-result)
                   (or (not (second zero-hash))
                       (> (first zero-hash) (first hash-result))))
              (setf (gethash (list +ZERO-POINT+ n) distances) (first hash-result))))
        ;; same as above but in the other direction
        (let ((zero-hash (multiple-value-list (gethash (list n +ZERO-POINT+) distances)))
              (hash-result (multiple-value-list (gethash (list n z) distances))))
          (when (and (second hash-result)
                     (or (not (second zero-hash))
                         (> (first zero-hash) (first hash-result))))
            (setf (gethash (list n +ZERO-POINT+) distances) (first hash-result))))))

    zero-point))

(defun rewrite-gamma (gamma)
  "Return a hash-table with event-id keys instead of tn:temporal-event keys"
  (let ((new-gamma (make-hash-table :test #'equal)))
    (maphash #'(lambda (event delay) (setf (gethash (tn:name event) new-gamma) delay))
             gamma)
    new-gamma))

(defmethod sched:get-next-rted ((scheduler sched:dynamic-scheduler) now)
  "Get the next event that should be scheduled. The types of events in decisions may be as follows:

    - an executable free event with a lower bound in the future
    - a noop free event representing the lower bound of a normalized contingent event. eg. the B' in
      A => B in [l, u] normalized to A -> B' => B where B' => B in [0, u - l]
    - a (noop) contingent event with an upper bound that needs to be imagined to guarantee
      variable-delay controllability

   Being contingent doesn't matter when we hand the decision to the dispatcher, but the dispatcher
   does need to know if it should actually try to execute the event vs. basically checking it off,
   hence the `noop' added to events in the return

   FYI: RTED == real-time execution decision, a 2-tuple of <time, events>

   Returns an RTED struct, else nil if no rted remains"

  ;; TODO: don't use enabled events! just use unexecuted events! we don't care about neighbor to
  ;; neighbor distances
  (let (;; (enabled-events (get-enabled-events scheduler))
        (unexecuted-events (get-unexecuted-events scheduler))
        (commitments (sched:get-commitments scheduler)))
    (collect-rted unexecuted-events commitments now)))

(defun collect-rted (unexecuted-events commitments now)
  "Do the actual work of finding delay RTEDs. See get-next-rted for a description"

  ;; FYI the normalization routine in t-c creates very specific names for synthetic free events,
  ;; like `++LOWER-CTG-EVENT-NAME-REWOL++'
  (let* ((normalized-lower-pattern (ppcre:create-scanner "^\\+\\+LOWER-.+-REWOL\\+\\+$"))
         (t_L utils:+double-inf+)
         (t_U utils:+double-inf+)
         (t_ctg utils:+double-inf+)
         time
         events
         events_ctg)

    ;; get times
    (loop :for event-contingent-pair :in unexecuted-events
          :do (let* ((event-id (first event-contingent-pair))
                     (contingent-p (second event-contingent-pair))
                     (bounds (gethash event-contingent-pair commitments))
                     (lower (first bounds))
                     (upper (second bounds)))
                (setf t_L (min t_L (if contingent-p utils:+double-inf+ lower)))
                (setf t_U (min t_U (if contingent-p utils:+double-inf+ upper)))
                (setf t_ctg (min t_ctg (if contingent-p upper utils:+double-inf+)))))

    ;; TODO: remove! we're allowing JIT dispatching for benchmarks
    (setf time t_L)
    ;; (setf time (if (> t_L now)
    ;;                t_L
    ;;                (/ (+ t_U now) 2)))

    ;; get events
    (loop :for event-contingent-pair :in unexecuted-events
          :do (let* ((event-id (first event-contingent-pair))
                     (contingent-p (second event-contingent-pair))
                     (bounds (gethash event-contingent-pair commitments))
                     (lower (first bounds))
                     (upper (second bounds))
                     (normalized-lower-p (not (null (ppcre:scan normalized-lower-pattern event-id))))
                     (noop-p (or contingent-p normalized-lower-p))
                     (event-noop (list event-id noop-p)))
                (if contingent-p
                    (when (= upper t_ctg)
                      (setf events_ctg (append events_ctg (list event-noop))))
                    (when (= lower t_L)
                      (setf events (append events (list event-noop)))))))

    (when (< time t_ctg)
      (return-from collect-rted (make-rted :time time :events events)))
    (when (= time t_ctg)
      (return-from collect-rted (make-rted :time time :events (append events events_ctg))))
    (when (> time t_ctg)
      (return-from collect-rted (make-rted :time t_ctg :events events_ctg)))))

(defmethod sched:update-schedule! ((scheduler sched:dynamic-scheduler) event-id execution-time)
  "Record the time when an event occurred. Update remaining commitments. May be free or contingent
   event. Mostly Figs 5 and 6. The outer function controls rescheduling logic. The inner function,
   `%update-schedule!', is responsible for actually updating the schedule

   Parameters:
    - event-id - string (probably all caps) that matches the ID/name of an event
    - execution-time - absolute time when the event occurred
    - strict-ctg-p - If t, contingent events are not allowed to be scheduled prior to their lower
                     bounds. This is a situation that can happen when events with variable
                     observation delay in the original STNU get tighter bounds in the fixed-delay
                     STNU that is actually dispatched. If nil, early ctg events will be buffered
                     to their fixed-delay equivalent lower bounds

   Additionally, if an contingent event is observed too early, it will be buffered until its start time.

   Returns values:
    - bool - recorded
    - bool - already executed
    - int - did not schedule because it was too early. schedule at time X instead
    - bool - did not schedule because it was too late
    - bool - scheduled, but the contingent event with observation delay arrived early
    - bool - not scheduled because delay was infinite and we cannot trust the observation"
  (%update-schedule! scheduler event-id execution-time))

(defmethod %update-schedule! ((scheduler sched:dynamic-scheduler) event-id execution-time)
  "See `sched:update-schedule!'"
  (print-when-verbose scheduler "Trying to %update-schedule! ~A at ~A~%" event-id execution-time)
  (with-slots (distances edges fdc-stnu zero-point events executed-events gamma tolerance) scheduler
    (let* ((node (find-event scheduler event-id))
           ;; FYI the contingent-constraint only lives in the STNU, hence node-in-stnu
           (node-in-stnu (find-event-in-stnu (fdc-stnu-of scheduler) event-id))
           (contingent-constraint (slot-value (either-event-or-error node-in-stnu node) 'tn:contingent-constraint))
           (contingent-p (not (null contingent-constraint)))
           (fixed-delay (alex:ensure-gethash event-id gamma 0))

           ;; incorporate extra tolerance into checking whether constraints have been violated
           (D_ZX (+ (gethash (list +ZERO-POINT+ event-id) distances) tolerance))
           (D_XZ (+ (gethash (list event-id +ZERO-POINT+) distances) tolerance))

           ;; correct the execution time of delayed contingent events. we can safely try to correct
           ;; all execution times because the observation delay will be 0 unless VDC says otherwise
           (recorded-execution-time (- execution-time fixed-delay))

           (already-executed (not (null (gethash event-id executed-events))))
           (early-ctg-event nil)
           too-early
           too-late)

      ;; a contingent event arrived with infinite delay. ignore it
      (when (eq fixed-delay utils:+double-inf+)
        (print-when-verbose scheduler "~A observed at ~A, but has infinite delay. not assigned but marked executed~%" event-id execution-time)
        ;; mark executed so we don't include it in another RTED
        (setf (gethash event-id executed-events) t)
        (return-from %update-schedule! (values nil already-executed too-early too-late early-ctg-event t)))

      ;; If a contingent event arrives too early, "buffer" it. the only events that should ever
      ;; arrive early are generated by VDC Lemma 4 with no fixed-delay fn
      (when contingent-p
        (let* ((ctg-upper (slot-value contingent-constraint 'tn:upper-bound))
               (ctg-lower (slot-value contingent-constraint 'tn:lower-bound))
               (ctg-range (- ctg-upper ctg-lower))
               (ctg-earliest-time (+ (- D_ZX ctg-range) tolerance)) ; back out the tolerance fudge factor!
               )

          ;; a contingent event with delay isn't respecting the lower bounds of its fixed-delay equivalent
          (when (< recorded-execution-time ctg-earliest-time)
            (setf early-ctg-event ctg-earliest-time)
            (print-when-verbose scheduler "Should buffer - ~A observed at ~A, earliest is ~A~%" event-id recorded-execution-time ctg-earliest-time)

            ;; return a new "RTED" for the buffered event
            (return-from %update-schedule! (values nil already-executed too-early too-late early-ctg-event nil)))))

      ;; enforce -D(X,Z) < T <= D(Z,X) for free events
      ;; enforce D(Z,X) - lower < T <= D(Z,X) for contingent events
      (setf too-early (if (not contingent-p)
                          (< recorded-execution-time (- D_XZ))
                          ;; (< recorded-execution-time (- D_ZX
                          ;;                               (slot-value contingent-constraint 'tn:lower-bound)))
                          ))
      (setf too-late (< D_ZX recorded-execution-time))

      (when (or already-executed too-early too-late)
        (print-when-verbose scheduler "Failed to schedule ~A at ~A: ~A. Execution window: [~A, ~A]~%"
                            event-id
                            recorded-execution-time
                            (cond (already-executed "Already executed")
                                  (too-early "Too early")
                                  (too-late "Too late"))
                            (- D_XZ) D_ZX)
        (return-from %update-schedule! (values nil already-executed too-early too-late early-ctg-event nil)))

      (print-when-verbose scheduler "Running Dijkstra update for ~A (~A) at ~A~%" event-id (if contingent-p "ctg" "free") recorded-execution-time)

      ;; (print-when-verbose scheduler "Number of edges: ~A~%" (length edges))

      (if contingent-p
          ;;; FAST-EX Fig 6
          ;; 6.1
          (progn
            (let (removed)
              (setf edges (loop :for edge :in edges
                                :unless (and (tc:d-edge-is-upper-case? edge)
                                             (equal (tc:d-edge-conditioned-node edge) node))
                                  :collect edge
                                :else :do (setf removed (append removed (list edge)))))

              ;; (print-when-verbose scheduler "~A events removed ~{~A~^ ~}~%" (length removed) removed)

              ;; tighten edges that were conditioned on this one
              ;; D(Y,Z) = min(D(Y,Z), min(D(C_i,Y) − elapsed-time))
              ;; (loop :for edge :in removed
              ;;       ;; :when (equal (tc:d-edge-from-node edge) node)
              ;;       :do (let* ((Y (tc:d-edge-from-node edge))
              ;;                  (weight (tc:d-edge-weight edge))
              ;;                  (Y_id (tn:name Y))
              ;;                  (A (tn:name (tc:d-edge-to-node edge)))
              ;;                  tightest-edge-weight)

              ;;             ;; (print-when-verbose scheduler "~{~a~^, ~}~%"
              ;;             ;;                     (loop :for (from to) :in (alex:hash-table-keys distances)
              ;;             ;;                           :when (equal to Y_id)
              ;;             ;;                             :collect (list from to)))

              ;;             ;; (print-when-verbose scheduler "Removed weight ~A~%"
              ;;             ;;                     (+ weight (gethash (list +ZERO-POINT+ A) distances)))

              ;;             ;; (setf tightest-edge-weight
              ;;             ;;       (min (gethash (list Y_id +ZERO-POINT+) distances)
              ;;             ;;            ;; (+ weight (gethash (list +ZERO-POINT+ A) distances))
              ;;             ;;            (loop :for edge :in edges
              ;;             ;;                  :when (and (equal (tc:d-edge-from-node edge) Y)
              ;;             ;;                             (tc:d-edge-is-upper-case? edge))
              ;;             ;;                    :minimizing
              ;;             ;;                    (let* ((C_i (tn:name (tc:d-edge-conditioned-node edge)))
              ;;             ;;                           ;; (A (tn:name (tc:d-edge-to-node edge)))
              ;;             ;;                           ;; (C_i-executed (gethash C_i executed-events))
              ;;             ;;                           ;; (A-executed (gethash A executed-events))
              ;;             ;;                           )
              ;;             ;;                      (- (gethash (list C_i Y_id) distances) execution-time)))))
              ;;             ;; (setf tightest-edge-weight (min tightest-edge-weight
              ;;             ;;                                 (+ weight (gethash (list +ZERO-POINT+ A) distances))))

              ;;             ;; (print-when-verbose scheduler
              ;;             ;;                     "Tightest weight for removed edge ~A to ~A: ~A = min{~A, (~A + ~A)}~%"
              ;;             ;;                     Y_id A
              ;;             ;;                     tightest-edge-weight
              ;;             ;;                     (gethash (list Y_id +ZERO-POINT+) distances)
              ;;             ;;                     weight (gethash (list +ZERO-POINT+ A) distances))

              ;;             (setf edges
              ;;                   (cons (tc:create-edge-from-constraint
              ;;                          :start Y
              ;;                          :end zero-point
              ;;                          :weight (- recorded-execution-time))
              ;;                         edges))
              ;;             (setf (gethash (list Y_id +ZERO-POINT+) distances)
              ;;                   (- recorded-execution-time))))
              )

            ;; 6.2
            ;; (when (equal event-id "Confirm:1:0")
            ;;   (print-when-verbose scheduler "Confirm:1:0 to Z was: ~A~%"
            ;;                       (gethash (list event-id +ZERO-POINT+) distances)))
            (setf (gethash (list event-id +ZERO-POINT+) (distances-of scheduler))
                  (- recorded-execution-time))

            (setf edges (cons (tc:create-edge-from-constraint :start node
                                                              :end zero-point
                                                              :weight (- recorded-execution-time))
                              edges))
            ;; (when (equal event-id "Confirm:1:0")
            ;;   (print-when-verbose scheduler "Confirm:1:0 to Z is now: ~A~%"
            ;;                       (gethash (list event-id +ZERO-POINT+) distances)))
            ;; 6.3
            ;; (loop :for other-event-id :being the hash-key :in events
            ;;       :if (not (gethash other-event-id executed-events))
            ;;         :do
            ;;            (setf edges (cons (tc:create-edge-from-constraint
            ;;                               :start (find-event scheduler other-event-id)
            ;;                               :end zero-point
            ;;                               :weight (- recorded-execution-time))
            ;;                              edges)))

            ;; 6.4
            ;; (sink-dijkstra scheduler (equal event-id "Confirm:1:0"))
            (sink-dijkstra scheduler)

            ;; (when (equal event-id "Confirm:1:0")
            ;;   (print-when-verbose scheduler "After sink Confirm:1:0 to Z is now: ~A~%"
            ;;                       (gethash (list event-id +ZERO-POINT+) distances)))

            ;; 6.5
            ;; (when (equal event-id "Confirm:1:0")
            ;;   (print-when-verbose scheduler "Z to Confirm:1:0 was: ~A~%"
            ;;                       (gethash (list +ZERO-POINT+ event-id) distances)))

            (setf (gethash (list +ZERO-POINT+ event-id) distances) recorded-execution-time)
            (setf edges (cons (tc:create-edge-from-constraint :start zero-point
                                                              :end node
                                                              :weight recorded-execution-time)
                              edges))

            ;; (when (equal event-id "Confirm:1:0")
            ;;   (print-when-verbose scheduler "Z to Confirm:1:0 is now: ~A~%"
            ;;                       (gethash (list +ZERO-POINT+ event-id) distances)))

            ;; 6.6
            (source-dijkstra scheduler))

          (progn
            ;;; FAST-EX Fig 5
            ;; 5.1

            ;; (let (from-removed to-removed from-add to-add)
            ;;   (setf edges (loop :for edge :in edges
            ;;                     :unless (equal (tc:d-edge-from-node edge) node)
            ;;                       :collect edge
            ;;                     :else :do (setf from-removed (append from-removed (list edge)))))
            ;;   (setf from-add (loop :for edge :in from-removed
            ;;                        :collect (tc:create-edge-from-constraint
            ;;                                  :start zero-point
            ;;                                  :end (tc:d-edge-to-node edge)
            ;;                                  :weight (- (tc:d-edge-weight edge)
            ;;                                             (- recorded-execution-time)))))

            ;;   (setf edges (loop :for edge :in edges
            ;;                     :unless (equal (tc:d-edge-to-node edge) node)
            ;;                       :collect edge
            ;;                     :else :do (setf to-removed (append to-removed (list edge)))))
            ;;   (setf to-add (loop :for edge :in to-removed
            ;;                      :collect (tc:create-edge-from-constraint
            ;;                                :start (tc:d-edge-from-node edge)
            ;;                                :end zero-point
            ;;                                :weight (+ (tc:d-edge-weight edge)
            ;;                                           recorded-execution-time))))

            ;;   (loop :for edge :in (append from-add to-add)
            ;;         :do (setf (gethash (list (tn:name (tc:d-edge-from-node edge))
            ;;                                  (tn:name (tc:d-edge-to-node edge)))
            ;;                            distances)
            ;;                   (tc:d-edge-weight edge)))

            ;;   (setf edges (append edges from-add to-add)))


            (setf (gethash (list +ZERO-POINT+ event-id) distances) recorded-execution-time)
            (setf edges (cons (tc:create-edge-from-constraint
                               :start zero-point
                               :end node
                               :weight recorded-execution-time)
                              edges))

            (source-dijkstra scheduler)

            ;; 5.2
            (setf (gethash (list event-id +ZERO-POINT+) distances) (- recorded-execution-time))
            ;; (loop :for other-event-id :being the hash-key :in events
            ;;       :if (not (gethash other-event-id executed-events))
            ;;         :do
            ;;            (setf edges (cons (tc:create-edge-from-constraint
            ;;                               :start (find-event scheduler other-event-id)
            ;;                               :end zero-point
            ;;                               :weight (- recorded-execution-time))
            ;;                              edges)))
            (setf edges (cons (tc:create-edge-from-constraint
                               :start node
                               :end zero-point
                               :weight (- recorded-execution-time))
                              edges))
            (sink-dijkstra scheduler)))

      ;; mark the event executed
      (setf (gethash event-id executed-events) t)

      (print-when-verbose scheduler "Success scheduling ~A at ~A~%" event-id execution-time)

      ;; execution was recorded
      (values t already-executed too-early too-late early-ctg-event nil))))

(defmethod get-activated-timepoints ((scheduler sched:dynamic-scheduler))
  ;; TODO
  )

(defmethod sched:get-commitments ((scheduler sched:dynamic-scheduler))
  "Get a hash table of time ranges when events may be scheduled.

   Returns { `(event-id contingent-p) : `(lower upper) }"

  (with-slots (distances events zero-point executed-events fdc-stnu) scheduler
    (let ((commitments (make-hash-table :test #'equal)))
      (loop :for event-id :being the hash-keys :in events
            :do
               (let* ((node (find-event scheduler event-id))
                      (node-in-stnu (find-event-in-stnu fdc-stnu event-id))
                      (already-executed-p (not (null (gethash event-id executed-events))))
                      (contingent-constraint (slot-value (either-event-or-error node-in-stnu node) 'tn:contingent-constraint))
                      (contingent-p (not (null contingent-constraint)))
                      (D_XZ (gethash (list event-id +ZERO-POINT+) distances))
                      (D_ZX (gethash (list +ZERO-POINT+ event-id) distances))
                      (lower (if (or (not contingent-p) already-executed-p)
                                 (- D_XZ)
                                 (let* ((ctg-upper (slot-value contingent-constraint 'tn:upper-bound))
                                        (ctg-lower (slot-value contingent-constraint 'tn:lower-bound))
                                        (ctg-range (- ctg-upper ctg-lower)))
                                   (- D_ZX ctg-range))
                                 ;; D_ZX
                                 ))
                      (upper D_ZX))

                 (setf (gethash (list event-id contingent-p) commitments)
                       (list lower upper))))
      commitments)))

(defmethod get-enabled-events ((scheduler sched:dynamic-scheduler))
  "Returns enabled events. Similar to Fig 3 in Hunsberger 2013

   Returns (list (event-id contingent-p))"
  (with-slots (distances events executed-events fdc-stnu) scheduler
    (let (enabled-events)
      (loop :for n1 :being the hash-keys :in events
            :when (not (gethash n1 executed-events))
              :do
                 (let ((enabled t))
                   (loop :for n2 :being the hash-keys :in events
                         :when (not (gethash n2 executed-events))
                           :do
                              (when (> 0 (gethash (list n1 n2) distances))
                                (setf enabled nil)))
                   (when enabled
                     (let* ((node (find-event scheduler n1))
                            (node-in-stnu (find-event-in-stnu fdc-stnu n1))
                            (contingent-p (not (null (slot-value (either-event-or-error node-in-stnu node) 'tn:contingent-constraint))))
                            (event-contingent-pair (list n1 contingent-p)))
                       (setf enabled-events (cons event-contingent-pair enabled-events))))))
      enabled-events)))

(defmethod get-unexecuted-events ((scheduler sched:dynamic-scheduler))
  (with-slots (events executed-events fdc-stnu) scheduler
    (loop :for event-id :being the hash-keys :in events
          :when (not (gethash event-id executed-events))
            :collect (let* ((node (find-event scheduler event-id))
                            (node-in-stnu (find-event-in-stnu fdc-stnu event-id))
                            (contingent-p (not (null (slot-value (either-event-or-error node-in-stnu node) 'tn:contingent-constraint)))))
                       (list event-id contingent-p)))))

(defmacro set-bound (bound constraint original-value)
  `(setf (funcall ,bound ,constraint) ,original-value))

(defmethod sched:partial-assignments ((scheduler sched:dynamic-scheduler))
  "Get all assignments to the schedule that have been made up to now

   Returns hash-table {event-id : time}"
  (let ((executed-events (alex:copy-hash-table (slot-value scheduler 'executed-events)))
        (distances (alex:copy-hash-table (slot-value scheduler 'distances)))
        (assignments (make-hash-table :test #'equal)))

    (loop :for executed-event-id :being the hash-key :in executed-events
          :unless (equal executed-event-id +ZERO-POINT+)
            :do
               (let ((original-time (gethash (list +ZERO-POINT+ executed-event-id) distances)))
                 (setf (gethash executed-event-id assignments) original-time)))

    assignments))

(defmethod sched:maybe-reschedule ((scheduler sched:dynamic-scheduler) event-id execution-time)
  "Convert a ctg event to a free event in the original variable-delay STNU and recheck VDC. If
   controllable, future decisions will use this STNU. Else, we'll continue scheduling as normal

   Returns: did-reschedule-p")

(defmethod tighten-ctg-event! ((scheduler sched:dynamic-scheduler) event-id execution-time)
  "Modify the input variable delay STNU by narrowing the bounds on the delayed contingent event.

   Returns hash-table mapping constraints to alist of their original bounds")

(defmethod sched:rewrite-stnu ((scheduler sched:dynamic-scheduler) event-id execution-time)
  "Return a new VDC STNU with constraints updated to reflect a given a contingent event observation"
  (let* ((old-vdc-stnu (vdc-stnu-of scheduler))
         (new-vdc-stnu (tn:copy old-vdc-stnu))
         (distances (slot-value scheduler 'distances)))

    ;; TODO should we be applying the distances here too? eg. rewrite the constraints for everything we know? we could... maybe this goes in discussion?
    (tn:do-constraints (constraint new-vdc-stnu)
      (let ((to (tn:to-event constraint)))
        (when (equal (tn:name to) event-id)
          (let* ((from-id (tn:name (tn:from-event constraint)))
                 (original-lower (tn:lower-bound constraint))
                 (original-upper (tn:upper-bound constraint))
                 (original-gamma- (or (tn:min-observation-delay constraint) 0))
                 (original-gamma+ (or (tn:max-observation-delay constraint) 0))
                 (start-time (gethash (list +ZERO-POINT+ from-id) distances))
                 (elapsed-time (- execution-time start-time)))

            (print-when-verbose scheduler "Before rewriting: ~A => ~A [~A, ~A] gamma=[~A, ~A]~%"
                                from-id event-id original-lower original-upper original-gamma- original-gamma+)

            (destructuring-bind (lower upper gamma- gamma+ failed)
                (sched:narrow-bounds elapsed-time original-lower original-upper original-gamma- original-gamma+)

              (print-when-verbose scheduler "After rewriting: ~A => ~A [~A, ~A] gamma=[~A, ~A]~%"
                                  from-id event-id lower upper gamma- gamma+)

              (when failed
                (print-when-verbose scheduler "Failed rewrite~%")
                (return-from sched:rewrite-stnu nil))

              (setf (tn:lower-bound constraint) lower)
              (setf (tn:upper-bound constraint) upper)
              (setf (tn:min-observation-delay constraint) gamma-)
              (setf (tn:max-observation-delay constraint) gamma+))))))

    new-vdc-stnu))

(defun sched:narrow-bounds (observation-time original-lower original-upper original-gamma- original-gamma+)
  "Given an observation time and the original ctg and delay bounds, find a new (tighter) set of bounds
   that match the observation"
  (let* ((lower (max original-lower (- observation-time original-gamma+)))
         (upper (min original-upper (- observation-time original-gamma-)))
         (gamma- (max original-gamma- (- observation-time original-upper)))
         (gamma+ (min original-gamma+ (- observation-time original-lower)))
         (failed (or (> lower upper) (> gamma- gamma+))))
    (list lower upper gamma- gamma+ failed)))

(defmethod sched:has-unexecuted-events-p ((scheduler sched:dynamic-scheduler))
  "Are we done yet?"
  (with-slots (executed-events events) scheduler
    ;; subtract 1 from the number of executed events because it includes ++ZERO-POINT++, which we don't care about
    (< (1- (hash-table-count executed-events)) (hash-table-count events))))

(defmethod find-event ((scheduler sched:dynamic-scheduler) event-id)
  "Find an event in the d-graph. This method exists because the STNU and the edges in a scheduler use
   two different underlying temporal networks."
  (let (node)
    (loop :for edge :in (slot-value scheduler 'edges)
          :do (let* ((start (tc:d-edge-from-node edge))
                     (end (tc:d-edge-to-node edge))
                     (is-start-p (equal (tn:name start) event-id))
                     (is-end-p (equal (tn:name end) event-id)))
                (when is-start-p
                  (setf node start))
                (when is-end-p
                  (setf node end))
                (when node (return))))
    node))

(defun find-event-in-stnu (stnu event-id)
  "Find an event in the STNU by name"
  (tn:do-events (event stnu)
    (when (equal (tn:name event) event-id)
      (return-from find-event-in-stnu event)))
  nil)

(defun either-event-or-error (node node-in-stnu)
  (handler-case
      (or node node-in-stnu)
    (error (e)
      (error "Node not found in STNU"))))



;;; The dijkstra algos

(defmethod sink-dijkstra ((scheduler sched:dynamic-scheduler) &optional (verbose nil))
  "Effectively updates upper bounds to future events by wrapping Dijkstra SSSP to Z. Sets D(X, Z) for
   each event X. See Fig. 4"
  (with-slots (edges distances zero-point events) scheduler
    (let ((edge-list (make-hash-table :test 'equal))
          (orig-distances (make-hash-table :test 'equal)))
      (loop for k being the hash-keys in distances do
        (setf (gethash k orig-distances) (gethash k distances)))
      (dolist (e edges)
        (let* ((start (tc:d-edge-from-node e))
               (end (tc:d-edge-to-node e))
               (weight (tc:d-edge-weight e))
               (h_U (gethash (list +ZERO-POINT+ (tn:name start)) distances))
               (h_V (gethash (list +ZERO-POINT+ (tn:name end)) distances)))

          ;; (when (and (equal (tn:name start) "Start:1:1")
          ;;            (equal (tn:name end) "Confirm:1:0"))
          ;;   (format t "Start:1:1 -> Confirm:1:0 = ~A (~A)~%" (+ h_U weight (- h_V)) weight))

          (when (or (null (tc:d-edge-conditioned-node e))
                    (tc:d-edge-is-upper-case? e))
            (let* ((new-edge (tc:create-edge-from-constraint :start end :end start
                                                             :weight (+ h_U weight (- h_V))))
                   (updated-edge-list (cons new-edge (gethash end edge-list))))
              (setf (gethash end edge-list) updated-edge-list)))))

      (let ((results (dijkstra-shortest-paths edge-list zero-point
                                              :tolerance (tolerance-of scheduler)
                                              :verbose verbose)))
        (loop for n being the hash-keys in events do
          (progn
            ;; (when (equal n "Confirm:1:0")
            ;;   (print-when-verbose scheduler "Sink ~A to Z = ~A - ~A~%"
            ;;                       n (gethash n results) (gethash (list +ZERO-POINT+ n) orig-distances)))
            (setf (gethash (list n +ZERO-POINT+) distances)
                  (- (gethash n results)
                     (gethash (list +ZERO-POINT+ n) orig-distances)))))))))

(defmethod source-dijkstra ((scheduler sched:dynamic-scheduler) &optional (verbose nil))
  "Effectively updates lower bounds to future events by wrapping Dijkstra SSSP from Z. Sets D(Z, X)
   for each event X. See Fig. 4"
  (with-slots (edges distances zero-point events) scheduler
    (let ((edge-list (make-hash-table :test 'equal))
          (orig-distances (make-hash-table :test 'equal)))
      (loop for k being the hash-keys in distances do
        (setf (gethash k orig-distances) (gethash k distances)))
      (dolist (e edges)
        (let* ((start (tc:d-edge-from-node e))
               (end (tc:d-edge-to-node e))
               (weight (tc:d-edge-weight e))
               (h_U (gethash (list (tn:name start) +ZERO-POINT+) distances))
               (h_V (gethash (list (tn:name end) +ZERO-POINT+) distances)))
          (when (or (null (tc:d-edge-conditioned-node e))
                    (tc:d-edge-is-upper-case? e))
            (let* ((new-edge (tc:create-edge-from-constraint :start start :end end
                                                             :weight (+ h_V weight (- h_U))))
                   (updated-edge-list (cons new-edge (gethash start edge-list))))
              (setf (gethash start edge-list) updated-edge-list)))))

      (let ((results (dijkstra-shortest-paths edge-list zero-point
                                              :tolerance (tolerance-of scheduler)
                                              :verbose verbose)))
        (loop for n being the hash-keys in events do
          (progn
            ;; (when (equal n "Confirm:1:0")
            ;;   (print-when-verbose scheduler "Source Z to ~A = ~A - ~A ~%"
            ;;                       n (gethash n results) (gethash (list n +ZERO-POINT+) orig-distances)))

            (setf (gethash (list +ZERO-POINT+ n) distances)
                  (- (gethash n results)
                     (gethash (list n +ZERO-POINT+) orig-distances)))))))))

(defstruct dijkstra-struct
  (weight 0)
  (node nil))

(defun dijkstra-struct< (q1 q2)
  (< (dijkstra-struct-weight q1)
     (dijkstra-struct-weight q2)))

;; TODO fix calling this fn
;; see p. 258 in Intro to Algos textbook
(defun dijkstra-shortest-paths (edge-list start &key (tolerance 0.1) (verbose nil))
  (let ((min-distances (make-hash-table :test 'equal))
        ;;(visited (make-hash-table :test 'equal))
        ;;(all-nodes (loop for n being the hash-keys of edge-list collect n))
        (queue (make-queue :priority-queue :compare #'dijkstra-struct<)))
    (setf (gethash (tn:name start) min-distances) 0)
    (qpush queue (make-dijkstra-struct :weight 0
                                       :node start))
    (loop while (plusp (qsize queue)) do
      (let* ((qs (qpop queue))
             (curr (dijkstra-struct-node qs))
             (curr-distance (gethash (tn:name curr) min-distances)))
        (dolist (e (gethash curr edge-list))
          (let* ((end (tc:d-edge-to-node e))
                 (old-min-result (multiple-value-list (gethash (tn:name end) min-distances)))
                 (weight (tc:d-edge-weight e))
                 (next-weight (+ curr-distance weight)))

            ;; (when (and (not (zerop next-weight))
            ;;            (or (equal (tn:name (tc:d-edge-from-node e)) "Confirm:1:0")
            ;;                (equal (tn:name (tc:d-edge-to-node e)) "Confirm:1:0")))
            ;;   (format t "~%~% ~A -> ~A: ~A + ~A = ~A~%"
            ;;           (tn:name (tc:d-edge-from-node e))
            ;;           (tn:name (tc:d-edge-to-node e))
            ;;           curr-distance weight
            ;;           next-weight))

            (when verbose
              (format t "~A to ~A: ~A + ~A = ~A~%"
                      (tn:name (tc:d-edge-from-node e))
                      (tn:name (tc:d-edge-to-node e))
                      curr-distance
                      weight
                      next-weight))

            (multiple-value-bind (rounded-weight remainder) (round-int next-weight)
              ;; (when (< next-weight 0)
              (when (and (< rounded-weight 0) (<= remainder tolerance))
                ;; (error (format nil "found a negative edge! ~A → ~A (~A)~%~%~{~a~^, ~}~%"
                (error (format nil "found a negative edge! ~A → ~A (~A)"
                               (tc::name (tc:d-edge-from-node e))
                               (tc::name (tc:d-edge-to-node e))
                               next-weight
                               ;; (gethash curr edge-list)
                               )))

              (when (and (< rounded-weight 0) (> remainder tolerance))
                (format t "Close call! ~A -> ~A (~A)~%" next-weight rounded-weight remainder))

              (when (or (not (second old-min-result))
                        (< next-weight (first old-min-result)))
                (setf (gethash (tn:name end) min-distances) rounded-weight)
                (qpush queue (make-dijkstra-struct :weight rounded-weight
                                                   :node end))))))))
    min-distances))

(defmethod print-when-verbose ((scheduler sched:dynamic-scheduler) &rest message)
  (with-slots (verbose output-command) scheduler
    (when verbose
      (apply output-command (list t "SCHED: "))
      (apply output-command (cons t message)))))

(defun round-int (num)
  (cond ((= num utils:+double-inf+) utils:+double-inf+)
        ((= num utils:+double-negative-inf+) utils:+double-negative-inf+)
        (t (round num))))

