(in-package :ITC)

;;; Supports non-incremental compilation of an STN to dispatchable form.
;;; This file provides APSP routines for reducing an STN to decomposable form,
;;; and then invokes stn-filtering!, from filter-stn, to reduce to dispatchable form.

;;; External interfaces between the two files:
;;; - compile-stn!
;;; - consistent-stn? - tests for consistency
;;;    - apsp-floyd-warshall!
;;;    - stn-filtering!

;;; To Do:
;;; o These methods should be over itc-stn, itc-d-edge and itc-event-pair, or its own subclasses,
;;;   rather than model classes stn, d-edge and event-pair.

;;; ***********************************************************************
;;;
;;;                Compile STN to Minimal Dispatchable Form
;;;
;;; ***********************************************************************

(defgeneric compile-stn! (stn)
  (:documentation
   "Compile the stn to minimal dispatchable form by running APSP and filtering the network.
    Returns t if the compiled network is dispatchable, nil otherwise. The stn object will
    be transformed into the dispatchable form of the network."))

(defmethod compile-stn! ((stn stn))
  "Compile the stn to minimal dispatchable form by running APSP and filtering the network.
   Returns t if the compiled network is dispatchable, nil otherwise. The stn object will
   be transformed into the dispatchable form of the network."

  (when (consistent-stn? stn)
    (stn-filtering! stn)
    t))

;;; ***********************************************************************
;;;
;;;         Check STN Consistency and Compute Explicit STN (via APSP)
;;;
;;; ***********************************************************************

(defgeneric consistent-stn? (stn &key initialize? &allow-other-keys)
  (:documentation
   "Determines whether the stn is consistent by calling the apsp algorithm. This
    is somewhat inefficient because it re-runs the whole algorithm, but there's no
    book-keeping to see if things have changed. As a side effect, the STN is updated
    with the APSP."))

(defmethod consistent-stn? ((stn stn) &key (initialize? T) &allow-other-keys)

  "Determines whether the stn is consistent by calling the apsp algorithm. This
   is somewhat inefficient because it re-runs the whole algorithm, but there's no
   book-keeping to see if things have changed. As a side effect, the STN is updated
   with the APSP."

  ;; Always reinitializes, whether told to or not.
  (declare (ignore initialize?))

  (apsp-floyd-warshall! stn))

;;; ***********************************************************************
;;;
;;;                Compute Explicit STN via All Pairs Shortest Path
;;;
;;; ***********************************************************************

(defgeneric apsp-floyd-warshall! (stn &key stn-mode)
  (:documentation
   "=> Called for effect.
    Modifies the input to calculate the all-pairs shortest paths, leaving in
    the self-loops for another step to do consistency checking. Uses the standard
    Floyd-Warshall algorithm. Uses an arbitrary constraint of the system to label
    any edges added by this algorithm.

    + STN-MODE defaults to true since this is, after all, part of an stn package.
      If true, it does not put new edges that go from and to the same event,
      but uses them to determine the consistency of the STN. It returns the consistency.
      If stn-mode is nil, it returns t and performs the full apsp."))

(defmethod apsp-floyd-warshall! ((stn stn) &key (stn-mode t))
  "Modifies the input to calculate the all-pairs shortest paths, leaving in
   the self-loops for another step to do consistency checking. Uses the standard
   Floyd-Warshall algorithm. Uses an arbitrary constraint of the system to label
   any edges added by this algorithm.

   Stn-mode defaults to true since this is, after all, part of an stn package.
   If true, it does not put new edges that go from and to the same event, but uses
   them to determine the consistency of the STN. It returns the consistency. If stn-mode
   is nil, it returns t and performs the full APSP."
  (print "Doing APSP!!")
  ;; Fix Delete when tests pass.
  ;; (with-slots (events) stn)
  (let ((events (stn-events stn)))      ;Grab the event list.
    (loop for k in events               ;Loop through possible  ...
       do (loop for i in events
             do (loop for j in events
                   ;;It is consistent if it was before and it is not found to have a problem when the edge is updated.
                   ;;If it becomes inconsistent (as returned from update), return immediately.
                   do (when (not (apsp-update-path! i j k stn stn-mode)) ;Update ij with shortcut through k.
                        (return-from apsp-floyd-warshall! nil))))))

  t)                                   ;return whether the network is consistent

(defgeneric apsp-update-path! (i j k stn stn-mode)
  (:documentation
   "Consider this triangle of events and update the ij edge if k is a suitable shortcut. Returns
    whether an inconsistency was found. If stn-mode is true, it won't put in self-loops, just consider them."))

(defmethod apsp-update-path! ((i event) (j event) (k event) (stn stn) stn-mode)
  "Consider this triangle of events and update the ij edge if k is a suitable shortcut. Returns
   whether an inconsistency was found. If stn-mode is true, it won't put in self-loops, just consider them."
  (let* ((pair-ij (get-event-pair i j stn)) ;;grab pairs and weights
         (pair-ik (get-event-pair i k stn))
         (pair-kj (get-event-pair k j stn))
         (d-ij (get-event-pair-ub pair-ij))
         (d-ik (get-event-pair-ub pair-ik))
         (d-kj (get-event-pair-ub pair-kj))
         (consistent? t))
    (when (and (bound? d-ik) (bound? d-kj)) ;if the alternate path is bound
      (let ((d-shortcut (b+ d-ik d-kj)))    ;compute the shortcut distance
        (when (or (not (bound? d-ij)) (b> d-ij d-shortcut)) ;;if ij is either unbound or longer,
          (if (and stn-mode (eql i j)) ;if it's a diagonal update in stn-mode, don't do it
              (progn (when (b> 0 d-shortcut) ;if the diagonal would become negative, set it inconsistent
                       (setf consistent? nil))) ;and mark the stn as inconsistent
                                        ;else, update the bound

              (update-event-pair-ub pair-ij d-shortcut nil)))))
    ;; NOTE: The following is before    )))))
     ;;(d-edge-constraint (first (event-pair-increasing-d-edges pair-ik)))
    consistent?))


;;; ***********************************************************************
;;;
;;;                Manipulate Event Pairs
;;;
;;; ***********************************************************************

(defgeneric get-event-pair-ub (event-pair)
  (:documentation
   "Returns the upper bound of the edge of this pair, else returns nil.
    This requires that the pair only has one edge, so cannot be mixed with
    ITC routines."))

(defmethod get-event-pair-ub ((event-pair event-pair))
  "Returns the upper bound of the edge of this pair, else returns nil.
   This requires that the pair only has one edge, so cannot be mixed with
   ITC routines."

  (let ((edge (first (event-pair-increasing-d-edges event-pair)))) ;;grab the edge itself
    (if (not (null edge)) ;;return the value if it's not nil, otherwise return nila
        (d-edge-ub edge)
        nil)))

(defgeneric update-event-pair-ub (event-pair ub &optional constraint)
  (:documentation
   "Updates the d-edge corresponding to an event-pair. It either updates the
    edge already present or creates a new one."))

(defmethod update-event-pair-ub ((event-pair event-pair) ub &optional constraint)
  "Updates the d-edge corresponding to an event-pair. It either updates the
   edge already present or creates a new one."
  (when (bound? ub)                     ;error checking
    (let ((edge (first (event-pair-increasing-d-edges event-pair))))
      (when constraint)             ; Does nothing, just remove optional warning

      ;; (unless (null edge) ;unless it doesn't exist, we need to get rid of the old one
      ;;    (remove-d-edge! edge))
      ;; (with-slots (start end) event-pair ;always make a new edge
      ;;    (make-instance 'd-edge :start start :end end :ub ub :constraint constraint))

      ;; Above code altered by James Paterson. It was adding extra edges into the distance graph instead of updating them!

      (cond
        ((null edge)
         (with-slots (start end) event-pair ;make a new edge
           (make-instance 'd-edge :start start :end end :ub ub :constraint constraint)))
        ((typep edge 'itc-d-edge)
         (with-slots (start end) event-pair ;make a new edge
           (make-instance 'd-edge :start start :end end :ub ub :constraint constraint)))
        ;; Else update
        ;; with no constraint, since it's just tightening
        (t
         (setf (d-edge-ub edge) ub))))))
