;;; -*- Mode:Common-Lisp; Package:ITC; Base:10 -*-

;;; Copyright (c) 2008 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.
;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.
;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :ITC)

;;; *** Simple Incremental Temporal Consistency Algorithm ***

;;; Last Update:  April 27th, 2008

;;; The following is a bare bones implementation of the
;;; Incremental Temporal Consistency algorithm, derived
;;; from the Pseudo Code in the ITC ICAPS Paper,
;;; by Shu, Effinger and Williams, and in Shu's Meng
;;; thesis.  This is primarily for pedagogical purposes.

;;; o Some flaws in the pseudo code have been corrected.

;;; o This code was used to implement the full lisp ITC
;;;   capability.

;;; o The ITC implementation differs, in that changes are
;;;   made by inserting and removing constraints (distance edges)
;;;   rather than increasing and decreasing edge weights.

;;; Fix:
;;; o Does - infinity go to infinity or -infinity?
;;;   If the latter, need to handle negative infinity.

;;;To Do:
;;; o Add option to STN to make each event follow start.
;;; o Write version that computes upper and lower bounds.

;;; *** Constants ***

(defconstant +unknown+ 'unknown)

;;; *** FIFO Queue ***

(defstruct queue
  (first nil)
  (last nil))

;;;(defun make-queue ()
;;;  (error "Under construction"))

(defun queue-initialize! (Q)
  (setf (queue-first Q) nil)
  (setf (queue-last Q) nil))

(defun queue-empty? (Q)
  (null (queue-first Q)))

(defun queue-insert! (item Q)
  (let ((item-list (list item)))
    (cond ((null (queue-first Q))
           (setf (queue-first Q) item-list)
           (setf (queue-last Q) item-list))
          (:otherwise
           (setf (rest (queue-last Q)) item-list)
           (setf (queue-last Q) item-list)))))

(defun queue-pop (Q)
  (when (eql (queue-first Q)
             (queue-last Q))
    (setf (queue-last Q) nil))
  (pop (queue-first Q)))

;;; *** Simple Temporal Network ***

(defstruct (STN
            (:print-function print-STN-name))

  "Simple Temporal Network"

  (name nil)
  (events '())
  (start nil)
  (arc-cost-ht (make-hash-table :test #'equal))
  (queue (make-queue))
  (consistency-checked? nil))

(defun print-stn (stn)
  (format t "~%STN ~a:" stn)
  (format t "~%  Event upper bounds:~%    ")
  (loop for e in (stn-events stn)
      do (format t "~A = ~A, " e (event-ub e)))
  (format t "~%  Edges ~%")
  (loop for e in (stn-events stn)
      do (format t "    ")
         (loop for s in (event-successors e)
             do (format t "~a -> ~a : ~a, "
                        e s (stn-arc-cost e s stn)))
         (format t "~%")))

(defun print-STN-name (STN stream depth)

  (declare (ignore depth))
  (format stream "~a" (ignore-errors (STN-name STN))))


;;;(defun STN-events (G)
;;;  (error "Under construction"))
;;;
;;;(defun STN-start (G)
;;;  (error "Under construction"))
;;;
;;;(defun STN-queue (G)
;;;  (error "Under construction"))

(defvar *default-stn* nil)

(defun new-STN (&optional (name (gensym "STN-"))
                          (start-name 'start))
  (let ((stn (make-STN :name name)))
    (setf (STN-start STN)
      (new-event start-name STN))
    (setq *default-stn* stn)
    stn))

(new-STN 'DEFAULT-STN 'start)

(defun STN-consistency-checked! (STN)
  (setf (STN-consistency-checked? STN) 't))

(defun STN-consistency-not-checked! (STN)
  (setf (STN-consistency-checked? STN) 'nil))

;;; *** STN Event ***

(defstruct (Event
            (:print-function print-event))

  "Event of a Simple Temporal Network"

  (name)
  (successors '())
  (predecessors '())
  (ub +infinity+)
  (ub-support +unknown+)
  (ub-visited? nil))

(defun print-event (event stream depth)

  (declare (ignore depth))
  (format stream "~a" (ignore-errors (event-name event))))

(defun new-event (&optional (name (gensym "E-"))
                            (stn *default-stn*))
  (let ((e (make-event :name name)))
    (push e (stn-events STN))
    e))

;;;(defun event-ub (event)
;;;  (error "Under construction"))

;;;(defun event-successors (event)
;;;  (error "Under construction"))

;;;(defun event-ub-support (event)
;;;  (error "Under construction"))

;;;(defun event-ub-visited? (event)
;;;  (error "Under construction"))

(defun event-ub-visited! (event)
  (setf (event-ub-visited? event) 't))

(defun event-not-ub-visited! (event)
  (setf (event-ub-visited? event) 'nil))

(defun event-ub-useless? (s)
  (and (eql (event-ub s)
            +infinity+)
       (eql (event-ub-support s)
            +unknown+)))

;;;{03}   d(s) := infinity;
;;;{04}   p(s) := unknown;
;;;{04a}  v(s) := false;
(defun event-ub-initialize! (event)
  (setf (event-ub event)
    +infinity+)
  (setf (event-ub-support event)
    +unknown+)
  (event-not-ub-visited! event))

;;;{05} d(sstart) := 0;
;;;{05a} v(sstart) := false;
(defun start-ub-initialize! (start)
  (setf (event-ub start) 0)
  (setf (event-ub-support start)
    +unknown+)
  (event-ub-visited! start))

;;; *** STN Arc Cost ***

(defmacro stn-arc-cost (x y STN)
  `(gethash (list ,x ,y)
            (STN-arc-cost-ht ,STN)))

(defun STN-new-arc! (x y ub STN)
  (push y (event-successors x))
  (push x (event-predecessors y))
  (STN-modify-arc! x y ub STN))

;;; *** STN Constraint ***

(defun new-constraint! (x y l u
                        &optional (STN *default-STN*))

  "Change the bounds [l,u] of simple temporal
    constraint between x and y."

  (stn-new-arc! y x (b- l) STN)
  (stn-new-arc! x y u STN))

;;;The first three routines compute shortest path values and consistency
;;;of the initial graph.

;;;void
;;;Initialize()
;;;
;;; // Set shortest path length for all s but start to infinity.
;;;
;;; // Q - a LIFO Queue
;;; // d(s) - length of shortest path found from sstart to s.
;;; // p(s) - next to last vertex on shortest path from sstart to s.
;;; // v(s) - vertex has been previously visited (relaxed).
;;;
;;;{01} Q := {};
;;;{02} for all s in V(G)
;;;{03}   d(s) := infinity;
;;;{04}   p(s) := unknown;
;;;{04a}  v(s) := false;
;;;{05} d(sstart) := 0;
;;;{05a} v(sstart) := false;
;;;{06} Q.insert(sstart);

(defun STN-initialize! (STN)

  "Initialize upper bounds of event times for STN."

  (STN-consistency-not-checked! STN)
  (let ((Q (STN-queue STN))
        (start (STN-start STN)))
    (queue-initialize! Q)
    (dolist (e (STN-events STN))
      (event-ub-initialize! e))
    (start-ub-initialize! start)
    (queue-insert! start Q)))

;;;Conflict
;;;CheckTemporalConsistency()
;;;
;;;// Determine new shortest paths and check consistency,
;;;// by propagating changes of all vertices on queue.
;;;// Returns conflict if inconsistent, or {} if consistent.
;;;
;;;{07} while !Q.empty()
;;;{08}   u = Q.pop();
;;;{09}   for v in Succ(u)
;;;{10}     dval = Update(u,v);
;;;
;;;{11}     if(dval) < 0
;;;{12}       if (CompletedCycle(v))
;;;{12b}         return ExtractConf(v, {});
;;;
;;;{13} return {};

(defun check-temporal-consistency (STN)

  "Returns nil if STN is consistent, and a conflict otherwise.
   A conflict is a list of events that form a negative cycle.

  Determines updated upper bounds on events to determine
  consistency."


  (STN-consistency-checked! STN)
  (loop with Q = (stn-queue STN)
      with new-ub-v = nil
      until (queue-empty? Q)
      for u = (queue-pop Q)
      for conflict =
        (dolist (v (event-successors u))
          (setq new-ub-v (STN-update u v STN))
          (when (and (b> 0 new-ub-v)
                     (completed-cycle? v))
            (return (extract-conflict v))))
      unless (null conflict)
      return conflict
      finally (return '())))

;;;value
;;;Update(x,y)
;;;
;;;  // Relax edge x -> y and propagate
;;;  // successors if d(y) changes.
;;;
;;;{14} if ( d(y) > d(x) + c(x,y))
;;;{15}   d(y) := d(x) + c(x,y);
;;;{16}   p(y) := x;
;;;{17}   Q.insert(y);
;;;{18} return d(y);

(defun STN-update (x y STN)

  "Relax edge x -> y and propagate
   successors if d(y) changes."

  (let* ((y-ub (event-ub y))
         (x-ub (event-ub x))
         (xy-cost (stn-arc-cost x y STN))
         (new-y-ub (b+ x-ub xy-cost)))
    (when (b> y-ub new-y-ub)
      (setf (event-ub y) new-y-ub)
      (setf (event-ub-support y) x)
      (queue-insert! y (stn-queue stn))
      (format t "~%Relax ~a->~a: ~a = ~a -> ~a = ~a + ~a"
              x y y y-ub new-y-ub x-ub xy-cost)))
  (event-ub y))

;;;The next two routines detect inconsistency and extract a conflict.

;;;Boolean
;;;CompletedCycle(v)
;;;
;;;  // Returns True if v closes a negative cycle,
;;;  // else return False.
;;;
;;;{21} if v(v) = true;
;;;      // The support of v closes a negative loop
;;;{22}   return true;
;;;
;;;{23} else
;;;      // mark as visited
;;;{24}   v(v)= true;
;;;{25}   return false;

(defun completed-cycle? (v)

  "Returns True if v closes a negative cycle,
   else return nil."

  (cond ((event-ub-visited? v)
         ;; The support of v closes a negative loop
         'T)

        (:otherwise
         ;; mark as visited
         (event-ub-visited! v)
         nil)))

;;;Conflict
;;;ExtractConflict(c,L)
;;;
;;; // Returns a conflict, a set of vertices
;;; // that form a negative loop.
;;; // c is a vertex in a negative loop and
;;; // l is a list of successor vertices of c
;;; //   in that loop.
;;;
;;;{19} if L.contains(c)
;;;       // Collected all vertices in the loop.
;;;{20}   return L;
;;;
;;;{21} else
;;;       // Continue collecting.
;;;{22}   L.add(c);
;;;{23}   ExtractConflict(p(c),L);

(defun extract-conflict (c &optional (L '()))

  "Returns a conflict, a set of vertices
   that form a negative loop.
   c is a vertex in a negative loop and
   l is a list of successor vertices of c
   in that loop."

  (cond ((member c L)
         ;;Collected all vertices in the loop.
         L)

        (:otherwise
         ;; Continue collecting.
         (push c L)
         (extract-conflict (event-ub-support c) L))))


;;;The next two routines remove an inconsistency, in preparation for
;;; modifying a constraint, and modifies constraints.

;;;updateITCwithNegativeCycle(set<Node> neg_cycle)
;;;
;;;  // Removes a negative cycle and its effects,
;;;  // and sets up propagation to check consistency.
;;;
;;;{53} set<Node> nodes_reset = {};
;;;{54} for all n in neg_cycle
;;;       // Reset every node in the cycle and their successors.
;;;{55}   d(n) := infinity;
;;;{56}   p(n) := unknown;
;;;{56a}  v(n) := false;
;;;{57}   nodes_reset.insert(n)
;;;{58}   for all m in InvalidateSupports(n)
;;;{58a}    nodes_reset.insert(m);
;;;{58b}    v(m) = false;
;;;
;;;  // Try resupporting all reset nodes.
;;;{59} InsertParents( nodes_reset );

(defun update-STN-with-negative-cycle (neg-cycle STN)

  "Removes a negative cycle and its effects,
   and sets up propagation to check consistency."

  (let ((nodes-reset '()))
    (loop for n in neg-cycle
                   ;; Reset every node in the cycle and their successors.
        do (event-ub-initialize! n)
           (push n nodes-reset)
           (loop for m in (invalidate-support n STN)
               do (push m nodes-reset)
                  (event-not-ub-visited! m)))

    ;; Try resupporting all reset nodes.
    (insert-parents! nodes-reset STN)))

;;;void
;;;ModifyConstraint(x,y,l,u)
;;;
;;;   // Change the bounds [l,u] of simple temporal
;;;   // constraint between x and y.
;;;
;;;{24} ModifyArc(arc(y,x),-l)
;;;{25} ModifyArc(arc(x,y),u)

(defun modify-constraint! (x y l u STN)

  "Change the bounds [l,u] of simple temporal
    constraint between x and y."

  (STN-modify-arc! y x (b- l) STN)
  (STN-modify-arc! x y u STN))

;;;Void
;;;ModifyArc(arc,c)
;;;
;;;  // Change to c the edge weight of arc,
;;;  // and queue relevant vertices for update.
;;;
;;;{26} setCost(arc,c);
;;;{27} if (d(arc.head) > d(arc.tail) + c)
;;;       // Change improves shortest path
;;;       // Update and propagate.
;;;
;;;{28}   d(arc.head) := d(arc.tail) + c;
;;;{29}   p(arc.head) := arc.tail;
;;;{30}   Q.Insert(arc.head);
;;;
;;;{31} elseif (d(arc.head) < d(arc.tail) + c
;;;            AND (p(arc.head) == arc.tail))
;;;       // Change worsens shortest path,
;;;       // Reset value.
;;;
;;;{32}   d(arc.head) := infinity;
;;;{33}   p(arc.head) := unknown;
;;;
;;;       // Reset consequences.
;;;{34}   set<Node> nodes_reset = {};
;;;{35}   nodes_reset.insert(arc.head);
;;;{36}   for all n in InvalidateSupports(arc.head)
;;;{36}     nodes_reset.insert(n)
;;;
;;;       // Setup to resupport.
;;;{37}   InsertParents(nodes_reset)

(defun STN-modify-arc! (x y ub STN)

  " Change to ub the edge weight of arc,
   and queue relevant vertices for update."

  (setf (STN-arc-cost x y STN) ub)
  (when (STN-consistency-checked? STN)
    ;; Only perform incremental update if
    ;; consistency already checked at least once.

    (let* ((x-ub (event-ub x))
           (y-ub (event-ub y))
           (r-y-ub (b+ x-ub ub)))
    (cond ((b> y-ub r-y-ub)
           ;; Change improves shortest path
           ;; Update and propagate.

           (setf (event-ub y) r-y-ub)
           (setf (event-ub-support y) x)
           (queue-insert! y (STN-queue STN)))

          ((and (b> r-y-ub y-ub)
                (eql (event-ub-support y)
                     x))
           ;; Change worsens shortest path,
           ;; Reset value.

           (event-ub-initialize! y)

           ;; Reset consequences.
           (let ((nodes-reset '()))
             (push y nodes-reset)
             (loop for n in (invalidate-support y STN)
                 do (push n  nodes-reset))

             ;; Setup to resupport.
             (insert-parents! nodes-reset STN)))))))

;;;The next two routines implement an arc weight change, by
;;;removing support and setting up propagation, as appropriate.

;;;set<Node>
;;;InvalidateSupports(Node n)
;;;
;;;  // Remove n as a support for any s,
;;;  // and queue s's predecessors for resupport.
;;;  // Returns list of nodes whose d and p values
;;;  // have been reset.
;;;
;;;{42} set<Node> nodes_reset = {};
;;;{43} for all s in Succ(n)
;;;{44}   if( p(s) == n )
;;;         // Successor s is supported by n
;;;         // since n reset, reset s as well.
;;;
;;;{45}     if( s == sstart )
;;;{46}       d(s) := 0;
;;;{47}       for all t in InvalidateSupports(s)
;;;{47a}        nodes_reset.insert(t);
;;;
;;;{48}     elseif( d(s) != infinity OR p(s) != unknown )
;;;{49}       d(s) := infinity;
;;;{50}       p(s) := unknown;
;;;{51}       for all t in InvalidateSupports(s)
;;;{51a}        nodes_reset.insert(t);
;;;
;;;{52} return nodes_reset;

(defun invalidate-support (n STN)

  "Remove n as a support for any s,
   and queue s's predecessors for resupport.
   Returns list of nodes whose d and p values
   have been reset."

  (loop with nodes-reset = '()
      for s in (event-successors n)
      when (eql (event-ub-support s)
                n)
           ;; Successor s is supported by n
           ;; since n reset, reset s as well.

      do (cond ((eql s (STN-start STN))
                (start-ub-initialize! s)
                (loop for u in (invalidate-support s STN)
                    do (push u nodes-reset)))
               ((not (event-ub-useless? s))
                (event-ub-initialize! s)
                (loop for u in (invalidate-support s STN)
                    do (push u nodes-reset)))
               (:otherwise nil))
      finally (return nodes-reset)))

;;;void
;;;InsertParents(set<Node> reset_nodes)
;;;
;;;  // rest_nodes lost their support, queue parents
;;;  // to resupport.
;;;
;;;
;;;{38} for all n in reset_nodes
;;;{39}   for all m in Pred(n)
;;;{40}     if( d(n) != infinity || p(s) != unknown )
;;;{41}       Q.Insert(m);

;;; Check:
;;; o L40, changed d(n), p(s) to d(m),p(m).
;;; o Should only need to check if unbounded,
;;;   not if unsupported, yes?
;;;   Unsupported but bounded should be an error.
(defun insert-parents! (reset-nodes STN)

  "Rest_nodes lost their support, queue parents
   to resupport."
  (loop for n in reset-nodes
      do (loop for m in (event-predecessors n)
             unless (event-ub-useless? m)
             do (queue-insert! m (STN-queue STN)))))

(defun test1 ()
  (declare (special *stn*))
  (setq *stn* (new-stn 'test1 'start))
  (let ((e1 (new-event 'e1 *stn*))
        (e2 (new-event 'e2 *stn*))
        (e3 (new-event 'e3 *stn*))
        (conflict '()))
    (new-constraint! (stn-start *stn*) e1 0 0 *stn*)
    (new-constraint! e1 e2 4 5 *stn*)
    (new-constraint! e2 e3 4 5 *stn*)
    (new-constraint! e1 e3 4 5 *stn*)
    (stn-initialize! *stn*)
    (setq conflict (check-temporal-consistency *stn*))
    (if (null conflict)
        (format t "~% Consistent.")
      (format t "~% InConsistent: conflict = ~a"
              conflict))
    (print-stn *stn*)
    (update-STN-with-negative-cycle conflict *stn*)
    (modify-constraint! e1 e3 0 20 *stn*)
    (setq conflict (check-temporal-consistency *stn*))
    (if (null conflict)
        (format t "~% Consistent.")
      (format t "~% InConsistent: conflict = ~a"
              conflict))
    (print-stn *stn*)))
