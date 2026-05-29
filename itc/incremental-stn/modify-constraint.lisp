;;; -*- Mode:Common-Lisp; Package:ITC; Base:10 -*-

;;; Copyright (c) 2008-2010 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :ITC)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;
;; Functions for modifying ITC constraints
;;
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;



(defun modify-constraint! (itc-constraint l u STN)

  "Change the bounds [l,u] of simple temporal
    constraint between x and y."

  (setf (stc-lb itc-constraint) l)
  (setf (stc-ub itc-constraint) u)

  (loop for d-edge in (stc-d-edges itc-constraint) do

       (if (d-edge-lower-bound? d-edge)
           (STN-modify-arc! d-edge (b- l) STN)
           (STN-modify-arc! d-edge u STN))))

(defun STN-modify-arc! (d-edge ub STN)

  " Change to ub the edge weight of arc,
   and queue relevant vertices for update."

  (setf (d-edge-ub d-edge) ub)
  (setf (d-edge-initial-ub d-edge) ub)


  (when (STN-ub-consistency-checked? STN)
    ;; Only perform incremental update if
    ;; consistency already checked at least once.

    (let ((x (d-edge-start d-edge))
          (y (d-edge-end d-edge)))

;;; (let* ((x-ub (event-ub x))
;;;          (y-ub (event-ub y))
;;;          (r-y-ub (b+ x-ub ub))
;;;        )

        ;; (format t "x-ub: ~A; y-ub: ~A; r-y-ub: ~A ~%" x-ub y-ub r-y-ub)

        ;; (cond ((b> y-ub r-y-ub)
        ;;     ;; Change improves shortest path
        ;;     ;; Update and propagate.

        ;;     (format t "Improving ~A-~A:~A~%" x y ub)

        ;;     (setf (event-ub y) r-y-ub)
        ;;     (setf (event-ub-support y) x)
        ;;     (queue-insert! y (STN-ub-queue STN)))

        ;;    ((and (b> r-y-u4444b y-ub)
        ;;          (eql (event-ub-support y)
        ;;               x))
        ;;     ;; Change worsens shortest path,
        ;;     ;; Reset value.
        ;;     (format t "Worsening ~A-~A:~A~%" x y ub)

        ;;     (event-ub-initialize! y)

        ;;     ;; Reset consequences.
        ;;     (let ((nodes-reset '()))
        ;;       (push y nodes-reset)
        ;;       (loop for n in (invalidate-support y STN)
        ;;          do (push n nodes-reset))

        ;;       ;; Setup to resupport.
        ;;       (insert-parents! nodes-reset STN))
        ;;     ))


        (let ((event-pair (find-event-pair x y STN)))

          (when (null event-pair)

            (error "An event pair object doesn't exist for d-edge ~a"
                   d-edge))

          (queue-changed-event-pair! event-pair STN)))))
;; NOTE: The following is before the last )))
;; )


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


(defun insert-parents! (reset-nodes STN)

  "Rest_nodes lost their support, queue parents
   to resupport."
  (loop for n in reset-nodes
      do (loop for m in (event-predecessors n)
             unless (event-ub-useless? m)
             do (queue-insert! m (STN-ub-queue STN)))))

(defmacro stn-arc-cost (x y STN)
  `(gethash (list ,x ,y)
            (STN-arc-cost-ht ,STN)))
