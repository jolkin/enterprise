(in-package :ITC)

;;; This file provides edge filtering for reducing an STN to dispatchable form.

;;; ***********************************************************************
;;;
;;;                Filter STN
;;;
;;; ***********************************************************************

(defgeneric stn-filtering! (stn)
  (:documentation
   "Implements the STN filtering algorithm as given in John Stedl's thesis.
    Acutally removes any edges not needed to correctly dispatch the STN."))

(defmethod stn-filtering! ((stn stn))
  "Implements the STN filtering algorithm as given in John Stedl's thesis.
   Acutally removes any edges not needed to correctly dispatch the STN."
  (let ((to-delete nil))
    (let ((events (stn-events stn)))
      ;; Fix Delete when tests pass.
      ;; (with-slots (events) stn)
      (loop for i in events
            ;;step through every event
            ;;Use two for loops to step through all pairs of intersecting edges
            ;;for this event but do not repeat with the reverse order.
            do (loop for edge-source in (list (event-predecessors i) (event-successors i))
                     do (loop for j in edge-source
                              for j-count from 1
                              do (loop for k in (split-after j-count edge-source)
                                       ;;avoid dupes by only doing the later part
                                       ;;For this pair of edges, see if either should be deleted
                                       do (when (not (eql j k))
                                            (let* ((j-dom-k (and ;;(null (member k to-delete))
                                                             (edge-dominated? j k stn))) ;;check whether either/both edge dominates the other
                                                   (k-dom-j (and ;;(null (member j to-delete))
                                                             (edge-dominated? k j stn))))

                                              (cond ((and j-dom-k k-dom-j (null (member k to-delete)))
                                                     (push j to-delete)) ;;if both are dominated, pick one

                                                    ((and j-dom-k k-dom-j (null (member j to-delete)))
                                                     (push k to-delete))
                                                    (j-dom-k (push j to-delete)) ;;else push the dominated on on - don't worry about dupes
                                                    (k-dom-j (push k to-delete))))))))))

    (setf to-delete (remove-duplicates to-delete)) ;now go back and remove all the duplicates

    (loop for i in to-delete            ;now remove each one
       do (remove-d-edge! i))))


;;; ***********************************************************************
;;;
;;;                Utilities
;;;
;;; ***********************************************************************

;;;Utilities from http://www.ic.unicamp.br/~meidanis/courses/mc336/2006s2/funcional/L-99_Ninety-Nine_Lisp_Problems.html
(defun split (pos org-list &optional (ini 0))
  (if (> pos ini)
      (cons (car org-list) (split pos (cdr org-list) (+ ini 1)))))

(defun split-after (pos org-list &optional (ini 0))
  (if (> pos ini)
      (split-after pos (cdr org-list) (+ ini 1))
      org-list))


;;; ***********************************************************************
;;;
;;;                Comparing D- Edges
;;;
;;; ***********************************************************************

(defgeneric d-edge-comparable? (x y)
  (:documentation
   "Returns T iff d-edges X and Y are comparable."))

(defmethod d-edge-comparable? ((x d-edge) (y d-edge))
  t)

(defgeneric edge-dominated? (x y stn)
  (:documentation
   "Tests if x is dominated by y as edges of an STN according to
    the algorithm in John Stedl's thesis."))

(defmethod edge-dominated? ((x d-edge) (y d-edge) (stn stn))
  "Tests if x is dominated by y as edges of an STN according to
   the algorithm in John Stedl's thesis."

  ;;If the edges aren't comparable, they can't be dominated.
  (if (not (d-edge-comparable? x y))
      (return-from edge-dominated? nil))

  (let* ((dominated? nil)
         (dx (d-edge-ub x))
         (dy (d-edge-ub y)))
    ;;test for upper domination
    (when (not (eql (d-edge-start x) (d-edge-start y)))
      (let* (;;grab the weight of the third edge of triangle
             (event-pair  (get-event-pair (d-edge-start x) (d-edge-start y) stn ))
             (dxy (find-event-pair-max-value-matching-d-edge event-pair x)))
        (when (and (bound? dxy) (b> dy 0) (b> dx 0) ;(d-edge-upper-bound? x) (d-edge-upper-bound? y) ;non-negative
                   (b= dx (b+ dxy dy)))
          ;; (format t "dominated 1: ~a ~a ~a~%" x y (find-event-pair-max-d-edge-matching-d-edge event-pair x))
          (assert (and (b>= dy 0) (b>= dx 0)) (dx dy) "A negative upper bound?")
          ;; (format t "upper domination found: ~a by ~a and ~a ~%" x y dxy)
          (setf dominated? t))
        ;; NOTE: The following is before  )
        ;; (format t "up dom:~a ~a ~a~%" x y dxy)
        (unless dominated?)))
    ;; NOTE: The following is before  )))
    ;; (format t "not upper dominated: ~a by ~a ~a~%" x y dxy)

    (when (not dominated?)             ;only keep going if not already dominated
      ;;test for lower domination
      (when (not (eql (d-edge-end y) (d-edge-end x)))
        (let* ((event-pair  (get-event-pair (d-edge-end y) (d-edge-end x) stn )) ;grab the weight of the third edge of triangle
               (dxy (find-event-pair-max-value-matching-d-edge event-pair x)))
          (when (and (bound? dxy) ;(d-edge-lower-bound? x) (d-edge-lower-bound? y)
                     (b> 0 dx) (b> 0 dy) (b= dx (b+ dxy dy))) ;stricly negative
                                        ;(format t "lower domination found: ~a by ~a and ~a ~%" x y dxy)
            (setf dominated? t))
          ;; NOTE: before  )
          ;;          (format t "dominated 2: ~a ~a ~a~%" x y (find-event-pair-max-d-edge-matching-d-edge event-pair x))
          ;;          (format t "low dom:~a ~a ~a~%" x y dxy)
          (unless dominated?))))
    ;; NOTE: before   ))))
    ;;        (format t "not lower dominated: ~a by ~a ~a~%" x y dxy)

    (when dominated?
      (debug-print-for :cdtn t "Dominated: ~a by ~a" x y))


    dominated?))
