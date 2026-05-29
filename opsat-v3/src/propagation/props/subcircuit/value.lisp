(uiop:define-package #:opsat-v3/propagation/props/subcircuit/value
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:opsat-v3/propagation/props/all-diff/value
          #:alexandria
          #:anaphora
          #:iterate)
  (:import-from #:odo))

(in-package #:opsat-v3/propagation/props/subcircuit/value)

(defsection @opsat-v3-dev/propagation/props/subcircuit/value (:title "Subcircuit value propagator")
  (make-subcircuit-value-propagator function))

;;; Propagator

(define-propagator subcircuit-value
    (vars nil :type :variable-vector
              :read-only t)
  (all-diff-vars nil :type :variable-vector)
  (sparse-vector-indices nil :type :constant-vector))

;; Path: add with starts and ends in struct
;;       starts[i] and ends[i] are the start(int) and path(int) of path i
;; Algorithms: creat dummy link from ends[i+1] to starts[i]. ends[0] to starts[n-1]
;;       1. insert starts[i] into the domatin of var(ends[i+1])
;;       2. finally delete these value

(define-propagation-method (subcircuit-value) ()
  "Subcircuit Constraint Propagator: guarantee each point visited once.
Peter Stucky's paper 'Explaning Subcircuit Propagation' introduces three
subcircuit algorithms: [check], [prevent], [scc]. subcircuit-value
implements [check]."
  (all-diff-value-propagate! -all-diff-vars-)
  (let ((vars-not-examined (copy-xvector -vars- :unbox t))
        (vars-in-paths nil)
        (heads nil))
    (loop
      ;; First, find a variable that is assigned.
      :for head := (find-if #'odo:assigned-p vars-not-examined)
      ;; Bail out if we can't find a new head.
      :while head
      :do
         ;; Remove the head from the vars-not-examined list.
         (deletef vars-not-examined head)
         ;; Add the head to our list of heads
         (push head heads)
         ;; Now, follow the pointers until we get to an unassigned
         ;; variable or find a loop.
         (loop
           :for next-val := (odo:assigned-value head) :then (odo:assigned-value next)
           :for next-idx := (position next-val -sparse-vector-indices- :test #'=)
           :for next := (xref -vars- next-idx)
           :collect next :into this-path
           :do
              (deletef vars-not-examined next)
              ;; Go until we find a head, an unassigned variable, or
              ;; otherwise visited variable.
           :until (or (member next heads)
                      (member next vars-in-paths)
                      (not (odo:assigned-p next)))
           :do
              (push next vars-in-paths)
           :finally
              ;; If we terminated because we found head again,
              (cond
                ((eq next head)
                 ;; If the found path is not a loop on one vertex
                 ;; Let other vertices beyond this circuit point to themselves
                 (unless (= (length this-path) 1)
                   (iter
                     (for var :in-opsat-v3-xvector -vars-)
                     (when (not (or (member var this-path) (eq var head)))
                       (assert! var := (aref -sparse-vector-indices- (xposition var -vars-)))))))
                ((member next heads)
                 ;; We found another head. Remove that head and replace it
                 ;; with this one.
                 (setf heads (nsubstitute head next heads)))
                ((member next vars-in-paths)
                 ;; We found a non proper loop. Fail!
                 (fail))))
         (push head vars-in-paths)))
  nil)

(defun make-subcircuit-value-propagator (vars sparse-vector-indices)
  (unless (every (lambda (v)
                   (eql (var-base/active-p v) t))
                 vars)
    (error "subcircuit/value can't handle conditional vars"))
  (make-subcircuit-value :vars vars
                         :all-diff-vars vars
                         :sparse-vector-indices sparse-vector-indices))

(define-propagator-subscriber ((p subcircuit-value))
  (iter (for var :in-opsat-v3-xvector -vars-)
        (subscribe! -constraint-system- var p :value)))
