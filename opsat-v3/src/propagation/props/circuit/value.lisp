(uiop:define-package #:opsat-v3/propagation/props/circuit/value
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:opsat-v3/propagation/props/all-diff/value
          #:alexandria
          #:iterate
          #:anaphora)
  (:import-from #:odo))

(in-package #:opsat-v3/propagation/props/circuit/value)

(defsection @opsat-v3-dev/propagation/props/circuit/value (:title "Circuit value propagator")
  (make-circuit-value-propagator function))

;;; Propagator

(define-propagator circuit-value
  (vars nil :type :variable-vector
        :read-only t)
  (all-diff-vars nil :type :variable-vector)
  (sparse-vector-indices nil :type :constant-vector))

;; Path: add with starts and ends in struct
;;       starts[i] and ends[i] are the start(int) and path(int) of path i
;; Algorithms: creat dummy link from ends[i+1] to starts[i]. ends[0] to starts[n-1]
;;       1. insert starts[i] into the domatin of var(ends[i+1])
;;       2. finally delete these value

(define-propagation-method (circuit-value) ()
  "Circuit Constraint Propagator: guarantee each point visited once.
Peter Stucky's paper 'Explaning Circuit Propagation' introduces three
circuit algorithms: [check], [prevent], [scc]. circuit-check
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
              ;; If we terminated because we found head again, then we
              ;; have ourselves a proper loop. Make sure it includes
              ;; *every* variable
              (cond
                ((eq next head)
                 ;; If we terminated because we found head again, then we
                 ;; have ourselves a proper loop. Make sure it includes
                 ;; *every* variable
                 (unless (= (length this-path) (xlength -vars-))
                   (fail)))
                ((member next heads)
                 ;; We found another head. Remove that head and replace it
                 ;; with this one.
                 (setf heads (nsubstitute head next heads)))
                ((member next vars-in-paths)
                 ;; We found a non proper loop. Fail!
                 (fail))))
         (push head vars-in-paths)))
  nil)


(defun make-circuit-value-propagator (vars sparse-vector-indices)
  (unless (every (lambda (v)
                   (eql (var-base/active-p v) t))
                 vars)
    (error "Circuit/value can't handle conditional variables"))
  (make-circuit-value :vars vars
                      :all-diff-vars vars
                      :sparse-vector-indices sparse-vector-indices))

(define-propagator-subscriber ((p circuit-value))
  (iter (for var :in-opsat-v3-xvector -vars-)
        (subscribe! -constraint-system- var p :value)))
