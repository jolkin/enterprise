(in-package #:pike)

(defun odo->pike (&key odo-csp odo-cc odo-bn
                    variable-total-ordering
                    (causal-link-support-variable-orderings (make-hash-table)))
  "Takes in an Odo CSP, Chance-Constraint, Bayesian Network, variable
ordering, and causal link support variable orderings. Performs the
following operations:

+ Creates an Odo Problem with the given data
+ Converts variables and constraints to their Riker equivalents
  - Compiles out conditional variables
  - Modifies the Bayesian Network into an influence diagram with the appropriate guards and constraints
+ Initializes a WMC BDD Constraint Knowledge Base with the appropriate information
+ Processes the constraints into the CKB
  - Stores weights
  - Encodes the BDD as a WMC problem and creates appropriate variables using ENC1 algorithm
  - Calculates the REDALERT variable ordering for all the variables
  - Gets the variable constraints
  - Takes the conjunction of all constraints
  - Initializes an influence diagram for inference.

+ Returns the resultant node from the CKB (top node)"
  (let (odo-problem ckb)
    (setf odo-problem (make-instance 'odo-problem
                                     :odo-csp odo-csp
                                     :odo-cc odo-cc
                                     :odo-bn odo-bn
                                     :variable-total-ordering variable-total-ordering
                                     :causal-link-support-variable-orderings causal-link-support-variable-orderings))
    (setf ckb (initialize-constraint-knowledge-base odo-problem))
    (process-constraints ckb)
    (pike::node-correct ckb)))


;; Encoding a full problem
(defclass odo-problem ()
  ((odo-csp
    :initarg :odo-csp
    :accessor odo-problem-csp)
   (odo-cc
    :initarg :odo-cc
    :accessor odo-problem-cc)
   (odo-bn
    :initarg :odo-bn
    :accessor odo-problem-bn)
   (variable-total-ordering
    :initarg :variable-total-ordering
    :accessor variable-total-ordering
    :initform nil)
   (causal-link-support-variable-orderings
    :initarg :causal-link-support-variable-orderings
    :accessor causal-link-support-variable-orderings
    :initform nil))
  (:documentation "Internal class representing an Odo problem. This is
  used for specializing for `INITIALIZE-CONSTRAINT-KNOWLEDGE-BASE`."))

(defmethod initialize-constraint-knowledge-base ((odo-problem odo-problem))
  (with-accessors ((csp odo-problem-csp)
                   (cc odo-problem-cc)
                   (bn odo-problem-bn)
                   (total-order variable-total-ordering)
                   (cl-order causal-link-support-variable-orderings)) odo-problem

    ;; Convert the Odo CSP to Pike State Space and list of constraints
    (multiple-value-bind (constraints pike-ss) (odo-csp->pike-ss-and-constraints csp)
      ;; Make the choice variable guards
      ;; i.e., if active_R1 and R1 are present in a problem, then active_R1 should guard R1
      (let ((guards (make-choice-variable-guards pike-ss))
            ckb)

        (setf ckb (make-instance 'constraint-knowledge-base-cc-wmc-bdd
                                 :ss pike-ss
                                 :chance-constraint (odo-cc->pike-cc cc)
                                 :bayesian-network (pike::compile-bayesian-network-to-influence-diagram
                                                    (odo-bn->pike-bn bn pike-ss) pike-ss guards)
                                 :variable-total-ordering (mapcar #'(lambda (x) (find-variable pike-ss
                                                                                               (string (odo:name x)))) total-order)
                                 :causal-link-support-variable-orderings cl-order
                                 :choice-variable-guards guards))
        (dolist (c constraints)
          (format t "Adding constraint ~a~%" c)
          (add-constraint! ckb c))
        ckb))))

(defun make-choice-variable-guards (pike-ss)
  (let ((choice-variable-guards (make-hash-table :test #'eql)))
    (dolist (var (state-space-bits-variables pike-ss))
      (when (search "active" (decision-variable-name var))
        (let* ((var-name (decision-variable-name var))
               (pos (search "_" var-name :test #'equal))
               (child-name (subseq var-name (+ 1 pos)))
               (child (find-variable pike-ss child-name)))
          ;; HT of guarded variable -> assignment(guard="y")
          (setf (gethash child choice-variable-guards) (list (make-instance 'decision-variable-assignment
                                                                            :value "y"
                                                                            :variable var))))))
    choice-variable-guards))
