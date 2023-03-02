(in-package #:pike)

;; Odo to Pike
;; * Bayes Net
(defun odo-bn->pike-bn (odo-bn &optional pike-ss)
  "Converts an Odo Bayesian Network into a Pike Bayesian Network."
  (unless pike-ss
    (setf pike-ss (add-odo-vars-to-pike-ss (odo:scope odo-bn) (make-state-space-bits))))

  (make-instance 'bayesian-network
                 :cpts (mapcar #'(lambda (x) (odo-cpt->pike-cpt x pike-ss)) (odo:cpts odo-bn))))

;; * CPT
(defun odo-cpt->pike-cpt (odo-cpt &optional pike-ss)
  "Converts an Odo CPT into a Pike CPT. When `PIKE-SS` is supplied, it
is used as a backing state space to search for variables. If not, an
auxiliary state space is created (so as to not duplicate variables."
  (let ((entries (make-hash-table :test #'equal)))
    (unless pike-ss
      (setf pike-ss (make-state-space-bits))
      (setf pike-ss (add-odo-vars-to-pike-ss (cons (odo:query-variable odo-cpt) (copy-list (odo:parents odo-cpt))) pike-ss)))

    (dolist (entry (odo:cpt-list odo-cpt))
      (setf (gethash (list* (first entry) (second entry)) entries) (third entry)))

    (make-instance 'conditional-probability-table
                   :variable (get-odo-var-from-pike-ss (odo:query-variable odo-cpt) pike-ss)
                   :parents (mapcar #'(lambda (x) (get-odo-var-from-pike-ss x pike-ss)) (odo:parents odo-cpt))
                   :entries entries
                   :sum-error-threshold (odo:sum-error-threshold odo-cpt))))

;; * Influence Diagram
(defun odo-id->pike-id (odo-id &optional pike-ss)
  "Converts an Odo Influence Diagram into a Pike Influence Diagram."
  (let ((pike-ias '()))
    ;; When the optional state space is not specified, create one with the vars from the influence diagram
    (unless pike-ss
      (setf pike-ss (add-odo-vars-to-pike-ss (odo:scope odo-id) (make-state-space-bits))))

    ;; Get the information arcs
    (dolist (arc (odo:information-arcs odo-id))
      (push (mapcar
             #'(lambda (x) (find-variable pike-ss (decision-variable-name (odo-var->pike-var x))))
             arc)
            pike-ias))

    (make-instance 'influence-diagram
                   :all-variables (state-space-bits-variables pike-ss)
                   :information-arcs pike-ias
                   :cpts (mapcar #'(lambda (x) (odo-cpt->pike-cpt x pike-ss)) (odo:cpts odo-id)))))



;; Pike to Odo
(defun pike-bayes-net->odo-bayes-net (pike-bn)
  "Converts a Pike Bayesian Network to an equivalent Odo Bayesian
  Network."
  (error "pike-bn->odo-bn is not yet implemented!"))


(defun pike-cpt->odo-cpt (pike-cpt)
  "Converts a Pike CPT to an equivalent Odo CPT."
  (error "pike-cpt->odo-cpt is not yet implemented!"))

(defun pike-id->odo-id (pike-id)
  "Converts a Pike Influence Diagram to an equivalent Odo Influence
Diagram."
  (error "pike-id->odo-id is not yet implemented!"))
