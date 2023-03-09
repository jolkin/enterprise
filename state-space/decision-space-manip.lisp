(in-package :state-space)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Ordering Decision Variable Domains
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod variable-order-domain!
	((decision-space decision-space)
	 (variable decision-variable))

  "Destructively places VARIABLE's list of domain assignments 
   in best first order, according to the current cost-order 
   function of DECISION-SPACE.  Updates VARIABLE's best assignment 
   based on this ordering."
   
  (let ((order-fn (decision-space-cost-order-function decision-space)))
	(unless (null order-fn)
	  ;; Leave unordered if no order function.
	  (let* ((domain (state-variable-domain variable))
			 (sorted-domain 
			  (sort domain order-fn :key #'decision-assignment-cost))
			 (best-assignment (first sorted-domain)))

		;; Destructively modifies the list of assignments denoting
		;; variable-domain.  This is okay, since make-decision-variable-
		;; domain creates a new list of assignments.
		(setf (state-variable-domain variable) sorted-domain)
		(setf (decision-variable-best-assignment variable) best-assignment)
		T))))

(defmethod variable-ordered-domain 
	((variable state-variable))

  "Returns' VARIABLE's domain as a list of assignments
   that is sorted from most to least preferred assignment
   to split on.

   Presumes that the domain was created
   using variable-order-domain!"
  
  ;; Variable's domain is placed in the preferred order of
  ;; splitting when it is created; hence
  ;; we simply return this sorted domain.
  (with-slots (domain) variable
	domain))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Objective functions
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; To Do:
;;; o Define an objective-function class with an appropriate set of
;;;   interface functions.  Then perform the following addition
;;;   via make-instance.
(defmethod add-objective-function!

	((decision-space decision-space)
	 &optional
	 (binary-objective-function #'+)
	 (cost-offset 0)
	 (cost-order-function #'>=))

  "Adds cost function to SEARCH PROBLEM.
   DECISION-SPACE is a search problem object.
   BINARY-OBJECTIVE-FUNCTION maps pairs of numbers to numbers,
     and is used to combine attribute costs of the individual
     variable assignments.
   COST-OFFSET is a constant number, and is added to all costs.
   COST-ORDER-FUNCTION is used to sort a set of assignments from
   best cost to worst cost.  
   Use #'<= for increasing order and #'>= for decreasing order."
  
  (setf (decision-space-binary-objective-function decision-space)
    binary-objective-function)

  (setf (decision-space-cost-offset decision-space)
    cost-offset)

  (setf (decision-space-cost-order-function decision-space)
    cost-order-function)

  ;; Place the domain of each variable in best first order, based
  ;; on the newly specified cost function.
  ;; Also update the best and current assignment of each variable to be 
  ;; the current best element of their respective domain.
  (loop for variable in (state-space-variables decision-space)
      do (variable-order-domain! decision-space variable))
  
  decision-space)
