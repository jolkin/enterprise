(in-package :state-space)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Decision Space
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; To Do:
;;; o Consider folding these three slots instead into an 
;;;   objective that can be called to provide the different
;;;   basic operations for evaluating cost.

;;; Fixed.
;;; o  missing :initargs were causing troubles when setting up
;;;    minimization problem.
;;; -- gustavop
(defclass decision-space (state-space)
  
  ((name
	:initform (gentemp "decision-space-")
	:accessor decision-space-name
	:documentation "Name of a Decision Space.")
   
   (variable-type
	:initform 'decision-variable)
   
   (cost-offset 
	:initform 0
	:initarg :cost-offset
	:accessor decision-space-cost-offset
	:documentation "A constant added to all assignment costs.")

   (binary-objective-function 
	:initform #'+
	:initarg :binary-objective-function
	:accessor decision-space-binary-objective-function
	:documentation "Function for computing global cost, ~
                    composing attribute costs.")

   (cost-order-function 
	:initform #'>
	:initarg :cost-order-function
	:accessor decision-space-cost-order-function
	:documentation "Predicate for determining the order of attribute ~
                    (assignment) costs , >= for decreasing and <= ~
                    for increasing.")
   )
  
  (:documentation   "A valued state space, defined as a set of variables,
                     their corresponding domains and costs for each
                     domain element."))

(defmethod print-object 

	((decision-space decision-space) stream)

  (with-slots (name) decision-space
	(format stream "<DS: ~a>" name)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Decision Space with Conflicts
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; To Do:
;;; o Should conflicts be provided as a mix in?
(defclass decision-space-w-conflicts 
	
	(decision-space state-space-w-conflicts)
  
  ((variable-type
	:initform 'decision-variable-w-conflicts))

  (:documentation   "A Decision Space whose feasibility is constrained 
                     by conflicts."))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Decision Variable
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Check:  
;;; o Is there any presumption that the domain is in order 
;;;   of best to worst cost?

;;; To Do:
;;; o Separate slots are maintained for candidate-generator's
;;;   best-extension and conflict database's current assignment.
;;;   Can these be collapsed, or do they need to be maintained
;;;   separately?
(defclass decision-variable (state-variable)
  
  ((assignment-type
	:initform 'decision-assignment)
   
   (best-assignment
	:initform nil
	:accessor decision-variable-best-assignment
	:documentation "Domain assignment of variable with the best cost.")
  
   (cg-best-extension
	:initform nil
	:accessor decision-variable-cg-best-extension
	:documentation "Assignment to variable that is part of the best ~
                    extension to candidate generator's current ~
                    partial assignment."))

  (:documentation "A decision variable with domain and associated ~
                   cost for each domain element."))

;;; Changed:
;;; o Updated documentation regarding domain.
(defmethod initialize-instance :after 

		   ((variable decision-variable) 
			&key state-space)
  
  "Creates a new variable for STATE-SPACE with the 
   specified name.  DOMAIN is a list of domain 
   element descriptions.
   Each DOMAIN element description is either an atom, 
   denoting an element, or list of the form:

   (ELEMENT . <keyword-value-pair>*)
  
   where ELEMENT is the value of an assignment, and the 
   keyword-value-pairs correspond to the remaining keyword 
   arguments to make-instance for ASSIGNMENT-TYPE of VARIABLE.
  
   See method MAKE-VARIABLE-ASSIGNMENT for further documentation. 

   Ensures that variable's domain is placed in best first order."

  ;; Place the domain in best first order.  Also set the best and
  ;; current assignments to the best element of this domain.
  (variable-order-domain! state-space 
						  variable))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; Decision Assignment Objects
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass decision-assignment (state-assignment)

  ((cost 
	:initarg :cost
	:initform 0.0
	:accessor decision-assignment-cost
	:documentation "Attribute cost of assigning value to variable."))
  
  (:documentation "A decision variable assignment that can be assigned ~
                   during candidate generation."))