;;; -*- Mode:Common-Lisp; Package:COMMON-LISP-USER; Base:10 -*-

;;; Copyright (c) 1999 - 2010 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.


(in-package :COMMON-LISP-USER)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;                 Constraint System
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;; The essential Constraint System interface.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; To Do:
;;; o Update the list of exported variables, methods and classes.
;;;   Some of these are not defined in essential-constraint-system.
;;;   Are they required?  If so, they need defgenerics within
;;;   essential-constraint-system.

(pushnew :CS *features*)

(defpackage #:CS
  (:use #:mtk-utils #:alexandria #:cl)
  (:shadow :copy-file)
  (:export

   ;; Constants
   "+ESSENTIAL-PROPOSITION-CLASS+"

   ;; Truth-values
   "+TRUE+"  "TRUE"
   "+FALSE+" "FALSE"
   "+NONE+" "NONE"

   ;; Support
   "+GIVEN+" ":GIVEN"

   ;; Constraint Systems

   ;; Essential Constraint System
   "ESSENTIAL-CONSTRAINT-SYSTEM"
   "NAME" ;; Slot specialized by subclasses defined outside package.
   "DEFAULT-CONSTRAINT-TYPE-NAME" ;; Slot specialized by subclasses defined outside package.
   "LAST-INCONSISTENT?" ;; Slot modified by update-[in]consistent method of constraint-system subclasses outside of package.
   "LAST-CONFLICT" ;; Slot modified by update-[in]consistent method of constraint-system subclasses outside of package.
   "LAST-GOOD" ;; Slot modified by update-[in]consistent method of constraint-system subclasses outside of package.

   "CONSTRAINT-SYSTEM-NAME"
   "CONSTRAINT-SYSTEM-CONSTRAINT-TYPE"
   "CONSTRAINT-SYSTEM-CONSTRAINTS"

   "CONSTRAINT-SYSTEM-INSERTED-CONSTRAINTS"
   "CONSTRAINT-SYSTEM-BASE-CONSTRAINTS"

   ;; Essential Constraints
   "ESSENTIAL-CONSTRAINT"

   "CONSTRAINT-CONSTRAINT-SYSTEM"
   "CONSTRAINT-SOURCE"
   "CONSTRAINT-REMOVED?"

   ;; Mapping Constraint Type Names -> Class Types.
   "CONSTRAINT-TYPE-CLASS"

   ;; Adding and Removing Constraints
   "NEW-CONSTRAINT"
   "INSERT-CONSTRAINT"
   "INSERT-NEW-CONSTRAINT"
   "REMOVE-CONSTRAINT"

   "INSERT-NEW-CONSTRAINT"
   "ESTABLISH-CONSTRAINTS!"

   "INSERT-NEW-BASE-CONSTRAINTS!"
   "NEW-SAT-CONSTRAINTS!"
   "NEW-UNSAT-CONSTRAINTS!"

   ;; Checking Consistency of Constraints
   "CHECK-CONSISTENT?"
   "CONSISTENT?"

   "EXTERNALIZE-CONFLICT"
   "EXTERNALIZE-CONFLICT-ELEMENT"
   "EQUIVALENT-EXTERNAL-CONFLICT-ELEMENTS"

   "INCONSISTENT?"
   "CHECK-INCONSISTENT?"

   "EXTERNALIZE-GOOD"
   "EXTERNALIZE-GOOD-ELEMENT"
   "EQUIVALENT-EXTERNAL-GOOD-ELEMENTS"

   "CONSISTENT-CONSTRAINTS?"
   "CONSISTENT-CONSTRAINTS-WITHOUT?"

   ;; Checking Consistency of Constraints and Assignments
   "CONSISTENT-WITH-INSERTED-CANDIDATE?"
   "CONSISTENT-WITH?"
   "INCONSISTENT-WITH?"
   "INSERT-CONSTRAINTS-AND-FIND-ALL-MODELS-IF-ANY"


   ;; Essential CS State Space
   "CS-ESSENTIAL-STATE-SPACE"
   "DEFAULT-VARIABLE-TYPE-NAME" ;; Specialized by subclasses defined outside package.
   "CS-SS-SOURCE"
   "CS-SS-CONSTRAINT-SYSTEM"
   "CS-SS-VARIABLE-HT"

   "VARIABLE-TYPE-CLASS"

   ;; Essential Variables
   "CS-ESSENTIAL-VARIABLE"
   "CS-VARIABLE-NAME"
   "CS-VARIABLE-STATE-SPACE"
   "CS-VARIABLE-SOURCE"
   "CS-VARIABLE-CONSTRAINT-SYSTEM"

   ;;    Creating and accessing variables.
   "NEW-VARIABLE"
   "GET-VARIABLE"
   "SETUP-VARIABLE-NAME!"

   ;; Propositional State Space
   "CS-PROPOSITIONAL-STATE-SPACE"
   "CS-ESSENTIAL-PROPOSITION"
   "CS-PROPOSITION-TRUTH-VALUE"
   "CS-PROPOSITION-DESCRIPTION"

   "CHECK-PROPOSITION-DESCRIPTION?"
   "NEW-PROPOSITION"
   "GET-PROPOSITION"

   "ASSIGNED?"

   "ASSERT!"
   "CHECK-ASSERT!"

   "UNASSERT!"
   "CHECK-UNASSERT!"

   "ADDED-TRUE!"
   "ADDED-FALSE!"
   "REMOVED-TRUE!"
   "REMOVED-FALSE!"

   "TRUTH-VALUE"
   "SUPPORT"
   "CONSEQUENCES"

   "EXTRACT-PROPOSITION-DESCRIPTION"
   "CS-PROPOSITION-TO-TRUTH-ASSIGNMENT"

   ;; Finite Domain State Spaces
   "CS-STATE-SPACE"
   "INTERNALIZE-CS-ASSIGNMENT-DESCRIPTION"

   ;; Finite Domain Variables
   "CS-FINITE-DOMAIN-VARIABLE"
   "ASSIGNMENT-TYPE" ;; Specialized by subclasses defined outside package.
   "CS-VARIABLE-DOMAIN"
   "CS-VARIABLE-ASSIGNMENTS"

   "VALUE-IN-DOMAIN?"

   ;; Finite Domain Assignments as Propositions
   "CS-ASSIGNMENT"
   "CS-ASSIGNMENT-VARIABLE"
   "CS-ASSIGNMENT-VALUE"

   ;;   Asserting Assignments
   "GET-ASSIGNMENT"
   "CHECK-ASSIGNMENT-DESCRIPTION?"

   "ASSIGN!"
   "UNASSIGN!"

   "ASSERT-ASSIGNMENTS!"
   "UNASSERT-ASSIGNMENTS!"

   ;; Essential State Constraint System
   "ESSENTIAL-STATE-CONSTRAINT-SYSTEM"
   "STATE-SPACE-TYPE" ;; Specialized by subclasses defined outside package.
   ;; "CS-STATE-SPACE"        Note: cs-state-space was exported above as a state-space class.
   ;;                         Also exported as an essential-state-constraint-system accessor.

   "INITIALIZE-CURRENT-CANDIDATE!"
   "CHECK-CANDIDATE-AGAINST-CONSTRAINTS"
   "COMPUTE-CANDIDATE-BOUND"
   "COMPUTE-CANDIDATE-COST"
   "COMPUTE-RELAXATIONS-FOR-CANDIDATE"
   "UNDO-CONSTRAINT-RELAXATIONS"

   "CURRENT-CS-CANDIDATE"

   "CANDIDATE-STATE"
   "VARIABLE-STATE-CURRENT-ASSIGNMENT"
   "CLEAR-CURRENT-CANDIDATE-FROM-CONSTRAINTS!"
   "NEW-VARIABLE-STATE-FOR-VARIABLE!"

   ;; Propositional Constraint System
   "PROPOSITIONAL-CONSTRAINT-SYSTEM"
   "PROPOSITIONAL-CONSTRAINT"


   ;; Finite Domain State Constraint System
   "STATE-CONSTRAINT-SYSTEM"
   "STATE-CONSTRAINT"


   ;; Conditional Constraint Systems
   ;; Review exports for conditional constraint systems.
   "CONDITIONAL-CONSTRAINT-SYSTEM"
   "CONDITIONAL-STATE-SPACE"

   "CONDITIONAL-CONSTRAINT"
   "CONSTRAINT-GUARD"
   "GUARD"
   "ACTIVE?"

   "CONDITIONAL-VARIABLE"

   "CV-ASSIGNMENT-CONSTRAINTS"

   "INSERT-ACTIVE-CONSTRAINT!"
   "REMOVE-ACTIVE-CONSTRAINT!"

   "INITIALIZE!"
   "UPDATE-CONSISTENT!"
   "UPDATE-INCONSISTENT!"

   "LOOKUP-INCONSISTENT?"
   "EXTRACT-CONFLICT"
   "EXTRACT-GOOD"


   ;; Mixed Constraint Systems
   "ESSENTIAL-MIXED-CONSTRAINT-SYSTEM"
   "CONDITIONAL-MIXED-CONSTRAINT-SYSTEM"


   ;; Explanation: Constraint System Relaxation and
   ;;   Conflict Extraction
   ;; Fix Review exports for relaxable constraint systems.
   "RELAXABLE-CONSTRAINT-SYSTEM"

   "CONFLICT-OF-CONSTRAINTS"
   "ALL-CONFLICTS-OF-CONSTRAINTS"

   "PREFERRED-CONFLICT-OF-CONSTRAINTS"
   "PREFERRED-RELAXATION-OF-CONSTRAINTS"
   "PREFERRED-CONFLICTS-OF-EXPLANATION"

   "REPRESENTATIVE-EXPLANATIONS-OF-CONSTRAINTS"
   "REPRESENTATIVE-EXPLANATIONS-WITH-EXPLAINED-EXCLUSIONS"
   "CONFLICTS-OF-REPRESENTATIVE-EXPLANATIONS"))
