;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 2014-2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.


(in-package :CS)

;;; General To Do:
;;; o Does query-consistent? duplicate some of the tracing provided by
;;;   essential-constraint-system?

;;; o Currently, each component CS creates variable and assignment HTs,
;;;   which are then over written by their parent.
;;;   Avoid creating them in the first place.


;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;  Mixed State Constraint System Object
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Note: In the parent classes, mixed- is put to the left of conditional-constraint-system,
;; in order to over-ride the behavior implemented for conditional-constraint-system,
;; which is intended for a constraint-system that acts as a component.
(defclass mixed-state-constraint-system (essential-mixed-constraint-system essential-state-constraint-system)

  ()

  (:documentation
   "A mixed state-constraint-system object that shares variables between component constraint systems,
    and checks consistency as the combined consistency of all components."))


;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;  Creating an Instance of a Mixed State Constraint System
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; To Do:
;;; o Might want to introduce mixed-state-spaces, comprised of component state-spaces.
;;;   If so, the following initialization of hash-tables should occure within mixed-state-space.

;;; Optimization:
;;; o A more efficient way to do this is to pass the hashtables into the component constraint
;;;   systems as they are created, so that they don't create hash tables that are then thrown
;;;   away.
;;;;  - Are these hash tables ever accessed by the children?
(defmethod initialize-instance :after
    ((constraint-system mixed-state-constraint-system)
     &rest extra-args)

  "Creates a new mixed state constraint system, comprised of a set
   of component constraint systems, with shared variables."

  (declare (ignore extra-args))

  ;; Share the identical variable (and assignment) hashtable between the state spaces
  ;; of mixed-SCS and all of its components.  This is a simple
  ;; way to ensure that all component constraint systems operate on the same
  ;; variables and assignments.
  (with-slots (component-constraint-systems) constraint-system

    (let ((parent-cs-variable-ht (cs-variable-ht constraint-system)))
      ;; (format t "~% ** MIXED MAKE INSTANCE, adding variables to components ~a."
      ;;         component-constraint-systems)

      (loop for component in component-constraint-systems
         ;; Each component cs shares its variable symbol table with its parent.
         do (when (typep component +ESSENTIAL-STATE-CONSTRAINT-SYSTEM+)
              (setf (cs-variable-ht component) parent-cs-variable-ht)))))

  'T)


(defmethod new-variable ((constraint-system mixed-state-constraint-system)
                         &rest variable-description
                         &key (source nil) (type :default) &allow-other-keys)

  "=> essential-variable instance.
   See documentation string associated with generic function. Note:

   + TYPE is the name of a defined variable type for a variable."

  (with-slots (component-constraint-systems) constraint-system
    (loop for ccs in component-constraint-systems
       do (let ((variable-class (variable-type-class (cs-state-space ccs) type)))

            (when (not (eql variable-class :UNRECOGNIZED-TYPE))
              (return-from new-variable (apply #'new-variable ccs
                                               :source source
                                               variable-description)))))))


;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;   Checking Consistency of a Mixed State Constraint System
;;;
;;; ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod check-consistent? ((constraint-system mixed-state-constraint-system)
                              &rest remaining-args)

  "See documentation of generic function.
   Initializes all component constraint systems of constraint-system.

   Note: Parent fn CONSISTENT? will call the component constraint systems directly,
   and will not call check-consistent? on the mixed systems.  This function is
   provided in the event that check-consistent? is called directly. "

  (with-slots (component-constraint-systems) constraint-system

    ;; (format t "~% ** Mixed CONDITIONAL CHECK-CONSISTENT?, polling components ~a."
    ;;         component-constraint-systems)

    (loop with consistent?
       with conflict
       for ccs in component-constraint-systems
       do (multiple-value-setq (consistent? conflict)
            (apply #'check-consistent? ccs remaining-args))
       if (not consistent?)
       do (debug-print-for :cs t " ~a is inconsistent, with conflict ~a."
                           ccs conflict)
         (return (values consistent? conflict))
       Else
       do (debug-print-for :cs t " ~a is consistent." ccs)
       finally (return (values T nil)))))
