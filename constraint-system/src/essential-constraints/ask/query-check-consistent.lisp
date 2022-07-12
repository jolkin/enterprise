;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 2014-15 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

;;; Last update: June 19th, 2015.

(in-package :CS)


;;; ***********************************************************************
;;;
;;;         Checking Consistency of an Essential Constraint System
;;;
;;; ***********************************************************************

(defgeneric check-consistent? (constraint-system &key initialize? perform-search?
                                                   return-conflict? save-learned-clauses?
                                                   &allow-other-keys)
  (:documentation "Checks consistency of CONSTRAINT-SYSTEM.
                   Returns (values CONSISTENT? CONFLICT).

                   Important: CHECK-CONSISTENT? and its parent, CONSISTENT?,
                   mediate ALL consistency checks between higher-level routines
                   and subclass constraint solver.

                   CONSISTENT? is the equivalent parent function that
                   speaks the language of an external candidate generator,
                   in terms of changing assignments and conflicts on assignments.

                   CHECK-CONSISTENT? is the inward pointing function that
                   interacts with internal consistency algorithms in terms
                   of changing constraints and conflicts on constraints.

                   + CONSISTENT? is NIL iff solver determines that
                     the set of constraints currently inserted into
                     CONSTRAINT-SYSTEM are unsatisfiable.

                   If CONSTRAINT-SYSTEM is found inconsistent,
                   then a conflict is returned.

                   + A CONFLICT is a subset of the inserted constraints of
                     CONSTRAINT-SYSTEM that are inconsistent.
                     Note: Internall a conflict is a set of constraint
                     or assignment objects.
                     The caller, CONSISTENT? translates these
                     to another form using EXTERNALIZE-CONFLICT.

                   + If INITIALIZE? is True, then resets the search state
                     before checking consistency;
                     otherwise, updates incrementally from the previous state.

                   + If PERFORM-SEARCH? is TRUE, and propagation is consistent,
                     then, when CONSTRAINT-SYSTEM supports search, continues with a full
                     search-based satisfiability test; otherwise, only local inference,
                     such as propagation, is performed.

                   + If RETURN-CONFLICT? is TRUE and an inconsistency is found,
                     then returns a conflict, when CONSTRAINT-SYSTEM supports
                     conflict extraction.

                   + If SAVE-LEARNED-CLAUSES? is True, then the solver saves learned conflicts
                     between successive invocations, when this functionality is supported.

                   Side Effect: Inference based solvers often maintain pruned domains,
                   computed by propagation, and a set of support for the
                   derivation of these pruned domains.  Search-based solvers sometimes
                   maintain a set of learned conflicts.  Solvers can maintain a mixture of both."))

;;; ***********************************************************************
;;;
;;;                 Implementing Check-Consistent?
;;;
;;; ***********************************************************************

;;; Note: Check-Consistent? is an internal function, called by external functions
;;; consistent? consistent-with? ...

;;; To Do:
;;; o Use objects to more clearly distinguish conflicts that are sets of variable assignments
;;;   from conflicts that are sets of constraints.

;;; o Modify check-consistent? to pass all its keyword values to update-consistent.
;;;   - Note that return-conflict? is turned into derive-conflict?.  Instead the
;;;     keyword derive-conflict? needs to replace return-conflict? in the callers.
(defmethod check-consistent? ((constraint-system essential-constraint-system)
                              &key
                                (initialize? nil)
                                (perform-search? T)
                                (return-conflict? T)
                                (hybrid-conflict? nil)
                                (save-learned-clauses? nil)
                                &allow-other-keys)

  "+ If HYBRID-CONFLICT? is True, then a hybrid conflict will be return in the constraint
     system is inconsistent. A hybrid conflict contains discrete assignments in the
     system, plus any additional information (temporal constraints, linear constraint, etc.)
     that is system dependent.

   Implements consistency check for state CONSTRAINT-SYSTEM.
   See documentation string for defgeneric."

  (when initialize?
    (debug-print-for :CS t "Initializing ~A." constraint-system)

    (initialize! constraint-system))

  (debug-print-for :CS t "Propagating ~A." constraint-system)

  ;; Update consistency results based on the consequences of any
  ;; changed constraints or assignments.
  (update-consistent! constraint-system
                      :perform-search? perform-search?
                      :derive-conflict? return-conflict?
                      :save-learned-clauses? save-learned-clauses?)

  (let ((inconsistent? (lookup-inconsistent? constraint-system)))

    (cond (inconsistent?

           ;; Determined that constraints are inconsistent.
           (debug-print-for :CS t "  ~A is inconsistent." constraint-system)
           (if return-conflict?
               (let ((conflict (extract-conflict constraint-system
                                                 :hybrid-conflict? hybrid-conflict?)))
                 (values nil conflict))
               (values nil nil)))

          (:otherwise

           ;; Determined that constraints are consistent.
           (debug-print-for :CS t "  ~A is consistent." constraint-system)
           (values T nil)))))
