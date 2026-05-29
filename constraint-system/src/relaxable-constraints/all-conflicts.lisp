;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 1999 - 2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.
;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.
;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;     4)      Returning ALL Minimal Conflicts
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric all-conflicts-of-constraints
    (constraint-system constraints &key method test)
  (:documentation "Let CONSTRAINTS be a set of constraints of CONSTRAINT-SYSTEM, and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns all minimal conflicts of CONSTRAINTS.

   A conflict of CONSTRAINTS is an inconsistent subset of CONSTRAINTS.
   A minimal conflict is a conflict, no subset of which is a conflict.

   Method is the method used to extract ALL conflicts.
        :Min-Unsat - method searches systematically through all inconsistent
          (and maximal relaxations) of Constraints.  Implements the method
          described on pps. 4-5 of
          James Bailey and Peter J. Stuckey, `Discovery of
          Minimal Unsatisfiable Subsets of Constraints Using
          Hitting Set Dualization,' In Manuel V. Hermenegildo
          and Daniel Cabeza, editors, PADL, volume 3350 of
          Lecture Notes in Computer Science, pages 174-186.
          Springer, 2005.

       :DAA-Min-Unsat - Method exploits a dual relationship between
          minimal conflicts (unsatisfiable sets of constraints and
          maximal satisfiable sets of constraints to efficiently search
          for all minimal conflicts.  Taken directly from pp 5-8
          (pseudo code on 7) of James Bailey and Peter J. Stuckey, listed above."))

;;; To Do:
;;; o Modify to handle a base set of constraints.
;;;   All constraints within the base must appear in the returned relaxation.
(defmethod all-conflicts-of-constraints
    ((constraint-system relaxable-constraint-system)
     Constraints &key (method :DAA-Min-Unsat) (test #'eql))

  "Let CONSTRAINTS be a set of constraints of CONSTRAINT-SYSTEM, and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns all minimal conflicts of CONSTRAINTS.

   A conflict of CONSTRAINTS is an inconsistent subset of CONSTRAINTS.
   A minimal conflict is a conflict, no subset of which is a conflict.

   Method is the method used to extract ALL conflicts.
        :Min-Unsat - method searches systematically through all inconsistent
          (and maximal relaxations) of Constraints.  Implements the method
          described on pps. 4-5 of
          James Bailey and Peter J. Stuckey, `Discovery of
          Minimal Unsatisfiable Subsets of Constraints Using
          Hitting Set Dualization,' In Manuel V. Hermenegildo
          and Daniel Cabeza, editors, PADL, volume 3350 of
          Lecture Notes in Computer Science, pages 174-186.
          Springer, 2005.

       :DAA-Min-Unsat - Method exploits a dual relationship between
          minimal conflicts (unsatisfiable sets of constraints and
          maximal satisfiable sets of constraints to efficiently search
          for all minimal conflicts.  Taken directly from pp 5-8
          (pseudo code on 7) of James Bailey and Peter J. Stuckey, listed above."

  (case method

    (:Min-Unsat
     (min-unsat constraint-system constraints :test test))

    (:DAA-Min-Unsat
     (multiple-value-bind (explanations conflicts)
         (daa-min-unsat constraint-system constraints :test test)
       (declare (ignore explanations))
       conflicts))

    (otherwise

     (error "Method ~a for all-conflict-of-constraints is not supported.
           for constraint-system ~a and constraints ~a with test ~a."
            method constraint-system constraints test))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;                Min-Unsat
;;;
;;; Returns all minimal conflicts of D u P,
;;; by searching systematically through all inconsistent
;;; (and maximal relaxations) of D u P.
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Taken directly from pp 4-5 of
;;;    James Bailey and Peter J. Stuckey, "Discovery of Minimal Unsatisfiable Subsets of
;;;    Constraints Using Hitting Set Dualization," In Manuel V. Hermenegildo and Daniel
;;;    Cabeza, editors, PADL, volume 3350 of Lecture Notes in Computer Science,
;;;    pages 174-186. Springer, 2005.

;;; Due to:
;;;   Maria Garcia de la Banda, Peter J. Stuckey, and Jeremy Wazny. Finding all mini-
;;;   mal unsatisfiable subsets. In Proceedings of the 5th ACM SIGPLAN international
;;;   conference on Principles and Practice of Declarative Programming, pages 32-43.
;;;   ACM Press, 2003.

;;; who generalized from :

;;;13. A. Hou. A theory of measurement in diagnosis from first principles. Artificial
;;;    Intelligence, 65:281-328, 1994.

;;;12. B. Han and S-J. Lee. Deriving minimal conflict sets by CS-trees with mark set in
;;;    diagnosis from first principles. IEEE Transactions on Systems, Man, and Cyber-
;;;    netics, 29(2):281-286, 1999.

(defgeneric min-unsat (constraint-system P &key test)
  (:documentation
   "Let P be a set of constraints, and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns all minimal conflicts of P.

   A conflict of P is an inconsistent subset of P.
   A minimal conflict is a conflict, no subset of which is a conflict."))

;;; To Do:
;;; Implement the optimizations listed at the end of min-unsat-internal.
(defmethod min-unsat
    ((constraint-system relaxable-constraint-system)
     P &key (test #'eql))

  "Let P be a set of constraints, and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns all minimal conflicts of P.

   A conflict of P is an inconsistent subset of P.
   A minimal conflict is a conflict, no subset of which is a conflict."

  (min-unsat-internal constraint-system
                      '() P '() :test test))

(defgeneric min-unsat-internal (constraint-system D P A &key test)
  (:documentation
   "Let D and P be disjoint sets of constraints,
   A be a set of minimal conflicts, and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns A, augmented with all minimal conflicts of D union P
   that contain D as a subset.

   A conflict of constraints U is an inconsistent subset of U.
   A minimal conflict is a conflict, no subset of which is a conflict."))

(defmethod min-unsat-internal
    ((constraint-system relaxable-constraint-system)
     D P A &key (test #'eql))

  "Let D and P be disjoint sets of constraints,
   A be a set of minimal conflicts, and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns A, augmented with all minimal conflicts of D union P
   that contain D as a subset.

   A conflict of constraints U is an inconsistent subset of U.
   A minimal conflict is a conflict, no subset of which is a conflict."


  (unless (consistent-constraints? constraint-system (union-disjoint-constraints D P))

    ;; Searches systematically through all proper subsets of
    ;; P that contain D, from smallest to largest.

    ;; Adds to A, a subset of D union P that constitutes a minimal conflict
    ;; (i.e., inconsistent and not already in A).


    (loop with P-prime = (copy-list P)
       for c in P
       do (setq P-prime (delete c P-prime :test test))
         (setq A (min-unsat-internal constraint-system D P-prime A))
         (setq D (add-unique-element c D)))

    ;; By the end of the loop, D := D u P.
    ;; which is inconsistent.

    ;; If not subsumed by a conflict in A,
    ;; then record D as a minimal conflict.
    (setq A (add-set-if-minimal (reverse D) A :test test)))

  A)

;;; Min-UnSat is optimized by Garcial et al. by:

;;; (a) detecting constraints that are present in all minimal unsatisfiable subsets
;;;     by preprocessing,

;;; (b) taking into account constraints that must always be satisfiable once other
;;;     constraints are not present,

;;; (c) using reasoning about independence of constraints to reduce
;;;     the number of subsets examined, and

;;; (d) most importantly, using incremental constraint solving to select which elements
;;;      c to select first in the while loop.

;;; The last modification is the most important in terms of reducing the amount of
;;; satisfaction checking and subsets examined. Essentially by performing the
;;; satisfiability check sat(D union P) incrementally, we find the first constraint ci where
;;; D union {c1 , . . . , ci-1 } is satisfiable and D union {c1 , . . . , ci } is not.
;;; This guarantees that ci appears in some minimal unsatisfiable set. By choosing
;;; c = ci in the while loop we (hopefully) quickly find large satisfiable subsets thus
;;; reducing the search.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;                Dualize and Advance: DAA-Min-Unsat
;;;
;;; Returns all minimal conflicts of D u P.
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Taken directly from pp 5-8 (pseudo code on 7) of
;;;    James Bailey and Peter J. Stuckey, "Discovery of Minimal Unsatisfiable Subsets of
;;;    Constraints Using Hitting Set Dualization," In Manuel V. Hermenegildo and Daniel
;;;    Cabeza, editors, PADL, volume 3350 of Lecture Notes in Computer Science,
;;;    pages 174-186. Springer, 2005.

;;; Key idea: Exploit a dual relationship exists between the minimal conflicts (unsatisfiable
;;; sets of constraints and the maximal satisfiable sets of constraints. In particular,
;;; given set G of satisfiable constraint sets, let HST(G') denote the collection of
;;; smallest sets not contained in any set from G. If we let G be the collection of all
;;; maximal satisfiable constraint sets, then HST(G') is the collection of all smallest sets
;;; not contained in any maximal satisfiable set (i.e. the minimal conflicts - unsatisfiable
;;; constraint sets). Furthermore, if G is a collection of some, but not all maximal
;;; satisfiable constraint sets, then HST(G') must contain at least one set which is satisfiable
;;; and is not contained in any set in G.

;;; For universe U, G' denotes the set of complements of each element of G, and HST(G')
;;; denotes the hitting sets of these complements; for example, let Universe
;;; U = {c1 , c2 , c3 , c4 } and let maximal satisfiable sets of constraints
;;; G = {{c3 }, {c4 }, {c2 }}. Then the complement sets are
;;; G' = {{c1 , c2 , c3 }, {c1 , c3 , c4 }, {c1 , c2 , c4 }} and the hitting sets of G',
;;; equivalently the minimal unsatisfiable sets are
;;; HST(G') = {{c1 }, {c2 , c4 }, {c2 , c3 }, {c3 , c4 }}.

;;; DAA-min-unsat jointly generates the minimal conflicts and the maximal satisfiable sets.
;;; Variables employed:
;;;  X is a satisfiable set, which is grown into a maximal satisfiable set M by the
;;;    GROW procedure, which simply adds new constraints that do not cause unsatisfiability;
;;;  A is the set of minimal conflicts currently found;
;;;  Xc contains the complements of the maximal satisfiable sets currently found; and
;;;  N are the hitting sets for Xc and are the candidates for minimal unsatisfiable subsets.

;;; Initially N (the set of minimal conflicts), Xc (the complements of maximal
;;; satisfiable sets), and X (the candidate max sat set we are building) are empty.

;;; In the repeat loop, the algorithm, repeatedly grows M to a maximal satisfiable subset,
;;; then adds its complement to X' and calculates the new hitting sets for X',
;;; which is the set N, the candidate minimal conflicts.  For each element S of N not already
;;; recognised as a minimal conflict (in A) we check satisfiability. If the set S
;;; is satisfiable (not a conflict) then it is the starting point for a new maximal satisfiable
;;; set, and we break the for loop and continue. Otherwise S is added to the minimal conflicts
;;; A. When we find no satisfiable S, then we have discovered all minimal unsatisfiable subsets.

(defgeneric daa-min-unsat (constraint-system U &key test)
  (:documentation
   "Let U denote a set of constraints (the Universe), and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns (value explanations minimal-conflicts)
   Where each explanation is a maximal relaxation / exclusion set pair,
   and each minimal conflict is a minimal inconsistent subset of U."))

;;; Check:
;;  o set difference appears to reverse the order of remaining set elements.
;;;   Is this consistent?  Do we want to switch the order back?
(defmethod daa-min-unsat
    ((constraint-system relaxable-constraint-system)
     U &key (test #'eql))

  "Let U denote a set of constraints (the Universe), and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns (value explanations minimal-conflicts)
   Where each explanation is a maximal relaxation / exclusion set pair,
   and each minimal conflict is a minimal inconsistent subset of U."

  ;;  R is a relaxed (satisfiable) set, typically not maximal.

  ;;  M is a maximal relaxed set, generated from X by the grow procedure.
  ;;    This simply adds new constraints that do not cause unsatisfiability;

  ;;  Xc-set contains exclusion sets, which are the complements of the maximal relaxations
  ;;    currently found;

  ;;  H-set are the hitting sets for Xc-set and are the candidates for minimal unsatisfiable subsets;

  ;;  E-set contains explanations currently found, where each explanation is a maximal relaxation
  ;;    and its corresponding exclusion set.

  ;;  C-set is the set of minimal conflicts currently found (the inconsistent subset of the
  ;;    hitting sets).

  (loop
     with H-set = '(())
     with R = '()           ; Initial seed of set to grow to max sat set M.
     with C-set = '()       ; Minimal conflicts discovered.
     with Xc-set = '()      ; Exclusion sets (omplements of maximal relaxations
                                        ; discovered.

     for M = (daa-min-unsat-grow constraint-system
                                 R U :test test) ; Grow R to a new maximal relaxation M.
     for Xc = (set-difference U M :test test)    ; Compute the complement.
     ;; Note: set-difference appears to be non-destructive,
     ;;    but seems like it reverses the order of U.
     for E = (list M Xc)
     ;; An explanation, comprised of the maximal relaxation an its exclusion.
     collecting E into E-set

     do (setq
         ;; Accumulate the complement of M (exclusion set) with the exclusion sets of
         ;; the other discovered maximal relaxations.
         ;; Note: each maximal relaxation is unique, and hence its exclusion set as well.
         Xc-set (add-unique-element Xc Xc-set)

         ;; Incrementally compute the hitting sets of the exclusion sets;
         ;; by duality, these are candidate conflicts,
         ;; and consistent constraints that are not subsets of any
         ;; extension discovered thus far.
         H-set (extend-hitting-set Xc H-set :test test)
;;;      H-set (Hitting-Set Xc-set :test test)  ; non-incremental version.

         ;; Set the default value of the seed R for constructing the
         ;; next candidate maximal satisfiable set to nil, indicating no seed exists.
         ;; We'll look through H-set for a new seed in a moment.
         R '())

     ;; Elements of the hitting set H-set are a) (minimal?) conflicts and
     ;; b) (non-minimal) relaxations that are not subsets of any maximal relaxation found thus
     ;; far.

     ;; Search the hitting sets for a relaxation, to be used as the next
     ;; seed R, passed to GROW, and record any conflicts found along the way.
       (loop for H in H-set
          unless (contains-set? H C-set :test test)
          do (cond ((consistent-constraints? constraint-system H)
                    (setq R H)
                    (return))
                   (:otherwise
                    (setq C-set (add-unique-element H C-set)))))

     ;; If no next seed found (consistent hitting set),
     ;; then all minimal conflicts, maximal relaxations and exclusion sets have been found.
     ;; Return the explanations and conflicts found.
       (when (eql R '())
         (return (values E-set C-set)))))

(defgeneric daa-min-unsat-grow
    (constraint-system S U &key test)
  (:documentation
   "Let S and U be (possibly overlapping) sets of constraints, and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns a set that extends S with each constraint of U (in order)
   that doesn't result in an inconsistency."))

(defmethod daa-min-unsat-grow
    ((constraint-system relaxable-constraint-system)
     S U &key (test #'eql))

  "Let S and U be (possibly overlapping) sets of constraints, and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns a set that extends S with each constraint of U (in order)
   that doesn't result in an inconsistency."

  (loop for c in U
     for Sp = (adjoin c S :test test)

     when (and (not (eql S Sp))
               (consistent-constraints? constraint-system Sp))
     ;; If C is not already in S and
     ;; the addition of C to S is consistent then keep.
     do (setq S Sp)
     finally (return S)))
