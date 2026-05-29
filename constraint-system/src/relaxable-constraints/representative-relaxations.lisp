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
;;;     6)      Returning Representative Explanations
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric representative-explanations-of-constraints
    (constraint-system constraints
     &key method test base-constraints)
  (:documentation
   "Let CONSTRAINT-SYSTEM be a constraint system that includes
   two sets of constraints: BASE-CONSTRAINTS and CONSTRAINTS,
   where base is a list of consistent constraints, and
   BASE-CONSTRAINTS + CONSTRAINTS is inconsistent.

   Let TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns (values E-set and C-set).
   C-set is the set of Conflict that are discovered while
      constructing representative explanations.
   E-set is the minimal set of representative explanations,
     where each explanation is a pair, consisting of a maximal
     relaxation R, (a subset of CONSTRAINTS), and its corresponding
   minimal exclusion set (CONSTRAINTS - R).

   A set of explanations is representative if it contains a relaxation containing
   constraint C when C appears in some maximal relaxation, and if it contains an
   exclusion set containing constraint C when C appears in some minimal exclusion set.

   Method is the method used to extract a representative set of explanations.
        :representativeXPlain - a variant of the DAA-min-unsat with a greedy
          heuristic, biased towards enumerating a representative set first.
          Method taken directly from pp 326 of Barry O'Sullivan, Alexandre
          Papadopoulos, Boi Faltings and Pearl Pu, `Representative Explanations
          for Over Constrained Problems,'  In AAAI, pages 323-328. AAAI Press, 2007."))

(defmethod representative-explanations-of-constraints
    ((constraint-system relaxable-constraint-system)
     constraints
     &key (method :representativeXPlain) (test #'eql) (base-constraints '()))

  "Let CONSTRAINT-SYSTEM be a constraint system that includes
   two sets of constraints: BASE-CONSTRAINTS and CONSTRAINTS,
   where base is a list of consistent constraints, and
   BASE-CONSTRAINTS + CONSTRAINTS is inconsistent.

   Let TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns (values E-set and C-set).
   C-set is the set of Conflict that are discovered while
      constructing representative explanations.
   E-set is the minimal set of representative explanations,
     where each explanation is a pair, consisting of a maximal
     relaxation R, (a subset of CONSTRAINTS), and its corresponding
   minimal exclusion set (CONSTRAINTS - R).

   A set of explanations is representative if it contains a relaxation containing
   constraint C when C appears in some maximal relaxation, and if it contains an
   exclusion set containing constraint C when C appears in some minimal exclusion set.

   Method is the method used to extract a representative set of explanations.
        :representativeXPlain - a variant of the DAA-min-unsat with a greedy
          heuristic, biased towards enumerating a representative set first.
          Method taken directly from pp 326 of Barry O'Sullivan, Alexandre
          Papadopoulos, Boi Faltings and Pearl Pu, `Representative Explanations
          for Over Constrained Problems,'  In AAAI, pages 323-328. AAAI Press, 2007."

  (case method

    (:representativeXPlain
     (representativeXPlain constraint-system
                           base-constraints constraints :test test))

    (otherwise
     (error "Method ~a for all-conflict-of-constraints is not supported.
           for constraint-system ~a and constraints ~a with test ~a."
            method constraint-system constraints test))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;                Representative XPlain
;;;
;;; Returns a minimal representative set of explanations for
;;; inconsistent constraints B u U, where B is consistent.
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Taken directly from pp 326 of
;;;    Barry O'Sullivan, Alexandre Papadopoulos, Boi Faltings and Pearl Pu,
;;;    "Representative Explanations for Over Constrained Problems,"
;;;    In AAAI, pages 323-328. AAAI Press, 2007.

(defgeneric representativeXPlain
    (constraint-system B U &key test)
  (:documentation
   "Let problem P = B union U denote a set of inconsisent constraints,
   where B, the base constraints, is consistent, and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Return (values E-set and C-set).  C-set is the set of discovered Conflicts.
   E-set is the minimal representative set of explanations,
   where each explanation is a pair, consisting of a maximal relaxation R subset U of P,
   and its corresponding minimal exclusion set U - R.

   A set of explanations is representative if it contains a relaxation containing
   constraint C when C appears in some maximal relaxation, and if it contains an
   exclusion set containing constraint C when C appears in some minimal exclusion set."))

;;; To Do:
;;; o Determine according to the paper what should be returned.
(defmethod representativeXPlain
    ((constraint-system relaxable-constraint-system)
     B U &key (test #'eql))

  "Let problem P = B union U denote a set of inconsisent constraints,
   where B, the base constraints, is consistent, and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Return (values E-set and C-set).  C-set is the set of discovered Conflicts.
   E-set is the minimal representative set of explanations,
   where each explanation is a pair, consisting of a maximal relaxation R subset U of P,
   and its corresponding minimal exclusion set U - R.

   A set of explanations is representative if it contains a relaxation containing
   constraint C when C appears in some maximal relaxation, and if it contains an
   exclusion set containing constraint C when C appears in some minimal exclusion set."

  ;; R denotes a particular maximal relaxation of P = B u U.
  ;; Xc-set denotes a set of minimal exclusion sets.
  ;; I-set denotes the set of (representative) explanations,
  ;;    comprised of relaxation / exclusion pairs (R, U \ R).

  (multiple-value-bind (E-set C-set)
      (RepresentativeDA constraint-system B U)

    ;; First generate representative minimimal exclusion sets
    ;; that attempt to collectively contain all elements of U.

    ;; Next, generate additional exclusions, so that every constraint
    ;; in C is included in the corresponding maximum relaxation.
    (loop
       with R
       with Xc
       for c in U
       when (and (loop for E in E-set
                    for Xc = (second E)
                    always (member c Xc :test test))
                 (consistent-constraints? constraint-system
                                          (adjoin c B :test test)))

       ;; For each c that is not yet in a maximal relaxation,
       ;; but is consistent with the Base.

       ;; Find a maximal relaxation contain constraint,
       ;; by extending Base + constraint to a maximal relaxation.
       do (setq R (representativeXplain-Grow constraint-system
                                             B
                                             (list c)
                                             (remove c U :test test))
                ;; and find its corresponding exclusion set.
                Xc (set-difference U R :test test))

       ;; Fix: The paper's approach seems unclear, and has been commented out.

       ;; Records pairs comprised of relaxation R's exclusion set,
       ;; and the minimal representative exclusion sets.
;;;      (push (list (set-difference U R :test test) Xc-set) X-set)

       ;; Our Approach:
       ;; Collect explanations for new representative maximal relaxations
       ;; to cover constraints contained in maximal relaxations.
       and collect (list R Xc) into new-E-set
       ;; Add new explanations to those covering all excluded constraints.
       finally (setq E-set (nconc new-E-set E-set)))

    ;; Finally, greedily remove explanations (exclusion sets)
    ;; not required to maintain representativeness.
    (setq E-set (representativeXplain-minimize E-set))

    ;; Return representative explanations and discovered conflicts.
    (values E-set C-set)))

(defgeneric RepresentativeDA (constraint-system B U &key test)
  (:documentation
   "Let P = B union U denote a set of base (B) and User (U) constraints,
   Such that B is consistent and B union U is inconsistent, and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns the sets of 1) representative explanations, and 2) conflicts found.
   An explanation is a maximal relaxation and its exclusion set.
   Th property of representative explanations is that a) if a constraint C is contained
   in a maximal relaxation, then it is contained in a representative maximal relaxation,
   and if a constraint D is contained in a minimum exclusion set, then its is contained
   in a representative minimum exclusion.  This function only guarantees that
   constraints appear in the exclusions, not the maximal relaxations."))

;;; To Do:
;;; o Clean up the incremental hitting set computation in this function,
;;;   see comments below.
;;; o Do the same for the sister DA version.
(defmethod RepresentativeDA
    ((constraint-system relaxable-constraint-system)
     B U &key (test #'eql))

  "Let P = B union U denote a set of base (B) and User (U) constraints,
   Such that B is consistent and B union U is inconsistent, and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Returns the sets of 1) representative explanations, and 2) conflicts found.
   An explanation is a maximal relaxation and its exclusion set.
   Th property of representative explanations is that a) if a constraint C is contained
   in a maximal relaxation, then it is contained in a representative maximal relaxation,
   and if a constraint D is contained in a minimum exclusion set, then its is contained
   in a representative minimum exclusion.  This function only guarantees that
   constraints appear in the exclusions, not the maximal relaxations."

  ;;  R is a satisfiable set, which is grown into a maximal satisfiable set by the
  ;;    GROW procedure, which simply adds new constraints that do not cause unsatisfiability;

  ;;  C-set is the set of minimal conflicts currently found;

  ;;  Xc-set contains the representative minimal exclusion sets,
  ;;  the complements of the maximal satisfiable sets currently found, and

  ;;  H-set are the hitting sets for Xc-set and are the candidates for minimal conflicts

  (loop
     with H-set = '(())
     with R = '()           ; max relaxation and initial seed used to grow to it.
     with Xc = '()            ; Minimum exclusion corresponding to R.
     with Xc-set = '()          ; minimal exclusions, complements of max sat sets discovered.
     with C-set = '()         ; minimal conflicts discovered.
     with uncovered = U       ; constraints not yet contained in an exclusion.

     do (setq
         ;; Grow R to a new maximal satisfied set.
         ;; first with constraints already covered in exclusion sets,
         ;; and then those uncovered, to increase the likelihood that the exclusion of
         ;; the maximal satisfied set will contain uncovered constraints.
         R (RepresentativeXplain-Grow constraint-system
                                      B R (set-difference U Uncovered :test test)
                                      :test test)
         R (RepresentativeXplain-Grow constraint-system
                                      B R U :test test)

         ;; Create the minimum exclusion set for the maximum relaxation R.
         ;; Note: set-difference appears to be non-destructive,
         ;;    but seems like it reserses the order of U.
         Xc (set-difference U R :test test))

     collecting (list R Xc) into E-set
                                        ; Explanations discovered, where each explanation
                                        ; is a pair of a maximal relaxation and corresponding
                                        ; exclusion set.
     do (unless (null (intersection Xc Uncovered :test test))
          ;; Accumulate the new exclusion set with the exclusion sets for the other
          ;; discovered maximal relaxations
          ;; Note: Each maximal set is unique, and hence its complement as well.

          (setq Uncovered (set-difference Uncovered Xc)
                Xc-set (add-unique-element Xc Xc-set)))

     ;; Incrementally compute the hitting sets of these complements;
     ;; by duality, these are candidate conflicts,
     ;; and consistent constraints that are not subsets of any
     ;; extension discovered thus far.
       (setq H-set (extend-hitting-set Xc H-set :test test)
;;;            H-set (Hitting-Set Xc-set :test test) )  ; non-incremental version.

             ;; Set the default value of the seed for constructing the
             ;; next candidate maximal relaxation
             ;; to nil, indicating no seed exists.
             ;; We'll look through h-set for a new seed in a moment.
             R '())

     ;; Elements of the hitting set h-set are a) (minimal?) conflicts and
     ;; b) consistent sets that are not subsets of any maximal sat sets found thus far.

     ;; Search the hitting sets for a consistent set, to be used as the next
     ;; seed R, passed to GROW, and record any conflicts found along the way.

     ;; Fix:
     ;; o Should we dequeue processed conflicts?
     ;; o Should we dequeue processed seeds?
     ;; o Are there redundant or non-minimal conflicts?
       (loop for H in H-set
          unless (contains-set? H C-set :test test)
          do (cond ((consistent-constraints? constraint-system (union B H :test test))

                    (setq R H)
                    (return))

                   (:otherwise

                    (setq C-set (add-unique-element H C-set)))))

     ;; Stop either when all constraints represented in exclusions OR
     ;; all mutual exclusions hae been found (no consistent hitting sets
     ;; exist, to be used as a next seed).
       (when (or (eql Uncovered '())
                 (eql R '()))

         ;; Return explanations and conflicts found.
         (return (values E-set C-set)))))

(defgeneric RepresentativeXplain-Grow (constraint-system B S M &key test)
  (:documentation
   "Let S and M be (possibly overlapping) sets of constraints,
   B be a set of base constraints, such that B Union S is consistent, and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Extends and returns S with each constraint
   of M (in order) that doesn't result in B union S being inconsistent."))

(defmethod RepresentativeXplain-Grow
    ((constraint-system relaxable-constraint-system)
     B S M &key (test #'eql))

  "Let S and M be (possibly overlapping) sets of constraints,
   B be a set of base constraints, such that B Union S is consistent, and
   TEST be a binary relation, used to determine if two
   constraints are equivalent.

   Extends and returns S with each constraint
   of M (in order) that doesn't result in B union S being inconsistent."

  (loop
     with BuS = (union B S :test test)
     for c in M
     for BuSp = (adjoin c BuS :test test)

     when (and (not (eql BuS BuSp))
               (consistent-constraints? constraint-system BuSp))

     ;; If C is not already in S and
     ;; the addition of C to S is consistent then keep.
     do (setq BuS BuSp
              S (add-unique-element c S))


     finally (return S)))

;;; FIX:
;;; o Implement this function, its currently a flow through.

;;; To Do:
;;; o A better algorithm might greedily select exclusions sets that
;;;   include / exclude the greatest number of constraints that have
;;;   yet to be included / excluded.

;;; Note: No pseudo code is provided in the paper this is our best guess
(defun RepresentativeXplain-minimize (minimal-exclusion-sets)

  "Let MINIMAL-EXCLUSION-SETS be a set of minimal-exclusion-sets.
   Greedily removes explanations not required to maintain representativeness, and
   Returns the reduced set of minimal exclusions.

   A representative set of exclusion sets contains and excludes every
   constraint that is included and excluded by a complete set of minimial
   excluaions."

  minimal-exclusion-sets)
