;;; Copyright (c) 1999 - 2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

;;; To Do:
;;; o Break essential-constraints into modules.
;;; o Pull cs-state-space into its own defsystem and defpackage.
;;; o Factor mixed-constraint-system into conditional versus state.

(defsystem #:constraint-system
  :name "constraint-system"
  :version "0.1.0"
  :description "MERS Toolkit: Constraint System"
  :author "Brian Williams"
  :maintainer "Brian Williams"
  :serial t
  :pathname "constraint-system"
  :components
  ((:module #:src
            :components
            ((:file "package")
             (:file "constants")
             (:module #:essential-constraints
                      :serial t
                      :components
                      ((:module  #:utils
                                 :serial t
                                 :components
                                 ((:file "sets")))

                       (:module  #:definitions
                                 :serial t
                                 :components
                                 ((:file "essential-constraint-system")
                                  (:file "essential-constraint")
                                  (:file "constraint-type-specification")))

                       (:module  #:tell
                                 :serial t
                                 :components
                                 ((:file "new-constraint")
                                  (:file "insert-constraint")
                                  (:file "remove-constraint")
                                  (:file "insert-new-constraint")

                                  (:file "new-constraints")
                                  (:file "new-base-sat-unsat-constraints")
                                  (:file "push-new-constraint-collection")

                                  (:file "manipulate-state-assignment")))

                       (:module  #:ask
                                 :serial t
                                 :components
                                 ((:file "runtime-flags")
                                  (:file "query-consistent")
                                  (:file "query-check-consistent")
                                  (:file "query-check-consistent-support")

                                  (:file "query-inconsistent")
                                  (:file "query-check-inconsistent")
                                  (:file "query-check-inconsistent-support")

                                  (:file "externalize-conflict")
                                  (:file "externalize-good")

                                  (:file "query-consistent-with")
                                  (:file "query-inconsistent-with")
                                  (:file "query-consistent-with-inserted-candidate")))

                       (:module  #:mixed-constraint-system
                                 :serial t
                                 :components
                                 ((:file "essential-mixed-constraint-system")))))

             (:module #:state-space
                      :serial t
                      :components
                      ((:file "constants")


                       ;; State Space with Variables
                       (:module #:essential-state-space
                                :serial t
                                :components
                                ((:file "essential-state-space")
                                 (:file "essential-variable")

                                 (:file "essential-variable-type-specification")
                                 (:file "essential-check-variable-type")

                                 (:file "essential-new-variable")
                                 (:file "essential-get-variable")))

                       ;;  State Space with Propositional Variables
                       (:module #:propositional-state-space
                                :serial t
                                :components
                                ((:file "propositional-state-space")

                                 (:file "essential-proposition")
                                 (:file "check-proposition-description")

                                 (:file "new-proposition")
                                 (:file "get-proposition")

                                 (:file "externalize-truth-assignment")

                                 (:file "manipulate-assertion")
                                 (:file "manipulate-assertion-support")))

                       ;;  State Spaces with Finite Domain Variables
                       (:module #:finite-domain-state-space
                                :serial t
                                :components
                                ((:file "fd-state-space")

                                 (:file "finite-domain-variable")
                                 (:file "variable-assignment")
                                 (:file "check-assignment-type")
                                 (:file "check-assignment-description")

                                 (:file "check-proposition-description")
                                 (:file "get-proposition")

                                 (:file "internalize-assignment")
                                 (:file "assignment-to-proposition-description")

                                 (:file "manipulate-assignment")))))

             (:module #:state-constraints
                      :serial t
                      :components
                      (;; Constraint System with Variables
                       (:module #:essential-constraint-system
                                :serial t
                                :components
                                ((:file "essential-state-constraint-system")
                                 (:file "essential-manipulate-constraint-system")

                                 (:file "current-candidate")
                                 (:file "insert-current-candidate-into-constraint-system")
                                 (:file "check-candidate-against-constraints")
                                 (:file "compute-candidate-bound")
                                 (:file "compute-constraint-relaxations")

                                 ;; Mixed (Composite) Constraint Systems with Variables
                                 (:file "mixed-state-constraint-system")))

                       ;; Propositional Constraint System
                       (:module #:propositional-constraint-system
                                :serial t
                                :components
                                ((:file "propositional-constraint-system")
                                 (:file "propositional-constraint")
                                 (:file "manipulate-propositional-constraint-system")
                                 (:file "query-proposition")))

                       ;; Finite Domain Constraint System
                       (:module #:finite-domain-constraint-system
                                :serial t
                                :components
                                ((:file "finite-domain-constraint-system")
                                 (:file "finite-domain-constraint")
                                 (:file "manipulate-fd-constraint-system")))))

             (:module #:conditional-constraints
                      :serial t
                      :components
                      ((:module #:state-space
                                :serial t
                                :components
                                ((:file "conditional-state-space")
                                 (:file "state-variable")
                                 (:file "state-variable-assignment")))

                       (:module #:definitions
                                :serial t
                                :components
                                ((:file "conditional-constraint-system")
                                 (:file "conditional-constraint")

                                 (:file "externalize-guard")

                                 (:file "conditional-mixed-constraint-system")))

                       (:module #:tell
                                :serial t
                                :components
                                ((:file "manipulate-conditional-constraint")
                                 (:file "manipulate-state-assignment")))

                       (:module #:ask
                                :serial t
                                :components
                                ((:file "query-check-consistent-support")
                                 (:file "subclass-interface")))))))
   (:module #:test
            :serial t
            :components
            ((:file "test-framework-essential")
             (:file "tests-essential"))))

  :depends-on ((:version #:mtk-utils "0.2.0") #:alexandria))

(defsystem #:constraint-system/relaxable
  :name "relaxable-constraint-system"
  :version "0.1.0"
  :description "MERS Toolkit: Relaxable Constraint System"
  :author "Brian Williams"
  :maintainer "Brian Williams"
  :serial t
  :pathname "constraint-system"
  :components
  ((:module #:src
            :components
            ((:module #:relaxable-constraints
                      :serial t
                      :components
                      ((:file "utilities")
                       (:file "hitting-sets")

                       (:file "relaxable-constraint-system")
                       (:file "establish-constraints")
                       (:file "query-consistent-constraints")
                       (:file "extract-conflict")

                       (:file "preferred-conflict")
                       (:file "preferred-relaxation")

                       (:file "all-conflicts")
                       (:file "all-relaxations")
                       (:file "conflicts-of-relaxation")

                       (:file "representative-relaxations")
                       (:file "representative-relaxations-w-conflicts")))))
   (:module #:test
            :serial t
            :components
            ((:file "test-framework-relaxable")
             (:file "tests-relaxable"))))

  :depends-on ((:version #:mtk-utils "0.2.0") #:constraint-system))
