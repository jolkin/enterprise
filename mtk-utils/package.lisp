;;; -*- Mode:Common-Lisp; Package:cl-user; Base:10 -*-

;;; Copyright (c) 1999 - 2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :cl-user)

;;; The following 'requires' ensures that the Franz Lisp test
;;; infrastructure is loaded.
#+allegro
(require :tester)

(defpackage #:MTK-UTILS
  (:use #:cl)
  (:nicknames "MTU")
  (:export
   ;; From compare.lisp
   "EXTRACT-PROPOSITION-DESCRIPTION"    ;support method to be
                                        ; supplied by all constraint
                                        ; systems using the following
                                        ; comparison functions.

   "LEXICOGRAPHIC-<"

   "EQUAL-SETS"
   "EQUAL-MODELS"
   "SET-CONTAINS-MODEL"
   "EQUAL-MODEL-SETS"
   "EQUAL-MODEL-SEQUENCES"
   "EQUAL-MODEL-SEQUENCES-OF-SETS"
   "GET-TEST-FN-FOR-SEQ-OF-SETS"
   "EQUAL-CONFLICTS"
   "EQUAL-CONFLICT"
   "EQUAL-ASSIGNMENTS"
   "CONTAINS-ASSIGNMENT?"

   "EQUAL-CONSISTENT?-CONFLICT-RESULT"
   "EQUAL-MODEL-CONFLICT-RESULT"

   "EQUAL-EXCLUSION"
   "EQUAL-RELAXATION"
   "EQUAL-EXPLANATION"
   "EQUAL-EXPLANATIONS"
   "EQUAL-EXCLUSION-EXPLANATIONS"
   "EQUAL-CONSTRAINT-CONFLICTS"
   "EQUAL-TPN-EXPLANATION"
   "EQUAL-TPN-EXPLANATIONS"
   "EQUAL-EXPLANATIONS-AND-CONFLICTS"
   "EQUAL-TPN-EXPLANATIONS-AND-CONFLICTS"

   ;; From debug-support.lisp
   "*DEBUG*"
   "DEBUG-PROGN"

   "DEBUG-PRINT-PROGN"
   "DEBUG-PRINT"

   "DEBUG-PRINT-ON"
   "DEBUG-PRINT-OFF"

   "DECLARE-DEBUG-PRINT-SYSTEM!"
   "DEBUG-PRINT-SYSTEMS"
   "DEBUG-PROGN-ON-FOR?"
   "DEBUG-PRINT-ON-FOR?"
   "DEBUG-PROGN-FOR"
   "DEBUG-PRINT-PROGN-FOR"
   "DEBUG-PRINT-FOR"
   "DEBUG-PROGN-ON-FOR"
   "DEBUG-PRINT-ON-FOR"
   "DEBUG-PROGN-OFF-FOR"
   "DEBUG-PRINT-OFF-FOR"

   "DEBUG-LEVEL"
   "SET-DEBUG-LEVEL"

   #:format-time
   #:format-time-reset
   #:format-warning
   #:format-error
   #:colorize
   #:*colorize-output-mode*
   #:colorize-set-none
   #:colorize-set-terminal

   ;; From ht-iteration.lisp
   "DO-HT"

   ;; From bindings.lisp
   #:-empty-bindings-
   "MAKE-BINDING"
   "MAKE-BINDING-LIST"
   "BINDING-VARIABLE"
   "BINDING-VALUE"
   "EMPTY-BINDING?"
   "ADD-BINDINGS"
   "GET-BINDING"
   "INSTANTIATE-BINDINGS"

   ;; From manipulating-expressions.lisp Set 1

   "LEGAL-FORM?"

   "COMPOUND-EXPRESSION?"
   "MAKE-EXPRESSION"
   "EXPRESSION-OPERATOR"
   "EXPRESSION-OPERANDS"

   "UNARY-EXPRESSION?"
   "MAKE-UNARY-EXPRESSION"
   "UNARY-OPERAND"

   "BINARY-EXPRESSION?"
   "MAKE-BINARY-EXPRESSION"
   "LEFT-OPERAND"
   "RIGHT-OPERAND"

   ;; From assignment-expressions.lisp

   ;; Any variable assignment
   #:-no-value-
   "NO-VALUE?"

   ;;   Assignment operators
   #:-=- "="
   #:-assignment-ops-

   ;;   Equivalence
   #:-equality-relations-
   "EQUALITY-RELATION?"

   ;;   Assignments
   "ASSIGNMENT-OPERATOR?"
   "ASSIGNMENT?"
   "EQUAL-ASSIGNMENTS?"
   "EQUAL-ASSIGNMENT-VALUES?"
   "MAKE-ASSIGNMENT"
   "EXTEND-ASSIGNMENTS"

   "ASSIGNMENT-VARIABLE"
   "ASSIGNMENT-VALUE"
   "ASSIGNMENT-EXPRESSION?"             ;Old remove callers

   "ASSIGN-VARIABLE"                    ;Old remove callers
   "ASSIGN-VALUE"                       ;Old remove callers

   "MAKE-VARIABLE-TERM"
   "VARIABLE-TERM-RELATIVE-VARIABLE-NAME"
   "VARIABLE-TERM-INSTANCE-NAME"

   ;;   Implicit assignments
   ;;   support MPL legacy format
   "IMPLICIT-ASSIGNMENT?"
   "MAKE-IMPLICIT-ASSIGNMENT"
   "IMPLICIT-ASSIGNMENT-VARIABLE"
   "IMPLICIT-ASSIGNMENT-VALUE"
   "MAP-IMPLICIT-TO-EXPLICIT-ASSIGNMENT"

   ;; From logical-expressions.lisp

   ;;   Truth assignments
   "+TRUE+" "TRUE"
   "+FALSE+" "FALSE"
   #:-truth-values-
   "+NONE+" "NONE"
   #:-implies-

   "TRUTH-VALUE?"

   "TRUE-VALUE?"
   "CONTAINS-TRUE-VALUE?"
;;;          "contains"    ; Looks like a bug.  Delete if systems work.

   "FALSE-VALUE?"
   "CONTAINS-FALSE-VALUE?"

   "UNKNOWN-VALUE?"
   "CONTAINS-UNKNOWN-VALUE?"

   "OPPOSITE-TRUTH"
   "RANDOM-TRUTH"

   ;;   Propositions

   "EQUAL-PROPOSITIONS?"
   "PROPOSITION-LESS?"

   ;;   Literals

   "NEGATE-LITERAL"
   "EQUAL-LITERALS"
   "PROPOSITION-OF-LITERAL"

   "EQUAL-LITERALS?"
   "LITERAL-LESS?"
   "ORDER-LITERALS"

   "FIND-LITERAL-WITH-PROPOSITION"

   "ASSIGNMENT-LITERAL?"

   "STATE-LITERAL-ASSIGNMENT"           ;Old remove callers (e.g. in cca-model)

   ;;   Logical operators

   #:-logical-ops-
   #:-derived-logical-ops-
   #:-primitive-logical-ops-

   "LOGICAL-OPERATOR?"
   "PRIMITIVE-LOGICAL-OPERATOR?"
   "DERIVED-LOGICAL-OPERATOR?"

   "UNARY-LOGICAL-OPERATOR?"
   "BINARY-LOGICAL-OPERATOR?"
   "NARY-LOGICAL-OPERATOR?"

   "COMPOUND-LOGICAL-EXPRESSION?"
   "TAUTOLOGY?"
   "UNSATISFIABLE?"

   #:-and- "AND"
   #:-or- "OR"
   #:-not- "NOT"
   #:-negation-ops-

   #:-and-or-

   "NEGATION-OPERATOR?"
   "NEGATION?"
   "CHECK-NOT?"
   "MAKE-NEGATION"
   "NEGAND"

   #:-or- "OR"
   "DISJUNCTION-OPERATOR?"
   "DISJUNCTION?"
   "CHECK-OR?"
   "MAKE-DISJUNCTION"
   "DISJUNCTS"
   "STRIP-DISJUNCTION"
   "MAKE-SIMPLIFIED-DISJUNCTION"

   "IMPLICIT-DISJUNCTION-DISJUNCTS"

   #:-and- "AND"
   "CONJUNCTION-OPERATOR?"
   "CONJUNCTION?"
   "CHECK-AND?"
   "MAKE-CONJUNCTION"
   "CONJUNCTS"
   "MAKE-SIMPLIFIED-CONJUNCTION"

   "IMPLICIT-CONJUNCTION-CONJUNCTS"

   ;;   Derived logical operators

   #:-implies- "IMPLIES"
   "IMPLIES-OPERATOR?"
   "IMPLICATION?"
   "CHECK-IMPLIES?"
   "MAKE-IMPLICATION"
   "ANTECEDENT"
   "CONSEQUENT"

   "IMPLICATION-ANTECEDENT"             ;Old remove callers
   "IMPLICATION-CONSEQUENT"             ;Old remove callers

   #:-iff- "IFF"
   "IFF-OPERATOR?"
   "IFF?"
   "CHECK-IFF?"
   "MAKE-IFF"

   ;; Modal operator UNKNOWN

   #:-unknown-op- "UNKNOWN"
   "UNKNOWN-OPERATOR?"
   "UNKNOWN?"
   "CHECK-NOT?"
   "MAKE-UNKNOWN"
   "WFF-OF-UNKNOWN"

   ;; From numeric-expressions.lisp
   #:-+-
   #:---
   #:-mult-
   #:-/-
   #:-continuous-equal- "CONTINUOUS-EQUAL"
   #:-continuous-<- "CONTINUOUS-<"
   #:-continuous->- "CONTINUOUS->"

   #:-primitive-arithmetic-ops-
   #:-unary-arithmetic-ops-
   #:-binary-arithmetic-ops-
   #:-nary-arithmetic-ops-
   #:-equality-arithmetic-ops-
   #:-inequality-arithmetic-ops-

   "NUMERIC-OPERATOR?"
   "UNARY-NUMERIC-OPERATOR?"
   "BINARY-NUMERIC-OPERATOR?"
   "NARY-NUMERIC-OPERATOR?"
   "NUMERIC-EQUALITY-OPERATOR?"
   "NUMERIC-INEQUALITY-OPERATOR?"
   "COMPOUND-NUMERIC-EXPRESSION?"
   "NUMERIC-EQUALITY-EXPRESSION?"
   "NUMERIC-INEQUALITY-EXPRESSION?"
   "NUMERIC-RELATION-OPERATOR?"

   ;; From temporal-logic-expressions.lisp
   #:-next-
   "NEXT-OPERATOR?"
   "NEXT?"
   "CHECK-NEXT?"
   "MAKE-NEXT"
   "NEXT-EXPRESSION-OPERAND"

   "NEXT-EXPRESSION?"                   ; Old remove callers

   ;; From quantifier-expressions.lisp

   #:-forall- "FORALL"
   #:-every- "EVERY"
   #:-some- "SOME"

   #:-universal-quantifiers-
   #:-existential-quantifiers-

   #:-quantifier-ops-

   "FORALL-OPERATOR?"
   "EXISTS-OPERATOR?"
   "QUANTIFICATION-OPERATOR?"

   "ITERATOR?"

   "FORALL?"
   "EVERY?"

   "EXISTS?"
   "SOME?"

   "QUANTIFICATION-VARIABLE"
   "QUANTIFICATION-LIST"
   "QUANTIFICATION-WFF"

   ;; From choice-expressions.lisp

   "NAMED-CHOICE-OPERATOR?"
   "UNNAMED-CHOICE-OPERATOR?"
   "CHOICE-OPERATOR?"
   "QUANTIFIER-OPERATOR?"

   #:-named-choose- "NAMED-CHOOSE"
   "NAMED-CHOICE?"
   "MAKE-NAMED-CHOICE"
   "NAMED-CHOICE-NAME"
   "NAMED-CHOICE-CHOICES"

   #:-choose- "CHOOSE"
   "CHOICE?"
   "MAKE-CHOICE"
   "CHOICE-CHOICES"

   #:-type-choose- "TYPE-CHOOSE"
   "TYPE-CHOICE?"
   "MAKE-TYPE-CHOICE"
   "TYPE-CHOICE-CHOICES"

   #:-unnamed-choice-ops-
   "UNNAMED-CHOICE-CHOICES"

   #:-choice-ops-

   ;; From let-expressions.lisp
   ;;   (Let substitution operator)
   #:-let- "LET"
   "LET?"

   ;;   Support for MPL LET
   "LET-VARIABLE"
   "LET-FORM"
   "LET-WFF"

   ;;   Support for RMPL LET
   "LET-BINDINGS"
   "LET-BODY"
   "LET-VARIABLES"
   "LET-VALUES"
   "LET-BINDING-VARIABLE"
   "LET-BINDING-VALUE"

   ;; From guard-expressions.lisp
   #:+always-active+
   "ALWAYS-ACTIVE?"
   "CONTAINS-ALWAYS-ACTIVE?"

   ;; From rmpl-expressions.lisp
   ;;   RMPL derived logical operators

   #:-when- "WHEN"
   "WHEN-OPERATOR?"
   "WHEN?"
   "CHECK-WHEN?"
   "MAKE-WHEN"
   "WHEN-CONDITION"
   "WHEN-CLAUSES"

   #-unless- "UNLESS"
   "UNLESS-OPERATOR?"
   "UNLESS?"
   "CHECK-UNLESS?"
   "MAKE-UNLESS"
   "UNLESS-CONDITION"
   "UNLESS-CLAUSES"

   #:-if- "IF"
   "IF-OPERATOR?"
   "IF?"
   "CHECK-IF?"
   "MAKE-IF"
   "IF-CONDITION"
   "IF-TRUE-CLAUSE"
   "IF-FALSE-CLAUSE"

   #:-conditional- "COND"
   "CONDITIONALS-OPERATOR?"
   "CONDITIONAL?"
   "MAKE-CONDITIONAL"
   "CONDITIONAL-CLAUSES"
   "CONDITIONAL-CLAUSE-PREDICATE"
   "CONDITIONAL-CLAUSE-ACTIONS"
   "CONDITIONAL-ELSE-CLAUSE?"

   ;;   RMPL Combinators
   "*RMPL-COMBINATORS*"
   "RMPL-COMBINATOR?"
   "RMPL-COMBINATOR-EXPRESSION?"

   ;;     Primitive
   #:-next-when- "NEXT-WHEN"
   #:-next-unless-entailed- "NEXT-UNLESS-ENTAILED"
   #:-always- "ALWAYS"
   #:-parallel- "PARALLEL"
   #:-choose-probability- "CHOOSE-PROBABILITY"
   #:-choose-reward- "CHOOSE-REWARD"

   ;;     Derived
   #:-do-watching- "DO-WATCHING"
   #:-sequence- "SEQUENCE"
   #:-if-else-next- "*IF-ELSE-NEXT*" "IF-ELSE-NEXT"
   #:-every- "EVERY"

   ;; Primitives
   "NEXT-WHEN-OPERATOR?"
   "NEXT-WHEN?"
   "CHECK-NEXT-WHEN?"
   "MAKE-NEXT-WHEN"
   "NEXT-WHEN-CONDITION"
   "NEXT-WHEN-FORMS"

   "NEXT-UNLESS-ENTAILED-OPERATOR?"
   "NEXT-UNLESS-ENTAILED?"
   "CHECK-NEXT-UNLESS-ENTAILED?"
   "MAKE-NEXT-UNLESS-ENTAILED"
   "NEXT-UNLESS-ENTAILED-CONDITION"
   "NEXT-UNLESS-ENTAILED-FORMS"

   "ALWAYS-OPERATOR?"
   "ALWAYS?"
   "CHECK-ALWAYS?"
   "MAKE-ALWAYS"
   "ALWAYS-FORMS"

   "PARALLEL-OPERATOR?"
   "PARALLEL?"
   "CHECK-PARALLEL?"
   "MAKE-PARALLEL"
   "PARALLEL-FORMS"

   "CHOOSE-PROBABILITY-OPERATOR?"
   "CHOOSE-PROBABILITY?"
   "CHECK-CHOOSE-PROBABILITY?"
   "MAKE-CHOOSE-PROBABILITY"
   "CHOOSE-PROBABILITY-CHOICES"
   "MAKE-PROBABILISTIC-CHOICE"
   "PROBABILISTIC-CHOICE-PROBABILITY"
   "PROBABILISTIC-CHOICE-FORMS"

   "CHOOSE-REWARD-OPERATOR?"
   "CHOOSE-REWARD?"
   "CHECK-CHOOSE-REWARD?"
   "MAKE-CHOOSE-REWARD"
   "MAKE-CHOOSE-REWARD-CHOICE"
   "CHOOSE-REWARD-CHOICES"
   "REWARD-CHOICE-REWARD"
   "REWARD-CHOICE-FORMS"

   "DO-WATCHING-OPERATOR?"
   "DO-WATCHING?"
   "CHECK-DO-WATCHING?"
   "MAKE-DO-WATCHING"
   "DO-WATCHING-CONDITION"
   "DO-WATCHING-FORMS"

   "SEQUENCE-OPERATOR?"
   "SEQUENCE?"
   "CHECK-SEQUENCE?"
   "MAKE-RMPL-SEQUENCE"
   "SEQUENCE-FORMS"

   "IF-ELSE-NEXT-OPERATOR?"
   "IF-ELSE-NEXT?"
   "CHECK-IF-ELSE-NEXT?"
   "MAKE-IF-ELSE-NEXT"
   "IF-ELSE-NEXT-CONDITION"
   "IF-ELSE-NEXT-TRUE-FORM"
   "IF-ELSE-NEXT-FALSE-FORM"

   "EVERY-OPERATOR?"
   "COMBINATOR-EVERY?"
   "MAKE-RMPL-ITERATION"
   "RMPL-ITERATION-VARIABLE"
   "RMPL-ITERATION-DOMAIN"
   "RMPL-ITERATION-FORMS"

   ;; From test-routines.lisp
   "RUN-TESTS"
   "PRINT-TESTS"
   "RESET-TEST-SUITES"
   "DEFTEST-SUITE"
   "DEFTEST"
   "RUN-ALL-SUITES"
   ;; Franz Lisp test routine
   ;; Note any other Franz functions used
   ;; must be exported from mtk-utils as well.
   "TEST"
   "TEST-ERROR"
   "TEST-NO-ERROR"

   ;; From utils.lisp

   "SWAP"

   "INSERT-IN-ORDER"
   "SPLIT-ORDERED-LIST"
   "NSPLIT-ORDERED-LIST"

   "SEXP-LESS?"

   "RECONS"

   "SAME-LENGTH?"

   "LENGTH-1?"
   "LENGTH-2?"
   "LENGTH-3?"
   "LENGTH-4?"

   "LENGTH>1?"
   "LENGTH>2?"

   "READ-FILE-TO-STRING"
   "READ-STREAM-TO-STRING"
   "COPY-FILE"

   ;; From reversible-stream.lisp

   ;;support for inputing file names
   "FILE-EXISTS?"
   "REQUEST-INPUT-FILE-NAME"
   "REQUEST-OUTPUT-FILE-NAME"

   ;;LIFO queue
   "MAKE-FIFO"
   "HEAD-FIFO"
   "LAST-FIFO"
   "EMPTY-FIFO?"
   "ADD-TO-FIFO"
   "REMOVE-FROM-FIFO"

   ;;reversible stream operation
   "REVERSIBLE-READ-STREAM"
   "CREATE-REVERSIBLE-READ-STREAM"
   "REVERSIBLE-READ"
   "REVERSIBLE-WRITE"

   ;;searching for tokens/symbols
   "STRIP-SYMBOL-SEQUENCE-IF-NEXT"
   "STRIP-SYMBOL-IF-NEXT"

   ;; From cca-model-keywords.lisp
   #:-mode-type-nominal-
   #:-mode-type-failure-
   #:-mode-type-unknown-

   ;; From probability.lisp
   #:-likely-probability-
   #:-less-likely-probability-
   #:-unlikely-probability-
   #:-rare-probability-
   #:-epsilon-probability-

   "TRANSLATE-TO-NUMERIC-PROBABILITY"

   "LOG-PROBABILITY"

   ;; From string-utils.lisp
   "STRING-TO-LIST"

   ;; Profiling tools
   "TIME-IT"
   "TIME-IT-RESET"
   "*TIME-IT-DB*"
   "TIME-IT-MEAN"
   "TIME-IT-STD-DEV"
   "TIME-IT-VARIANCE"
   "TIME-IT-GET-SAMPLES"
   "TIME-IT-NUM-SAMPLES"
   "TIME-IT-PRINT-STATS"
   "TIME-IT-LABEL-STATS"))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (import '(
            ;; From debug-support.lisp
            MTU::DECLARE-DEBUG-PRINT-SYSTEM!
            MTU::DEBUG-PRINT-SYSTEMS
            MTU::DEBUG-PRINT-ON-FOR
            MTU::DEBUG-PRINT-OFF-FOR

            MTU::DEBUG-LEVEL
            MTU::SET-DEBUG-LEVEL

            ;; From test-routines.lisp
            MTU::RUN-TESTS
            MTU::RUN-ALL-SUITES)
          :CL-USER))

;; Note:  In the defpackage we did not include package :util.test within
;;;       the :use list hence calls to util.test's exported functions need
;;;       to be preceded by util.test:.
;;
;;        The reason why symbols in :util.test were not imported
;;        is because the function TEST needs to be shadowed by
;;        a function TEST that is defined in :mtk-utils --
;;        this function makes a call to util.test:test.  For some
;;;       reason util.test:test was not accessibe to test when
;;;        the :use list and shadowing was employed.

(pushnew :MTK-UTILS *features*)
