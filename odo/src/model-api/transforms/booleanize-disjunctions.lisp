(in-package #:odo/model-api)

(defsection @odo/model-api/transforms/booleanize-disjunctions (:title "Booleanize Disjunction Predicates")
  (odo:booleanize-disjunctions class))

(defclass odo:booleanize-disjunctions (odo:transform-recurses-on-nested-expressions odo:csp-transform)
  ()
  (:documentation "This transform converts every disjunction predicate into an
OR predicate with boolean variables or negated boolean variables as
arguments. This may necessitate the introduction of new boolean variables and
predicates that reify the original predicates in the disjunction with the new
boolean variables."))

(defmethod odo:transform-csp/application-expression-by-operator ((transform odo:booleanize-disjunctions)
                                                                 (operator (eql 'odo:or))
                                                                 pred
                                                                 &rest args)
  (let ((new-args nil)
        (new-supporting-preds nil)
        (new-vars nil))
    (dolist (arg (coerce (odo:arguments pred) 'list))
      (multiple-value-bind (this-new-arg this-new-supporting-preds this-new-vars)
          (apply #'odo:transform-csp/expression transform arg args)
        ;;(format t "new args from other transform: ~S ~%" this-new-arg)
        (setf new-supporting-preds (append this-new-supporting-preds new-supporting-preds))
        (setf new-vars (append this-new-vars new-vars))
        (if (or (odo:variable-p this-new-arg)
                (and (odo:expression-p this-new-arg)
                     (typep (odo:type this-new-arg) 'odo:application-expression)
                     (eql 'odo:not (odo:operator this-new-arg))
                     (odo:variable-p (odo:argument-value this-new-arg 'odo:x))))
            ;; We can just put this expression directly into the output.

            (push this-new-arg new-args)
            ;; We need to add a new variable and equivalence
            (let ((new-var (odo:make-variable 'boolean
                                              :annotations (list :odo-transform/introduced t
                                                                 :odo-transform/introduced-at 'odo:or))))
              ;; If the new argument is negated, try to keep the negation with
              ;; the conjunction.
              ;;(when (eql (odo:operator this-new-arg) 'odo:equal)
              ;;  (break "check new arg"))
              (if (and (odo:expression-p this-new-arg)
                       (typep (odo:type this-new-arg) 'odo:application-expression)
                       (eql 'odo:not (odo:operator this-new-arg)))
                  (progn
                    (push (odo:not new-var) new-args)
                    (push new-var new-vars)
                    ;; TODO: Annotate this with :odo-transform/introduced/reif t
                    (push (odo:<-> (odo:argument-value this-new-arg 'odo:x)
                                   new-var)
                          new-supporting-preds))
                  (progn
                    (when (typep this-new-arg 'list)
                      (break "new arg is a list"))
                    (push new-var new-args)
                    (push new-var new-vars)
                    (push (odo:<-> this-new-arg new-var) new-supporting-preds)))))))
    ;;(format t "booleanizing ~S ~% INTO: ~S ~% WITH VARS ~S ~%" pred new-args new-vars)

    (values (apply #'odo:or (nreverse new-args))
            new-supporting-preds
            new-vars)))
