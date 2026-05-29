(in-package #:odo/model-api)

(defsection @odo/model-api/transforms/booleanize-conjunctions (:title "Booleanize Conjunction Predicates")
  (odo:booleanize-conjunctions class))

(defclass odo:booleanize-conjunctions (odo:transform-recurses-on-nested-expressions odo:csp-transform)
  ()
  (:documentation "This transform converts every odo-and predicate into a
odo-and predicate with only boolean variables and negated boolean variables as
arguments. This may necessitate the introduction of new boolean variables and
predicates that reify the original predicates in the conjunction with the new
boolean variables."))

(defmethod odo:transform-csp/application-expression-by-operator ((transform odo:booleanize-conjunctions)
                                                                 (operator (eql 'odo:and))
                                                                 pred
                                                                 &rest args)
  (let ((arg-list (coerce (odo:arguments pred) 'list)))
    (if (= (length arg-list) 1)
        (apply #'odo:transform-csp/expression transform (first arg-list) args)
        ;;(values (first arg-list) nil nil)
        (let ((new-args nil)
              (combined-new-vars nil)
              (new-supporting-preds nil)
              (new-vars nil))
          (dolist (arg (coerce (odo:arguments pred) 'list))
            (multiple-value-bind (this-new-arg this-new-supporting-preds this-new-vars)
                (apply #'odo:transform-csp/expression transform arg args)
              (setf new-supporting-preds (append this-new-supporting-preds new-supporting-preds))
              (setf new-vars (append this-new-vars new-vars))
              ;;(break "check this-new-arg and this-new-var")
              (if (or (odo:variable-p this-new-arg)
                      (and (odo:expression-p this-new-arg)
                           (typep (odo:type this-new-arg) 'odo:application-expression)
                           (eql 'odo-not (odo:operator this-new-arg))
                           (odo:variable-p (odo:argument-value this-new-arg 'odo:x))))
                  ;; We can just put this expression directly into the output.
                  (push this-new-arg new-args)
                  ;; We need to add a new variable and equivalence
                  (let ((new-var (odo:make-variable 'boolean
                                                    :annotations (list :odo-transform/introduced t
                                                                       :odo-transform/introduced-at 'odo:and))))
                    ;; If the new argument is negated, try to keep the negation with
                    ;; the conjunction.
                    ;;(when (and
                    ;;       (odo:expression-p this-new-arg)
                    ;;       (typep (odo:type this-new-arg) 'odo:application-expression)
                    ;;;       (eql (odo:operator this-new-arg) 'odo:or)
                      ;;     (> (length (odo:arguments this-new-arg)) 1))
                      ;;(break "and in output expr ~%"))
                    (if (and (odo:expression-p this-new-arg)
                             (typep (odo:type this-new-arg) 'odo:application-expression)
                             (eql 'odo:not (odo:operator this-new-arg)))
                        (progn
                          (push (odo:not new-var) new-args)
                          ;; TODO: Annotate this with :odo-transform/introduced/reif t
                          (push (odo:<-> (odo:argument-value this-new-arg 'odo:x)
                                         new-var)
                                new-supporting-preds))
                        (progn
                          (push new-var new-args)
                          (push (odo:<-> this-new-arg new-var) new-supporting-preds)))))))

          (setf new-vars (append new-args new-vars))
          (setf combined-new-vars (map 'list #'(lambda (x) (if (odo:variable-p x) x (first (odo:arguments x)))) new-vars))
          ;;(break "check new vars and new args before concat")
          ;;(format t "conjunction new vars: ~S~%" new-vars)
          ;;(break "check conjunction transform")
          (values (apply #'odo:and (nreverse new-args))
                  new-supporting-preds
                  combined-new-vars)))))
