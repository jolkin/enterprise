(in-package #:mtk-executive)

(defsection @mtk-executive-rmpl (:title "RMPL Support")
  "RMPL allows us to specify goal programs and initial state (exogenous plan)"
  (make-rmpl-execution-context-tuple function)
  (rmpl-function-args function))

(defun make-rmpl-execution-context-tuple (&key
                                            pathname string environment
                                            function
                                            function-args
                                            initial-state)
  "Returns three VALUES: an RMPL model object, and RMPL goal object and an RMPL
exogenous plan object. These should each be provided to MAKE-EXECUTION-CONTEXT.

Only one of PATHNAME, STRING, and ENVIRONMENT must be provided. PATHNAME is a
pathname designator for an RMPL file or a list of such designators, STRING is
the contents of an RMPL file as a string or a list of such strings, and
ENVIRONMENT is an RMPL environment with everything needed already loaded.

FUNCTION is a designator for the RMPL function to execute.

FUNCTION-ARGS is a designator for arguments to FUNCTION. It can either be a
list of arguments, or the symbol T, which says to get the values from the
INITIAL-STATE.

INITIAL-STATE designates an initial state specified in the RMPL environment. It
can be NIL (no objects in the world), a symbol naming an initial state defined
by RMPL:DEFINE-INITIAL-STATE or a string (in which case it will be read as a
symbol and treated as a symbol)"
  (let* ((rmpl:*environment* (or environment (rmpl:make-environment))))
    (cond
      ((not (null environment))
       t)
      ((not (null pathname))
       (dolist (p (alex:ensure-list pathname))
         (rmpl:load-rmpl p)))
      ((not (null string))
       (dolist (string (alex:ensure-list string))
         (with-input-from-string (s string)
           (rmpl:load-rmpl s))))
      (t
       (error "Need to provide PATHNAME, STRING, or ENVIRONMENT")))
    (let ((model (make-instance 'rmpl-model
                                :env rmpl:*environment*))
          (goal (make-instance 'rmpl-control-program-goal
                               :env rmpl:*environment*
                               :function-args function-args
                               :function-designator function))
          (exogenous-plan (make-instance 'rmpl-initial-state
                                         :env rmpl:*environment*
                                         :initial-state initial-state)))
      (values model goal exogenous-plan))))

(defun rmpl-function-args (goal exogenous-plan)
  "Given a GOAL and EXOGENOUS-PLAN, return a list of values which the RMPL
control program is applied to."
  (let ((raw (goal-function-args-of goal)))
    (cond
      ((listp raw)
       raw)
      ((eql t raw)
       (let ((rmpl:*environment* (env-of goal))
             (initial-state (initial-state-of exogenous-plan)))
         (unless (or (null initial-state)
                     (stringp initial-state)
                     (symbolp initial-state))
           (error "Unknown initial state type"))
         (unless (null initial-state)
           (when (stringp initial-state)
             (setf initial-state (rmpl:rmpl-read-from-string initial-state)))
           (setf initial-state (rmpl:get-initial-state initial-state))
           (let* ((gf (goal-function-of goal))
                  (arg-list (c2mop:generic-function-lambda-list gf)))
             (mapcar (lambda (name)
                       (let ((object (rmpl:initial-state-object initial-state name t)))
                         object))
                     arg-list)))))
      (t
       (error "Unable to compute list of function args")))))
