(uiop:define-package #:rmpl/lang/events
    (:use #:cl
          #:rmpl/doc
          #:rmpl/lang/constraints)
  (:import-from #:odo)
  (:shadowing-import-from #:rmpl/lang/combinators
                          #:parallel
                          #:sequence)
  (:import-from #:rmpl/lang/symbol-defs
                #:end-of
                #:start-of
                #:with-temporal-constraint))

(in-package #:rmpl/lang/events)

(defsection @rmpl/lang/events (:title "RMPL Events")
  "This section describes how to refer to time points within a control program
and constrain the duration of time spent in an automaton."
  (end-of function)
  (start-of function)
  (with-temporal-constraint macro))

(defun end-of (automaton)
  "Returns an event representing the moment in time when ~AUTOMATON~ is exited."
  (odo:make-event :annotations (list :rmpl/event-needs-resolving (list :end automaton))))

(defun start-of (automaton)
  "Returns an event representing the moment in time when ~AUTOMATON~ is entered."
  (odo:make-event :annotations (list :rmpl/event-needs-resolving (list :start automaton))))

(defmacro with-temporal-constraint (constraint &body body)
  "Executes ~BODY~ in parallel with a temporal constraint. ~CONSTRAINT~ is
evaluated in a context with ~*DEFAULT-TEMPORAL-CONSTRAINT-FROM*~ set to the
start of ~BODY~ and ~*DEFAULT-TEMPORAL-CONSTRAINT-TO*~ set to the end of
~BODY~."
  ;; BODY must be one form
  (assert (null (rest body)))
  (let ((body-var (gensym "BODY")))
    `(let ((,body-var ,@body))
       (parallel ()
         (sequence (:slack t)
           (let ((*default-temporal-constraint-from* (start-of ,body-var))
                 (*default-temporal-constraint-to* (end-of ,body-var)))
             ,constraint))
         ,body-var))))
