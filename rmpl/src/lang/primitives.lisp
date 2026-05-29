(uiop:define-package #:rmpl/lang/primitives
    (:use #:cl
          #:anaphora
          #:rmpl/automata/odo-automata
          #:rmpl/doc
          #:rmpl/lang/noop)
  (:import-from #:odo)
  (:import-from #:rmpl/lang/symbol-defs
                #:simple-parallel
                #:simple-sequence
                #:simple-guard
                #:simple-choice))

(in-package #:rmpl/lang/primitives)

(defsection @rmpl/lang/primitives (:title "RMPL Primitives")
  (simple-parallel function)
  (simple-sequence function)
  (simple-choice function)
  (simple-guard function))

(defun ensure-location (maybe-location)
  (cond
    ((typep maybe-location 'location)
     maybe-location)
    ((odo:constraint-p maybe-location)
     (aprog1 (make-instance 'xor-composite-location)
       (let ((primitive-loc (make-instance 'primitive-constraint-location
                                           :parent it
                                           :constraints (list maybe-location)))
             (exit-loc (make-instance 'primitive-constraint-location
                                      :parent it
                                      :constraints nil)))
         (push primitive-loc (location-locations it))
         (push exit-loc (location-locations it))
         (add-transition! primitive-loc exit-loc :guard maybe-location)
         (setf (location-default-entry it) primitive-loc)
         (setf (location-default-exit it) exit-loc))))
    ((odo:expression-p maybe-location)
     ;; TODO: Need to look at the scope to determine if a constraint or state
     ;; constraint is more appropriate.
     (ensure-location (odo:make-constraint maybe-location)))
    (t
     (error "Don't know how to coerce this into a location:~%~S" maybe-location))))

(defun simple-parallel (automaton-1 automaton-2)
  "Given two automata, return a new automaton that executes both in parallel."
  (let ((automaton-1 (ensure-location automaton-1))
        (automaton-2 (ensure-location automaton-2)))
    (aprog1 (make-instance 'and-composite-location)
      (push automaton-1 (location-locations it))
      (push automaton-2 (location-locations it))
      (setf (location-parent automaton-1) it
            (location-parent automaton-2) it))))

(defun simple-sequence (automaton-1 automaton-2)
  "Given two automata, return a new automaton that executes both in sequence."
  (let ((automaton-1 (ensure-location automaton-1))
        (automaton-2 (ensure-location automaton-2)))
    (aprog1 (make-instance 'xor-composite-location)
      (push automaton-1 (location-locations it))
      (push automaton-2 (location-locations it))
      (setf (location-parent automaton-1) it
            (location-parent automaton-2) it)
      (setf (location-default-entry it) automaton-1)
      (add-transition! automaton-1 automaton-2))))

(defun simple-choice (automata)
  "given a list of automata, return a new automata that represents a choice between"
  (aprog1 (make-instance 'xor-composite-location)
    (setf (location-default-entry it) nil)
    (dolist (loc automata)
      (push loc (location-locations it))

      (setf (location-parent loc) it))))


(defun simple-guard (expr automaton)
  "Given an automaton and an expression, return an automaton that executes the passed
   automaton only if expr is true"
  (let ((automaton (ensure-location automaton))
        (guard-loc (make-instance 'primitive-function-location :function-name 'noop :args nil)))
    (aprog1 (make-instance 'xor-composite-location)
      (push guard-loc (location-locations it))
      (push automaton (location-locations it))
      (setf (location-parent automaton) it
            (location-parent guard-loc) it)
      (setf (location-default-entry it) guard-loc)
      (add-transition! guard-loc automaton :guard (odo:make-constraint expr)))))
