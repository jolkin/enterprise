(uiop:define-package #:rmpl/control-programs
    (:use #:cl
          #:alexandria
          #:rmpl/automata/odo-automata
          #:rmpl/mop/control-program
          #:rmpl/doc)
  (:import-from #:c2mop))

(in-package #:rmpl/control-programs)

(defsection @rmpl/control-programs (:title "Control programs")
  (control-program-automaton function)
  (continue-control-program-expansion! function))

(defparameter *max-depth* 5)

(defun common-class-for-gf (domain)
  (cond
    ((odo:integer-domain-p domain t)
     (find-class 'integer))
    ((odo:real-domain-p domain t)
     (find-class 'real))
    ((odo:boolean-domain-p domain t)
     (find-class t))
    ((odo:discrete-domain-p domain t)
     (let* ((members (odo:value-list domain))
            (classes (mapcar #'class-of members)))
       ;; If this assertion changes, you likely also need to update
       ;; %insert-automaton-into-state-plan!
       (assert (every (lambda (x) (eql x (first classes))) (rest classes)))
       (first classes)))))

(defun class-for-gf (arg)
  (cond
    ((odo:odo-variable-p arg)
     (common-class-for-gf arg))
    ((odo:odo-state-variable-p arg)
     (common-class-for-gf (odo:state-variable-range arg)))
    (t
     (class-of arg))))

(defun control-program-automaton (control-program-designator args &key (max-depth *max-depth*))
  "Given a ~CONTROL-PROGRAM-DESIGNATOR~, return an automaton representing the
invocation of the control program with the given ~ARGS~. The returned automaton
adheres to Odo's Automaton APIs.

As nested calls to state plans are expanded, ~MAX-DEPTH~ allows the handling of
an infinite number of calls. Beyond ~MAX-DEPTH~ (if non-NIL), the automaton
returned has the annotation ~:RMPL/CONTROL-PROGRAM-PLACEHOLDER~ set. In order to
continue expansion, see: "
  (let ((gf (ensure-function control-program-designator)))
    (check-type gf control-program-generic-function)
    ;; TODO: This does not handle CALL-NEXT-METHOD...
    ;;(print "plusp check")
    ;;(print  max-depth)
    (if (plusp max-depth)
        (let* ((*max-depth* (1- max-depth))
               ;; Compute the number of required args by looking at the length
               ;; of the specializers list of the first method. Kinda hacky,
               ;; but should always work.
               (num-required-args (length
                                   (c2mop:method-specializers
                                    (first (c2mop:generic-function-methods gf)))))
               (required-args (subseq args 0 num-required-args))
               (required-arg-types (mapcar #'class-for-gf required-args))
               (applicable-methods (c2mop:compute-applicable-methods-using-classes gf required-arg-types)))
          ;; TODO, compute the effective method using compute-effective-method
          ;; or similar. Be warned, the results are odd on SBCL for functions
          ;; with keyword arguments (It's not just a CALL-METHOD form. Instead,
          ;; it's wrapped in a LET and has a call to
          ;; CHECK-APPLICABLE-KEYWORDS).
          (unless (length= 1 applicable-methods)
            (warn "More than one applicable method, result might be incorrect."))
          ;;(print gf)
          ;;(print required-arg-types)
          ;;(print args)
          ;;(break "entering automata if")
          (if (control-program-method/primitive (first applicable-methods))
              (make-instance 'primitive-function-location
                             :method (first applicable-methods)
                             :function-name (c2mop:generic-function-name gf)
                             :args args)
              (apply (control-program-method/body-function (first applicable-methods))
                     args)))
        (make-instance 'xor-composite-location
                       :annotations (list :rmpl/control-program-placeholder t
                                          :rmpl/control-program-placeholder-args args
                                          :rmpl/control-program-placeholder-function-name (c2mop:generic-function-name gf))))))

(defun continue-control-program-expansion! (location &key (max-depth *max-depth*))
  "Modifies ~LOCATION~ in place to continue expanding a control program. See
~CONTROL-PROGRAM-AUTOMATON~ for more details.

Implementation detail: This currently does not modify the annotations of
LOCATION, but that may change in the future (e.g., to provide some way to
prevent multiple expansion or stop keeping references to internal data
structures)."
  ;;(break "expanding ~d" max-depth)
  (let* ((designator (odo:annotation location :rmpl/control-program-placeholder-function-name))
         (args (odo:annotation location :rmpl/control-program-placeholder-args))
         (child (control-program-automaton designator args :max-depth max-depth))
         (exit-location (make-instance 'primitive-constraint-location :constraints nil :parent location)))
    (push exit-location (location-locations location))
    (push child (location-locations location))
    (setf (location-default-entry location) child
          (location-default-exit location) exit-location)
    (add-transition! child exit-location))
  location)
