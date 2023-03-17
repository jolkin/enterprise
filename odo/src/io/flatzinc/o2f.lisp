(uiop:define-package #:odo/io/flatzinc/o2f
  (:use #:cl
        #:iterate)
  (:import-from #:40ants-doc #:defsection)
  (:local-nicknames (#:alex #:alexandria)))

(in-package #:odo/io/flatzinc/o2f)

(defsection @odo/io/flatzinc/o2f (:title "Odo to flatzinc")
  (odo:write-flatzinc-solution function))

(defgeneric %print-domain-to-fzn-stream (type var stream &key if-unassigned)
  (:documentation "Write a domain to STREAM, dispatching based on domain type.
   IF-UNASSIGNED specifies the behavior when the domain is unassigned, which
   can be :LOWER-BOUND, :UPPER-BOUND, or :ERROR by default."))

(defmethod %print-domain-to-fzn-stream ((type odo:pure-integer-domain) var stream &key (if-unassigned :error))
  (format stream "~D" (if (odo:assigned-p var)
                          (odo:assigned-value var)
                          (ecase if-unassigned
                            (:lower-bound
                             ;; Assign lower bound if not assigned
                             (second (odo:domain-type-spec var)))
                            (:upper-bound
                             ;; Assign upper bound if not assigned
                             (third (odo:domain-type-spec var)))
                            (:error
                             (error "Domain ~A unassigned.~%" var))))))

(defmethod %print-domain-to-fzn-stream ((type odo:pure-real-domain) var stream &key (if-unassigned :error))
  (flet ((float-to-string (f)
           (substitute #\e #\d (format nil "~f" f) :test #'char-equal)))
    (format stream "~A" (float-to-string (if (odo:assigned-p var)
                                             (odo:assigned-value var)
                                             (ecase if-unassigned
                                               (:lower-bound
                                                ;; Assign lower bound if not assigned
                                                (second (odo:domain-type-spec var)))
                                               (:upper-bound
                                                ;; Assign upper bound if not assigned
                                                (third (odo:domain-type-spec var)))
                                               (:error
                                                (error "Domain ~A unassigned.~%" var))))))))

(defun write-flatzinc-var-to-stream (var stream &key (if-unassigned :error))
  "Given a variable, write its solution to stream."
  (let ((*print-pretty* nil))
    (format stream "~A = " (odo:name var))
    (%print-domain-to-fzn-stream (odo:domain-type var) var stream :if-unassigned if-unassigned)
    (format stream ";~%")))

(defun write-flatzinc-array-to-stream (name dlist vars stream &key (if-unassigned :error))
  "Given the name of a flatzinc array, its dimensions, and its variables, write
  it to stream."
  (let ((*print-pretty* nil))
    ;; write out the name and array dimensionality
    (format stream "~A = array~Dd(~{~{~D..~D~}, ~}[" name (length dlist) dlist)
    (loop
      :for pair :on vars
      :for var := (car pair)
      :for more-left-p := (cdr pair)
      :do (%print-domain-to-fzn-stream (odo:domain-type var) var stream :if-unassigned if-unassigned)
      :if more-left-p
        :do (format stream ", ")
      :end)
    (format stream "]);~%")))

(defun write-flatzinc-line-to-stream (var-pair stream &key (if-unassigned :error))
  "Write a line of flatzinc output."
  (if (odo:variable-p (cdr var-pair))
      (write-flatzinc-var-to-stream (cdr var-pair) stream :if-unassigned if-unassigned)
      (write-flatzinc-array-to-stream (car var-pair) (car (cdr var-pair)) (cdr (cdr var-pair)) stream
                                      :if-unassigned if-unassigned)))

(defun %get-variable-group (csp name)
  (let ((vector-spec (alex:assoc-value (odo:annotation csp :fzn/variable-vectors)
                                  name :test #'equal)))
    (when vector-spec
      (mapcar (lambda (spec)
                (destructuring-bind (type value) spec
                  (ecase type
                    (:var
                     (odo:state-space-get csp value))
                    (:const
                     value))))
              vector-spec))))

(defun odo:write-flatzinc-solution (csp &key stream (print-temporal-network t))
  "Given a solved CSP, write its solution to STREAM in a flatzinc specified
format.

All output variables must have the ~(:fzn/output-var t)~ annotation and all
output variable groups must have the size of the output array stored in the
~:fzn/output-array~ annotation (stored in the ~:fzn/variable-group-annotations~
annotation on the CSP)."
  (cond
    ((null stream)
     (setf stream *standard-output*))
    ((eql t stream)
     (setf stream *terminal-io*)))
  (let* ((output-vars-alist)
         (temporal-network-vars nil))
    ;; Gather all the non-array output variables.
    (loop
      :with it := (odo:state-space-iterator csp)
      :until (odo:it-done it)
      :for variable := (odo:it-next it)
      :for output-annotation := (odo:annotation variable :fzn/output-var)
      :if output-annotation
        :do
           (if (odo:assigned-p variable)
               (setf (alex:assoc-value output-vars-alist (odo:name variable) :test #'equal)
                     variable)
               (if (and print-temporal-network
                        (or (odo:annotation csp :fzn/stnu-strong-controllability)
                            (odo:annotation csp :fzn/stnu-dynamic-controllability)
                            (odo:annotation csp :fzn/stn-consistency)
                            (odo:annotation csp :fzn/pstn-cc-strong-controllability)
                            (odo:annotation csp :fzn/pstn-cc-dynamic-controllability))
                        (equal (first (odo:domain-type-spec variable)) 'real))
                   (progn
                     (setf (alex:assoc-value output-vars-alist (odo:name variable) :test #'equal)
                           variable)
                     (push variable temporal-network-vars))
                   (assert (odo:assigned-p variable))))

      :end)
    ;; Gather all the array output variables.
    (loop
      :for (group-name . group-annotations) :in (odo:annotation csp :fzn/variable-group-annotations)
      :for dlist := (first (getf group-annotations :fzn/output-array))
      :when dlist
        :do
           (setf (alex:assoc-value output-vars-alist group-name :test #'equal)
                 (cons dlist (coerce (%get-variable-group csp group-name) 'list))))
    (setf output-vars-alist (sort output-vars-alist #'string< :key #'car))
    (mapc (alex:rcurry #'write-flatzinc-line-to-stream stream
                       :if-unassigned (if print-temporal-network
                                          :lower-bound
                                          :error))
          output-vars-alist)
    (when print-temporal-network
      (write-temporal-network-result temporal-network-vars :stream stream)))
  (write-relaxation-result csp :stream stream)
  (format stream "----------~%")
  (values))

(defun write-temporal-network-result (temporal-network-vars &key stream)
  (when temporal-network-vars
    (dolist (var temporal-network-vars)
      (format stream "%%%temporal-network: event=~A~%" (odo:name var)))
    (format stream "%%%end-temporal-network~%")))

(defun write-relaxation-result (csp &key stream)
  (let ((relaxation (odo:annotation csp :relaxation)))
    (when relaxation
      (format stream "%%%relaxation: cost=~A~%" (odo:relaxation-cost relaxation))
      (dolist (constraint-relaxation (odo:relaxation-list relaxation))
        (write-constraint-relaxation-result constraint-relaxation :stream stream))
      (format stream "%%%end-relaxation~%"))))

(defgeneric write-constraint-relaxation-result (constraint-relaxation &key stream)
  (:method ((constraint-relaxation t) &key stream)
    (%write-constraint-relaxation-result (odo:type constraint-relaxation) constraint-relaxation :stream stream)))

(defgeneric %write-constraint-relaxation-result (type constraint-relaxation &key stream))

(defmethod %write-constraint-relaxation-result ((type odo:continuous-temporal-relaxation) cr &key stream)
  (when (> (abs (odo:constraint-relaxation-value cr)) 1d-5)
    (format stream "%%%constraint-relaxation: type=temporal~%")
    (format stream "%%%constraint-relaxation: constraint=~A~%" (odo:name (odo:constraint-relaxation-constraint cr)))
    (format stream "%%%constraint-relaxation: bound=~A~%" (odo:constraint-relaxation-bound cr))
    (format stream "%%%constraint-relaxation: value=~A~%" (odo:constraint-relaxation-value cr))
    (format stream "%%%constraint-relaxation: cost=~A~%" (odo:relaxation-cost cr))
    (format stream "%%%end-constraint-relaxation~%")))

(defmethod %write-constraint-relaxation-result ((type odo:constraint-suspension) cr &key stream)
  (format stream "%%%constraint-relaxation: type=suspension~%")
  (format stream "%%%constraint-relaxation: constraint=~A~%" (odo:name (odo:constraint-relaxation-constraint cr)))
  (format stream "%%%constraint-relaxation: cost=~A~%" (odo:relaxation-cost cr))
  (format stream "%%%end-constraint-relaxation~%"))

(defmethod %write-constraint-relaxation-result ((type odo:chance-constraint-relaxation) cr &key stream)
  (format stream "%%%constraint-relaxation: type=chance-constraint~%")
  (format stream "%%%constraint-relaxation: constraint=~A~%" (odo:name (odo:constraint-relaxation-constraint cr)))
  (format stream "%%%constraint-relaxation: value=~A~%" (odo:constraint-relaxation-value cr))
  (format stream "%%%constraint-relaxation: cost=~A~%" (odo:relaxation-cost cr))
  (format stream "%%%end-constraint-relaxation~%"))
