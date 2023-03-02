(in-package #:pike)

;; Odo to Pike
(defun odo-var->pike-var (odo-var)
  "Converts an odo var to a pike var. Adds ∘ to the domain values if the variable is conditional."
  (let (pike-var domain)
    ;; Set the domain to be '(y n) if the variable is boolean
    (if (odo:boolean-domain-p odo-var)
        (setf domain (list "y" "n"))
        (setf domain (odo:value-list odo-var)))

    ;; Add "∘" to domain values if the variable is conditional
    (when (odo:conditional-variable-p odo-var)
      (push"∘" domain))

    (setf pike-var
          (make-instance 'decision-variable
                         :name (format nil "~a" (odo:name odo-var))
                         :domain domain
                         :controllable? (not (typep (odo:type odo-var) 'odo:odo-uncontrollable-variable))))
    pike-var))

(defun redefine-inactive (partial-assignment)
  "Redefines odo:+variable-inactive-value+ to be ∘, which Pike understands better."
  (if (eql partial-assignment odo:+variable-inactive-value+)
      "∘"
      partial-assignment))



;; Pike to Odo
(defun pike-var->odo-var (pike-var)
  "Converts a Pike variable to an Odo variable."
  (let (odo-var)
    ;; If the variable has ∘ in its domain, then it is conditional
    ;; Conditional variables may only take on a value from their domain that is not ∘ when they are active. This is slightly different than the Odo implementation of conditional variables.
    (cond ((find "∘" (decision-variable-values pike-var) :test #'equal)
           (setf odo-var (odo:make-conditional-variable
                            'member
                            :name (decision-variable-name pike-var)
                            :members (remove  "∘" (decision-variable-values pike-var) :test #'equal)
                            :uncontrollable-p (uncontrollable? pike-var))))
          (t (setf odo-var (odo:make-variable
                            'member
                            :name (decision-variable-name pike-var)
                            :members (decision-variable-values pike-var)
                            :uncontrollable-p (uncontrollable? pike-var)))))

    odo-var))
