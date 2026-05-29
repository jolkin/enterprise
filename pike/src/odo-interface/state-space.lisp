(in-package #:pike)


;; Odo to Pike
(defun add-odo-vars-to-pike-ss (vars pike-ss)
  "Adds Odo variables to an existing Pike State Space. If a variable is conditional, add the appropriate active_v variable."
  (dolist (var vars)
    ;; If the variable is in the state space already, we don't need to add it.
    (handler-case (find-variable pike-ss (decision-variable-name (odo-var->pike-var var)))
      ;; Otherwise (we encounter a variable-not-found-error)
      (variable-not-found-error (c)
        (declare (ignore c))

        ;; Add the variable itself
        (pike-add-variable! pike-ss (odo-var->pike-var var))


        ;; If conditional, add the active_v variable
        ;; Convert variable name to string
        (if (odo:conditional-variable-p var)
            (pike-add-variable! pike-ss (make-instance 'decision-variable
                                                       :name (concatenate 'string "active_" (format nil "~a" (odo:name var)))
                                                       :domain (list "y" "n")))))))
  pike-ss)

(defun odo-ss->pike-ss (odo-ss)
  "Creates a new Pike SS from an Odo SS."
  (let ((pike-ss (make-state-space-bits)))
    (add-odo-vars-to-pike-ss  (odo:state-space-list odo-ss) pike-ss)
    pike-ss))


;; Pike to Odo
(defun add-pike-vars-to-odo-ss (vars odo-ss)
  "Adds Pike variables to an existing Odo State Space. Excludes the
active_v variables, as they are encapsulated by the conditional Odo
variables."
  (dolist (var vars)
    (if (not (search "active" (decision-variable-name var) :test #'equal))
        (odo::state-space-add! odo-ss (pike-var->odo-var var)))
    odo-ss))

(defun get-odo-var-from-pike-ss (odo-var pike-ss)
  "Gets the Pike variable representation of an Odo var from a given
state space."
  ;; Not sure why I need to convert from odo var to pike var before getting the name
  ;; There should be a workaround here, so TODO is to find that workaround
  (find-variable pike-ss (decision-variable-name (odo-var->pike-var odo-var))))
