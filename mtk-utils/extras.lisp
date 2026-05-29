;;; *********************************************************************
;;; *** Functions that might be useful, by are  currently removed ***
;;; *********************************************************************


;;; *********************************************************************
;;;                           ***  Binding Lists ***
;;;; *********************************************************************

;(defun create-binding-list (formal-parameters values)
;  (unless (eql (length formal-parameters) (length values))
;    (error "The number of formal-parameters in ~s doesn't agree with the number of ~
;            values supplied ~s as bindings for these parameters."
;           formal-parameters values))
;  (mapcar #'cons formal-parameters values))

;(defmacro substitute-for-bindings (expression binding-list)
;  `(sublis ,binding-list ,expression))

;(defmacro expression-operands (expression)
;  `(rest ,expression))
