;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 1999 - 2010 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.
;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.
;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)

;; Fix:
;;; o If a constraint-type-name is supported by multiple constraint systems,
;;;   mixed class will instantiate constraint within the first component it
;;;   finds, without checking or warning that there are multiple supporters.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;          Essential Mixed Constraint System Class
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass Essential-Mixed-Constraint-System (essential-constraint-system)
  ((component-specifications
    :initform '()
    :initarg :component-specifications
    :documentation "List of constraint system classes or specifications,
                    used to implement each component constraint system of CONSTRAINT SYSTEM.
                    component specification := constraint-system-class or
                                               (constraint-system-class :keyword1 value1 :keyword2 value2) ")

   (component-constraint-systems
    :initform '()
    :documentation "List of component constraint systems,
                    used to implement CONSTRAINT SYSTEM.")

   (inconsistent-component-constraint-system
    :initform :none
    :documentation "An element of component constraint system,
                    that was inconsistent in the last call to CONSISTENT?."))

  (:documentation "An essential class for constraint-systems
                   implemented as a set of component constraint-systems,
                   coupled only through shared conditional variables."))

(defmethod setup-constraint-system-elements! ((constraint-system essential-mixed-constraint-system))
  "See documentation associate with generic function.
  Sets up the component constraint-systems of CONSTRAINT-SYSTEM.
  + CONSTRAINT-SYSTEM is an essential-mixed-constraint-system object."

  ;; Instantiate the component constraint systems.
  (with-slots (component-constraint-systems component-specifications) constraint-system

    (debug-print-for :itc t "Setting up constraint-system with elements ~a"
                     component-specifications)

    (when (null component-specifications)
      (error "No types specified for component constraint systems of mixed constraint system ~a.  Needs at least one."
             constraint-system))

    (loop for specification in component-specifications
       for component = (cond ((listp specification)

                              ;; specification := (constraint-system-class :keyword1 value1 :keyword2 value2)

                              (apply #'make-instance specification))

                             (:otherwise

                              ;; specification := constraint-system-class

                              (unless (subtypep specification 'essential-constraint-system)

                                (error "Component constraint system type ~a is not of type essential-constraint-system."
                                       specification))

                              (apply #'make-instance specification '())))
       do (debug-print-for :itc t "Type of constraint system component ~a is ~a."
                           component (type-of component))

       collecting component into new-components

       finally (setq component-constraint-systems new-components))

    (debug-print-for :itc t "Created constraint-system components ~a."
                     component-constraint-systems))

  T)

;;; Fix:
;;; o Check, are there no components instantiated when this is called during initialization?
(defmethod constraint-type-class ((constraint-system essential-mixed-constraint-system)
                                  (constraint-type-name T))

  "=> (CONSTRAINT-CLASS COMPONENT-CONSTRAINT-SYSTEM)

   + CONSTRAINT-SYSTEM is a mixed constraint-system with associated components.
   + CONSTRAINT-TYPE-NAME is the external name of a constraint type supported
     by one of CONSTRAINT-SYSTEM's components.

   + COMPONENT-CONSTRAINT-SYSTEM is a component of constraint-system,
     of type ESSENTIAL-CONSTRAINT-SYSTEM, that supports constraints of
     type CONSTRAINT-TYPE-NAME.
   + CONSTRAINT-CLASS is the class type that implements CONSTRAINT-TYPE-NAME.

   If no component implements constraint-type-name,
   returns (values :unrecognize-type nil)."
  (with-slots (component-constraint-systems) constraint-system

    ;; Look up the component constraint system that supports type-name,
    ;; and the constraint class to instantiate.

    (debug-print-for :cs t "Searching for handler of type ~a in components ~a."
                     constraint-type-name component-constraint-systems)

    (loop for ccs in component-constraint-systems
       for constraint-class = (constraint-type-class ccs constraint-type-name)

       do (debug-print-for :itc t "Looking up ~a for ~a produces ~a."
                           constraint-type-name ccs constraint-class)

       unless (eql constraint-class :UNRECOGNIZED-TYPE)

       do (return (values constraint-class ccs))

       finally (return (values :UNRECOGNIZED-TYPE nil)))))

(defmethod constraint-type-class ((constraint-system essential-mixed-constraint-system)
                                  (constraint-type-name (eql :DEFAULT)))

  "Handles the case when the default constraint-type is requested.
   This is the type specified in the constraint-type slot of
   mixed CONSTRAINT-SYSTEM.

   See generic function's documentation string."

  (with-slots (default-constraint-type-name) constraint-system

    ;; Normally, the default is a defined constraint-type-name.
    (constraint-type-class constraint-system default-constraint-type-name)))


(defmethod new-constraint ((constraint-system essential-mixed-constraint-system)
                           &rest constraint-description
                           &key (source nil) (type :default) &allow-other-keys)

  "=> essential-constraint instance.
   See documentation string associated with generic function. Note:

   + TYPE is the name of a defined constraint type for a component constraint
     system of CONSTRAINT-SYSTEM, such as, :SIMPLE-TEMPORAL or :ALL-DIFF."

  (debug-print-for :cs t "Looking for component system and constraint type for ~a."
                   type)

  (multiple-value-bind (constraint-class associated-constraint-system)
      (constraint-type-class constraint-system type)

    (check-valid-constraint-class! constraint-system type constraint-class
                                   :instantiating-new-constraint)

    (debug-print-for :cs t "Creating constraint ~a for ~a using ~a."
                     constraint-description associated-constraint-system constraint-class)

    (when (eql constraint-class :UNRECOGNIZED-TYPE)
      (error "~a is not a defined constraint-type for ~a."
             type constraint-system))

    (debug-print-for :cs t "Instantiating constraint of type ~a within ~a."
                     constraint-class associated-constraint-system)

    ;; (format t "~% ** Mixed, Essential NEW-CONSTRAINT of ~a, Passes to ~a."
    ;;         constraint-description associated-constraint-system)

    (apply 'make-instance
           constraint-class
           :constraint-system associated-constraint-system
           :source source
           (remove-from-plist constraint-description :source))))

(defmethod insert-constraint ((mixed-constraint-system essential-mixed-constraint-system)
                              (constraint essential-constraint))

  "See documentation string for defgeneric.
   Default method does nothing."

  (with-slots (constraint-system) constraint

    ;; (format t "~% ** Mixed INSERT-CONSTRAINT ~a, Passes to ~a." constraint constraint-system)

    (insert-constraint constraint-system constraint)))


(defmethod mark-inserted! ((constraint-system essential-mixed-constraint-system)
                           (constraint essential-constraint))

  "See documentation string for generic function.
   Waits to mark until inserted into component constraint-system."

  ;; (format t "~% ** Mixed MARK-INSERTED ~a, defers." constraint)

  T)

(defmethod remove-constraint ((mixed-constraint-system essential-mixed-constraint-system)
                              (constraint essential-constraint))

  "See documentation string of defgeneric.
   This method removes constraint from the appropriate component constraint system."

  (with-slots (constraint-system) constraint

    ;; (format t "~% ** Mixed REMOVE-CONSTRAINT ~a, Passes to ~a." constraint constraint-system)

    (remove-constraint constraint-system constraint)))


(defmethod mark-removed! ((constraint-system essential-mixed-constraint-system)
                          (constraint essential-constraint))

  "See documentation string for generic function.
   Waits to mark until removed from component constraint-system."

  ;; (format t "~% ** Mixed MARK-REMOVED ~a, defers." constraint)

  T)

(defmethod consistent? ((mixed-constraint-system essential-mixed-constraint-system)
                        &rest remaining-args)

  "See documentation associated with defgeneric.
   Checks consistency of all component constraint systems,
   If inconsistent, returns, from conflict from the responsible component."

  (with-slots (component-constraint-systems inconsistent-component-constraint-system)
      mixed-constraint-system

    (setq inconsistent-component-constraint-system :NONE)

    (loop for cs in component-constraint-systems
       do (multiple-value-bind (consistent? conflict)
              (apply #' consistent? cs remaining-args)

            (unless consistent?

              (setq inconsistent-component-constraint-system cs)
              (return (values nil conflict))))

       finally (values T nil))))

(defmethod externalize-conflict ((constraint-system essential-mixed-constraint-system)
                                 conflict &rest remaining-args)

  "See documentation associated with generic function.
   Requires that conflict is the result of the most recent call
   to consistent? for constraint-system."

  (with-slots (inconsistent-component-constraint-system) constraint-system

    (when (eql inconsistent-component-constraint-system :none)
      (error "Trying to externalize conflict ~a for ~a, but no inconsistent component constraint-system indicated."
             conflict constraint-system))

    (apply #'externalize-conflict inconsistent-component-constraint-system conflict remaining-args)))
