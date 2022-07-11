(uiop:define-package #:rmpl/pddl
    (:use #:cl
          #:alexandria
          #:rmpl/doc
          #:rmpl/mop/control-program
          #:rmpl/mop/state-space
          #:rmpl/mop/state-space-class
          #:rmpl/pddl/names)
  (:import-from #:rmpl/lang))

(in-package #:rmpl/pddl)

(defsection @rmpl/pddl (:title "PDDL Integration")
  "Converts RMPL code to PDDL.")

(defun lambda-list-parameter-names (lambda-list)
  (multiple-value-bind (required-args
                        optional-args
                        rest-arg
                        keyword-args)
      (parse-ordinary-lambda-list lambda-list :allow-specializers t)
    `(,@(mapcar (lambda (x)
                  (if (listp x)
                      (first x)
                      x))
                required-args)
      ,@(mapcar #'first optional-args)
      ,@(when rest-arg
          (list rest-arg))
      ,@(mapcar (compose #'second #'first)
                keyword-args))))

(defun make-abstract-type-name (class-name package)
  (intern (pddl-safe-symbol class-name) package))

(defun make-concrete-type-name (class-name package)
  (intern (uiop:strcat (pddl-safe-symbol class-name) "_T") package))

(defun type-hierarchy-to-pddl-types (type-hierarchy package)
  ;; Right now, this only works if there is a single superclass.
  (assert (every (lambda (x) (length= 2 x)) type-hierarchy))
  (flet ((abstract-type-name (class-name)
           (if (eql class-name 'state-space)
               (intern "OBJECT" package)
               (make-abstract-type-name class-name package)))
         (concrete-type-name (class-name)
           (if (eql class-name 'state-space)
               (intern "OBJECT" package)
               (make-concrete-type-name class-name package))))
    (let ((odo-types (list (odo:make-pddl-type (intern "OBJECT" package) nil))))
      (dolist (cell type-hierarchy)
        (destructuring-bind (class-name . super-class-names) cell
          (push (odo:make-pddl-type (concrete-type-name class-name)
                                    (abstract-type-name class-name))
                odo-types)
          (push (odo:make-pddl-type (abstract-type-name class-name)
                                    (abstract-type-name (first super-class-names)))
                odo-types)))
      (values odo-types #'abstract-type-name #'concrete-type-name))))

(defun class-predicate-slot-names (class)
  ;; Walk through the class's direct slots to find boolean state variables.
  (let (out)
    (dolist (slot (c2mop:class-direct-slots class))
      (let ((inner-type (inner-type slot)))
        (when (subtypep inner-type 'boolean)
          ;; This is a boolean!
          (push (c2mop:slot-definition-name slot) out))))
    out))

(defun class-function-slot-names (class)
  ;; Walk through the class's direct slots to find real-valued state variables.
  (let (out)
    (dolist (slot (c2mop:class-direct-slots class))
      (let ((inner-type (inner-type slot))
            (inputp (state-space-slot-control-p slot)))
        (when (and (subtypep inner-type 'real)
                   (not inputp))
          ;; This is a real!
          (push (c2mop:slot-definition-name slot) out))))
    out))

(defun class-control-variable-slot-names (class)
  ;; Walk through the class's direct slots to find real-valued input state variables.
  (let (out)
    (dolist (slot (c2mop:class-direct-slots class))
      (let ((inner-type (inner-type slot))
            (inputp (state-space-slot-control-p slot)))
        (when (and (subtypep inner-type 'real)
                   inputp)
          ;; This is a real!
          (push (cons (c2mop:slot-definition-name slot) inner-type) out))))
    out))

(defun extract-predicates (class-names abstract-type-name)
  (let (predicate-hierarchy)
    (dolist (class-name class-names)
      (dolist (slot-name (class-predicate-slot-names (find-class class-name)))
        (push class-name (assoc-value predicate-hierarchy slot-name))))
    (mapcar (lambda (x)
              (odo:make-pddl-predicate (intern (pddl-safe-symbol (car x)) *pddl-package*)
                                       :parameters (list (odo:make-pddl-parameter
                                                          (arg-n 1)
                                                          (if (length= 1 (cdr x))
                                                              (funcall abstract-type-name (first (cdr x)))
                                                              (mapcar (curry #'funcall abstract-type-name)
                                                                      (cdr x)))))))
            predicate-hierarchy)))

(defun extract-functions (class-names abstract-type-name)
  (let (function-hierarchy)
    (dolist (class-name class-names)
      (dolist (slot-name (class-function-slot-names (find-class class-name)))
        (push class-name (assoc-value function-hierarchy slot-name))))
    (mapcar (lambda (x)
              (odo:make-pddl-function (intern (pddl-safe-symbol (car x)) *pddl-package*)
                                      :parameters (list (odo:make-pddl-parameter
                                                         (arg-n 1)
                                                         (if (length= 1 (cdr x))
                                                             (funcall abstract-type-name (first (cdr x)))
                                                             (mapcar (curry #'funcall abstract-type-name)
                                                                     (cdr x)))))))
            function-hierarchy)))

(defun extract-control-variables (class-names abstract-type-name)
  (let (control-variable-hierarchy
        control-variable-types)
    (dolist (class-name class-names)
      (dolist (slot-name-and-type (class-control-variable-slot-names (find-class class-name)))
        (push (cdr slot-name-and-type)
              (assoc-value control-variable-types (car slot-name-and-type)))
        (push class-name
              (assoc-value control-variable-hierarchy (car slot-name-and-type)))))
    (mapcar (lambda (x type)
              (setf type (cdr type))
              (assert (length= 1 type))
              (setf type (first type))
              (assert (and (length= 3 type)
                           (string-equal 'real (first type))
                           (numberp (second type))
                           (numberp (third type))))
              (odo:make-pddl-control-variable
               (intern (pddl-safe-symbol (car x)) *pddl-package*)
               (list (second type) (third type))
               :parameters (list (odo:make-pddl-parameter
                                  (arg-n 1)
                                  (if (length= 1 (cdr x))
                                      (funcall abstract-type-name (first (cdr x)))
                                      (mapcar (curry #'funcall abstract-type-name)
                                              (cdr x)))))))
            control-variable-hierarchy
            control-variable-types)))

(defun duration-form-to-pddl (f)
  (assert (and (listp f)
               (eql (first f) :simple)))
  (destructuring-bind (&key lower-bound upper-bound) (rest f)
    (assert (or (null lower-bound) (numberp lower-bound)))
    (assert (or (null upper-bound) (numberp upper-bound)))
    (cond
      ((and lower-bound upper-bound)
       (odo:odo-and
        (odo:ge (odo:lookup (intern "?DURATION" *pddl-package*)) lower-bound)
        (odo:le (odo:lookup (intern "?DURATION" *pddl-package*)) upper-bound)))
      (lower-bound
       (odo:ge (odo:lookup (intern "?DURATION" *pddl-package*)) lower-bound))
      (upper-bound
       (odo:le (odo:lookup (intern "?DURATION" *pddl-package*)) upper-bound)))))

(defun form-to-odo-expression (form args)
  (cond
    ((listp form)
     (destructuring-bind (operator &rest expr-args)
         form
       (case operator
         (rmpl/lang:increase
          (setf operator 'odo:pddl-increase))
         (rmpl/lang:decrease
          (setf operator 'odo:pddl-decrease))
         (rmpl/lang:at
          (setf operator 'odo:pddl-at))
         (rmpl/lang:over
          (setf operator 'odo:pddl-over)))
       (apply #'odo:odo-funcall operator (mapcar (rcurry #'form-to-odo-expression args) expr-args))))
    ((keywordp form)
     form)
    ((eql form '?dt)
     (odo:lookup odo:+current-time+))
    ((member form args)
     (odo:lookup (arg-n form)))
    ((numberp form)
     form)
    (t
     (error "Unable to translate ~S" form))))

(defun requires-form-to-pddl-expr (form args)
  (assert (listp form))
  (form-to-odo-expression form (list* '?dt args)))

(defun effect-form-to-pddl-expr (form args)
  (assert (listp form))
  (form-to-odo-expression form (list* '?dt args)))

(defun method-to-action (m)
  ;; FIXME: We don't look at type specializers for parameters yet.
  (let* ((parameters (mapcar (lambda (name)
                               (odo:make-pddl-parameter (arg-n name) 'object))
                             (lambda-list-parameter-names (c2mop:method-lambda-list m))))
         (duration-form (control-program-method/duration-form m))
         (duration (duration-form-to-pddl duration-form))
         (requires-form (control-program-method/requires-form m))
         (requires (requires-form-to-pddl-expr requires-form
                                               (lambda-list-parameter-names (c2mop:method-lambda-list m))))
         (effect-form (control-program-method/effect-form m))
         (effect (effect-form-to-pddl-expr effect-form
                                           (lambda-list-parameter-names (c2mop:method-lambda-list m)))))
    (odo:make-pddl-durative-action (c2mop:generic-function-name (c2mop:method-generic-function m))
                                   :parameters parameters
                                   :duration duration
                                   :condition requires
                                   :effect effect)))

(defun rmpl-world-to-pddl-action-model (&key class-designators primitive-method-designators package)
  (let* ((package (or package (make-package (gensym))))
         (*pddl-package* package)
         (class-names (mapcar (lambda (d)
                                (if (c2mop:classp d)
                                    (class-name d)
                                    d))
                              class-designators))
         (classes (mapcar #'find-class class-names))
         (primitive-methods (mapcan (lambda (d)
                                      (flet ((find-primitive-methods (gf)
                                               (remove-if-not #'control-program-method/primitive
                                                              (copy-list
                                                               (c2mop:generic-function-methods gf)))))
                                        (cond
                                          ((typep d 'control-program-method)
                                           (list d))
                                          ((symbolp d)
                                           (find-primitive-methods (fdefinition d)))
                                          (t
                                           (find-primitive-methods d)))))
                                    primitive-method-designators))
         type-hierarchy
         types
         predicates
         functions
         control-variables
         abstract-type-name
         concrete-type-name
         actions)
    ;; First, ensure all classes are finalized. This is needed to access the
    ;; effective slots definitions, plus it makes sure the class hierarchy is
    ;; well formed.
    (mapc #'c2mop:ensure-finalized classes)

    ;; Next, walk through all classes, building our type hierarchy.
    (dolist (class classes)
      (push (cons (class-name class) (mapcar #'class-name (c2mop:class-direct-superclasses class)))
            type-hierarchy))
    (multiple-value-setq (types abstract-type-name concrete-type-name)
      (type-hierarchy-to-pddl-types type-hierarchy package))

    ;; Walk through all classes, extracting the boolean state variables to turn
    ;; into predicates.
    (setf predicates (extract-predicates class-names abstract-type-name))

    ;; Walk through all classes, extracting the real valued state variables to
    ;; turn into PDDL functions.
    (setf functions (extract-functions class-names abstract-type-name))

    ;; Walk through all classes, extracting the real valued input variables to
    ;; turn into PDDL functions.
    (setf control-variables (extract-control-variables class-names abstract-type-name))

    ;; HACK: We're not considering inheritance here, yet.
    (setf actions (mapcar #'method-to-action primitive-methods))

    (values (odo:make-pddl-domain 'rmpl '(:typing)
                                  :types types
                                  :predicates predicates
                                  :functions functions
                                  :control-variables control-variables
                                  :actions actions)
            types type-hierarchy class-names predicates functions
            control-variables
            actions)))
