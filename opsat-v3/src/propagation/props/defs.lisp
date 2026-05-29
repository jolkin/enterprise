(uiop:define-package #:opsat-v3/propagation/props/defs
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/state-space/vars/defs
          #:alexandria))

(in-package :opsat-v3/propagation/props/defs)

(defsection @opsat-v3-dev/propagation/props/defs (:title "Propagators")
  "This section describes the internal functions for defining
propagators.

The job of a propagator is to reduce the domain of variables by
removing values that are inconsistent with the constraints. A
propagator must define several things.

1. First, a structure must be defined to hold the state of the
propagator.

2. A copying function must be defined (see `COPY-PROPAGATOR`).

3. A propagation function must be defined (see `DEFINE-PROPAGATOR`)."
  (define-propagator macro)
  (conflict-found condition)
  (conflict-found/conflict generic-function)
  (propagation-failure condition)
  (propagation-failure/conflict generic-function)
  (run-propagator! generic-function)
  (fail function)
  (prop-base structure)
  (prop-base/index function)
  (prop-base/generation function)
  (propagator/subscribe! generic-function)
  (propagator/split-advice generic-function)
  (propagator/split-count generic-function)
  (propagator/can-split-p generic-function)
  (propagator/describe generic-function)
  (propagator-description generic-function)
  (*propagator-slots* variable)
  (*propagator-parents* variable)
  (prop-var-ref/index function)
  (prop-var-ref-p function))

(define-condition propagation-failure ()
  ((conflict
    :initform nil
    :initarg :conflict
    :reader propagation-failure/conflict)))

(define-condition conflict-found ()
  ((conflict
    :initform nil
    :initarg :conflict
    :reader conflict-found/conflict)))

(defvar *propagator-slots* nil)

(defvar *propagator-parents* nil)

(defstruct (prop-base (:copier nil)
                      (:conc-name prop-base/))
  (index nil)
  (generation 0 :type fixnum))

(defstruct (prop-var-ref (:copier nil)
                         (:conc-name prop-var-ref/))
  index)

(defun map-slot-descriptions (descs)
  (loop :for (name init-form . options) :in descs
     :unless (getf options :read-only)
     :collect (list (intern (concatenate 'string (string name) (string '-generation)))
                    0 :type 'fixnum)
     :collect (list name init-form
                    :read-only (getf options :read-only)
                    :type
                    (ecase (getf options :type)
                      (:variable-vector
                       ;; If we're guaranteed that the vector will
                       ;; contain only variables, we can skip the
                       ;; boxing of the indices in `prop-var-ref`
                       ;; structures and just pack in the raw indices.
                       '(array fixnum (*)))
                      ((:variable-or-constant-vector :constant-vector)
                       'simple-vector)
                      (:variable
                       'fixnum)
                      (:variable-or-constant
                       t)
                      (:predicate
                       t)
                      (:boolean
                       'boolean)
                      (:real
                       'real)
                      (:int
                       'integer)
                      (:function
                       'function)
                      (:list
                       'list)))))

(defun make-constructor (struct-name slot-defs real-constructor-name)
  (let* ((c-name (intern (concatenate 'string (string 'make-) (string struct-name))))
         (slot-names (mapcar #'first slot-defs))
         (slot-keys (mapcar #'make-keyword slot-names)))
    `(defun ,c-name (&key ,@slot-names)
       (,real-constructor-name
        ,@(mapcan (lambda (key name)
                    `(,key
                      ,(ecase (getf (rest (assoc-value slot-defs name)) :type)
                         (:variable
                          `(var-base/index ,name))
                         (:variable-vector
                          `(map-into (make-array (length ,name) :element-type 'fixnum
                                                                :adjustable t
                                                                :fill-pointer t)
                                     #'var-base/index ,name))
                         (:variable-or-constant
                          `(if (var-base-p ,name)
                               (make-prop-var-ref :index (var-base/index ,name))
                               ,name))
                         (:variable-or-constant-vector
                          `(map-into (make-array (length ,name))
                                     (lambda (x)
                                       (if (var-base-p x)
                                           (make-prop-var-ref :index (var-base/index x))
                                           x))
                                     ,name))
                         ((:boolean :real :int :constant-vector :predicate :function :list)
                          name))))
                  slot-keys slot-names)))))

(defmacro define-propagator (name-and-options &rest slot-descriptions)
  "Defines the data structure used to keep track of the propagator
state, as well as a constructor that takes objects such as variables,
and stores them appropriately.

`NAME-AND-OPTIONS` must be a symbol or a list of the form `(NAME &REST
OPTIONS)`. The recognized options are:

+ `(:INCLUDE PARENT-NAME)` - Inherit slots from `PARENT-NAME`.

+ `(:ABSTRACT BOOL)` - Mark this propagator as abstract (i.e., it
shouldn't be instantiated directly).

Each `SLOT-DESCRIPTION` must be of the form: `(SLOT-NAME &KEY TYPE
READ-ONLY)`. The `TYPE` argument is required. The following types are
recognized:

+ `:VARIABLE` - The object held in this slot will be a variable.

+ `:VARIABLE-VECTOR` - A vector of variables will be held in this
slot.

+ `:PREDICATE` - A predicate will be held in this slot.

+ `:BOOLEAN`, `:REAL`, `:CONSTANT-VECTOR` denote `BOOLEAN`, `REAL`,
and `(SIMPLE-ARRAY T (*))` types respectively.

+ `:VARIABLE-OR-CONSTANT` - the slot may hold either a variable or
some arbitrary lisp value.

+ `:VARIABLE-OR-CONSTANT-VECTOR` - The slot will hold a vector and it
may contain constants or variables.

###### Implementation Details ######

This macro expands into a `DEFSTRUCT` form and a `MAKE-<NAME>`
function. The type information is additionally stored for use by
`WITH-PROPAGATION-LEXICAL-ENV`.

In order to save space and prevent needless copying, raw pointers to
variables are not actually stored in the structure. Instead, only the
variable ID is stored. `WITH-PROPAGATION-LEXICAL-ENV` handles the
dereferencing appropriately.

If a slot is known to hold only a variable, then only its index is
stored (as a `FIXNUM`). If it's a vector of variables, then
a `(SIMPLE-ARRAY FIXNUM (*))` is used. If the slot may hold a
variable, then the variable ID is boxed inside a `PROP-VAR-REF`
structure.

To support lazy copying, each writeable slot has an additional slot
named `<SLOT-NAME>-GENERATION` is also created, storing a `FIXNUM`
containing the generation when the slot was last modified."
  (let* ((name-and-options (ensure-list name-and-options))
         (name (first name-and-options))
         (parent (or (second (find :include (rest name-and-options) :key #'first))
                     'prop-base))
         (abstract-p (second (find :abstract (rest name-and-options) :key #'first)))
         (copier-name (intern (concatenate 'string (string '%copy-)
                                           (string name))))
         (constructor-name (intern (concatenate 'string (symbol-name '%make-)
                                                (string name))))
         (conc-name (concatenate 'string "%" (string name) "/")))
    (setf (assoc-value *propagator-slots* name) slot-descriptions)
    (setf (assoc-value *propagator-parents* name) parent)
    `(progn
       (defstruct (,name (:copier ,copier-name)
                         (:conc-name ,conc-name)
                         (:include ,parent)
                         (:constructor ,constructor-name))
         ,@(map-slot-descriptions slot-descriptions))
       ,(unless abstract-p
          (make-constructor name (if (eql parent 'prop-base)
                                     slot-descriptions
                                     (assoc-value *propagator-slots* parent))
                            constructor-name)))))

(defgeneric propagator/subscribe! (propagator constraint-system state-space))

(defgeneric propagator/split-advice (propagator constraint-system state-space))

(defgeneric propagator/split-count (propagator constraint-system state-space))

(defgeneric propagator/can-split-p (propagator)
  (:method (p)
    nil))

(defgeneric propagator/describe (propagator)
  (:method (propagator)
    (list (symbol-name (class-name (class-of propagator))))))

(defgeneric run-propagator! (p constraint-system state-space))

(defgeneric propagator-description (p))

(defun fail (&optional reason external-reason)
  (when external-reason
    (signal 'conflict-found :conflict external-reason))
  (error 'propagation-failure :conflict reason))
