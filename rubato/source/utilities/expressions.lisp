(in-package #:rubato/utilities)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; EXPRESSION TYPE PREDICATES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun expression/operator (expr)
  (first expr))

(defun expression/arguments(expr)
  (rest expr))

(defun expression/linear-p (expr)
  (eql (expression/operator expr) :linear))

(defun expression/linear-inequality-p (expr)
  (and (find (expression/operator expr) '(:< :<= :> :>=))
       (expression/linear-p (first (expression/arguments expr)))
       (numberp (second (expression/arguments expr)))))

(defun expression/conjunction-p (expr)
  (eql (expression/operator expr) :and))

(defun expression/disjunction-p (expr)
  (eql (expression/operator expr) :or))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; NUM-OPT MAPPINGS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar *varmap*)

(declaim (inline map-expression-to-num-opt))
(defun map-expression-to-num-opt (expression
                                  &key (varmap *varmap* top-level-p))
  (destructuring-bind (operator &rest arguments)
      (ensure-list expression)
    (if top-level-p
        (let ((*varmap* varmap))
          (apply #'%map-expression operator arguments))
        (apply #'%map-expression operator arguments))))

(defgeneric %map-expression (operator &rest arguments))

(defmethod %map-expression ((op number) &rest arguments)
  (assert (null arguments))
  op)

(defun %map-expression-arithmetic (op terms)
  (apply (ecase op (:+ #'e+)
                   (:- #'e-)
                   (:* #'e*)
                   (:/ #'e/))
         (mapcar (lambda (s)
                   (etypecase s
                     (number s)
                     (numeric-variable (gethash s *varmap*))
                     (list (map-expression-to-num-opt s))))
                 terms)))

(defmacro make-arithmetic-mapping-methods ()
  (let ((methods))
    (dolist (op `(:+ :- :* :/))
      (push `(defmethod %map-expression ((op (eql ,op)) &rest terms)
               (%map-expression-arithmetic op terms))
             methods))
    `(progn
       ,@methods)))

(make-arithmetic-mapping-methods)

(defmethod %map-expression ((op (eql :linear)) &rest vectors)
  (destructuring-bind (variables coefficients)
      vectors
    (apply #'e+ (mapcar (lambda (v c)
                          (e* (gethash v *varmap*) c))
                        variables coefficients))))

(defmethod %map-expression ((op (eql :cdf)) &rest dist-var)
  (destructuring-bind (distribution variable)
      dist-var
    (ecdf distribution (gethash variable *varmap*))))

(defun %map-expression-inequality (op lhs-rhs)
  (destructuring-bind (expression bound)
      lhs-rhs
    (make-instance 'expression-constraint
                   :expression (map-expression-to-num-opt expression)
                   (ecase op ((:< :<=) :upper-bound)
                             ((:> :>=) :lower-bound)) bound)))

(defmacro make-inequality-mapping-methods ()
  (let ((methods))
    (dolist (op `(:< :<= :>= :>))
      (push `(defmethod %map-expression ((op (eql ,op)) &rest lhs-rhs)
               (%map-expression-inequality op lhs-rhs))
             methods))
    `(progn
       ,@methods)))

(make-inequality-mapping-methods)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; NEGATIONS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun negate-expression (expr)
  (let ((op (expression/operator expr)))
    (ecase op
      ((:and)
       `(:or ,@(mapcar #'negate-expression
                       (expression/arguments expr))))
      ((:< :<= :>= :>)
       (let ((new-expr (copy-tree expr)))
         (setf (first new-expr) (ecase op (:< :>=)
                                          (:<= :>)
                                          (:>= :<)
                                          (:> :<=)))
         new-expr)))))
