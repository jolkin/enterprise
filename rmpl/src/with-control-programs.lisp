;;;; This file defines a macro WITH-CONTROL-PROGRAMS that rewrites its body,
;;;; such that any application of an RMPL control program produces the automata
;;;; locations.

(uiop:define-package #:rmpl/with-control-programs
    (:use #:cl
          #:alexandria
          #:rmpl/control-programs
          #:rmpl/doc
          #:rmpl/mop/control-program)
  (:import-from #:macroexpand-dammit
                #:macroexpand-dammit))

(in-package #:rmpl/with-control-programs)

(defsection @rmpl-dev/with-control-programs (:title "With-Control-Programs")
  "When evaluating control programs, one issue likely to crop up is that calling
an RMPL control program generic function directly returns no results (see
~@RMPL-DEV/MOP/CONTROL-PROGRAMS~). In order to make it easier to write control
programs, this section exports a macro that rewrites its body to transparently
call the correct functions to get an automaton."
  (with-control-programs macro))

(defparameter *special-forms*
  '(block catch eval-when flet function go if labels let let*
    load-time-value locally macrolet multiple-value-call
    multiple-value-prog1 progn progv quote return-from setq
    symbol-macrolet tagbody the throw unwind-protect)
  "Special forms, from Figure 3-2 of the CLHS.")

(defun rewrite-let-binding (binding)
  (if (listp binding)
      (list (first binding) (rewrite-form (second binding)))
      binding))

(defgeneric %rmpl-control-program-p (designator))

(defmethod %rmpl-control-program-p ((designator symbol))
  (and (fboundp designator)
       (typep (fdefinition designator) 'control-program-generic-function)))

(defmethod %rmpl-control-program-p ((designator function))
  (typep designator 'control-program-generic-function))

(defun rewrite-form-list (form)
  (let ((operator (first form))
        (args (rest form)))
    (cond
      ((member operator '(let let*))
       `(,operator ,(mapcar #'rewrite-let-binding (first args))
                  ,@(mapcar #'rewrite-form (rest args))))
      ((eq operator 'quote)
       `(quote ,(first args)))
      ((eq operator 'progn)
       `(progn
          ,@(mapcar #'rewrite-form args)))
      ((eq operator 'load-time-value)
       ;; CCL likes to use this a lot with MAKE-INSTANCE that has a quoted class
       ;; name. It seems to look up the class at load time. It's not clear to me
       ;; why that's legal wrt to the CLHS, but hopefully they have some way of
       ;; picking up changes to the class made at runtime...
       `(load-time-value ,@(mapcar #'rewrite-form args)))
      ((member operator *special-forms*)
       (error "Do not know how to rewrite special form ~S" operator))
      ((eq operator 'funcall)
       (let ((fun-gensym (gensym))
             (args-gensym (gensym)))
         `(let ((,fun-gensym ',(first args))
                (,args-gensym (list ,@(mapcar #'rewrite-form (rest args)))))
            (if (%rmpl-control-program-p ,fun-gensym)
                (control-program-automaton ,fun-gensym ,args-gensym)
                (apply ,fun-gensym ,args-gensym)))))
      ((eq operator 'apply)
       (let ((fun-gensym (gensym))
             (args-gensym (gensym)))
         `(let ((,fun-gensym ',(first args))
                (,args-gensym (list* ,@(mapcar #'rewrite-form (rest args)))))
            (if (%rmpl-control-program-p ,fun-gensym)
                (control-program-automaton ,fun-gensym ,args-gensym)
                (apply ,fun-gensym ,args-gensym)))))
      ;; Just pass through declarations for now. It's unclear if we need to
      ;; rewrite them (or if it's even possible to rewrite them in a sane
      ;; way)...
      ((eq operator 'declare)
       form)
      ((symbolp operator)
       ;; If we get here, this is a regular function call. Replace the call with
       ;; one that
       (let ((args-gensym (gensym)))
         `(let ((,args-gensym (list ,@(mapcar #'rewrite-form args))))
            (if (%rmpl-control-program-p ',operator)
                ;; This is an RMPL control program generic function! We can't
                ;; call it directly to get its control, program. Instead we
                ;; defer to CONTROL-PROGRAM-AUTOMATON
                (control-program-automaton ',operator ,args-gensym)
                ;; Otherwise, call like normal.
                (apply ',operator ,args-gensym)))))
      (t
       (error "Unknown error rewriting ~S" form)))))

(defun rewrite-form (form)
  (if (atom form)
      form
      (rewrite-form-list form)))

(defun rewrite-body (body)
  (loop
    :for form :in body
    :collect (rewrite-form (macroexpand-dammit form))))

(defmacro with-control-programs (() &body body)
  `(progn
     ,@(rewrite-body body)))
