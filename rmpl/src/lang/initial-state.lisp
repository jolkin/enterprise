;;;; This file contains the frontend macros to define initial states.

(uiop:define-package #:rmpl/lang/initial-state
    (:use #:cl
          ;; #:alexandria
          ;; #:rmpl/declarations
          #:rmpl/doc
          #:rmpl/initial-states
          ;; #:rmpl/mop/control-program
          #:rmpl/namespaces
          ;; #:rmpl/with-control-programs
          )
  (:import-from #:rmpl/lang/symbol-defs
                #:define-initial-state))

(in-package #:rmpl/lang/initial-state)

(defsection @rmpl/lang/initial-state (:title "Initial State"
                                      :export t)
  "This section describes how to create initial states."
  (define-initial-state macro))


;; * define-initial-state

(defmacro define-initial-state (name lambda-list &rest options)
  (let ((objects-alist nil)
        (objects (cdr (find :objects options :key #'car))))
    (dolist (object-desc objects)
      (push (cons (car object-desc)
                  (list* 'lambda lambda-list (cdr object-desc)))
            objects-alist))
    `(setf (symbol-initial-state ',name)
           (lambda ,lambda-list
             (make-instance 'initial-state
                            :objects-alist ',objects-alist)))))
