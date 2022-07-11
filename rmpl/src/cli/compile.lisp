(uiop:define-package #:rmpl/cli/compile
    (:use #:cl
          #:alexandria
          #:rmpl/cli/common-args
          #:rmpl/state-plan/state-plan)
  (:import-from #:adopt)
  (:import-from #:c2mop)
  (:import-from #:rmpl)
  (:import-from #:odo)
  (:export #:main))

(in-package #:rmpl/cli/compile)

(defparameter *ui*
  (adopt:make-interface
   :name "rmpl compile"
   :summary "RMPL Compiler"
   :usage "INPUT-FILE"
   :help "Compile RMPL"
   :contents (list *group-common*)))

(defun get-args (gf initial-state-name)
  (if (null initial-state-name)
      (values nil (make-hash-table))
      (let* ((gf (if (functionp gf) gf (symbol-function gf)))
             (initial-state (rmpl:get-initial-state initial-state-name))
             (arg-list (c2mop:generic-function-lambda-list gf))
             (reverse-ht (make-hash-table)))
        (values
         (mapcar (lambda (name)
                   (let ((object (rmpl:initial-state-object initial-state name t)))
                     (setf (gethash object reverse-ht) name)
                     object))
                 arg-list)
         reverse-ht))))

(defun %main (function-designator initial-state-designator)
  (multiple-value-bind (args reverse-ht)
      (get-args function-designator initial-state-designator)
    (let ((state-plan (control-program-to-state-plan function-designator args)))
      (handler-bind
          ((odo:unknown-object-externalization
             (lambda (c)
               (invoke-restart (find-restart 'use-value)
                               (gethash (odo:unknown-object-externalization-object c) reverse-ht)))))
        (odo:serialize-to-stream state-plan *standard-output*)))))

(defun main ()
  (handler-bind
      ((error (lambda (c)
                (uiop:print-condition-backtrace c)
                (uiop:quit 1))))
    (multiple-value-bind (args options)
        (adopt:parse-options *ui*)
      (when (gethash :help options)
        (adopt:print-help-and-exit *ui*))
      (assert (string= (first args) "compile"))
      (pop args)
      (unless (or
               (length= 1 args)
               (length= 2 args))
        (error "Exactly one RMPL file must be provided."))
      (let ((orig-packages (list-all-packages))
            new-packages
            main
            initial-state-designator)
        (rmpl:load-rmpl (pathname (first args)))
        (setf new-packages (set-difference (list-all-packages) orig-packages))
        (setf main (remove-if-not (lambda (x) (symbol-function x))
                                  (remove nil (mapcar (lambda (x) (uiop:find-symbol* :main x nil)) new-packages))))
        (unless (length= 1 main)
          (error "Unable to determine main function. Candidates: ~S" main))
        (unless (null (second args))
          (setf initial-state-designator
                (remove-if-not (lambda (x) (rmpl::symbol-initial-state x nil))
                               (remove nil
                                       (mapcar (lambda (x)
                                                 (uiop:find-symbol*
                                                  (uiop:standard-case-symbol-name (second args)) x nil))
                                               new-packages))))
          (unless (length= 1 initial-state-designator)
            (error "Unable to determine initial state. Candidates: ~S" initial-state-designator)))
        (%main (first main) (first initial-state-designator))))))
