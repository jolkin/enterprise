(uiop:define-package #:opsat-v3-fzn-solver/fzn-solver
  (:use #:cl)
  (:local-nicknames (#:alex #:alexandria))
  (:export #:main))

(in-package #:opsat-v3-fzn-solver/fzn-solver)

(defparameter *option-all-solutions*
  (adopt:make-option
   :all-solutions-p
   :short #\a
   :help "Print all solutions"
   :reduce (constantly t)))

(defparameter *option-free-search-p*
  (adopt:make-option
   :free-search-p
   :short #\f
   :help "Perform a free search (can ignore search annotations)"
   :reduce (constantly t)))

(defparameter *option-number-of-solutions*
  (adopt:make-option
   :number-of-solutions
   :short #\n
   :help "Produce N solutions."
   :parameter "N"
   :reduce #'adopt:last))

(defparameter *option-help*
  (adopt:make-option
   :help
   :long "help"
   :help "Print help and exit"
   :reduce (constantly t)))

(defparameter *ui*
  (adopt:make-interface
   :name "opsat-fzn"
   :summary "OpSat Flatzinc solver"
   :usage "opsat-fzn [OPTIONS] file.fzn"
   :help "Run OpSat as a Flatzinc solver"
   :contents (list *option-all-solutions*
                   *option-free-search-p*
                   *option-number-of-solutions*
                   *option-help*)))

(defun main ()
  "Run fzn-opsat!"
  (multiple-value-bind (args opts)
      (adopt:parse-options *ui*)
    (when (gethash :help opts)
      (adopt:print-help-and-exit *ui*))
    (remhash :help opts)
    (assert (alex:length= 1 args))
    ;; FIXME: What we print will have to change once we support timeouts.
    (let ((solution-found-p nil))
      (apply 'opsat-v3:solve-flatzinc
             (uiop:parse-unix-namestring (first args))
             (lambda (solution)
               (setf solution-found-p t)
               (odo:write-flatzinc-solution solution :stream *standard-output*))
             (alex:hash-table-plist opts))
      (cond
        ((and solution-found-p (gethash :all-solutions-p opts))
         (format *standard-output* "==========~%"))
        ((not solution-found-p)
         (format *standard-output* "=====UNSATISFIABLE=====~%"))))
    t))
