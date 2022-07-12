(uiop:define-package #:opsat-v3-fzn-solver/fzn-solver
    (:use #:cl
          #:alexandria
          #:anaphora
          #:iterate
          #:trivia)
  (:import-from #:swank)
  (:import-from #:uiop
                #:*stderr*
                #:*stdout*)
  (:import-from #:unix-opts)
  (:import-from #:odo)
  (:import-from #:opsat-v3)
  (:export #:main))

(in-package #:opsat-v3-fzn-solver/fzn-solver)

(defparameter *slime-begin* nil
  "When starting fzn-opsat, wait until this value is T before starting. Used
when turning on swank.")

(opts:define-opts
  (:name :all-solutions
   :description "Provide all solutions"
   :short #\a)
  #+:opsat-v3-bin/swank
  (:name :swank
   :description "Start swank"
   :long "swank")
  #+:opsat-v3-bin/swank
  (:name :swank-port
   :description "Set port swank listens on. Defaults to 4005"
   :long "swank-port"
   :arg-parser #'parse-integer
   :meta-var "PORT")
  #+:opsat-v3-bin/swank
  (:name :swank-interface
   :description "Set interface swank listens on. Defaults to 127.0.0.1"
   :arg-parser #'identity
   :meta-var "INTERFACE"
   :long "swank-interface")
  (:name :help
   :description "Print help and exit"
   :long "help"))

(defun make-int-search-lambda (vars order split-rule)
  "Make a lambda used for int search annotations."
  (let ((vars (remove-if-not #'stringp vars)))
    (lambda (csp)
      ;; Find the variable to split on.
      (let ((var
              (ecase order
                (:fzn/input-order
                 (find-if-not #'odo:assigned-p vars :key (curry #'odo:state-space-get csp)))
                (:fzn/first-fail
                 (iter
                   (for var-name :in vars)
                   (for var := (odo:state-space-get csp var-name))
                   (when (odo:assigned-p var) (next-iteration))
                   (finding var :minimizing (odo:size var)))))))
        (when var
          (when (stringp var)
            (setf var (odo:state-space-get csp var)))
          (ecase split-rule
            (:fzn/indomain-min
             (let ((min-val (odo:min-val var)))
               `(((,var := ,min-val)) ((,var :> ,min-val)))))
            (:fzn/indomain-max
             (let ((max-val (odo:max-val var)))
               `(((,var := ,max-val)) ((,var :< ,max-val)))))))))))

(defun make-bool-search-lambda (vars order split-rule)
  "Make a lambda used for bool search annotations."
  (let ((vars (remove-if-not #'stringp vars)))
    (lambda (csp)
      ;; Find the variable to split on.
      (let ((var
              (ecase order
                (:fzn/input-order
                 (find-if-not #'odo:assigned-p vars :key (curry #'odo:state-space-get csp))))))
        (when var
          (when (stringp var)
            (setf var (odo:state-space-get csp var)))
          (ecase split-rule
            (:fzn/indomain-min
             `(((,var := nil)) ((,var := t))))
            (:fzn/indomain-max
             `(((,var := t)) ((,var := nil))))))))))

(defun compute-priority-and-split-rules (csp)
  "Compute a lambda used for splitting based on user annotations."
  (let ((seq-search (first (odo:annotation csp :fzn/seq-search)))
        (sub-functions nil))
    (dolist (instr seq-search)
      (ematch instr
        ((list :fzn/int-search vars order split-rule :fzn/complete)
         ;; This matches an integer search rule.
         (push (make-int-search-lambda vars order split-rule)
               sub-functions))
        ((list :fzn/bool-search vars order split-rule :fzn/complete)
         ;; This matches a boolean search rule.
         (push (make-bool-search-lambda vars order split-rule)
               sub-functions))))
    (nreversef sub-functions)

    (lambda (csp)
      (iterate
        (for f :in sub-functions)
        (for assertions := (funcall f csp))
        (when assertions (return assertions))))))

(defun main ()
  "Run fzn-opsat!"
  ;;(format *stderr* "arguments: ~S~%" (uiop:command-line-arguments))
  ;;(swank:create-server :port 1717 :dont-close t)
  (multiple-value-bind (opts free-args)
      (opts:get-opts)
    (when (getf opts :help)
      (opts:describe)
      (uiop:quit))
    (when (and (getf opts :swank)
               (uiop:featurep :opsat-v3-bin/swank))
      (let ((interface (getf opts :swank-interface))
            (port (getf opts :swank-port))
            (*standard-output* *error-output*))
        (swank:create-server :port port
                             :interface interface)
        (loop :until *slime-begin*
              :do (sleep 0.5))))
    (assert (length= 1 free-args))
    (let ((all-solutions-p (getf opts :all-solutions))
          (fzn-file (first free-args)))
      (let ((csp (odo:read-csp-from-file fzn-file :file-format :flatzinc))
            (solver))
        (assert csp)
        (when (odo:annotation csp :fzn/seq-search)
          (setf (odo:annotation csp :opsat/split-function) (compute-priority-and-split-rules csp)))
        (setf solver (opsat-v3:make-csp-solver csp
                                               :search-method (if all-solutions-p
                                                                  :depth-first
                                                                  :branch-and-bound)))
        (loop
          :for solution := (opsat-v3:next-solution solver)
          :while solution
          :do (odo:write-flatzinc-solution solution :stream *stdout*)
          :while all-solutions-p)
        (fresh-line *stdout*)
        (when all-solutions-p
          (format *stdout* "==========~%"))
        (uiop:quit)))))
