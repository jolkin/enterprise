(uiop:define-package #:opsat-v3/flatzinc
  (:use #:cl
        ;;#:alexandria
        ;;#:anaphora
        #:iterate)
  (:local-nicknames (#:alex #:alexandria))
  ;;(:import-from #:swank)
  ;; (:import-from #:uiop
  ;;               #:*stderr*
  ;;               #:*stdout*)
  ;; (:import-from #:unix-opts)
  (:import-from #:odo)
  ;;(:import-from #:opsat-v3)
  ;;(:export #:main)
  (:export #:compute-priority-and-split-rules
           #:extract-output-vars))

(in-package #:opsat-v3/flatzinc)

;; (defparameter *slime-begin* nil
;;   "When starting fzn-opsat, wait until this value is T before starting. Used
;; when turning on swank.")

;; (opts:define-opts
;;   (:name :all-solutions
;;    :description "Provide all solutions"
;;    :short #\a)
;;   #+:opsat-v3-bin/swank
;;   (:name :swank
;;    :description "Start swank"
;;    :long "swank")
;;   #+:opsat-v3-bin/swank
;;   (:name :swank-port
;;    :description "Set port swank listens on. Defaults to 4005"
;;    :long "swank-port"
;;    :arg-parser #'parse-integer
;;    :meta-var "PORT")
;;   #+:opsat-v3-bin/swank
;;   (:name :swank-interface
;;    :description "Set interface swank listens on. Defaults to 127.0.0.1"
;;    :arg-parser #'identity
;;    :meta-var "INTERFACE"
;;    :long "swank-interface")
;;   (:name :help
;;    :description "Print help and exit"
;;    :long "help"))

(defun make-int-search-lambda (vars order split-rule)
  "Make a lambda used for int search annotations."
  (let ((vars (remove-if-not #'stringp vars)))
    (lambda (csp)
      ;; Find the variable to split on.
      (let ((var
              (ecase order
                (:fzn/input-order
                 (find-if-not #'odo:assigned-p vars :key (alex:curry #'odo:state-space-get csp)))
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
                 (find-if-not #'odo:assigned-p vars :key (alex:curry #'odo:state-space-get csp))))))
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
      (unless (listp instr)
        (error "malformed"))
      (destructuring-bind (type vars order split-rule complete) instr
        (assert (eql complete :fzn/complete))
        (ecase type
          (:fzn/int-search
           ;; This matches an integer search rule.
           (push (make-int-search-lambda vars order split-rule)
                 sub-functions))
          (:fzn/bool-search
           ;; This matches a boolean search rule.
           (push (make-bool-search-lambda vars order split-rule)
                 sub-functions)))))
    (alex:nreversef sub-functions)

    (lambda (csp)
      (iterate
        (for f :in sub-functions)
        (for assertions := (funcall f csp))
        (when assertions (return assertions))))))

(defun %get-variable-group (csp name)
  (let ((vector-spec (alex:assoc-value (odo:annotation csp :fzn/variable-vectors)
                                  name :test #'equal)))
    (when vector-spec
      (mapcar (lambda (spec)
                (unless (listp spec)
                  (error "Unknown"))
                (ecase (first spec)
                  (:var
                   (odo:state-space-get csp (second spec)))
                  (:const
                   (second spec))))
              vector-spec))))

(defun extract-output-vars (csp)
  "Return a list of variables representing output vars in the flatzinc problem."
  (let ((out ()))
    (loop
      :with it := (odo:state-space-iterator csp)
      :until (odo:it-done it)
      :for variable := (odo:it-next it)
      :for output-annotation := (odo:annotation variable :fzn/output-var)
      :if output-annotation
        :do (push variable out)
      :end)
    (loop
      :for (group-name . group-annotations) :in (odo:annotation csp :fzn/variable-group-annotations)
      :for dlist := (first (getf group-annotations :fzn/output-array))
      :unless (null dlist)
        :do
           (alex:appendf out (coerce (%get-variable-group csp group-name) 'list)))
    out))
