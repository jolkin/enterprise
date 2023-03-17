(uiop:define-package #:opsat-v3/test/propagators/framework
    (:use #:cl
          #:alexandria
          #:fiveam
          #:opsat-v3
          #:opsat-v3/odo/csp-view
          #:opsat-v3/constraint-system/simple-propagation
          #:opsat-v3/test/defs)
  (:import-from #:odo)
  (:export #:run-test-from-file
           #:parse-csp-from-sexp
           #:define-propagator-tests
           #:always-recompile))

(in-package #:opsat-v3/test/propagators/framework)

(def-suite :opsat-v3/propagators :in :opsat-v3)

(uiop:define-package #:opsat-v3/test/propagators/framework-tmp
    (:use #:cl)
  (:import-from #:odo))

(defun compare-solution (expected actual)
  (loop
    :for check :in expected
    :when (string-equal '= (first check))
      :do
         (let* ((var-name (second check))
                (expected-value (third check))
                (variable (odo:state-space-get actual var-name)))
           (cond
             ((not (odo:assigned-p variable))
              (fail "Variable ~A is not assigned." var-name))
             ((funcall (odo:domain-test variable) expected-value (odo:assigned-value variable))
              (pass))
             (t
              (fail "Expected var ~A to have value ~A. Got ~A" var-name expected-value (odo:assigned-value variable)))))
    :else :when (string-equal 'approx= (first check))
            :do
               (let* ((var-name (second check))
                      (expected-value (third check))
                      (tolerance (or (fourth check) 1d-5))
                      (variable (odo:state-space-get actual var-name)))
                 (cond
                   ((not (odo:assigned-p variable))
                    (fail "Variable ~A is not assigned." var-name))
                   ((<= (abs (- expected-value (odo:assigned-value variable)))
                        tolerance)
                    (pass))
                   (t
                    (fail "Expected var ~A to have value ~A. Got ~A" var-name expected-value (odo:assigned-value variable)))))
    :else :when (string-equal 'dom (first check))
            :do
               (let* ((var-name (second check))
                      (expected-domain (third check))
                      (variable (odo:state-space-get actual var-name))
                      (actual-domain (odo:domain-type-spec variable t)))
                 (if (and (subtypep expected-domain actual-domain)
                          (subtypep actual-domain expected-domain))
                     (pass)
                     (fail "expected domains not equal.~%var: ~S~%Expected: ~S~%Got: ~S"
                           var-name
                           expected-domain
                           actual-domain)))
    :else :when (string-equal 'activation (first check))
            :do (let* ((var-name (second check))
                       (activation-status (third check))
                       (variable (odo:state-space-get actual var-name)))
                  (if (eql (odo:variable-activation-status variable) activation-status)
                      (pass)
                      (fail "activation status not as expected")))
    :else
      :do (fail "unexpected test.")))

(defun test-solution (expected actual wipeout-p)
  (if wipeout-p
      (if (eql expected :wipeout)
          (fiveam:pass)
          (fiveam:fail "Got an unexpected wipeout."))
      (if (eql expected :wipeout)
          (fail "Expected a wipeout but did not get it.")
          (compare-solution expected actual))))

(defun parse-state-space (csp state-space)
  (destructuring-bind (&key variables) state-space
    (dolist (var variables)
      (destructuring-bind (name (domain-type &rest args)
                           &rest var-args
                           &key conditional &allow-other-keys)
          var
        (odo:state-space-add! csp
                              (apply (if conditional
                                         #'odo:make-conditional-variable
                                         #'odo:make-variable)
                                     domain-type :name name (append args (remove-from-plist var-args
                                                                                            :conditional))))))))

(defun parse-constraints (csp constraints)
  (dolist (c constraints)
    (destructuring-bind (name expr) c
      (odo:add-constraint!
       csp
       (odo:make-constraint
        (funcall (eval `(lambda (csp)
                          (macrolet ((:var (name)
                                       `(odo:state-space-get csp ',name)))
                            ,expr)))
                 csp)
        :name name)))))

(defun set-objective-function (csp objective-desc)
  (assert (listp objective-desc))
  (assert (string-equal 'attribute (first objective-desc)))
  (let ((alist (second objective-desc)))
    (setf (odo:objective-function csp)
          (lambda (csp)
            (loop :for (var-name . values) :in alist
               :for var := (odo:state-space-get csp var-name)
               :when (odo:assigned-p var)
               :sum (or (assoc-value values (odo:assigned-value var)
                                     :test (odo:domain-test var))
                        0)
               :else
               :sum (or (cdr (find-if (curry #'odo:in-domain-p var) values
                                      :key #'car))
                        0))))))

(defun parse-csp-from-sexp (sexp)
  (assert (string-equal 'csp (first sexp)))
  (destructuring-bind (&key state-space constraints objective-goal objective-function)
      (rest sexp)
    (let ((csp (odo:make-csp :objective-goal objective-goal)))
      (parse-state-space csp state-space)
      (parse-constraints csp constraints)
      (when objective-function
        (set-objective-function csp objective-function))
      csp)))

(defun run-test-from-file (pathname)
  ;; read in the file to a sexp. we need to rebind *package* since we
  ;; don't know which package we'll be in when we're run.
  (uiop:with-safe-io-syntax (:package :opsat-v3/test/propagators/framework-tmp)
    (let ((sexp (uiop:read-file-form pathname))
          csp
          result)
      (check-type sexp list)
      (assert (string-equal 'test-case (first sexp)))
      (setf csp (getf (rest sexp) :csp))
      (setf result (getf (rest sexp) :result))
      (assert (and csp result))
      (setf csp (parse-csp-from-sexp csp))
      (multiple-value-bind (result-view wipeout-p)
          (opsat-v3/csp-solver::make-state-space-and-propagate
           csp nil (make-instance 'simple-propagation :use-itc-propagator-p nil))
        (test-solution result (make-csp-view-from-state result-view) wipeout-p)))))

(defmacro define-propagator-tests (name type)
  (let* ((test-prefix (concatenate 'string (symbol-name name)
                                   "-"
                                   (symbol-name type)
                                   (symbol-name '-test-)))
         (dir-spec (merge-pathnames
                    "*.test"
                    (merge-pathnames
                     (uiop:ensure-directory-pathname (string-downcase (symbol-name type)))
                     (asdf:system-relative-pathname
                      :opsat-v3
                      (concatenate 'string
                                   "src/test/propagators/"
                                   (string-downcase (symbol-name name))
                                   "/")))))
         (prop-package (find-package (concatenate 'string (string :opsat-v3/propagation/props/)
                                                  (string name) (string :/all))))
         (prop-type-var (concatenate 'string "*" (string name) (string '-propagator-type*))))
    `(progn
       ,@(loop :for pathname :in (uiop:directory* dir-spec)
            :for test-name := (pathname-name pathname)
            :collecting `(test ,(intern (concatenate 'string test-prefix test-name))
                           ,(if prop-package
                                `(let ((,(intern prop-type-var prop-package) ,type))
                                   (run-test-from-file ,pathname))
                                `(run-test-from-file ,pathname)))))))

(defmacro always-recompile ()
  `(defmethod asdf:operation-done-p ((op asdf:compile-op)
                                     (c (eql (asdf:find-component ,(string-downcase (package-name *package*))
                                                                  "lisp"))))
     nil))
