(uiop:define-package #:opsat-v3/test/framework
    (:use #:cl
          #:alexandria
          #:fiveam
          #:opsat-v3
          #:opsat-v3/odo/csp-view
          #:opsat-v3/test/defs
          #:opsat-v3/test/propagators/framework)
  (:shadow #:run-test-from-file)
  (:export #:define-tests
           #:always-recompile))

(in-package #:opsat-v3/test/framework)

(uiop:define-package #:opsat-v3/test/framework-tmp
    (:use #:cl)
  (:import-from #:odo))

(defun result-matches (expected actual &key verbose)
  (flet ((check-matches (check)
           (ecase (first check)
             (=
              (destructuring-bind (var-name expected-value)
                  (rest check)
                (let ((var (odo:state-space-get actual var-name)))
                  (cond
                    ((not (odo:assigned-p var))
                     (when verbose
                       (fiveam:fail "Variable ~S is not assigned when it should be" var-name)))
                    ((not (funcall (odo:domain-test var) expected-value (odo:assigned-value var)))
                     (when verbose
                       (fiveam:fail "Variable ~S has value ~S. Expected ~S"
                                    var-name (odo:assigned-value var)
                                    expected-value)))
                    (t
                     (when verbose
                       (fiveam:pass))
                     t)))))
             (dom
              (destructuring-bind (var-name expected-domain)
                  (rest check)
                (let* ((var (odo:state-space-get actual var-name))
                       (type-spec (odo:domain-type-spec var t)))
                  (if (and (subtypep expected-domain type-spec)
                           (subtypep type-spec expected-domain))
                      (progn
                        (when verbose
                          (fiveam:pass))
                        t)
                      (progn
                        (when verbose
                          (fiveam:fail "Expected domains not equal"))
                        nil))))))))
    (loop :for check :in expected
       :always (check-matches check))))

(defgeneric run-test (test-type options csp &key &allow-other-keys))

(defmethod run-test ((test-type (eql :optimal-solution)) options csp &key solution)
  (let* ((solver (apply #'make-csp-solver csp options))
         (actual-solution (optimal-solution solver)))
    (result-matches solution actual-solution :verbose t)))

(defmethod run-test ((test-type (eql :all-solutions)) options csp &key solutions)
  ;; Get all solutions from the csp.
  (let* ((solver (apply #'make-csp-solver csp :search-method :depth-first options))
         (all-solutions (loop :for sol := (next-solution solver)
                           :while sol
                           :collect sol)))
    ;; First, test that the number of solutions is the same.
    (if (= (length solutions) (length all-solutions))
        (fiveam:pass "Number of solutions is correct")
        (fiveam:fail "Expected ~S solutions, got ~S." (length solutions) (length all-solutions)))
    ;; Now test that every expected solution has a matching actual solution.
    (dolist (expected solutions)
      (let ((actual (find expected all-solutions :test #'result-matches)))
        (if actual
            (progn
              (setf all-solutions (remove actual all-solutions))
              (fiveam:pass))
            (fiveam:fail "Could not find an actual solution that matched expected solution~%~S" expected))))))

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

(defun run-test-from-file (pathname)
  ;; read in the file to a sexp. we need to rebind *package* since we
  ;; don't know which package we'll be in when we're run.
  (uiop:with-safe-io-syntax (:package :opsat-v3/test/framework-tmp)
    (let ((sexp (uiop:read-file-form pathname)))
      (check-type sexp list)
      (assert (string-equal 'test-case (first sexp)))
      (destructuring-bind (&key csp solver-options tests
                                objective-function)
          (rest sexp)
        (assert (and csp tests))
        (setf csp (parse-csp-from-sexp csp))
        (when objective-function
          (set-objective-function csp objective-function))
        (dolist (test tests)
          (apply #'run-test (first test) solver-options csp (rest test)))))))

(defmacro define-tests (name &key (test-category ""))
  (let* ((test-prefix (concatenate 'string (symbol-name name) "/"))
         (dir-spec (merge-pathnames
                    "*.test"
                    (asdf:system-relative-pathname
                     :opsat-v3
                     (concatenate 'string
                                  "src/test/"
                                  test-category "/"
                                  (string-downcase (symbol-name name)) "/")))))
    `(progn
       ,@(loop :for pathname :in (uiop:directory* dir-spec)
            :for test-name := (pathname-name pathname)
            :collecting `(test ,(intern (string-upcase (concatenate 'string test-prefix test-name)))
                           (run-test-from-file ,pathname))))))
