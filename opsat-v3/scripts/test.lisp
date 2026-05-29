;;;; Test script.
;;;;
;;;; Runs all defined tests and lints every source file. If on SBCL, also
;;;; provides test coverage statistics.

(cl:load (merge-pathnames "common.lisp" *load-truename*))

(in-package #:opsat-v3-scripts)

(pushnew :odo/unset-uninteresting-conditions *features*)

;; * Variables and constants.

(defvar *test-suite-failed-p* nil)

(defvar *failed-lint-tests* nil)

(defvar *lint-tests*
  '((:tabs . lint/no-tabs)
    (:dangling-parens . lint/no-dangling-parens)
    (:ending-spaces . lint/no-ending-spaces)))

(defconstant +test-suite-failed-flag+ (ash 1 0))

(defconstant +lint-failed-flag+ (ash 1 1))


;; * Loading dependencies

(defun load-test-deps ()
  (format *error-output* "Loading dependencies~%")
  (let ((*compile-print* nil)
        (*compile-verbose* nil)
        (uiop:*uninteresting-compiler-conditions*
          ;; Causes an error on SBCL 2.0.0/ASDF <= 3.3.4
          (remove #+sbcl 'uiop:sb-grovel-unknown-constant-condition #-sbcl nil
                  uiop:*usual-uninteresting-conditions*)))
    #+:sbcl
    (progn
      (asdf:load-system :cxml)
      (asdf:load-system :xpath)
      (asdf:load-system :cxml-stp))
    (asdf:load-system :fiveam)
    (asdf:load-system :cl-ppcre))
  (format *error-output* "Finished loading test dependencies~%"))

;; Load our testing dependencies
(load-test-deps)


;; * Test coverage helpers

#+:sbcl
(progn
  (defun setup-test-coverage-cache! ()
    "Make sure that files for this system get saved to the
build/test-coverage-cache instead of the user's normal cache when we're
instrumenting for test coverage. This way we're sure they'll get fasls that have
coverage enabled."
    (let ((test-coverage-build-cache (merge-pathnames "test-coverage-cache/" *build-root-pathname*)))
      (asdf:initialize-output-translations
       `(:output-translations
         ((,(namestring *root-pathname*) :**/ :*.*.*)
          (,(namestring test-coverage-build-cache) :implementation :**/ :*.*.*))
         :inherit-configuration))))

  (defun setup-test-coverage! ()
    "Load in the sb-cover contrib. Add :opsat-v3/save-coverage-info to
*features* so that Opsat is compiled with instrumentation for coverage. And
setup the fasl cache to use the build/ folder for opsat files."
    (require :sb-cover)
    (pushnew :opsat-v3/save-coverage-info *features*)
    (setup-test-coverage-cache!))

  (defun compute-test-coverage ()
    ;; A lot of warnings are printed due to macros. Muffle them so we can still
    ;; see the test results.
    (let ((coverage-folder (merge-pathnames "coverage/" *build-root-pathname*)))
      (handler-bind ((warning #'muffle-warning))
        (uiop:call-function "sb-cover:report" coverage-folder))
      ;; Read in the test results.
      (let* ((doc (concatenate 'string
                               "<html>"
                               (uiop:read-file-string (merge-pathnames "cover-index.html"
                                                                       coverage-folder))
                               "</html>"))
             (parsed-doc (cxml:parse doc (stp:make-builder)))
             (forms-covered (xpath:evaluate "sum(html/table/tr[(@class='odd' or @class='even') and not(contains(preceding-sibling::tr[@class = 'subheading'][td][1], 'test'))]/td[2])"
                                            parsed-doc))
             (total-forms (xpath:evaluate "sum(html/table/tr[(@class='odd' or @class='even') and not(contains(preceding-sibling::tr[@class = 'subheading'][td][1], 'test'))]/td[3])"
                                          parsed-doc)))
        (unless (zerop total-forms)
          (format t "~&===== Instrumented forms: ~:D =====~%" (round total-forms))
          (format t "~&===== Covered forms: ~:D =====~%" (round forms-covered))
          (format t "~&===== Test coverage: ~,2f% =====~%" (* (/ forms-covered total-forms) 100)))))))


;; * Running the test suite

(defun run-test-suite ()
  (let ((fiveam:*test-dribble* *error-output*)
        (*compile-print* nil)
        (*compile-verbose* nil)
        (uiop:*uninteresting-compiler-conditions*
          ;; Causes an error on SBCL 2.0.0/ASDF <= 3.3.4
          (remove #+sbcl 'uiop:sb-grovel-unknown-constant-condition #-sbcl nil
                  uiop:*usual-uninteresting-conditions*)))
    (block nil
      (handler-bind
          ((error (lambda (c)
                    (uiop:print-condition-backtrace c)
                    (setf *test-suite-failed-p* t)
                    (return))))
        (asdf:test-system :opsat-v3)))))


;; * Linting functions

(defun gather-files ()
  "Gather pathnames to all soure files"
  (loop
    :for system-name :in (asdf:already-loaded-systems)
    :for system := (asdf:find-system system-name)
    :for components := (asdf:component-children system)
    :when (and components
               (string= "opsat-v3" (asdf:primary-system-name system)))
      :collect (asdf:component-pathname (first components))))

(defun lint/no-tabs (s)
  (not (cl-ppcre:scan "\\t" s)))

(defun lint/no-dangling-parens (s)
  (not (cl-ppcre:scan "(?m)^[ \\t]*\\)+[ \\t]*$" s)))

(defun lint/no-ending-spaces (s)
  (not (cl-ppcre:scan "(?m).* $" s)))

(defun lint ()
  (let ((files (mapcar #'list (gather-files))))
    (loop
      :for file :in files
      :for s := (uiop:read-file-string (car file))
      :do (loop :for test :in *lint-tests*
                :unless (funcall (cdr test) s)
                  :do (push (car test) (cdr file)))
      :finally (setf *failed-lint-tests*
                     (mapcar (lambda (x)
                               (cons (enough-namestring
                                      (car x)
                                      (uiop:pathname-parent-directory-pathname *load-truename*))
                                     (cdr x)))
                             (remove-if #'null files :key #'cdr))))))


;; * Reporting function

(defun report-and-exit ()
  (let ((exit-code 0))
    (when *test-suite-failed-p*
      (setf exit-code (logior exit-code +test-suite-failed-flag+))
      (format *error-output* "~&There was a failure in the test suite.~%~%"))
    (when *failed-lint-tests*
      (setf exit-code (logior exit-code +lint-failed-flag+))
      (format *error-output* "~&There were lint failures:~%~S~%" *failed-lint-tests*))
    (uiop:quit exit-code)))


;; * Test script

;; Set up test coverage on SBCL.
#+sbcl
(setup-test-coverage!)
(pushnew :lpsolve *features*)
(pushnew :ipopt *features*)

;; Run the test suite
(run-test-suite)

;; Report test coverage
#+:sbcl
(compute-test-coverage)

;; Run linting tests
(lint)

;; Report and exit
(report-and-exit)
