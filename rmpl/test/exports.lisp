(uiop:define-package #:rmpl-test/exports
    (:use #:cl
          #:alexandria
          #:rmpl-test/framework)
  (:import-from #:fiveam
                #:def-suite
                #:def-test
                #:in-suite
                #:is)
  (:import-from #:rmpl)
  (:import-from #:rmpl/lang)
  (:export #:actual-exports
           #:save-exported-symbols))

(in-package #:rmpl-test/exports)

(def-suite :rmpl/exports :in :rmpl)

(in-suite :rmpl/exports)

(defun package-exports (package)
  (sort (loop :for s :being :the :external-symbols :of (find-package package)
              :collect (symbol-name s))
        #'string<))

(defun exported-symbols-pathname ()
  (asdf:system-relative-pathname :rmpl "rmpl/exported-symbols.lisp-expr"))

(defun expected-exports ()
  (uiop:with-safe-io-syntax ()
    (uiop:read-file-form (exported-symbols-pathname))))

(defun actual-exports ()
  (list :rmpl (package-exports :rmpl)
        :rmpl/lang (package-exports :rmpl/lang)))

(defun save-exported-symbols ()
  (with-open-file (s (exported-symbols-pathname) :direction :output
                                                 :if-exists :supersede)
    (prin1 (actual-exports) s)))

(def-test expected-symbols-exported ()
  (let ((expected (expected-exports))
        (actual (actual-exports)))
    (dolist (p '(:rmpl :rmpl/lang))
      (let ((expected (getf expected p))
            (actual (getf actual p)))
        (dolist (expected-name expected)
          (is (member expected-name actual :test #'string-equal)
              "Expected ~A to be exported from ~A" expected-name p))
        (dolist (actual-name actual)
          (is (member actual-name expected :test #'string-equal)
              "Did not expect ~A to be exported from ~A" actual-name p))))))
