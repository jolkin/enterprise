(uiop:define-package #:opsat-v3/test/defs
    (:use #:cl
          #:fiveam
          #:opsat-v3)
  #+sbcl (:import-from #:sb-sprof)
  (:export #:with-profiling
           #:next-solution-with-profiling))

(in-package #:opsat-v3/test/defs)

(def-suite :opsat-v3 :description "opsat-v3 test suite.")

(defvar *call-index* 1)
(defvar *base-name*)

(defmacro with-profiling ((base-name) &body body)
  `(let ((*call-index* 1)
         (*base-name* ,base-name))
     ,@body))

#-sbcl
(defun next-solution-with-profiling (solver)
  (next-solution solver))

#+sbcl
(defun next-solution-with-profiling (solver)
  (let ((start-time)
        (end-time)
        (output-pathname (asdf:system-relative-pathname
                          :opsat-v3
                          (concatenate 'string "build/profiling/" *base-name* "-solution-"
                                       (format nil "~d" *call-index*))
                          :type "txt")))
    (setf start-time (get-internal-run-time))
    (multiple-value-prog1
        (sb-sprof:with-profiling ()
                                 (next-solution solver))
      (setf end-time (get-internal-run-time))
      (ensure-directories-exist output-pathname)
      (with-open-file (s output-pathname :direction :output :if-exists :supersede)
        (format s "Run time: ~,4f~%" (/ (- end-time start-time) internal-time-units-per-second))
        (format s "#### Statistical Profiler ####~%")
        (sb-sprof:report :stream s)))))
