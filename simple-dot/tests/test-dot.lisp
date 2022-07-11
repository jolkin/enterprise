(in-package #:simple-dot-test)

(def-suite :simple-dot :description "Test suite for GraphViz dot executable.")

(in-suite :simple-dot)

(def-test test-with-output-to-dot ()
  (let ((dotfile (asdf:system-relative-pathname 'simple-dot "simple-dot/tests/test-with-output-to-dot.dot"))
        (outfile (asdf:system-relative-pathname 'simple-dot "simple-dot/tests/test-with-output-to-dot.pdf")))
    ;; make sure the outfile is deleted
    (when (probe-file dotfile)
      (assert (delete-file dotfile)))
    (when (probe-file outfile)
      (assert (delete-file outfile)))
    ;; create a new outfile
    (finishes
      (with-output-to-dot (s outfile :verbose t)
        (format s "digraph G {~%")
        (format s "main -> parse -> execute;~%")
        (format s "main -> init;~%")
        (format s "main -> cleanup;~%")
        (format s "execute -> make_string;~%")
        (format s "execute -> printf~%")
        (format s "init -> make_string;~%")
        (format s "main -> printf;~%")
        (format s "execute -> compare;~%")
        (format s "}~%")))
    ;; check if the outfile exists
    (is (probe-file dotfile))
    (is (probe-file outfile))))

(def-test test-clustered-graph ()
  (let ((dotfile (asdf:system-relative-pathname 'simple-dot "simple-dot/tests/cluster.dot"))
        (outfile (asdf:system-relative-pathname 'simple-dot "simple-dot/tests/cluster.pdf")))
    ;; make sure the outfile is deleted
    (when (probe-file outfile)
      (assert (delete-file outfile)))
    ;; create a new outfile
    (finishes
      (call-dot dotfile outfile))
    ;; check if the outfile exists
    (is (probe-file outfile))))

(def-test test-indent-scope ()
  (let ((outfile (asdf:system-relative-pathname 'simple-dot "simple-dot/tests/test-indent-scope.txt"))
        (indent 2)
        (expected-text (format nil "ab~%c~%  d~%  ef~%    gh~%    ij~%k~%l"))
        actual-text)
    ;; open a file and write out to it using the indent macros
    (with-open-file (stream outfile
                            :direction :output
                            :if-exists :supersede
                            :if-does-not-exist :create)
      (with-indent-scope (iprint iprintln :default-indent indent :stream stream)
        (iprint "a")(iprintln "b")(iprint "c")
        (with-indent () (iprintln "d")(iprint "e")(iprintln "f")
          (with-indent () (iprint "g")(iprintln "h")(iprint "i")))
        (iprintln "j")(iprintln "k")(iprint "l")))
    ;; read the file back in.
    (setf actual-text
          (with-open-file (stream outfile :direction :input)
            (with-output-to-string (out)
              (do ((x (read-char stream nil stream) (read-char stream nil stream)))
                  ((eq x stream))
                (write-char x out)))))
    ;; clean up - make sure we delete the file
    (ignore-errors (delete-file outfile))
    ;; check that the text written to the file has the correct formatting
    (is (string= expected-text actual-text))))

(def-test test-pass-indent-scope-object ()
  "Test the ability to pass indent-scope to other function calls."
  (let ((outfile (asdf:system-relative-pathname 'simple-dot "simple-dot/tests/test-indent-scope.txt"))
        (indent 2)
        (expected-text (format nil "ab~%c~%  d~%  ef~%    gh~%    ij~%k~%l"))
        actual-text)
    ;; open a file and write out to it using the indent macros
    (flet ((partial-output (parent-indent-scope)
             (with-indent-scope (iprint iprintln :parent-indent-scope parent-indent-scope)
               (with-indent () (iprintln "d")(iprint "e")(iprintln "f")
                            (with-indent () (iprint "g")(iprintln "h")(iprint "i"))))))
      (with-open-file (stream outfile
                              :direction :output
                              :if-exists :supersede
                              :if-does-not-exist :create)
        (with-indent-scope (iprint iprintln :default-indent indent :stream stream :indent-scope-name indent-scope2)
          (iprint "a")(iprintln "b")(iprint "c")
          (partial-output indent-scope2)
          (iprintln "j")(iprintln "k")(iprint "l"))))
    ;; read the file back in to a string
    (setf actual-text
          (with-open-file (stream outfile :direction :input)
            (with-output-to-string (out)
              (do ((x (read-char stream nil stream) (read-char stream nil stream)))
                  ((eq x stream))
                (write-char x out)))))
    ;; clean up - make sure we delete the file
    (ignore-errors (delete-file outfile))
    ;; check that the text written to the file has the correct formatting
    (is (string= expected-text actual-text))))
