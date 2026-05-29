(in-package #:rubato/benchmarks)

(defun write-new-random-state ()
  (with-open-file (file #p"/home/lisp/common-lisp/rubato/benchmarks/random-state-saved.lisp"
                   :direction :output
                   :if-exists :supersede
                   :if-does-not-exist :create)
    (write (make-random-state t) :stream file)))

(defun reinitialize-random-state ()
  (with-open-file (file #p"/home/lisp/common-lisp/rubato/benchmarks/random-state-saved.lisp"
                   :direction :input
                   :if-does-not-exist :error)
    (setf *random-state* (read file))))
