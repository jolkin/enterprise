;;;; When loaded, this saves a file containing info from *linkage-info*. Only
;;;; works on SBCL.

(in-package #:cl-user)

(require :asdf)

(defun main ()
  (asdf:load-system :rmpl-bin/rmplc)
  (let ((ht (car sb-sys:*linkage-info*))
        (undefined (cdr sb-sys:*linkage-info*))
        (output-pathname (asdf:system-relative-pathname :rmpl-bin/rmplc "build/linkage-info.lisp-expr"))
        out)
    (loop
      :for key :being :the :hash-keys :in ht
      :for datap := (listp key)
      :for name := (if datap (first key) key)
      :unless (or (member key undefined :test #'equal)
                  (member name '("dladdr" "dlclose" "dlerror" "dlopen" "dlsym")
                          :test #'equal))
        :do (push (list name datap) out))
    (ensure-directories-exist output-pathname)
    (with-open-file (s output-pathname :direction :output :if-exists :supersede)
      (let ((*print-pretty* nil))
        (prin1 (sort out #'string< :key #'first) s))
      (terpri s))))

(main)
