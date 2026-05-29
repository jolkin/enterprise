(uiop:define-package #:odo/io/minizinc/m2o
    (:use #:cl
          #:alexandria)
    (:local-nicknames (#:io #:odo/io)))

(in-package #:odo/io/minizinc/m2o)

(defclass minizinc-decoder ()
  ((minizinc-path
    :initarg :minizinc-path
    :initarg :minizinc
    :initform "minizinc"
    :reader minizinc-path)
   (data-pathname
    :initarg :data-pathname
    :initform nil
    :reader data-pathname)))

(io::register-decoder :minizinc 'minizinc-decoder :minizinc 0)

(defmethod io::deserialize-object-from-stream ((decoder minizinc-decoder) (format t) (type t) (stream t) (meta t))
  (let ((command (list (minizinc-path decoder)
                       "-c"
                       "-I" (namestring (asdf:system-relative-pathname :odo "mznlib/odo/"))
                       "-I" (namestring (asdf:system-relative-pathname :odo "mznlib/mers/"))
                       "-g"
                       "--no-output-ozn"
                       "--output-fzn-to-stdout"
                       "--solver" "org.minizinc.mzn-fzn"))
        proc
        stderr
        pumper
        (finalizedp nil))
    (when (data-pathname decoder)
      (appendf command (list "-d" (namestring (data-pathname decoder)))))
    (appendf command (list "-"))
    (setf proc (uiop:launch-program command :input stream :output :stream
                                            :error-output :stream
                                            :element-type 'character))
    (flet ((stderr-pumper ()
             (setf stderr (uiop:slurp-stream-string (uiop:process-info-error-output proc) :stripped t)))
           (cleanup ()
             (unless finalizedp
               (setf finalizedp t)
               (close (uiop:process-info-output proc))
               (cond
                 ((not (zerop (prog1 (uiop:wait-process proc) (bt:join-thread pumper))))
                  (error "minizinc exited with errors:~%~%~A" stderr))
                 ((not (emptyp stderr))
                  (warn "minizinc exited with warnings:~%~%~A" stderr))))))
      ;; Drain the stderr on a separate thread so we don't block by filling up
      ;; an underlying buffer somewhere.
      (setf pumper (bt:make-thread #'stderr-pumper))
      (unwind-protect
           (handler-case
               (odo/io/flatzinc/f2o::parse-flatzinc-stream (uiop:process-info-output proc) type)
             (esrap:esrap-parse-error (c)
               ;; This is most likely because there was an error in mzn->fzn
               ;; conversion somewhere and no fzn was actually output. Even if
               ;; there's something else wrong, there's nothing we can do about it
               ;; at this point. Finalize the conversion process, see if minizinc
               ;; reported an error. If so, raise that error. Otherwise, resignal C.
               (cleanup)
               (error c)))
        (cleanup)))))
