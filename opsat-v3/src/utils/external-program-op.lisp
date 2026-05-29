;;; Use program-op to build a system in an external Lisp.

(uiop:define-package #:opsat-v3/utils/external-program-op
    (:use #:cl
          #:lisp-invocation)
  (:export #:external-program-op))

(in-package #:opsat-v3/utils/external-program-op)

(defclass external-program-op (asdf:non-propagating-operation)
  ())

(defmethod asdf:output-files ((op external-program-op) c)
  (values (list (merge-pathnames (asdf/system:component-build-pathname c)
                                 (asdf:system-relative-pathname c "")))
          t))

(defun vomit-forms (stream op c)
  (let ((stream (make-broadcast-stream stream *standard-output*)))
    (format stream "(require :asdf)~%")
    (format stream
            "(defmethod asdf:operation-done-p ((op asdf:program-op) (c (eql (asdf:find-system ~S))))
             nil)~%"
            (asdf:component-name c))
    (format stream
            "(defmethod asdf:output-files ((op asdf:program-op) (c (eql (asdf:find-system ~S))))
             (values '~S t))~%"
            (asdf:component-name c)
            (asdf:output-files op c))
    (format stream "(asdf:operate 'asdf:program-op ~S)~%" (asdf:component-name c))))

(defmethod asdf:perform ((op external-program-op) c)
  (invoke-lisp
   :implementation-type :sbcl
   :cross-compile nil
   :console t
   :run-program-args
   `(:input ((vomit-forms ,op ,c)) :ignore-error-status t
     :output (,*standard-output* :linewise t :prefix "stdout: ")
     :error-output (,*error-output* :linewise t :prefix "stderr: ")))

  ;;(break "~S ~S" op c)
  )

(defmethod asdf:operation-done-p ((op external-program-op) c)
  nil)
