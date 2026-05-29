(uiop:define-package #:opsat-v3/utils/swank
    (:use #:cl
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/defs
          #:opsat-v3/constraint-system/defs
          #:opsat-v3/state-space/vars/all
          #:opsat-v3/odo/variables)
  (:import-from #:swank
                #:emacs-inspect))

(in-package #:opsat-v3/utils/swank)

(defun maybe-resolve-var (obj)
  (if (and (listp obj)
           (eql (first obj) :var))
      (let ((var (state-space/get-variable *active-state-space*
                                           (second obj))))
        (list :value var (princ-to-string (odo:name var))))
      obj))

(defmethod emacs-inspect ((p prop-base))
  (if (not *active-state-space*)
      (call-next-method)

      (let ((base (call-next-method))
            (desc (propagator/describe p)))
        `(,@base
          (:newline)
          (:newline)
          "DESCRIPTION:"
          (:newline)
          ,@(mapcar #'maybe-resolve-var desc)))))


(defmethod emacs-inspect ((v var-base))
  (let* ((base (call-next-method))
         (out `(,@base (:newline) "NAME:" (:newline) (:value ,(odo:name v)))))
    (when (odo:annotation v :odo-transform/original-test)
      (let* ((v-as-enum (make-enum-wrapper :var v))
             (enum-value-list (odo:value-list v-as-enum)))
        (setf out (append out
                          `((:newline)
                            (:newline)
                            "ACTUAL VALUES:"
                            (:newline)
                            (:value ,enum-value-list))))))
    out))

(pushnew :opsat-v3/swank *features*)
