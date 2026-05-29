;;; Copyright (c) 2016 - 2017 MERS Group, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of Brian Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(defsystem #:opsat-v3
  :name "OPSAT-V3"
  :version (:read-file-form "version.lisp-expr")
  :description "MARS Toolkit: OPSAT-V3"
  :author "Eric Timmons <etimmons@mit.edu>"
  :maintainer "Eric Timmons <etimmons@mit.edu>"
  ;; Escalate non-deferrable style warnings to errors.
  #-ecl :around-compile
  #-ecl (lambda (thunk)
          (handler-bind ((style-warning (lambda (c)
                                          (error c))))
            (funcall thunk)))
  :defsystem-depends-on ("opsat-v3-asdf")
  :class :package-inferred-system
  :build-operation "opsat-v3-asdf::make-op"
  :pathname "src"
  :depends-on (#:opsat-v3/all
               (:feature (:or :swank :opsat-v3/swank)
                         #:opsat-v3+swank)
               (:feature :opsat-v3/ipopt
                         #:opsat-v3+ipopt)
               (:feature :opsat-v3/doc-gen
                         #:opsat-v3+mgl-pax)
               (:version #:odo "0.5.0")
               (:version "num-opt" "0.4.0"))
  :in-order-to ((test-op (load-op "opsat-v3/test/all")))
  :perform (test-op (op c)
                    (unless (symbol-call :fiveam :run! :opsat-v3)
                      (error "Test failure"))))

;; We include this so that other projects can depend on specific versions
(defmethod version-satisfies ((component (eql (find-system "opsat-v3"))) version)
  (let ((actual-version (component-version component)))
    (and
     ;; The last known API breakage happened in v0.2.0
     (version<= "0.2.0" version)
     (version<= version actual-version))))

(asdf:register-system-packages "odo" '(#:odo/impl))
