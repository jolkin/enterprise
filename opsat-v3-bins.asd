;;; Copyright (c) 2016 - 2017 MERS Group, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of Brian Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(defsystem #:opsat-v3-bins)

(defsystem #:opsat-v3-bins/fzn-opsat
  :name "OPSAT-V3 Flatzinc Solver"
  :version (:read-file-form "opsat-v3/version.lisp-expr")
  :description "MARS Toolkit: OPSAT-V3 Flatzinc Solver"
  :author "Eric Timmons <etimmons@mit.edu>"
  :maintainer "Eric Timmons <etimmons@mit.edu>"
  :defsystem-depends-on (#:opsat-v3/utils/external-program-op)
  :depends-on (#:opsat-v3 #:odo/io/flatzinc/f2o #:swank #:unix-opts)
  :build-operation "opsat-v3/utils/external-program-op:external-program-op"
  :build-pathname "build/opsat-v3/bin/fzn-opsat"
  :entry-point "opsat-v3-fzn-solver/fzn-solver:main"
  :pathname "opsat-v3"
  :components ((:module "cli"
                :components ((:file "fzn-solver")))))

(defmethod perform ((o image-op) (c (eql (find-system "opsat-v3-bins/fzn-opsat"))))
  "Turn on compression for Opsat images."
  (dump-image (output-file o c)
              :executable (typep o 'program-op)
              #+:sb-core-compression :compression #+:sb-core-compression t))
