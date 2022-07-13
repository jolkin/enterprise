;;; Copyright (c) 2016 - 2017 MERS Group, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of Brian Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(defsystem #:opsat-v3+ipopt
  :name "OPSAT-V3 Ipopt integration"
  :version (:read-file-form "opsat-v3/version.lisp-expr")
  :author "Eric Timmons <etimmons@mit.edu>"
  :maintainer "Eric Timmons <etimmons@mit.edu>"
  :pathname "opsat-v3/"
  :depends-on (#:opsat-v3/subsolvers/ipopt/all))
