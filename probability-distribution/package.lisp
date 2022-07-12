(in-package #:common-lisp-user)

(defpackage #:probability-distribution
  (:use #:common-lisp
        #:mtk-utils-infinity)
  (:export
   #:continuous-probability-distribution
   #:pdf
   #:cdf

   #:continuous-uniform-distribution
   #:lower-bound
   #:upper-bound

   #:normal-distribution
   #:mean
   #:variance

   #:truncated-normal-distribution
   #:base-normal))
