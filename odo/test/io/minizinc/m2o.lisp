(in-package #:odo/test)

(defun minizinc-installed-p ()
  (ignore-errors
   (zerop (nth-value 2
                     (uiop:run-program
                      '("minizinc" "--help")
                      :ignore-error-status t)))))

(defun call-with-minizinc-installed (thunk)
  (if (minizinc-installed-p)
      (funcall thunk)
      (skip "minizinc not installed")))

(defmacro with-minizinc (() &body body)
  `(call-with-minizinc-installed
    (lambda ()
      ,@body)))

(defun test-minizinc-tcsp ()
  (with-minizinc ()
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/tcsp.mzn")))))

(defun test-minizinc-cctp ()
  (with-minizinc ()
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/cctp.mzn")))))

(defun test-minizinc-vrp ()
  (with-minizinc ()
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/vrp.mzn")
                         :decoder `(:minizinc :data-pathname ,(asdf:system-relative-pathname
                                                               :odo
                                                               "examples/mzn/vrp.dzn"))))))

(defun test-minizinc-uncontrollable-var ()
  (with-minizinc ()
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/uncontrollable-var.mzn")))))

(defun test-minizinc-state-plan ()
  (with-minizinc ()
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/state-plan.mzn")))))

(defun test-minizinc-tpn ()
  (with-minizinc ()
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/tpns/tpn.mzn")))))

(defun test-minizinc-tpnu ()
  (with-minizinc ()
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/tpns/tpnu_sc.mzn")))
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/tpns/tpnu_dc.mzn")))))

(defun test-minizinc-relaxable-tpn ()
  (with-minizinc ()
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/tpns/relaxable_tpn.mzn")))))

(defun test-minizinc-relaxable-tpnu ()
  (with-minizinc ()
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/tpns/relaxable_tpnu_1_sc.mzn")))
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/tpns/relaxable_tpnu_1_dc.mzn")))
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/tpns/relaxable_tpnu_2_sc.mzn")))
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/tpns/relaxable_tpnu_2_dc.mzn")))))

(defun test-minizinc-pstn ()
  (with-minizinc ()
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/tpns/cc_pstn_sc.mzn")))
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/tpns/cc_pstn_dc.mzn")))))

(defun test-minizinc-relaxable-pstn ()
  (with-minizinc ()
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/tpns/relaxable_cc_pstn_sc.mzn")))
    (is (odo:deserialize (asdf:system-relative-pathname
                          :odo
                          "examples/mzn/tpns/relaxable_cc_pstn_dc.mzn")))))
