(in-package #:odo/test)

(def-suite :odo/ref/io/minizinc :in :odo/ref/io)
(in-suite :odo/ref/io/minizinc)

(test test/io/minizinc/tcsp
  (test-minizinc-tcsp))

(test test/io/minizinc/cctp
  (test-minizinc-cctp))

(test test/io/minizinc/vrp
  (test-minizinc-vrp))

(test test/io/minizinc/uncontrollable-var
  (test-minizinc-uncontrollable-var))

(test test/io/minizinc/state-plan
  (test-minizinc-state-plan))

(test test/io/minizinc/tpn
  (test-minizinc-tpn))

(test test/io/minizinc/tpnu
  (test-minizinc-tpnu))

(test test/io/minizinc/relaxable-tpn
  (test-minizinc-relaxable-tpn))

(test test/io/minizinc/relaxable-tpnu
  (test-minizinc-relaxable-tpnu))

(test test/io/minizinc/pstn
  (test-minizinc-pstn))

(test test/io/minizinc/relaxable-pstn
  (test-minizinc-relaxable-pstn))
