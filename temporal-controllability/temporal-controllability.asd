;;; Copyright (c) 2013, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(asdf:defsystem #:temporal-controllability
  :name "Temporal Controllability"
  :version (:read-file-form "version.lisp-expr")
  :description "Contains algorithms for checking temporal controllability."
  :maintainer "MIT MERS Group"
  :components
  ((:file "package")
   (:module "src"
            :serial t
            :components
            (
            (:file "infinity")
            (:file "conditional-d-edge")
            (:file "dynamic-controllability")
            (:file "dc-incremental")
            (:file "dc-morris-n3")
            (:file "delay-controllability")
            (:file "ncycle")
            (:file "stnu-sc")
            (:file "temporal-conflict")
            (:file "controllability-checker")
            (:file "variable-delay-controllability")
            (:module "dc-rul-2021"
              :serial t
              :components
            (
              (:file "algorithms/graph/bellman-ford-with-conflict-extraction")
              (:file "algorithms/1-update-potential-function")
              (:file "algorithms/2-update-value")
              (:file "algorithms/3-phase1")
              (:file "algorithms/4-apply-reduction-rules")
              (:file "algorithms/5-rul-main")
              (:file "algorithms/6-back-propagate")
              (:file "algorithms/7-forward-propagate-non-dc")
              (:file "models/edge")
              (:file "models/global-struct")
              (:file "models/link-bounds")
              (:file "models/local-struct")
              (:file "models/priority-queue-with-status")
              (:file "models/stnu-wrapper")
              (:file "utils/conflict-utils")
              (:file "utils/print-utils")
              (:file "dc-rul-2021"))))))
  :depends-on (#:temporal-networks
               #:itc-v2
               #:queues.priority-queue
               #:alexandria
               #:bordeaux-threads
               #:float-features
               #:fiveam)
  :in-order-to ((test-op (load-op "temporal-controllability/test")))
  :perform (test-op (op c) (symbol-call :fiveam :run! :temporal-controllability)))

(asdf:defsystem #:temporal-controllability/test
  :version (:read-file-form "version.lisp-expr")
  :serial nil
  :components
  ((:module "tests"
            :serial t
            :components
            ((:file "package")
             (:file "test-sc")
             (:file "test-dc")
             (:file "test-delay")
             (:file "test-variable-delay")
             (:file "test-dc-rul-2021/conftest")
             (:file "test-dc-rul-2021/test-rul-models")
             (:file "test-dc-rul-2021/test-rul-algorithms"))))
  :depends-on (#:fiveam
               #:temporal-controllability))

(defmethod version-satisfies ((component (eql (find-system "temporal-controllability")))
                              version)
  (let ((actual-version (component-version component)))
    (and
     ;; The last known API breakage happened in v0.1.0.
     (version<= "0.1.0" version)
     (version<= version actual-version))))

#+:mtk-documentation
(eval-when (:compile-toplevel :load-toplevel :execute)
  (mtk-doc:register-doc-generator (:temporal-controllability)
    (:apiref :temporal-controllability)))
