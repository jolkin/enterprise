;;;; This file implements an incremental version of Rubato that
;;;; accepts a modified pSTN and saved state from a previous run.

(in-package #:rubato/benchmarks/old)

(defun run-incremental-scenario
       (pstn cc
        stnu pstn-stnu-ht
        system stnu-variable-ht
        cc-constraint cycle-constraints
        &key run-record)
  (values false nil))
