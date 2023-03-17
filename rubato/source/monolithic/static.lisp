(in-package #:rubato/monolithic)

(defmethod %run-static-rubato (pstn chance-constraint
                               (implementation (eql :monolithic)))
  (error "Not implemented!"))
