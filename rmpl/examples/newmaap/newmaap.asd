(in-package :asdf)

(defclass cl-source-file.rmpl (cl-source-file)
  ((type :initform "rmpl")))

(asdf:defsystem #:newmaap
  :name "NEWMAAP"
  :version "0.1.0"
  :description "Cassini model"
  :author "MIT MERS Group"
  :maintainer "MIT MERS Group"
  :default-component-class cl-source-file.rmpl
  :serial t
  :components ((:file "package")
               (:file "qualitative-arithmetic")
               (:file "general-relations")
               (:file "general-device")
               (:file "rwa")
               (:file "rtg")
               (:file "iru")
               (:file "accelerometer")
               (:file "driver")
               (:file "shared-components")
               (:file "vdecu")
               (:file "egecu")
               (:file "me-v3")
               (:file "rcs-v3")
               (:file "dynamics")
               (:file "connections")
               (:file "control-loops")
               (:file "spacecraft"))
  :depends-on (#:rmpl))
