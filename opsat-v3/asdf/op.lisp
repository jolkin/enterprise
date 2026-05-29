(cl:in-package #:opsat-v3-asdf)

(defclass make-op (asdf:non-propagating-operation)
  ())

(defmethod asdf:component-depends-on ((o make-op) c)
  ;; Assume C is the opsat-v3 system.
  `((asdf-release-ops:dynamic-program-op "opsat-v3-bins/fzn-opsat")
    (asdf:load-op "odo/mznlib/mers" "odo/mznlib/odo")))

(defclass install-op (asdf:selfward-operation)
  ())

(defvar *install-destination* (asdf:system-relative-pathname "opsat-v3-asdf" "_install/"))

(defmethod asdf:selfward-operation ((op install-op))
  'make-op)

(defmethod asdf:component-depends-on ((op install-op) c)
  `((asdf:load-op "asdf-release-ops/osicat")
    (asdf:load-op "shasht")
    ,@(call-next-method)))

(defmethod asdf:perform ((op install-op) c)
  (let ((*install-destination* (uiop:ensure-directory-pathname *install-destination*)))
    (labels ((merge-pn (pn)
               (merge-pathnames pn *install-destination*))
             (copy (from to)
               (let ((to (merge-pn to)))
                 (ensure-directories-exist to)
                 (asdf-release-ops::copy-file from to))))
      (copy (asdf:output-file 'asdf-release-ops:dynamic-program-op "opsat-v3-bins/fzn-opsat")
            "bin/fzn-opsat")

      (dolist (c (asdf:component-children (asdf:find-system "odo/mznlib/mers")))
        (copy (asdf:component-pathname c) (merge-pathnames (asdf:component-name c)
                                                           "share/opsat/mznlib/mers/")))

      (dolist (c (asdf:component-children (asdf:find-system "odo/mznlib/odo")))
        (copy (asdf:component-pathname c) (merge-pathnames (asdf:component-name c)
                                                           "share/opsat/solver-overrides/")))

      (let ((pn (merge-pn "share/minizinc/solvers/opsat.msc")))
        (ensure-directories-exist pn)
        (with-open-file (s pn :direction :output
                              :if-exists :supersede)
          (uiop:symbol-call :shasht :write-json
                            `(:object-alist ("name" . "OpSAT")
                                            ("version" . ,(asdf:system-version c))
                                            ("id" . "edu.mit.csail.mers.opsat")
                                            ("executable" . "../../../bin/fzn-opsat")
                                            ("mznlib" . "../../opsat/solver-overrides/")
                                            ("tags" . ("cp" "float")))
                            s))))))
