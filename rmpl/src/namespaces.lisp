(uiop:define-package #:rmpl/namespaces
    (:use #:cl
          #:rmpl/doc
          #:rmpl/namespaces/control-programs
          #:rmpl/namespaces/initial-states
          #:rmpl/namespaces/models)
  )

(in-package #:rmpl/namespaces)

(defsection @rmpl-dev/namespaces (:title "RMPL Namespaces"
                                  :export-children t)
  (@rmpl-dev/namespaces/control-programs section)
  (@rmpl-dev/namespaces/initial-states section)
  (@rmpl-dev/namespaces/models section))
