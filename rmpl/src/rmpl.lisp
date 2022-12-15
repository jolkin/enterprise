(uiop:define-package #:rmpl/rmpl
    (:nicknames #:rmpl)
  (:use #:cl
        #:rmpl/asdf
        #:rmpl/control-programs
        #:rmpl/declarations
        #:rmpl/doc
        #:rmpl/environment
        #:rmpl/initial-states
        #:rmpl/models
        #:rmpl/load
        #:rmpl/mop
        #:rmpl/namespaces
        #:rmpl/reader
        #:rmpl/version
        #:rmpl/with-control-programs)
  (:import-from #:rmpl/lang))

(in-package #:rmpl/rmpl)

(defsection @rmpl (:title "RMPL - Reactive Model-based Programming Language"
                   :export nil
                   :export-children nil)
  "The Reactive Model-based Programming Language (RMPL) is a language designed
and used by the MERS group for autonomous systems research. RMPL itself is an
abstract set of concepts, such as sequential or parallel composition, state
constraints, actions, conditions and effects, temporal constraints, etc. that
needs to be embedded in another language.

This package provides an implementation of the RMPL language embedded into
Common Lisp, along with a set of data structures and limited reasoning
capabilities to represent RMPL concepts in Common Lisp. Were another
implementation of RMPL embedded in another language to come into being, this
package would likely be extended to include anything needed for the
implementations to interact (such as (de)serialization of data structures).

The RMPL language is defined in the ~@rmpl/lang~ section. The exported API of
this package is defined in the ~@rmpl-api~ section and the developer
documentation is found in the ~@rmpl-dev~ section."
  (@rmpl/lang section)
  (@rmpl-api section)
  (@rmpl-dev section))

(defsection @rmpl-api (:title "RMPL Interface"
                       :export-children t
                       :export nil)
  (@rmpl/load section)
  (@rmpl/environment section)
  (@rmpl/initial-states section)
  (@rmpl/models section)
  (@rmpl/reader section)
  (@rmpl/asdf section)
  (@rmpl/control-programs section)
  (@rmpl/version section))

(defsection @rmpl-dev (:title "RMPL Development"
                       :export nil
                       :export-children nil)
  "This is the internal development manual for RMPL. RMPL is developed using "
  (@rmpl-dev/mop section)
  (@rmpl-dev/namespaces section)
  (@rmpl-dev/initial-states section)
  (@rmpl-dev/models section)
  (@rmpl-dev/declarations section)
  (@rmpl-dev/version section)
  (@rmpl-dev/with-control-programs section))
