(uiop:define-package #:rmpl/lang
    (:use #:rmpl/doc)
  (:use #:rmpl/lang/choice
        #:rmpl/lang/class
        #:rmpl/lang/combinators
        #:rmpl/lang/conditionals
        #:rmpl/lang/constraints
        #:rmpl/lang/control-program-method
        #:rmpl/lang/events
        #:rmpl/lang/foreign-symbol-defs
        #:rmpl/lang/initial-state
        #:rmpl/lang/model
        #:rmpl/lang/noop
        #:rmpl/lang/package
        #:rmpl/lang/primitives)
  (:import-from #:rmpl/lang/symbol-defs)
  (:recycle #:rmpl/lang #:rmpl/lang/symbol-defs)
  (:reexport #:rmpl/lang/foreign-symbol-defs
             #:rmpl/lang/symbol-defs))

(cl:in-package #:rmpl/lang)

(defsection @rmpl/lang (:title "RMPL Language"
                        :export nil
                        :export-children nil)
  "The RMPL Language, as implemented in Common Lisp, is described in this
section.

One important thing to note, especially when integrating RMPL into another
project, is that all symbols for the language come from the ~RMPL/LANG~ package,
which include many symbols *with the same name as symbols from the CL package*."
  (@rmpl/lang/package section)
  (@rmpl/lang/class section)
  (@rmpl/lang/control-programs section)
  (@rmpl/lang/choice section)
  (@rmpl/lang/constraints section))

(defsection @rmpl/lang/control-programs (:title "Control Programs"
                                         :export nil
                                         :export-children nil)
  "This section focuses on writing control programs in the Lisp variant of
RMPL.

RMPL control programs are represented as hierarchical constraint automata."
  (@rmpl/lang/control-program-method section)
  (@rmpl/lang/primitives section)
  (@rmpl/lang/noop section)
  (@rmpl/lang/combinators section)
  (@rmpl/land/conditionals section)
  (@rmpl/lang/events section))
