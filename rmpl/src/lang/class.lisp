(uiop:define-package #:rmpl/lang/class
    (:use #:cl
          #:rmpl/doc
          #:rmpl/mop/state-space)
  (:shadowing-import-from #:rmpl/lang/symbol-defs
                          #:defclass))

(in-package #:rmpl/lang/class)

(defsection @rmpl/lang/class (:title "Classes"
                              :export t)
  (defclass macro))

(defmacro defclass (name direct-superclasses direct-slots &rest options)
  "Define a new class. Each class represents a state space that can be
instantiated.

Each slot represents a state variable or parameter. State variables change over
time, whereas parameters do not. Each direct-slot is of the form:

~(SLOT-NAME . PLIST)~

where the following properties are recognized in the ~PLIST~:

+ ~:TYPE~ :: A type specifier for the value the slot can take at any point in
time.

+ ~:ACCESSOR~ :: A function name used to read this slot.

+ ~:CONTROL~ :: If ~T~, this represents a control input variable that can be
completely controlled by the executive."
  `(cl:defclass ,name ,(or direct-superclasses (list 'state-space))
     ,direct-slots
     ,@options))
