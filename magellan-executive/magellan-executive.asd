(in-package #:asdf-user)

(asdf:defsystem "magellan-executive"
  :name "magellan-executive"
  :depends-on ("mtk-executive" "dexador" "yason")
  :pathname "src"
  :components
  ((:file "package")
   (:file "executive" :depends-on ("package"))))

(asdf:defsystem "magellan-executive/test"
  :name "magellan-executive/test"
  :depends-on ("magellan-executive")
  :pathname "test"
  :serial t
  :components ((:file "package")
               (:file "parallel-samples")))
