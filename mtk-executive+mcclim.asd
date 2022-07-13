(defsystem #:mtk-executive+mcclim
  :description "A McCLIM based interface to MERS planners and executives."
  :version (:read-file-form "mtk-executive/version.lisp-expr")
  :pathname "mtk-executive/mcclim"
  :components
  ((:file "package")
   (:file "presentation-types" :depends-on ("package"))
   (:file "context-frame" :depends-on ("presentation-types"))
   (:file "clim-executive" :depends-on ("presentation-types"))
   (:file "selectfile" :depends-on ("package"))
   (:file "mtk-executive-mcclim" :depends-on ("presentation-types" "context-frame")))
  :depends-on ("odo+mcclim" "mtk-mcclim-dot"
                            "mcclim" "rmpl"
                            ;; Ugh. Needed by selectfile
                            "cl-fad"))
