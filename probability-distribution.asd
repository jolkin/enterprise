(defsystem "probability-distribution"
  :version "0.1.0"
  :depends-on ("mtk-utils-infinity")
  :pathname "probability-distribution/"
  :components ((:file "package")
               (:file "continuous-probability-distribution"
                      :depends-on ("package"))
               (:file "continuous-uniform-distribution"
                      :depends-on ("continuous-probability-distribution"))
               (:file "normal-distribution"
                      :depends-on ("continuous-probability-distribution"))
               (:file "truncated-normal-distribution"
                      :depends-on ("continuous-probability-distribution"))))
