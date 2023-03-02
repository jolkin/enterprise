(in-package #:common-lisp-user)

(defpackage #:rubato/utilities
  (:use #:common-lisp)

  (:import-from #:alexandria
                #:ensure-list)

  (:import-from #:chance-constraint
                #:requirements
                #:max-prob-violation)

  (:import-from #:float-features
                #:double-float-negative-infinity
                #:double-float-positive-infinity)

  (:import-from #:iterate
                #:iter
                #:for)

  (:import-from #:num-opt/expressions
                #:e+
                #:e-
                #:e*
                #:e/
                #:ecdf)

  (:import-from #:num-opt/models
                #:expression-constraint)

  (:import-from #:probability-distribution
                #:continuous-uniform-distribution
                #:normal-distribution)

  (:import-from #:temporal-networks
                #:make-simple-temporal-network-with-uncertainty
                #:temporal-constraint
                #:simple-temporal-constraint
                #:simple-contingent-temporal-constraint
                #:probabilistic-temporal-constraint
                #:lower-bound
                #:upper-bound
                #:dist-type
                #:uniform
                #:normal
                #:dist-parameters
                #:find-temporal-constraint
                #:do-events
                #:do-constraints
                #:copy-into-network)

  (:export #:bimap
           #:bimap/has-key
           #:bimap/has-value
           #:bimap/map-forward
           #:bimap/map-backward
           #:bimap/add-mapping!
           #:bimap/remove-mapping!
           #:ht/present-p

           #:with-temporal-constraints
           #:do-stcs
           #:do-prob-durs
           #:make-distribution
           #:square
           #:get-distribution-statistics

           #:make-edge
           #:edge/constraint
           #:edge/bound
           #:edge/direction
           #:edge/weight
           #:cycle
           #:make-cycle
           #:cycle/edges
           #:cycle/weight
           #:semi-reducible-cycle
           #:make-semi-reducible-cycle
           #:srcycle/extensions

           #:make-risk-allocation-variable
           #:var/name
           #:nvar/lower-bound
           #:nvar/upper-bound
           #:ra-var/initial-point
           #:map-variable-to-num-opt

           #:expression/operator
           #:expression/arguments
           #:expression/linear-p
           #:expression/linear-inequality-p
           #:expression/conjunction-p
           #:expression/disjunction-p
           #:map-expression-to-num-opt
           #:negate-expression

           #:make-risk-allocation-mappings
           #:pstn<=>ra-vars
           #:cc<=>rcc
           #:pstn<=>stnu
           #:ra-vars<=>stnu
           #:reformulate-problem

           #:make-negative-cycle-mappings
           #:negcycles
           #:negcycles-ra
           #:negcycles-ra-resolutions
           #:nc<=>nc-ra
           #:nc-ra<=>nc-res
           #:srnc-res<=>svar))
