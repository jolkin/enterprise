(uiop:define-package #:opsat-v3/test/all
    (:use #:cl
          #:fiveam

          #:opsat-v3/test/ordering/jss
          #:opsat-v3/test/ordering/network

          #:opsat-v3/test/general/nqueens
          #:opsat-v3/test/general/regression

          #:opsat-v3/test/search/dfs
          #:opsat-v3/test/search/a-star
          #:opsat-v3/test/search/bb

          #:opsat-v3/test/objectives/attribute
          #:opsat-v3/test/objectives/custom

          #:opsat-v3/test/vars/enumerated
          #:opsat-v3/test/vars/conditional
          #:opsat-v3/test/vars/uncontrollable

          #:opsat-v3/test/propagators/all

          ;; #:opsat-v3/test/subsolvers/ipopt
          ;; #:opsat-v3/test/subsolvers/ipopt-optimization
          ;; #:opsat-v3/test/subsolvers/ipopt-debug ;TODO: unresolved bug
          #:opsat-v3/test/subsolvers/temporal-networks/stn
          #:opsat-v3/test/subsolvers/temporal-networks/relaxation
          #:opsat-v3/test/subsolvers/temporal-networks/stnu
          #:opsat-v3/test/subsolvers/temporal-networks/mzn-tpns
          #:opsat-v3/test/subsolvers/temporal-networks/pstn
          #:opsat-v3/test/subsolvers/multiple

          ;; #:opsat-v3/test/relaxation/discrete
          ;; #:opsat-v3/test/relaxation/continuous

          #:opsat-v3/test/model-modification/variable-addition
          #:opsat-v3/test/model-modification/regression))

(in-package #:opsat-v3/test/all)
