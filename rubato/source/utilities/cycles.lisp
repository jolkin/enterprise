(in-package #:rubato/utilities)

(defstruct (edge (:conc-name edge/))
  (constraint (error "Must specify :constraint.") :type temporal-constraint)
  (bound (error "Must specify :bound.") :type keyword)
  (direction (error "Must specify :direction.") :type keyword)
  (weight (error "Must specify :weight.") :type real))

(defstruct (path (:conc-name path/))
  (edges '() :type list)
  (weight 0 :type real))

(defstruct (cycle (:conc-name cycle/)
                  (:include path)))

(defstruct (semi-reducible-cycle (:conc-name srcycle/)
                                 (:include cycle))
  (extensions '() :type list))
