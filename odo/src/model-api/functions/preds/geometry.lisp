(in-package #:odo/model-api)

(defsection @odo/model-api/functions/preds/geometry
    (:title "Geometry Predicates")
  (odo:geom-within odo-function))

(define-odo-function odo:geom-within (point geom)
  (:documentation
   "Returns T if the point is within the specified geometry.")
  (:ftype (t t) boolean))

(define-odo-function odo:region-within (point geom)
  (:documentation
   "Return T if the ponit is within the specified geometry.
If is-3d is T we assume point and geom are 3D. Otherwise they are 2D
geom ordering: left right top bottom")
  (:ftype (list list) boolean))
