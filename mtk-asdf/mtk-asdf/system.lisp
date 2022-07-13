;;;; System

(in-package #:mtk-asdf)

(defclass mtk-system (asdf-release-ops:release-system)
  ((cached-extended-version
    :initform nil
    :accessor mtk-system-cached-extended-version
    :documentation
    "Whenever the extended version of a system is computed, store it in this
slot. This allows the version to persist, even if the image is dumped and the
git repo is no longer available.")))

(defclass mtk-package-inferred-system (mtk-system
                                       asdf-release-ops:package-inferred-release-system)
  ())

(defgeneric mtk-system-full-version (system))

;; I (etimmons) have it on good authority that COMPONENT-VERSION will be
;; extended in the future to provide two VALUES by definition. So let's just
;; return two values now...
(defmethod asdf:component-version ((system mtk-system))
  (let ((full-version (ignore-errors (mtk-system-full-version system))))
    (when full-version
      (setf (mtk-system-cached-extended-version system) full-version)))
  (values (call-next-method) (mtk-system-cached-extended-version system)))

(defmethod asdf:component-version ((system mtk-package-inferred-system))
  (let ((primary-system (asdf:find-system (asdf:primary-system-name system))))
    (if (eql primary-system system)
        (call-next-method)
        (asdf:component-version primary-system))))

(defmethod asdf-release-ops::release-system-version-designator ((s mtk-system))
  (multiple-value-bind (default-version extended-version)
      (asdf:component-version s)
    (if (null extended-version)
        default-version
        extended-version)))
