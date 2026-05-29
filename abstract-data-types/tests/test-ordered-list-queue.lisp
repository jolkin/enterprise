(in-package #:abstract-data-types/test)

(in-suite :adt-ordered-list-queue)

(def-test test-basic-ordered-list-functionality ()
  (let ((ordered-list (make-ordered-list-queue))
        (elements '(1 2 3 4 5 6 7)))
    (dolist (elt elements)
            (coll-add! ordered-list elt))
    (is (equal elements (coll-tolist ordered-list))
        (format nil "Failed add! on ordered-list-queue."))))
