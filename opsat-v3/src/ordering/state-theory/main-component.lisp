(uiop:define-package #:opsat-v3/ordering/state-theory/main-component
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log)
  (:export :make-mf
           :mf-constant-eps
           :mf-uniform-eps

           :make-mc
           :mc-mfs
           :mc-eps))

(in-package #:opsat-v3/ordering/state-theory/main-component)

(setup-logger)

(defsection @opsat-v3-dev/ordering/state-theory/main-component (:title "main-component"
                                                                :export-children t)
  (main-frame class)
  (make-mf function)
  (main-component class)
  (make-mc function))

(defclass main-frame ()
    ((constant-eps
      :initarg :constant-eps
      :accessor mf-constant-eps)
     (uniform-eps
      :initarg :uniform-eps
      :accessor mf-uniform-eps)))

(defun make-mf (&key (constant-eps nil) (uniform-eps nil))
  (make-instance 'main-frame
                 :constant-eps constant-eps
                 :uniform-eps uniform-eps))

(defclass main-component ()
  ((mfs
    :initarg :mfs
    :accessor mc-mfs)
   (eps
    :initarg :eps
    :accessor mc-eps)))

(defun make-mc (mfs)
  (let (constant-eps
        uniform-eps)
    (loop
       :for mf :in mfs
       :do
       (setf constant-eps (union constant-eps (mf-constant-eps mf)))
       (setf uniform-eps (union uniform-eps (mf-uniform-eps mf))))
    (make-instance 'main-component
                   :mfs mfs
                   :eps (append constant-eps uniform-eps))))
