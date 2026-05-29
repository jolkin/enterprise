(uiop:define-package #:opsat-v3/test/vars/enumerated
    (:use #:cl
          #:opsat-v3
          #:fiveam
          #:opsat-v3/test/defs)
  (:import-from #:odo))

(in-package :opsat-v3/test/vars/enumerated)

(def-suite :opsat-v3/vars/enumerated :in :opsat-v3)
(in-suite :opsat-v3/vars/enumerated)

;; need to ql:quickload :opsat-v3 and :odo to try it

(defclass my-object ()
  ())

(test basic-enumerated
  (let* ((csp (odo:make-csp))
         (solver)
         (object1 (make-instance 'my-object))
         (object2 (make-instance 'my-object))
         (object3 (make-instance 'my-object))
         (object4 (make-instance 'my-object))
         (object5 (make-instance 'my-object))
         (y (odo:make-variable 'integer :name 'y :max 2 :min 1))
         (x1 (odo:make-variable 'member :name 'x1 :test #'eql :members (list object1 object2)))
         (x2 (odo:make-variable 'member :name 'x2 :test #'eql :members (list object1 object3)))
         (x2-2 (odo:make-variable 'member :name 'x2-2 :test #'eql :members (list object3 object4)))
         (x3 (odo:make-variable 'member :name 'x3 :members (list object4 object5)))
         (x4 (odo:make-variable 'member :name 'x4 :members (list object4)))
         (x5 (odo:make-variable 'member :name 'x5 :test #'eql :members (list object4)))
         (sol nil))

    (odo:state-space-add! csp y)
    (odo:state-space-add! csp x1)
    (odo:state-space-add! csp x2)
    (odo:state-space-add! csp x2-2)
    (odo:state-space-add! csp x3)
    (odo:state-space-add! csp x4)
    (odo:state-space-add! csp x5)

    ;; constraint 1
    (odo:add-constraint! csp (odo:make-constraint (odo:equal (odo:state-space-get csp 'x1)
                                                     (odo:state-space-get csp 'x2))))

    ;; adding constraint2 will make problem not have a solution
    ;; (odo:add-constraint! csp (odo:make-constraint 'equality
    ;;                                       :left (odo:state-space-get csp 'x1)
    ;;                                       :right (odo:state-space-get csp 'x2-2)))

    ;; constraint 3
    (odo:add-constraint! csp (odo:make-constraint (odo:equal (odo:state-space-get csp 'x3)
                                                     (odo:state-space-get csp 'x4))))

    ;; adding constraint 4 will make constraint ill defined
    ;; but equality constraint already has the check...
    ;; (odo:add-constraint! csp (odo:make-constraint 'equality
    ;;                                       :left (odo:state-space-get csp 'x1)
    ;;                                       :right (odo:state-space-get csp 'x3)))

    ;; constraint 5
    ;; it is defined that object4 is mapped to different int using different
    ;; test function
    (odo:add-constraint! csp (odo:make-constraint (odo:equal (odo:state-space-get csp 'x2-2)
                                                     (odo:state-space-get csp 'x5))))

    (odo:add-constraint! csp (odo:make-constraint (odo:all-diff-except (list x3 x4) object4)))

    (setf solver (make-csp-solver csp))
    (setf sol (next-solution solver))

    (is (eql (odo:assigned-value (odo:state-space-get sol 'x1)) object1))
    (is (eql (odo:assigned-value (odo:state-space-get sol 'x2)) object1))
    (is (equal (odo:assigned-value (odo:state-space-get sol 'x3)) object4))
    (is (equal (odo:assigned-value (odo:state-space-get sol 'x4)) object4))
    (is (eql (odo:assigned-value (odo:state-space-get sol 'x5)) object4))
    (is (eql (odo:assigned-value (odo:state-space-get sol 'x2-2)) object4))))
