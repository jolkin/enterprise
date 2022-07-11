;;;; Authors:
;;;;   David Wang

(in-package #:abstract-data-types/test)

(in-suite :adt-fibonacci-heap)

(def-test test-fib-heap-insert-remove ()
  (let ((heap (make-instance 'adt::fib-heap)))
    ;; insertion
    (adt::fib-heap-insert heap 3)
    (is (= 3 (adt::fib-node-key (adt::fib-heap-min-node heap))) )
    (adt::fib-heap-insert heap 2)
    (is (= 2 (adt::fib-node-key (adt::fib-heap-min-node heap))) )
    (adt::fib-heap-insert heap 1)
    (is (= 1 (adt::fib-node-key (adt::fib-heap-min-node heap))) )
    ;; check count
    (is (=  (adt::fib-heap-num-nodes heap) 3))
    ;; removal
    (is (= 1 (adt::fib-node-key (adt::fib-heap-extract-min heap))))
    (is (=  (adt::fib-heap-num-nodes heap) 2))
    (is (= 2 (adt::fib-node-key (adt::fib-heap-extract-min heap))))
    (is (=  (adt::fib-heap-num-nodes heap) 1))
    (is (= 3 (adt::fib-node-key (adt::fib-heap-extract-min heap))))
    (is (=  (adt::fib-heap-num-nodes heap) 0))))

(def-test test-fib-heap-insert-remove-same ()
  (let ((heap (make-instance 'adt::fib-heap)))
    ;; insertion
    (adt::fib-heap-insert heap 3)
    (is (= 3 (adt::fib-node-key (adt::fib-heap-min-node heap))) )
    (adt::fib-heap-insert heap 2)
    (is (= 2 (adt::fib-node-key (adt::fib-heap-min-node heap))) )
    (adt::fib-heap-insert heap 2)
    (is (= 2 (adt::fib-node-key (adt::fib-heap-min-node heap))) )
    (adt::fib-heap-insert heap 1)
    (is (= 1 (adt::fib-node-key (adt::fib-heap-min-node heap))) )
    ;; check count
    (is (=  (adt::fib-heap-num-nodes heap) 4))
    ;; removal
    (is (= 1 (adt::fib-node-key (adt::fib-heap-extract-min heap))))
    (is (=  (adt::fib-heap-num-nodes heap) 3))
    (is (= 2 (adt::fib-node-key (adt::fib-heap-extract-min heap))))
    (is (=  (adt::fib-heap-num-nodes heap) 2))
    (is (= 2 (adt::fib-node-key (adt::fib-heap-extract-min heap))))
    (is (=  (adt::fib-heap-num-nodes heap) 1))
    (is (= 3 (adt::fib-node-key (adt::fib-heap-extract-min heap))))
    (is (=  (adt::fib-heap-num-nodes heap) 0))))

(def-test test-fib-heap-decrease-key ()
  (let ((heap (make-instance 'adt::fib-heap))
        node1 node2 node3)
    ;; use the variables to suppress warnings
    node1 node2 node3
    ;; insert nodes
    (setf node1 (adt::fib-heap-insert heap 10))
    (setf node2 (adt::fib-heap-insert heap 20))
    (setf node3 (adt::fib-heap-insert heap 30))
    ;; check count
    (is (=  (adt::fib-heap-num-nodes heap) 3))
    ;; decrease key
    (adt::fib-heap-decrease-key heap node2 5)
    ;; check count
    (is (=  (adt::fib-heap-num-nodes heap) 3))

    ;; removal
    (is (= 5 (adt::fib-node-key (adt::fib-heap-extract-min heap))))
    (is (=  (adt::fib-heap-num-nodes heap) 2))
    (is (= 10 (adt::fib-node-key (adt::fib-heap-extract-min heap))))
    (is (=  (adt::fib-heap-num-nodes heap) 1))
    (is (= 30 (adt::fib-node-key (adt::fib-heap-extract-min heap))))
    (is (=  (adt::fib-heap-num-nodes heap) 0))))
