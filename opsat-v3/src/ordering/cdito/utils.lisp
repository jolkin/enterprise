(uiop:define-package #:opsat-v3/ordering/cdito/utils
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:alexandria)
  (:export :level
           :move
           :get-order-change
           :compare
           :order-move-type
           :feasible-move-p
           :pseudo-move-p))

(in-package #:opsat-v3/ordering/cdito/utils)

(setup-logger)

(defsection @opsat-v3-dev/ordering/cdito/utils (:title "ordering utils")
  (level function)
  (move function)
  (get-order-change function)
  (compare function)
  (order-move-type function)
  (order-move-p function)
  (feasible-move-p function)
  (pseudo-move-p function))

(defun level (order)
  (loop
     :for e :across order
     :for idx := 0 :then (1+ idx)
     :unless (= idx e)
     :do (return idx)
     :finally (return (1- (length order)))))

(defun move (i j total-order)
  ;; (format t "   ~A ? ~A ~%" a b)
  (let* ((p-i (aref total-order i)))
    (cond
      ((= (1+ j) i)
       t)
      ((< i j)
       ;; (format t "~% ~A < ~A" i j)
       ;; Operate on `TOTAL ORDER`
       (loop
          :for k :from i :upto (1- j)
          :do (setf (aref total-order k) (aref total-order (1+ k)))
          :finally (setf (aref total-order j) p-i)))
      ((> i j)
       ;; (format t "   ~A > ~A ~%" a b)
       ;; Operate on `TOTAL ORDER
       (loop
          :for k :from (1- i) :downto (1+ j)
          :do (setf (aref total-order (1+ k)) (aref total-order k))
          :finally
          (setf (aref total-order (1+ j)) p-i))))))

(defun get-order-change (source-order target-order)
  (let* ((source (copy-array source-order))
         (target (copy-array target-order))
         (source-level (level source))
         (target-level (level target))
         (source-level-idx (position source-level source))
         (target-level-idx (position target-level target))
         right-moves left-moves)
    (loop
       :do (cond
             ((and (= source-level target-level)
                   (equalp source target))
              (when (and left-moves right-moves)
                (let* ((left-move (first left-moves))
                       (left-move-from (car left-move))
                       (left-move-to (1+ (cdr left-move)))
                       (right-move (first right-moves))
                       (right-move-from (car right-move))
                       (right-move-to (cdr right-move)))
                  (when (= left-move-to right-move-from)
                    ;; (format t "--- Merge Sibling Moves: Left Move:[(~A->~A)] Right:[(~A->~A)]~%"
                    ;;         left-move-from left-move-to right-move-from right-move-to)
                    (pop left-moves)
                    (pop right-moves)
                    (if (< left-move-from right-move-to)
                        (push (cons left-move-from right-move-to) right-moves)
                        (push (cons left-move-from (1- right-move-to)) left-moves)))))
              ;; (format t "- Order Change: ~A ~%" (append (reverse right-moves) left-moves))
              (return (append (reverse left-moves) right-moves)))
             ((< source-level target-level)
              ;; (format t "--- Source-Order Moves from [~A] to " source) ;
              (move source-level-idx (1- source-level) source)
              ;; (format t "[~A] by taking [(~A -> ~A)] ~%" source source-level-idx (1- source-level))
              (push (cons source-level-idx (1- source-level)) left-moves)
              (setq source-level (level source))
              (setq source-level-idx (position source-level source)))
             (t
              ;; (format t "--- Target-Order Moves to [~A] from " target)
              (move target-level-idx (1- target-level) target)
              ;; (format t "[~A] by taking [(~A -> ~A)] ~%" target target-level target-level-idx)
              (push (cons target-level target-level-idx) right-moves)
              (setq target-level (level target))
              (setq target-level-idx (position target-level target)))))))

(defun compare (move-a move-b nminus1 op)
  ;; (unless (and (order-move-p move-a)
  ;;              (order-move-p move-b))
  ;;   (error "Should be Order Moves."))
  (let ((n (1+ nminus1))
        (ia (car move-a))
        (ja (cdr move-a))
        (ib (car move-b))
        (jb (cdr move-b)))
    (funcall op (+ (* n ia) ja) (+ (* n ib) jb))))


(defun order-move-type (move order)
  (cond
    ((not (order-move-p move order))
     nil)
    ((feasible-move-p move order)
     :feasible-move)
    ((pseudo-move-p move order)
     :pseudo-move)
    (t :other)))

(defun order-move-p (move order)
  (let ((nminus1 (1- (length order)))
        (i (car move))
        (j (cdr move)))
    (and (integerp i) (<= 0 i) (<= i nminus1)
         (integerp j) (<= 0 j) (<= j nminus1))))

(defun feasible-move-p (move order)
  (let ((l (level order)))
    (and (order-move-p move order)
         (let ((i (car move))
               (j (cdr move)))
           ;; or (<= (+ (* n i) j) (* n l))
           (and (< i l) (< i j))))))

(defun pseudo-move-p (move order)
  (let ((l (level order)))
    (and (order-move-p move order)
         (let* ((i (car move))
                (j (cdr move))
                (p-i (aref order i)))
           (and (= p-i l) (< i j))))))
