(uiop:define-package #:opsat-v3/ordering/cdito/next-move
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/ordering/cdito/utils)
  (:export :next-move))

(in-package #:opsat-v3/ordering/cdito/next-move)

(setup-logger)

(defsection @opsat-v3-dev/ordering/cdito/next-move (:title "next order move")
  (next-move function))

(defun next-move (order conflicts i j)
  (let* ((nminus1 (1- (length order)))
         (l (level order))
         i+ j+)
    (multiple-value-setq (i+ j+)
      (cond
        ((compare (cons i j) (cons (1- l) nminus1) nminus1 #'>=)
             (let ((idx-l (position l order)))
               (values idx-l (1+ idx-l))))
        ((< j nminus1) (values i (1+ j)))
        (t (values (1+ i) (+ 2 i)))))
    ;; (format t "Initial NextMove: [(~A->~A)] ~%" i+ j+)
    (loop
       :for c :in conflicts
       :do
       (let ((ci nminus1) (cj (1+ nminus1)))
         ;; (format t "- Resolving [~A] ~%" c)
         (loop
            :for q :in c
            :for a := (car q)
            :for b := (cdr q)
            :for idx-a := (position a order)
            :for idx-b := (position b order)
            :do
            ;; (format t "---[(~A->~A)] for [~A] ~%" ci cj q)
            (when (and (<= a l) (compare (cons idx-a idx-b) (cons ci cj)
                                         nminus1 #'<))
              (multiple-value-setq (ci cj) (values idx-a idx-b))
              (when (compare (cons ci cj) (cons i+ j+) nminus1 #'<=)
                (loop-finish))))
         ;; (format t "- Require [(~A->~A)]  ~%" ci cj)
         (when (compare (cons i+ j+) (cons ci cj) nminus1 #'<)
           (multiple-value-setq (i+ j+) (values ci cj))
           (when (= nminus1 i+)
             (return (values nminus1 (1+ nminus1))))))
       :finally (return (values i+ j+)))))
