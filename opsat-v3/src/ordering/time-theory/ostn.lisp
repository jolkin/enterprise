(uiop:define-package #:opsat-v3/ordering/time-theory/ostn
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/ordering/cdito/all
          #:opsat-v3/ordering/time-theory/stn
          #:opsat-v3/ordering/abstract-point)
  (:export :ostn-order
           :ostn-stn
           :init-ostn
           :ostn-consistent?
           :update-ostn
           :move-in-ostn))

(in-package #:opsat-v3/ordering/time-theory/ostn)

(setup-logger)

(defsection @opsat-v3-dev/ordering/time-theory/ostn (:title "Ordered simple temporal network"
                                                     :export-children t)
  (ordered-stn class)
  (init-ostn function)
  (ostn-consistent? function)
  (update-ostn function)
  (move-in-ostn function))

(defclass ordered-stn ()
  ((stn
    :initarg :stn
    :accessor ostn-stn)
   (order
    :initarg :order
    :accessor ostn-order)))

(defun init-ostn (stn apa)
  (let ((n (length apa)))
    (loop
       :with nminus1 := (1- (length apa))
       :for i :upto (1- nminus1)
       :for from-event := (ap-event (aref apa i))
       :for to-event := (ap-event (aref apa (1+ i)))
       :do (add-precedence! stn
                            :from-event from-event
                            :to-event to-event
                            :id (format nil "Precedence-~A-~A" i (1+ i))))
    (make-instance 'ordered-stn
                   :stn stn
                   :order (make-array n :initial-contents (loop :for i :to (1- n)
                                                             :collect i)))))

(defun ostn-consistent? (ostn)
  (multiple-value-bind (consistent? neg-cycle) (stn-consistent? (ostn-stn ostn))
    (values consistent? neg-cycle)))

(defun update-ostn (ostn order-change apa)
  (let ((stn (ostn-stn ostn))
        (order (ostn-order ostn)))
    (loop
       :for (a b) :in order-change
       :do
       (move-in-ostn stn a b order apa)
       (move a b order))
    ostn))

(defun move-in-ostn (stn a b total-order apa)
  (let* ((nminus1 (1- (length total-order)))
         (idx-a (aref total-order a))
         (event-a (ap-event (aref apa idx-a))))
    ;; (format t "~%      - Input Order for Insertion: ~A" total-order)
    (cond
      ((= (1+ b) a)
       t)
      ((< a b)
       (format t "~%       - Insert ~A after ~A in STN" a b)
       ;; Process precedence adjacent to event-a
       (let ((idx-aplus1 (aref total-order (1+ a))))
         (format t "~%       - Remove ~A-~A in STN" idx-a idx-aplus1)
         (remove-st-constraint! stn (format nil "Precedence-~A-~A" idx-a idx-aplus1))
         (when (< 0 a)
           (let* ((idx-aminus1 (aref total-order (1- a)))
                  (event-aplus1 (ap-event (aref apa idx-aplus1)))
                  (event-aminus1 (ap-event (aref apa idx-aminus1))))
             (format t "~%       - Remove ~A-~A in STN" idx-aminus1 idx-a)
             (remove-st-constraint! stn (format nil "Precedence-~A-~A" idx-aminus1 idx-a))
             (format t "~%       - Add ~A-~A in STN" idx-aminus1 idx-aplus1)
             (add-precedence! stn
                              :from-event event-aminus1
                              :to-event event-aplus1
                              :id (format nil "Precedence-~A-~A" idx-aminus1 idx-aplus1)))))
       ;; Process precedence adjacent to event-b
       (let* ((idx-b (aref total-order b))
              (event-b (ap-event (aref apa idx-b))))
         (format t "~%       - Add ~A-~A in STN" idx-b idx-a)
         (add-precedence! stn
                          :from-event event-b
                          :to-event event-a
                          :id (format nil "Precedence-~A-~A" idx-b idx-a))
         (when (< b nminus1)
           (let* ((idx-bplus1 (aref total-order (1+ b)))
                  (event-bplus1 (ap-event (aref apa idx-bplus1))))
             (format t "~%       - Remove ~A-~A in STN" idx-b idx-bplus1)
             (remove-st-constraint! stn (format nil "Precedence-~A-~A" idx-b idx-bplus1))
             (format t "~%       - Add ~A-~A in STN" idx-a idx-bplus1)
             (add-precedence! stn
                              :from-event event-a
                              :to-event event-bplus1
                              :id (format nil "Precedence-~A-~A" idx-a idx-bplus1))))))
      ((> a b)
       (format t "~% ~A > ~A" a b)
       ;; Process precedence adjacent to event-a
       (let ((idx-aminus1 (aref total-order (1- a))))
         (remove-st-constraint! stn (format nil "Precedence-~A-~A" idx-aminus1 idx-a))
         (when (< a nminus1)
           (let* ((idx-aplus1 (aref total-order (1+ a)))
                  (event-aminus1 (ap-event (aref apa idx-aminus1)))
                  (event-aplus1 (ap-event (aref apa idx-aplus1))))
             (remove-st-constraint! stn (format nil "Precedence-~A-~A" idx-a idx-aplus1))
             (add-precedence! stn
                              :from-event event-aminus1
                              :to-event event-aplus1
                              :id (format nil "Precedence-~A-~A" idx-aminus1 idx-aplus1)))))
       ;; Process precedence adjacent to event-b
       (let* ((idx-bplus1 (aref total-order (1+ b)))
              (event-bplus1 (ap-event (aref apa idx-bplus1))))
         (add-precedence! stn
                          :from-event event-a
                          :to-event event-bplus1
                          :id (format nil "Precedence-~A-~A" idx-a idx-bplus1))
         (when (> b -1)
           (let* ((idx-b (aref total-order b))
                  (event-b (ap-event (aref apa idx-b))))
             (remove-st-constraint! stn (format nil "Precedence-~A-~A" idx-b idx-bplus1))
             (add-precedence! stn
                              :from-event event-b
                              :to-event event-a
                              :id (format nil "Precedence-~A-~A" idx-b idx-a)))))))
    stn))
