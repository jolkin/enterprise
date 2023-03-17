(uiop:define-package #:opsat-v3/ordering/time-theory/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/ordering/cdito/all
          #:opsat-v3/ordering/time-theory/stn
          #:opsat-v3/ordering/time-theory/ostn
          #:opsat-v3/ordering/abstract-point)
  (:export #:init-stn
           #:stn-consistent?
           #:make-time-theory))

(in-package #:opsat-v3/ordering/time-theory/all)

(setup-logger)

(defsection @opsat-v3-dev/ordering/time-theory/all (:title "time theory")
  (@opsat-v3-dev/ordering/time-theory/apsp section)
  (@opsat-v3-dev/ordering/time-theory/stn section)
  (@opsat-v3-dev/ordering/time-theory/ostn section)

  (make-time-theory function)
  (time-theory-checking function)
  (negcyc-to-formula function))


(defun make-time-theory (order stn apa)
  (make-theory
   :checking-function #'time-theory-checking
   :incremental-p t
   :order order
   :args (list :ostn (init-ostn stn apa)
               :apa apa)))

(defun time-theory-checking (&key order-change args)
  (let ((ostn (getf args :ostn))
        (apa (getf args :apa))
        ostn-consistent?
        neg-cycle)
     ;; (format t "Order Change ~A ~%" order-change)
    ;; (format t "Check Temporal Consistency for ~A ~%" (loop :for ap :across apa :collect (ap-event ap)))
    (update-ostn ostn order-change apa)
    ;; (format t "OSTN: ~A ~%" (ostn-order ostn))
    (multiple-value-setq (ostn-consistent? neg-cycle)
      (ostn-consistent? ostn))
    (if ostn-consistent?
        (progn
          ;; (format t "Temporal Consistent! ~%")
          (values t nil))
        (progn
          ;; (format t "Temporal Consistent? :~A --- ~A ~%" ostn-consistent?
          ;;         (negcyc-to-formula neg-cycle apa (ostn-order ostn)))
          (values nil (negcyc-to-formula neg-cycle apa (ostn-order ostn)))))))

(defun negcyc-to-formula (neg-cycle apa order)
  "[ordering a<b] means [b--(-epsilon)-->a]"
  (let ((table (event-idx-table apa))
        formula)
    (loop
       :for edge :in neg-cycle
       :for a := (gethash (second edge) table)
       :for position-a := (position a order)
       :for b := (gethash (first edge) table)
       :for position-b := (position b order)
       ;; :do (format t "Edge: ~A->~A ~%" a b)
       :when (and a b (< position-a position-b))
       :do (push (cons b a) formula))
    formula))
