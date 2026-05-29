;; This is a script to convert an odo CSP into a minizinc program
(uiop:define-package #:odo/io/minizinc/o2m
    (:use #:cl
          #:alexandria)
    (:local-nicknames (#:io #:odo/io)))

(in-package #:odo/io/minizinc/o2m)

;(defsection @odo/io/minizinc/o2m (:title "Odo to minizinc")
;;  (odo:write-csp-as-mzn function))


(defclass simplified-constraint ()
    ((start-event
      :initarg :start-event
      :initform nil
      :reader odo:start-event)
     (end-event
      :initarg :end-event
      :initform nil
      :reader odo:end-event)
     (min-val
      :initarg :min
      :initform nil
      :reader odo:lower-bound)
     (max-val
      :initarg :max
      :initform nil
      :reader odo:upper-bound)
     (condition
      :initarg :condition
      :initform nil
      :reader odo:condition)
     (contingent
      :initarg :contingent
      :initform nil
      :reader odo:contingent-p)))

(defparameter *max-num* 100000)

(defun odo:write-csp-as-mzn (csp pathname)
  (with-open-file (stream pathname
                          :direction :output
                          :if-exists :supersede
                          :if-does-not-exist :create)
    (write-csp-to-mzn csp stream)))

(defun write-csp-to-mzn (csp stream)
  (format stream "int: INFINITY = ~d;~%" *max-num*)
  (format stream "bool: NIL = false;~%")
  (format stream "bool: T = true;~%")
  (print-non-event-vars (odo:state-space csp) stream)
  (print-stnu-constraints stream (odo::constraint-list csp) (get-events csp))
  (format stream "solve satisfy;"))


(defun get-events (csp)
  (let ((out ()))
    (dolist (var (odo:state-space-list (odo:state-space csp)))
      (when (odo:event-p var)
        (push var out)))
    out))


(defun print-domain-to-mzn-stream-int ( var stream)
  (format stream "var ~D..~D: ~A;~%"
          (odo:min-val (odo:variable-domain var))
          (odo:max-val (odo:variable-domain var))
          (get-mzn-name var)
          ))

(defun print-domain-to-mzn-stream-bool (var stream)
  (format stream "var bool: ~A;~%"

          (get-mzn-name var)
          ))

(defun get-mzn-name (ev)
  (if (stringp (odo:name ev))
      (substitute #\_ #\-
                  (substitute #\_ #\# (odo:name ev)))
      (odo:name ev)))

(defun get-dc-name (ev1 ev2)
  (format nil "~A_~A" (get-mzn-name ev1) (get-mzn-name ev2)))

(defun get-dc-name-3 (ev1 ev2 ev3)
  (format nil "~A_~A_~A" (get-mzn-name ev1) (get-mzn-name ev2) (get-mzn-name ev3)))

(defun print-non-event-vars (state-space stream)
  (dolist (var (odo:state-space-list state-space))
    (unless (odo:event-p var)
        ;;(format stream "var 0.0..100000.0: ~A;~%" (odo:name var))
        (if (typep (odo:domain-type var) 'odo:pure-integer-domain)
            (print-domain-to-mzn-stream-int var stream)
            (print-domain-to-mzn-stream-bool var stream)))))


(defun print-linear-ineq (expr)
  (let* (operator)
    (case (odo:operator expr)
      (odo:linear-<=
       (setf operator "<="))
      (odo:linear->=
       (setf operator ">="))
      (odo:linear-<
       (setf operator "<"))
      (odo:linear->
       (setf operator ">"))
      (otherwise (return-from print-linear-ineq nil)))
    (let* ((b (odo:argument-value expr 'b))
           (coeffs (odo:argument-value expr 'c))
           (x (odo:argument-value expr 'x))
           (str-list))
      (loop for i from 0 below (length coeffs)
            do
               (push (format nil "(~A*~A)" (nth i coeffs) (odo:name (nth i x))) str-list))
      (format nil "~{~A~^+ ~} ~A ~A" str-list operator b))))



(defun %print-non-temporal-var (var)
  ;;(break "reached bottom on var")
  (odo:name var))


(defun %print-non-temporal-constraint (expr)
  ;; top level is always an expression

  (let (
        (left-str-1 "")
        (right-str-1 "")
        (left-1 (odo:argument-value expr 'left))
        (right-1 (odo:argument-value expr 'right)))
    ;; get left first
    (format t "doing left side~%")
    (if (not (odo:variable-p left-1))
        (if (eql (odo:operator left-1) odo:and)

        (let* ((left-2 (odo:argument-value left-1 'left))
               (right-2 (odo:argument-value left-1 'right))
               ;;(empty (format t "got arguments left ~%"))
               (left-str-2 (if (odo:variable-p left-2) (odo:name left-2) left-2))
               (right-str-2 (if (odo:variable-p right-2) (odo:name right-2) right-2)))
          (format t "about to check operator left")
          (ecase (odo:operator left-1)
            (odo:equal
             (setf left-str-1 (format nil "(~A = ~A)" left-str-2 right-str-2)))
            (odo:<->
             (setf left-str-1 (format nil "(~A = ~A)" left-str-2 right-str-2)))
            (odo:and
             (setf left-str-1 (format nil "(~A /\\ ~A)" left-str-2 right-str-2)))
            (odo:or
             (setf left-str-1 (format nil "(~A \\/ ~A)" left-str-2 right-str-2)))

            )))
        (if (odo:variable-p left-1)
            (setf left-str-1 (odo:name left-1))
            (setf left-str-1 left-1)))

    ;; get right side next
    (format t "doing right side~%")
    (if (not (odo:variable-p right-1))
        (let* ((left-2 (odo:argument-value right-1 'left))
               (right-2 (odo:argument-value right-1 'right))
              (left-str-2 (if (odo:variable-p left-2) (odo:name left-2) left-2))
              (right-str-2 (if (odo:variable-p right-2) (odo:name right-2) right-2)))
          (ecase (odo:operator right-1)
            (odo:equal
             (setf right-str-1 (format nil "(~A = ~A)" left-str-2 right-str-2)))
            (odo:<->
             (setf right-str-1 (format nil "(~A = ~A)" left-str-2 right-str-2)))
            (odo:and
             (setf right-str-1 (format nil "(~A /\\ ~A)" left-str-2 right-str-2)))
            (odo:or
             (setf right-str-1 (format nil "(~A \\/ ~A)" left-str-2 right-str-2)))))
        (if (odo:variable-p right-1)
            (setf right-str-1 (odo:name right-1))
            (setf right-str-1 right-1)))
    (ecase (odo:operator expr)
      (odo:equal
       (format nil "constraint ~A = ~A;~%" left-str-1 right-str-1))
      (odo:<->
       (format nil "constraint ~A = ~A;~%" left-str-1 right-str-1))
      (odo:and
       (format nil "constraint ~A /\\ ~A;~%" left-str-1 right-str-1))
      (odo:or
       (format nil "constraint ~A \\/ ~A;~%" left-str-1 right-str-1)))))


  ;; Second level is either an expression, variable or value

  ;; Third level is either a variable or a value

(defun print-non-temporal-constraint (expr)
  ;;(format t "printing ~A~%" expr)
  (when (not expr)
    (break "hit empty"))
  (if (not (odo:variable-p expr))
      (if (odo:expression-p expr)
          (if (print-linear-ineq expr)
              (return-from print-non-temporal-constraint (print-linear-ineq expr))

              (ecase (odo:operator expr)


                (odo:not
                 ;;(break "hit not")
                 (format nil "(not ~A)" (print-non-temporal-constraint (odo:argument-value expr 'x))))
                (odo:equal
                 (format t "hit equal~%")
                 (let* ((left-arg (odo:argument-value expr 'left))
                        (right-arg (odo:argument-value expr 'right))
                        (left (if (odo:variable-p left-arg) (get-mzn-name left-arg) (print-non-temporal-constraint left-arg)))
                        ;;(empty (format t "retrieved left: ~A~%" left))
                        (right (if (odo:variable-p right-arg) (get-mzn-name right-arg) (print-non-temporal-constraint right-arg))))
                   (format nil "(~A = ~A)" left right)))
                (odo:=
                 (format t "hit =~%")
                 (let* ((left-arg (odo:argument-value expr 'left))
                        (right-arg (odo:argument-value expr 'right))
                        (left (if (odo:variable-p left-arg) (get-mzn-name left-arg) (print-non-temporal-constraint left-arg)))
                        ;;(empty (format t "retrieved left: ~A~%" left))
                        (right (if (odo:variable-p right-arg) (get-mzn-name right-arg) (print-non-temporal-constraint right-arg))))
                   (format nil "(~A = ~A)" left right)))

                (odo:<->
                 (format t "hit <=>~%")
                 (let* ((left-arg (odo:argument-value expr 'left))
                        (right-arg (odo:argument-value expr 'right))
                        (left (if (odo:variable-p left-arg) (get-mzn-name left-arg) (print-non-temporal-constraint left-arg)))
                        ;;(empty (format t "retrieved left: ~A~%" left))
                        (right (if (odo:variable-p right-arg) (get-mzn-name right-arg) (print-non-temporal-constraint right-arg))))
                   (format nil "(~A = ~A)" left right)))
                (odo:->
                    (format t "hit =>~%")
                    (let* ((left-arg (odo:argument-value expr 'left))
                           (right-arg (odo:argument-value expr 'right))
                           (left (if (odo:variable-p left-arg) (get-mzn-name left-arg) (print-non-temporal-constraint left-arg)))
                           ;;(empty (format t "retrieved left: ~A~%" left))
                           (right (if (odo:variable-p right-arg) (get-mzn-name right-arg) (print-non-temporal-constraint right-arg))))
                      (format nil "(~A -> ~A)" left right)))
                (odo:and
                 (format t "hit and~%")
                 (let ((out()))
                   (dolist (arg (odo:arguments expr))
                     (push (print-non-temporal-constraint arg) out))
                   (format nil "(~{~A~^ /\\ ~})" out)))
                ;;(break "printing and")
                (odo:or
                 (format t "hit or~%")
                 (let ((out ()))
                   (dolist (arg (odo:arguments expr))
                     (push (print-non-temporal-constraint arg) out))
                   (format nil "(~{~A~^ \\/ ~})" out)))
                (otherwise (format nil "~A" expr))))
              (format nil "~A" expr))
          (format nil "~A" (get-mzn-name expr))))

(defun print-non-temporal-constraint-2 (expr)
  (format t "printing from 2 ~A~%" expr)
  (if (odo:expression-p expr)

      (let* ((left-arg (odo:argument-value expr 'left))
             (right-arg (odo:argument-value expr 'right))
             (left (if (odo:variable-p left-arg) (odo:name left-arg) left-arg))
             ;;(empty (format t "retrieved left 2: ~A~%" left))
             (right (if (odo:variable-p right-arg) (odo:name right-arg) right-arg)))
      (ecase (odo:operator expr)
        (odo:equal
         (format nil "(~A = ~A)" left right))
        (odo:<->
         (format nil "(~A = ~A)" left right))
        (odo:and
         (break "printing and")
         (format nil "(~A /\\ ~A)" left right))
        (odo:or
         (format nil "(~A \\/ ~A)" left right)
        (otherwise (format nil "~A" expr)))))
      (format nil "~A" expr)))




;;We assume a canonicalized CSP, therefore all temporal constraints are conditioned on at most one variable
(defun process-constraints (constraints stream)
  (let ((out ())
        (count 0))
    (dolist (constr constraints)
      (setf count (+ count 1))
      (let ((c (odo:expression constr)))
      (case (odo:operator c)
        (odo:->
            (let* ((condition (odo:argument-value c 'odo:left))
                   (expr (odo:argument-value c 'odo:right))
                   (simple-c (make-instance 'simplified-constraint
                                              :start-event (odo:argument-value expr 'from)
                                              :end-event (odo:argument-value expr 'to)
                                              :min (odo:argument-value expr 'lower-bound)
                                              :max (odo:argument-value expr 'upper-bound)
                                              :contingent (typep (odo:type constr) 'odo:contingent-constraint)
                                              :condition condition)))
              (push simple-c out)))
        (odo:simple-temporal

         (let ((simple-c (make-instance 'simplified-constraint
                                  :start-event (odo:argument-value c 'from)
                                  :end-event (odo:argument-value c 'to)
                                  :min (odo:argument-value c 'lower-bound)
                                  :max (odo:argument-value c 'upper-bound)
                                  :contingent (typep (odo:type constr) 'odo:contingent-constraint)
                                  :condition nil)))
                          (push simple-c out)))
        (otherwise
         ;;(break "printing non termporal ~A" count)

         (format stream "constraint ~A;% Non-temporal~%"
                 (print-non-temporal-constraint c)))
        )))
  out))





(defun print-conditional-constraint (stream constr condition)
  (unless constr
    (break "hit empty"))
  (if condition
      (progn
        ;;(break "hit if")
        (format stream "constraint if ~A then ~A endif;~%"
                (if (odo:variable-p condition) (get-mzn-name condition) condition)
                constr))
      (format stream "constraint ~A;% Conditional ~%" constr)))

(defun print-negative-cycle-constraints (stream events)
  (dolist (ev1 events)
    (dolist (ev2 events)
      (unless (eql ev1 ev2)
        (format stream "constraint ~A + ~A >= 0;% Non-Negative ~%" (get-dc-name ev1 ev2) (get-dc-name ev2 ev1))))))

(defun print-constraint-bound-requirements (stream constraints)
  (dolist (c constraints)
    (let ((start (odo:start-event c))
          (end (odo:end-event c))
          (condition (if (odo:condition c) (get-mzn-name (odo:condition c))))
          (lb (odo:lower-bound c))
          (ub (odo:upper-bound c)))
      ;;(break "check c")
      (when (odo:contingent-p c)
        (print-conditional-constraint stream
                                      (format nil "~A >= ~F"
                                              (get-dc-name start end) ub)
                                      condition)
        (print-conditional-constraint stream
                                      (format nil "~A >= -~F"
                                              (get-dc-name end start) (floor lb))
                                      condition))

        ;;(format stream "constraint ~A >= ~F; % Upper bound cont~% " (get-dc-name start end) ub)
        ;;(format stream "constraint ~A >= -~F; % Lower bound cont~%" (get-dc-name end start) lb))
        (unless (eql start end)
          (print-conditional-constraint stream
                                      (format nil "~A <= ~F"
                                              (get-dc-name start end) ub)
                                      condition)
        (print-conditional-constraint stream
                                      (format nil "~A <= -~F"
                                              (get-dc-name end start) (floor lb))
                                      condition)))))
        ;;(format stream "constraint ~A <= ~F; % Upper bound~% " (get-dc-name start end) ub)
        ;;(format stream "constraint ~A <= -~F; % Lower bound~%" (get-dc-name end start) lb)))))

(defun print-shortest-path-constraints (stream events)
  (dolist (ev1 events)
    (dolist (ev2 events)
      (dolist (ev3 events)
        (unless (or (eql ev1 ev2) (eql ev2 ev3) (eql ev1 ev3))
          (format stream "constraint ~A <= ~A + ~A; % Path ~%"
                  (get-dc-name ev1 ev3)
                  (get-dc-name ev1 ev2)
                  (get-dc-name ev2 ev3)))))))


(defun print-stnu-constraints (stream constraints events)
  (let* ((constr ())
         (cont-constr ())
         (count 0))
    (dolist (cnst constraints)
      (setf count (+ count 1))
      (format t "processing constraint #: ~d~%" count)
      ;;(when (= count 124)
      ;;  (break "at failure case"))
      (let ((c (odo:expression cnst)))
        (case (odo:operator c)
          (odo:not ())
          (odo:->

            (let* ((condition (odo:argument-value c 'odo:left))
                   (expr (odo:argument-value c 'odo:right)))
              (if (eql (odo:operator expr) 'odo:simple-temporal)
                  (let (
                        (simple-c (make-instance 'simplified-constraint
                                              :start-event (odo:argument-value expr 'from)
                                              :end-event (odo:argument-value expr 'to)
                                              :min (odo:argument-value expr 'lower-bound)
                                              :max (odo:argument-value expr 'upper-bound)
                                              :contingent (typep (odo:type cnst) 'odo:contingent-constraint)
                                              :condition condition)))
                    (push simple-c constr)
                    (when (odo:contingent-p simple-c)
                      (push simple-c cont-constr)))
                  (format stream "constraint ~A;~%" (print-non-temporal-constraint c)))))
        (odo:simple-temporal

         (let ((simple-c (make-instance 'simplified-constraint
                                  :start-event (odo:argument-value c 'from)
                                  :end-event (odo:argument-value c 'to)
                                  :min (odo:argument-value c 'lower-bound)
                                  :max (odo:argument-value c 'upper-bound)
                                  :contingent (typep (odo:type cnst) 'odo:contingent-constraint)
                                  :condition nil)))
           ;;(break "constraint type: ~A" (odo:type cnst))
           (push simple-c constr)
           (when (odo:contingent-p simple-c)
             (push simple-c cont-constr))))

        (odo:<->
         ;;(break "printing non termporal ~A" count)

         (format stream "constraint ~A;~%"
                 (print-non-temporal-constraint c)))
        (odo:equal
         (format stream "constraint ~A;~%"
                 (print-non-temporal-constraint c)))
        (otherwise
         (when c
           ;;(break "hit linear ineq")
           (format stream "constraint ~A;% linear-ineq~%"
                   (print-linear-ineq c)))
         ))))
    ;;(break "constraints processed")
    (dolist (ev1 events)
      (dolist (ev2 events)
        (unless (eql ev1 ev2)
          (format stream "var -~D..~D: ~A;~%" *max-num* *max-num* (get-dc-name ev1 ev2)))))
    (print-negative-cycle-constraints stream events)
    (print-constraint-bound-requirements stream constr )
    (print-shortest-path-constraints stream  events)))
    ;;(dolist (c cont-constr)
    ;;  (process-contingent-constraint stream c cont-constr events  :condition (odo:condition c)))))

(defun process-contingent-constraint (stream constraint contingent-constraints
                                      events &key condition)
  (let ((w-vars (make-hash-table :test #'equal))
        (b-vars (make-hash-table :test #'equal))
        (x-vars (make-hash-table :test #'equal))
        (start (odo:start-event constraint))
        (end (odo:end-event constraint)))
    (dolist (ev events)
      (unless (or (eql ev start) (eql ev end))
      (setf (gethash ev w-vars) (format nil "w_~A" (get-dc-name-3 start ev end)))
      (format stream "var 0 .. ~D: ~A;~%" *max-num* (gethash ev w-vars))
      (setf (gethash ev b-vars) (format nil "b_~A" (get-dc-name-3 start ev end)))
      (format stream "var 0 .. ~D: ~A;~%" *max-num* (gethash ev b-vars))
      (setf (gethash ev x-vars) (format nil "x_~A" (get-dc-name-3 start ev end)))
      (format stream "var 0 .. ~D: ~A;~%" *max-num* (gethash ev x-vars))))

    ;;precede constraints
    (dolist (ev events)
      (unless (or (eql ev start) (eql ev end))
      ;; ukj + bijk * max_num >= 0
      (print-conditional-constraint stream (format nil "~A + (~A * ~D) >=0"
                                            (get-dc-name end ev)
                                            (gethash ev b-vars)
                                            *max-num*)
                                    condition)

      ;;uij - (1-bijk) * max_num <= -uki +ukj
      (print-conditional-constraint stream (format nil "~A + (1-~A ) * ~D <= -~A + ~A"
                                            (get-dc-name start ev)
                                            (gethash ev b-vars)
                                            *max-num*
                                            (get-dc-name end start)
                                            (get-dc-name end ev))
                                    condition)

      ;;-uji - (1-bijk) * max_num >= uik - ujk
      (print-conditional-constraint stream (format nil "-~A + (1-~A ) * ~D <= ~A - ~A"
                                            (get-dc-name ev start)
                                            (gethash ev b-vars)
                                            *max-num*
                                            (get-dc-name start end)
                                            (get-dc-name ev end))
                                    condition)
      ))

    ;; wait constraints
    (dolist (ev events)
      (let ((uij (get-dc-name start ev))
            (uji (get-dc-name ev start))
            (uik (get-dc-name start end))
            (uki (get-dc-name end start))
            (ujk (get-dc-name ev end))
            (wijk (gethash ev w-vars))
            (xijk (gethash ev x-vars)))
        (unless (or (eql ev start) (eql ev end))

        ;; uik - ujk <= wijk
        (print-conditional-constraint stream (format nil "~A - ~A <= ~A"
                                              uik ujk wijk)
                                      condition)

        ;;wijk <= uij
        (print-conditional-constraint stream (format nil "~A <= ~A" wijk uij) condition)

        ;;if x=0, uji <= uki and -uki <= wijk
        (print-conditional-constraint stream (format nil "~A - ~A * ~D <= ~A" uji xijk *max-num* uki)
                                      condition)
        (print-conditional-constraint stream (format nil "~A + ~A * ~D >= -~A" wijk xijk *max-num* uki)
                                      condition)
        ;;if x=1, -uji >= wijk and -uki > wijk
        (print-conditional-constraint stream (format nil "-~A + (1-~A) * ~D >= ~A" uji xijk *max-num* wijk)
                                      condition)
        (print-conditional-constraint stream (format nil "~A - (1-~A) * ~D <= -~A" wijk xijk *max-num* uki)
                                      condition)
        (dolist (c contingent-constraints)
          (when (and (eql (odo:start-event c) start)
                     (eql (odo:end-event c) ev))
            ;; if (start, ev) is contingent -uji >= wijk
            (if (odo:condition c)

                (format stream "constraint if (~A /\\ ~A) then -~A >= ~A endif;~%"
                        (if (odo:variable-p condition) (odo:name condition) condition)
                        (if (odo:variable-p (odo:condition c)) (odo:name (odo:condition c)) (odo:condition c))

                        uji wijk)
                (print-conditional-constraint stream (format nil "-~A >= ~A" uji wijk) condition)))))))

    ;; wait regression
    (dolist (ev1 events)
      (dolist (ev2 events)
        (unless (or
                 (eql ev1 start)
                 (eql ev2 start)
                 (eql ev1 end)
                 (eql ev2 end))
          (print-conditional-constraint stream (format nil "~A - ~A <= ~A"
                                                (gethash ev1 w-vars)
                                                (get-dc-name ev2 end)
                                                (gethash ev2 w-vars))
                                        condition))))

    ;; wait regression for contingent constraints
    (dolist (c contingent-constraints)
      (unless (or
               (eql c constraint)
               (eql (odo:start-event c) start))
        (let ((wijk (gethash (odo:end-event c) w-vars))
              (xijk (gethash (odo:end-event c) x-vars))
              (wimk (gethash (odo:start-event c) w-vars))
              (c-cond (odo:condition c))
              (ujm (get-dc-name (odo:end-event c) (odo:start-event c))))
          (if c-cond

                (format stream "constraint if (~A /\\ ~A) then ~A + ~A - ~A * ~D <= ~A endif;~%"
                        (if (odo:variable-p c-cond) (odo:name c-cond) c-cond)
                        (if (odo:variable-p condition) (odo:name condition) condition)
                        wijk ujm xijk *max-num* wimk)
                (print-conditional-constraint stream (format nil "~A + ~A - ~A * ~D <= ~A" wijk ujm xijk *max-num* wimk) condition)))))
    ))









;; Using Jing 2015 MIP formulation for STNU DC-checking


(defun write-variable-to-mzn (odo-var stream)
  (format stream "~A = " (odo:name odo-var))
  (print-domain-to-mzn-stream (odo:domain-type odo-var) odo-var stream)
  (format stream ";~%"))
