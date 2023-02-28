(uiop:define-package #:opsat-v3/ordering/cdito/all
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/ordering/cdito/utils
          #:opsat-v3/ordering/cdito/next-move
          #:opsat-v3/ordering/cdito/theory
          #:anaphora)
  (:export :make-ordering-problem
           :make-theory
           :next-order
           :move
           :add-clause
           :clause-of-order
           :negate-clause
           :negate-clausesh
           :op-order
           :op-i
           :op-j
           :op-clauses
           :op-theories))

(in-package #:opsat-v3/ordering/cdito/all)

(setup-logger)

(defsection @opsat-v3-dev/ordering/cdito/all (:title "cdito"
                                              :export-children t)
  (@opsat-v3-dev/ordering/cdito/next-move section)
  (@opsat-v3-dev/ordering/cdito/order-move section)
  (@opsat-v3-dev/ordering/cdito/theory section)
  (@opsat-v3-dev/ordering/cdito/utils section)

  (ordering-problem class)
  (make-ordering-problem function)
  (next-order function)
  (number-order function)
  (symbol-order function)
  (number-clause function)
  (number-clauses function)
  (symbol-clause function)
  (symbol-clauses function)
  (add-clause function)
  (clause-of-order function)
  (negate-clause function)
  (negate-clauses function)
  (clause-consistent? function)
  (fast-clause-consistent? function))

(defclass ordering-problem ()
  ((order
    :initarg :order
    :accessor op-order)
   (i
    :initarg :i
    :accessor op-i)
   (j
    :initarg :j
    :accessor op-j)
   (clauses
    :initarg :clauses
    :accessor op-clauses)
   (theories
    :initarg :theories
    :accessor op-theories)
   (symbol-number
    :initarg :symbol-number
    :accessor op-symbol-number)
   (number-symbol
    :initarg :number-symbol
    :accessor op-number-symbol)))

(defun make-ordering-problem (&key symbols clauses theories
                                (order (make-array (length symbols)
                                                   :initial-contents
                                                   (loop :for i :to (1- (length symbols))
                                                      :collect i)))
                                (i 0) (j 0))
  (let* ((symbol-number (make-hash-table :test #'equal))
         (number-symbol (make-hash-table :test #'equal)))
    (loop
       :for symbol :in symbols
       :for number := 0 :then (1+ number)
       :do
       (setf (gethash symbol symbol-number) number)
       (setf (gethash number number-symbol) symbol))
    (make-instance 'ordering-problem
                 :order order
                 :i i :j j
                 :clauses (number-clauses clauses symbol-number)
                 :theories theories
                 :symbol-number symbol-number
                 :number-symbol number-symbol)))

(defun next-order (ordering-problem)
  (with-slots (order i j clauses theories number-symbol) ordering-problem
    (let ((nminus1 (1- (length order)))
          i+ j+)
      (loop
         :for k := 1 :then (1+ k)
         ;; :while (< k 10)
         ;; :do
         ;; (format t "~%------~%")
         ;; (format t "#~A Order:[~A] i:[~A] j:[~A] ~%" k order i j)
         :never (= i nminus1)
         :do
         (let (clause-conflicts
               clause-consistent?
               theory-conflicts
               theory-consistent?)
           (when (and (progn (multiple-value-setq (clause-consistent? clause-conflicts)
                               (clause-consistent? order clauses))
                             clause-consistent?)
                      (progn (multiple-value-setq (theory-consistent? theory-conflicts)
                               (theory-consistent? order theories))
                             theory-consistent?))
             ;; (format t " --- Solution Found ---- ~%")
             ;; (format t "Order Solution - ~A ~%" order)
             ;; (format t "Symbol Order Solution - ~A ~%" (symbol-order order number-symbol))
             (return-from next-order (symbol-order order number-symbol)))
           ;; (format t "Clause Consistent? = [~A], Conflicts: [~A] ~%" clause-consistent? clause-conflicts)
           ;; (format t "Theory Consistent? = [~A], Conflicts: [~A] ~%" theory-consistent? theory-conflicts)
           (append clauses (negate-clauses theory-conflicts))
           (multiple-value-setq (i+ j+) (next-move order (append clause-conflicts theory-conflicts) i j))
           ;; (format t "Returned NextMove: [(~A->~A)] ~%" i+ j+)
           (if (< i+ nminus1)
               (progn
                 (move i+ j+ order)
                 ;; (format t "Apply [(~A->~A)] --> [~A]  ~%" i+ j+ order)
                 (multiple-value-setq (i j) (values 0 0)))
               (let* ((l (level order))
                      (idx-l (position l order)))
                 (move idx-l (1- l) order)
                 ;; (format t "Backtrack --> [~A] ~%" order)
                 (multiple-value-setq (i j) (values l idx-l))))))
      ;; (format t " --- Failure --- ~%")
      nil)))

(defun number-order (order symbol-number)
  (let* ((n (length order))
         (number-order (make-array n)))
    (loop :for symbol :across order
       :for index := 0 :then (1+ index)
       :do (setf (aref number-order index) (gethash symbol symbol-number)))
    number-order))

(defun symbol-order (order number-symbol)
  (let* ((n (length order))
         (symbol-order (make-array n)))
    (loop :for number :across order
       :for index := 0 :then (1+ index)
       :do (setf (aref symbol-order index) (gethash number number-symbol)))
    symbol-order))

(defun number-clause (clause symbol-number)
  (loop :for q :in clause
     :for a := (car q)
     :for b := (cdr q)
     :collect (cons (gethash a symbol-number) (gethash b symbol-number)) :into number-clause
     :finally (return number-clause)))

(defun number-clauses (clauses symbol-number)
  (loop :with number-clauses
     :for clause :in clauses
     :do (push (number-clause clause symbol-number) number-clauses)
     :finally (return number-clauses)))

(defun symbol-clause (clause number-symbol)
  (loop :for q :in clause
     :for a := (car q)
     :for b := (cdr q)
     :collect (cons (gethash a number-symbol) (gethash b number-symbol)) :into symbol-clause
     :finally (return symbol-clause)))

(defun symbol-clauses (clauses number-symbol)
  (loop :with symbol-clauses
     :for clause :in clauses
     :do (push (symbol-clause clause number-symbol) symbol-clauses)
     :finally (return symbol-clauses)))

(defun add-clause (ordering-problem clause)
  (let ((symbol-number (op-symbol-number ordering-problem)))
    (push (number-clause clause symbol-number) (op-clauses ordering-problem))))

(defun clause-of-order (order)
  (loop
     :with n := (length order)
     :for i :upto (- n 2)
     :for a := (aref order i)
     :for b := (aref order (1+ i))
     :collect (cons a b) :into clause
     :finally (return clause)))

(defun negate-clause (clause)
  (loop :for q :in clause
     :collect (cons (cdr q) (car q)) :into negation
     :finally (return negation)))

(defun negate-clauses (clauses)
  (loop :with negations
     :for clause :in clauses
     :do (push (negate-clause clause) negations)
     :finally (return negations)))

(defun clause-consistent? (order clauses)
  (loop
     :with conflicts
     :for clause :in clauses
     :unless (loop :for q :in clause
                :thereis (< (position (car q) order)
                            (position (cdr q) order)))
     :do
     ;; (format t "Find a Conflict [~A] from Ordering Clause: [~A] ~%" (negate-clause clause) clause)
     (push (negate-clause clause) conflicts)
     :finally (return (values (null conflicts) conflicts))))

(defun fast-clause-consistent? (order clauses)
  (loop :for clause :in clauses
     :unless (loop :for q :in clause
                :thereis (< (position (car q) order)
                            (position (cdr q) order)))
     :do (return (values nil (negate-clause clause)))
     :finally (return (values t nil))))
