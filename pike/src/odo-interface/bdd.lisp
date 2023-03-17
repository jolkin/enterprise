(in-package #:pike)

;; Odo to Pike
(defun odo-bdd-node->pike-bdd-node (pike-bdd-node)
  "Converts an Odo BDD Node into a Pike BDD Node."
  (error "Odo BDD Node to Pike BDD Node has not yet been implemented!"))

(defun odo-bdd->pike-bdd (odo-bdd)
  "Converts an Odo BDD into a Pike BDD."
  (error "Odo BDD to Pike BDD has not yet been implemented!"))

  ;; Need to convert all of these things, but this conversion is not yet necessary
  ;; Save as a TODO for when I'm cleaning up all these implementations)



;; Pike to Odo
(defun pike-bdd-node->odo-bdd-node (pike-bn)
  "Converts a Pike BDD Node to an equivalent `ODO-BDD-NODE`."
  (with-slots (id variable child-low child-high) pike-bn
    (let (n odo-child-low odo-child-high expression)

      ;; Checks to see if the BDD Node is terminal
      (if (bdd-node-terminal? pike-bn)
          ;; If terminal, set child-low and child-high to nil; set variable to the bdd-node-variable (1 or 0)
          (progn
            (setf odo-child-low nil)
            (setf odo-child-high nil)
            (setf expression (bdd-node-variable pike-bn)))
          ;; Otherwise, set child-low and child-high to recursively get children
          ;; Variable is, in this case, (odo-equal variable value) as defined by the Pike assignment-variable API
          (progn
            (setf odo-child-low (pike-bdd-node->odo-bdd-node child-low))
            (setf odo-child-high (pike-bdd-node->odo-bdd-node child-high))
            (setf expression (assignment->odo-constraint (bdd-node-variable pike-bn) :neg nil))))

      ;; Make a BDD node with the correct
      (setf n (odo:make-bdd
               :name id
               :expression expression
               :child-low odo-child-low
               :child-high odo-child-high)))))


(defun assignment->odo-constraint (dva &key neg)
  "Turns a Pike `DECISION-VARIABLE-ASSIGNMENT` into an Odo Equality
constraint.  If `DVA` is not a decision-variable-assignment, return
DVA. If `NEG` is `T`, negate the Odo Constraint. "
  (if (typep dva 'pike::decision-variable-assignment)
      (if neg
          (odo:make-constraint (odo:not (odo:equal (pike-var->odo-var (assignment-variable dva))
                                                           (assignment-value dva)))
                               :name (format nil "!~A" dva))
          (odo:make-constraint (odo:equal (pike-var->odo-var (assignment-variable dva))
                                              (assignment-value dva))
                               :name (format nil "~A" dva)))
      dva))

(defun literal->odo-constraint (literal)
  "Turns a literal (list `DECISION-VARIABLE-ASSIGNMENT` `T/NIL`)) into
an Odo constraint."
  (assignment->odo-constraint (car literal) :neg (cdr literal)))

;; (defun pike-bdd->odo-bdd (pike-bdd)
;;   "Converts a Pike BDD Manager into an Odo BDD Manager."
;;   (with-slots (pike::num-nodes pike::variable->index
;;                pike::index->variable pike::unique-table
;;                pike::literal->weight pike::computed-table-alpha pike::computed-table-and
;;                pike::computed-table-or pike::computed-table-not)
;;                pike-bdd
;;     (let (odo-num-nodes
;;           (odo-variable->index (make-hash-table :test #'odo:odo-equal-p :rehash-size 2.0))
;;           (odo-index->variable (make-array (length pike::index->variable) :adjustable nil))
;;           (odo-unique-table (make-hash-table :test #'odo:odo-equal-p :rehash-size 2.0))
;;           (odo-literal->weight (make-hash-table :test #'odo:odo-equal-p :rehash-size 2.0))
;;           (odo-computed-table-alpha (make-hash-table :test #'eql :rehash-size 2.0))
;;           (odo-computed-table-and (make-hash-table :test #'odo:odo-equal-p))
;;           (odo-computed-table-or (make-hash-table :test #'odo:odo-equal-p))
;;           (odo-computed-table-not (make-hash-table :test #'odo:odo-equal-p))
;;           odo-bdd)
;;       (setf odo-num-nodes pike::num-nodes)

;;       ;; Convert variable->index
;;       (loop for k being the hash-key
;;               using (hash-value v) of pike::variable->index
;;             do (if (typep k 'pike::decision-variable-assignment)
;;                    (setf (gethash (assignment->odo-constraint k :neg nil)
;;                                   odo-variable->index) v)
;;                    (setf (gethash k odo-variable->index) v)))

;;       ;; Convert index->variable
;;       (loop for i from 0 and  x across pike::index->variable
;;             do (if (typep x 'pike::decision-variable-assignment)
;;                    (setf (aref odo-index->variable i) (assignment->odo-constraint x :neg nil))
;;                    (setf (aref odo-index->variable i) x)))

;;       ;; Convert unique-table
;;       (loop for k being the hash-key
;;               using (hash-value v) of pike::unique-table
;;             do (if (typep (car k) 'pike::decision-variable-assignment)
;;                    (setf (gethash (literal->odo-constraint k)
;;                                   odo-unique-table)
;;                          (pike-bdd-node->odo-bdd-node v))
;;                    (setf (gethash k odo-unique-table) (pike-bdd-node->odo-bdd-node v))))

;;       ;; Convert literal->weight
;;       (loop for k being the hash-key
;;               using (hash-value v) of pike::literal->weight
;;             do (setf (gethash (literal->odo-constraint k)
;;                               odo-literal->weight)
;;                      v))

;;       (format t "~a~%" (hash-table-keys odo-literal->weight))

;;       ;; Convert computed-table-alpha
;;       ;; TODO: not sure what this is being filled with
;;       ;; (or if it's even necessary to have in the Odo implementation)
;;       (loop for k being the hash-key
;;               using (hash-value v) of pike::computed-table-alpha
;;             do (setf (gethash k odo-computed-table-alpha)
;;                      (pike-bdd-node->odo-bdd-node v)))

;;       ;; Convert the computed-tables (and, or, not)
;;       (loop for k being the hash-key
;;               using (hash-value v) of pike::computed-table-and
;;             do (setf (gethash k odo-computed-table-and)
;;                      (pike-bdd-node->odo-bdd-node v)))

;;       (loop for k being the hash-key
;;               using (hash-value v) of pike::computed-table-or
;;             do (setf (gethash k odo-computed-table-or)
;;                      (pike-bdd-node->odo-bdd-node v)))

;;       (loop for k being the hash-key
;;               using (hash-value v) of pike::computed-table-not
;;             do (setf (gethash k odo-computed-table-not)
;;                      (pike-bdd-node->odo-bdd-node v)))

;;       (setf odo-bdd (odo:make-odo-bdd-manager
;;                      :num-nodes odo-num-nodes
;;                      :variable->index odo-variable->index
;;                      :index->variable odo-index->variable
;;                      :unique-table odo-unique-table
;;                      :literal->weight odo-literal->weight
;;                      :computed-table-alpha odo-computed-table-alpha
;;                      :computed-table-and odo-computed-table-and
;;                      :computed-table-or odo-computed-table-or
;;                      :computed-table-not odo-computed-table-not)))))
