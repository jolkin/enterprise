(in-package :temporal-controllability)

;;; ----------------------------------------------------------------------
;;; Class
;;; ----------------------------------------------------------------------

(defclass stnu-wrapper ()

  ((ordinary-nodes        
    :initform (make-hash-table :test 'eq)
    :accessor stnu-ordinary-nodes
    :documentation "nodes involved in the ordinary edges, plus the source nodes of lc-edges, plus the target nodes of uc-edges")

   (contingent-nodes
    :initform (make-hash-table :test 'eq) 
    :accessor stnu-contingent-nodes
    :documentation "target nodes of lc-edges, plus the source nodes of the uc-edges")

   (eo
    :initform nil
    :accessor stnu-eo
    :documentation "ordinary edges")

   (el
    :initform nil
    :accessor stnu-el
    :documentation "LC (lower contingent) edges")

   (eu
    :initform nil
    :accessor stnu-eu
    :documentation "UC (upper contingent) edges")

   (incoming-edges         
    :initform (make-hash-table :test 'eq) 
    :accessor stnu-incoming-edges
    :documentation "node → edge-type → edges")

   (outgoing-edges         
    :initform (make-hash-table :test 'eq) 
    :accessor stnu-outgoing-edges
    :documentation "node → edge-type → edges")

   (contingent-link-bounds 
    :initform (make-hash-table :test 'eq) 
    :accessor stnu-contingent-link-bounds
    :documentation "activation → contingent → link bounds")

   (positive-map
    :initform (make-hash-table :test 'eq)
    :accessor stnu-positive-map
    :documentation "edge → (constraint, bound, sign)")) ;; Used for conflict extraction
  
  (:documentation "A wrapper around a temporal-network, representing the network's distance graph and a mapping of d-graph edge to the corresponding temporal constraint"))

;;; ----------------------------------------------------------------------
;;; Public
;;; ----------------------------------------------------------------------

(defun make-stnu-wrapper (network)
  "Make a STNU wrapper from a given temporal-network. Return stnu-wrapper."
  (let ((stnu (make-instance 'stnu-wrapper)))
    (when network
      (do-constraints (constraint network)
        (stnu-add-edges-from-constraint stnu constraint)))
    stnu))

(defun stnu-add-edges-from-constraint (stnu constraint)
  "
  Add edges for temporal-constraint to STNU. Return STNU with updated positive-map.

  Contingent constraint (A,B,lb,ub) adds two edges in distance graph: A to B lb, B to A -ub
  Requirment constraint (A,B,lb,ub) adds two edges in distance graph: A to B ub B to A -lb
  "
  (let* ((ctype (type-of constraint))
         (source (from-event constraint))
         (target (to-event constraint))
         (source-id (id source))
         (target-id (id target))
         (x (lower-bound constraint))
         (y (upper-bound constraint))
         (pos-map (stnu-positive-map stnu)))
    (cond
      ((eq ctype 'simple-contingent-temporal-constraint)
       (let ((lc-edge (stnu--add-edge stnu source-id target-id x :lc))
             (uc-edge (stnu--add-edge stnu target-id source-id (- y) :uc)))
         (setf (gethash lc-edge pos-map) `((,constraint :LB :+)))
         (setf (gethash uc-edge pos-map) `((,constraint :UB :-)))))
      ((eq ctype 'simple-temporal-constraint)
       (let ((ub-edge (stnu--add-edge stnu source-id target-id y :ordinary))
             (lb-edge (stnu--add-edge stnu target-id source-id (- x) :ordinary)))
         (setf (gethash ub-edge pos-map) `((,constraint :UB :+)))
         (setf (gethash lb-edge pos-map) `((,constraint :LB :-)))))
      (t
       (error "Unsupported constraint type ~S" ctype)))))

;;; Node queries

(defun get-all-nodes (stnu &key except-node)
  "Return all nodes in STNU, optionally excluding EXCEPT-NODE."
  (let ((nodes (union (hash-table-keys (stnu-ordinary-nodes stnu))
                      (hash-table-keys (stnu-contingent-nodes stnu))
                      :test #'eq)))
    (if except-node
        (remove except-node nodes :test #'eq)
        nodes)))

(defun get-ordinary-nodes (stnu)
  "Return list of ordinary nodes in STNU."
  (hash-table-keys (stnu-ordinary-nodes stnu)))

(defun get-contingent-nodes (stnu)
  "Return list of contingent nodes in STNU."
  (hash-table-keys (stnu-contingent-nodes stnu)))

(defun is-contingent-node (stnu node)
  "Return NODE if contingent, else NIL."
  (gethash node (stnu-contingent-nodes stnu)))

(defun is-ordinary-node (stnu node)
  "Return NODE if ordinary, else NIL."
  (gethash node (stnu-ordinary-nodes stnu)))

;;; Edge queries

(defun get-all-edges (stnu)
  "Return all edges in STNU."
  (append (stnu-eo stnu) (stnu-el stnu) (stnu-eu stnu)))

(defun get-ordinary-edges (stnu &optional target)
  "Return all ordinary edges, or those ending at TARGET if given."
  (if target
      (remove-if-not (lambda (e) (eq (edge-target e) target)) (stnu-eo stnu))
      (stnu-eo stnu)))

(defun get-lc-edges (stnu)
  "Return all LC edges in STNU."
  (stnu-el stnu))

(defun get-uc-edges (stnu)
  "Return all UC edges in STNU."
  (stnu-eu stnu))

(defun get-lo-edges (stnu)
  "Return all ordinary and LC edges."
  (append (stnu-eo stnu) (stnu-el stnu)))

(defun get-ou-edges (stnu)
  "Return all ordinary and UC edges."
  (append (stnu-eo stnu) (stnu-eu stnu)))

(defun get-edges-starting-at (stnu node &optional (edge-types +edge-types+))
  (let ((table (gethash node (stnu-outgoing-edges stnu))))
    (apply #'append (mapcar (lambda (et) (or (gethash et table) nil)) edge-types))))

(defun get-edges-ending-at (stnu node &optional (edge-types +edge-types+))
  (let ((table (gethash node (stnu-incoming-edges stnu))))
    (apply #'append (mapcar (lambda (et) (or (gethash et table) nil)) edge-types))))

(defun get-edge (stnu source target etype)
  "Return edge of ETYPE from SOURCE to TARGET, or NIL."
  (let ((edges (gethash etype (gethash source (stnu-outgoing-edges stnu)))))
    (find target edges :key #'edge-target :test #'eq)))

(defun update-edge-weight (stnu edge new-weight)
  "Update EDGE weight to NEW-WEIGHT. Returns EDGE."
  (setf (edge-weight edge) new-weight) edge)

(defun get-num-contingent-edges (stnu)
  "Return the number of contingent edges in STNU."
  (+ (length (stnu-el stnu)) (length (stnu-eu stnu))))

(defun get-contingent-link-bounds (stnu a c)
  "Return bounds for contingent link A→C. Error if not found."
  (let* ((sub (gethash a (stnu-contingent-link-bounds stnu)))
         (bounds (and sub (gethash c sub))))
    (unless (and bounds (link-bounds-x bounds) (link-bounds-y bounds))
      (error "Contingent link not found for ~A -> ~A" a c))
    (setf (link-bounds-x bounds) (abs (link-bounds-x bounds))
          (link-bounds-y bounds) (abs (link-bounds-y bounds)))
    bounds))

(defun uc-edge-from-atp (stnu activation-node)
  "Return the UC-edge incoming to activation node ACT-NODE."
  (let ((incoming-uc (gethash :uc (gethash activation-node (stnu-incoming-edges stnu)))))
    (find-if (lambda (e) (typep e 'edge)) incoming-uc)))

(defun ord-edge-wt (stnu source-id target-id)
  "Return weight of ordinary edge source-id→target-id, or +INF+ if none."
  (let ((outgoing-ordinary (gethash :ordinary (gethash source-id (stnu-outgoing-edges stnu)))))
    (or (loop for e in outgoing-ordinary
              when (eq (edge-target e) target-id)
              do (return (edge-weight e)))
        +inf+)))

;;; ----------------------------------------------------------------------
;;; Internal functions
;;; ----------------------------------------------------------------------

(defun stnu--add-edge (stnu source-id target-id weight etype)
  "Internal: add EDGE of ETYPE to STNU. Returns the new edge."
  (let ((edge (make-edge source-id target-id weight etype)))
    (ecase etype
      (:ordinary
       (push edge (stnu-eo stnu))
       (setf (gethash source-id (stnu-ordinary-nodes stnu)) t
             (gethash target-id (stnu-ordinary-nodes stnu)) t))
      (:lc
       (push edge (stnu-el stnu))
       (setf (gethash source-id (stnu-ordinary-nodes stnu)) t
             (gethash target-id (stnu-contingent-nodes stnu)) t)
       (let* ((a source-id) (c target-id)
              (tbl (stnu--ensure-maphash (stnu-contingent-link-bounds stnu) a)))
         (unless (gethash c tbl)
           (setf (gethash c tbl) (make-link-bounds)))
         (setf (link-bounds-x (gethash c tbl)) (abs weight))))
      (:uc
       (push edge (stnu-eu stnu))
       (setf (gethash source-id (stnu-contingent-nodes stnu)) t
             (gethash target-id (stnu-ordinary-nodes stnu)) t)
       (let* ((a target-id) (c source-id)
              (tbl (stnu--ensure-maphash (stnu-contingent-link-bounds stnu) a)))
         (unless (gethash c tbl)
           (setf (gethash c tbl) (make-link-bounds)))
         (setf (link-bounds-y (gethash c tbl)) (abs weight)))))
    ;; bookkeeping
    (let* ((incoming (stnu--ensure-maphash (stnu-incoming-edges stnu) target-id))
           (outgoing (stnu--ensure-maphash (stnu-outgoing-edges stnu) source-id)))
      (push edge (gethash etype incoming))
      (push edge (gethash etype outgoing)))
    edge))

(defun hash-table-keys (ht)
  "Return list of keys in HASH."
  (let (keys) (maphash (lambda (k v) (push k keys)) ht) keys))

(defun stnu--ensure-maphash (tbl key)
  "Internal: ensure two-level hash TABLE[KEY]. Returns inner hash."
  (or (gethash key tbl)
      (setf (gethash key tbl) (make-hash-table :test 'eq))))