(uiop:define-package #:opsat-v3/ordering/time-theory/apsp
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:itc-v2
          #:mtk-utils-infinity
          #:abstract-data-types)
  (:export :make-apsp-full-keyed
   :johnsons
           :get-cost-keyed))

(in-package #:opsat-v3/ordering/time-theory/apsp)

(setup-logger)

(defsection @opsat-v3-dev/ordering/time-theory/apsp (:title "All Pairs Shortet Paths"
                                                    :export-children t))

;; keyed
(defclass keyed ()
  ((index-to-key
    :type array
    :initarg :index-to-key
    :accessor keyed-index-to-key
    :documentation "An array in which each element of the array is a pointer to a corresponding vertex object. The ordering of vertices in the array is the same as the ordering in the APSP solution matrix.")
   (key-to-index
    :type hashmap
    :initarg :key-to-index
    :accessor keyed-key-to-index
    :documentation "A map from the key of a vertex to its index in the array.")))

(defmethod initialize-instance :after ((n keyed)
                                       ;; &rest rest ;; BCW Unused.
                                       &key (max-num-vertices 0))
  (with-slots (index-to-key key-to-index) n
    (setf index-to-key (make-array max-num-vertices))
    (setf key-to-index (make-hashmap :size max-num-vertices))))

;; (declaim (inline set-vertex))
(defmethod set-vertex ((n keyed) (index integer) key-for-index &optional (key-given-index key-for-index))
  (with-slots (index-to-key key-to-index) n
    (setf (aref index-to-key index) key-given-index)
    (map-add! key-to-index key-for-index index)))

;; (declaim (inline get-vertex-index))
(defmethod get-vertex-index ((n keyed) (key-for-index t))
  (map-get (keyed-key-to-index n) key-for-index))

;; (declaim (inline get-vertex-key))
(defmethod get-vertex-key ((n keyed) (index integer))
  (aref (keyed-index-to-key n) index))


;; apsp
(defclass apsp ()
  ())


;; apsp full
(defclass apsp-full (apsp)
  ((num-vertices
    :type integer
    :reader apsp-num-vertices
    :initarg :num-vertices
    :documentation "The number of vertices in this apsp graph.")
   (cost-matrix
    :reader apsp-cost-matrix
    :initarg :cost-matrix
    :documentation "Cost Matrix is a n-by-n matrix of weights. The weight between source and destination is given by the index (source index, destination index).")
   (shortcut-matrix
    :reader apsp-shortcut-matrix
    :initarg :shortcut-matrix
    :documentation "Shortcut Matrix is a n-by-n matrix of indices. The index of the next intermediate vertex to visit to travel from source to destination vertex is given by the index (source index, destination index).")))

(defmethod initialize-instance :after ((apsp apsp-full) &key (num-vertices 0) (element-type 'number) (initial-contents nil) (initial-element +inf+))
  (with-slots ((numv num-vertices) cost-matrix shortcut-matrix) apsp
    (let* ((dim (list num-vertices num-vertices))
           (cost-matrix-args (list dim)))
      ;; build the argument list to cost-matrix
      (when element-type
        (nconc cost-matrix-args `(:element-type ,element-type)))
      (if initial-contents
          (nconc cost-matrix-args `(:initial-contents ,initial-contents))
          (nconc cost-matrix-args `(:initial-element ,initial-element)))
      ;; initialize apsp
      (setf numv num-vertices)
      (setf cost-matrix (apply #'make-array cost-matrix-args))
      ;; lazy initialization - we reinitialize the shortcut
      ;; matrix when the algorithm is run. This helps maintain
      ;; the invariant if the cost matrix is modified and the
      ;; algorithm is re-run.
      (setf shortcut-matrix nil))))

(defun make-apsp-full (num-vertices &rest rest &key (element-type 'number) (initial-contents nil) (initial-element +inf+))
  (declare (ignore element-type initial-contents initial-element))
  "Returns a APSP-FULL object, capable of storing the
  cost/weights of a directional graph with NUM-VERTICES."
  (apply #'make-instance 'apsp-full :num-vertices num-vertices rest))

(defmethod set-cost ((apsp apsp-full) (src integer) (des integer) (cost number) &key &allow-other-keys)
  (with-slots (cost-matrix) apsp
    (setf (aref cost-matrix src des) cost)))

(defmethod get-cost ((apsp apsp-full) (src integer) (des integer) &key &allow-other-keys)
  (with-slots (cost-matrix) apsp
    (aref cost-matrix src des)))

(defmethod get-cost-from-path ((apsp apsp-full) (path list) &key &allow-other-keys)
  "Returns the cost of the path"
  (with-slots ((c cost-matrix)) apsp
    (if (null (rest path))
        0
        (+ (aref c (first path) (second path))
           (get-cost-from-path apsp (rest path))))))

(defmethod get-path ((apsp apsp-full) (src integer) (des integer) &key &allow-other-keys)
  "Returns the path from src to des"
  (with-slots ((c cost-matrix) (s shortcut-matrix)) apsp
    (let ((shortcut (aref s src des)))
      (if (or (minusp shortcut) (= src shortcut))
          (list src des)
          (append (get-path apsp src shortcut) (rest (get-path apsp shortcut des)))))))

(defmethod set-shortcut ((apsp apsp-full) (src integer) (des integer) (shortcut integer) &key &allow-other-keys)
  (with-slots (shortcut-matrix) apsp
    (setf (aref shortcut-matrix src des) shortcut)))

(defmethod get-shortcut ((apsp apsp-full) (src integer) (des integer) &key &allow-other-keys)
  (with-slots (shortcut-matrix) apsp
    (aref shortcut-matrix src des)))

(defmethod negative-cycle? ((apsp apsp-full))
  "Checks if the graph on which the APSP solution is based contains a negative cycle.
   Returns t if there is a negative cycle. Returns nil otherwise.
   APSP must have already been run through an apsp algorithm, before calling this method.
   If the APSP object does not have a shortcut matrix, this function will throw a SIMPLE-ERROR."
  (with-slots (num-vertices cost-matrix shortcut-matrix) apsp
    ;; check for a shortcut matrix
    (unless shortcut-matrix
      (error "The negative-cycle? function can only be used on APSP problems that have a computed shortcut matrix."))
    ;; check for negative values on the diagonal
    (dotimes (i num-vertices)
      (if (< (get-cost apsp i i) 0) (return-from negative-cycle? t)))
    nil))


;; apsp full keyed
(defclass apsp-full-keyed (apsp-full apsp-keyed)
  ())

(defun make-apsp-full-keyed (num-vertices &rest rest &key &allow-other-keys)
  "Returns a APSP-FULL object, capable of storing the
  cost/weights of a directional graph with NUM-VERTICES."
  (apply #'make-instance 'apsp-full-keyed :num-vertices num-vertices :max-num-vertices num-vertices rest))

;; johnsons-graph

(defclass johnsons-graph ()
  ((weight-matrix
    :initarg :weight-matrix
    :reader jg-weight-matrix
    :documentation "An arraylist of arraylists. The first arraylist is indexed by the start vertex. The index into the second array list is meaning less. Each element in the matrix is a list of (<end-vertex-index> <weight>)."))
  (:documentation "The key data structure in this class is the weight matrix. This matrix represents a graph by using edge weights (costs), where an infinity value (+inf+) indiciates no edge, and any other value indicates the presence of an edge. The weight of an edge can be indexed by two numbers, the edge's start-vertex index (which corresponds to a row), and the edge's end-vertex index (which corresponds to a column). In order to make Johnson's algorithm efficient, each vertex is identified by an integer, and these integers should be sequential. i.e. A graph containing two verticies should NOT use vertex numbers 0 and 999 (If such indices are used, Johnson's algorithm will represent the solution using a 1000x1000 array). The weight-matrix is intended to make two of Johnson's core operations efficient: 1.) retrieving the weight, given the start and end vertex indices. 2.) getting the end vertex indices and corresponding weights, given a start vertex index."))

(defmethod initialize-instance :after ((jg johnsons-graph) &key (num-vertices 0))
  (with-slots (weight-matrix) jg
    (setf weight-matrix (make-arraylist :initial-capacity num-vertices :initial-element nil))))

(defun make-johnsons-graph (&optional (num-vertices 0))
  ;; create the sparse matrix so initial elements are nil.
  (make-instance 'johnsons-graph :num-vertices num-vertices))

;; (declaim (inline jg-num-vertices))
(defmethod jg-num-vertices ((jg johnsons-graph))
  (coll-size (jg-weight-matrix jg)))

;; (declaim (inline jg-ensure-vertex))
(defgeneric jg-ensure-vertex (jg starti &key edge-capacity)
  (:documentation "Ensures a vertex exists in johnson's graph. Returns the collection of out-edges for this vertex."))

(defmethod jg-ensure-vertex ((jg johnsons-graph) (starti integer) &key (edge-capacity 0))
  "Ensures a vertex exists in johnson's graph. Returns the collection of out-edges for this vertex."
  (jg-ensure-vertex (jg-weight-matrix jg) starti :edge-capacity edge-capacity))

(defmethod jg-ensure-vertex ((weight-matrix arraylist) (starti integer) &key (edge-capacity 0))
  "Ensures a vertex exists in johnson's graph. Returns the collection of out-edges for this vertex."
  ;; check if there is already a collection of the adjacent vertices for this start vertex
  (let ((wrow (coll-get weight-matrix starti)))
    ;; if there is not a collection, create it.
    (unless (typep wrow 'adt:arraylist)
      (setf wrow (make-arraylist :initial-capacity edge-capacity))
      (coll-set! weight-matrix starti wrow :allow-resize t))
    wrow))

;; (declaim (inline jg-add-edge))
(defmethod jg-add-edge ((wrow arraylist) (endi integer) (cost number))
  (coll-add! wrow `(,endi ,cost)))

(defmacro jg-do-vertices ((jg wrow starti) &rest rest)
  `(docoll ((jg-weight-matrix ,jg) ,wrow ,starti)
           (when ,wrow ,@rest)))

(defmacro jg-do-edges ((wrow endi weight) &rest rest)
  (let ((entry-var (gensym "ENTRY-")))
    `(let (,endi ,weight)
       (docoll (,wrow ,entry-var)
               (setf ,endi (first ,entry-var))
               (setf ,weight (second ,entry-var))
               ,@rest))))

;; johnson graph keyed

(defclass johnsons-graph-keyed (johnsons-graph keyed)
  ())

(defun make-johnsons-graph-keyed (max-num-vertices &rest rest &key &allow-other-keys)
  ;; create the sparse matrix so initial elements are nil.
  (apply #'make-instance 'johnsons-graph-keyed :num-vertices max-num-vertices :max-num-vertices max-num-vertices rest))

;; dijkstras

(defmethod dijkstras-apsp ((jg johnsons-graph) &optional (sol (make-apsp-full (jg-num-vertices jg))))
  (with-slots (num-vertices cost-matrix shortcut-matrix) sol
    ;; reset the shortcut matrix
    (setf shortcut-matrix (make-array (list num-vertices num-vertices) :initial-element -1))
    ;; loop over all of the vertices

    (jg-do-vertices (jg wrow starti)
                    ;; initialize dijkstra
                    (let (Q u)
                      ;; add all vertices in the graph
                      (loop for i from 0 to (1- num-vertices) do
                        (unless (= i starti)
                          (push (list i +inf+) Q)))
                      (push (list starti 0) Q)
                      (set-cost sol starti starti 0)
                      ;; (format t "Q: ~A ~%" Q)
                      ;; while Q is not empty:
                      (loop until (= 0 (length Q)) do
                        ;; get u, the vertex with smalled distance in Q.

                        (setf u (first (first Q)))
                        (setf Q (cdr Q))
                        ;; (format t "Check ~A ~A and then Q = ~A  ~%" u (get-cost sol starti u)  Q)
                        ;; break if distance of u equals infinity.
                        (when (= (get-cost sol starti u) +inf+)
                          (return))
                        ;; for each neighbor v of u:
                        (let ((neighbors (jg-ensure-vertex jg u))
                              newd)
                          (jg-do-edges (neighbors v w)
                                       (setf newd (+ (get-cost sol starti u) w))
                                       ;; if d[u] + weight[u,v] < d[v]
                                       (when (< newd (get-cost sol starti v))
                                         ;; decrease-key of v in Q
                                         ;; as a side-effect, the shortcut-matrix is updated by virtue of the heap's key function.
                                         (setf Q (remove-if #'(lambda (ele) (= (first ele) v)) Q))
                                         (push (list v newd) Q)
                                         (sort Q #'< :key #'second)
                                         (set-cost sol starti v newd)
                                         ;; (format t "Next: ~A ~%" Q)
                                         ;; d[v] = d[u] + weight[u,v]
                                         ;; (setf (aref cost-matrix starti v) newd)
                                         ;; previous[v] = u
                                         (set-shortcut sol starti v u)))))))
    sol))


;; (defmethod dijkstras-apsp-wtf ((jg johnsons-graph) &optional (sol (make-apsp-full (jg-num-vertices jg))))
;;   (with-slots (num-vertices cost-matrix shortcut-matrix) sol
;;  ;; reset the shortcut matrix
;;  (setf shortcut-matrix (make-array (list num-vertices num-vertices) :initial-element -1))
;;  ;; loop over all of the vertices

;;  (jg-do-vertices (jg wrow starti)
;;    ;; initialize dijkstra
;;    (let ((Q (make-instance 'cl-heap:fibonacci-heap
;;                            :sort-fun #'<
;;                            :key (lambda (endi &optional new-cost)
;;                                   (if new-cost
;;                                       (set-cost sol starti endi new-cost)
;;                                       (get-cost sol starti endi)
;;                                       ))))
;;          (item-indices-array (make-array num-vertices))
;;          u)
;;      ;; add all vertices in the graph
;;      (loop for i from 0 to (1- num-vertices) do
;;           (multiple-value-bind (dummyi index-key) (cl-heap:add-to-heap Q i)
;;             (declare (ignore dummyi))
;;             (setf (aref item-indices-array i) index-key)))
;;      (cl-heap:decrease-key Q (aref item-indices-array starti) 0)

;;      ;; while Q is not empty:
;;      (loop until (cl-heap:is-empty-heap-p Q) do
;;           ;; get u, the vertex with smalled distance in Q.
;;           (setf u (cl-heap:pop-heap Q))
;;           ;; break if distance of u equals infinity.
;;           (when (= (get-cost sol starti u) +inf+)
;;             (return))
;;           ;; for each neighbor v of u:
;;           (let ((neighbors (jg-ensure-vertex jg u))
;;                 newd)
;;             (jg-do-edges (neighbors v w)
;;               (setf newd (+ (get-cost sol starti u) w))
;;               ;; if d[u] + weight[u,v] < d[v]
;;               (when (< newd (get-cost sol starti v))
;;                 ;; decrease-key of v in Q
;;                 ;; as a side-effect, the shortcut-matrix is updated by virtue of the heap's key function.
;;                 (cl-heap:decrease-key Q (aref item-indices-array v) newd)
;;                 ;; d[v] = d[u] + weight[u,v]
;;                 ;; (setf (aref cost-matrix starti v) newd)
;;                 ;; previous[v] = u
;;                 (set-shortcut sol starti v u)
;;                 )

;;               ))
;;           )) ;; initialize dikjstras
;;    );; do-jg-vertices
;;  sol))

;; johnson

(defmethod johnsons ((g itc-v2::bfm-graph) &optional (sol (make-apsp-full-keyed (map-size (itc-v2::vertex-map g)))) &key (initialize? t) (correct-cost-matrix? t)  &allow-other-keys)
  "Runs Johnsons Algorithm on a Bellman-Ford-Moore Graph (object of class bfm-graph).
   Returns two values:
   If the graph contains NO negative cycles. The first value is either the APSP object, representing the solution. The second value is nil.
   If the graph contains a negative cycle. The first value is nil, representing no solution. The second value is the negative cycle.

   If INITIALIZE? is t, G will be re-initialized and the Bellman-Ford-Moore algorithm will be run.
   If INITIALIZE? is nil (default), it is assumed that BFM has already been run (and thus will NOT be run again) and G contains no negative cycles.

   If CORRECT-COST-MATRIX? is t (default), the cost-matrix of the apsp SOL will be reweighted from the original positive weights
   that Johnson calculates by default.
   If CORRECT-COST-MATRIX? is nil, the cost-matrix will represent the costs after running dijkstras
    algorithm on the positive-weighted version of the graph.
   "
  ;; make sure the number of vertices in the solution object
  ;; is consistent with the number of vertices in the graph
  (assert (= (apsp-num-vertices sol) (map-size (itc-v2::vertex-map g))))

  ;; make sure the graph is consistent (run bellman-ford-moore)
  (when initialize?
    (itc-v2::initialize g))
  (multiple-value-bind (consistent? neg-cycle)
      (itc-v2::check-consistency g)
    (unless consistent?
      (return-from johnsons (values nil neg-cycle))))

  ;; make johnsons graph from bfm
  (let ((njg (general-bfm-to-positive-jg g)))
    ;; store johnson's graph into the solution
    (typecase sol
      (apsp-full-keyed
       (setf (keyed-index-to-key sol) (keyed-index-to-key njg))
       (setf (keyed-key-to-index sol) (keyed-key-to-index njg)))
      (apsp-full
       (setf sol (make-instance 'apsp-full-keyed
                                :index-to-key (keyed-index-to-key njg)
                                :key-to-index (keyed-key-to-index njg)
                                :num-vertices (apsp-num-vertices sol)
                                :cost-matrix (apsp-cost-matrix sol)
                                :shortcut-matrix (apsp-shortcut-matrix sol)))))


    ;; run dijkstras for each source vertex
    (dijkstras-apsp njg sol))

  ;; undo the johnsons positive cost weighting needed for dijkstras
  (when correct-cost-matrix?
    (reverse-positive-weighting g sol))

  sol)

(defmethod johnsons ((jg johnsons-graph) &optional (sol (make-apsp-full (jg-num-vertices jg)))
                     &key (correct-cost-matrix? t) &allow-other-keys)
  "Runs Johnsons Algorithm on a Johnsons-Graph (object of class johnsons-graph).
   Returns two values:
   If the graph contains NO negative cycles. The first value is either the APSP object, representing the solution. The second value is nil.
   If the graph contains a negative cycle. The first value is nil, representing no solution. The second value is the negative cycle.

   If CORRECT-COST-MATRIX? is t (default), the cost-matrix of the apsp SOL will be reweighted from the original positive weights
   that Johnson calculates by default.
   If CORRECT-COST-MATRIX? is nil, the cost-matrix will represent the costs after running dijkstras
    algorithm on the positive-weighted version of the graph.
   "
  ;; make sure the number of vertices in the solution object
  ;; is consistent with the number of vertices in the graph
  (assert (= (apsp-num-vertices sol) (jg-num-vertices jg)))

  (with-slots (weight-matrix) jg
    ;; make sure the graph is consistent (run bellman-ford-moore)
    (let ((g (itc-v2::make-bfm-graph))
          ;; endi weight
          wrow endv)
      ;; setup bellman-ford-moore graph using johnsons-graph
      ;; (add each edge weight from johnsons-graph to bellman-ford-moore graph)
      (jg-do-vertices (jg wrow starti)
                      (jg-do-edges (wrow endi weight)
                                   (itc-v2::ensure-edge g starti endi :weight weight)))

      ;; run bellman ford moore
      (itc-v2::initialize g)
      (multiple-value-bind (consistent? neg-cycle)
          (itc-v2::check-consistency g)
        (unless consistent?
          (return-from johnsons (values nil neg-cycle))))

      ;; update johnson's graph with the computed costs
      (domap ((itc-v2::vertex-map g) starti startv)
             (setf wrow (jg-ensure-vertex weight-matrix starti))
             (coll-clear! wrow)
             (docoll ((itc-v2::out-edges startv) edge)
                     (setf endv (itc-v2::to-vertex edge))
                     (jg-add-edge wrow (itc-v2::id endv) (+ (itc-v2::w edge) (itc-v2::d startv) (- (itc-v2::d endv))))))


      ;; (print "In johnsons, before dijkstras:")
      ;; (print (jg-weight-matrix jg))
      ;; (print (apsp-cost-matrix (floyd-warshall (jg-to-apsp-full jg))))

      ;; run dijkstras for each source vertex
      (dijkstras-apsp jg sol)

      ;; undo the johnsons positive cost weighting needed for dijkstras
      (when correct-cost-matrix?
        (reverse-positive-weighting g sol))

      sol)))

(defmethod general-bfm-to-positive-jg ((g itc-v2::bfm-graph))
  (let ((num-vertices (map-size (itc-v2::vertex-map g))))
    (let ((njg (make-johnsons-graph-keyed num-vertices)))
      ;; record the vertex ids
      (domap ((itc-v2::vertex-map g) vkey vobj index)
             (set-vertex njg index vkey vobj))
      ;; loop over all of the edges in the graph and update the distance values
      (let (startv endv endi wrow)
        (loop for starti from 0 to (1- (jg-num-vertices njg)) do
          (setf startv (get-vertex-key njg starti))
          ;; make the collection of vertices adjacent to start
          (setf wrow (jg-ensure-vertex (jg-weight-matrix njg) starti :edge-capacity (coll-size (itc-v2::out-edges startv))))
          ;; add the edges to that collection
          (docoll ((itc-v2::out-edges startv) edge)
                  (setf endv (itc-v2::to-vertex edge))
                  (setf endi (get-vertex-index njg (itc-v2::id endv)))
                  (jg-add-edge wrow endi (+ (itc-v2::w edge) (itc-v2::d startv) (- (itc-v2::d endv)))))))
      njg)))


(defmethod reverse-positive-weighting ((g itc-v2::bfm-graph)(sol apsp-full))
  "Updates the cost-matrix in SOL so the positive-weighting performed at the start of
   Johnson's algorithm is removed, resulting in the correct cost-matrix for the
   original graph."
  (with-slots (num-vertices) sol
    (dotimes (i num-vertices)
      (dotimes (j num-vertices)
        (set-cost sol i j (+ (get-cost sol i j)
                             (itc-v2::d (itc-v2::find-vertex g j))
                             (- (itc-v2::d (itc-v2::find-vertex g i)))))))))

(defmethod reverse-positive-weighting ((g itc-v2::bfm-graph)(sol apsp-full-keyed))
  "Updates the cost-matrix in SOL so the positive-weighting performed at the start of
   Johnson's algorithm is removed, resulting in the correct cost-matrix for the
   original graph."
  (with-slots (num-vertices) sol
    (dotimes (i num-vertices)
      (dotimes (j num-vertices)
        (set-cost sol i j (+ (get-cost sol i j)
                             (itc-v2::d (get-vertex-key sol j))
                             (- (itc-v2::d (get-vertex-key sol i)))))))))



;; get cost
(defclass apsp-keyed (apsp keyed)
  ())

(defmethod get-cost-keyed ((apsp apsp-keyed) (src t) (des t) &key (keyed apsp) &allow-other-keys)
  (get-cost apsp (get-vertex-index keyed src) (get-vertex-index keyed des)))
