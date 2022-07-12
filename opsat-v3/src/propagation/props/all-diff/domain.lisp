(uiop:define-package #:opsat-v3/propagation/props/all-diff/domain
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:alexandria
          #:iterate)
  (:shadow #:median)
  (:import-from #:odo))

(in-package #:opsat-v3/propagation/props/all-diff/domain)

(defsection @opsat-v3-dev/propagation/props/all-diff/domain (:title "All-diff domain propagator")
  (make-all-diff-domain-propagator function)
  (all-diff-domain-propagate! function))

(define-propagator all-diff-domain
    (vars nil :type :variable-vector))

(define-propagation-method (all-diff-domain) ()
  (all-diff-domain-propagate! -vars-)
  (if (<= (xlength -vars-) 1)
      :subsumed
      :fixed-point))

;; TODO Incremental Propagation of Deletions
(defun all-diff-domain-propagate! (vars)
  ;; Jean-Charles Regin, 1994
  ;; A filtering algorithm for constraints of difference in CSPs
  (let* ((var-array-len (xlength vars))
         (graph-tuple (%build-dummy-biparite-graph vars))
         (g (first graph-tuple))
         (domain-list (second graph-tuple))
         (mm (%find-maximal-matching g))
         oriented-graph sccs removed-edges)
    (when (< (/ (length mm) 2) var-array-len)
      (fail))
    (setf oriented-graph (%orient-edges g var-array-len mm))
    (setf sccs (%find-sccs oriented-graph))
    (setf removed-edges (%remove-edges oriented-graph mm sccs))
    (loop
       :for edge :in removed-edges
       :do
       (let ((var (xref vars (car edge)))
             (val (nth (- (cdr edge) var-array-len) domain-list)))
         (assert! var :/= val)))))

(defun make-all-diff-domain-propagator (vars)
  (make-all-diff-domain :vars vars))

(define-propagator-subscriber ((p all-diff-domain))
  (iter (for var :in-opsat-v3-xvector -vars-)
        (subscribe! -constraint-system- var p :domain)))

(defmethod propagator/describe ((p all-diff-domain))
  (let* ((var-list (map 'list (lambda (x) (list :var x)) (%all-diff-domain/vars p)))
         (arg-list (butlast (mapcan (lambda (x) (list x ", ")) var-list))))
    `("all-diff(" ,@arg-list ")")))


;; Graph Processing

(defun %build-dummy-biparite-graph (vars)
  ;; Time Complexity O(kn)
  ;; k is the maximal domain size
  ;; n is the number of variables
  ;; (unless (odo:integer-domain-p (aref vars 0))
  ;;   (error "ONLY `INTEGER DOMAIN` ARE SUPPORTED"))
  (let* ((var-array-len (xlength vars))
         (domain-list (let (d)
                        (iter (for v :in-opsat-v3-xvector vars)
                              (for v-list := (odo:value-list v))
                              (unionf d v-list))
                        d))
         (domain-size (length domain-list))
         (graph (make-array (+ 2 var-array-len domain-size) :initial-element nil))
         (var-idx 0))
    ;; Connect variable vertex to value vertex
    (iter (for v :in-opsat-v3-xvector vars)
          (for it := (odo:value-iterator v))
          (iter (until (odo:it-done it))
                (for val := (position (odo:it-next it) domain-list))
                (push (+ var-array-len val) (aref graph var-idx))
                (push var-idx (aref graph (+ var-array-len val))))
          (incf var-idx))
    ;; Connect dummy start vertex to each variable vertex
    (loop
       :with dummy-start-idx := (+ var-array-len domain-size)
       :for var-idx :from 0 :upto (1- var-array-len)
       :do
       (push dummy-start-idx (aref graph var-idx))
       (push var-idx (aref graph dummy-start-idx)))
    ;; Connect dummy end vertex to each value vertex
    (loop
       :with dummy-end-idx := (+ 1 var-array-len domain-size)
       :for val-idx :from var-array-len :upto (1- (+ var-array-len domain-size))
       :do
       (push dummy-end-idx (aref graph val-idx))
       (push val-idx (aref graph dummy-end-idx)))
    (list graph domain-list)))

(defun %orient-edges (graph var-array-len maximal-matching)
  ;; Orient the undirected graph to directed graph for scc searching
  (let* ((array-len (length graph))
         (oriented-graph (make-array (- array-len 2) :initial-element nil)))
    ;; Process the successors of left half biparite graph
    (loop
       :for idx :upto (1- var-array-len)
       :do
       (let* ((succ-domain (aref graph idx))
              (succ-domain-copy (copy-list succ-domain)))
         (loop
            :for succ :in succ-domain
            :when (member (cons idx succ) maximal-matching :test #'equal)
            :do
            (deletef succ-domain-copy succ :test #'equal)
            :finally (setf (aref oriented-graph idx) succ-domain-copy))))
    ;; Process the successors of left right biparite graph
    (loop
       :for idx :from var-array-len :upto (- array-len 3)
       :do
       (let* ((succ-domain (aref graph idx))
              (succ-domain-copy (copy-list succ-domain)))
         (loop
            :for succ :in succ-domain
            :when (not (member (cons idx succ) maximal-matching :test #'equal))
            :do
            (deletef succ-domain-copy succ :test #'equal)
            :finally (setf (aref oriented-graph idx) succ-domain-copy))))
    ;; Reverse graph
    (loop
       :with reversed-o-graph := (make-array (- array-len 2) :initial-element nil)
       :for idx :upto (- array-len 3)
       :for succ-domain := (aref oriented-graph idx)
       :do
       (loop
          :for succ :in succ-domain
          :when (< succ (- array-len 2))
          :do (push idx (aref reversed-o-graph succ)))
       :finally (setf oriented-graph reversed-o-graph))
    oriented-graph))


;; Maximal Matching

(defun %find-maximal-matching (graph)
  ;; Hopcroft-Karp Algorithm
  ;; Time Complexity O(ev^0.5)
  ;; e is the number of edges and v is the number of vertices
  (let* ((incumbent-mm nil)
         (var-array-len (length (aref graph (1- (length graph))))))
    (loop
       :for path := (%find-augmenting-path graph incumbent-mm var-array-len)
       :while path
       :do (multiple-value-setq (graph incumbent-mm)
             (%alternate-maximal-matching graph incumbent-mm path))
       :finally
       (return incumbent-mm))))

(defun %find-augmenting-path (graph maximal-matching var-array-len)
  (let* ((b-graph graph)
         (array-len (length b-graph))
         (start-idx (- array-len 2))
         (end-idx (1- array-len)))
    ;; Build an alternating level graph
    ;; Apply BFS until reaching a layer with free vertices
    (loop
       :with visited-list := nil
       :with q := (list (list start-idx))
       :for path := (pop q)
       :for path-head := (first path)
       :until (= path-head end-idx)
       :unless (member path-head visited-list)
       :do
       (push path-head visited-list)
       (let ((head-neighbors (aref b-graph path-head)))
         (if (and (> path-head var-array-len)
                  (< path-head start-idx))
             (progn
               ;; When zigzagging from left to right, the path can only be matched one
               ;; or directly goto the destination
               (if (member end-idx head-neighbors)
                   (setf q (nconc q (list (cons end-idx path)))))
               (loop
                  :with next-head := nil
                  :for edge :in maximal-matching
                  :when (equal path-head (car edge))
                  :do
                  (setf next-head (cdr edge))
                  (setf q (nconc q (list (cons next-head path))))
                  :never next-head))
             ;; Zigzag from left to right
             (loop :for v :in head-neighbors
                :do (setf q (nconc q (list (cons v path)))))))
       :always q
       :finally (return path))))

(defun %alternate-maximal-matching (graph incumbent-mm path)
  ;; Alternate maximal matching wrt the newly found alternating path
  (let* ((array-len (length graph))
         (start-idx (- array-len 2))
         (end-idx (1- array-len)))
    (loop
       :for vertex-a := (pop path) :then vertex-b
       :for vertex-b := (pop path)
       :while (and vertex-a vertex-b)
       :do
       (let ((domain-a (aref graph vertex-a))
             (domain-b (aref graph vertex-b)))
         (if (or (= vertex-a end-idx)
                 (= vertex-b start-idx))
             ;; Remvoe links between matching vars and dummy start & end
             (progn
               (setf (aref graph vertex-a) (delete vertex-b domain-a))
               (setf (aref graph vertex-b) (delete vertex-a domain-b)))
             ;; Alternate incumbent maximal matching
             (if (member (cons vertex-b vertex-a) incumbent-mm)
                 (progn
                   (removef incumbent-mm (cons vertex-b vertex-a) :test #'equal)
                   (removef incumbent-mm (cons vertex-a vertex-b) :test #'equal))
                 (progn
                   (push (cons vertex-b vertex-a) incumbent-mm)
                   (push (cons vertex-a vertex-b) incumbent-mm)))))
       :finally
       (return (values graph incumbent-mm)))))


;; Remove edges

(defun %remove-edges (o-graph maximal-matching sccs)
  (let ((edge-labels (make-hash-table :test #'equal))
        removed-edges
        (free-vertices (loop :for idx :upto (1- (length o-graph)) :collect (list idx))))
    ;; Initialize edges' label hash-table
    (loop
       :for succ-domain :across o-graph
       :for idx := 0 :then (1+ idx)
       :do
       (loop
          :for succ-idx :in succ-domain
          :do
          (setf (gethash (cons idx succ-idx) edge-labels) 'unused)))
    ;; Initialize free vertices
    (loop
       :for edge :in maximal-matching
       :do
       (let ((vertex (car edge)))
         (deletef free-vertices (list vertex) :test #'equal)))
    ;; Label all edges in directed single paths sourcing from free vertices
    (when free-vertices
      (loop
         :with visited-list := nil
         :with q := (copy-list free-vertices)
         :for path := (pop q)
         :for path-head := (first path)
         :unless (member path-head visited-list)
         :do
         (push path-head visited-list)
         (let ((head-neighbors (aref o-graph path-head)))
           (loop :for v :in head-neighbors
              :do (setf q (nconc q (list (cons v path))))))
         (when (> (length path) 1)
           (setf (gethash (cons (second path) (first path)) edge-labels) 'used))
         :always q))
    ;; Label all edges in the same scc
    (loop
       :for scc :in sccs
       :when (> (length scc) 1)
       :do
       (loop
          :for vertex-a :in scc
          :do
          (loop
             :for vertex-b :in scc
             :do
             (when (gethash (cons vertex-a vertex-b) edge-labels)
               (setf (gethash (cons vertex-a vertex-b) edge-labels) 'used))
             (when (gethash (cons vertex-b vertex-a) edge-labels)
               (setf (gethash (cons vertex-b vertex-a) edge-labels) 'used)))))
    ;; Compute removed edges set
    (loop
       :for edge :being :the :hash-key :of edge-labels
       :using (hash-value label)
       :unless (or (equal label 'used) (member edge maximal-matching :test #'equal))
       :do (push (cons (cdr edge) (car edge)) removed-edges))
    removed-edges))

(defun %find-sccs (graph)
  ;; Tarjan's Algorithm
  (let ((index (make-hash-table))
        (lowlink (make-hash-table))
        (counter 0) stack sccs
        (nodes (loop :for i :upto (1- (length graph)) :collect i)))
    (labels ((tarjan (node)
               ;; mark this node
               (setf (gethash node index) counter)
               (setf (gethash node lowlink) counter)
               (incf counter)
               (push node stack)
               ;; consider successors
               (mapc (lambda (neighbor)
                       (cond
                         ((not (gethash neighbor index))
                          (tarjan neighbor)
                          (setf (gethash node lowlink)
                                (min (gethash node lowlink)
                                     (gethash neighbor lowlink))))
                         ((member neighbor stack)
                          (setf (gethash node lowlink)
                                (min (gethash node lowlink)
                                     (gethash neighbor index))))))
                     (aref graph node))
               ;; is NODE the root of a strongly connected component
               (when (= (gethash node index) (gethash node lowlink))
                 (push (loop :for v = (pop stack) :collect v :until (eq v node))
                       sccs))))
      (mapc (lambda (node) (unless (gethash node index) (tarjan node)))
            nodes))
    sccs))
