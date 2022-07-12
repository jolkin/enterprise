;;; -*- Mode:Common-Lisp; Package:cl-user; Base:10 -*-

;;; Copyright (c) 1999 - 2012 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

;;; Authors:
;;;   David Wang

(in-package #:make-dependency-diagram)

(defmethod make-dependency-diagram ((system-name t) (outfile t)
                                    &key (style :source) (format "pdf") (dpi 300)
                                      (size '(10 7.5)) (orientation "portrait")
                                      (rankdir "TD") (dot-path simple-dot:*dot-path*)
                                      (verbose nil))
  "Prints the dependencies of SYSTEM-NAME to the OUTFILE. Where OUTFILE is a pathname.
   STYLE keyword can be :SYSTEM or :SOURCE.
     - :SYSTEM will create a dot file with only system dependencies.
     - :SOURCE will create a dot file with system and source dependencies."
  (with-output-to-dot (stream outfile :format format :dpi dpi :size size
                              :orientation orientation :rankdir rankdir
                              :dotpath dot-path :verbose verbose)
    (ecase style
      (:system (system-dependency-diagram-to-stream system-name stream))
      (:source (source-dependency-diagram-to-stream system-name stream)))))

(defmethod system-dependency-diagram-to-stream ((system-name t) &optional (stream *standard-output*) &key (indent 2) (rankdir "TD"))
  (with-indent-scope (iprint iprintln :default-indent indent :stream stream)
    (iprintln "digraph G {")
    (with-indent ()
      (when rankdir (iprintln "rankdir=~a" rankdir))
      (loop for (system . system-deps) in (get-all-system-dependencies system-name) do
           (loop for system-dep in system-deps do
                (let ((system-name (component-name system))
                      (system-dep-name (component-name system-dep)))
                  (iprintln "\"~a\" -> \"~a\";"
                            system-name system-dep-name ) ))))
    (iprintln "}")))

(defmethod source-dependency-diagram-to-stream ((system-name t) &optional (stream *standard-output*) &key (indent 2) (rankdir "TD"))
  (let ((g (make-instance 'dot-dependency-graph))
        (system-dependencies (get-all-system-dependencies system-name)))
    ;; create the graph
    (loop for (system . system-deps) in system-dependencies do
         (push (ensure-dot-component g system) (children (root-component g)))
         (loop for system-dep in system-deps do
              (add-dot-edge g system system-dep) ))
    (loop for (system . nil) in system-dependencies do
         (loop for (source . source-deps) in (get-all-source-dependencies system) do
              (loop for source-dep in source-deps do
                   (add-dot-edge g source source-dep))))
    ;; output the graph
    (with-indent-scope (iprint iprintln :default-indent indent :stream stream :indent-scope-name *indent-scope*)
      (iprintln "digraph G {")
      (with-indent (:indent-scope-name *indent-scope*)
        (when rankdir (iprintln "rankdir=~a" rankdir))
        ;; print the nodes
        (dolist (dot-comp (children (root-component g)))
          (dot-stream dot-comp *indent-scope*))
        ;; print the edges
        (dolist (dot-edge (edge-set g))
          (dot-stream dot-edge *indent-scope*)))
      (iprintln "}"))))

(defun compute-dot-dependency-name (asdf-comp)
  (let ((name nil))
    (loop while (typep asdf-comp 'asdf:child-component) do
         (setf name (concatenate 'string (asdf:component-name asdf-comp) (if name "_" "") name))
         (setf asdf-comp (asdf:component-parent asdf-comp)))
    name))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; DOT DEPENDENCY GRAPH CLASSES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass dot-dependency-graph ()
  ((comp-table
    :initarg :comp-table
    :initform (make-hash-table :test #'eq)
    :type 'hash-table
    :accessor comp-table
    :documentation "A map from ASDF components to Graph components.")
   (edge-set
    :initarg :edge-set
    :initform (list)
    :type 'list
    :accessor edge-set
    :documentation "A list of dot-edge objects.")
   (root-component
    :initarg :root-component
    :initform (make-instance 'dot-component)
    :type 'dot-component
    :accessor root-component
    :documentation "The root component of the graph.")))

(defclass dot-component ()
  ((name
    :initarg :name
    :initform nil
    :type 'string
    :accessor name
    :documentation "The string name used by dot.")
   (label
    :initarg :label
    :initform nil
    :type 'string
    :accessor label
    :documentation "The label used by dot for this component")
   (children
    :initarg :children
    :initform (list)
    :type 'list
    :accessor children
    :documentation "The children of this component")))

(defclass dot-cluster (dot-component)
  ((top-node-name
    :initarg :top-node-name
    :initform nil
    :type 'string
    :accessor top-node-name
    :documentation "The name of the node at the top of this cluster.")
   (bottom-node-name
    :initarg :bottom-node-name
    :initform nil
    :type 'string
    :accessor bottom-node-name
    :documentation "The name of the node at the bottom of this cluster.")))

(defclass dot-node (dot-component)
  ())

(defmethod out-name ((node dot-node))
  (name node))

(defmethod in-name ((node dot-node))
  (name node))

(defmethod out-name ((cluster dot-cluster))
  (bottom-node-name cluster))

(defmethod in-name ((cluster dot-cluster))
  (top-node-name cluster))

(defclass dot-edge ()
  ((from-node
    :initarg :from-node
    :initform nil
    :type 'dot-component
    :accessor from-node
    :documentation "The from node of this edge.")
   (to-node
    :initarg :to-node
    :initform nil
    :type 'dot-component
    :accessor to-node
    :documentation "The to node of this edge.")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; METHODS TO CREATE DEPENDENCY COMPONENTS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod ensure-dot-component ((g dot-dependency-graph) (asdf-comp asdf:component))
  "Ensures a dot-component ('node' or 'cluster') exists that represents the ASDF component ASDF-COMP.
   If such a dot-component already exists, it is returned.
   Otherwise, it is created and the ASF-COMP to dot-component relationship is added to the dot-dependency-graph G.
   This method establishes the mapping which determines how different types of ASDF components are
   represented in the dot dependency graph."
  (etypecase asdf-comp
    (asdf:file-component (ensure-dot-node g asdf-comp))
    (asdf:module (ensure-dot-cluster g asdf-comp))
    (asdf:system (ensure-dot-cluster g asdf-comp))))

(defmethod ensure-dot-cluster ((g dot-dependency-graph) (asdf-comp asdf:parent-component))
  (let (dot-component there? dot-comp-name)
    ;; check if the asdf component is already represented in a graph component
    (multiple-value-setq (dot-component there?)
      (gethash asdf-comp (comp-table g) nil))
    (if there?
        ;; if the graph component already exists, return it.
        dot-component
        ;; if the graph component does not exist, create it.
        (progn
          ;; create the dot component
          (setf dot-comp-name (concatenate 'string "cluster_" (compute-dot-dependency-name asdf-comp)))
          (setf dot-component
                (make-instance 'dot-cluster
                               :name dot-comp-name
                               :label (asdf:component-name asdf-comp)
                               :top-node-name (concatenate 'string dot-comp-name "_top")
                               :bottom-node-name (concatenate 'string dot-comp-name "_bottom")))
          ;; add children
          (loop for child-asdf-comp in (asdf:component-children asdf-comp) do
               (push (ensure-dot-component g child-asdf-comp) (children dot-component)))
          ;; save it in the component table
          (setf (gethash asdf-comp (comp-table g)) dot-component)))
    dot-component))

(defmethod ensure-dot-node ((g dot-dependency-graph) (asdf-comp asdf:file-component))
  (let (dot-component there? dot-comp-name)
    ;; check if the asdf component is already represented in a graph component
    (multiple-value-setq (dot-component there?)
      (gethash asdf-comp (comp-table g) nil))
    (if there?
        ;; if the graph component already exists, return it.
        dot-component
        ;; if the graph component does not exist, create it.
        (progn
          ;; create the dot component
          (setf dot-comp-name (concatenate 'string (compute-dot-dependency-name asdf-comp)))
          (setf dot-component
                (make-instance 'dot-node
                               :name dot-comp-name
                               :label (asdf:component-name asdf-comp)))
          ;; save it in the component table
          (setf (gethash asdf-comp (comp-table g)) dot-component) ))
    dot-component))


(defmethod add-dot-edge ((g dot-dependency-graph) (from-asdf-comp asdf:component) (to-asdf-comp asdf:component))
  (let ((dot-edge (make-instance 'dot-edge
                                 :from-node (ensure-dot-component g from-asdf-comp)
                                 :to-node (ensure-dot-component g to-asdf-comp) )))
    (push dot-edge (edge-set g))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; METHODS TO OUTPUT THE DEPENDENCY GRAPH OBJECTS TO STREAM
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod dot-stream ((cluster dot-cluster) (is simple-dot:indent-scope))
  (with-indent-scope (iprint iprintln :parent-indent-scope is)
    (iprintln "subgraph ~s {" (name cluster))
    (with-indent ()
      (iprintln "label=~s;" (label cluster))
      (iprintln "~s [shape=circle,style=filled,label=\"top\"];" (top-node-name cluster))
      (iprintln "~s [shape=circle,style=filled,label=\"bot\"];" (bottom-node-name cluster))
      (dolist (child (children cluster))
        (dot-stream child is)
        (iprintln "~s -> ~s [style=invis];" (top-node-name cluster) (in-name child))
        (iprintln "~s -> ~s [style=invis];" (out-name child) (bottom-node-name cluster))))
    (iprintln "}")))

(defmethod dot-stream ((node dot-node) (is simple-dot:indent-scope))
  (with-indent-scope (iprint iprintln :parent-indent-scope is)
    (iprintln "~s [label=~s]" (name node) (label node))))

(defmethod dot-stream ((edge dot-edge)(is simple-dot:indent-scope))
  (with-indent-scope (iprint iprintln :parent-indent-scope is)
    (with-slots (from-node to-node) edge
      (iprintln "~s -> ~s" (out-name from-node) (in-name to-node)))))
