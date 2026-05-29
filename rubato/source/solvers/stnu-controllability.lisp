(in-package #:rubato/solvers)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; STRONG CONTROLLABILITY CYCLE TRANSLATION
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun infer-direction (constraint bound)
  (etypecase constraint
    (simple-contingent-temporal-constraint
     (ecase bound (:lb :+)
                  (:ub :-)))
    (simple-temporal-constraint
     (ecase bound (:lb :-)
                  (:ub :+)))))

(defun infer-weight (constraint bound direction)
  (let ((sign (ecase direction (:- -1)
                               (:+ +1)))
        (value (funcall (ecase bound (:lb #'lower-bound)
                                     (:ub #'upper-bound))
                        constraint)))
    (* sign value)))

(defun reformat-sc-negative-cycle (tc-nc)
  (let ((edge-list)
        (cycle-weight 0))
    (dolist (tc-edge tc-nc)
      (let* ((constraint (first tc-edge))
             (bound (second tc-edge))
             (direction (infer-direction constraint bound))
             (weight (infer-weight constraint bound direction)))
        (push (make-edge :constraint constraint
                         :bound bound
                         :direction direction
                         :weight weight)
              edge-list)
        (incf cycle-weight weight)))
    (make-cycle :edges edge-list
                :weight cycle-weight)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; DYNAMIC CONTROLLABILITY CYCLE TRANSLATION
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun count-edges (tc-path)
  (iter (for (constraint count)
             in-hashtable (negative-cycle-constraints-ratio-map tc-path))
        (summing count)))

(defun separate-out-main-cycle (tc-srnc)
  (iter
    (with tc-paths = (temporal-conflict-cycles tc-srnc))
    (for p in tc-paths)
    (finding p maximizing #'count-edges into tc-cycle)
    (finally (return (values tc-cycle (remove tc-cycle tc-paths))))))

(defun translate-tc-negcycle (tc-path)
  (with-slots (constraints
               constraints-ratio-map
               n-value) tc-path
    (iter
      (for tc-edge in constraints)
      (destructuring-bind (constraint bound direction) tc-edge
        (for weight = (infer-weight constraint bound direction))
        (for edge = (make-edge :constraint constraint
                               :bound bound
                               :direction direction
                               :weight weight))
        (for count = (gethash tc-edge constraints-ratio-map))
        (nconcing (make-list count :initial-element edge) into edge-list)
        (summing (* weight count) into path-weight))
      (finally
        (let ((epsilon 1e-2))
          (assert (< (abs (- path-weight n-value)) epsilon)))
        (return (values edge-list path-weight))))))

(defun reformat-dc-negative-cycle (tc-srnc)
  (multiple-value-bind (tc-cycle tc-subpaths)
      (separate-out-main-cycle tc-srnc)
    (multiple-value-bind (edges weight)
        (translate-tc-negcycle tc-cycle)
      (make-semi-reducible-cycle
       :edges edges
       :weight weight
       :extensions (mapcar (lambda (tc-path)
                             (multiple-value-bind (edges weight)
                                 (translate-tc-negcycle tc-path)
                               (make-path :edges edges
                                          :weight weight)))
                           tc-subpaths)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; MAIN CHECKER FUNCTION
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun call-stnu-checker (stnu &key (controllability :strong))
  (multiple-value-bind (controllablep negcycle)
      (ecase controllability
        (:strong (strongly-controllable? stnu))
        (:dynamic (dynamically-controllable? stnu :algorithm :n3)))
    (if controllablep
        (values t nil)
        (let ((reformatted-cycle
               (ecase controllability
                 (:strong (reformat-sc-negative-cycle negcycle))
                 (:dynamic (reformat-dc-negative-cycle negcycle)))))
          (values nil reformatted-cycle)))))
