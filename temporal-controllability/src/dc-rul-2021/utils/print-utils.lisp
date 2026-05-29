"""
Print utilities
"""

(in-package :temporal-controllability)

(defparameter *debug* nil "Enable debug output when T.")

(defun print-debug (&rest args)
  "Flush to standard output."
  (when *debug*
    (terpri)
    (dolist (arg args)
      (format t "~a " arg))
    (force-output) ;; flush immediately
    t))

(defun print-all (&rest args)
  "Print multiple variables at once"
  (when *debug*
    (dolist (arg args) (format t "~a " arg))
    (terpri)))

(defun print-parent-map (parent-map)
  "Print each key in parent-map with its corresponding edge."
  (when *debug*
    (maphash (lambda (node edge)
            (print-all "Node" node)
            (print-edge edge ))
          parent-map)
    t))

(defun print-single-obj (obj &optional (indent 0) (visited (make-hash-table :test 'eq)))
  "Pretty-print OBJ with cycle detection. Only prints when *DEBUG* is true."
  (when *debug*
    (let ((padding (make-string indent :initial-element #\Space)))
      (cond
        ;; Handle strings as atomic (before arrayp/vectorp)
        ((stringp obj)
         (format t "~&~A~S" padding obj))

        ;; Handle character vectors as atomic strings
        ((and (vectorp obj) (every #'characterp obj))
         (if (= (length obj) 0)
             (format t "~&~A(EMPTY)" padding)
             (format t "~&~A~S" padding (coerce obj 'string))))

        ;; Cycle detection for compound types
        ((or (hash-table-p obj)
             (typep obj 'standard-object)
             (typep obj 'structure-object)
             (arrayp obj)
             (listp obj))
         (if (gethash obj visited)
             (format t "~&~A#<already printed ~A>" padding obj)
           (progn
             (setf (gethash obj visited) t)
             (handler-case
                 (cond
                   ;; Hash-table
                   ((hash-table-p obj)
                    (if (= (hash-table-count obj) 0)
                        (format t "~&~A(EMPTY HASH-TABLE)" padding)
                        (progn
                          (format t "~&~A<HASH-TABLE> {" padding)
                          (maphash (lambda (k v)
                                     (print-single-obj k (+ indent 2) visited)
                                     (format t "~&~A=> "
                                             (make-string (+ indent 2) :initial-element #\Space))
                                     (print-single-obj v (+ indent 4) visited))
                                   obj)
                          (format t "~&~A}" padding))))

                   ;; Proper list
                   ((listp obj)
                    (if (null obj)
                        (format t "~&~A(EMPTY)" padding)
                        (progn
                          (format t "~&~A(" padding)
                          (dolist (item obj)
                            (print-single-obj item (+ indent 2) visited))
                          (format t "~&~A)" padding))))

                   ;; CLOS/struct object
                   ((or (typep obj 'standard-object)
                        (typep obj 'structure-object))
                    (let ((class (class-of obj)))
                      (format t "~&~A<~A> {" padding (class-name class))
                      (dolist (slot (closer-mop:class-slots class))
                        (let ((name (closer-mop:slot-definition-name slot)))
                          (when (and (slot-boundp obj name))
                            (format t "~&~A~A: "
                                    (make-string (+ indent 2) :initial-element #\Space)
                                    name)
                            (print-single-obj (slot-value obj name) (+ indent 4) visited))))
                      (format t "~&~A}" padding)))

                   ;; Other arrays (vectors, multidim), but not strings or char-vectors
                   ((arrayp obj)
                    (if (= (array-total-size obj) 0)
                        (format t "~&~A(EMPTY ARRAY)" padding)
                        (progn
                          (format t "~&~A#<ARRAY> [" padding)
                          (dotimes (i (array-total-size obj))
                            (print-single-obj (row-major-aref obj i) (+ indent 2) visited))
                          (format t "~&~A]" padding))))

                   ;; Fallback for complex types
                   (t
                    (typecase obj
                      ((or integer float character symbol)
                       (format t "~&~A~A" padding obj))
                      (t
                       (format t "~&~A#<unhandled object ~A>" padding obj)))))
               (error (e)
                 (format t "~&~A#<error printing object: ~A>" padding e))))))

        ;; Base case: simple object
        (t
         (typecase obj
           ((or integer float character symbol)
            (format t "~&~A~A" padding obj))
           (t
            (format t "~&~A#<unhandled object ~A>" padding obj))))))))

;; Debugging conflict extraction
(defun print-hash (obj)
  "Print the sxhash"
  (format t "HASH: ~D~%" (sxhash obj))
)

(defun print-ht-keys-hashes (ht)
  "Prints every key in a hash table, then its sxhash and obj repr."
  (maphash (lambda (k v)
             (print-single-obj k)
             (print-hash k))
           ht))
