(uiop:define-package #:rmpl/pddl/names
    (:use #:cl
          #:rmpl/doc
          #:alexandria)
  (:import-from #:cl-ppcre))

(in-package #:rmpl/pddl/names)

(defsection @rmpl/pddl/names ()
  (*pddl-package* variable)
  (mangle-slot-name function)
  (pddl-mangled-method-name function)
  (pddl-safe-symbol function)

  (arg-n function))

(defconstant +pddl-escape-char+ #\_)

(defconstant +pddl-sep-char+ #\.)

(defconstant +pddl-method-sep-char+ #\!)

(defparameter *pddl-escape-table*
  `(;; The escape character is just repeated.
    (,+pddl-escape-char+ . ,+pddl-escape-char+)
    ;; (B)ackslashes turn into b.
    (#\\ . #\B)
    ;; Forward (s)lashes turn into s.
    (#\/ . #\S)
    ;; ? turns into p (predicate)
    (#\? . #\P)
    ;; : turns into c (colon)
    (#\: . #\C)
    ;; . turns into d (dot)
    (#\. . #\D)
    ;; ! turns into e (exclamation)
    (#\! . #\E))
  "An alist that maps illegal characters to their escape codes (a character that
  will be precedded by +pddl-escape-char+).")

(defvar *pddl-package* nil)

(defparameter *pddl-prefix-packages* nil)
(defparameter *pddl-human-readable-output* nil)

(defun pddl-escape (string)
  "Given a string, replace all illegal characters with their escape sequences."
  (let ((out string))
    (dolist (pair *pddl-escape-table*)
      (setf out
            (cl-ppcre:regex-replace-all `(:char-class ,(car pair))
                                        out (format nil "~A~A" +pddl-escape-char+ (cdr pair)))))
    out))

(defun package-name-nil (package)
    (if package
        (package-name package)
        "NIL"))

(defun pddl-safe-name (symbol)
  (let ((package-string (if *pddl-human-readable-output*
                            (package-name-nil (symbol-package symbol))
                            (pddl-escape (package-name-nil (symbol-package symbol)))))
        (symbol-string (if *pddl-human-readable-output*
                           (symbol-name symbol)
                           (pddl-escape (symbol-name symbol)))))
    (if *pddl-prefix-packages*
        (if *pddl-human-readable-output*
            (format nil "~A:~A" package-string symbol-string)
            (format nil "~A~A~A~A" package-string +pddl-escape-char+ (assoc-value *pddl-escape-table* #\:)
                    symbol-string))
        (format nil "~A" symbol-string))))

(defun pddl-safe-symbol (symbol)
  (pddl-safe-name symbol))

(defun arg-n (n)
  (intern (format nil "?~A" n) *pddl-package*))

(defun pddl-mangled-method-name (safe-gf-name safe-class-names)
  (let ((combo-list nil))
    (loop :for class :in safe-class-names
       :do
       (push (if *pddl-human-readable-output*
                 (format nil "~A" +pddl-method-sep-char+)
                 (format nil "~A~A" +pddl-escape-char+ (assoc-value *pddl-escape-table* +pddl-method-sep-char+)))
             combo-list)
       (push class combo-list)
       :finally (nreversef combo-list))
    (format nil "~A~{~A~}" safe-gf-name combo-list)))

(defun pddl-mangled-duration-name (safe-gf-name lower-or-upper)
  (ecase lower-or-upper
    (:lower
     (if *pddl-human-readable-output*
         (format nil "DURATION-LOWER-BOUND~A~A" +pddl-method-sep-char+ safe-gf-name)
         (format nil "DURATION-LOWER-BOUND~A~A~A" +pddl-escape-char+ (assoc-value *pddl-escape-table* +pddl-method-sep-char+) safe-gf-name)))
    (:upper
     (if *pddl-human-readable-output*
         (format nil "DURATION-UPPER-BOUND~A~A" +pddl-method-sep-char+ safe-gf-name)
         (format nil "DURATION-UPPER-BOUND~A~A~A" +pddl-escape-char+ (assoc-value *pddl-escape-table* +pddl-method-sep-char+) safe-gf-name)))))

;; (defgeneric %mangle-name (obj))

;; (defmethod %mangle-name ((class rmpl-class))
;;   (let ((class-name (class-name class)))
;;     (pddl-safe-symbol class-name)))

;; (defmethod %mangle-name ((method effective-method))
;;   (let ((gf-name (c2mop:generic-function-name (effective-method/gf method)))
;;         (class-names (effective-method/classes method)))
;;     (pddl-mangled-method-name (pddl-safe-symbol gf-name)
;;                               (mapcar #'mangle-name class-names))))

;; (defmethod %mangle-name ((bound functional-bound))
;;   (let* ((gf (functional-bound/gf bound))
;;          (lower-or-upper (functional-bound/lower-or-upper bound)))
;;     (pddl-mangled-method-name (pddl-mangled-duration-name (pddl-safe-symbol (c2mop:generic-function-name gf))
;;                                                           lower-or-upper)
;;                               (mapcar #'mangle-name (functional-bound/classes bound)))))

;; (defmethod %mangle-name ((fluent fluent))
;;   (let ((classes (list (first (fluent/arg-classes fluent))))
;;         (name (fluent/name fluent)))
;;     (pddl-mangled-method-name (pddl-safe-symbol name) (mapcar #'mangle-name classes))))

;; (defmethod %mangle-name ((formula formula-slot-access))
;;   (let ((slot-name (formula-slot-access/slot-name formula))
;;         (slot-def-class (formula-slot-access/slot-def-class formula)))
;;     (pddl-mangled-method-name (pddl-safe-symbol slot-name) (list (mangle-name slot-def-class)))))

;; (defmethod %mangle-name ((slot rmpl-effective-slot-definition))
;;   (let* ((class (slot-value slot 'sb-pcl::allocation-class)) ;; TODO: is it hacky to access class this way?
;;          (slot-name (c2mop:slot-definition-name slot)))
;;     (pddl-mangled-method-name (pddl-safe-symbol slot-name)
;;                               (list (mangle-name class)))))

;; (defun mangle-name (obj)
;;   (%mangle-name obj))

(defun mangle-slot-name (class-name slot-name)
  (pddl-mangled-method-name (pddl-safe-symbol slot-name) (list (pddl-safe-symbol class-name))))
