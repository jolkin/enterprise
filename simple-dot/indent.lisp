;;; Authors:
;;;   David Wang

(in-package #:simple-dot)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; INDENT UTILITIES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; The following two macros, "with-indent-scope" and "with-indent", are implemented
;; on top of traditional lisp streams. The CL spec does not provide for intercepting
;; modifications to a stream - such as inserting indents after newlines. As a result
;; the following macros require the user to use two internally defined functions
;; that will add these indents.
;; Despite the CL spec not providing for stream interception, there was a late-proposal
;; to the CL spec known as 'gray-streams' that would provide for interception, if
;; the CL streaming code was written using CLOS. While this late-proposal was not
;; universally adopted, it is the defacto way many popular lisp runtimes have
;; implemented their streams. It should be possible to implement these macros ontop of
;; the semi-portable implementation of gray-streams. That would allow these macros
;; to support traditional lispy expressions such as 'format' and 'write-char', etc...

;; Example Usage:
;; (defun example-indent ()
;;   (with-indent-scope (iprint iprintln :stream *standard-output* :default-indent 5)
;;     (iprint "how")
;;     (with-indent ()
;;       (iprintln "are")
;;       (iprintln "you"))
;;     (iprint "doing?")))

(defvar *default-indent* 2)

(defclass indent-scope ()
  ((default-indent
    :initarg :default-indent
    :initform *default-indent*
    :type integer
    :accessor default-indent
    :documentation "The default number of spaces to indent.")
   (need-indent
    :initarg :need-indent
    :initform t
    :type boolean
    :accessor need-indent
    :documentation "T if a newline was used and the next line should be indented. Nil otherwise.")
   (local-indent
    :initarg :local-indent
    :initform 0
    :type integer
    :accessor local-indent
    :documentation "The number of spaces that should be used to indent at the current indent level.")
   (indent-string
    :initarg :indent-string
    :initform ""
    :type string
    :accessor indent-string
    :documentation "A cached string of indent spaces.")
   (print-func
    :initarg :print-func
    :initform nil
    :type (or null function)
    :accessor print-func
    :documentation "A function that prints to an indent-scope without newlines.")
   (println-func
    :initarg :println-func
    :initform nil
    :type (or null function)
    :accessor println-func
    :documentation "A function that prints to an indent-scope with newlines.")))

(defun make-indent-scope (stream &key (default-indent *default-indent*) (nextline (format nil "~%")))
  (let ((indent-scope (make-instance 'indent-scope :default-indent default-indent
                                     :need-indent t :local-indent 0 :indent-string "")))
    (with-slots (need-indent indent-string print-func println-func) indent-scope
      (setf print-func (lambda (ctrl-string &rest args)
                            (when need-indent
                              (format stream indent-string)
                              (setf need-indent nil))
                            (apply #'format stream ctrl-string args)))
      (setf println-func (lambda (ctrl-string &rest args)
                              (when need-indent
                                (format stream indent-string)
                                (setf need-indent nil))
                              (apply #'format stream ctrl-string args)
                              (format stream nextline)
                              (setf need-indent t))))
    indent-scope))

(defmacro with-indent-scope ((print-func println-func
                                         &key (indent-scope-name '-indent-scope-) (stream t) (default-indent *default-indent*) (nextline (format nil "~%"))
                                         (parent-indent-scope nil)) &body body)
  `(let ((,indent-scope-name ,parent-indent-scope)
         ,print-func ,println-func)
     (unless (typep ,indent-scope-name 'indent-scope)
       (setf ,indent-scope-name (make-indent-scope ,stream :default-indent ,default-indent :nextline ,nextline)))
     ,print-func ;; dummy use of the print-function variables to suppress warnings
     ,println-func ;; dummy use of the print-function variables to suppress warnings
     ;; set the variables the user chose for the print and println functions
     (setf (symbol-function ',print-func) (print-func ,indent-scope-name))
     (setf (symbol-function ',println-func) (println-func ,indent-scope-name))
     ,@body))

(defmacro with-indent ((&key (type :relative)(indent *default-indent*)(indent-scope-name '-indent-scope-)) &body body)
  (let ((indent-string-backup (gensym "indent-string-backup-"))
        (need-indent-m (gensym "need-indent-m-"))
        (println-func-m (gensym "println-func-m-"))
        (indent-string-m (gensym "indent-string-m-"))
        (local-indent-m (gensym "local-indent-m-")))
    `(with-slots ((,need-indent-m need-indent) (,println-func-m println-func)
                  (,indent-string-m indent-string) (,local-indent-m local-indent)) ,indent-scope-name
       (if (null ,need-indent-m)
           (funcall ,println-func-m ""))
       (let ((,indent-string-backup ,indent-string-m))
         (case ,type
           (:relative (incf ,local-indent-m ,indent)
                      (setf ,indent-string-m (make-string ,local-indent-m :initial-element #\Space)))
           (:absolute (setf ,indent-string-m (make-string ,indent :initial-element #\Space))))
         ,@body
         (case ,type
           (:relative (decf ,local-indent-m ,indent))
           (:absolute))
         (setf ,indent-string-m ,indent-string-backup)))))
