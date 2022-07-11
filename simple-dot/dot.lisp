;;; Authors:
;;;   David Wang

(in-package #:simple-dot)

(defvar *dot-path*
  #+(or win32 mswindows) "dot.exe"
  #-(or win32 mswindows) "dot"
  "Path to `dot`")

(defmacro with-output-to-dot ((stream outfile
                                      &rest rest
                                      &key (format "pdf") &allow-other-keys)
                              &body body)
  "Calls GraphViz' dot executable on anything written to STREAM.
   The output of dot is written to OUTFILE.
   If the OUTFILE pathname uses directories that do not exist, they will be created."
  (let ((dotfilevar (gensym "dotfilevar-"))
        (outfilevar (gensym "outfilevar-")))
    `(let* ((,outfilevar (make-pathname :type ,format :defaults ,outfile))
            (,dotfilevar (make-pathname :type "dot" :defaults ,outfilevar)))
       ;; ensure the outfile directory exists
       (ensure-directories-exist (make-pathname :name nil :type nil :defaults ,dotfilevar))
       ;; create the dot file
       (with-open-file (,stream ,dotfilevar
                                :direction :output
                                :if-exists :supersede
                                :if-does-not-exist :create)
         ,@body)
       ;; call dot
       (funcall #'call-dot ,dotfilevar ,outfilevar ,@rest))))

(defun call-dot (dotfile outfile
                 &key
                   (format "pdf")
                   (dpi 300 dpi?)
                   (size '(10 7.5) size?)
                   (orientation "portrait" orientation?)
                   (rankdir "LR" rankdir?)
                   (dotpath *dot-path*)
                   (verbose nil))
  "Calls GraphViz' dot executable on DOTFILE and produces OUTFILE.
   DOTFILE and OUTFILE are strings or pathnames.
   DOTPATH can be used to specify the path to the dot executable, defaults to *dot-path*
   VERBOSE can be set to t to redirect the output from the call to dot to *standard-output*, defaults to nil."
  (let ((command (list (namestring dotpath) "-T" format)))
    ;; build the command
    (when dpi? (nconc command `("-Gdpi=" ,(format nil "\"~a\"" dpi))))
    (when size? (nconc command `("-Gsize=" ,(format nil "\"~a,~a\"" (first size) (second size)))))
    (when orientation? (nconc command `("-Gorientation=" ,orientation)))
    (when rankdir? (nconc command `("-Grankdir=" ,rankdir)))
    (nconc command `("-o" ,(namestring outfile) ,(namestring dotfile)))
    (when verbose
      (format t "command: ~a~%" command))
    ;; execute the command
    (handler-case
        (multiple-value-bind (output err-output result)
            (if verbose
                (asdf::run-program command :directory nil :output *standard-output* :error-output *standard-output*)
                (asdf::run-program command :directory nil :output nil :error-output nil))
          (declare (ignore output err-output))
          ;; check if everything ran smoothly
          (if (= result 0) t nil))
      ;; return in case of planner error
      (error () nil))))

(defun dot-id-character? (c)
  (assert (typep c 'character))
  (or (and (char>= c #\a) (char<= c #\z))
      (and (char>= c #\A) (char<= c #\Z))
      (and (char>= c #\0) (char<= c #\9))
      (char= c #\_)))

(defun numeric-character? (c)
  (assert (typep c 'character))
  (and (char>= c #\0) (char<= c #\9)))

(defun nextline-character? (c)
  (assert (typep c 'character))
  (or (char= c #\newline)
      (char= c #\return)
      (char= c #\linefeed)))

(defgeneric dot-id (id)
  (:documentation
   "Returns a string representation of ID that satisfies GraphViz dot's ID naming requirements.
   Namely, the string returned contains either alphanumeric characters or underscores,
   and does not start with a number.

   The current implementation replaces all non-alphanumeric/underscores
   with underscores and prepends an underscore to IDs beginning with a number."))

(defmethod dot-id (id)
  (dot-id (format nil "~a" id)))

(defmethod dot-id ((id symbol))
  (dot-id (symbol-name id)))

(defmethod dot-id ((id string))
  (let ((new-id (loop for c across id collect
                     (if (dot-id-character? c) c #\_))))
    (cond ((= 0 (length new-id))
           (concatenate 'string new-id))
          ((numeric-character? (elt new-id 0))
           (concatenate 'string '(#\_) new-id))
          (:otherwise
           (concatenate 'string new-id)))))

(defgeneric dot-label (label &key escape-nextline nextline-replacement)
  (:documentation
   "Returns a string representation of LABEL that satisfies GraphViz dot's label naming requirements.
    If ESCAPE-NEXTLINE is t, nextline characters are escaped with a backslash.
    Otherwise nextline characters are replaced with the NEXTLINE-REPLACEMENT character
    (default is nil)."))

(defmethod dot-label (label &key (escape-nextline nil) (nextline-replacement nil))
  (let ((new-label (loop for c across label nconc
                        (if (nextline-character? c)
                            (if escape-nextline (list #\\ c)
                                (if nextline-replacement
                                    (list nextline-replacement)
                                    nil))
                            (list c)))))
    (concatenate 'string new-label)))
