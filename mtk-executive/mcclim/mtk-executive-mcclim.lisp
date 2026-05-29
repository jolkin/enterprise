(in-package #:mtk-executive-mcclim)

(defmethod exec:executive-goal-types ((executive (eql clim:*unsupplied-argument-marker*)))
  nil)

(clim:define-application-frame executive-app ()
  ((executives
    :initform nil)
   (context-frames
    :initform nil))
  (:pointer-documentation t)
  (:panes
   (app :application
        :display-function 'display-app
        :height 400
        :width 600)
   (int :interactor
        :height 200
        :width 600))
  (:layouts
   (default (clim:vertically ()
              app int))))

(clim:define-presentation-method clim:present
    (executive (type exec:executive) stream view &key)
  (print-unreadable-object (executive stream :type t)
    (format stream "~A" (exec:executive-name executive))))

(clim:define-presentation-method clim:accept
    ((type executive-class) stream view &key)
  (values (clim:completing-from-suggestions (stream)
            (dolist (class-name (exec:registered-executive-class-names))
              (clim:suggest (string class-name) class-name)))))

(defun display-app (frame pane)
  (let ((executives (slot-value frame 'executives)))
    (dolist (executive (reverse executives))
      (clim:present executive 'exec:executive :stream pane)
      (terpri pane))))

(define-executive-app-command (com-quit :name t) ()
  (clim:frame-exit clim:*application-frame*))

(define-executive-app-command (make-executive :name t) ((class-name 'executive-class))
  (let ((initargs (remove :clock (exec:class-initargs class-name)))
        (arg-list nil))
    (dolist (initarg initargs)
      (let ((type (exec:class-initarg-type class-name initarg)))
        (push (clim:accept type :prompt (format nil "Enter a ~A" initarg)
                                :additional-activation-gestures clim:*standard-activation-gestures*)
              arg-list)
        (push initarg arg-list)))
    (push (apply #'make-instance class-name arg-list)
          (slot-value clim:*application-frame* 'executives))))

(defun all-goal-types (executive)
  (let ((goal-types (exec:executive-goal-types executive)))
    (flet ((descend (class-name)
             (dolist (subclass (c2mop:class-direct-subclasses (find-class class-name)))
               (pushnew (class-name subclass) goal-types))))
      (loop
        (let ((old-classes goal-types))
          (dolist (class-name old-classes)
            (descend class-name))
          (when (equal old-classes goal-types)
            (return)))))
    goal-types))

(define-executive-app-command (make-context :name t) ((executive 'exec:executive)
                                                      (goal-type `(member ,@(all-goal-types executive))))
  (assert (eql goal-type 'exec:rmpl-files-control-program-goal))
  (let* ((pathname (let ((raw
                           (clim:accept 'pathname
                                        :prompt (format nil "Enter the pathname to the RMPL file (blank for file picker)"))))
                     (if (zerop (length (namestring raw)))
                         (select-file)
                         raw)))
         (function-name (clim:accept 'string
                                     :prompt "Enter the symbol name of the control program"))
         (goal (make-instance goal-type
                              :files (list pathname)
                              :function-designator function-name
                              :function-args nil)))
    (multiple-value-bind (context context-frame)
          (mtk-executive-mcclim/context-frame:make-context-and-frame executive goal)
        (declare (ignore context))
        (push context-frame (slot-value clim:*application-frame* 'context-frames))
      (clim-sys:make-process (lambda () (clim:run-frame-top-level context-frame))))))

(defun run-app ()
  (clim-sys:make-process
   (lambda ()
     (clim:run-frame-top-level (clim:make-application-frame 'executive-app)))))
