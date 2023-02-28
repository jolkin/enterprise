(uiop:define-package #:opsat-v3/ordering/state-theory/sv-info
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/ordering/utils)
  (:import-from #:odo)
  (:export :update-sv-info-table
           :add-constraints
           :translate-state-variable
           :translate-expression
           :baseline-next-ecsp-solution))

(in-package #:opsat-v3/ordering/state-theory/sv-info)

(setup-logger)

(defsection @opsat-v3-dev/ordering/state-theory/sv-info (:title "state vairble info"
                                                         :export-children t)
  (sv-info struct)
  (update-sv-info-table function)
  (add-constraints function)
  (translate-state-variable function)
  (transilate-expression function))


;; `STATE-VARIABLE-INFO`
(defstruct sv-info
  mapped-variable
  scoping-uniform-episodes
  scoping-constant-episodes)

(defun update-sv-info-table (add-or-delete? episodes sv-info-table episode-table)
  ;; (format t "~%Update SV-Info-Table! - ~A ~A!" add-or-delete? episodes)
  (loop
     :for episode-name :in episodes
     :for episode := (gethash episode-name episode-table)
     :for scope := (loop :with tmp
                         :for sc :in (odo:over-all-constraints episode)
                         :do (setf tmp (union tmp (odo:scope (odo:expression sc))))
                         :finally (return tmp))
     :do
     ;; (format t "~%Scope:~A" scope)
     (loop
       :for state-var :in scope
       :for info := (gethash state-var sv-info-table)
       :do
        ;; If no `SV-INFO` is created, initailize
        (unless info
          ;; (format t "~%---- INFO added:~A" (odo:name state-var))
          (setf info (make-sv-info :mapped-variable (translate-state-variable state-var))))

        ;; Add info wrt added episodes
        (when (equal :add add-or-delete?)
          ;; Mark `EPISODE`'s name into `STATE-VARIABLE`'s `SV-INFO`
          (push episode (sv-info-scoping-uniform-episodes info))
          ;; (cond
          ;;   ((uniform-episode-p episode)
          ;;    (push episode (sv-info-scoping-uniform-episodes info)))
          ;;   ((constant-episode-p episode)
          ;;    (push episode (sv-info-scoping-constant-episodes info)))
          ;;   (t (error "`EPISODE TYPE` can only be either `UNIFORM` or `CONSTANT`")))
          t)

        ;; Remove info wrt deleted episodes
          (when (equal :delete add-or-delete?)
            (setf (sv-info-scoping-uniform-episodes info)
                   (remove episode (sv-info-scoping-uniform-episodes info)))
          ;; (cond
          ;;   ((uniform-episode-p episode)
          ;;    (setf (sv-info-scoping-uniform-episodes info)
          ;;          (remove episode (sv-info-scoping-uniform-episodes info))))
          ;;   ((constant-episode-p episode)
          ;;    (setf (sv-info-scoping-constant-episodes info)
          ;;          (remove episode (sv-info-scoping-constant-episodes info))))
          ;;   (t (error "`EPISODE TYPE` can only be either `UNIFORM` or `CONSTANT`")))
          t)

        ;; Update sv-info-table
        (setf (gethash state-var sv-info-table) info)

        ;; If this state-var is not scoped by any episode, it should be deleted.
        (unless (or (sv-info-scoping-constant-episodes info)
                    (sv-info-scoping-uniform-episodes info))
          ;; (format t "~%---- INFO Removed:~A" (odo:name state-var))
          (remhash state-var sv-info-table))))
  sv-info-table)

(defun add-constraints (chosen-episode-list sv-info-table  csp episode-table)
  ;; Make constraints incrementally for each piece
  (loop
    :for episode-name :in chosen-episode-list
    :for episode := (gethash episode-name episode-table)
    :for state-constraints := (odo:over-all-constraints episode)
    :do
       (loop
         :for state-constraint :in state-constraints
         :for expression := (odo:expression state-constraint)
         :do
            (odo:add-constraint! csp
                             (odo:make-constraint (translate-expression expression sv-info-table))))))

(defun translate-state-variable (state-variable)
  ;; Translate `STATE VARIABLE` into `VARIABLE` with the same `DOMAIN`
  (let* ((sv-name (odo:name state-variable))
         (domain (odo:range state-variable)))
    (cond
      ((odo:real-domain-p domain)
       (assert (equal 1 (length (odo:range-list domain))))
       (odo:make-variable (odo:make-real-domain :min (odo:min-val domain) :max (odo:max-val domain))
                            :name (gensym (uiop:standard-case-symbol-name (format nil "~A-" sv-name)))))
      ((odo:discrete-domain-p domain)
       (odo:make-variable (odo:make-enumerated-domain :members (odo:value-list domain))
                            :name (gensym (uiop:standard-case-symbol-name (format nil "~A-" sv-name)))))
      (t (error "State variable is not supported.")))))

(defun translate-expression (expr table)
  ;; Translate `PREDICATE` and `PREDICATE-PROPERTY-LIST` by replacing
  ;; `STATE VARIABLE`s with `VARIABLE`s.

  (let* (new-expr)
    (cond
      ((and (not (odo:application-expression-p expr))
            (listp expr))
       (setf new-expr (mapcar #'(lambda (arg) (translate-expression arg table)) expr)))
      ((and (not (odo:application-expression-p expr))
            (numberp expr))
       (setf new-expr expr))
      ((odo:state-variable-p (odo:operator expr))
       (setf new-expr (sv-info-mapped-variable (gethash (odo:operator expr) table))))
      (t
       (let* ((args (odo:arguments expr))
              (new-args (mapcar #'(lambda (arg) (translate-expression arg table)) args)))
         ; (format t "--- ~% New Args: ~A ~%" new-args)
         (setf new-expr (apply #'funcall (concat-lists (list (odo:operator expr)) new-args))))))
    ;; (format t "--- ~% ~A ~%" expr)
    ;; (format t "--- ~% ~A ~%" new-expr)
    new-expr))


(defun concat-lists (seq1 seq2)
  (if (null seq1)
      seq2
      (cons (car seq1) (concat-lists (cdr seq1) seq2))))
