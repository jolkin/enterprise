;;; Authors:
;;;   David Wang


(in-package #:make-dependency-diagram)

;; WORKING CODE FOR GETTING SYSTEM DEPENDENCIES FROM OLDER VERSIONS OF ASDF...
;; THE FOLLOWING CODE IS SLOWER, BUT PERHAPS MORE RELIABLE.

;; (defun get-all-system-dependencies (system-name &optional (visited-systems (list (list))))
;;   "Returns a list of lists representing all of the systems in the depedency tree of SYSTEM-NAME.
;;    The first element in each component list is the parent system.
;;    The remaining elements are its children systems.
;;    SYSTEM-NAME can be anything that the function (asdf:find-system) will take.
;;    VISITED-SYSTEMS is a list of systems whose dependencies have already been expanded.
;;      In order to ensure the same list is accessible in all recursive calls, the actual
;;      list is nested in another list. i.e.: '((visited-system1 visited-system2 ...))"
;;   (let ((system (find-system system-name))
;;         (system-deps (mapcan #'(lambda (record)
;;                                  (destructuring-bind (op &rest systems) record
;;                                    (declare (ignore op))
;;                                    (copy-list systems)))
;;                              (asdf:component-depends-on 'asdf:load-op system-name))))
;;     ;; clean up the list of system dependencies
;;     ;; remove dependencies that are not systems
;;     (setf system-deps (delete-if-not (lambda (dep) (and (typep dep 'asdf:system) (not (eq dep system)))) system-deps))
;;     ;; remove duplicate dependencies
;;     (setf system-deps (delete-duplicates system-deps))
;;     ;; add the current system to the set of visited systems.
;;     (push system (first visited-systems))
;;     ;; add the current system and its dependencies to...
;;     (append (list (cons system system-deps))
;;             ;; a list of child system dependencies.
;;             (mapcan (lambda (dep) (unless (member dep (first visited-systems))
;;                                     (get-all-system-dependencies dep visited-systems)))
;;                     system-deps))
;;     ))

;; NEWER CODE FOR GETTING SYSTEM DEPENDENCIES FROM ASDF...
;; FASTER, BUT COULD BE MORE BRITTLE THAN THE CODE ABOVE.
;; Uses a "hack" to get the system from dependencies written as (:VERSION SYSTEM-NAME 0.01).

(defun get-all-system-dependencies (system-name &optional (visited-systems (list (list))))
  "Returns a list of lists representing all of the systems in the depedency tree of SYSTEM-NAME.
   The first element in each component list is the parent system.
   The remaining elements are its children systems.
   SYSTEM-NAME can be anything that the function (asdf:find-system) will take.
   VISITED-SYSTEMS is a list of systems whose dependencies have already been expanded.
     In order to ensure the same list is accessible in all recursive calls, the actual
     list is nested in another list. i.e.: '((visited-system1 visited-system2 ...))"
  (flet ((find-system-mod (system-name)
           (cond ( ;; (:version simple-component-name version-specifier)
                  (and (listp system-name) (eql (first system-name) :version))
                  (asdf:find-system (second system-name)))
                 (:otherwise (asdf:find-system system-name)))))
    (let* ((system (find-system system-name))
           (system-deps (mapcar #'find-system-mod (component-load-dependencies system))))
      ;; add the current system to the set of visited systems.
      (push system (first visited-systems))
      ;; add the current system and its dependencies to...
      (append (list (cons system system-deps))
              ;; a list of child system dependencies.
              (mapcan (lambda (dep) (unless (member dep (first visited-systems))
                                      (get-all-system-dependencies dep visited-systems)))
                      system-deps)))))

(defun component-load-dependencies-as-components (component)
  "Given an ASDF COMPONENT, returns a list of ASDF component objects that must be loaded before COMPONENT is loaded.
  This function behaves almost identically to ASDF's (component-load-dependencies) method except for it
  returns component objects instead of just the string names of those components."
  (let ((component-asdf-deps (mapcan #'(lambda (record)
                                         (destructuring-bind (op &rest systems) record
                                           (when (typep op 'asdf:load-op)
                                             (copy-list systems))))
                                     (asdf:component-depends-on 'asdf:load-op component))))
    ;; remove duplicate dependencies
    (delete-duplicates component-asdf-deps :test #'eq)))

(defun get-all-source-dependencies (component &optional (visited-comps (list (list))))
  "Given an ASDF COMPONENT, returns a list of lists.
   Each low-level list starts with the child-component
   and is followed by components that child-component depends on."
  (mapcan (lambda (dep)
            ;; Check if we have already visited this component.
            ;; If not, add the current component to the set of visited components.
            (unless (member dep (first visited-comps))
              (push dep (first visited-comps))
              ;; add the dependencies
              (typecase dep
                (;; an asdf file component only returns the other files and modules it depends on.
                 asdf:file-component
                 (list (cons dep (component-load-dependencies-as-components dep))))
                (;; an asdf module will return both its children and things it depends on as load dependencies
                 ;; we subtract the children dependencies.
                 asdf:module
                 (let ((load-deps (component-load-dependencies-as-components dep))
                       (child-deps (component-children dep)))
                   (loop for child-dep in child-deps do
                        (setf load-deps (delete child-dep load-deps)))
                   ;; return only load dependencies without internal children components
                   (cons (cons dep load-deps) (get-all-source-dependencies dep visited-comps))))
                (otherwise
                 (error "unsupported asdf dependency-type: ~a" dep)))))
          (component-children component)))
