;;;; RMPL version definitions

(uiop:define-package #:rmpl/version
    (:use #:cl
          #:rmpl/doc))

(in-package #:rmpl/version)

(defsection @rmpl/version (:title "Version")
  (version function)
  (version-string function))

(defsection @rmpl-dev/version (:title "Version")
  (freeze-version function)
  (thaw-version function))


;; NOTE: If this form changes position in this file you *must* update any .asd
;; files that reference it as well.
;;
;; This must be three, dot-separated numbers as it is used for ASDF, which has
;; no concept of semver or anything more fancy than this.
(defparameter *base-version* "0.2.0"
  "The base version number for the library.")

(defparameter *prerelease-prefix* '(0)
  "If non-NIL, this is prepended to the prerelease section of the version.")

(defparameter *git-default-branch* "master")

(defparameter *frozen-version* nil)

(defun git-exists-p ()
  "Returns T iff git exists and we've been loaded from a git repo."
  (ignore-errors
   (uiop:run-program '("git" "--version"))
   (git '("describe" "--tags"))
   t))

(defun git (args &rest keys)
  (uiop:with-current-directory ((asdf:system-source-directory :rmpl))
    (apply #'uiop:run-program
           `("git" ,@args)
           keys)))

(defun get-git-branch ()
  (or
   (ignore-errors
    (git '("symbolic-ref" "--short" "HEAD")
         :output '(:string :stripped t)))
   "HEAD"))

(defun get-git-commit ()
  (git '("rev-parse" "--short" "HEAD")
       :output '(:string :stripped t)))

(defun get-git-dirty-p ()
  (not (zerop (nth-value 2
                         (git '("diff-index" "--quiet" "HEAD")
                              :ignore-error-status t)))))

(defun get-git-describe (&optional ref)
  (uiop:split-string
   (git `("describe" "--tags" "--match" "v*" ,@(when ref (list ref)))
        :output '(:string :stripped t))
   :max 3
   :separator '(#\-)))

(defun get-git-common-ancestor ()
  (git '("merge-base" "HEAD" "master")
       :output '(:string :stripped t)))

(defun get-git-distance-from-master ()
  (parse-integer (git '("rev-list" "--count" "HEAD" "--not" "master")
                      :output '(:string :stripped t))))

(defun get-git-tag-p ()
  (zerop (nth-value 2
                    (git '("describe" "--tags" "--exact-match" "HEAD")
                         :ignore-error-status t))))

(defun base-version-list ()
  (uiop:parse-version *base-version*))

(defun version (&key ignore-frozen)
  "Returns three ~VALUES~ describing the version of this library in a manner
suitable for semantic version strings/comparison.

The first value is a list of integers describing the version.

The second value is a list of integers and/or strings describing the prerelease
category.

The third value is a string or NIL containing the build metadata."
  (cond
    ((and *frozen-version*
          (not ignore-frozen))
     (values-list *frozen-version*))
    ((git-exists-p)
     (let ((git-branch (get-git-branch))
           (git-describe (get-git-describe))
           (git-dirty-p (get-git-dirty-p)))
       (if (get-git-tag-p)
           ;; This is a tagged version, just return the base version number.
           (base-version-list)
           (if (equal git-branch *git-default-branch*)
               (values
                (base-version-list)
                (append *prerelease-prefix* (list (parse-integer (second git-describe))))
                (uiop:strcat (third git-describe) (when git-dirty-p "-dirty")))
               (let* ((ancestor (get-git-common-ancestor))
                      (ancestor-describe (get-git-describe ancestor))
                      (distance-from-master (get-git-distance-from-master)))
                 (values
                  (base-version-list)
                  (append *prerelease-prefix* (list (parse-integer (second ancestor-describe))
                                                    0
                                                    git-branch
                                                    distance-from-master))
                  (uiop:strcat (third git-describe) (when git-dirty-p "-dirty"))))))))
    (t
     ;; We don't have git... Best we can currently do is return the base
     ;; version number.
     (base-version-list))))

(defun version-string (&key semver)
  "Return a single string representing the version of the library. If ~SEMVER~
is non-nil, the version string contains prerelease and build metadata."
  (multiple-value-bind (base prerelease build-meta)
      (version)
    (if semver
        (format nil "~{~A~^.~}~@[-~{~A~^.~}~]~@[+~A~]"
                base
                prerelease
                build-meta)
        (uiop:unparse-version base))))

(defun thaw-version ()
  (setf *frozen-version* nil))

(defun freeze-version (&optional (version-list (multiple-value-list (version :ignore-frozen t))))
  (setf *frozen-version* version-list))
