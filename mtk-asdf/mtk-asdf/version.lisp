;;;; MTK version definitions

(in-package #:mtk-asdf)

;;; Application Version

(defun call-with-system-dir (thunk system)
  (uiop:with-current-directory ((uiop:pathname-directory-pathname (asdf:system-source-file system)))
    (funcall thunk)))

(defmacro with-system-dir ((system) &body body)
  `(call-with-system-dir (lambda () ,@body) ,system))

(defun mtk-git (args &rest keys)
  (apply #'uiop:run-program
         `("git" ,@args)
         keys))

(defun git-exists-p ()
  "Returns T iff git exists and is callable."
  (ignore-errors
   (uiop:run-program '("git" "--version"))
   (mtk-git '("describe"))
   t))

(defun get-git-branch ()
  (or
   (ignore-errors
    (mtk-git '("symbolic-ref" "--short" "HEAD")
             :output '(:string :stripped t)))
   "HEAD"))

(defun get-git-commit ()
  (mtk-git '("rev-parse" "--short" "HEAD")
           :output '(:string :stripped t)))

(defun get-git-dirty-p ()
  (not (zerop (nth-value 2
                         (mtk-git '("diff-index" "--quiet" "HEAD")
                                  :ignore-error-status t)))))

(defun get-git-describe (&optional ref)
  (uiop:split-string
   (mtk-git `("describe" "--tags" "--match" "v*" ,@(when ref (list ref)))
            :output '(:string :stripped t))
   :max 3
   :separator '(#\-)))

(defun get-git-common-ancestor ()
  (mtk-git '("merge-base" "HEAD" "origin/master")
           :output '(:string :stripped t)))

(defun get-git-distance-from-master ()
  (parse-integer (mtk-git '("rev-list" "--count" "HEAD" "--not" "origin/master")
                          :output '(:string :stripped t))))

(defun get-git-tag ()
  (multiple-value-bind (stdout stderr code)
      (mtk-git '("describe" "--tags" "--exact-match" "--match" "v*" "HEAD")
               :ignore-error-status t
               :output '(:string :stripped t))
    (declare (ignore stderr))
    (values (zerop code)
            stdout)))

(defmethod mtk-system-full-version ((system mtk-system))
  (with-system-dir (system)
    (when (git-exists-p)
      (let ((git-branch (get-git-branch))
            (git-describe (get-git-describe))
            (git-dirty-p (get-git-dirty-p)))
        (multiple-value-bind (git-tag-p git-tag) (get-git-tag)
          (if git-tag-p
              ;; This is a tagged version, just return the tag without a leading
              ;; v.
              (subseq git-tag 1)
              ;; Here's the fun part, assemble the entire version string.
              (let* ((base-version (slot-value system 'asdf:version))
                     ;; TODO: Add way to specify prerelease category.
                     (prerelease-category nil))
                (unless prerelease-category
                  (setf prerelease-category '(0)))
                (if (equal git-branch "master")
                    (format nil "~A-~{~A~^.~}.~A+~A~:[~;-dirty~]"
                            base-version
                            prerelease-category
                            (second git-describe)
                            (third git-describe)
                            git-dirty-p)
                    (let* ((ancestor (get-git-common-ancestor))
                           (ancestor-describe (get-git-describe ancestor))
                           (distance-from-master (get-git-distance-from-master)))
                      (format nil "~A-~{~A~^.~}.~A.0.~A.~A+~A~:[~;-dirty~]"
                              base-version prerelease-category
                              (second ancestor-describe)
                              git-branch
                              distance-from-master
                              (third git-describe)
                              git-dirty-p))))))))))
