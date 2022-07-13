;;;; Support for dealing with semver strings

(in-package #:mtk-asdf)

(defun split-semver-string (version-string)
  "Given a semver string, split it into its three basic components: the core
segment, the pre-release segment, and the build segment. Returns the three
components in a list. If the component is missing from the string, it returns
nil."
  (let ((pre-release-separator-position (position #\- version-string))
        (build-separator-position (position #\+ version-string)))
    ;; If the pre-release and build separators both exist and the former comes
    ;; after the latter, treat the former as not existing.
    (when (and (not (null pre-release-separator-position))
               (not (null build-separator-position))
               (> pre-release-separator-position build-separator-position))
      (setf pre-release-separator-position nil))

    (list
     ;; The core segment
     (subseq version-string 0 (or pre-release-separator-position
                                  build-separator-position))
     ;; The pre-release segment
     (when (not (null pre-release-separator-position))
       (subseq version-string (1+ pre-release-separator-position)
               build-separator-position))
     ;; The build segment
     (when (not (null build-separator-position))
       (subseq version-string (1+ build-separator-position))))))

(defun parse-semver-string (version-string)
  ""
  (destructuring-bind (core-segment pre-release-segment build-segment)
      (split-semver-string version-string)
    (list
     (mapcar #'parse-integer (uiop:split-string core-segment :separator '(#\.)))
     (mapcar (lambda (x)
               (or (ignore-errors (parse-integer x))
                   x))
             (uiop:split-string pre-release-segment :separator '(#\.)))
     build-segment)))

(defun semver-core-< (core-1 core-2)
  (uiop:lexicographic< '< core-1 core-2))

(defun semver-core-= (core-1 core-2)
  (equal core-1 core-2))

(defun semver-pre-release-< (pre-release-1 pre-release-2)
  (flet ((identifier< (id-1 id-2)
           (cond
             ((and (integerp id-1) (integerp id-2))
              (< id-1 id-2))
             ((integerp id-1)
              t)
             ((integerp id-2)
              nil)
             (t
              (string< id-1 id-2)))))
    (or
     (and (not (null pre-release-1)) (null pre-release-2))
     (uiop:lexicographic< #'identifier< pre-release-1 pre-release-2))))

(defun semver-pre-release-= (pre-release-1 pre-release-2)
  (equal pre-release-1 pre-release-2))

(defgeneric semver< (version-1 version-2))

(defmethod semver< ((version-1 string) version-2)
  (semver< (parse-semver-string version-1) version-2))

(defmethod semver< (version-1 (version-2 string))
  (semver< version-1 (parse-semver-string version-2)))

(defmethod semver< ((version-1 list) (version-2 list))
  (destructuring-bind (core-1 pre-release-1 build-1) version-1
    (declare (ignore build-1))
    (destructuring-bind (core-2 pre-release-2 build-2) version-2
      (declare (ignore build-2))
      (or
       (semver-core-< core-1 core-2)
       (and (semver-core-= core-1 core-2)
            (semver-pre-release-< pre-release-1 pre-release-2))))))

(defgeneric semver= (version-1 version-2))

(defmethod semver= ((version-1 string) version-2)
  (semver= (parse-semver-string version-1) version-2))

(defmethod semver= (version-1 (version-2 string))
  (semver= version-1 (parse-semver-string version-2)))

(defmethod semver= ((version-1 list) (version-2 list))
  (destructuring-bind (core-1 pre-release-1 build-1) version-1
    (declare (ignore build-1))
    (destructuring-bind (core-2 pre-release-2 build-2) version-2
      (declare (ignore build-2))
      (and (semver-core-= core-1 core-2)
           (semver-pre-release-= pre-release-1 pre-release-2)))))

(defun semver<= (version-1 version-2)
  (not (semver< version-2 version-1)))
