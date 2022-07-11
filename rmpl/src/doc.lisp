;;;; Documentation framework for RMPL.

(uiop:define-package #:rmpl/doc
    (:use #:cl
          #:alexandria)
  (:shadow #:defsection)
  ;; These are symbols also defined by mgl-pax.
  (:export #:defsection
           #:macro
           #:section
           #:structure-accessor
           #:reader
           #:accessor)
  ;; These are symbols directly from this package.
  (:export #:@rmpl
           #:@rmpl-dev
           #:@rmpl/lang
           #:@rmpl/lib
           #:update-html))

(in-package #:rmpl/doc)

(defvar *sections* nil
  "All sections of the RMPL manual. We store the defsection forms verbatim so
that we can generate documentation for them whenever mgl-pax is loaded.")

(defun extract-symbols (entries)
  (remove nil (mapcar #'(lambda (x) (if (listp x) (first x) nil))
                      entries)))

(defun extract-sections (entries)
  (flet ((maybe-section (entry)
           (when (and (listp entry)
                      (eql 'section (second entry)))
             (first entry)))
         (maybe-symbol (entry)
           (when (and (listp entry)
                      (not (eql 'section (second entry))))
             (first entry))))
    (list (delete nil (mapcar #'maybe-section entries))
          (delete nil (mapcar #'maybe-symbol entries)))))

(defun section-sections (name)
  (first (extract-sections (assoc-value *sections* name))))

(defun section-symbols (name)
  (second (extract-sections (assoc-value *sections* name))))

(defun export-section (name &optional (package *package*))
  (dolist (s (section-symbols name))
    (import s package)
    (export s package))
  (dolist (s (section-sections name))
    (export-section s package))
  (values))

(defmacro defsection (name (&key title (export t)
                                 export-children
                                 (package *package*))
                      &body entries)
  `(progn
     (setf (assoc-value *sections* ',name) '((:title ,title
                                              :package ,package)
                                             ,@entries))
     ,(when export
        (let ((syms (extract-symbols entries)))
          `(export ',(list* name syms))))
     ,(when export-children
        `(export-section ',name))
     ',name))

(defparameter *rmpl-doc-resources* '("jquery.min.js" "toc.min.js" "style.css"))

(defun update-html (&optional (directory (asdf:system-relative-pathname :rmpl "build/doc/")))
  (declare (special @rmpl @rmpl-dev @rmpl/lang @rmpl/lib))
  (if (uiop:find-package* :ql nil)
      (uiop:symbol-call :ql :quickload :rmpl/mgl-pax)
      (asdf:load-system :rmpl/mgl-pax))
  (dolist (section *sections*)
    (uiop:symbol-call :rmpl/mgl-pax :eval-defsection section))
  (unless (uiop:featurep :rmpl/no-doc)
    (setf directory (uiop:ensure-directory-pathname directory))
    (ensure-directories-exist directory)
    (dolist (f *rmpl-doc-resources*)
      (uiop:copy-file (asdf:system-relative-pathname :rmpl (concatenate 'string "src/doc/" f))
                      (merge-pathnames f directory)))
    (progv
        (list (uiop:find-symbol* :*document-uppercase-is-code* :mgl-pax)
              (uiop:find-symbol* :*definition-lists* :3bmd-definition-lists))
        (list nil t)
      (uiop:symbol-call :mgl-pax :document
                        @rmpl
                        :pages (loop for section in
                                                 (list ;;@rmpl-dev
                                                  ;;@rmpl/lang
                                          ;;@rmpl/lib
                                          @rmpl)
                                  collect (section-to-page-spec section directory))
                        :format :html))))

(defun section-to-filename (section directory)
  (merge-pathnames (format nil "~a.html"
                           (string-downcase (substitute #\- #\/ (subseq (symbol-name (uiop:symbol-call :mgl-pax :section-name section)) 1))))
                   directory))

(defun section-to-page-spec (section directory &key
                             (open-args '(:if-does-not-exist :create
                                          :if-exists :supersede
                                          :ensure-directories-exist t)))
  (flet ((header (title stream)
           (html-header stream :title title
                        :stylesheet "style.css" :charset "UTF-8"))
         (footer (stream)
           (html-footer stream)))
    `(:objects
      (,section)
      :output (,(section-to-filename section directory) ,@open-args)
      :header-fn ,(lambda (stream)
                    (header (uiop:symbol-call :mgl-pax :section-title section) stream))
      :footer-fn ,#'footer)))

(defun html-header (stream &key title stylesheet (charset "UTF-8")
                    link-to-pax-world-p)
  (format
   stream
   "<!DOCTYPE html>~%~
   <html xmlns='http://www.w3.org/1999/xhtml' xml:lang='en' lang='en'>~%~
   <head>~%~
   ~@[<title>~A</title>~]~%~
   ~@[<link type='text/css' href='~A' rel='stylesheet'/>~]~%~
   ~@[<meta http-equiv=\"Content-Type\" ~
            content=\"text/html; ~
            charset=~A\"/>~]~%~
   <script src=\"jquery.min.js\"></script>~%~
   <script src=\"toc.min.js\"></script>~%~
   <script type=\"text/x-mathjax-config\">
     MathJax.Hub.Config({
       tex2jax: {
         inlineMath: [['$','$']],
         processEscapes: true
       },
       TeX: {
         extensions: [\"AMSmath.js\"]
       }
     });
   </script>
   <script type=\"text/javascript\" src=\"https://cdn.mathjax.org/mathjax/latest/MathJax.js?config=TeX-AMS_HTML\"></script>
   </head>~%~
   <body>~%~
   <div id=\"content-container\">~%~
     <div id=\"toc\">~%~
       ~:[~;<div id=\"toc-header\"><ul><li><a href=\"index.html\">~
            PAX World</a></li></ul></div>~%~]~
       <div id=\"page-toc\">~%~
       </div>~%~
       <div id=\"toc-footer\">~
         <ul><li><a href=\"https://github.com/melisgl/mgl-pax\">[generated ~
             by MGL-PAX]</a></li></ul>~
       </div>~%~
     </div>~%~
     <div id=\"content\">~%"
   title stylesheet charset link-to-pax-world-p))

(defun html-footer (stream)
  (format
   stream
   "  </div>~%~
   </div>~%~
   <script>$('#page-toc').toc(~A);</script>~
   </body>~%</html>~%"
   (toc-options)))

(defun toc-options ()
  (format nil "{'selectors': '~{~A~^,~}'}"
          (loop for i upfrom 1 upto (1+ (symbol-value (uiop:find-symbol* :*document-max-table-of-contents-level* :mgl-pax)))
                collect (format nil "h~S" i))))
