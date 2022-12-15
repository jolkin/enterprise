;;;; This file adds support for lazy loading MGL PAX, since it does not need to
;;;; actually be present in non-dev (and non-documentation-generating)
;;;; environments.

(uiop:define-package #:rmpl/mgl-pax
    (:use #:cl
          #:mgl-pax
          #:rmpl/declarations)
  (:import-from #:3bmd-definition-lists)
  (:import-from #:mgl-pax/full)
  (:reexport #:mgl-pax)
  (:export #:eval-defsection))

(in-package #:rmpl/mgl-pax)



;; * Evaling defsections

(defun eval-defsection (orig-section)
  (let ((section orig-section))
    (do-external-symbols (new-sym :mgl-pax)
      (setf section (subst-if new-sym (lambda (old-sym)
                                        (and (symbolp old-sym)
                                             (not (keywordp old-sym))
                                             (string-equal old-sym new-sym)))
                              section)))
    (eval `(defsection ,@section)))
  nil)


;; * RMPL Declarations

(40ants-doc/locatives/base::define-locative-type rmpl-declaration ()
  "Refers to a declaration.")

(defmethod locate-object (symbol (locative-type (eql 'rmpl-declaration))
                          locative-args)
  (make-reference symbol locative-type))

(defmethod locate-and-document (symbol (locative-type (eql 'rmpl-declaration))
                                locative-args stream)
  (mgl-pax:documenting-reference (stream :arglist (declaration-lambda-list symbol))
    (mgl-pax:document-docstring (mgl-pax:documentation* symbol 'rmpl-documentation) stream)))

(in-package :mgl-pax)

(defun org-to-markdown (org-string)
  (uiop:run-program '("pandoc" "-f" "org" "-t" "markdown-fenced_code_attributes")
                    :input (list org-string)
                    :output :string))

(defun massage-docstring (docstring &key (indentation "    "))
  (if *table-of-contents-stream*
      ;; The output is going to /dev/null and this is a costly
      ;; operation, skip it.
      ""
      (let ((docstring (org-to-markdown (strip-docstring-indentation docstring))))
        (prefix-lines indentation (codify-and-autolink docstring)))))


;;; 3bmd hacks:

;;; This looks like a bug in 3bmd.
(defmethod 3bmd-ext:print-md-tagged-element ((tag (eql '3bmd-definition-lists::definition-list)) stream rest)
  (3bmd-ext:print-tagged-element tag stream rest))
