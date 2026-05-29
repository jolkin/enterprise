;;; Integration with Swank

(uiop:define-package #:rmpl/swank
    (:use #:cl
          #:alexandria
          #:rmpl/doc
          #:rmpl/load)
  (:import-from #:swank
                #:*compile-file-for-emacs-hook*
                #:swank-compile-file*))

(in-package #:rmpl/swank)

(defsection @rmpl/swank (:title "Swank Integration")
  (enable-swank-integration function)
  (disable-swank-integration function))

(defun rmpl-swank-compile-hook (pathname load-p &rest options)
  (when (equal (pathname-type pathname) "rmpl")
    (with-load-dynamic-context ()
      (apply 'swank-compile-file* pathname load-p options))))

(defun enable-swank-integration ()
  (pushnew 'rmpl-swank-compile-hook *compile-file-for-emacs-hook*))

(defun disable-swank-integration ()
  (removef *compile-file-for-emacs-hook* 'rmpl-swank-compile-hook))

(enable-swank-integration)
