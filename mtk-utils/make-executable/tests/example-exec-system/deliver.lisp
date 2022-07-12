;; TO BUILD AN EXECUTABLE (using AllegroCL):
;; 1.) load the package to which this deliver.lisp file belongs
;;     >> (asdf:load-system 'tburton)
;; 2.) Decide which function you want to execute below, and modify its parameters accordingly.
;; 3.) Save this file.
;; 4.) Load this file.
;;     * If you are using emacs with slime: Open this file in emacs.
;;       Make sure it is selected by clicking on it (active).
;;       Then use the keyboard commands  Ctrl-c, Ctrl-k to compile the file.
;;     * If on a REPL:
;;       >> (load (mars-pathname "tburton/deliver.lisp"))
;; 5.) On the REPL, evaluate the function you are interested in. i.e.:
;;     >> (tburton::deliver-win)
;;     >> (tburton::deliver-source)
;; Note: There is no cross-compilation capability.
;;   (deliver-win) must be evaluated within common-lisp on a windows machine.
;;   (deliver-linux64) must be evaluated within common-lisp on a linux 64 bit machine.

;; GENERIC INSTRUCTIONS FOR DELIVER.LISP
;; TO BUILD AN EXECUTABLE (using AllegroCL):
;; 1.) load the package to which this deliver.lisp file belongs
;;     >> (asdf:load-system 'this-package-name)
;; 2.) Decide which function you want to execute below, and modify its parameters accordingly.
;; 3.) Save this file.
;; 4.) Load this file.
;;     * If you are using emacs with slime: Open this file in emacs.
;;       Make sure it is selected by clicking on it (active).
;;       Then use the keyboard commands  Ctrl-c, Ctrl-k to compile the file.
;;     * If on a REPL:
;;       >> (load "String with the absolute path to this file.lisp")
;; 5.) On the REPL, evaluate the function you are interested in. i.e.:
;;     >> (this-package-name::deliver-win)
;;     >> (this-package-name::deliver-source)
;; Note: There is no cross-compilation capability.
;;   (deliver-win) must be evaluated within common-lisp on a windows machine.
;;   (deliver-linux64) must be evaluated within common-lisp on a linux 64 bit machine.

(in-package #:example-exec-system)

(eval-when (:compile-toplevel :load-toplevel :execute)
           (asdf:load-system 'make-executable))

(defun deliver-win ()
  (let (;; PARAMETERS YOU SHOULD SET!
        (;; The name of the executable you wish to build.
         exec-name "example-exec.exe")
        (;; The path where all the of the binaries should be put.
         exec-path (asdf:system-relative-pathname 'example-exec-system "bin/windows/"))
        (;; The symbolic name of the main function
         exec-func 'example-exec-system::example-main)
        (;; The main package name
         exec-pkg 'example-exec-system)
        ;; PARAMETERS YOU SHOULD NOT TOUCH!
        (closopt-fasl (asdf:system-relative-pathname 'example-exec-system "closopt.fasl")))

    ;; Build the executable
    (make-executable:make-executable-from-asdf
     exec-name
     exec-path
     exec-func
     :include-list (append '(:process :asdf)
                           `(,exec-pkg)
                           (if (probe-file closopt-fasl)
                               '(:trace :constructor :foreign closopt-fasl)
                             '()))
     ;; :lisp-heap-start "1000m"
     ;; :aclmalloc-heap-start "4000m"
     :debug-build nil)))

(defun deliver-linux64 ()
  (let (;; PARAMETERS YOU SHOULD SET!
        (;; The name of the executable you wish to build.
         exec-name "example-exec")
        (;; The path where all the of the binaries should be put.
         exec-path (asdf:system-relative-pathname 'example-exec-system "bin/linux64/"))
        (;; The symbolic name of the main function
         exec-func 'example-exec-system::example-main)
        (;; The main package name
         exec-pkg 'example-exec-system)
        ;; PARAMETERS YOU SHOULD NOT TOUCH!
        (closopt-fasl (asdf:system-relative-pathname 'example-exec-system "closopt.fasl")))

    ;; Build the executable
    (make-executable:make-executable-from-asdf
     exec-name
     exec-path
     exec-func
     :include-list (append '(:asdf)
                           `(,exec-pkg)
                           (if (probe-file closopt-fasl)
                               '(:trace :constructor :foreign closopt-fasl)
                             '()))
     ;; :lisp-heap-start "1000m"
     ;; :aclmalloc-heap-start "4000m"
     :debug-build nil)))

(defun deliver-source ()
  ;; PARAMETERS YOU SHOULD SET!
  (let ((;; The path where all of the source files should be copied to.
         src-path (asdf:system-relative-pathname "src/"))
        (;;Path to your common lisp init file -
         ;; the file that is loaded and executed
         ;; automatically by your running lisp instance.
         init-path #+linux "~/clinit.cl"
                   #+mswindows "C:/Users/David Wang/clinit.cl"))

    ;; Build the executable
    (make-executable:make-source-folder src-path 'tburton :include-make-executable t :verbose t)
    ;; copy the deliver file
    (make-executable:copy-file-to-source-folder (asdf:system-relative-pathname 'example-exec-system "deliver.lisp") src-path)
    ;; copy the clinit.cl file
    (make-executable:copy-file-to-source-folder init-path src-path :keep-pathname-function #'make-executable:default-keep-pathname)))
