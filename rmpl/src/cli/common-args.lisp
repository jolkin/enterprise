;;;; CLI common arguments

(uiop:define-package #:rmpl/cli/common-args
    (:use #:cl)
  (:import-from #:adopt)
  (:export #:*group-common*
           #:*option-context*
           #:*option-help*
           #:*option-local*
           #:*option-yes*
           #:*option-verbose*))

(in-package #:rmpl/cli/common-args)

(defparameter *option-help*
  (adopt:make-option :help
                     :long "help"
                     :help "Display help and exit"
                     :reduce (constantly t)))

(defparameter *option-verbose*
  (adopt:make-option :cli-config-log-level
                     :long "verbose"
                     :short #\V
                     :help "Increase verbosity of output. Can be specified multiple times."
                     :initial-value 0
                     :reduce #'1+))

(defparameter *group-common*
  (adopt:make-group :common
                    :title "Common"
                    :help "Options common to all CLPM operations"
                    :options (list *option-help*
                                   *option-verbose*)))
