
(in-package #:example-exec-system)

(defun print-help (&key (stream t))
  (format stream
          "USAGE
   example-system
   example-system -h
   example-system --help

DESCRIPTION
   Runs an executable of an example system that prints Hello World.

OPTIONS
   -h  --help
       Print this help message.
"))
