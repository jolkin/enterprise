;;; -*- Mode:Common-Lisp; Package:mtk-utils; Base:10 -*-

;;;; Copyright (c) 2009-2011 Massachusetts Institute of Technology

;;;; This software may not be redistributed, and can only be retained and used
;;;; with the explicit written consent of the author, subject to the following
;;;; conditions:

;;;; The above copyright notice and this permission notice shall be included in
;;;; all copies or substantial portions of the Software.

;;;; This software may only be used for non-commercial, non-profit, research
;;;; activities.

;;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESSED
;;;; OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;;;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
;;;; THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;;;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
;;;; FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
;;;; DEALINGS IN THE SOFTWARE.

;;;; Authors:
;;;;   David C. Wang, Brian C. Williams, Henri Badaro

(in-package :mtk-utils)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;  Debugging Related functions
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;
;;;  Evaluating expressions only when debugging
;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; These functions are only used by the files:
;; ./ISAT/unit-propagation.lisp: (debug-progn (check-new-old-support!
;; ./ITC/Old/unit-propagation.lisp: (debug-progn (check-new-old-support!
;; These files will need to be updated

;; (defvar *debug* nil
;;   "This variable controls whether or not the system is built for
;;    debugging.  This variable is expected to be NIL during normal
;;    operation."
;;   )

;; ;; USED!
;; (defmacro debug-progn (&rest body)

;;   " Only evaluate expression when debuggging is turn on."

;;   `(when *debug* ,@body))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; General Debug Printing
;; Note: The methods in this section are deprecated.
;;       The system specific methods should be used.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar *debug-print-p* nil

  "This variable controls whether or not DEBUG-PRINT prints anything.
   DEBUG-PRINT prints only if this variable is non-NIL.")

(defmacro debug-print-progn (&rest body)

  "Evaluates BODY iff DEBUG-PRINT is set on."

  `(when *debug-print-p* ,@body))

(defun debug-print (stream format-string &rest args)

  "This function prints out FORMAT-STRING with ARGS to STREAM,
   only if debug-print is on.  It behaves exactly like FORMAT,
   and is provided as a way of turning off printing."

;;; (declare (ignore stream))
  (when *debug-print-p*
    (format
     stream
     ;; log:*rax-log*
     "~&;; ~a ~%" (apply #'format nil  format-string args))))

(defun debug-print-on ()

  "Turns debug printing on."

  (setq *debug-print-p* 't))

(defun debug-print-off ()

  "Turns debug printing off."

  (setq *debug-print-p* 'nil))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  System Specific Debug Printing
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass system-debug-data ()
  ((level
    :type integer
    :initform nil
    :initarg :level
    :accessor debug-level
    :documentation "Indicates the highest debug level to be used.
                    negative - always enable debug-print
                    0        - disable all debug-print
                    positive - enable debug-print if it has level <= positive.")
   (log-stream
    :type stream
    :initform t
    :initarg :log-stream
    :accessor debug-log-stream
    :documentation "The stream to use for logging information")
   (use-time
    :type t
    :initform nil
    :initarg :use-time
    :accessor debug-use-time
    :documentation "Whether or not to display time elapsed. values: NIL, T")))

(defvar *debug-print-systems* (make-hash-table :test #'eql)
  "Hash table that stores debug information for each system.
   Maps the system name (typically a symbol) to the
   system-debug-data object for that system.")


(defun debug-print-systems ()
  "Returns the list of systems that can be
   traced by debug-print."
  (loop for k being the hash-keys in *debug-print-systems*
     collect k))

(defun declare-debug-system! (system-name
                              &key
                              (level nil print-level-supplied-p)
                              (log t log-supplied-p)
                              (use-time nil use-time-supplied-p))
  "Specifies SYSTEM-NAME is a valid system-name to be used in debug printing.
  LEVEL - The debugging level. Can be NIL, T, or an integer.
          NIL means no debugging functions will be executed.
          T means all debugging functions will be executed.
          An integer value identifies the highest level
            debugging function that will be executed.
            i.e. Any debug function that uses a level <= the LEVEL value
            declared here will be executed.
  LOG - Is the destination stream or file to which the debugging
        information should be logged.
  USE-TIME - Whether a time should be printed infront of each debug-print statement.
             Can be NIL or T. T means TIME will be used. NIL means TIME will not be used."
  (let ((level (cond ((not print-level-supplied-p) 0)
                     ((integerp level) level)
                     ((eql t level) -1)
                     (:otherwise 0)))
        (log (cond ((not log-supplied-p) t)
                   (:otherwise log)))
        (use-time (cond ((not use-time-supplied-p) nil)
                        (:otherwise use-time))))
    (setf (gethash system-name *debug-print-systems*)
          (make-instance 'system-debug-data
                         :level level
                         :log log
                         :use-time use-time))))

(defmacro declare-debug-print-system! (&rest args)
  "Specifies SYSTEM-NAME is a valid system-name to be used in debug printing.
  This macro is an alias for the newer function declare-debug-system!."
  `(declare-debug-system ,@args))

(defun check-valid-debug-print-system (system-name)

  "Returns True iff SYSTEM-NAME is defined as a
   system for debug print.  Prints a warning if
   SYSTEM-NAME is not valid."

  (cond ((member system-name *debug-print-systems*)
         t)
        (:otherwise
         (format t "~%~a is not a valid debug-print-name, ~
                    use one of ~a."
                 system-name  (debug-print-systems))
         nil)))

(defun debug-progn-on-for? (system-name)

  "Returns true if debug-progn is enabled-for SYSTEM-NAME."

  (member system-name *debug-progn-on-for*))

(defun debug-print-on-for? (system-name)

  "Returns true if debug-print is enabled-for SYSTEM-NAME."

  (member system-name *debug-print-on-for*))

(defmacro debug-progn-for (system-name &rest body)

  "Evaluates BODY iff debug-progn is on for SYSTEM-NAME."

  `(when (debug-progn-on-for? ,system-name) ,@body))

(defmacro debug-print-progn-for (system-name &rest body)

  "Evaluates BODY iff debug-print is on for SYSTEM-NAME."

  `(when (debug-print-on-for? ,system-name) ,@body))

;;; Check:
;;; o Using apply or funcall, below both work.  Confirm which is
;;;   more efficient.
;;;     I think both are equivalent please check - Henri Badaro.
(defmacro debug-print-for (system-name stream format-string &rest args)

  "Prints out FORMAT-STRING with ARGS to STREAM for SYSTEM-NAME
   iff debug-print is on for SYSTEM-NAME.

   Behaves exactly like FORMAT, except that printing
   is turned off unless debug-print is enabled for SYSTEM-NAME."

;;; (declare (ignore stream))

  `(when (debug-print-on-for? ,system-name)

     (format
      ,stream
      "~&;;~a: ~a ~%"
      ,system-name
;;;  (funcall #'format nil ,format-string . ,args)
      (apply #'format (list nil  ,format-string ,@args)))))

(Defun debug-progn-on-for (&optional system-name)

  "Adds SYSTEM-NAME to the list of systems for which
   debug-progn is turned on.  Returns the list of
   systems currently being debug-progn traced.

   If system-name is NIL, then returns the list of all
   systems currently being traced."

  (if (null system-name)

      *debug-progn-on-for*

    (when (check-valid-debug-print-system system-name)

      (setq *debug-progn-on-for*
        (adjoin system-name *debug-progn-on-for*)))))

(Defun debug-print-on-for (&optional system-name)

  "Adds SYSTEM-NAME to the list of systems for which
   debug-print is turned on.  Returns the list of
   systems currently being debug-print traced.

   If system-name is NIL, then returns the list of all
   systems currently being traced."

  (if (null system-name)

      *debug-print-on-for*

    (when (check-valid-debug-print-system system-name)

      (setq *debug-print-on-for*
        (adjoin system-name *debug-print-on-for*)))))

(defun debug-progn-off-for (&optional system-name)

  "Removes SYSTEM-NAME from the list of systems for which
   debug-progn is turned on.

   If no SYSTEM-NAME is provided or NIL is supplied,
   then turns off debug-progn for all systems.

   Returns the list of systems currently being debug-progn traced,
   after deletion."

  (if (null system-name)

      (setq *debug-progn-on-for* nil)

    (when (check-valid-debug-print-system system-name)

      (setq *debug-progn-on-for*
        (delete system-name *debug-progn-on-for*)))))

(defun debug-print-off-for (&optional system-name)

  "Removes SYSTEM-NAME from the list of systems for which
   debug-print is turned on.

   If no SYSTEM-NAME is provided or NIL is supplied,
   then turns off debug-print for all systems.

   Returns the list of systems currently being debug-print traced,
   after deletion."

  (if (null system-name)

      (setq *debug-print-on-for* nil)

    (when (check-valid-debug-print-system system-name)

      (setq *debug-print-on-for*
        (delete system-name *debug-print-on-for*)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;  Setting the level of debugging information
;;  printed out.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; The following routines set and examine the current debugging level.
;;; The debugging level is an integer from 0 to 3, specifying the level of
;;; detailed of the debugging information printed out.  Currently, the levels
;;; have the following meaning:
;;;   0  means that no trace information is printed out, and no debugging
;;;      information is stored;
;;;   1  means that some trace information is printed out, and no debugging
;;;      information is stored;
;;;   2  means that some trace information is printed out, and debugging
;;;      information is stored, and
;;;   3  means that more trace information is printed out, and debugging
;;;      information is stored.

(defvar *debug-level* 0 "The level of debugging information.")

(defun set-debug-level (&optional (level 2))

  "Level is an integer between 0 and 3."

  (if (member level '(0 1 2 3))

      (setq *debug-level* level)

    (cerror "Continue" "Unknown level ~a; Must be one of 0, 1, 2, or 3"
            level)))

(defun debug-level () *debug-level*)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;  Special format-time
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defvar *format-time* nil)

(defun format-time (destination control-string &rest arguments)
  (let ((dtime (get-internal-real-time)))
    (unless *format-time*
      (setf *format-time* dtime))
    (setf dtime (- dtime *format-time*))
    (multiple-value-bind (s d) (floor dtime internal-time-units-per-second)
      (multiple-value-bind (m s) (floor s 60)
        (multiple-value-bind (h m) (floor m 60)
          (format destination "~D:~2,'0D:~2,'0D:~3,'0D " h m s d))))
    (apply #'format destination control-string arguments)))
