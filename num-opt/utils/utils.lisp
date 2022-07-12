;;;; Copyright (c) 2014 Massachusetts Institute of Technology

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
;;;;   Enrique Fernandez, Eric Timmons, Andrew Wang

;;;; Contains utilities used by num-opt.

(uiop:define-package #:num-opt/utils
    (:use #:cl)
  (:export #:defun-deprecated))

(in-package #:num-opt/utils)

(defvar *called-deprecated-functions* (make-hash-table :test #'eq))

(declaim (inline warn-if-first-use))
(defun warn-if-first-use (name &optional message)
  (unless (gethash name *called-deprecated-functions* nil)
    (setf (gethash name *called-deprecated-functions*) t)
    (warn "Function ~a is deprecated.~@[~%~a~]" name message)))

(defmacro defun-deprecated (name varlist &rest body)
  "The same as DEFUN, but it emits a warning the first time the function is
called, saying that it is deprecated. May be upgraded in the future to emit
warnings at compile time as well.

If NAME is a list and the second element is a string, that string is printed
with the deprecation warning."
  (let ((actual-name name)
        (message nil)
        (docstring (or (when (stringp (first body))
                         (first body))
                       "Deprecated function.")))
    (when (and (listp name)
               (stringp (second name)))
      (setf actual-name (first name))
      (setf message (second name)))
    `(defun ,actual-name ,varlist
       ,docstring
       (warn-if-first-use ',actual-name ,message)
       (progn
         ,@body))))
