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

(in-package #:num-opt/models)

(defclass num-opt-var (expr-var event-publisher)
  ((name
    :initarg :name
    :initform (gensym "OPTIMIZATION-VAR")
    :reader name
    :documentation "The name of this variable.")

   (lower-bound
    :initarg :lower-bound
    :type number
    :initform float:double-float-negative-infinity
    :reader lower-bound
    :documentation "The lower bound of this variable. Defaults to negative infinity.")

   (upper-bound
    :initarg :upper-bound
    :type number
    :initform float:double-float-positive-infinity
    :reader upper-bound
    :documentation "The upper bound of this variable. Defaults to infinity."))

  (:documentation "A variable for an optimization problem with
  a (bounded) continuous domain."))

(defmethod (setf lower-bound) (new-lb (var num-opt-var))
  (with-slots (lower-bound upper-bound) var
      (setf lower-bound new-lb)
      (fire var :bounds-changed lower-bound upper-bound)))

(defmethod (setf upper-bound) (new-ub (var num-opt-var))
  (with-slots (lower-bound upper-bound) var
      (setf upper-bound new-ub)
      (fire var :bounds-changed lower-bound upper-bound)))


(defclass continuous-variable (num-opt-var)
  ((name
    :initarg :name
    :initform (gensym "CONTINUOUS-VAR")
    :reader name
    :documentation "The name of this variable."))

  (:documentation "A variable for an optimization problem with
  a (bounded) continuous domain."))


(defmethod print-object ((x continuous-variable) stream)
  (with-slots (name upper-bound lower-bound) x
    (print-unreadable-object (x stream :type t)
      (format stream "~a LB:~a UB:~a" name lower-bound upper-bound))))


(defclass integer-variable (num-opt-var)
  ((name
    :initarg :name
    :initform (gensym "INTEGER-VAR")
    :reader name
    :documentation "The name of this variable."))

  (:documentation "A variable for an optimization problem with
  a (bounded) integer domain."))

(defmethod print-object ((x integer-variable) stream)
  (with-slots (name upper-bound lower-bound) x
    (print-unreadable-object (x stream :type t)
      (format stream "~a LB:~a UB:~a" name lower-bound upper-bound))))

(defclass binary-variable (integer-variable)
  ((name
    :initarg :name
    :initform (gensym "BINARY-VAR")
    :reader name
    :documentation "The name of this variable."))

  (:documentation "A variable for an optimization problem with
  a binary domain."))

(defmethod print-object ((x binary-variable) stream)
  (with-slots (name) x
    (print-unreadable-object (x stream :type t)
      (format stream "~a" name))))
