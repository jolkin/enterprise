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
;;;;   Eric Timmons

(in-package :ipopt-cffi)

;; Infinity
(defconstant +positive-infinity+ 2d19 "Positive infinity for IPOPT.")
(defconstant +negative-infinity+ -2d19 "Negative infinity for IPOPT.")

;; Problem Pointer Definition of translate-to-foreign is in
;; ipopt-problem.lisp
(define-foreign-type ipopt-problem-ptr ()
  ()
  (:actual-type :pointer)
  (:simple-parser ipopt-problem))

;; Booleans
(define-foreign-type bool ()
  ()
  (:actual-type :int)
  (:simple-parser bool))

(defmethod translate-to-foreign (value (type bool))
  (if value
      1
      0))

(defmethod translate-from-foreign (value (type bool))
  (ecase value
    (0 nil)
    (1 t)))

(define-foreign-type foreign-array-ptr ()
  ((auto-free?
    :initform t
    :initarg :auto-free?
    :reader auto-free?
    :documentation "Only has an effect when array is translated from
foreign code. If T, then Lisp will automatically free the foreign
memory when it is garbage collected."))
  (:documentation "The base class for IPOpt's foreign arrays.")
  (:actual-type :pointer))

(defmethod free-translated-object (pointer (type foreign-array-ptr) param)
  (declare (ignore param))
  (foreign-free pointer))

;; Double arrays
(define-foreign-type number-array (foreign-array-ptr)
  ()
  (:documentation "When used as an argument, copies a Lisp collection
to foreign memory. When used as a return type, returns an instance of
a foreign-double-array.")
  (:simple-parser number-array))

(define-parse-method number-array (&key (auto-free? t))
  (make-instance 'number-array :auto-free? auto-free?))

(defmethod translate-to-foreign (value (type number-array))
  ;; Allocate a foreign array and copy VALUE to it.
  (foreign-alloc :double :initial-contents value))

;; integer arrays
(define-foreign-type index-array (foreign-array-ptr)
  ()
  (:documentation "When used as an argument, copies a Lisp collection
to foreign memory. When used as a return type, returns an instance of
a foreign-integer-array.")
  (:simple-parser index-array))

(define-parse-method index-array (&key (auto-free? t))
  (make-instance 'index-array :auto-free? auto-free?))

(defmethod translate-to-foreign (value (type index-array))
  ;; Allocate a foreign array and copy VALUE to it.
  (foreign-alloc :integer :initial-contents value))
