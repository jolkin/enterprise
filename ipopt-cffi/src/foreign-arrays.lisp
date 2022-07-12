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

(defstruct foreign-array
  (pointer 0 :read-only t)
  (length -1)
  (foreign-type nil :read-only t)
  (lisp-type nil :read-only t))

(defstruct (foreign-double-array
             (:include foreign-array
                       (foreign-type :double)
                       (lisp-type 'double-float))))

(defstruct (foreign-integer-array
             (:include foreign-array
                       (foreign-type :int)
                       (lisp-type 'fixnum))))

;;(declaim (inline set-foreign-array-length!))
(defun set-foreign-array-length! (foreign-array length)
  "Makes FOREIGN-ARRAY safe to pass to user code by setting the
appropriate length on it."
  (declare (type foreign-array foreign-array))
  (setf (foreign-array-length foreign-array) length))

(defmethod translate-from-foreign (value (type number-array))
  ;; Create a new foreign-double-array. This array will be useful ONLY
  ;; if its length is set appropriately.
  ;;(break)
  (let ((foreign-array (make-foreign-double-array :pointer value)))
    (when (auto-free? type)
      ;; Register a finalizer for this to free the memory when done.
      (trivial-garbage:finalize foreign-array
                                #'(lambda ()
                                    (foreign-free value))))
    ;; Return the struct.
    foreign-array))

(defmethod translate-from-foreign (value (type index-array))
  ;; Create a new foreign-double-array. This array will be useful ONLY
  ;; if its length is set appropriately.
  ;;(break)
  (let ((foreign-array (make-foreign-integer-array :pointer value)))
    (when (auto-free? type)
      ;; Register a finalizer for this to free the memory when done.
      (trivial-garbage:finalize foreign-array
                                #'(lambda ()
                                    (foreign-free value))))
    ;; Return the struct.
    foreign-array))

(defun foreign-array-to-array (array)
  ;; Allocates a new array in Lisp and copies data from the foreign
  ;; array into it.
  (let ((return-array (make-array (foreign-array-length array) :element-type (foreign-array-lisp-type array))))
    (dotimes (i (foreign-array-length array) return-array)
      (setf (aref return-array i)
            (mem-aref (foreign-array-pointer array) (foreign-array-foreign-type array) i)))))

(defun array-ref (array idx)
  (assert (and (not (minusp idx))
               (< idx (foreign-array-length array))))
  (mem-aref (foreign-array-pointer array) (foreign-array-foreign-type array) idx))

(defun (setf array-ref) (new-value array idx)
  (assert (and (not (minusp idx))
               (< idx (foreign-array-length array))))
  (setf (mem-aref (foreign-array-pointer array) (foreign-array-foreign-type array) idx) new-value))
