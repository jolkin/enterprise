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

;;; Create all the callback functions that will delegate to the
;;; callbacks of the active problem.

(defcallback %eval-f bool
    ((n :int)
     (x (number-array :auto-free? nil))
     (new-x? bool)
     (obj-val :pointer)
     (user-data :pointer))
  (declare (ignore user-data))
  ;; Set the bounds on the arrays.
  (set-foreign-array-length! x n)
  ;; Delegate to the user provided function.
  (multiple-value-bind (success? objective-value)
      (funcall (ipopt-problem-objective-fn *active-problem*) n x new-x?)
    (setf (mem-ref obj-val :double) objective-value)
    success?))

(defcallback %eval-grad-f bool
    ((n :int)
     (x (number-array :auto-free? nil))
     (new-x? bool)
     (gradient (number-array :auto-free? nil))
     (user-data :pointer))
  (declare (ignore user-data))
  ;; Set the bounds on the arrays
  (set-foreign-array-length! x n)
  (set-foreign-array-length! gradient n)
  ;; Delegate to the user provided function.
  (funcall (ipopt-problem-objective-gradient-fn *active-problem*) n x new-x? gradient))

(defcallback %eval-g bool
    ((n :int)
     (x (number-array :auto-free? nil))
     (new-x? bool)
     (m :int)
     (constraints (number-array :auto-free? nil))
     (user-data :pointer))
  (declare (ignore user-data))
  ;; Set the bounds on the arrays
  (set-foreign-array-length! x n)
  (set-foreign-array-length! constraints m)
  ;; Delegate to the user provided function.
  (funcall (ipopt-problem-constraint-fn *active-problem*) n x new-x? m constraints))

(defcallback %eval-jac-g bool
    ((n :int)
     (x (number-array :auto-free? nil))
     (new-x? bool)
     (m :int)
     (number-of-elements :int)
     (i-row (index-array :auto-free? nil))
     (j-col (index-array :auto-free? nil))
     (values (number-array :auto-free? nil))
     (user-data :pointer))
  (declare (ignore user-data))
  ;; First, look at the x pointer. if it is null, then IPOpt wants us
  ;; to give it the structure of the jacobian.
  (if (null-pointer-p (foreign-array-pointer x))
      (progn
        ;; Set the bounds on the arrays.
        (set-foreign-array-length! i-row number-of-elements)
        (set-foreign-array-length! j-col number-of-elements)
        ;; Delegate to the user provided function.
        (funcall (ipopt-problem-constraint-jacobian-structure-fn *active-problem*) n m number-of-elements i-row j-col))
      (progn
        ;; Set the bounds on the arrays
        (set-foreign-array-length! x n)
        (set-foreign-array-length! values number-of-elements)
        ;; Delegate to the user provided function.
        (funcall (ipopt-problem-constraint-jacobian-fn *active-problem*) n x new-x? m number-of-elements values))))

(defcallback %eval-h bool
    ((n :int)
     (x :pointer)
     (new-x? bool)
     (obj-factor :double)
     (m :int)
     (%lambda :pointer)
     (new-lambda bool)
     (number-of-elements :int)
     (i-row :pointer)
     (j-col :pointer)
     (values :pointer)
     (user-data :pointer))
  (declare (ignore new-x? obj-factor m %lambda new-lambda number-of-elements i-row j-col values user-data))
  ;; We don't have funcitonality to give the hessian right now.
  (set-foreign-array-length! x n)
  nil)
