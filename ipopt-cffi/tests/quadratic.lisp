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

(in-package :ipopt-cffi-tests)

(in-suite :ipopt-cffi)

;;; A simple test to minimize (x-1)^2

(def-test simple-quadratic ()
  (flet ((objective (n x new-x)
           (declare (ignore new-x))
           (is (= n 1))
           (values t (expt (- (array-ref x 0) 1) 2)))
         (objective-gradient (n x new-x grad-f)
           (declare (ignore new-x))
           (is (= n 1))
           (setf (array-ref grad-f 0)
                 (* 2 (- (array-ref x 0) 1)))
           t)
         (constraint (n x new-x m g)
           (declare (ignore new-x))
           (is (= n 1))
           (is (= m 1))
           (setf (array-ref g 0)
                 (array-ref x 0))
           t)
         (jacobian (n x new-x m number-of-elements values)
           (declare (ignore new-x x))
           (is (= n 1))
           (is (= m 1))
           (is (= number-of-elements 1))
           (setf (array-ref values 0) 1d0)
           t)
         (jacobian-structure (n m number-of-elements i-row j-col)
           (is (= n 1))
           (is (= m 1))
           (is (= number-of-elements 1))
           (setf (array-ref i-row 0) 0)
           (setf (array-ref j-col 0) 0)))
    (let ((ipopt-problem (make-ipopt-problem 1 '(-10d0) '(10d0)
                                             1 '(-5d0) '(5d0)
                                             1
                                             #'objective #'objective-gradient
                                             #'constraint #'jacobian #'jacobian-structure)))
      (multiple-value-bind (x obj status) (solve-ipopt-problem ipopt-problem '(0d0))
        (is (eql :solve-succeeded status))
        (is (similar? obj 0))
        (is (similar? (aref x 0) 1))))))
