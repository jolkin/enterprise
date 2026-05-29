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

;;; The same as example hs071_c in the ipopt examples.

(def-test hs071 ()
  (flet ((objective (n x new-x)
           (declare (ignore new-x))
           (is (= n 4))
           (values t
                   (+ (* (array-ref x 0)
                         (array-ref x 3)
                         (+ (array-ref x 0)
                            (array-ref x 1)
                            (array-ref x 2)))
                      (array-ref x 2))))
         (objective-gradient (n x new-x grad-f)
           (declare (ignore new-x))
           (is (= n 4))
           (setf (array-ref grad-f 0) (+ (* (array-ref x 0)
                                            (array-ref x 3))
                                         (* (array-ref x 3)
                                            (+ (array-ref x 0)
                                               (array-ref x 1)
                                               (array-ref x 2)))))
           (setf (array-ref grad-f 1) (* (array-ref x 0)
                                         (array-ref x 3)))
           (setf (array-ref grad-f 2) (+ (* (array-ref x 0)
                                            (array-ref x 3))
                                         1))
           (setf (array-ref grad-f 3) (* (array-ref x 0)
                                         (+ (array-ref x 0)
                                            (array-ref x 1)
                                            (array-ref x 2))))
           t)
         (constraint (n x new-x m g)
           (declare (ignore new-x))
           (is (= n 4))
           (is (= m 2))
           (setf (array-ref g 0) (* (array-ref x 0)
                                    (array-ref x 1)
                                    (array-ref x 2)
                                    (array-ref x 3)))
           (setf (array-ref g 1) (+ (expt (array-ref x 0) 2)
                                    (expt (array-ref x 1) 2)
                                    (expt (array-ref x 2) 2)
                                    (expt (array-ref x 3) 2)))
           t)
         (jacobian (n x new-x m number-of-elements values)
           (declare (ignore new-x))
           (is (= n 4))
           (is (= m 2))
           (is (= number-of-elements 8))
           (setf (array-ref values 0) (* (array-ref x 1)
                                         (array-ref x 2)
                                         (array-ref x 3)))
           (setf (array-ref values 1) (* (array-ref x 0)
                                         (array-ref x 2)
                                         (array-ref x 3)))
           (setf (array-ref values 2) (* (array-ref x 0)
                                         (array-ref x 1)
                                         (array-ref x 3)))
           (setf (array-ref values 3) (* (array-ref x 0)
                                         (array-ref x 1)
                                         (array-ref x 2)))
           (setf (array-ref values 4) (* 2 (array-ref x 0)))
           (setf (array-ref values 5) (* 2 (array-ref x 1)))
           (setf (array-ref values 6) (* 2 (array-ref x 2)))
           (setf (array-ref values 7) (* 2 (array-ref x 3)))
           t)
         (jacobian-structure (n m number-of-elements i-row j-col)
           (is (= n 4))
           (is (= m 2))
           (is (= number-of-elements 8))
           (setf (array-ref i-row 0) 0
                 (array-ref j-col 0) 0)
           (setf (array-ref i-row 1) 0
                 (array-ref j-col 1) 1)
           (setf (array-ref i-row 2) 0
                 (array-ref j-col 2) 2)
           (setf (array-ref i-row 3) 0
                 (array-ref j-col 3) 3)
           (setf (array-ref i-row 4) 1
                 (array-ref j-col 4) 0)
           (setf (array-ref i-row 5) 1
                 (array-ref j-col 5) 1)
           (setf (array-ref i-row 6) 1
                 (array-ref j-col 6) 2)
           (setf (array-ref i-row 7) 1
                 (array-ref j-col 7) 3)))
    (let ((ipopt-problem (make-ipopt-problem 4 '(1d0 1d0 1d0 1d0) '(5d0 5d0 5d0 5d0)
                                             2 '(25d0 40d0) '(2d19 40d0)
                                             8
                                             #'objective #'objective-gradient
                                             #'constraint #'jacobian #'jacobian-structure)))
      (multiple-value-bind (x obj status) (solve-ipopt-problem ipopt-problem '(1d0 5d0 5d0 1d0))
        (is (eql :solve-succeeded status))
        (is (similar? 17.014017 obj))
        (is (similar? 1 (aref x 0)))
        (is (similar? 4.743 (aref x 1)))
        (is (similar? 3.82115 (aref x 2)))
        (is (similar? 1.379408 (aref x 3)))))))
