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

(in-package #:numeric-optimization/expressions-tests)

(in-suite :num-opt/expressions)

(def-test normal-function-expression ()
  (let* ((x (make-variable :name "x"))
         (y (make-variable :name "y"))
         (varmap (make-hash-table :test 'equal))
         (grounding (make-hash-table-grounding varmap))
         expr)

    (setf expr
          (enormal x))
    (setf (gethash x varmap) 2)
    (setf (gethash y varmap) 1)

    (is (similar? 0.05399096
                  (evaluate expr grounding)))


    (setf expr
          (enormal (e+ (e* 2 x)
                       y)
                   :mu (e- x y)
                   :var (e* (eexpt x 3)
                            (eexpt y 2.5))))
    (setf (gethash x varmap) 3)
    (setf (gethash y varmap) 4)
    (is (similar? 0.01265442
                  (evaluate expr grounding)))))

(def-test cdf-expression ()
  (let* ((x (make-variable :name "x"))
         (varmap (make-hash-table :test 'equal))
         (grounding (make-hash-table-grounding varmap))
         expr
         (udist (make-instance 'continuous-uniform-distribution
                               :lower-bound 5
                               :upper-bound 15))
         (ndist (make-instance 'normal-distribution
                               :mean 12
                               :variance 9)))

    (setf expr (ecdf udist x))
    (setf (gethash x varmap) 12)
    (is (similar? 0.7
                  (evaluate expr grounding)))
    (is (similar? 0.1
                  (evaluateD expr x grounding)))

    (setf expr (ecdf ndist x))
    (setf (gethash x varmap) 12)
    (is (similar? 0.5
                  (evaluate expr grounding)))
    (is (similar? 0.132981
                  (evaluateD expr x grounding)))
    (setf (gethash x varmap) 15)
    (is (similar? 0.8413
                  (evaluate expr grounding)))
    (is (similar? 0.080657
                  (evaluateD expr x grounding)))))
