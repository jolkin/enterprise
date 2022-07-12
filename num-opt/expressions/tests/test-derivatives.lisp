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

(def-test test-derivatives ()
  (let* ((x (make-variable :name "x"))
         (y (make-variable :name "y"))
         (z (make-variable :name "z"))
         (varmap (make-hash-table :test 'equal))
         (grounding (make-hash-table-grounding varmap))
         expr)

    (setf expr
          (enormal (e+ (e* 2 x)
                       y)
                   :mu (e- x y)
                   :var (e* (eexpt x 3)
                            (eexpt y 2.5))))
    (setf (gethash x varmap) 3)
    (setf (gethash y varmap) 4)

    (is (similar? 0.0
                  (evaluateD expr z grounding)))

    (setf expr
          (e+ expr
              (e* 3 (e* z z))))
    (setf (gethash z varmap) 2.3)

    (is (similar? 13.8
                  (evaluateD expr z grounding)))

    (setf expr
          (e/ (e+ (eexpt x 5) (e* 3 (eexpt x 4)))
              (e* 2 (eexpt x 2))
              (e* 3 x)))
    (setf (gethash x varmap) 6)
    (is (similar? 2.5
                  (evaluateD expr x grounding)))))
