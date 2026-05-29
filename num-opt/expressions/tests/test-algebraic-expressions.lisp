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

(def-test algebraic-expressions ()
  (let* ((x (make-variable :name "x"))
         (y (make-variable :name "y"))
         (varmap (make-hash-table :test 'equal))
         (grounding (make-hash-table-grounding varmap))
         expr)

    (setf expr
          (e+ (e* 2 x) (e- y)))

    (setf (gethash x varmap) 5)
    (setf (gethash y varmap) -16)
    (is (similar? (evaluate expr grounding)
                  (+ (* 2 5) (- -16))))

    (setf expr
          (e- x y y))
    (setf (gethash x varmap) 8)
    (setf (gethash y varmap) 3)
    (is (similar? (evaluate expr grounding)
                  (- 8 3 3)))


    (setf expr
          (e* 2 x y y -0.5 x))
    (setf (gethash x varmap) 2)
    (setf (gethash y varmap) -3)
    (is (similar? (evaluate expr grounding)
                  (* 2 2 -3 -3 -0.5 2)))

    (setf expr
          (e/ y x))
    (setf (gethash x varmap) 2)
    (setf (gethash y varmap) -3)
    (is (similar? (evaluate expr grounding)
                  (/ -3 2)))


    (setf expr
          (e/ (e- (e* 0.5 x) (e* 2 x y)) (e- x y)))
    (setf (gethash x varmap) 2)
    (setf (gethash y varmap) 1)
    (is (similar? (evaluate expr grounding)
                  (/ (- (* 0.5 2) (* 2 2 1)) (- 2 1))))

    (setf expr
          (eexpt (e+ (e* 2 x) y) x))
    (setf (gethash x varmap) 2)
    (setf (gethash y varmap) 1)
    (is (similar? (evaluate expr grounding)
                  (expt (+ (* 2 2) 1) 2)))


    (setf expr
          (eexp (e+ x y)))
    (setf (gethash x varmap) 2)
    (setf (gethash y varmap) 1)
    (is (similar? (evaluate expr grounding)
                  (exp (+ 2 1))))))
