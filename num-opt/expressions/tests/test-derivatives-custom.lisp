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

(def-test test-derivatives-custom ()
  (let* ((x (make-variable :name "x"))
         (y (make-variable :name "y"))
         (z (make-variable :name "z"))
         (varmap (make-hash-table :test 'equal))
         (grounding (make-hash-table-grounding varmap))
         expr
         (test-fn
          (lambda (a b c)
            (let ((expr
                   (efun (lambda (a b c)
                           (+ a
                              (* a b c)
                              (/ c b)
                              (* 3 (expt c 3))))
                         a b c)))
              (setf (slot-value expr 'repr-string)
                    "TEST-FUN")
              (setf (slot-value expr 'derivatives)
                    (list
                     ;;df/da
                     (e+ 1 (e* b c))
                     ;;df/db
                     (e- (e* a c)
                         (e* c (e/ (e* b b))))
                     ;;df/dc
                     (e+ (e* a b)
                         (e* 9 (e* c c)))))
              expr))))

    (setf expr
          (apply test-fn (list (e+ x y)
                               (e- x y)
                               (e* x x))))
    ;;(format t "~&TEST FN: ~a" expr)

    ;; Evaluate function
    (setf (gethash x varmap) 1)
    (setf (gethash y varmap) -1)

    (is (similar? (/ 7 2)
                  (evaluate expr grounding)))

    (setf (gethash x varmap) 0)
    (setf (gethash y varmap) 1)

    (is (similar? 1
                  (evaluateD expr y grounding)))))
