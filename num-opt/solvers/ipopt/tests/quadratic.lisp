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

(in-package :num-opt/solvers/ipopt-tests)

(in-suite :num-opt/solvers/ipopt)

;;; A simple test to minimize (x-1)^2

(def-test simple-quadratic-min ()
  (let* ((problem (make-instance 'num-opt-problem :name :simple-quadratic))
         (x (make-instance 'continuous-variable :lower-bound -10 :upper-bound 10 :name :x))
         solver
         (initial-point-ht (make-hash-table :test #'eq))
         initial-point
         return-status)
    (add-variable! problem x)
    (setf (objective problem)
          (make-instance 'expression-objective
                         :expression (eexpt (e- x 1) 2)
                         :maximize? nil))
    (add-constraint! problem (make-instance 'expression-constraint
                                            :expression (e* 2 x)
                                            :lower-bound -10
                                            :upper-bound 10))
    (setf solver (make-instance 'ipopt-solver :problem problem))
    ;; IPOPT needs an initial point to start optimizing from.
    (setf (gethash x initial-point-ht) -2)
    (setf initial-point (make-hash-table-grounding initial-point-ht))
    (setf return-status (solve solver :initial-point initial-point))
    (is (eq +status-optimal+ return-status))
    ;; Make sure the solution is 1.
    (is (similar? 1d0 (assignment (get-solution solver) x)))
    ;; Make sure the objective is 0.
    (is (similar? 0d0 (objective-value (get-solution solver))))))

(def-test simple-quadratic-max ()
  (let* ((problem (make-instance 'num-opt-problem :name :simple-quadratic))
         (x (make-instance 'continuous-variable :name :x :lower-bound -10 :upper-bound 10))
         solver
         (initial-point-ht (make-hash-table :test #'eq))
         initial-point
         return-status)
    (add-variable! problem x)
    (setf (objective problem)
          (make-instance 'expression-objective
                         :expression (eexpt (e- x 1) 2)
                         :maximize? t))
    (add-constraint! problem (make-instance 'expression-constraint
                                            :expression (e* 2 x)
                                            :lower-bound -10
                                            :upper-bound 10))
    (setf solver (make-instance 'ipopt-solver :problem problem))
    ;; IPOPT needs an initial point to start optimizing from.
    (setf (gethash x initial-point-ht) -2)
    (setf initial-point (make-hash-table-grounding initial-point-ht))
    (setf return-status (solve solver :initial-point initial-point))
    (is (eq +status-optimal+ return-status))
    ;; Make sure the solution is -5.
    (is (similar? -5d0 (assignment (get-solution solver) x)))
    ;; Make sure the objective is 36.
    (is (similar? 36d0 (objective-value (get-solution solver))))))
