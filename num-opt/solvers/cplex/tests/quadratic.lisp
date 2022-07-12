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

(in-package :num-opt/solvers/cplex-tests)

(in-suite :num-opt/solvers/cplex)

(def-test two-variable-quadratic-diagonal ()
  (let* ((problem (make-instance 'num-opt-problem :name :quad-two-var-diag))
         (x (make-instance 'continuous-variable :lower-bound -10 :upper-bound 10 :name :x))
         (y (make-instance 'continuous-variable :lower-bound -10 :upper-bound 10 :name :y))
         (objective (make-instance 'quadratic-objective :maximize? nil))
         solver
         return-status)
    (add-variable! problem x)
    (add-variable! problem y)
    (setf (quadratic-coefficient objective x x) 1)
    (setf (quadratic-coefficient objective y y) 1)
    (setf (objective problem) objective)
    (setf solver (make-instance 'cplex-solver :problem problem))

    (setf return-status (solve solver))

    (is (eq +status-optimal+ return-status))
    ;; Make sure the solution is 0,0
    (is (similar? 0d0 (assignment (get-solution solver) x)))
    (is (similar? 0d0 (assignment (get-solution solver) y)))
    ;; Make sure the objective is 0
    (is (similar? 0d0 (objective-value (get-solution solver))))))

(def-test two-variable-quadratic-non-diagonal ()
  (let* ((problem (make-instance 'num-opt-problem :name :quad-two-var-non-diag))
         (x (make-instance 'continuous-variable :lower-bound -10 :upper-bound 10 :name :x))
         (y (make-instance 'continuous-variable :lower-bound -10 :upper-bound 10 :name :y))
         (objective (make-instance 'quadratic-objective :maximize? nil))
         solver
         return-status)
    (add-variable! problem x)
    (add-variable! problem y)
    (setf (quadratic-coefficient objective x x) 1)
    (setf (linear-coefficient objective x) 1)
    (setf (linear-coefficient objective y) 1)
    (setf (objective problem) objective)
    (setf solver (make-instance 'cplex-solver :problem problem))

    (setf return-status (solve solver))

    (is (eq +status-optimal+ return-status))
    ;; Make sure the solution is -.5,-10
    (is (similar? -0.5d0 (assignment (get-solution solver) x)))
    (is (similar? -10d0 (assignment (get-solution solver) y)))
    ;; Make sure the objective is -10.25
    (is (similar? -10.25d0 (objective-value (get-solution solver))))))

(def-test quadratic-convex-bowl-non-diagonal ()
  "Find min of x^2 + 0.5 y^2 - xy - x + 2y
   global min is: x: -1, y: -3, f: -2.5"
  (let* ((problem (make-instance 'num-opt-problem :name :quadratic-convex-bowl-non-diagonal))
         (x (make-instance 'continuous-variable :lower-bound -10 :upper-bound 10 :name :x))
         (y (make-instance 'continuous-variable :lower-bound -10 :upper-bound 10 :name :y))
         (objective (make-instance 'quadratic-objective :maximize? nil))
         solver
         return-status)
    (add-variable! problem x)
    (add-variable! problem y)
    (setf (quadratic-coefficient objective x x) 1)
    (setf (quadratic-coefficient objective y y) 0.5)
    (setf (quadratic-coefficient objective x y) -1)
    (setf (linear-coefficient objective x) -1)
    (setf (linear-coefficient objective y) 2)
    (setf (objective problem) objective)
    (setf solver (make-instance 'cplex-solver :problem problem))

    (setf return-status (solve solver))

    (is (eq +status-optimal+ return-status))
    ;; Make sure the solution is -1, -3
    (is (similar? -1d0 (assignment (get-solution solver) x)))
    (is (similar? -3d0 (assignment (get-solution solver) y)))

    ;; (write-to-file solver "cplex_quad_bowl.lp")
    ;; Make sure the objective is -2.5
    (is (similar? -2.5d0 (objective-value (get-solution solver))))))
