;;;; Copyright (c) 2016 Massachusetts Institute of Technology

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
;;;;   Enrique Fernandez

(in-package :num-opt/solvers/cplex-tests)

(in-suite :num-opt/solvers/cplex)

(def-test qcqp-circle-distance ()
  "Fin min and max distance^2 from circle of radious 1 and center (1,1)
to the origin.
   f(x,y) = x^2 + y^2
   s.t. (x-1)^2 + (y-1)^2 <= 1

  min distance: (x,y) = (1-sqrt(2)/2, 1-sqrt(2)/2), f: (sqrt(2) - 1.0)^2
  max x+y: (x,y) = (1+sqrt(2)/2, 1+sqrt(2)/2), f: 2*(1+sqrt(2)/2)

  "
  (let* ((problem (make-instance 'num-opt-problem :name :qcp-circle-distance))
         (x (make-instance 'continuous-variable :lower-bound -4 :upper-bound 4 :name :x))
         (y (make-instance 'continuous-variable :lower-bound -4 :upper-bound 4 :name :y))
         (objective (make-instance 'quadratic-objective :maximize? nil))
         (c (make-instance 'quadratic-constraint :upper-bound -1 :name :c-circle))
         solver
         return-status)
    (add-variable! problem x)
    (add-variable! problem y)
    (setf (quadratic-coefficient objective x x) 1)
    (setf (quadratic-coefficient objective y y) 1)

    ;; Circle constraint
    ;; (x-1)^2 + (y-1)^2 <= 1
    ;; x^2 + y^2 - 2x - 2y <= -1
    (setf (quadratic-coefficient c x x) 1)
    (setf (quadratic-coefficient c y y) 1)
    (setf (linear-coefficient c x) -2)
    (setf (linear-coefficient c y) -2)
    (add-constraint! problem c)

    (setf (objective problem) objective)
    (setf solver (make-instance 'cplex-solver :problem problem))

    ;; Minimize distance
    (setf return-status (solve solver))

    ;; (write-to-file solver "qcqp-test.lp")

    (is (eq +status-optimal+ return-status))
    ;; Make sure the solution is (1-sqrt(2)/2, 1-sqrt(2)/2)
    (is (similar? (- 1 (/ (sqrt 2) 2)) (assignment (get-solution solver) x)))
    (is (similar? (- 1 (/ (sqrt 2) 2)) (assignment (get-solution solver) y)))
    ;; Make sure the objective is (sqrt(2) - 1.0)^2
    (is (similar? (expt (- (sqrt 2) 1) 2) (objective-value (get-solution solver))))

    ;; Maximize x+y (Cplex can't maximize x^2+y^2 since it's convex
    ;; and would only be able to maximize a concave function)
    (setf objective (make-instance 'linear-objective :maximize? t))
    (setf (linear-coefficient objective x) 1)
    (setf (linear-coefficient objective y) 1)
    (setf (objective problem) objective)

    (setf return-status (solve solver))

    ;; (write-to-file solver "qcqp-test.lp")

    (is (eq +status-optimal+ return-status))
    ;; Make sure the solution is (1+sqrt(2)/2, 1+sqrt(2)/2)
    (is (similar? (+ 1 (/ (sqrt 2) 2)) (assignment (get-solution solver) x)))
    (is (similar? (+ 1 (/ (sqrt 2) 2)) (assignment (get-solution solver) y)))
    ;; Make sure the objective is (sqrt(2) + 1.0)^2
    (is (similar? (* 2 (+ 1 (/ (sqrt 2) 2))) (objective-value (get-solution solver))))))



(def-test qcqp-infeasible-circles ()
  "Infeasible problem. Empty intersection of two circles of radious 1"

  (let* ((problem (make-instance 'num-opt-problem :name :qcp-infeasible-circles))
         (x (make-instance 'continuous-variable :lower-bound -40 :upper-bound 40 :name :x))
         (y (make-instance 'continuous-variable :lower-bound -40 :upper-bound 40 :name :y))
         (c1 (make-instance 'quadratic-constraint :upper-bound -3 :name :c-circle))
         (c2 (make-instance 'quadratic-constraint :upper-bound -3 :name :c-circle))
         solver
         return-status)

    (add-variable! problem x)
    (add-variable! problem y)

    ;; Circle1 constraint
    ;; (x-2)^2 + (y)^2 <= 1
    ;; x^2 + y^2 - 4x <= -3
    (setf (quadratic-coefficient c1 x x) 1)
    (setf (quadratic-coefficient c1 y y) 1)
    (setf (linear-coefficient c1 x) -4)
    (add-constraint! problem c1)

    ;; Circle2 constraint
    ;; (x+2)^2 + (y)^2 <= 1
    ;; x^2 + y^2 + 4x <= -3
    (setf (quadratic-coefficient c2 x x) 1)
    (setf (quadratic-coefficient c2 y y) 1)
    (setf (linear-coefficient c2 x) 4)
    (add-constraint! problem c2)

    (setf solver (make-instance 'cplex-solver :problem problem))

    ;; Optimize
    (setf return-status (solve solver))

    ;; (write-to-file solver "qcqp-test.lp")

    (is (eq +status-infeasible+ return-status))))

(def-test qcqp-feasible-circles ()
  "Feasibility problem. Non-empty intersection of two circles."

  (let* ((problem (make-instance 'num-opt-problem :name :qcp-infeasible-circles))
         (x (make-instance 'continuous-variable :lower-bound -40 :upper-bound 40 :name :x))
         (y (make-instance 'continuous-variable :lower-bound -40 :upper-bound 40 :name :y))
         (c1 (make-instance 'quadratic-constraint :upper-bound 12 :name :c-circle))
         (c2 (make-instance 'quadratic-constraint :upper-bound -3 :name :c-circle))
         solver
         return-status)

    (add-variable! problem x)
    (add-variable! problem y)

    ;; Circle1 constraint
    ;; (x-2)^2 + (y)^2 <= 16 (radius 4)
    ;; x^2 + y^2 - 4x <= 12
    (setf (quadratic-coefficient c1 x x) 1)
    (setf (quadratic-coefficient c1 y y) 1)
    (setf (linear-coefficient c1 x) -4)
    (add-constraint! problem c1)

    ;; Circle2 constraint
    ;; (x+2)^2 + (y)^2 <= 1
    ;; x^2 + y^2 + 4x <= -3
    (setf (quadratic-coefficient c2 x x) 1)
    (setf (quadratic-coefficient c2 y y) 1)
    (setf (linear-coefficient c2 x) 4)
    (add-constraint! problem c2)

    (setf solver (make-instance 'cplex-solver :problem problem))

    ;; Optimize
    (setf return-status (solve solver))

    ;; (write-to-file solver "qcqp-test.lp")
    (is (eq +status-optimal+ return-status))))

(def-test qcqp-nonconvex-constraint-error ()
  "Non-convex quadratic constraint should raise error"

  (let* ((problem (make-instance 'num-opt-problem :name :qcp-infeasible-circles))
         (x (make-instance 'continuous-variable :lower-bound 0 :upper-bound 40 :name :x))
         (y (make-instance 'continuous-variable :lower-bound 0 :upper-bound 40 :name :y))
         (c1 (make-instance 'quadratic-constraint :lower-bound 4 :name :c-circle))
         (objective (make-instance 'linear-objective :maximize? nil))
         solver
         return-status)

    (add-variable! problem x)
    (add-variable! problem y)

    ;; Non-convex out of circle constraint
    ;; (x)^2 + (y)^2 >= 4 (radius 2)
    (setf (quadratic-coefficient c1 x x) 1)
    (setf (quadratic-coefficient c1 y y) 1)
    (add-constraint! problem c1)

    ;; min x+y
    (setf (linear-coefficient objective x) 1)
    (setf (linear-coefficient objective y) 1)
    (setf (objective problem) objective)

    (setf solver (make-instance 'cplex-solver :problem problem))

    ;; Optimize should fail and signal a condition due to the
    ;; non-convex constraint
    (signals condition (solve solver))

    ;; TODO: Enrique wrote the following three lines, plus the one above, all
    ;; commented out. He also wrote the first sentence in the SKIP form below.
    ;; It's not clear what specific checks he intended. Calling SOLVE does
    ;; indeed throw an error, but maybe we should look more closely at what
    ;; the error is? Whatever we decide, the following lines should ultimately
    ;; be removed and replaced with concrete checks.

    ;; (setf return-status (solve solver))
    ;; (format t "~&x:~a, status: ~a" (assignment (get-solution solver) x) return-status)
    ;; (write-to-file solver "qcqp-test.lp")
    (skip "Need to learn to detect non-convex constraints in cplex. See
     comments in code to decide whether this SKIP is still necessary.")))
