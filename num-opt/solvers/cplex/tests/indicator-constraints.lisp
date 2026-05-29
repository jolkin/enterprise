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
;;;;   Eric Timmons and Benjamin Ayton

(in-package :num-opt/solvers/cplex-tests)

(in-suite :num-opt/solvers/cplex)

(def-test one-constraint-complemented ()
  (let* ((problem (make-instance 'num-opt-problem :name :complemented))
         (y (make-instance 'continuous-variable :upper-bound 10 :name :y))
         (x (make-instance 'binary-variable :name :x))
         (objective (make-instance 'linear-objective :maximize? t))
         (c1 (make-instance 'indicator-constraint :indicator-variable x :complemented t :upper-bound 5 :name :c-1))
         solver
         return-status)
    (add-variable! problem x)
    (add-variable! problem y)
    (setf (linear-coefficient c1 y) 1)
    (add-constraint! problem c1)
    (setf (objective problem) objective)
    (setf (linear-coefficient objective y) 1
          (linear-coefficient objective x) -2)
    (setf solver (make-instance 'cplex-solver :problem problem))

    (setf return-status (solve solver))
    (is (eq +status-optimal+ return-status))
    ;; Make sure the solution to x is 1.
    (is (similar? 1d0 (assignment (get-solution solver) x)))
    ;;Make sure the solution to y is 10
    (is (similar? 10d0 (assignment (get-solution solver) y)))
    ;; Make sure the objective is 8.
    (is (similar? 8d0 (objective-value (get-solution solver))))))

(def-test one-constraint-not-complemented ()
  (let* ((problem (make-instance 'num-opt-problem :name :not-complemented))
         (y (make-instance 'continuous-variable :upper-bound 10 :name :y))
         (x (make-instance 'binary-variable :name :x))
         (objective (make-instance 'linear-objective :maximize? t))
         (c1 (make-instance 'indicator-constraint :indicator-variable x :upper-bound 5 :name :c-1))
         solver
         return-status)
    (add-variable! problem x)
    (add-variable! problem y)
    (setf (linear-coefficient c1 y) 1)
    (add-constraint! problem c1)
    (setf (objective problem) objective)
    (setf (linear-coefficient objective y) 1
          (linear-coefficient objective x) 10)
    (setf solver (make-instance 'cplex-solver :problem problem))

    (setf return-status (solve solver))
    (is (eq +status-optimal+ return-status))
    ;; Make sure the solution to x is 1.
    (is (similar? 1d0 (assignment (get-solution solver) x)))
    ;;Make sure the solution to y is 5
    (is (similar? 5d0 (assignment (get-solution solver) y)))
    ;; Make sure the objective is 15.
    (is (similar? 15d0 (objective-value (get-solution solver))))))
