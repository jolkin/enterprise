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

(def-test one-variable-no-constraints-min ()
  (let* ((problem (make-instance 'num-opt-problem :name :simple-one-var))
         (x (make-instance 'continuous-variable :lower-bound -10 :upper-bound 10 :name :x))
         (objective (make-instance 'linear-objective :maximize? nil))
         solver
         return-status)
    (add-variable! problem x)
    (setf (objective problem) objective)
    (setf (linear-coefficient objective x) 1)
    (setf solver (make-instance 'cplex-solver :problem problem))

    (setf return-status (solve solver))
    (is (eq +status-optimal+ return-status))
    ;; Make sure the solution is -10.
    (is (similar? -10d0 (assignment (get-solution solver) x)))
    ;; Make sure the objective is -10.
    (is (similar? -10d0 (objective-value (get-solution solver))))))

(def-test one-variable-no-constraints-max ()
  (let* ((problem (make-instance 'num-opt-problem :name :simple-one-var))
         (x (make-instance 'continuous-variable :lower-bound -10 :upper-bound 10 :name :x))
         (objective (make-instance 'linear-objective :maximize? t))
         solver
         return-status)
    (add-variable! problem x)
    (setf (objective problem) objective)
    (setf (linear-coefficient objective x) 1)
    (setf solver (make-instance 'cplex-solver :problem problem))

    (setf return-status (solve solver))
    (is (eq +status-optimal+ return-status))
    ;; Make sure the solution is 10.
    (is (similar? 10d0 (assignment (get-solution solver) x)))
    ;; Make sure the objective is 10.
    (is (similar? 10d0 (objective-value (get-solution solver))))))
