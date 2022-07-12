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
;;;;   Enrique Fernandez


(in-package :num-opt/solvers/cplex-tests)

(in-suite :num-opt/solvers/cplex)

(def-test infeasible-problem ()
  (let* ((problem (make-instance 'num-opt-problem :name :infeas-prob))
         (x (make-instance 'continuous-variable :lower-bound -10 :upper-bound 10 :name :x))
         (objective (make-instance 'linear-objective :maximize? nil))
         (c (make-instance 'linear-constraint :lower-bound 20 :name :c-1))
         solver
         return-status)
    (add-variable! problem x)
    (setf (linear-coefficient c x) 1)
    (add-constraint! problem c)
    (setf (objective problem) objective)
    (setf (linear-coefficient objective x) 1)
    (setf solver (make-instance 'cplex-solver :problem problem))

    (setf return-status (solve solver))
    ;; Make sure CPLEX reports infeasible
    (is (eq +status-infeasible+ return-status))
    (multiple-value-bind (status conflict-rows conflict-cols)
        (num-opt/solvers/cplex:get-conflicts solver)
      (is (eql status :conflict-minimal))
      (is (equal (first conflict-rows) (cons c :member)))
      (is (equal (first conflict-cols) (cons x :ub))))))
