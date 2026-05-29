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

;;; The same as example hs071_c in the ipopt examples.

(def-test hs071 ()
  (let* ((problem (make-instance 'num-opt-problem :name :hs071))
         (w (make-instance 'continuous-variable :name :w :lower-bound 1 :upper-bound 5))
         (x (make-instance 'continuous-variable :name :x :lower-bound 1 :upper-bound 5))
         (y (make-instance 'continuous-variable :name :y :lower-bound 1 :upper-bound 5))
         (z (make-instance 'continuous-variable :name :z :lower-bound 1 :upper-bound 5))
         solver
         (initial-point-ht (make-hash-table :test #'eq))
         initial-point
         return-status)
    (add-variable! problem w)
    (add-variable! problem x)
    (add-variable! problem y)
    (add-variable! problem z)
    (setf (objective problem) (make-instance 'expression-objective
                                             :expression (e+ (e* w z (e+ w x y)) y)
                                             :maximize? nil))
    (add-constraint! problem (make-instance 'expression-constraint
                                            :expression (e* w x y z)
                                            :lower-bound 25))
    (add-constraint! problem (make-instance 'expression-constraint
                                            :expression (e+ (eexpt w 2)
                                                            (eexpt x 2)
                                                            (eexpt y 2)
                                                            (eexpt z 2))
                                            :equal 40))
    (setf solver (make-instance 'ipopt-solver :problem problem))
    ;; IPOPT needs an initial point to start optimizing from.
    (setf (gethash w initial-point-ht) 1
          (gethash x initial-point-ht) 5
          (gethash y initial-point-ht) 5
          (gethash z initial-point-ht) 1)
    (setf initial-point (make-hash-table-grounding initial-point-ht))
    (setf return-status (solve solver :initial-point initial-point))
    (is (eq +status-optimal+ return-status))
    ;; Check the solution
    (is (similar? 1 (assignment (get-solution solver) w)))
    (is (similar? 4.743 (assignment (get-solution solver) x)))
    (is (similar? 3.82115 (assignment (get-solution solver) y)))
    (is (similar? 1.379408 (assignment (get-solution solver) z)))
    ;; Check the objective.
    (is (similar? 17.014017 (objective-value (get-solution solver))))))
