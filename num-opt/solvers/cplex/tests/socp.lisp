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

(defun cvar-norm-constraint (cvar-list max-norm tf t0 &key (name "" name-p))
  "Returns a quadratic constraint from the cone constraint given by
   ||cvar|| <= max-norm * (tf-t0)"

  (let ((name (if name-p
                  name
                  (gensym "NORM-CONSTRAINT")))
        (rhs 0.0d0)
        (max-normsq (expt max-norm 2))
        c)


    (setf c (make-instance 'quadratic-constraint :upper-bound rhs :name name))

    ;; Norm coefficients: c1^2 + c2^2 + ...
    (loop for cvar in cvar-list
       do (setf (quadratic-coefficient c cvar cvar) 1.0d0))

    ;; tf and t0 quadratic coefficients -cmax2 tf2
    (setf (quadratic-coefficient c tf tf) (- max-normsq))
    (unless (numberp t0)
      (setf (quadratic-coefficient c t0 t0) (- max-normsq))
      ;; Quadratic cross term +2cmax tf t0
      (setf (quadratic-coefficient c tf t0) (* 2 max-norm)))

    ;; Return constraint
    c))

(defun resource-norm-sq-constraint (cvar-list k r-used tf t0 &key (name "" name-p))
  "Returns a quadratic constraint from the rotated cone constraint given by
   cvarT * cvar <= k * r-used * (tf-t0)"

  (let ((name (if name-p
                  name
                  (gensym "ROTATED-CONE-CONSTRAINT")))
        c)


    (setf c (make-instance 'quadratic-constraint :upper-bound 0.0d0 :name name))

    ;; Norm coefficients: c1^2 + c2^2 + ...
    (loop for cvar in cvar-list
       do (setf (quadratic-coefficient c cvar cvar) 1.0d0))


    ;; Quadratic cross term -k r-used tf
    (setf (quadratic-coefficient c r-used tf) (- k))

    (unless (numberp t0)
      ;; Quadratic cross term k r-used t0
      (setf (quadratic-coefficient c r-used t0) k))
    ;; (break)
    ;; Return constraint
    c))

(defmacro def-linear-constraint (cvar-list coeff-list &key (rhs 0.0d0 rhs-p) (sense :<=)
                                                        (name "" name-p)
                                                        (lb 0.0d0 lb-p) (ub 0.0d0 ub-p))
  (assert (= (length cvar-list) (length coeff-list)))
  (when (eql sense :range)
    (assert (not rhs-p)))
  (unless (eql sense :range)
    (assert (not (or lb-p ub-p))))
  ;; Constraint name
  ;; (unless name-p
  ;;    (setf name (gensym "LINEAR-CONSTRAINT")))
  `(let* ((cname ,(if name-p
                     name
                     `(gensym "LINEAR-CONSTRAINT")))
          (c
          ,(ecase sense
                (:<= `(make-instance 'linear-constraint :upper-bound ,rhs :name cname))
                (:>= `(make-instance 'linear-constraint :lower-bound ,rhs :name cname))
                (:= `(make-instance 'linear-constraint :equal ,rhs :name cname))
                (:range `(make-instance 'linear-constraint :upper-bound ,ub
                                        :lower-bound ,lb :name cname)))))
     ,@(loop for cvar in cvar-list
        for coeff in coeff-list
         collect `(setf (linear-coefficient c ,cvar) ,coeff))
     c))

(defmacro add-variables! (prob &rest rest)
  `(progn
    ,@(mapcar #'(lambda (x) `(add-variable! ,prob ,x)) rest)))

(defmacro get-sol-values (solver &rest rest)
  (loop for v in rest
     collect `(name ,v)
       collect `(assignment (get-solution ,solver) ,v)))





(def-test socp-simple-car ()
  "Simple car test with SOCP constraints. Based on my MATLAB code."

  (let* ((prob (make-instance 'num-opt-problem :name :socp-simple-car))
         (x0 (make-instance 'continuous-variable :name :x0))
         (xf (make-instance 'continuous-variable :name :xf))
         (y0 (make-instance 'continuous-variable :name :y0))
         (yf (make-instance 'continuous-variable :name :yf))
         (b0 (make-instance 'continuous-variable :name :b0))
         (bf (make-instance 'continuous-variable :name :bf))
         (b-used (make-instance 'continuous-variable :name :bused  :lower-bound 0))
         (t0 (make-instance 'continuous-variable :name :t0 :lower-bound 0))
         (tf (make-instance 'continuous-variable :name :tf :lower-bound 0))
         (dt (make-instance 'continuous-variable :name :dt :lower-bound 0))

         (ctx (make-instance 'continuous-variable :name :ctx))
         (cty (make-instance 'continuous-variable :name :cty))

         (objective (make-instance 'quadratic-objective :maximize? nil))

         (max-speed (sqrt 2))
         (kbat 8)

         solver
         return-status)

    (add-variables! prob x0 xf y0 yf b0 bf b-used t0 tf ctx cty dt)

    ;; Linear equality constraints (initialization)
    (add-constraint! prob
                     (def-linear-constraint (t0) (1) :sense := :rhs 0.0d0))
    (add-constraint! prob
                     (def-linear-constraint (x0) (1) :sense := :rhs 0.0d0))
    (add-constraint! prob
                     (def-linear-constraint (y0) (1) :sense := :rhs 0.0d0))
    (add-constraint! prob
                     (def-linear-constraint (b0) (1) :sense := :rhs 100.0d0))

    ;; Time constraints
    (add-constraint! prob
                     (def-linear-constraint (tf) (1) :sense :>= :rhs 0.0d0))
    (add-constraint! prob
                     (def-linear-constraint (tf t0) (1 -1) :sense :range
                                            :lb 0.1d0 :ub 15.0d0))
    (add-constraint! prob
                     (def-linear-constraint (dt tf t0) (1 -1 1) :sense := :rhs 0.0d0))

    ;; Final xf yf conditions
    ;; Range constraints
    (add-constraint! prob
                     (def-linear-constraint (xf) (1) :sense :range
                                            :lb 8.0d0 :ub 12.0d0))
    (add-constraint! prob
                     (def-linear-constraint (yf) (1) :sense :range
                                            :lb 4.0d0 :ub 6.0d0))

    ;; cvar norm constraint
    (add-constraint! prob
                     (cvar-norm-constraint (list ctx cty) max-speed dt 0))

    ;; xf,yf state evolution constraints
    (add-constraint! prob
                     (def-linear-constraint (xf x0 ctx) (1 -1 -1) :sense := :rhs 0.0d0))
    (add-constraint! prob
                     (def-linear-constraint (yf y0 cty) (1 -1 -1) :sense := :rhs 0.0d0))

    ;; Baterry consumption
    (add-constraint! prob
                     (resource-norm-sq-constraint (list ctx cty) (/ 1 kbat) b-used dt 0))
    (add-constraint! prob
                     (add-constraint! prob
                                      (def-linear-constraint (bf b0 b-used) (1 -1 1) :sense := :rhs 0.0d0)))
    (add-constraint! prob
                     (def-linear-constraint (bf) (1) :sense :>= :rhs 30.0d0))



    ;; Objective, minimize total time tf
    (setf (linear-coefficient objective tf) 1)
    ;; (setf (linear-coefficient objective bf) -1)

    ;; Solver
    (setf (objective prob) objective)
    (setf solver (make-instance 'cplex-solver :problem prob))


    ;; Optimize
    (setf return-status (solve solver))

    ;; (write-to-file solver "socp-simple-car-test.lp")





    (format t "~&tf= ~a" (assignment (get-solution solver) tf))
    ;; (format t "~&Values:~%~{~s: ~a, ~}" (get-sol-values solver
    ;;                                                  ctx cty))
    (let ((dt (- (assignment (get-solution solver) tf) (assignment (get-solution solver) t0))))
      (format t "~&ctx: ~a, cty: ~a~%cx: ~a, cy: ~a~%bf: ~a"
              (assignment (get-solution solver) ctx) (assignment (get-solution solver) cty)
              (/ (assignment (get-solution solver) ctx) dt) (/ (assignment (get-solution solver) cty) dt)
              (assignment (get-solution solver) bf)))


    (is (eq +status-optimal+ return-status))

    (is (similar? 9.142857534081974 (assignment (get-solution solver) tf)))
    (is (similar? 30 (assignment (get-solution solver) bf)))
    (is (similar? 8 (assignment (get-solution solver) xf)))
    (is (similar? 4 (assignment (get-solution solver) yf)))

    #+nil
    (progn
      (is (eq +status-infeasible+ return-status))
      ;; Make sure the solution is (1-sqrt(2)/2, 1-sqrt(2)/2)
      (is (similar? (- 1 (/ (sqrt 2) 2)) (assignment (get-solution solver) x)))
      (is (similar? (- 1 (/ (sqrt 2) 2)) (assignment (get-solution solver) y)))
      ;; Make sure the objective is (sqrt(2) - 1.0)^2
      (is (similar? (expt (- (sqrt 2) 1) 2) (objective-value (get-solution solver)))))))
