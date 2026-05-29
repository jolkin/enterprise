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

(in-package #:ipopt-cffi)

(defun get-version-number ()
  "Returns a values structure with 3 values: major, minor and release
 version numbers. Extracted from IpoptConfig.h header with the
 groveller, as I couldn't find an API call to do it directly."
  (values +ipopt-version-major+ +ipopt-version-minor+
          +ipopt-version-release+))


(defun make-ipopt-problem (num-variables variable-lower-bounds variable-upper-bounds
                           num-constraints constraint-lower-bounds constraint-upper-bounds
                           num-nonzero-jacobian-elements
                           objective-fn objective-gradient-fn constraint-fn constraint-jacobian-fn jacobian-structure-fn)
  "=> ipopt-problem instance

Create an instance of an IPOPT problem. This function allocates
foreign memory using the IPOPT interface. Once the returned object is
garbage collected, the memory will be freed. The arguments to this
function are:

+ `NUM-VARIABLES` the number of variables in this problem.

+ `VARIABLE-LOWER-BOUNDS` a sequence of lower bounds, one for each
variable. These bounds MUST be of type `DOUBLE-FLOAT`.

+ `VARIABLE-UPPER-BOUNDS` a sequence of upper bounds, one for each
variable. These bounds MUST be of type `DOUBLE-FLOAT`.

+ `NUM-CONSTRAINTS` the number of constraints in this problem.

+ `CONSTRAINT-LOWER-BOUNDS` a sequence of lower bounds, one for each
constraint. These bounds MUST be of type `DOUBLE-FLOAT`.

+ `CONSTRAINT-UPPER-BOUNDS` a sequence of upper bounds, one for each
constraint. These bounds MUST be of type `DOUBLE-FLOAT`.

+ `NUM-NONZERO-JACOBIAN-ELEMENTS` the number of nonzero elements in
the jacobian of the constraints.

+ `OBJECTIVE-FN` a function handle to calculate the objective. See
README for more details on its arguments and returns.

+ `OBJECTIVE-GRADIENT-FN` a function handle to calculate the gradient
of objective. See README for more details on its arguments and returns.

+ `CONSTRAINT-FN` a function handle to calculate the constraints. See
README for more details on its arguments and returns.

+ `CONSTRAINT-JACOBIAN-FN` a function handle to calculate the jacobian
of the constraints. See README for more details on its arguments and
returns.

+ `JACOBIAN-STRUCTURE-FN` a function handle to calculate the structure
of the jacobian of the constraints. See README for more details on its
arguments and returns."

  ;; Call IPOpt to allocate the memory necessary for a problem
  ;; instance.
  (let* ((ipopt-problem-ptr
          (%create-ipopt-problem num-variables variable-lower-bounds variable-upper-bounds
                                 num-constraints constraint-lower-bounds constraint-upper-bounds
                                 num-nonzero-jacobian-elements
                                 1
                                 0
                                 ;; Register the internal
                                 ;; functions for
                                 ;; handling the
                                 ;; callbacks.
                                 (callback %eval-f)
                                 (callback %eval-g)
                                 (callback %eval-grad-f)
                                 (callback %eval-jac-g)
                                 (callback %eval-h)))
         (ipopt-problem
          ;; Now instantiate the Lisp wrapper for the problem.
          (%make-ipopt-problem :pointer ipopt-problem-ptr
                               :num-variables num-variables
                               :num-constraints num-constraints
                               :objective-fn objective-fn
                               :objective-gradient-fn objective-gradient-fn
                               :constraint-fn constraint-fn
                               :constraint-jacobian-fn constraint-jacobian-fn
                               :constraint-jacobian-structure-fn jacobian-structure-fn)))
    ;; For now, we aren't providing a way to use a user calculate
    ;; hessian. Tell IPOpt to approximate it.
    (assert (%add-ipopt-str-option ipopt-problem "hessian_approximation" "limited-memory"))
    ;; Register a finalizer so the problem is garbage collected.
    (trivial-garbage:finalize ipopt-problem #'(lambda () (%free-ipopt-problem ipopt-problem-ptr)))
    ;; Return the problem instance.
    ipopt-problem))

(defun solve-ipopt-problem (ipopt-problem starting-point)
  "=> (values x-array objective-value result-status)

Solve the problem, given the initial starting point.

The arguments are:

+ `IPOPT-PROBLEM` a reference to an IPOPT-PROBLEM instance.

+ `STARTING-POINT` a sequence of assignments to each variable, telling
IPOPT from where to start the optimization.

The returns are:

+ `X-ARRAY` a fresh Lisp array containing the values of the variables
upon the termination of IPOPT.

+ `OBJECTIVE-VALUE` the calculate objective value.

+ `RESULT-STATUS` a keyword representing the status returned by
IPOPT. See grovel.lisp for a list of possible statuses."
  ;; Allocate memory for x and the objective value
  (let ((*active-problem* ipopt-problem))
    (let* ((x (foreign-alloc :double :initial-contents starting-point))
           (obj-value (foreign-alloc :double))
           (result-status (%ipopt-solve ipopt-problem x (null-pointer) obj-value (null-pointer) (null-pointer) (null-pointer) (null-pointer))))
      (let ((return-x (make-array (ipopt-problem-num-variables ipopt-problem) :element-type 'double-float))
            (return-obj (mem-ref obj-value :double)))
        (dotimes (i (ipopt-problem-num-variables ipopt-problem))
          (setf (aref return-x i)
                (mem-aref x :double i)))
        ;; Free the memory
        (foreign-free x)
        (foreign-free obj-value)
        ;; Return
        (values return-x return-obj result-status)))))

(defun set-objective-scaling (ipopt-problem scale-factor)
  (assert (typep scale-factor 'double-float))
  (assert (%add-ipopt-num-option ipopt-problem "obj_scaling_factor" scale-factor)))
