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

(in-package :num-opt/models)

(defclass num-opt-solution ()
  ((problem
    :initarg :problem
    :initform nil
    :reader problem
    :documentation "A pointer to the optimization problem solved by this
    solution."))
  (:documentation "This is the base class that indicates an object is a solution
  to a numeric optimization problem. Solvers may provide specialized solution
  repersentations that, for example, read the solution directly from foreign
  code instead of marshalling it directly into a Lisp data structure. If solvers
  do that, they need to extend this class to indicate it still represents a
  solution."))

(defgeneric status-code (solution)
  (:documentation "Provides the status code taken directly from the native
  solver."))

(defgeneric objective-value (solution)
  (:documentation "Provides the objective value as computed by the solver."))

(defgeneric assignment (solution variable)
  (:documentation "Returns the value of VARIABLE in SOLUTION."))

(defclass standard-solution (num-opt-solution)
  ((assignment-ht
    :initarg :assignment-ht
    :initform (make-hash-table :test #'equal)
    :reader assignment-ht
    :documentation "An assignment is a hashtable that maps variables to values.")
   (objective-value
    :initarg :objective-value
    :initform nil
    :reader objective-value
    :documentation "The value of the objective expression evaluated on the
    assignment.")
   (status-code
    :initarg :status-code
    :initform (error "Need to provide status-code.")
    :reader status-code
    :documentation "The status-code returned by the solver."))
  (:documentation "This class is used by solvers that immediately marshal a
  solution into a Lisp data structure."))

(defmethod assignment ((solution standard-solution) variable)
  "Look up the variable in the hash table."
  (gethash variable (assignment-ht solution)))

(defmethod print-object ((x num-opt-solution) stream)
  (with-slots (assignment objective-value status-code problem) x
    (format stream "<OPTIMIZATION-SOLUTION for PROBLEM NAME:~a~%OBJECTIVE-VALUE:~a~%STATUS-CODE:~a~%ASSIGNMENT:~a~%>"
            (name problem)
            objective-value
            status-code
            assignment)))
