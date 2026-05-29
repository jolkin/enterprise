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

(in-package :ipopt-cffi)

(defvar *active-problem* nil "Used to store a reference to the current
problem so that the callback functions can easily reference its
slots.")

(defstruct (ipopt-problem (:constructor %make-ipopt-problem))
  ;; Pointer to the foreign object representing the problem.
  (pointer nil)
  ;; The number of variables in the problem.
  (num-variables nil)
  ;; The number of constraints in the problem.
  (num-constraints nil)
  ;; The function handle for evaluating the objective function.
  (objective-fn nil)
  ;; The function handle for evaluating the gradient of the objective function.
  (objective-gradient-fn nil)
  ;; The function handle for evaluating the constraints.
  (constraint-fn nil)
  ;; The function handle for evaluating the jacobian of the constraints.
  (constraint-jacobian-fn nil)
  ;; The function handle for evaluating the structure of the jacobian of the constraints.
  (constraint-jacobian-structure-fn nil))

(defmethod translate-to-foreign (value (type ipopt-problem-ptr))
  (declare (type ipopt-problem value))
  ;; Translate to a foreign object by just returning the pointer.
  (ipopt-problem-pointer value))
