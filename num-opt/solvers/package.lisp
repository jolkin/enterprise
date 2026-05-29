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

(in-package :cl-user)

(uiop:define-package #:num-opt/solvers
    (:use #:cl
          #:num-opt/solvers
          #:num-opt/solvers/base
          #+ipopt #:num-opt/solvers/ipopt
          #+cplex #:num-opt/solvers/cplex
          #+lpsolve #:num-opt/solvers/lpsolve)
  (:export #:get-solution
           #:get-conflicts
           #:solve
           #:solver-available-p
           #:+status-optimal+
           #:+status-numeric-best+
           #:+status-infeasible+
           #:+status-unbounded+
           #:+status-other-failure+
           #:+status-other+

           #:cplex-solver
           #:ipopt-solver
           #:lpsolve-solver

           #:write-to-file))
