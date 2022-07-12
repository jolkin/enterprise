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
;;;;   Peng Yu

(in-package :lpsolve-cffi-tests)

(in-suite :lpsolve-cffi)

(def-test simple-lp-test ()

  "Default tests from LPSolve package"
  (let ((problem (lpsolve-cffi:create-lpsolve-problem))
        (solution (list 0d0 0d0 2d0 0d0)))

    (lpsolve-cffi:new-column problem 2.0d0 nil nil)
    (lpsolve-cffi:new-column problem 3.0d0 nil nil)
    (lpsolve-cffi:new-column problem -2.0d0 nil nil)
    (lpsolve-cffi:new-column problem 3.0d0 nil nil)

    (lpsolve-cffi:new-row problem (list 0d0 3d0 2d0 2d0 1d0) (list 0 1 2 3 4) 4d0 :sense :<=)
    (lpsolve-cffi:new-row problem (list 0d0 0d0 4d0 3d0 1d0) (list 0 1 2 3 4) 3d0 :sense :>=)

    (lpsolve-cffi:change-objective-sense problem nil)
    (format t "Result:~A~%" (lpsolve-cffi:solve-lpsolve-problem problem))
    (format t "Objective: ~A~%" (get-obj-val problem))
    (format t "Variables: ~A~%" (get-x problem))

    (lpsolve-cffi:free-lpsolve-problem problem)))

(def-test simple-milp-test ()

  "Default tests from LPSolve package"
  (let ((problem (lpsolve-cffi:create-lpsolve-problem))
        (solution (list 0d0 0d0 3d0 0d0)))

    (lpsolve-cffi:new-column problem 2.0d0 nil nil)
    (lpsolve-cffi:new-column problem 3.0d0 nil nil)
    (lpsolve-cffi:new-column problem -2.0d0 nil nil :variable-type :integer)
    (lpsolve-cffi:new-column problem 3.0d0 nil nil)

    (lpsolve-cffi:new-row problem (list 0d0 3d0 2d0 2d0 1d0) (list 0 1 2 3 4) 7d0 :sense :<=)
    (lpsolve-cffi:new-row problem (list 0d0 0d0 4d0 3d0 1d0) (list 0 1 2 3 4) 3d0 :sense :>=)

    (lpsolve-cffi:change-objective-sense problem nil)
    (format t "Result:~A~%" (lpsolve-cffi:solve-lpsolve-problem problem))
    (format t "Objective: ~A~%" (get-obj-val problem))
    (format t "Variables: ~A~%" (get-x problem))

    (lpsolve-cffi:free-lpsolve-problem problem)))
