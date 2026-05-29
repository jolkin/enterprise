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

(defcfun ("CreateIpoptProblem" %create-ipopt-problem) :pointer
  (num-variables :int)
  (variable-lower-bounds number-array)
  (variable-upper-bounds number-array)
  (num-constraints :int)
  (constraint-lower-bounds number-array)
  (constraint-upper-bounds number-array)
  (num-jacobian-nonzero-elements :int)
  (num-hessian-nonzero-elements :int)
  (index-style :int)
  (eval-f :pointer)
  (eval-g :pointer)
  (eval-grad-f :pointer)
  (eval-jac-g :pointer)
  (eval-h :pointer))

;; On allegro, foreign function calls can choose to release the heap (or
;; not). CFFI writes foreign function definitions that always release the
;; heap. This means that if a foreign function is called in an environment where
;; interrupts are not allowed, Allegro will signal an error. Normally this is
;; not an issue, but %FREE-IPOPT-PROBLEM can be called at ANY time once the
;; garbage collector is run. It has been observed that a call to INTERN can
;; trigger a GC which then releases an IPOPT problem, calling
;; FreeIpoptProblem. It seems that interrupts are not allowed during an intern,
;; so this signals an error. the following defines a foreign function for
;; allegro only that prevents FreeIpoptProblem from releasing the heap.
#+(and allegro (version>= 8 1))
(ff:def-foreign-call (%free-ipopt-problem "FreeIpoptProblem")
    (:foreign-address)
  :returning nil
  :call-direct t
  :arg-checking nil
  :strings-convert nil
  :release-heap :never)

#-(and allegro (version>= 8 1))
(defcfun ("FreeIpoptProblem" %free-ipopt-problem) :void
  ;; Pass the pointer directly here because this is (currently) only
  ;; used by the finalizer and it won't have access to the problem
  ;; object.
  (problem :pointer))

(defcfun ("AddIpoptStrOption" %add-ipopt-str-option) bool
  (problem ipopt-problem)
  (keyword :string)
  (value :string))

(defcfun ("AddIpoptNumOption" %add-ipopt-num-option) bool
  (problem ipopt-problem)
  (keyword :string)
  (value :double))

(defcfun ("IpoptSolve" %ipopt-solve) application-return-status
  (problem ipopt-problem)
  (starting-point :pointer)
  (constraint-values :pointer)
  (objective-value :pointer)
  (mult-g :pointer)
  (mult-x-l :pointer)
  (mult-x-u :pointer)
  (user-data :pointer))
