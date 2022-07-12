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
;;;;   Peng Yu and Eric Timmons

(in-package #:asdf/user)

(asdf:defsystem #:lpsolve-cffi
  :serial t
  :description "A CFFI interface to LPSOLVE."
  :version (:read-file-form "lpsolve-cffi/version.lisp-expr")
  :author "MIT MERS - Peng Yu and Eric Timmons"
  :defsystem-depends-on (#:cffi-grovel)
  :pathname "lpsolve-cffi/src"
  :components ((:file "package")
               (:file "load-library")
               (:cffi-grovel-file "grovel")
               (:file "foreign-types")
               (:file "lpsolve-cffi")
               (:file "verification"))
  :in-order-to ((test-op (load-op :lpsolve-cffi/tests)))
  :perform (test-op :after (op c)
                    (unless (symbol-call :fiveam :run! :lpsolve-cffi)
                      (error "Test failure")))
  :depends-on (#:cffi))

(asdf:defsystem #:lpsolve-cffi/tests
  :serial t
  :description "Tests for the CPLEX-CFFI system."
  :author "MIT MERS"
  :pathname "lpsolve-cffi/tests"
  :components ((:file "package")
               (:file "test-framework")
               (:file "lpsolve"))
  :depends-on (#:lpsolve-cffi #:fiveam))
