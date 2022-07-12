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

(in-package #:asdf/user)

(defsystem #:ipopt-cffi
  :serial t
  :description "A CFFI interface to IPOpt (Interior Point Optimizer)."
  :defsystem-depends-on (#:cffi-grovel)
  :version (:read-file-form "ipopt-cffi/version.lisp-expr")
  :author "MIT MERS"
  :pathname "ipopt-cffi/src"
  :components ((:file "package")
               (:file "load-library")
               (:cffi-grovel-file "grovel")
               (:file "foreign-types")
               (:file "ipopt-problem")
               (:file "foreign-arrays")
               (:file "foreign-callbacks")
               (:file "foreign-functions")
               (:file "ipopt-cffi"))
  :in-order-to ((test-op (load-op :ipopt-cffi/test)))
  :perform (test-op :after (op c)
                    (unless (symbol-call :fiveam :run! :ipopt-cffi)
                      (error "Test failure")))
  :depends-on (#:cffi #:trivial-garbage))

(defsystem #:ipopt-cffi/test
  :serial t
  :description "Tests for the IPOpt-CFFI system."
  :author "MIT MERS"
  :pathname "ipopt-cffi/tests"
  :components ((:file "package")
               (:file "test-framework")
               (:file "quadratic")
               (:file "hs071"))
  :depends-on (#:ipopt-cffi #:fiveam))
