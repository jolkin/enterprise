;;;; Copyright (c) 2012 Massachusetts Institute of Technology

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
;;;;   Seung H. Chung, David C. Wang

(defsystem #:simple-dot
  :name "A simple interface for GraphViz's dot executable."
  :version "0.2.1"
  :description ""
  :author "David Wang"
  :maintainer "MIT MERS Group"
  :pathname "simple-dot"
  :components ((:file "package")
               (:file "dot" :depends-on ("package"))
               (:file "indent" :depends-on ("package")))
  :in-order-to ((test-op (load-op #:simple-dot/test)))
  :perform (test-op (op c) (unless (symbol-call :fiveam :run! :simple-dot)
                             (error "Test failure")))
  :depends-on (#:cl-fad))

(defsystem #:simple-dot/test
  :name "Test suite for simple-dot"
  :author "David Wang"
  :maintainer "MIT MERS Group"
  :pathname "simple-dot/tests/"
  :components ((:file "package")
               (:file "test-dot" :depends-on ("package")))
  :depends-on (#:simple-dot #:fiveam))
