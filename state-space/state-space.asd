;;;; Copyright (c) 2009 Massachusetts Institute of Technology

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
;;;;   Patrick R. Conrad

(asdf:defsystem #:state-space
  :name "state-space"
  :version (:read-file-form "version.lisp-expr")
  :description "MERS Toolkit: State Space"
  :author "Patrick R. Conrad"
  :maintainer "MIT MERS Group"
  :serial t
  :components ((:file "memoize")
			   (:file "package")			   
			   (:file "state-space-defs"
 					  :depends-on ("package"))
               (:file "state-space-manip"
 					  :depends-on ("package" "state-space-defs"))
			   (:file "clause"
					  :depends-on ("package" "state-space-defs"))
			   (:file "conflicts"
					  :depends-on ("package" "clause" "memoize" "state-space-defs")))
  :in-order-to ((asdf:test-op (asdf:load-op "state-space/test")))
  :perform (asdf:test-op (op c) (uiop:symbol-call :fiveam :run! :state-space)))


(asdf:defsystem "state-space/test"
  :version (:read-file-form "version.lisp-expr")
  :description "Tests of State Space"
  :pathname "test"
  :depends-on (#:fiveam
               #:state-space)

  :components
  ((:file "package")
   (:file "state-space" :depends-on ("package"))))
