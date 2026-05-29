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

(asdf:defsystem #:tpn
  :name "TPN"
  :version (:read-file-form "version.lisp-expr")
  :description "MERS Toolkit: Temporal Plan Network"
  :author "Brian C. Williams, Steve Levine, Peng Yu, Eric Timmons, David Wang"
  :maintainer "MIT MERS Group"
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "tpn-defs" :depends-on ("package"))
               (:module
                "visualization"
                :serial t
                :components ((:file "tpn2dot")))
               (:module
                "serialization"
                :serial t
                :components ((:file "tpn-serialization")))
               (:file "tpn2stn")
               (:file "infinity"))

  :depends-on ((:version #:temporal-networks "1.3.0")
               #:iterate
               #:alexandria
               ;; used by tpn2dot.lisp
               #:simple-dot
               #:float-features))
