;;;; Copyright (c) 2008-2015 Brian C. Williams, MIT.

;;;; This software may not be redistributed, and can only be retained and used
;;;; with the explicit written consent of the authors, subject to the following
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

;;; To Do:
;;; o Reincorporate looping temporal networks in a plug and play fashion.
(asdf:defsystem #:ITC
  :name #:ITC
  :version "0.1.0"
  :description "MERS Toolkit: Incremental Temporal Consistency"
  :author "Brian C. Williams (ITC, conditional ITC, relaxable ITC)"
  :maintainer "MIT MERS Group"
  :serial t
  :pathname "itc/"
  :components ((:file "package")
                 (:file "constants")
                 (:module #:stn-model
                          :serial t
                          :components ((:file "variables-and-constants")
                                       
                                       (:file "simple-temporal-network")
                                       (:file "event-space")
                                       (:file "event")
                                       
                                       (:file "event-pair")
                                       (:file "d-edge")
                                       (:file "check-input")
                                       
                                       (:file "simple-temporal-constraint")

                                       (:file "create-event")
                                       (:file "manipulate-d-edge")
                                       (:file "create-constraint")
                                      
                                       (:file "print-stn")
                                       (:file "default-stn")
                                       
                                       (:file "relaxable-constraint")))

                 (:module #:incremental-STN
                          :serial t
                          :components ((:file "constants-and-variables")
                                       (:file "enable-tracing")
                                       (:file "fifo-queue")
                                       
                                       (:file "simple-temporal-network")
                                       (:file "event-space")
                                       (:file "constraint")
                                       (:file "event-pair")
                                       (:file "event")

                                       (:file "d-edge")

                                       (:file "manipulate-event")
                                       (:file "manipulate-d-edges")
                                       (:file "modify-constraint")
                                       (:file "manipulate-active-constraint")

                                       (:file "initialize")
                                       (:file "propagate-ub")
                                       (:file "propagate-lb")
                        
                                       (:file "backup-stn")
                                       (:file "conflict")
                                       
                                       (:file "query-check-consistent-support")
                                       (:file "query-event")
                                       
                                       (:file "print-stn")))
                 
                 ;; Removed in support of the basic ITC disclosure.
                 ;; Module needs to be fulled back in in a plug and play manner.
                 ;; (:module #:looping-temporal-networks
                 ;;          :serial t
                 ;;          :components ((:file "ltnp-defs")
                 ;;                       (:file "manipulate-ltnp")))

                 (:module #:stn-scheduling-and-dispatching
                          :serial t
                          :components ((:file "compile-stn")
                                       (:file "filter-stn")
                                       (:file "dispatch-stn")
                                       (:file "query-apsp")))

                 (:module #:tests
                          :serial t
                          :components ((:file "test-conditional-stn")
                                       (:file "test-mixed-conditional-stn")
                                       
                                       (:file "test-stn-scheduling")
                                       (:file "test-relaxable-stn"))))



  :depends-on ((:version #:mtk-utils "0.2.0")
               #:mtk-utils-infinity
               (:version #:constraint-system "0.1.0")
               (:version #:constraint-system/relaxable "0.1.0")))
