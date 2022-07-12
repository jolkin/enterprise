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

;;;; Original Author:
;;;;   Brian C. Williams (ITC and ITC with conditional variables).

(in-package :cl-user)

(defpackage :ITC (:use
                  #:cl
                  #:mtk-utils
                  #:mtk-utils-infinity
                  #:cs)

            ;; (:shadowing-import-from :CS "CONSISTENT?")
            (:shadow "QUEUE-EMPTY?"
                     "STATE-VARIABLE-DOMAIN")
            ;; Above imported from both state-space and constraint-system, but never used.
            ;; Cancels both imports.
            (:export

             ;; From stn-defs.lisp and itc-stn-defs.lisp

             ;; Interface variable
             "*DEFAULT-STN*"

             ;; STN Object
             "ITC-STN"
             "STN"
             "START" ;; The default name for the START event.
             "*DEFAULT-START-EVENT-NAME*"
             "STN-NAME"
             "STN-START"
             "STN-EVENTS"
             "STN-CONSTRAINTS"
             "STN-EVENT-HT"

             ;; EVENT Object
             "EVENT-NAME"
             "EVENT-NETWORK"
             "EVENT-LB"
             "EVENT-UB"
             "EVENT-LB-SUPPORT"
             "EVENT-UB-SUPPORT"

             ;; Simple Temporal Constraint Object
             "ITC-STC"
             "STC-SOURCE"
             "STC-START"
             "STC-END"
             "STC-LB"
             "STC-UB"
             "RELAXABLE-STC"
             "STC-LB-RELAXABLE?"
             "STC-LB-COST-RATIO"
             "STC-LB-RELAXED?"
             "STC-RELAXED-LB"
             "STC-UB-RELAXABLE?"
             "STC-UB-COST-RATIO"
             "STC-UB-RELAXED?"
             "STC-RELAXED-UB"

             "APPLY-RELAXATION"
             "UNDO-RELAXATION"

             "STC-D-EDGES"
             "STC-LB-CONSEQUENT"
             "STC-UB-CONSEQUENT"
             "STC?"
             "STC-REMOVED?"

             ;; stc-propagated?
             ;; stc-in-conflict?
             "PRINT-STC!"

             "STATE-ASSIGNMENT-VARIABLE"
             "STATE-ASSIGNMENT-VALUE"
             "STATE-VARIABLE-NAME"

             ;; STC related functions
             "SET-LB-SUPPORT-RELATION!"
             "SET-UB-SUPPORT-RELATION!"
             "CLEAR-LB-SUPPORT-RELATION!"
             "CLEAR-UB-SUPPORT-RELATION!"

             "DO-INSERTED-D-EDGES" ;; Macro

             "STC-GUARD-TO-STATE-ASSIGNMENT-W-TRUTH-DESCRIPTION"

             ;; From manipulate-stn.lisp

             "NEW-CONSTRAINT"
             "INSERT-NEW-CONSTRAINT"

             ;; get-assignment

             ;; assign!
             ;; unassign!

             ;; assert!
             ;; unassert!

             ;; insert-constraint
             "REMOVE-CONSTRAINT"

             "GET-EVENT"
             "FIND-EVENT"

             "PRINT-STN!"

             "CONSISTENT-STN?"
             "EVENT-TIME"
             "EVENT-SUPPORT"
             ;; event-consequences

             ;; From manipulate-itc-stn
             "EVENT-TIME-BOUNDS"
             "EVENT-PAIR-TIME-BOUND"

             ;; From propagate-ub.lisp
             "STN-INITIALIZE!"

             ;; from consistency.lisp
             ;; "CONSISTENT?"
             ;; consistent-with?
             ;; inconsistent-with?

             ;; from compile-stn.lisp
             "APSP-FLOYD-WARSHALL!"

             ;; from query-apsp.lisp
             "EVENT-PAIR-TIGHT-BOUND"
             "REVERT-TO-ITC-STN!"

             ;;from dispatch-stn.lisp
             "NEXT-TIME-WITH-EPISODES"
             "STN-DISPATCH"
             "DISPATCH-UNCOMPLETED-EPISODES"
             "INCOMPLETE-EPISODES"
             "DISPATCH-WAITING-FOR-EPISODE"
             "A"
             "WAITING-FOR-EPISODE"))
