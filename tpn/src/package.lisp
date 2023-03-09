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

(uiop:define-package #:TPN
  (:use #:cl
        #:temporal-networks
        #:simple-dot)

  (:export
   ;; TPN
   #:temporal-plan-network
   #:*tpn-features*
   #:*tpnu-features*
   #:*ptpn-features*
   #:tpn-start-event
   #:tpn-end-event
   #:id

   ;; TPN events
   #:tpn-event

   ;; Temporal constraints and Episodes
   #:simple-guarded-temporal-constraint
   #:simple-guarded-contingent-temporal-constraint
   #:guarded-probabilistic-temporal-constraint
   #:simple-guarded-episode
   #:simple-guarded-contingent-episode
   #:guarded-probabilistic-episode
   #:episode-state-constraint
   #:episode
   #:macro-episode
   #:macro-tpn-id

   ;; Decision Variables
   #:find-decision-variable
   #:decision-variable
   #:decision-variable-value
   #:decision-variable-assignment
   #:decision-variable-value-name
   #:decision-variable-value-utility
   #:decision-variable-value-probability
   #:decision-variable-assignment-variable
   #:decision-variable-assignment-value
   #:decision-variable-domain
   #:decision-variable-at-event
   #:decision-variable-type
   #:do-decision-variables
   #:number-of-decision-variables

   ;; State variables
   #:find-state-variable
   #:state-variable
   #:state-variable-domain
   #:state-variable-constant
   #:state-variable-constant-value
   #:variable-domain
   #:finite-variable-domain
   #:finite-variable-domain-values
   #:continuous-variable-domain
   #:continuous-variable-domain-lowerbound
   #:continuous-variable-domain-upperbound
   #:state-variable-at-event
   #:state-variable-at-event-state-variable
   #:state-variable-at-event-event
   #:state-variable-initial
   #:do-state-variables

   ;; Boolean expressions
   #:boolean-expression
   #:boolean-constant
   #:boolean-conjunction
   #:boolean-disjunction
   #:boolean-negation
   #:condition-boolean-expression
   #:condition-boolean-expression-condition
   #:condition-boolean-expression-values
   #:condition-boolean-expression-when
   #:boolean-conjunction-conjuncts
   #:boolean-disjunction-disjuncts
   #:boolean-negation-expression
   #:boolean-constant-value
   #:boolean-expression-when-at
   #:boolean-expression-when-at-time
   #:boolean-expression-when-between
   #:boolean-expression-when-between-from
   #:boolean-expression-when-between-to
   #:boolean-expression-timepoint
   #:boolean-expression-timepoint-timepoint
   #:boolean-expression-timepoint-offset

   ;; Useful classes
   #:guard
   #:guarded-temporal-network-member
   #:dispatch
   #:dispatchable-temporal-network-member

   ;; Convert TPN to STN
   #:make-stn-from-tpn)

  ;; Also export all symbols from the
  ;; temporal-networks package
  (:reexport :temporal-networks))
