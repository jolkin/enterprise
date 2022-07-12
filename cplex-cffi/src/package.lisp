;;;; Copyright (c) 2014-2022 Massachusetts Institute of Technology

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

(cl:defpackage #:cplex-cffi
  (:use #:cl)
  (:local-nicknames (#:bind #:claw-cplex-bindings))
  (:export
   #:+infinity+

   #:open-cplex
   #:close-cplex
   #:get-cplex-version

   #:create-cplex-problem
   #:free-cplex-problem

   #:new-column
   #:get-column-index-by-name

   #:change-objective
   #:change-objective-sense

   #:new-row
   #:new-qconstr
   #:change-coefficient
   #:change-qp-coefficient
   #:get-row-index-by-name
   #:new-indicator-constraint

   #:lpopt
   #:mipopt
   #:qpopt

   #:get-obj-val
   #:get-status
   #:get-x

   #:get-and-refine-conflicts

   #:write-prob))
