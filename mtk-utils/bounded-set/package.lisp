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
;;;;   Seung H. Chung

(defpackage :mtk-utils-bounded-set
  (:nicknames :mtk-bounded-set)
  (:use :cl :mtk-utils-infinity)
  (:export :bound
           :get-value
           :get-inequality
           :make-bound
           :make-lower-bound
           :make-inf-lower-bound
           :make-upper-bound
           :make-inf-upper-bound
           :bound+
           :bound=
           :bound<
           :bound<=
           :bound>
           :bound>=
           :bound-min
           :bound-max

           :interval
           :get-lower-bound
           :get-upper-bound
           :make-interval
           :make-inf-interval
           :interval-intersection
           :interval-to-string))
