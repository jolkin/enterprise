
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

(in-package #:abstract-data-types/test)

(def-suite :abstract-data-types :description "Test suite for Abstract Data Types.")

(def-suite :adt-list :in :abstract-data-types :description "Test suite for list interface in Abstract Data Types.")
(def-suite :adt-smart-list :in :abstract-data-types :description "Test suite for smart-list in Abstract Data Types.")
(def-suite :adt-arraylist :in :abstract-data-types :description "Test suite for arraylist in Abstract Data Types.")
(def-suite :adt-doubly-linked-list :in :abstract-data-types :description "Test suite for doubly-linked-list in Abstract Data Types.")
(def-suite :adt-linked-hashmap :in :abstract-data-types :description "Test suite for linked-hashmp in Abstract Data Types.")
(def-suite :adt-linked-hashset :in :abstract-data-types :description "Test suite for linked-hashset in Abstract Data Types.")
(def-suite :adt-dictionary :in :abstract-data-types :description "Test suite for dictionary in Abstract Data Types.")
(def-suite :adt-fibonacci-heap :in :abstract-data-types :description "Test suite for the base implementation of fibonacci heaps.")
(def-suite :adt-ordered-list-queue :in :abstract-data-types :description "Test suite for the implementation of the ordered list queue.")

(defmacro no-signals (reasons-spec &body body)
  "Generates a pass if BODY executes to normal completion. In
other words if body does signal, return-from or throw this test
fails."
  (destructuring-bind (&optional reason-control reason-args) (fiveam::ensure-list reasons-spec)
      `(let ((ok nil))
         (unwind-protect
              (progn
                ,@body
                (setf ok t))
           (if ok
               (fiveam::add-result 'fiveam::test-passed :test-expr ',body)
               (fiveam::process-failure
                :reason ,(if reason-control
                             `(format nil ,reason-control ,@reason-args)
                             `(format nil "Test didn't finish"))
                :test-expr ',body))))))
