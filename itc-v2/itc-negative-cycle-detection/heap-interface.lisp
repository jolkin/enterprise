;;;; Copyright (c) 2013 Massachusetts Institute of Technology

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

(in-package :itc-v2)

;; The following is the original implementation using cl-heap

;; (defun make-heap (&key key)
;;   (if key
;;       (make-instance 'cl-heap:fibonacci-heap :sort-fun #'< :key key)
;;       (make-instance 'cl-heap:fibonacci-heap :sort-fun #'<)))

;; (defun peek-at-heap (heap)
;;   "Returns the first item in the heap."
;;   (cl-heap:peep-at-heap heap))

;; (defun add-to-heap (heap item)
;;   "Returns the item itself, and an index-key of the item in heap."
;;   (cl-heap:add-to-heap heap item))

;; (defun delete-from-heap (heap index-key)
;;   "Remove the item indexed by index-key from heap."
;;   (cl-heap:delete-from-heap heap index-key))

;; (defun empty-heap-p (heap)
;;   "Returns T if heap is empty."
;;   (cl-heap:is-empty-heap-p heap))

;; (defun decrease-key (heap index-key new-value)
;;   "Decrease the value of key in heap."
;;   (cl-heap:decrease-key heap index-key new-value))

;; The following is an implementation using pileup

(defun make-heap (&key key)
  (pileup:make-heap #'< :key key))

(defun peek-at-heap (heap)
  "Returns the first item in the heap."
  (pileup:heap-top heap))

(defun add-to-heap (heap item)
  "Returns the item itself, and an index-key of the item in heap."
  (pileup:heap-insert item heap)
  (values item item))

(defun delete-from-heap (heap index-key)
  "Remove the item indexed by index-key from heap."
  (pileup:heap-delete index-key heap))

(defun heap-empty-p (heap)
  "Returns T if heap is empty."
  (pileup:heap-empty-p heap))

(defun decrease-key (heap index-key new-value)
  "Decrease the value of key in heap."
  (declare (ignore heap index-key new-value))
  (error "Decrease key is not implemented in pileup."))
