;;;; Copyright (c) 2011 Massachusetts Institute of Technology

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
;;;;   David Wang

(in-package #:abstract-data-types/test)

(in-suite :adt-list)

(defun test-list-interface (make-list-fn)
  (test-list-add make-list-fn)
  (test-list-add-all-list make-list-fn)
  (test-list-add-all-array make-list-fn)
  (test-list-get make-list-fn)
  (test-list-insert make-list-fn)
  (test-list-remove-from make-list-fn)
  (test-list-remove-first make-list-fn)
  (test-list-remove-last make-list-fn)
  (test-list-clear make-list-fn))

(defun test-tolist-and-size (list elements fail-msg)
  (is (equal elements (coll-tolist list))
      (format nil "~a Not all elements added." fail-msg))
  (is (= (length elements) (coll-size list))
      (format nil "~a Size is not correct." fail-msg)))

(defun test-list-add (make-list-fn)
  "Tests the list interface coll-add!."
  (let ((list (funcall make-list-fn))
        (elements '(a b c d e f g h)))
    ;; add a bunch of symbol pairs
    (dolist (elt elements)
      (coll-add! list elt))
    ;; Test all elements are present
    (test-tolist-and-size list elements "Failed add! on list collection.")))

(defun test-list-add-all-list (make-list-fn)
  "Tests the list interface coll-add-all! for lists."
  (let ((list (funcall make-list-fn))
        (elements '(a b c d e f g h)))
    ;; Add list elements
    (coll-add-all! list elements)
    (test-tolist-and-size list elements "Failed add-all! for lists on list collection.")))

(defun test-list-add-all-array (make-list-fn)
  "Tests the list interface coll-add-all! for arrays."
  (let ((list (funcall make-list-fn))
        (elements '(a b c d e f g h)))
    ;; Add array elements
    (coll-add-all! list (make-array (length elements) :initial-contents elements))
    (test-tolist-and-size list elements "Failed add-all! for arrays on list collection.")))

(defun test-list-get (make-list-fn)
  "Tests the list interface test-coll-get."
  ;; Test the set for adding and getting a single element
  (flet ((make-info (msg) (format nil "Failed get on list collection. ~a" msg)))
    (let ((list (funcall make-list-fn)))
      ;; add a single element
      (coll-add! list 'z)
      ;; test that the single element can be retrieved
      (is (eql 'z (coll-get list 0)) (make-info "Did not get single element.")))
    ;; Test the set for sequential adding of keys
    (let ((list (funcall make-list-fn))
          (elements '(a b c d e f g h)))
      ;; add a bunch of symbol pairs
      (dolist (elt elements) (coll-add! list elt))
      ;; Test that we can get all elements.
      (loop
         for elt in elements
         for i from 0 to (1- (length elements)) do
           (is (equal elt (coll-get list i))
               (make-info "Some elements not gotten.")))
      ;; Test indexing error
      (signals (index-out-of-bounds (make-info "Index out of bounds error not received for -1 index."))
        (coll-get list -1))
      (dotimes (i (length elements))
        (no-signals ((make-info "Index out of bounds error received when index were in bounds."))
                    (coll-get list i)))
      (signals (index-out-of-bounds (make-info "Index out of bounds error not received for index 8 for 8 element list."))
        (coll-get list (length elements))))
    (let ((list (funcall make-list-fn)))
      ;; Test indexing error on empty list
      (signals (index-out-of-bounds (make-info "Index out of bounds error not received for index -1 for empty list."))
        (coll-get list -1))
      (signals (index-out-of-bounds (make-info "Index out of bounds error not received for index 0 for empty list."))
        (coll-get list 0)))
    (let ((list (funcall make-list-fn)))
      ;; Test ignore-index-error parameter.
      (no-signals ((make-info "An index-out-of-bounds error was thrown despite being suppressed."))
                  (coll-get list -1 :ignore-index-error t))
      (no-signals ((make-info "An index-out-of-bounds error was thrown despite being suppressed."))
                  (coll-get list 0 :ignore-index-error t))
      ;; Test ignore-index-error and default return value.
      (is (eql 'junk (coll-get list -1 :ignore-index-error t :default 'junk))
          (make-info "The default argument was not returned when index error was ignored.")))))


(defun test-list-insert (make-list-fn)
  "Tests the list interface coll-insert."
  ;; Test the set for sequential adding of keys
  (let ((list (funcall make-list-fn))
        (cases '((0 a (a))
                 (0 b (b a))
                 (1 c (b c a))
                 (3 d (b c a d))
                 (3 b (b c a b d)))))
    ;; Test element-by-element insertion
    (loop for case in cases do
         (no-signals ((format nil "Failed insert test. Add ~a at index ~a resulted in error.~%" (second case) (first case)))
           (coll-insert! list (first case) (second case)))
         (is (equal (third case) (coll-tolist list))
             (format nil "Failed insert test. Add ~a at index ~a.~%" (second case) (first case))))))

(defun test-list-remove-from (make-list-fn)
  "Tests the list interface coll-remove-from."
  ;; Test the set for sequential adding of keys
  (let ((list (funcall make-list-fn))
        (elements '(a b c d e f g h))
        (cases '((7 (t h) (a b c d e f g))
                 (0 (t a) (b c d e f g))
                 (0 (t b) (c d e f g))
                 (2 (t e) (c d f g))
                 (2 (t f) (c d g)))))
    ;; add a bunch of symbol pairs
    (loop for elt in elements do
         (coll-add! list elt))
    ;; Test element-by-element removal
    (loop for case in cases do
         (is (equal (second case) (multiple-value-list (coll-remove-from! list (first case))))
             (format nil "Failed removal test. Item removed from index ~a did not result in correct return values." (first case)))
         (is (equal (third case) (coll-tolist list))
             (format nil "Failed removal test. Removal from index ~a did not result in list ~a." (first case) (third case))))))

(defun test-list-remove-first (make-list-fn)
  "Tests the list interface coll-remove-first."
  ;; Test the set for sequential adding of keys
  (let ((list (funcall make-list-fn))
        (elements '(a b c d e f g h)))
    ;; add a bunch of symbol pairs
    (dolist (elt elements)
      (coll-add! list elt))
    ;; Test element-by-element removal
    (dotimes (i (length elements))
      (is (equal `(t ,(nth i elements))
                 (multiple-value-list (coll-remove-first! list)))
          (format nil "Failed remove first test. ~a removal did not result in correct return values." i))
      (is (equal (nthcdr (+ i 1) elements)
                 (coll-tolist list))
          (format nil "Failed remove first test. ~a removal did not result in list ~a." i (nthcdr (+ i 1) elements))))
    ;; Test remove first with error.
    (signals (index-out-of-bounds "Failed remove first test. Remove first from empty list did not result in index error.")
      (coll-remove-first! list))
    ;; Test remove first with error suppressed.
    (no-signals ("Failed remove first test. Remove first from empty resulted in index error despite error being suppressed.")
      (coll-remove-first! list :ignore-index-error t))))


(defun test-list-remove-last (make-list-fn)
  "Tests the list interface coll-remove-last."
  ;; Test the set for sequential adding of keys
  (let ((list (funcall make-list-fn))
        (elements '(a b c d e f g h)))
    ;; add a bunch of symbol pairs
    (loop for elt in elements do
         (coll-add! list elt))
    ;; Test element-by-element removal
    (let ((reverse-elements (reverse elements)))
      (dotimes (i (length elements))
        (is (equal `(t ,(nth i reverse-elements))
                   (multiple-value-list (coll-remove-last! list)))
            (format nil "Failed remove last test. ~a removal did not result in correct return values." i))
        (is (equal (reverse (nthcdr (+ i 1) reverse-elements))
                   (coll-tolist list))
            (format nil "Failed remove last test. ~a removal did not result in list ~a." i (reverse (nthcdr (+ i 1) reverse-elements))))))
    ;; Test remove first with error.
    (signals (index-out-of-bounds "Failed remove last test. Remove last from empty list did not result in index error.")
      (coll-remove-last! list))
    ;; Test remove first with error suppressed.
    (no-signals ("Failed remove last test. Remove last from empty resulted in index error despite error being suppressed.")
                (multiple-value-list (coll-remove-last! list :ignore-index-error t)))))

(defun test-list-clear (make-list-fn)
  (let ((list (funcall make-list-fn))
        (elements '(1 2 3 4 5 6 7 8 9 10)))
    ;; Add a single list element
    (coll-add! list 'a)
    ;; Clear the list
    (coll-clear! list)
    (test-tolist-and-size list '() "Failed to clear list during add-all! for lists on list collection.")
    ;; Add list elements
    (coll-add-all! list elements)
    (test-tolist-and-size list elements "Failed add-all! for lists on list collection.")
    ;; Clear the list
    (coll-clear! list)
    (test-tolist-and-size list '() "Failed to clear list during add-all! for lists on list collection.")))
