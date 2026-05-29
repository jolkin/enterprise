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
;;;;   David C. Wang

(defclass elem-class ()
  ((elem :type list
         :accessor elem
         :initarg :elem
         :initform ()
         :documentation "")))

(defclass test-class ()
  ((x :type elem-class
      :accessor x
      :initarg :x
      :initform 0
      :documentation "")
   (y :type elem-class
      :accessor y
      :initarg :y
      :initform 0
      :documentation "")
   (z :type elem-class
      :accessor z
      :initarg :z
      :initform 0
      :documentation "")))

;;------------------------------------------------------------
;; VERSION ONE - defmethod
;;------------------------------------------------------------

(defmethod make-test-class-1 ((x elem-class) (y elem-class) (z elem-class)
                      &optional (instance nil))
  (unless instance (setf instance (allocate-instance (find-class 'test-class))))
  (setf (slot-value instance 'x) x)
  (setf (slot-value instance 'y) y)
  (setf (slot-value instance 'z) z)
  instance)

;;------------------------------------------------------------
;; VERSION TWO - defun with assert
;;------------------------------------------------------------

(defun make-test-class-2 (x y z
                      &optional (instance nil))
  (assert (typep x 'elem-class))
  (assert (typep y 'elem-class))
  (assert (typep z 'elem-class))
  (unless instance (setf instance (allocate-instance (find-class 'test-class))))
  (setf (slot-value instance 'x) x)
  (setf (slot-value instance 'y) y)
  (setf (slot-value instance 'z) z)
  instance)

;;------------------------------------------------------------
;; VERSION THREE - defun without assert
;;------------------------------------------------------------

(defun make-test-class-3 (x y z
                      &optional (instance nil))
  (unless instance (setf instance (allocate-instance (find-class 'test-class))))
  (setf (slot-value instance 'x) x)
  (setf (slot-value instance 'y) y)
  (setf (slot-value instance 'z) z)
  instance)

;;------------------------------------------------------------
;; VERSION FOUR - defun without assert
;;------------------------------------------------------------

(defun make-test-class-4 (x y z
                      &optional (instance nil))
  (unless instance (setf instance (allocate-instance (find-class 'test-class))))
  (setf (slot-value instance 'x) x)
  (setf (slot-value instance 'y) y)
  (setf (slot-value instance 'z) z)
  instance)

;;------------------------------------------------------------
;; TEST SPEED
;;------------------------------------------------------------

;; try with 10000000
(defun characterize-make (iter)
  (let ((ex (make-instance 'elem-class))
        (ey (make-instance 'elem-class))
        (ez (make-instance 'elem-class)))
    (let* ((time (get-internal-run-time)))
      (loop for i from 0 to iter do (make-test-class-1 ex ey ez))
      (setq time (/ (- (get-internal-run-time) time) internal-time-units-per-second))
      (format t "V1, elapsed time: ~$ secs~%" time))
    (let* ((time (get-internal-run-time)))
      (loop for i from 0 to iter do (make-test-class-2 ex ey ez))
      (setq time (/ (- (get-internal-run-time) time) internal-time-units-per-second))
      (format t "V2, elapsed time: ~$ secs~%" time))
    (let* ((time (get-internal-run-time)))
      (loop for i from 0 to iter do (make-test-class-3 ex ey ez))
      (setq time (/ (- (get-internal-run-time) time) internal-time-units-per-second))
      (format t "V3, elapsed time: ~$ secs~%" time))
    (let* ((time (get-internal-run-time)))
      (loop for i from 0 to iter do (make-test-class-4 ex ey ez))
      (setq time (/ (- (get-internal-run-time) time) internal-time-units-per-second))
      (format t "V4, elapsed time: ~$ secs~%" time))))
