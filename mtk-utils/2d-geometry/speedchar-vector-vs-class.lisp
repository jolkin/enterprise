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

;;------------------------------------------------------------
;; VERSION ONE
;;------------------------------------------------------------

(defun make-2d-point1 (x y)
  `#(,x ,y))

(defmethod x1 ((point vector))
  (aref point 0))

(defmethod y1 ((point vector))
  (aref point 1))


;;------------------------------------------------------------
;; VERSION TWO
;;------------------------------------------------------------

(defclass 2d-point2 ()
  ((coordinates :type vector
                :accessor coordinates
                :initarg :coordinates
                :initform #(0 0)
                :documentation "")))

(defun make-2d-point2 (x y)
  (make-instance '2d-point2 :coordinates `#(,x ,y)))

(defmethod x2 ((point 2d-point2))
  (aref (coordinates point) 0))

(defmethod y2 ((point 2d-point2))
  (aref (coordinates point) 1))


;;------------------------------------------------------------
;; VERSION THREE
;;------------------------------------------------------------

(defclass 2d-point3 ()
  ((x :type number
      :accessor x3
      :initarg :x
      :initform 0
      :documentation "")
   (y :type number
      :accessor y3
      :initarg :y
      :initform 0
      :documentation "")))

(defun make-2d-point3 (x y)
  (make-instance '2d-point3 :x x :y y))


;;------------------------------------------------------------
;; VERSION FOUR
;;------------------------------------------------------------

(defun make-2d-point4 (x y)
  `(,x ,y))

(defmethod x4 ((point list))
  (first point))

(defmethod y4 ((point list))
  (second point))

;;------------------------------------------------------------
;; TEST SPEED
;;------------------------------------------------------------

;; try with 1000000
(defun characterize-make (iter)
  (let* ((time (get-internal-run-time)))
    (loop for i from 0 to iter do (make-2d-point3 1 1))
    (setq time (/ (- (get-internal-run-time) time) internal-time-units-per-second))
    (format t "V3, elapsed time: ~$ secs~%" time))
  (let* ((time (get-internal-run-time)))
    (loop for i from 0 to iter do (make-2d-point1 1 1))
    (setq time (/ (- (get-internal-run-time) time) internal-time-units-per-second))
    (format t "V1, elapsed time: ~$ secs~%" time))
  (let* ((time (get-internal-run-time)))
    (loop for i from 0 to iter do (make-2d-point2 1 1))
    (setq time (/ (- (get-internal-run-time) time) internal-time-units-per-second))
    (format t "V2, elapsed time: ~$ secs~%" time))
  (let* ((time (get-internal-run-time)))
    (loop for i from 0 to iter do (make-2d-point4 1 1))
    (setq time (/ (- (get-internal-run-time) time) internal-time-units-per-second))
    (format t "V4, elapsed time: ~$ secs~%" time)))

;; try with 10000000
(defun characterize-get-x (iter)
  (let* ((time (get-internal-run-time))
         (point (make-2d-point3 1 1)))
    (loop for i from 0 to iter do (x3 point))
    (setq time (/ (- (get-internal-run-time) time) internal-time-units-per-second))
    (format t "V3, elapsed time: ~$ secs~%" time))
  (let* ((time (get-internal-run-time))
         (point (make-2d-point1 1 1)))
    (loop for i from 0 to iter do (x1 point))
    (setq time (/ (- (get-internal-run-time) time) internal-time-units-per-second))
    (format t "V1, elapsed time: ~$ secs~%" time))
  (let* ((time (get-internal-run-time))
         (point (make-2d-point2 1 1)))
    (loop for i from 0 to iter do (x2 point))
    (setq time (/ (- (get-internal-run-time) time) internal-time-units-per-second))
    (format t "V2, elapsed time: ~$ secs~%" time))
  (let* ((time (get-internal-run-time))
         (point (make-2d-point4 1 1)))
    (loop for i from 0 to iter do (x4 point))
    (setq time (/ (- (get-internal-run-time) time) internal-time-units-per-second))
    (format t "V4, elapsed time: ~$ secs~%" time)))

;; try with 10000000
(defun characterize-get-y (iter)
  (let* ((time (get-internal-run-time))
         (point (make-2d-point1 1 1)))
    (loop for i from 0 to iter do (y1 point))
    (setq time (/ (- (get-internal-run-time) time) internal-time-units-per-second))
    (format t "V1, elapsed time: ~$ secs~%" time))
  (let* ((time (get-internal-run-time))
         (point (make-2d-point2 1 1)))
    (loop for i from 0 to iter do (y2 point))
    (setq time (/ (- (get-internal-run-time) time) internal-time-units-per-second))
    (format t "V2, elapsed time: ~$ secs~%" time))
  (let* ((time (get-internal-run-time))
         (point (make-2d-point3 1 1)))
    (loop for i from 0 to iter do (y3 point))
    (setq time (/ (- (get-internal-run-time) time) internal-time-units-per-second))
    (format t "V3, elapsed time: ~$ secs~%" time))
  (let* ((time (get-internal-run-time))
         (point (make-2d-point4 1 1)))
    (loop for i from 0 to iter do (y4 point))
    (setq time (/ (- (get-internal-run-time) time) internal-time-units-per-second))
    (format t "V4, elapsed time: ~$ secs~%" time)))
