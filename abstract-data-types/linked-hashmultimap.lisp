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
;;;;   David C. Wang

(in-package #:abstract-data-types)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; LINKED-HASHMULTIMAP
;; This class allows multiple values to be associated with
;; each key. Multiple values are stored as sets.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass linked-hashmultimap (adt-map linked-hashmap)
  ((ht
    :accessor multimap-ht
    :initarg :ht
    :initform (make-hash-table :test #'equal)
    :documentation "A hashtable that stories entries in lists.")))

(defun make-linked-hashmultimap ()
 (make-instance 'multimap :ht (make-hash-table :test #'equal)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ITERATOR
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; MAP-INTERFACE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmethod map-add ((map linked-hashmultimap) (key t) (value t) &key (replace t) &allow-other-keys))

(defmethod map-remove ((map linked-hashmultimap) (key t) &key &allow-other-keys))

(defmethod map-get ((map linked-hashmultimap) (key t) &key &allow-other-keys))

(defmethod map-clear ((map linked-hashmultimap) &key &allow-other-keys))

(defmethod map-contains ((map linked-hashmultimap) (key t) &key &allow-other-keys))

(defmethod map-size ((map linked-hashmultimap) &key &allow-other-keys))

(defmethod map-empty? ((map linked-hashmultimap) &key &allow-other-keys))

(defmethod map-map ((map linked-hashmultimap) (f function) &key (forward-direction t) &allow-other-keys))

(defmethod make-map-iterator ((map linked-hashmultimap) &key (forward-direction t) &allow-other-keys))

(defmethod map-it-next ((map-iterator linked-hashmultimap-iterator) &key &allow-other-keys))

(defmethod map-it-hasnext ((map-iterator linked-hashmultimap-iterator) &key &allow-other-keys))
