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

;;;; Authors:
;;;;   David C. Wang

(in-package #:naming-utils)

(mtk-utils:deftest-suite :test-naming-utils)

(defclass testclass (adt-map)
  ((table
    :type hash-table
    :initform (make-hash-table)
    :initarg :table
    :accessor testtable
    :documentation "")))

(mtk-utils:deftest (test-defmethod-synonym :test-adt) ()
  (defmethod-synonym (testclass-fun1 testclass-fun2) (testclass-method1 testclass-method2) ((tc testclass) key (value t) &key (force t))
                     (multiple-value-bind (old-value there?)
                         (gethash key (testtable tc))
                       (declare (ignore old-value))
                       (if (and there? (not force))
                           nil
                           (setf (gethash key (testtable tc)) value)))))

(mtk-utils:deftest (test-defmethod-alias1 :test-adt) ()
  (defmethod-alias testclass-fun3 (testclass-method3 testclass-method4) ((tc testclass) key (value t) &key (force t))
                   (multiple-value-bind (old-value there?)
                       (gethash key (testtable tc))
                     (declare (ignore old-value))
                     (if (and there? (not force))
                         nil
                         (setf (gethash key (testtable tc)) value)))))

(mtk-utils:deftest (test-defmethod-alias2 :test-adt) ()
  (defmethod-alias testclass-fun4 testclass-method5 ((tc testclass) key (value t) &key (force t))
                   (multiple-value-bind (old-value there?)
                       (gethash key (testtable tc))
                     (declare (ignore old-value))
                     (if (and there? (not force))
                         nil
                         (setf (gethash key (testtable tc)) value)))))
