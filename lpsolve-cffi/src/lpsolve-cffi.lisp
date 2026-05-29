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

;;;; Authors:
;;;;   Peng Yu and Eric Timmons

(in-package :lpsolve-cffi)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Create/Delete Problem
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defcfun ("make_lp" %create-lpsolve-problem)
    lpsolve-problem
  (rows :int)
  (columns :int))

(defun create-lpsolve-problem ()
  (let ((prob (%create-lpsolve-problem 0 0)))
    (assert (not (null-pointer-p prob)))
    prob))

(defcfun ("delete_lp" %free-lpsolve-problem)
    :void
  (problem lpsolve-problem))

(defun free-lpsolve-problem (lpsolve-problem)
  (%free-lpsolve-problem lpsolve-problem))


;; Version number
(defcfun ("lp_solve_version" %get-version)
    :void
  (majorP :pointer)
  (minorP :pointer)
  (releaseP :pointer)
  (buildP :pointer))

(defun get-version-number ()
  "Returns a values structure with 3 values: major, minor and
 release and build version numbers"
  (with-foreign-objects ((majorP :int) (minorP :int)
                         (releaseP :int) (buildP :int))
    (%get-version majorP minorP releaseP buildP)
    (values (mem-ref majorP :int)
            (mem-ref minorP :int)
            (mem-ref releaseP :int)
            (mem-ref buildP :int))))

;; resize_lp
;;  preallocate memory so adding constraints is faster
(defcfun ("resize_lp" %resize-lp)
    (:boolean :unsigned-char)
  (problem lpsolve-problem)
  (rows :int)
  (columns :int))
(defun resize-lp (lpsolve-problem rows columns)
  (assert (%resize-lp lpsolve-problem rows columns)))

;; Add row mode
;;  makes faster loading of constraint specified via
;;  add_constraint, add_constraintex, str_add_constraint
;;  requires the problem to be built as follows
;;  1. make lp
;;  2. set mode
;;  3. set objective
;;  4. set rows
;;  5. set mode
(defun set-add-rowmode (lpsolve-problem on?)
    (assert (%set-add-rowmode lpsolve-problem (cffi:convert-to-foreign on? :boolean))))
(defcfun ("set_add_rowmode" %set-add-rowmode)
    (:boolean :unsigned-char)
  (problem lpsolve-problem)
  (mode :unsigned-char))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Edit Problem
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defcfun ("get_Ncolumns" %get-num-cols)
    :int
  (problem lpsolve-problem))

(defun get-column-count (lpsolve-problem)
  (%get-num-cols lpsolve-problem))

(defcfun ("get_Nrows" %get-num-rows)
    :int
  (problem lpsolve-problem))

(defun get-row-count (lpsolve-problem)
  (%get-num-rows lpsolve-problem))

(defcfun ("set_lowbo" %set-lowbo)
    (:boolean :unsigned-char)
  (problem lpsolve-problem)
  (column :int)
  (value :double))

(defcfun ("set_upbo" %set-upbo)
    (:boolean :unsigned-char)
  (problem lpsolve-problem)
  (column :int)
  (value :double))

(defcfun ("set_binary" %set-binary)
    (:boolean :unsigned-char)
  (problem lpsolve-problem)
  (column :int)
  (must_be_bin :unsigned-char))

(defcfun ("set_int" %set-integer)
    (:boolean :unsigned-char)
  (problem lpsolve-problem)
  (column :int)
  (must_be_int :unsigned-char))

(defcfun ("set_obj" %set-obj)
    (:boolean :unsigned-char)
  (problem lpsolve-problem)
  (column :int)
  (value :double))

(defcfun ("set_col_name" %set-column-name)
    (:boolean :unsigned-char)
  (problem lpsolve-problem)
  (column :int)
  (name :string))

(defcfun ("add_columnex" %add-column)
    (:boolean :unsigned-char)
  (problem lpsolve-problem)
  (count :int)
  (column-values :pointer)
  (row-numbers :pointer))

(defun new-column (lpsolve-problem objective-value lower-bound upper-bound &key (variable-type :continuous) name)

  (with-foreign-objects ((%name :string))
    (assert (%add-column lpsolve-problem 0 (null-pointer) (null-pointer)))

    (let ((column-idx (get-column-count lpsolve-problem)))

      ;; set column type
      (case variable-type
        (:binary
         (assert (%set-binary lpsolve-problem column-idx (cffi:convert-to-foreign t :boolean))))
        (:integer
         (assert (%set-integer lpsolve-problem column-idx (cffi:convert-to-foreign t :boolean)))))

      ;; set column name
      (when name
        ;; (format t "Setting name ~A with index ~A~%" name column-idx)
        (setf (mem-ref %name :string) name)
        (assert (%set-column-name lpsolve-problem column-idx name)))

      ;; set lowerbound
      (if (numberp lower-bound)
          (assert (%set-lowbo lpsolve-problem column-idx lower-bound))
          (assert (%set-lowbo lpsolve-problem column-idx (coerce -1.0e30 'double-float))))

      ;; set upperbound
      (if (numberp upper-bound)
          (assert (%set-upbo lpsolve-problem column-idx upper-bound))
          (assert (%set-upbo lpsolve-problem column-idx (coerce 1.0e30 'double-float))))

      ;; set objective value
      (when (numberp objective-value)
        (assert (%set-obj lpsolve-problem column-idx objective-value))))))


(defcfun ("add_constraintex" %add-row-coeff)
    (:boolean :unsigned-char)
  (problem lpsolve-problem)
  (count :int)
  (coeff :pointer)
  (coeff-idx :pointer)
  (constraint-type :int)
  (rhs :double))
(defcfun ("add_constraint" %add-row)
    (:boolean :unsigned-char)
  (problem lpsolve-problem)
  (constraint-values :pointer)
  (constraint-type :int)
  (rhs :double))

(defcfun ("set_row_name" %set-row-name)
    (:boolean :unsigned-char)
  (problem lpsolve-problem)
  (row :int)
  (name :string))

(defun new-row (lpsolve-problem coeff coeff-idx rhs &key (sense :<=) name)

  ;; Fill the C array with values in constraint-values
  ;; Note that the first element of constraint-values is ignored
  (let* ((constraint-type (ecase sense
                            (:<= 1)
                            (:>= 2)
                            (:= 3)))
         (count (length coeff))
         (indiv-time))


    ;; copy constraint values into %value and add it as a row
    (with-foreign-objects ((%values :double count)
                           (%idx :int count)
                           (%name :string))
      (let ((i 0))
       (loop for c-val in coeff
          for c-idx in coeff-idx do
            (setf (mem-aref %values :double i)
                  c-val)
            (setf (mem-aref %idx :int i)
                  c-idx)
            (setf i (+ 1 i))))
      (unwind-protect
           (assert (%add-row-coeff lpsolve-problem
                                   count
                                   %values
                                   %idx
                                   constraint-type
                                   rhs)))
      ;; set row name
      (when name
        (setf (mem-ref %name :string) name)
        (assert (%set-row-name lpsolve-problem (get-row-count lpsolve-problem) %name))))))

(defcfun ("set_mat" %set-mat)
    (:boolean :unsigned-char)
  (problem lpsolve-problem)
  (row :int)
  (col :int)
  (new-value :double))

(defun change-coefficient (lpsolve-problem row-idx col-idx new-value)
  (assert (%set-mat lpsolve-problem row-idx col-idx new-value)))

(defcfun ("set_maxim" %set-maxim)
    :void
  (problem lpsolve-problem))

(defcfun ("set_minim" %set-minim)
    :void
  (problem lpsolve-problem))

(defun change-objective-sense (lpsolve-problem maximize?)
  (if maximize?
      (%set-maxim lpsolve-problem)
      (%set-minim lpsolve-problem)))

(defcfun ("set_obj_fn" %set-objective-fn)
    (:boolean :unsigned-char)
  (problem lpsolve-problem)
  (objective-values :pointer))

(defun set-objective (lpsolve-problem objective-values)
  "Change the (linear) objective function."
  (let* ((count (length objective-values))
         (%values (foreign-alloc :double :initial-contents objective-values :count count)))
    (unwind-protect
         (assert (%set-objective-fn lpsolve-problem %values))
      (foreign-free %values))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Solve
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defcfun ("solve" %solve)
    solution-status
  (problem lpsolve-problem))

(defun solve-lpsolve-problem (lpsolve-problem)
  (%solve lpsolve-problem))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Get Results
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defcfun ("get_objective" %get-obj-val)
    :double
  (problem lpsolve-problem))

(defun get-obj-val (lpsolve-problem)
    (%get-obj-val lpsolve-problem))

(defcfun ("get_variables" %get-variables)
    (:boolean :unsigned-char)
  (problem lpsolve-problem)
  (variables :pointer))

(defun get-x (lpsolve-problem)
  ;; Allocate an array to hold the results:
  (let* ((num-cols (get-column-count lpsolve-problem))
         (variables (make-array num-cols :element-type 'double-float)))
    (with-foreign-object (%x :double num-cols)
      (assert (%get-variables lpsolve-problem %x))
      (dotimes (i num-cols variables)
        (setf (aref variables i) (mem-aref %x :double i))))))

(defcfun ("get_nameindex" %get-name-index)
    :int
  (problem lpsolve-problem)
  (name :string)
  (isrow :unsigned-char))

(defun get-column-index-by-name (lpsolve-problem name)
  "Find the index of column with NAME."
  ;; (format t "column name ~A~%" name)
  (with-foreign-objects ((%name :string))
    (setf (mem-ref %name :string) name)
    (%get-name-index lpsolve-problem name (cffi:convert-to-foreign nil :boolean))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Problem I/O
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defcfun ("read_LP" %read-problem)
    lpsolve-problem
  (filename :string)
  (verbose :int)
  (name :string))

(defun read-problem (verbose filename)
  (assert (not (null-pointer-p (%read-problem verbose filename (null-pointer))))))

(defcfun ("write_lp" %write-prob)
    (:boolean :unsigned-char)
  (problem lpsolve-problem)
  (filename :string))

(defmethod write-prob (lpsolve-problem (filename pathname))
  (write-prob lpsolve-problem (namestring filename)))

(defmethod write-prob (lpsolve-problem (filename string))
  (assert (%write-prob lpsolve-problem filename)))
