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

(in-package :cplex-cffi)

(define-symbol-macro +infinity+ (bind:+infbound+))

(defclass cplex-environment ()
  ((freedp
    :initform (list nil)
    :reader freedp)
   (pointer
    :initarg :pointer
    :reader pointer)))

(defclass problem ()
  ((freedp
    :initform (list nil)
    :reader freedp)
   (pointer
    :initarg :pointer
    :reader pointer)))

(defmethod initialize-instance :after ((env cplex-environment) &key pointer)
  (let ((freedp (freedp env)))
    (tg:finalize env (lambda ()
                       (unless (first freedp)
                         (%close-cplex pointer))))))

(define-condition cplex-error ()
  ((msg
    :initarg :msg)))

(defun ensure-cplex-call (environment error-code)
  (unless (zerop error-code)
    (let (error-message)
      (cffi:with-foreign-object (buffer :char (bind:+messagebufsize+))
        (bind:geterrorstring (pointer environment) error-code buffer)
        (setf error-message (cffi:foreign-string-to-lisp buffer)))
      (error 'cplex-error :msg error-message))))

(defun open-cplex ()
  (cffi:with-foreign-object (status-p :int)
    (let ((env (bind:open-cplex status-p)))
      (assert (not (cffi:null-pointer-p env)))
      (assert (= 0 (cffi:mem-ref status-p :int)))
      (make-instance 'cplex-environment :pointer env))))

(defun %close-cplex (pointer)
  (cffi:with-foreign-object (env-ptr-ptr :pointer)
    (setf (cffi:mem-ref env-ptr-ptr :pointer)
          pointer)
    (assert (= 0 (bind:close-cplex env-ptr-ptr)))))

(defun close-cplex (cplex-environment)
  (%close-cplex (pointer cplex-environment))
  (slot-makunbound cplex-environment 'pointer)
  (setf (first (freedp cplex-environment)) t)
  t)

(defun create-cplex-problem (cplex-environment &optional (problem-name (string (gensym "CPLEX-PROBLEM-"))))
  (cffi:with-foreign-object (status-p :int)
    (let ((prob (bind:createprob (pointer cplex-environment) status-p problem-name)))
      (assert (not (cffi:null-pointer-p prob)))
      (assert (= 0 (cffi:mem-ref status-p :int)))
      ()
      (make-instance 'problem :pointer prob))))

(defun %free-cplex-problem (env-pointer prob-pointer)
  (let ((result (bind:freeprob env-pointer prob-pointer)))
    (assert (zerop result))))

(defun free-cplex-problem (cplex-environment problem)
  (%free-cplex-problem (pointer cplex-environment) (pointer problem)))

(defun new-column (cplex-environment cplex-problem objective-value lower-bound upper-bound &key (variable-type :continuous) name)
  (cffi:with-foreign-objects ((%lower-bound :double)
                              (%upper-bound :double)
                              (%objective-value :double)
                              (%variable-type :char)
                              (%name :string))
    (setf (cffi:mem-ref %lower-bound :double) lower-bound
          (cffi:mem-ref %upper-bound :double) upper-bound
          (cffi:mem-ref %objective-value :double) objective-value
          (cffi:mem-ref %variable-type :char) (char-code (case variable-type
                                                           (:continuous
                                                            #\C)
                                                           (:binary
                                                            #\B)
                                                           (:integer
                                                            #\I)
                                                           (t
                                                            #\C))))
    (when name
      (setf (cffi:mem-ref %name :string) name))
    (assert (zerop (bind:newcols (pointer cplex-environment)
                                 (pointer cplex-problem)
                                 1
                                 %objective-value
                                 %lower-bound %upper-bound
                                 (if (eql variable-type :continuous)
                                     (cffi:null-pointer)
                                     %variable-type)
                                 (if name
                                     %name
                                     (cffi:null-pointer)))))))

(defun new-row (cplex-environment cplex-problem rhs &key (sense :<=) range name)
  (when (eql sense :range)
    (assert (numberp range)))
  (cffi:with-foreign-objects ((%rhs :double)
                              (%sense :char)
                              (%range :double)
                              (%name :string))
    (setf (cffi:mem-ref %rhs :double) rhs
          (cffi:mem-ref %sense :char) (char-code (ecase sense
                                                   (:<= #\L)
                                                   (:>= #\G)
                                                   (:= #\E)
                                                   (:range #\R)))
          (cffi:mem-ref %range :double) (if (numberp range) range 0.0d0))
    (when (stringp name)
      (setf (cffi:mem-ref %name :string) name))
    (assert (zerop (bind:newrows (pointer cplex-environment)
                                 (pointer cplex-problem)
                                 1
                                 %rhs %sense
                                 %range
                                 (if (stringp name) %name (cffi:null-pointer)))))))

;; Quadratic constraints

(defun new-qconstr (cplex-environment cplex-problem
                    linds lcoeffs qrows qcols qcoeffs
                    rhs &key (sense :<=) (name nil name-p))
  "Add quadratic constraint."

  ;; Check size of linear terms
  (assert (= (length linds)
             (length lcoeffs)))
  ;; Check size of quadratic terms
  (assert (= (length qrows)
             (length qcols)
             (length qcoeffs)))
  (let* (
         ;; Linear
         (num-lnz (length linds))
         (linds-pointer (cffi:foreign-alloc :int :initial-contents linds :count num-lnz))
         (lcoeffs-pointer (cffi:foreign-alloc :double :initial-contents lcoeffs :count num-lnz))
         ;; Quadratic
         (num-qnz (length qrows))
         (qrows-pointer (cffi:foreign-alloc :int :initial-contents qrows :count num-qnz))
         (qcols-pointer (cffi:foreign-alloc :int :initial-contents qcols :count num-qnz))
         (qcoeffs-pointer (cffi:foreign-alloc :double :initial-contents qcoeffs :count num-qnz)))
    (unwind-protect
         (ensure-cplex-call cplex-environment
                            (bind:addqconstr (pointer cplex-environment)
                                             (pointer cplex-problem)
                                             num-lnz
                                             num-qnz
                                             (float rhs 0.0d0)
                                             (char-code (ecase sense
                                                          (:<= #\L)
                                                          (:>= #\G)))
                                             linds-pointer
                                             lcoeffs-pointer
                                             qrows-pointer
                                             qcols-pointer
                                             qcoeffs-pointer
                                             (if name-p
                                                 name
                                                 (cffi:null-pointer))))
      (cffi:foreign-free linds-pointer)
      (cffi:foreign-free lcoeffs-pointer)
      (cffi:foreign-free qrows-pointer)
      (cffi:foreign-free qcols-pointer)
      (cffi:foreign-free qcoeffs-pointer))))

(defun change-coefficient (cplex-environment cplex-problem row-idx col-idx new-value)
  (assert (zerop (bind:chgcoef (pointer cplex-environment) (pointer cplex-problem)
                               row-idx col-idx new-value))))

(defun change-qp-coefficient (cplex-environment cplex-problem i-idx j-idx new-value)
  (assert (zerop (bind:chgqpcoef (pointer cplex-environment)
                                 (pointer cplex-problem)
                                 i-idx j-idx
                                 new-value))))

;; Indicator constraints

(defun new-indicator-constraint (cplex-environment cplex-problem
                                 indvar complemented
                                 linds lcoeffs
                                 rhs &key (sense :<=) (name nil name-p))
  "Add indicator constraint."

  ;; Check size of linear terms
  (assert (= (length linds)
             (length lcoeffs)))
  (let* ((num-lnz (length linds))
         (linds-pointer (cffi:foreign-alloc :int :initial-contents linds :count num-lnz))
         (lcoeffs-pointer (cffi:foreign-alloc :double :initial-contents lcoeffs :count num-lnz)))
    (unwind-protect
         (ensure-cplex-call cplex-environment
                            (bind:addindconstr (pointer cplex-environment)
                                               (pointer cplex-problem)
                                               indvar
                                               (if complemented 1 0)
                                               num-lnz
                                               (float rhs 0.0d0)
                                               (char-code (ecase sense
                                                            (:<= #\L)
                                                            (:>= #\G)
                                                            (:= #\E)))
                                               linds-pointer
                                               lcoeffs-pointer
                                               (if name-p
                                                   name
                                                   (cffi:null-pointer))))
      (cffi:foreign-free linds-pointer)
      (cffi:foreign-free lcoeffs-pointer))))

(defun read-problem (cplex-environment cplex-problem filename)
  (assert (zerop (bind:readcopyprob (pointer cplex-environment)
                                    (pointer cplex-problem)
                                    filename
                                    (cffi:null-pointer)))))

(defun lpopt (cplex-environment cplex-problem)
  (assert (zerop (bind:lpopt (pointer cplex-environment)
                             (pointer cplex-problem)))))

(defun qpopt (cplex-environment cplex-problem)
  (ensure-cplex-call cplex-environment
                     (bind:qpopt (pointer cplex-environment)
                                 (pointer cplex-problem))))

(defun mipopt (cplex-environment cplex-problem)
  (assert (zerop (bind:mipopt (pointer cplex-environment)
                              (pointer cplex-problem)))))

(defun get-status (cplex-environment cplex-problem)
  (cffi:foreign-enum-keyword 'bind:solution-status
                             (bind:getstat (pointer cplex-environment) (pointer cplex-problem))))

(defun get-obj-val (cplex-environment cplex-problem)
  (cffi:with-foreign-object (obj :double)
    (assert (zerop (bind:getobjval (pointer cplex-environment) (pointer cplex-problem)
                                   obj)))
    (cffi:mem-ref obj :double)))

(defun get-x (cplex-environment cplex-problem)
  ;; Allocate an array to hold the results:
  (let* ((num-cols (bind:getnumcols (pointer cplex-environment) (pointer cplex-problem)))
         (x (make-array num-cols :element-type 'double-float)))
    (cffi:with-foreign-object (%x :double num-cols)
      (assert (zerop (bind:getx (pointer cplex-environment)
                                (pointer cplex-problem)
                                %x 0 (1- num-cols))))
      (dotimes (i num-cols x)
        (setf (aref x i) (cffi:mem-aref %x :double i))))))

(defun get-column-index-by-name (cplex-environment cplex-problem name)
  "Find the index of column with NAME."
  (cffi:with-foreign-object (idx :int)
    (assert (zerop (bind:getcolindex (pointer cplex-environment)
                                     (pointer cplex-problem)
                                     name idx)))
    (cffi:mem-ref idx :int)))

(defun get-row-index-by-name (cplex-environment cplex-problem name)
  "Find the index of row with NAME."
  (cffi:with-foreign-object (idx :int)
    (assert (zerop (bind:getrowindex (pointer cplex-environment)
                                     (pointer cplex-problem)
                                     name idx)))
    (cffi:mem-ref idx :int)))

(defun change-objective-sense (cplex-environment cplex-problem maximize?)
  (bind:chgobjsen (pointer cplex-environment)
                  (pointer cplex-problem)
                  (if maximize? -1 1)))

(defun change-objective (cplex-environment cplex-problem indices values)
  "Change the (linear) objective function."
  (assert (= (length indices) (length values)))
  (let* ((count (length indices))
         (%indices (cffi:foreign-alloc :int :initial-contents indices :count count))
         (%values (cffi:foreign-alloc :double :initial-contents values :count count)))
    (unwind-protect
         (assert (zerop (bind:chgobj (pointer cplex-environment) (pointer cplex-problem)
                                     count %indices %values)))
      (cffi:foreign-free %indices)
      (cffi:foreign-free %values))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Conflicts
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun get-and-refine-conflicts (environment problem)
  "Returns three objects.

1. The status of the conflict refiner. This can be one of:
    + :conflict-minimal
    + :conflict-feasible
    + :conflict-abort-*

2. A list of rows involved in the conflict. Each element is a cons cell. The CAR
is the row number. The CDR is the involvement of the row in the conflict. This
can be one of:
    + :member
    + :possible-member

3. A list of columns involved in the conflict. Each element is a cons cell. The
CAR is the column number. The CDR is the involvement of the column in the
conflict. This can be one of:
    + :member
    + :possible-member
    + :lb
    + :possible-lb
    + :ub
    + :possible-ub"
  (declare (notinline cffi:mem-ref cffi:mem-aref))
  (cffi:with-foreign-objects ((num-rows :int)
                              (num-cols :int))
    ;; Tell CPLEX to refine the conflict. Let it run to completion.
    (ensure-cplex-call environment
                       (bind:refineconflict (pointer environment)
                                            (pointer problem)
                                            num-rows num-cols))
    ;; Allocate arrays to store results.
    (let ((num-rows (cffi:mem-ref num-rows :int))
          (num-cols (cffi:mem-ref num-cols :int)))
      (cffi:with-foreign-objects ((conf-status :int)
                                  (row-indices :int num-rows)
                                  (row-statuses :int num-rows)
                                  (col-indices :int num-cols)
                                  (col-statuses :int num-cols)
                                  (num-rows-temp :int)
                                  (num-cols-temp :int))
        (ensure-cplex-call environment
                           (bind:getconflict (pointer environment) (pointer problem)
                                             conf-status
                                             row-indices row-statuses
                                             num-rows-temp
                                             col-indices col-statuses
                                             num-cols-temp))
        (values
         ;; the conflict status.
         (cffi:mem-ref conf-status 'bind:solution-status)
         ;; The rows in the conflict and how they're involved.
         (loop :for i :below num-rows
            :collecting (cons (cffi:mem-aref row-indices :int i)
                              (cffi:mem-aref row-statuses 'bind:conflict-member-status i)))
         ;; The columns in the conflict and how they're involved.
         (loop :for i :below num-cols
               :collecting (cons (cffi:mem-aref col-indices :int i)
                                 (cffi:mem-aref col-statuses 'bind:conflict-member-status i))))))))

(defmethod write-prob (cplex-environment cplex-problem (filename pathname))
  (write-prob cplex-environment cplex-problem (namestring filename)))

(defmethod write-prob (cplex-environment cplex-problem (filename string))
  (assert (zerop (bind:writeprob (pointer cplex-environment) (pointer cplex-problem)
                                 filename
                                 (cffi:null-pointer)))))
