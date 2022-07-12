(uiop:define-package #:opsat-v3/odo/variables
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/state-space/vars/all
          #:alexandria)
  (:import-from #:odo))

(in-package #:opsat-v3/odo/variables)

(defsection @opsat-v3-dev/odo/variables (:title "Odo Variables interface")
  (make-variable-from-odo-variable function)
  (make-enum-wrapper function)
  (enum-wrapper-map-to-integer function)
  (enum-wrapper-map-to-value function))

(defgeneric %make-variable-from-odo-variable (type variable idx &key conditional-p active-p))

(defun make-variable-from-odo-variable (variable &optional (idx 0))
  (let (uncontrollable-p
        conditional-p
        active-p)
    (setf uncontrollable-p (typep (odo:type variable)
                                  'odo:uncontrollable-variable))
    (if (odo:conditional-variable-p variable)
        (setf conditional-p t
              active-p (ecase (odo:variable-activation-status variable)
                         (:active
                          t)
                         (:inactive
                          nil)
                         (:unknown
                          :unknown)))
        (setf conditional-p nil
              active-p t))
    (%make-variable-from-odo-variable (odo:domain-type variable) variable idx
                                      :uncontrollable-p uncontrollable-p
                                      :conditional-p conditional-p
                                      :active-p active-p)))

(defmethod %make-variable-from-odo-variable ((type odo:pure-integer-domain) var idx
                                             &key
                                               uncontrollable-p
                                               conditional-p
                                               (active-p t))
  (let ((var-meta (make-var-meta :name (odo:name var)
                                 :annotations (copy-list (odo:annotation-plist var))
                                 :uncontrollable-p uncontrollable-p
                                 :conditional-p conditional-p))
        (ranges))
    (labels ((transform-upper-bound (b)
               (if (eql b odo:+infinity+)
                   most-positive-fixnum
                   (if (and (<= b most-positive-fixnum)
                            (>= b most-negative-fixnum))
                       b
                       (error "Outside of range!"))))
             (transform-lower-bound (b)
               (if (eql b odo:+-infinity+)
                   most-negative-fixnum
                   (if (and (<= b most-positive-fixnum)
                            (>= b most-negative-fixnum))
                       b
                       (error "Outside of range!"))))
             (transform-range (lb ub)
               (cons (transform-lower-bound lb)
                     (transform-upper-bound ub))))
      (dolist (r (odo:range-list var))
        (destructuring-bind (min max min-closed-p max-closed-p)
            r
          (declare (ignore min-closed-p max-closed-p))
          (push (transform-range min max) ranges)))
      (make-int-var :meta var-meta
                    :index idx
                    :ranges (nreverse ranges)
                    :min (transform-lower-bound (odo:min-val var))
                    :max (transform-upper-bound (odo:max-val var))
                    :active-p active-p))))

(defmethod %make-variable-from-odo-variable ((type odo:pure-real-domain) var idx
                                             &key
                                               uncontrollable-p
                                               conditional-p
                                               (active-p t))
  (let ((var-meta (make-var-meta :name (odo:name var)
                                 :annotations (copy-list (odo:annotation-plist var))
                                 :uncontrollable-p uncontrollable-p
                                 :conditional-p conditional-p))
        (ranges))
    (dolist (r (odo:range-list var))
      (destructuring-bind (min max min-closed-p max-closed-p)
          r
        (push (cons (cons (if (eql min odo:+-infinity+)
                              most-negative-fixnum
                              min)
                          min-closed-p)
                    (cons (if (eql max odo:+infinity+)
                              most-positive-fixnum
                              max)
                          max-closed-p))
              ranges)))
    (multiple-value-bind (min-val min-closed-p) (odo:min-val var)
      (multiple-value-bind (max-val max-closed-p) (odo:max-val var)
        (make-real-var :meta var-meta
                       :index idx
                       :ranges (nreverse ranges)
                       :min (if (eql odo:+-infinity+ min-val)
                                most-negative-fixnum
                                min-val)
                       :min-closed min-closed-p
                       :max (if (eql odo:+infinity+ max-val)
                                most-positive-fixnum
                                max-val)
                       :max-closed max-closed-p
                       :active-p active-p)))))

(defmethod %make-variable-from-odo-variable ((type odo:pure-boolean-domain) var idx
                                             &key
                                               uncontrollable-p
                                               conditional-p
                                               (active-p t))
  (let ((var-meta (make-var-meta :name (odo:name var)
                                 :annotations (copy-list (odo:annotation-plist var))
                                 :uncontrollable-p uncontrollable-p
                                 :conditional-p conditional-p)))
    (make-bool-var :meta var-meta
                   :index idx
                   :true-p (odo:in-domain-p var t)
                   :false-p (odo:in-domain-p var nil)
                   :active-p active-p)))


;;; Enum variable wrapper

(defstruct (enum-wrapper (:conc-name enum-wrapper/))
  var)

(defun enum-wrapper-map-to-integer (wrapper val)
  (let ((enum-map (odo:annotation (enum-wrapper/var wrapper) :odo-transform/enum-map))
        (test-fun (odo:domain-test wrapper)))
    (odo:enum-map-integer-value enum-map test-fun val)))

(defun enum-wrapper-map-to-value (wrapper val)
  (let ((enum-map (odo:annotation (enum-wrapper/var wrapper) :odo-transform/enum-map))
        (test-fun (odo:domain-test wrapper)))
    (odo:enum-map-orig-value enum-map test-fun val)))

(defmethod odo:name ((var enum-wrapper))
  (odo:name (enum-wrapper/var var)))

(defmethod odo:domain-p ((var enum-wrapper))
  t)

(defmethod odo:in-domain-p ((var enum-wrapper) val)
  (let ((int-val (enum-wrapper-map-to-integer var val)))
    (odo:in-domain-p (enum-wrapper/var var) int-val)))

(defmethod odo:variable-p ((var enum-wrapper))
  t)

(defmethod odo:assigned-p ((var enum-wrapper))
  (odo:assigned-p (enum-wrapper/var var)))

(defmethod odo:assigned-value ((var enum-wrapper))
  (enum-wrapper-map-to-value var (odo:assigned-value (enum-wrapper/var var))))

(defmethod odo:annotation ((var enum-wrapper) annotation-name &optional default-value)
  (odo:annotation (enum-wrapper/var var) annotation-name default-value))

(defmethod odo:annotation-iterator ((var enum-wrapper))
  (odo:annotation-iterator (enum-wrapper/var var)))

(defmethod odo:domain-type ((var enum-wrapper))
  (make-instance 'odo:pure-discrete-domain))

(defmethod odo:size ((var enum-wrapper))
  (odo:size (enum-wrapper/var var)))

(defmethod odo:type ((var enum-wrapper))
  (odo:type (enum-wrapper/var var)))

(defmethod odo:domain-test ((var enum-wrapper))
  (let ((test (odo:annotation (enum-wrapper/var var) :odo-transform/original-test)))
    (assert test)
    test))

(defmethod odo:value-iterator ((var enum-wrapper))
  (let* ((values (odo:value-list (enum-wrapper/var var)))
         (enum-map (odo:annotation (enum-wrapper/var var) :odo-transform/enum-map))
         (test-fun (odo:domain-test var))
         (members (mapcar (lambda (x)
                            (odo:enum-map-orig-value enum-map test-fun x))
                          values)))
    (odo:make-iterator :next-fun (lambda ()
                                   (pop members))
                       :done-fun (lambda ()
                                   (null members)))))

(defmethod odo:variable-activation-status ((var enum-wrapper))
  (odo:variable-activation-status (enum-wrapper/var var)))

(defmethod print-object ((var enum-wrapper) stream)
  (odo:print-odo-variable var stream))
