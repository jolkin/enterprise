(uiop:define-package #:opsat-v3/state-space/vars/int
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/state-space/vars/defs)
  (:import-from #:odo))

(in-package #:opsat-v3/state-space/vars/int)

(setup-logger)

(defsection @opsat-v3-dev/state-space/vars/int (:title "Integer Implementation")
  "This section defines constraint-system's standard implementation of
integer variables. This implementation represents integer domains
using a list of inclusive ranges. This is a compact representation
that still allows for holes in the domain to be
represented. Additionally, the min and max values are cached so that
no list access is necessary to compute them.

This implementation does not allow the representation of
infinity. Instead, infinity is replaced by `MOST-POSITIVE-FIXNUM` and
negative infinity is replaced by `MOST-NEGATIVE-FIXNUM`.

These integer variables can fire the following modification events:

+ `:BOUND`
+ `:DOMAIN`
+ `:VALUE`

The following table describes how modification events are combined:

<table>
  <tr>
    <th> </th>
    <th> <code>:VALUE</code> </th>
    <th> <code>:BOUND</code> </th>
    <th> <code>:DOMAIN</code> </th>
  </tr>
  <tr>
    <td> <strong><code>:VALUE</code></strong> </td>
    <td> <code>:VALUE</code> </td>
    <td> <code>:VALUE</code> </td>
    <td> <code>:VALUE</code> </td>
  </tr>
  <tr>
    <td> <strong><code>:BOUND</code></strong> </td>
    <td> <code>:VALUE</code> </td>
    <td> <code>:BOUND</code> </td>
    <td> <code>:BOUND</code> </td>
  </tr>
  <tr>
    <td> <strong><code>:DOMAIN</code></strong> </td>
    <td> <code>:VALUE</code> </td>
    <td> <code>:BOUND</code> </td>
    <td> <code>:DOMAIN</code> </td>
  </tr>
</table>

The following propagation conditions are made available to propagators:

+ `:VALUE` - Scheduled by:

    + `:VALUE`

+ `:BOUND` - Scheduled by:

    + `:VALUE`
    + `:BOUND`

+ `:DOMAIN` - Scheduled by:

    + `:VALUE`
    + `:BOUND`
    + `:DOMAIN`

These integer variables can be modified by the following assertions:

+ `:=`
+ `:/=`
+ `:>=`
+ `:>`
+ `:<=`
+ `:<`"
  (make-int-var function))

(define-variable-interface opsat-v3-integer-interface ()
  (:mod-events
   :bound
   :domain)
  (:mod-combinations
   (:bound  (:bound . :bound) (:domain . :bound))
   (:domain (:bound . :bound) (:domain . :domain)))
  (:propagation-conditions
   (:value
    :special :assigned
    :scheduled-by (:value))
   (:bound
    :scheduled-by (:value :bound))
   (:domain
    :scheduled-by (:value :bound :domain))))

(defstruct (int-var (:include opsat-v3-integer-interface)
                    (:copier nil)
                    (:conc-name int-var/))
  (ranges nil :type list)
  (min most-negative-fixnum :type fixnum)
  (max most-positive-fixnum :type fixnum))

(defmethod opsat-v3/copy-variable ((var int-var))
  (make-int-var :meta (var-base/meta var)
                :ranges (copy-tree (int-var/ranges var))
                :index (var-base/index var)
                :min (int-var/min var)
                :max (int-var/max var)
                :active-p (var-base/active-p var)))


;;; Implement the Odo interface for integers.

(defmethod odo:domain-type ((var int-var))
  (make-instance 'odo:pure-integer-domain))

(defmethod odo:integer-domain-p ((var int-var) &optional pure)
  (declare (ignore pure))
  t)

(defmethod odo:boolean-domain-p ((var int-var) &optional pure)
  (declare (ignore pure))
  nil)

(defmethod odo:real-domain-p ((var int-var) &optional pure)
  (declare (ignore pure))
  t)

(defmethod odo:in-domain-p ((var int-var) el)
  (and
   (typep el 'fixnum)
   (loop
      :for range :in (int-var/ranges var)
      :for lb := (car range)
      :for ub := (cdr range)
      :while (<= lb el)
      :thereis (>= ub el)
      :finally (return nil))))

(defmethod odo:assigned-p ((var int-var))
  (= (int-var/min var)
     (int-var/max var)))

(defmethod odo:assigned-value ((var int-var))
  (unless (odo:assigned-p var)
    (error "DOMAIN ERROR."))
  (int-var/min var))

(defmethod odo:size ((var int-var))
  (loop
     :for range :in (int-var/ranges var)
     :for lb := (car range)
     :for ub := (cdr range)
     :summing (1+ (- ub lb))))

(defmethod odo:value-iterator ((var int-var))
  (let ((ranges (int-var/ranges var))
        (next-val (int-var/min var)))
    (odo:make-iterator
     :next-fun (lambda ()
                 (prog1 next-val
                   (if (= next-val (cdr (first ranges)))
                       (progn
                         (pop ranges)
                         (setf next-val (car (first ranges))))
                       (incf next-val))))
     :done-fun (lambda ()
                 (null ranges)))))

(defmethod odo:range-iterator ((var int-var))
  (let ((ranges (int-var/ranges var)))
    (odo:make-iterator
     :next-fun (lambda ()
                 (destructuring-bind (lb . ub)
                     (pop ranges)
                   (values lb ub t t)))
     :done-fun (lambda ()
                 (null ranges)))))

(defmethod odo:min-val ((var int-var))
  (values (int-var/min var) t))

(defmethod odo:max-val ((var int-var))
  (values (int-var/max var) t))

(defmethod odo:median ((var int-var))
  (let ((true-median (floor (+ (int-var/min var)
                               (- (int-var/max var)
                                  (int-var/min var)))
                            2)))
    (loop
       :for range :in (int-var/ranges var)
       :for prev-ub := nil :then ub
       :for lb := (car range)
       :for ub := (cdr range)
       :when (and (<= true-median ub)
                  (>= true-median lb))
       :do (return true-median)
       :when (<= true-median lb)
       :do (return prev-ub))))

(defmethod odo:width ((var int-var))
  (- (int-var/max var)
     (int-var/min var)))

(defmethod odo:regret-min ((var int-var))
  (let* ((ranges (int-var/ranges var))
         (first-range (first ranges))
         (second-range (second ranges)))
    (if (= (car first-range)
           (cdr first-range))
        ;; The first range is just a single number.
        (if (null second-range)
            ;; Second range is empty, so variable is
            ;; assigned. Regret is zero.
            0
            ;; Second range not empty, regret is difference between
            ;; lower bounds.
            (- (car second-range)
               (car first-range)))
        ;; First range is not just a number. Regret is 1.
        1)))

(defmethod odo:regret-max ((var int-var))
  (let* ((ranges (reverse (last (int-var/ranges var) 2)))
         (high-range (first ranges))
         (low-range (second ranges)))
    (if (= (car high-range)
           (cdr high-range))
        ;; The first range is just a single number.
        (if (null low-range)
            ;; Low range is empty, so variable is assigned. Regret
            ;; is 0.
            0
            ;; Second range not empty, regret is difference between
            ;; upper bounds.
            (- (cdr high-range)
               (cdr low-range)))
        ;; First range is not just a number. Regret is 1.
        1)))


;;; Modifications

(defmethod assert-=! ((var int-var) value)
  (log-trace "Asserting ~S=~S" (odo:name var) value)
  (unless (odo:in-domain-p var value)
    (fail-or-deactivate! var))
  (unless (odo:assigned-p var)
    (progn
      (setf (int-var/min var) value
            (int-var/max var) value
            (int-var/ranges var) (list (cons value value)))
      (notify! var :value))))

(defmethod assert-/=! ((var int-var) value)
  "Remove VALUE from VAR's domain."
  (log-trace "Asserting ~S/=~S" (odo:name var) value)
  (when (odo:in-domain-p var value)
    (cond
      ((and (= (int-var/min var) value)
            (= (int-var/max var) value))
       ;; Game over.
       (fail-or-deactivate! var))
      ((= (int-var/min var) value)
       ;; We need to update the min (and send a bound event)
       (destructuring-bind (lb . ub) (first (int-var/ranges var))
         (if (= lb ub)
             ;; Remove the first range entirely.
             (pop (int-var/ranges var))
             ;; Just modify the first range.
             (setf (car (first (int-var/ranges var))) (1+ value))))
       (setf (int-var/min var) (car (first (int-var/ranges var))))
       (if (odo:assigned-p var)
           (notify! var :value)
           (notify! var :bound)))
      ((= (int-var/max var) value)
       ;; Another bound change...
       (let ((last-two-cells (last (int-var/ranges var) 2)))
         (if (= 2 (length last-two-cells))
             (destructuring-bind (lb . ub)
                 (second last-two-cells)
               (if (= lb ub)
                   ;; Remove the last range entirely
                   (setf (cdr last-two-cells) nil
                         (int-var/max var) (cdr (first last-two-cells)))
                   ;; Just modify the last range.
                   (setf (cdr (second last-two-cells)) (1- value)
                         (int-var/max var) (1- value)))
               (if (odo:assigned-p var)
                   (notify! var :value)
                   (notify! var :bound)))
             (destructuring-bind (lb . ub)
                 (first last-two-cells)
               (declare (ignore lb ub))
               (setf (cdr (first last-two-cells)) (1- value)
                     (int-var/max var) (1- value))
               (if (odo:assigned-p var)
                   (notify! var :value)
                   (notify! var :bound))))))
      (t
       ;; Domain change. We need to search for the value to remove
       ;; from our lists...
       (loop
          :for prev-range-list := nil :then range-lists
          :for range-lists :on (int-var/ranges var)
          :for range := (first range-lists)
          :for (lb . ub) := range
          :if (and (= lb value)
                   (= ub value))
          ;; This is a range with a single element: the one to remove...
          :do (setf (cdr prev-range-list) (cdr range-lists))
          (loop-finish)
          :else :if (= lb value)
          :do (setf (car range) (1+ value))
          (loop-finish)
          :else :if (= ub value)
          :do (setf (cdr range) (1- value))
          (loop-finish)
          :else :if (and (< lb value)
                         (> ub value))
          ;; Here's the complicated one. Need to split this range into
          ;; two ranges.
          :do (let ((new-range (cons (cons (1+ value) ub)
                                     (cdr range-lists))))
                (setf (cdr range) (1- value))
                (setf (cdr range-lists) new-range))
          (loop-finish))
       (if (odo:assigned-p var)
           (notify! var :value)
           (notify! var :domain))))))

(defmethod assert->=! ((var int-var) value)
  (log-trace "Asserting ~S>=~S" (odo:name var) value)
  (setf value (ceiling value))
  (when (< (int-var/min var) value)
    (if (< (int-var/max var) value)
        (fail-or-deactivate! var)
        (loop
           :for range :in (int-var/ranges var)
           :for ub := (cdr range)
           :for lb := (car range)
           :when (< ub value)
           :do (setf (int-var/ranges var)
                     (rest (int-var/ranges var)))
           :else
           :do
           (when (< lb value)
             (setf (car range) value))
           (loop-finish)
           :finally
           (setf (int-var/min var)
                 (car (first (int-var/ranges var))))
           (if (odo:assigned-p var)
               (notify! var :value)
               (notify! var :bound))))))

(defmethod assert->! ((var int-var) value)
  (log-trace "Asserting ~S>~S" (odo:name var) value)
  (assert->=! var (1+ value)))

(defmethod assert-<=! ((var int-var) value)
  (log-trace "Asserting ~S<=~S" (odo:name var) value)
  (setf value (floor value))
  (when (> (int-var/max var) value)
    (if (> (int-var/min var) value)
        (fail-or-deactivate! var)
        (loop
           :for prev-range-cons := nil :then range-cons
           :for range-cons :on (int-var/ranges var)
           :for range := (first range-cons)
           :for lb := (car range)
           :when (> lb value)
           :do (setf (cdr prev-range-cons) nil
                     (int-var/max var) (cdr (first prev-range-cons)))
           (loop-finish)
           :else
           :when (> (cdr range) value)
           :do (setf (cdr range-cons) nil
                     (int-var/max var) value
                     (cdr range) value)
           (loop-finish)
           :finally
           (if (odo:assigned-p var)
               (notify! var :value)
               (notify! var :bound))))))

(defmethod assert-<! ((var int-var) value)
  (log-trace "Asserting ~S<~S" (odo:name var) value)
  (assert-<=! var (1- value)))
