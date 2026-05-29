(uiop:define-package #:opsat-v3/state-space/vars/real
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/state-space/vars/defs
          #:opsat-v3/log)
  (:import-from #:odo))

(in-package #:opsat-v3/state-space/vars/real)

(setup-logger)

(defsection @opsat-v3-dev/state-space/vars/real (:title "Real Implementation")
  "This section defines constraint-system's standard implementation of
real variables. This implementation represents real domains using a
list of (inclusive or exclusive) ranges. This is a compact
representation that still allows for holes in the domain to be
represented. Additionally, the min and max values are cached so that
no list access is necessary to compute them.

This implementation does not allow the representation of
infinity. Instead, infinity is replaced by
`MOST-POSITIVE-DOUBLE-FLOAT` and negative infinity is replaced by
`MOST-NEGATIVE-DOUBLE-FLOAT`.

These real variables can fire the following modification events:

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

These real variables can be modified by the following assertions:

+ `:=`
+ `:/=`
+ `:>=`
+ `:>`
+ `:<=`
+ `:<`"
  (make-real-var function))

(define-variable-interface opsat-v3-real-interface ()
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

(defstruct (real-var (:include opsat-v3-real-interface)
                     (:copier nil)
                     (:conc-name real-var/))
  (ranges nil :type list)
  (min most-negative-fixnum :type real)
  (min-closed nil :type boolean)
  (max most-positive-fixnum :type real)
  (max-closed nil :type boolean))

(defmethod opsat-v3/copy-variable ((var real-var))
  (make-real-var :meta (var-base/meta var)
                 :ranges (copy-tree (real-var/ranges var))
                 :index (var-base/index var)
                 :min (real-var/min var)
                 :max (real-var/max var)
                 :min-closed (real-var/min-closed var)
                 :max-closed (real-var/max-closed var)
                 :active-p (var-base/active-p var)))


;;; Implement the Odo interface for reals.

(defmethod odo:domain-type ((var real-var))
  (make-instance 'odo:pure-real-domain))

(defmethod odo:integer-domain-p ((var real-var) &optional pure)
  (declare (ignore pure))
  nil)

(defmethod odo:boolean-domain-p ((var real-var) &optional pure)
  (declare (ignore pure))
  nil)

(defmethod odo:real-domain-p ((var real-var) &optional pure)
  (declare (ignore pure))
  t)

(defmethod odo:in-domain-p ((var real-var) el)
  (and
   (typep el 'real)
   (loop
      :for range :in (real-var/ranges var)
      :for ((lb . lb-closed) . (ub . ub-closed)) := range
      :while (if lb-closed
                 (<= lb el)
                 (< lb el))
      :thereis (if ub-closed
                   (>= ub el)
                   (> ub el))
      :finally (return nil))))

(defmethod odo:assigned-p ((var real-var))
  (= (real-var/min var)
     (real-var/max var)))

(defmethod odo:assigned-value ((var real-var))
  (unless (odo:assigned-p var)
    (error "DOMAIN ERROR."))
  (real-var/min var))

(defmethod odo:min-val ((var real-var))
  (values (real-var/min var) (real-var/min-closed var)))

(defmethod odo:max-val ((var real-var))
  (values (real-var/max var) (real-var/max-closed var)))

(defmethod odo:median ((var real-var))
  (let ((true-median (floor (+ (real-var/min var)
                               (- (real-var/max var)
                                  (real-var/min var)))
                            2)))
    (loop
       :for prev-ub := nil :then ub
       :for ((lb . lb-closed) . (ub . ub-closed)) :in (real-var/ranges var)
       :when (and (<= true-median ub)
                  (>= true-median lb))
       :do (return true-median)
       :when (<= true-median lb)
       :do (return prev-ub))))

(defmethod odo:width ((var real-var))
  (- (real-var/max var)
     (real-var/min var)))

(defmethod odo:range-iterator ((var real-var))
  (let ((ranges (real-var/ranges var)))
    (odo:make-iterator
     :next-fun (lambda ()
                 (destructuring-bind ((lb . lb-closed) . (ub . ub-closed))
                     (pop ranges)
                   (values lb ub lb-closed ub-closed)))
     :done-fun (lambda ()
                 (null ranges)))))


;;; Modification interface:

(defmethod assert-=! ((var real-var) value)
  (log-debug "Asserting ~S=~S" (odo:name var) value)
  (unless (odo:in-domain-p var value)
    (fail-or-deactivate! var))
  (unless (odo:assigned-p var)
    (progn
      (setf (real-var/min var) value
            (real-var/max var) value
            (real-var/min-closed var) t
            (real-var/max-closed var) t
            (real-var/ranges var) (list (cons (cons value t) (cons value t))))
      (notify! var :value))))

(defmethod assert-/=! ((var real-var) value)
  "Remove `VALUE` from `VAR`'s domain."
  (log-debug "Asserting ~S/=~S" (odo:name var) value)
  (cond
    ((not (odo:in-domain-p var value))
     :none)
    ((odo:assigned-p var)
     ;; Game over.
     (fail-or-deactivate! var))
    ((= (real-var/min var) value)
     (destructuring-bind ((lb . lb-closed) . (ub . ub-closed))
         (first (real-var/ranges var))
       (declare (ignore lb-closed ub-closed))
       (if (= lb ub)
           ;; Remove the first range entirely
           (pop (real-var/ranges var))
           ;; Just modify the first range.
           (setf (cdr (car (first (real-var/ranges var)))) nil)))
     (destructuring-bind ((lb . lb-closed) . (ub . ub-closed))
         (first (real-var/ranges var))
       (declare (ignore ub ub-closed))
       (setf (real-var/min var) lb
             (real-var/min-closed var) lb-closed))
     (if (odo:assigned-p var)
         (notify! var :value)
         (notify! var :bound)))
    ((= (real-var/max var) value)
       ;; Another bound change...
       (let ((last-two-cells (last (real-var/ranges var) 2)))
         (if (= 2 (length last-two-cells))
             (destructuring-bind ((lb . lb-closed) . (ub . ub-closed))
                 (second last-two-cells)
               (declare (ignore lb-closed ub-closed))
               (if (= lb ub)
                   ;; Remove the last range entirely
                   (destructuring-bind ((lb . lb-closed) . (ub . ub-closed))
                       (first last-two-cells)
                     (declare (ignore lb lb-closed))
                     (setf (cdr last-two-cells) nil
                           (real-var/max var) ub
                           (real-var/max-closed var) ub-closed))
                   ;; Just modify the last range.
                   (setf (cdr (second last-two-cells)) (cons value nil)
                         (real-var/max-closed var) nil)))
             (setf (cdr (first last-two-cells)) (cons value nil)
                   (real-var/max-closed var) nil))
         (if (odo:assigned-p var)
             (notify! var :value)
             (notify! var :bound))))
    (t
     ;; Domain change. We need to search for the value to remove
     ;; from our lists...
       (loop
          :for prev-range-list := nil :then range-lists
          :for range-lists :on (real-var/ranges var)
          :for range := (first range-lists)
          :for ((lb . lb-closed) . (ub . ub-closed)) := range
          :if (and (= lb value)
                   (= ub value))
          ;; This is a range with a single element: the one to remove...
          :do (setf (cdr prev-range-list) (cdr range-lists))
          (loop-finish)
          :else :if (= lb value)
          :do (setf (cdr (car range)) nil)
          (loop-finish)
          :else :if (= ub value)
          :do (setf (cdr (cdr range)) nil)
          (loop-finish)
          :else :if (and (< lb value)
                         (> ub value))
          ;; Here's the complicated one. Need to split this range into
          ;; two ranges.
          :do (let* ((new-range (cons (cons value nil)
                                      (cons ub ub-closed)))
                     (new-range-cell (cons new-range (cdr range))))
                (setf (cdr range-lists) new-range-cell
                      (cdr range) (cons value nil)))
          (loop-finish))
       (notify! var :domain))))

(defmethod assert->=! ((var real-var) value)
  (log-debug "Asserting ~S>=~S" (odo:name var) value)
  (when (< (real-var/min var) value)
    (if (or (< (real-var/max var) value)
            (and (not (real-var/max-closed var))
                 (<= (real-var/max var) value)))
        (fail-or-deactivate! var)
        (loop
           :for range :in (real-var/ranges var)
           :for (lb . lb-closed) := (car range)
           :for (ub . ub-closed) := (cdr range)
           :when (or (< ub value)
                     (and (not ub-closed)
                          (<= ub value)))
           :do (pop (real-var/ranges var))
           :else
           :do
           (when (< lb value)
             (setf (car range) (cons value t)))
           (loop-finish)
           :finally
           (destructuring-bind (min . min-closed)
               (car (first (real-var/ranges var)))
             (setf (real-var/min var) min
                   (real-var/min-closed var) min-closed))
           (if (odo:assigned-p var)
               (notify! var :value)
               (notify! var :bound))))))

(defmethod assert->! ((var real-var) value)
  (log-debug "Asserting ~S>~S" (odo:name var) value)
  (when (or (< (real-var/min var) value)
            (and (real-var/min-closed var)
                 (<= (real-var/min var) value)))
    (if (<= (real-var/max var) value)
        (fail-or-deactivate! var)
        (loop
           :for range :in (real-var/ranges var)
           :for (lb . lb-closed) := (car range)
           :for (ub . ub-closed) := (cdr range)
           :when (<= ub value)
           :do (pop (real-var/ranges var))
           :else
           :do
           (when (or (< lb value)
                     (and lb-closed
                          (<= lb value)))
             (setf (car range) (cons value nil)))
           (loop-finish)
           :finally
           (destructuring-bind (min . min-closed)
               (car (first (real-var/ranges var)))
             (setf (real-var/min var) min
                   (real-var/min-closed var) min-closed))
           (if (odo:assigned-p var)
               (notify! var :value)
               (notify! var :bound))))))

(defmethod assert-<=! ((var real-var) value)
  (log-debug "Asserting ~S<=~S" (odo:name var) value)
  (log-trace "Ranges: ~S" (real-var/ranges var))
  (log-trace "Cached bounds: [~S,~S ~S,~S]" (real-var/min var) (real-var/min-closed var)
             (real-var/max var) (real-var/max-closed var))
  (when (> (real-var/max var) value)
    (if (or (> (real-var/min var) value)
            (and (not (real-var/min-closed var))
                 (>= (real-var/min var) value)))
        (fail-or-deactivate! var)
        (loop
           :for prev-range-cons := nil :then range-cons
           :for range-cons :on (real-var/ranges var)
           :for range := (first range-cons)
           :for ((lb . lb-closed) . (ub . ub-closed)) := range
           :when (or (> lb value)
                     (and (not lb-closed)
                          (>= lb value)))
           :do
           (destructuring-bind (max . max-closed)
               (cdr (first prev-range-cons))
             (setf (cdr prev-range-cons) nil
                   (real-var/max var) max
                   (real-var/max-closed var) max-closed))
           (loop-finish)
           :else
           :when (> ub value)
           :do (setf (cdr range-cons) nil
                     (real-var/max var) value
                     (real-var/max-closed var) t
                     (cdr range) (cons value t))
           (loop-finish)
           :finally
           (if (odo:assigned-p var)
               (notify! var :value)
               (notify! var :bound))))))

(defmethod assert-<! ((var real-var) value)
  (log-debug "Asserting ~S<~S" (odo:name var) value)
  (when (or (> (real-var/max var) value)
            (and (real-var/max-closed var)
                 (>= (real-var/max var) value)))
    (if (>= (real-var/min var) value)
        (fail-or-deactivate! var)
        (loop
           :for prev-range-cons := nil :then range-cons
           :for range-cons :on (real-var/ranges var)
           :for range := (first range-cons)
           :for ((lb . lb-closed) . (ub . ub-closed)) := range
           :when (>= lb value)
           :do
           (destructuring-bind (max . max-closed)
               (cdr (first prev-range-cons))
             (setf (cdr prev-range-cons) nil
                   (real-var/max var) max
                   (real-var/max-closed var) max-closed))
           (loop-finish)
           :else
           :when (or (> ub value)
                     (and ub-closed
                          (>= ub value)))
           :do (setf (cdr range-cons) nil
                     (real-var/max var) value
                     (real-var/max-closed var) nil
                     (cdr range) (cons value nil))
           (loop-finish)
           :finally
           (if (odo:assigned-p var)
               (notify! var :value)
               (notify! var :bound))))))
