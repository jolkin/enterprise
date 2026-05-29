(uiop:define-package #:opsat-v3/state-space/vars/bool
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/log
          #:opsat-v3/state-space/vars/defs)
  (:import-from #:odo))

(in-package #:opsat-v3/state-space/vars/bool)

(setup-logger)

(defsection @opsat-v3-dev/state-space/vars/bool (:title "Boolean Implementation")
  "This section defines constraint-system's standard implementation of
boolean variables.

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
+ `:/=`"
  (make-bool-var function))

(define-variable-interface opsat-v3-boolean-interface ()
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

(defstruct (bool-var (:include opsat-v3-boolean-interface)
                     (:copier nil)
                     (:conc-name bool-var/))
  (true-p t)
  (false-p t))

(defmethod opsat-v3/copy-variable ((var bool-var))
  (make-bool-var :meta (var-base/meta var)
                 :index (var-base/index var)
                 :true-p (bool-var/true-p var)
                 :false-p (bool-var/false-p var)
                 :active-p (var-base/active-p var)))


;;; Implement the Odo interface for booleans.

(defmethod odo:domain-type ((var bool-var))
  (make-instance 'odo:pure-boolean-domain))

(defmethod odo:integer-domain-p ((var bool-var) &optional pure)
  (declare (ignore pure))
  nil)

(defmethod odo:boolean-domain-p ((var bool-var) &optional pure)
  (declare (ignore pure))
  t)

(defmethod odo:real-domain-p ((var bool-var) &optional pure)
  (declare (ignore pure))
  nil)

(defmethod odo:in-domain-p ((var bool-var) el)
  (and
   (typep el 'boolean)
   (if el
       (bool-var/true-p var)
       (bool-var/false-p var))))

(defmethod odo:assigned-p ((var bool-var))
  (and
   (not (and (bool-var/true-p var)
             (bool-var/false-p var)))
   (or (bool-var/true-p var)
       (bool-var/false-p var))))

(defmethod odo:assigned-value ((var bool-var))
  (unless (odo:assigned-p var)
    (error "DOMAIN ERROR."))
  (bool-var/true-p var))

(defmethod odo:size ((var bool-var))
  (let ((size 0))
    (when (bool-var/true-p var)
      (incf size))
    (when (bool-var/false-p var)
      (incf size))
    size))

(defmethod odo:value-iterator ((var bool-var))
  (let ((vals (list)))
    (when (bool-var/true-p var)
      (push t vals))
    (when (bool-var/false-p var)
      (push nil vals))
    (odo:make-iterator
     :next-fun (lambda ()
                 (pop vals))
     :done-fun (lambda ()
                 (null vals)))))


;;; Modifications

(defmethod assert-=! ((var bool-var) value)
  (log-trace "Asserting ~S=~S" (odo:name var) value)
  (unless (odo:in-domain-p var value)
    (fail-or-deactivate! var))
  (unless (odo:assigned-p var)
    (if value
        (setf (bool-var/false-p var) nil)
        (setf (bool-var/true-p var) nil))
    (notify! var :value)))

(defmethod assert-/=! ((var bool-var) value)
  (log-trace "Asserting ~S/=~S" (odo:name var) value)
  (when (odo:in-domain-p var value)
    (if (odo:assigned-p var)
        (fail-or-deactivate! var)
        (progn
          (if value
              (setf (bool-var/true-p var) nil)
              (setf (bool-var/false-p var) nil))
          (notify! var :value)))))
