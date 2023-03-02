;;;; This file provides functionality for reading a temporal network
;;;; in XML format, and converting into a temporal-networks object.
;;;; This file is specialized for pSTNs.

(in-package #:rubato/benchmarks/old)

(defun read-temporal-network-file (temporal-network-filename)
  "Read in and parse a temporal network file."
  (let ((temporal-network-string (mtk-utils:read-file-to-string
                                  (pathname temporal-network-filename)
                                  :multibyte t)))
    (parse-temporal-network-string temporal-network-string)))

(defun parse-temporal-network-string (tn-string)
  "Parse the temporal network from an XML string."
  (let ((tn-lxml (s-xml:parse-xml-string tn-string))
        tn-name)
    (assert (or (eql (tag-name tn-lxml) :cctp)
                (eql (tag-name tn-lxml) :tpn)))
    (setf tn-name (dolist (tag (tag-body tn-lxml) "unnamed-pstn")
                    (when (eql (tag-name tag) :name)
                      (return (second tag)))))
    (let ((temporal-network (make-pstn (make-symbol (string-upcase tn-name))))
          (event-id-ht (make-hash-table :test 'equal))
          chance-constraint)
      ;; Parse the events.
      (dolist (tag (tag-body tn-lxml))
        (when (eql (tag-name tag) :event)
          (multiple-value-bind (id event) (parse-event tag)
            (setf (gethash id event-id-ht) event))))
      ;; Parse the temporal constraints and activities.
      (dolist (tag (tag-body tn-lxml))
        (when (eql (tag-name tag) :arc)
          (add-temporal-constraint! temporal-network
                                    (parse-constraint tag event-id-ht))))
      ;; Parse the chance constraint.
      (dolist (tag (tag-body tn-lxml))
        (when (eql (tag-name tag) :chance_constraint)
          (setf chance-constraint
                (parse-chance-constraint tag temporal-network))
          (return)))
      ;; Return the pSTN and the chance constraint.
      (values temporal-network chance-constraint))))

(defun parse-event (tag)
  "Parse an event from LXML. Return the id of the event and the event
  object."
  (assert (eql (tag-name tag) :event))
  (let (id name)
    (dolist (entry (tag-body tag))
      (case (tag-name entry)
        (:id (setf id (second entry)))
        ((:name :primitive) (setf name (second entry)))))
    (values id (temporal-networks::make-temporal-event
                (make-symbol (string-upcase name))))))

(defun parse-constraint (tag event-id-ht)
  "Parse a constraint from LXML, based on the event objects stored in
  the hash table."
  (assert (or (eql (tag-name tag) :constraint)
              (eql (tag-name tag) :arc)))
  (case (constraint-type tag)
    (:controllable
     (let (start-id end-id name lb ub)
       (dolist (entry (tag-body tag))
         (case (tag-name entry)
           (:start (setf start-id (second entry)))
           (:end (setf end-id (second entry)))
           ((:name :primitive) (setf name (second entry)))
           (:lowerbound (setf lb (parse-number (second entry))))
           (:upperbound (setf ub (parse-number (second entry))))))
       (make-temporal-constraint (gethash start-id event-id-ht)
                                 (gethash end-id event-id-ht)
                                 (make-bounded-temporal-duration
                                  lb ub :controllable? t)
                                 (make-symbol (string-upcase name)))))
    (:uncontrollable
     (let (start-id end-id name mean var)
       (dolist (entry (tag-body tag))
         (case (tag-name entry)
           (:start (setf start-id (second entry)))
           (:end (setf end-id (second entry)))
           ((:name :primitive) (setf name (second entry)))
           (:mean (setf mean (parse-number (second entry))))
           (:var (setf var (parse-number (second entry))))))
       (make-temporal-constraint (gethash start-id event-id-ht)
                                 (gethash end-id event-id-ht)
                                 (make-probabilistic-temporal-duration
                                  (make-normal-distribution
                                   mean (expt var 0.5)))
                                 (make-symbol (string-upcase name)))))
    (otherwise
     (error "Constraint type not recognized: ~a." tag))))

(defun constraint-type (tag)
  (dolist (entry (tag-body tag))
    (when (eql (tag-name entry) :type)
      (return (intern (string-upcase (second entry)) "KEYWORD")))))

(defun parse-chance-constraint (tag temporal-network)
  "Parse a chance constraint's risk bound from LXML, and attach all
  the relevant probabilistic durations."
  (assert (eql (tag-name tag) :chance_constraint))
  (let (risk-bound)
    (dolist (entry (tag-body tag))
      (case (tag-name entry)
        (:risk-bound (setf risk-bound (parse-number (second entry))))))
    (let (probabilistic-durations)
      (dolist (constraint (constraints-with-probabilistic-durations
                           temporal-network))
        (push (temporal-constraint-duration constraint)
              probabilistic-durations))
      (make-temporal-cc risk-bound probabilistic-durations))))

(defun parse-number (s)
  "Parse a number, possibly returning +/-infinity."
  (let ((a (string-downcase (string-trim " " s))))
    (cond ((or (equalp a "+inf")
               (equalp a "inf")
               (equalp a "+infinity")
               (equalp a "infinity"))
           +inf+)
          ((or (equalp a "-inf")
               (equalp a "-infinity"))
           +-inf+)
          (t
           (float (read-from-string a))))))

(defun parse-boolean (s)
  "Parse a boolean from a string, converting true to T and false to
  NIL."
  (let ((a (string-downcase (string-trim " " s))))
    (cond ((or (equalp a "true")
               (equalp a "t")
               (equalp a "yes")
               (equalp a "y"))
           t)
          ((or (equalp a "false")
               (equalp a "f")
               (equalp a "no")
               (equalp a "n"))
           nil)
          (t
           (error (format nil "Cannot convert to boolean: ~a." s))))))

(defun tag-name (tag)
  (if (listp tag)
      (first tag)
      tag))

(defun tag-body (tag)
  (if (listp tag)
      (cdr tag)
      nil))

(defun gethash-or-error (key ht
                         &key (error-text
                               "Could not find \"~a\" in the hash table."))
  "A utility function: look up something in a hash table, or throw an
  error if the key does not exist."
  (let ((obj nil)
        (foundp nil))
    (multiple-value-setq (obj foundp) (gethash key ht))
    (if foundp
        obj
        (error (format nil error-text key)))))
