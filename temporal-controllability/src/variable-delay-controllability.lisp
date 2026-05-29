(in-package :temporal-controllability)

(defun variable-delay-controllable? (stnu)
  "Implements a variable-delay controllability checker. The return values are
   whether or not the system is variable-delay controllable, and conflicts if not controllable."
  (delay-controllable? (convert-variable-to-fixed-delay stnu)))

(defun convert-variable-to-fixed-delay (stnu)
  "Bhargava 2022 Algorithm 1 p. 16"
  (let ((new-stnu (make-simple-temporal-network-with-uncertainty (gensym "FIXED-EQUIVALENT-")))
        (event-node-map (make-hash-table :test 'equal))
        (upper-gammas (make-hash-table :test 'equal))
        (lower-gammas (make-hash-table :test 'equal)))
    (do-constraints (constraint stnu)
      (let ((start-node (make-instance 'temporal-event :network new-stnu
                                                       ;; :id (tn:id (from-event constraint))
                                                       :name (tn:name (from-event constraint))))
            (end-node (make-instance 'temporal-event :network new-stnu
                                                     ;; :id (tn:id (to-event constraint))
                                                     :name (tn:name (to-event constraint)))))
        (if (gethash (from-event constraint) event-node-map)
          (setf start-node (gethash (from-event constraint) event-node-map))
          (setf (gethash (from-event constraint) event-node-map) start-node))
        (if (gethash (to-event constraint) event-node-map)
          (setf end-node (gethash (to-event constraint) event-node-map))
          (setf (gethash (to-event constraint) event-node-map) end-node))

        (when (not (typep constraint 'simple-temporal-constraint))
          (if (or (= (max-observation-delay constraint) +inf+)
                  (= (max-observation-delay constraint) (min-observation-delay constraint)))
            (make-instance 'tn:simple-contingent-temporal-constraint
                           :network new-stnu
                           :from-event start-node
                           :to-event end-node
                           :lower-bound (lower-bound constraint)
                           :upper-bound (upper-bound constraint)
                           :name (tn:name constraint)
                           :min-observation-delay (max-observation-delay constraint)
                           :max-observation-delay (max-observation-delay constraint))
            (if (>= (- (max-observation-delay constraint)
                       (min-observation-delay constraint))
                    (- (upper-bound constraint)
                       (lower-bound constraint)))
              (make-instance 'tn:simple-contingent-temporal-constraint
                             :network new-stnu
                             :from-event start-node
                             :to-event end-node
                             :lower-bound (lower-bound constraint)
                             :upper-bound (upper-bound constraint)
                             :name (tn:name constraint)
                             :min-observation-delay +inf+
                             :max-observation-delay +inf+)
              (progn
                (make-instance 'tn:simple-contingent-temporal-constraint
                               :network new-stnu
                               :from-event start-node
                               :to-event end-node
                               :name (tn:name constraint)
                               :lower-bound (+ (lower-bound constraint) (max-observation-delay constraint))
                               :upper-bound (+ (upper-bound constraint) (min-observation-delay constraint)))
                (setf (gethash (to-event constraint) upper-gammas) (max-observation-delay constraint))
                (setf (gethash (to-event constraint) lower-gammas) (min-observation-delay constraint))))))))

    (do-constraints (requirement stnu)
      (when (typep requirement 'simple-temporal-constraint)
        (let ((lb (lower-bound requirement))
              (ub (upper-bound requirement)))
          (when (gethash (from-event requirement) upper-gammas)
            (setf lb (- lb (gethash (from-event requirement) lower-gammas)))
            (setf ub (- ub (gethash (from-event requirement) upper-gammas))))
          (when (gethash (to-event requirement) upper-gammas)
            (setf lb (+ lb (gethash (to-event requirement) upper-gammas)))
            (setf ub (+ ub (gethash (to-event requirement) lower-gammas))))
          ;;(break "check req ~S" requirement)
          (make-instance 'tn:simple-temporal-constraint
                         :network new-stnu
                         :from-event (gethash (from-event requirement) event-node-map)
                         :to-event (gethash (to-event requirement) event-node-map)
                         :name (tn:name requirement)
                         :lower-bound lb
                         :upper-bound ub))))

    ;; (tn:do-constraints (constraint new-stnu)
    ;;   (format t "~A to ~A in [~A, ~A]~%" (tn:from-event constraint) (tn:to-event constraint) (tn:lower-bound constraint) (tn:upper-bound constraint)))

    new-stnu))
