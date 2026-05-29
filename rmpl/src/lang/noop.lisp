(uiop:define-package #:rmpl/lang/noop
    (:use #:cl
          #:anaphora
          #:rmpl/automata/odo-automata
          #:rmpl/doc
          #:rmpl/lang/control-program-method)
  (:import-from #:rmpl/lang/symbol-defs
                #:noop))

(in-package #:rmpl/lang/noop)

(defsection @rmpl/lang/noop (:title "Noop")
  (noop generic-function))

(define-control-program-generic noop ()
  (:documentation "An action that does nothing and can take any time to
complete."))

(define-control-program noop ()
  ;; TODO: Should noops be primitive-function-location or a composite location?
  ;;
  ;; (aprog1 (make-instance 'xor-composite-location)
  ;;   (let ((wait-primitive (make-instance 'primitive-constraint-location
  ;;                                        :constraints nil
  ;;                                        :parent it))
  ;;         (end-primitive (make-instance 'primitive-constraint-location
  ;;                                       :constraints nil
  ;;                                       :parent it))
  ;;         (clock-var (add-clock-variable! it (gensym "CLOCK-VAR")))
  ;;         (clock-parameter (add-clock-parameter! it (gensym "CLOCK-PARAM"))))

  ;;     (push wait-primitive (location-locations it))
  ;;     (push end-primitive (location-locations it))
  ;;     (setf (location-default-entry it) wait-primitive
  ;;           (location-default-exit it) end-primitive)

  ;;     (add-transition! wait-primitive end-primitive
  ;;                      :guard (odo:make-state-constraint
  ;;                              (odo:ge (odo:@ clock-var odo:+current-time+)
  ;;                                      (odo:@ clock-parameter odo:+current-time+))))))
  (make-instance 'primitive-function-location :function-name 'noop :args nil))
