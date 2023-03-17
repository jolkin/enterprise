(uiop:define-package #:opsat-v3/propagation/props/reif/probabilistic-duration
    (:use #:cl
          #:opsat-v3/doc
          #:opsat-v3/propagation/props/preds
          #:opsat-v3/propagation/props/macros
          #:opsat-v3/state-space/vars/defs
          #:alexandria
          #:iterate))

(in-package #:opsat-v3/propagation/props/reif/probabilistic-duration)

(defsection @opsat-v3-dev/propagation/props/reif/probabilistic-duration (:title "Probabilistic Duration Reif")
  "placeholder"
  (make-predicate/probabilistic-duration function))

(define-predicate probabilistic-duration
  (from-event nil :type :variable :read-only t)
  (to-event nil :type :variable :read-only t)
  ;; NOTE: To make the distribution slot work, :LIST was added as a valid
  ;; slot type to the propagator construction macros. Namely, the following
  ;; helper functions were modified:
  ;;   - map-slot-descriptions
  ;;   - make-constructor
  ;;   - make-binding-forms-for-slot
  ;; If these changes should not have been made, then the DISTRIBUTION slot
  ;; needs to be removed from this predicate. Since this slot is not being
  ;; used by the state checker anyway, it is safe to remove it.
  (distribution nil :type :list :read-only t))

;; TODO: Not sure if this is necessary. Subscribing the event variables
;; should be harmless, but also probably useless, since the predicate is
;; always "satisfied" (see state-checker below). Maybe in the future, when
;; chance constraints and risk allocation get tied in the propagator
;; architecture, this could be useful.
(define-predicate-subscriber ((pred probabilistic-duration) prop)
  (subscribe! -constraint-system- -from-event- prop :bound)
  (subscribe! -constraint-system- -to-event- prop :bound))

(define-predicate-state-checker (probabilistic-duration) ()
  (if (and (var-base/active-p -from-event-)
           (var-base/active-p -to-event-))
      ;; A probabilistic duration is always "satisfied" because it expresses
      ;; a contingent constraint on nature.
      :sat
      :inactive))

(define-predicate-propagator-maker ((pred probabilistic-duration) negated-p) ()
  (assert (not negated-p))
  ;; TODO: Make triple sure that this is used only when a temporal subsolver is in use.
  nil)

(defun make-predicate/probabilistic-duration (from-event to-event distribution)
  (make-probabilistic-duration :from-event from-event
                               :to-event to-event
                               :distribution distribution))
