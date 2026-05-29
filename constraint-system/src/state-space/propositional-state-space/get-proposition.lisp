;;; -*- Mode:Common-Lisp; Package:CS; Base:10 -*-

;;; Copyright (c) 2014-2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :CS)

;;; FIX:
;;; o Delete all commented out internalize-proposition and get-proposition defgenerics and methods from TMS when tests pass.
;;; o Use consistent arguments (positional vs keyword) between get-[proposition|variable|assignment] and new-[proposition|variable|assignment]
(defgeneric get-proposition (constraint-system-or-state-space description
                             &key allow-objects? check? create? &allow-other-keys)
  (:documentation "=> cs-essential-proposition object.
                   Returns a proposition object for DESCRIPTION
                   in CONSTRAINT-SYSTEM-OR-STATE-SPACE.
                   + CONSTRAINT-SYSTEM-OR-STATE-SPACE is a STATE-CONSTRAINT-SYSTEM
                     or a CS-STATE-SPACE object.
                   + DESCRIPTION is an sexp describing a proposition OR
                     an object instance of a defined proposition of STATE-SPACE.
                   + If ALLOW-OBJECTS?, then description or its elements may be objects.
                   + CHECK?, if TRUE, then checks that DESCRIPTION is a valid
                     for STATE-SPACE.
                     If not, issues an error.  Defaults to T.
                   + CREATE?, if TRUE, generates proposition if it doesn't
                     already exist.  Defaults to nil."))

(defmethod get-proposition :before
    ((state-space cs-propositional-state-space) description
     &key (allow-objects? nil) (check? 'T) &allow-other-keys)

  "=> cs-essential-proposition object.
   Returns a proposition object for DESCRIPTION in STATE-SPACE.
   See defgeneric for details."

  (when check?
    (unless (check-proposition-description? state-space description
                                            :allow-objects? allow-objects?)
      (error "~A is an invalid propositional description for ~a." description state-space))))

(defmethod get-proposition
    ((state-space cs-propositional-state-space) description
     &key (create? nil) &allow-other-keys)

  "=> cs-essential-proposition object.
   Returns a proposition object for DESCRIPTION in STATE-SPACE.
   See defgeneric for details."

  (if (typep description +essential-proposition-class+)
      description
      (or (get-variable state-space description :check? nil) ; Already checked by :before.
          (when create?
            (new-proposition state-space
                             :description description
                             :source `(get-proposition ,state-space))))))
