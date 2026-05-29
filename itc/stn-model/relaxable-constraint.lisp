;;; -*- Mode:Common-Lisp; Package:ITC; Base:10 -*-

;;; Copyright (c) 2008-2015 Brian C. Williams, MIT.

;;; This software may not be redistributed, and can only be retained
;;; and used with the explicit written consent of the author,
;;; Brian C. Williams.

;;; This software is made available as is; no guarantee is provided
;;; with respect to performance or correct behavior.

;;; This software may only be used for non-commercial, non-profit,
;;; research activities.

(in-package :ITC)


;;; ***********************************************************************
;;;
;;;                    Relaxable Constraint Object
;;;
;;; ***********************************************************************

;;; Fix:
;;; o Move out of STN model to its own system/module/folder. - Action item for Peng Yu.

(defclass relaxable-STC (STC)

  ((lb-relaxable?
    :initarg :lb-relaxable?
    :accessor stc-lb-relaxable?
    :initform nil
    :documentation
    "Indicates if the lower bound can be relaxed.")

   (lb-cost-ratio
    :initarg :lb-cost-ratio
    :accessor stc-lb-cost-ratio
    :initform nil
    :documentation
    "A linear function gradient: indicates the ratio
     between cost and the relaxation of lb.")

   (lb-relaxed?
    :initarg :lb-relaxed?
    :accessor stc-lb-relaxed?
    :initform nil
    :documentation
    "Indicates if the lower bound has been relaxed.")

   (relaxed-lb
    :initarg :relaxed-lb
    :accessor stc-relaxed-lb
    :initform nil
    :documentation
    "Stores the relaxed value of lb.")

   (ub-relaxable?
    :initarg :ub-relaxable?
    :accessor stc-ub-relaxable?
    :initform nil
    :documentation
    "Indicates if the upper bound can be relaxed.")

   (ub-cost-ratio
    :initarg :ub-cost-ratio
    :accessor stc-ub-cost-ratio
    :initform nil
    :documentation
    "A linear function gradient: indicates the ratio
     between cost and the relaxation of ub.")

   (ub-relaxed?
    :initarg :ub-relaxed?
    :accessor stc-ub-relaxed?
    :initform nil
    :documentation
    "Indicates if the upper bound has been relaxed.")

   (relaxed-ub
    :initarg :relaxed-ub
    :accessor stc-relaxed-ub
    :initform nil
    :documentation
    "Stores the relaxed value of ub."))

  (:documentation
   "This object holds information about a relaxable simple temporal constraint."))

(defclass STC-Relaxation ()

  ((constraint
    :initarg :constraint
    :accessor stc-relaxation-constraint
    :initform nil
    :documentation
    "The relaxable-STC object this relaxation is being applied to.")

   (relaxing-lb?
    :initarg :relaxing-lb?
    :accessor stc-relaxation-lb?
    :initform nil
    :documentation
    "Indicate if the lower bound of the stc is being relaxed.")

   (relaxed-lb
    :initarg :relaxed-lb
    :accessor stc-relaxation-lb
    :initform nil
    :documentation
    "The relaxed lb.")

   (relaxing-ub?
    :initarg :relaxing-ub?
    :accessor stc-relaxation-ub?
    :initform nil
    :documentation
    "Indicate if the upper bound of the stc is being relaxed.")

   (relaxed-ub
    :initarg :relaxed-ub
    :accessor stc-relaxation-ub
    :initform nil
    :documentation
    "The relaxed ub."))

  (:documentation
   "This object holds information about the relaxation to a simple temporal constraint."))


(defgeneric apply-relaxation (relaxation)
    (:documentation
     "Apply the relaxed bounds of this relaxation to its stc"))

(defmethod apply-relaxation (relaxation)

  "Apply the relaxed bounds of this relaxation to its stc"

  (with-slots (constraint relaxing-lb? relaxed-lb relaxing-ub? relaxed-ub) relaxation

    (when relaxing-lb?
      (setf (stc-lb-relaxed? constraint) t)
      (setf (stc-relaxed-lb constraint) relaxed-lb))

    (when relaxing-ub?
      (setf (stc-ub-relaxed? constraint) t)
      (setf (stc-relaxed-ub constraint) relaxed-ub))

    (loop for d-edge in (stc-d-edges constraint) do

         (when (and (d-edge-lower-bound? d-edge) relaxing-lb?)
           ;; need to update the value in the d-edge
          ;; (format t "updating LB edge ~A to ~A~%" (d-edge-ub d-edge) (b- relaxed-lb))
           (update-edge-value d-edge (b- relaxed-lb)))

         (when (and (not (d-edge-lower-bound? d-edge)) relaxing-ub?)
           ;; need to update the value in the d-edge
          ;; (format t "updating UB edge ~A to ~A~%" (d-edge-ub d-edge) relaxed-ub)
           (update-edge-value d-edge relaxed-ub)))))


(defgeneric update-edge-value (edge new-value)
    (:documentation
     "Update the value and original value of the edge"))

(defmethod update-edge-value (edge new-value)

  "Update the value and original value of the edge"

  (setf (d-edge-initial-ub edge) new-value)

  (if (b= +infinity+ new-value)
    (setf (d-edge-ub edge) 1000000)

    (if (b= +-infinity+ new-value)
        (setf (d-edge-ub edge) -1000000)

        (setf (d-edge-ub edge) new-value))))


(defgeneric undo-relaxation (relaxation)
    (:documentation
     "Undo the relaxations for the stc."))

(defmethod undo-relaxation (relaxation)

  "Undo the relaxations for the stc."

  (with-slots (constraint relaxing-lb? relaxed-lb relaxing-ub? relaxed-ub) relaxation

    (when relaxing-lb?
      (setf (stc-lb-relaxed? constraint) nil))

    (when relaxing-ub?
      (setf (stc-ub-relaxed? constraint) t))

    (loop for d-edge in (stc-d-edges constraint) do

         (if (d-edge-lower-bound? d-edge)
           ;; need to recover the value of the d-edge
           (update-edge-value d-edge (b- (stc-lb constraint)))
           (update-edge-value d-edge (stc-ub constraint))))))
