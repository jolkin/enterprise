(in-package #:rubato/utilities)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; GENERAL TYPES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defstruct (rubato-variable (:conc-name var/))
  (name (gensym "VAR-") :type symbol))

(defmethod print-object ((var rubato-variable) stream)
  (format stream "#<~a>" (var/name var)))

(defstruct (boolean-variable (:conc-name bvar/)
                             (:include rubato-variable
                                       (name (gensym "BVAR-")))))

(defstruct (numeric-variable (:conc-name nvar/)
                             (:include rubato-variable
                                       (name (gensym "NVAR-"))))
  (lower-bound +-inf+ :type real)
  (upper-bound +inf+ :type real))

(defstruct (discrete-variable (:conc-name dvar/)
                              (:include numeric-variable
                                        (name (gensym "DVAR-")))))

(defstruct (continuous-variable (:conc-name cvar/)
                                (:include numeric-variable
                                          (name (gensym "CVAR-")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; RUBATO-SPECIFIC TYPES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defstruct (risk-allocation-variable (:conc-name ra-var/)
                                     (:include continuous-variable
                                               (name (gensym "RA-VAR-"))
                                               (lower-bound 0)))
  (initial-point 0 :type real))

;; (defmethod print-object ((var rubato-variable) stream)
;;   (with-slots (name lower-bound upper-bound initial-point) var
;;     (format stream
;;             "#<~a :lower-bound ~s :upper-bound ~s :initial-point ~s>"
;;             name lower-bound upper-bound initial-point)))

(defstruct (search-variable (:conc-name s-var/)
                            (:include discrete-variable
                                      (name (gensym "S-VAR-")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; NUM-OPT MAPPINGS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun map-variable-to-num-opt (variable)
  (check-type variable continuous-variable)
  (make-instance 'num-opt:continuous-variable
                 :name (var/name variable)
                 :lower-bound (nvar/lower-bound variable)
                 :upper-bound (nvar/upper-bound variable)))
