(in-package :temporal-controllability)

(defun dynamically-controllable?-rul-2021 (network)
  "
  Determine dynamic controllability

  Runtime:
  O(mn + nk^2 + knlogn)
  n = number of timepoints
  m = number of constraints
  k = number of contingent links

  Paper: 
  Speeding Up the RUL- Dynamic-Controllability-Checking Algorithm for Simple Temporal Networks with Uncertainty

  Input:
    network: A temporal-network instance
  
  Output:
    boolean - T if the STNU is dynamically controllable, NIL otherwise
    temporal-controllability::temporal-conflict - conflict given when the STNU is uncontrollable
    nil
    nil
  
  The last two nils are there to match how other dc-checking algorithms return
  "
  (let ((stnu (make-stnu-wrapper network)))
  (multiple-value-bind (is-dc conflicts)
      (rul-main stnu)
    ;; Always append two extra nils
    (values is-dc conflicts nil nil))))