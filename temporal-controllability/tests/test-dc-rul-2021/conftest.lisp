"
Temporal networks from papers

Speeding Up the RUL- Dynamic-Controllability-Checking Algorithm 
for Simple Temporal Networks with Uncertainty (rul-2021)

A Faster Algorithm for Converting Simple Temporal Networks
with Uncertainty into Dispatchable Form (fd-network)

A Fast Incremental Algorithm for Maintaining Dispatchability of 
Partially Controllable Plans (fast-idc)
"

(in-package :temporal-controllability/test)
(in-suite :temporal-controllability/dc)

;;; ----------------------------------------------------------------------
;;; Test helpers
;;; ----------------------------------------------------------------------

(defun call-rul-2021 (network)
  "Call rul-2021 and return dc, conflict"
  (multiple-value-bind (dc conflict &rest _)
    (dynamically-controllable? network :algorithm :rul-2021)
    (values dc conflict)))

(defmacro assert-dc (dc conflict)
  "Assert DC is T and conflict = NIL. If conflict is not NIL, print"
  `(progn
     (when ,conflict
       (tc::print-conflict ,conflict))
     (is (eq ,dc t) "Expected DC is T, got not DC")
     (is (null ,conflict) "Expected no conflict, got some conflict")))

(defmacro assert-non-dc (dc conflict)
  "Assert DC is NIL and conflict != NIL. Prints the conflict as well."
  `(progn
     (is (null dc) "Expected not DC, got DC")
     (is (not (null conflict)) "Expected some conflict, got no conflict")
     (tc::print-conflict conflict)))

;; ----------------------------------------------------------------------
;;; Test fixtures
;;; ----------------------------------------------------------------------

(defun simple-non-dc-network()
  "
  stn

      [1,2]     [1,2]
  A ------> B -------> C
  A -----------------> C
          [0,1]
  "
  (let ((network (tn:make-simple-temporal-network-with-uncertainty :simple-non-dc-network)))
    (make-instance 'tn:simple-temporal-constraint
                   :network network :from-event :A :to-event :B
                   :lower-bound 1 :upper-bound 2)
    (make-instance 'tn:simple-temporal-constraint
                   :network network :from-event :B :to-event :C
                   :lower-bound 1 :upper-bound 2)
    (make-instance 'tn:simple-temporal-constraint
                   :network network :from-event :A :to-event :C
                   :lower-bound 0 :upper-bound 1)
    network))


(defun simple-dc-network ()
  "
  stn

    [1,2]     [1,2]
  A ------> B -------> C
  A -----------------> C
          [1,2]
  "
  (let ((network (tn:make-simple-temporal-network-with-uncertainty :simple-dc-network)))
    (make-instance 'tn:simple-temporal-constraint
                   :network network :from-event :A :to-event :B
                   :lower-bound 1 :upper-bound 2)
    (make-instance 'tn:simple-temporal-constraint
                   :network network :from-event :B :to-event :C
                   :lower-bound 1 :upper-bound 2)
    (make-instance 'tn:simple-temporal-constraint
                   :network network :from-event :A :to-event :C
                   :lower-bound 1 :upper-bound 2)
    network))


(defun spacecraft-top-timeline-dc-network ()
 "
  network

        [1,60]      [5,90]      [0, inf]
  W ========> T --------> I ---------> J
  = means contingent link
  - means ordinary link

  NOTE:

  The paper adds edges to the distance graph differently for contingent vs requirement constraints
 "
  (let ((network (tn:make-simple-temporal-network-with-uncertainty :spacecraft-top-timeline-dc-network)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                    :network network :from-event :W :to-event :T
                    :lower-bound 1 :upper-bound 60)
    (make-instance 'tn:simple-temporal-constraint
                    :network network :from-event :T :to-event :I
                    :lower-bound 5 :upper-bound 90)
    (make-instance 'tn:simple-temporal-constraint
                    :network network :from-event :I :to-event :J
                    :lower-bound 0 :upper-bound +inf+)
    network))


(defun spacecraft-bottom-timeline-dc-network ()
  "
  network

         [1,30]      [8,100]     [1, 30]
    A ========> B --------> C =========> D
    = means contingent link
    - means ordinary link
  "
  (let ((network (tn:make-simple-temporal-network-with-uncertainty :spacecraft-bottom-timeline-dc-network)))
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network network :from-event :A :to-event :B
                   :lower-bound 1 :upper-bound 30)
    (make-instance 'tn:simple-temporal-constraint
                   :network network :from-event :B :to-event :C
                   :lower-bound 8 :upper-bound 100)
    (make-instance 'tn:simple-contingent-temporal-constraint
                :network network :from-event :C :to-event :D
                :lower-bound 1 :upper-bound 30)
    network))


(defun spacecraft-full-dc-network ()
  "
  network

  from fd-network paper figure 1b
  "
  (let ((network (tn:make-simple-temporal-network-with-uncertainty :spacecraft-full-dc-network)))
    ; top
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network network :from-event :W :to-event :T
                   :lower-bound 1 :upper-bound 60)
    (make-instance 'tn:simple-temporal-constraint
                   :network network :from-event :T :to-event :I
                   :lower-bound 5 :upper-bound 90)
    (make-instance 'tn:simple-temporal-constraint
                   :network network :from-event :I :to-event :J
                   :lower-bound 0 :upper-bound +inf+)
    ; bridge
    (make-instance 'tn:simple-temporal-constraint
                   :network network :from-event :B :to-event :T
                   :lower-bound 0 :upper-bound +inf+)
    (make-instance 'tn:simple-temporal-constraint
                   :network network :from-event :I :to-event :C
                   :lower-bound 0 :upper-bound +inf+)
    ; bottom
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network network :from-event :A :to-event :B
                   :lower-bound 1 :upper-bound 30)
    (make-instance 'tn:simple-contingent-temporal-constraint
                   :network network :from-event :C :to-event :D
                   :lower-bound 1 :upper-bound 30)
    (make-instance 'tn:simple-temporal-constraint
                   :network network :from-event :B :to-event :C
                   :lower-bound 8 :upper-bound 100)
    network))


(defun fast-idc-dc-network()
  "
  stn

  fast-idc figure 2 dc version

  Change the constraint between D and H to make the scenario non-DC
  "
  (let ((network (tn:make-simple-temporal-network-with-uncertainty :fast-idc-dc-network)))
  (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :A :to-event :B
                  :lower-bound 1 :upper-bound 2)
  (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :B :to-event :C
                  :lower-bound 1 :upper-bound 2)
  (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :C :to-event :D
                  :lower-bound 2 :upper-bound 6)
  (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :D :to-event :H
                  :lower-bound 2 :upper-bound 17)
  (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :A :to-event :E
                  :lower-bound 4 :upper-bound 6)
  (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :E :to-event :F
                  :lower-bound 1 :upper-bound 11)
  (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :F :to-event :G
                  :lower-bound 2 :upper-bound 4)
  (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :G :to-event :H
                  :lower-bound 1 :upper-bound 5)
  network))


(defun fast-idc-non-dc-network()
  "
  stn

  fast-idc figure 2 non-dc version

  Change the constraint between D and H to make the scenario non-DC
  "
  (let ((network (tn:make-simple-temporal-network-with-uncertainty :fast-idc-non-dc-network)))
  (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :A :to-event :B
                  :lower-bound 1 :upper-bound 2)
  (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :B :to-event :C
                  :lower-bound 1 :upper-bound 2)
  (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :C :to-event :D
                  :lower-bound 2 :upper-bound 6)
  (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :D :to-event :H
                  :lower-bound 17 :upper-bound 2) ; <- swapped weight to make non-dc
  (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :A :to-event :E
                  :lower-bound 4 :upper-bound 6)
  (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :E :to-event :F
                  :lower-bound 1 :upper-bound 11)
  (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :F :to-event :G
                  :lower-bound 2 :upper-bound 4)
  (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :G :to-event :H
                  :lower-bound 1 :upper-bound 5)
  network))


(defun rul-figure-2-non-dc-network ()
  "
  stnu

  rul-2021 paper 2
                                                                          <========= (LC 8)
  S -------> T -------> W -------> A2 =========> C2 -------> X -------> C =========> A
        2          5           3        (LC)c2:2        3          1        (UC)C:-20

  Contingent links:
  (A,8,20,C) from the paragraph below Fig.2
  (A2,2,inf,C2) assumed UC edge is infinity
  "
  (let ((network (tn:make-simple-temporal-network-with-uncertainty :rul-figure-2-non-dc-network)))
      
      ;; Requirement links
      (make-instance 'tn:simple-temporal-constraint
                    :network network :from-event :S :to-event :T
                    :lower-bound 2 :upper-bound 2)
      (make-instance 'tn:simple-temporal-constraint
                    :network network :from-event :T :to-event :W
                    :lower-bound 5 :upper-bound 5)
      (make-instance 'tn:simple-temporal-constraint
                    :network network :from-event :W :to-event :A2
                    :lower-bound 3 :upper-bound 3)
      (make-instance 'tn:simple-temporal-constraint
                    :network network :from-event :C2 :to-event :X
                    :lower-bound 3 :upper-bound 3)
      (make-instance 'tn:simple-temporal-constraint
                    :network network :from-event :X :to-event :C
                    :lower-bound 1 :upper-bound 1)

      ;; Contingent links
      (make-instance 'tn:simple-contingent-temporal-constraint
                    :network network :from-event :A2 :to-event :C2
                    :lower-bound 2 :upper-bound most-positive-fixnum)

      (make-instance 'tn:simple-contingent-temporal-constraint
                    :network network :from-event :A :to-event :C
                    :lower-bound 8 :upper-bound 20)

      network))

(defun rul-figure-5-non-dc-network ()
  "
  stnu

  rul-2021 paper 5 (non-dc)
  X -------> C ========> A
    (X,2,4,C)    (A,1,10,C)

  Contingent links:
  (A,1,10,C) representing
  "
  (let ((network (tn:make-simple-temporal-network-with-uncertainty :rul-figure-5-non-dc-network)))
    
    ;; Requirement links
    (make-instance 'tn:simple-temporal-constraint
                  :network network :from-event :X :to-event :C
                  :lower-bound 2 :upper-bound 4)

    ;; Contingent links
    (make-instance 'tn:simple-contingent-temporal-constraint
                  :network network :from-event :A :to-event :C
                  :lower-bound 1 :upper-bound 10)

    network))


(defun rul-figure-5-dc-network ()
  "
  stnu

  rul-2021 paper 5
  X -------> C ========> A
      (-2,4)    (A,1,10,C)

  Contingent links:
  (A,1,10,C) representing
  (LC) A=>C with c:1   (x=1)
  (UC) C=>A with C:-10 (y=10)
  "
  (let ((network (tn:make-simple-temporal-network-with-uncertainty :rul-figure-5-dc-network)))
  
  ;; Requirement links
  (make-instance 'tn:simple-temporal-constraint
                :network network :from-event :X :to-event :C
                :lower-bound -4 :upper-bound 2)

  ;; Contingent links
  (make-instance 'tn:simple-contingent-temporal-constraint
                :network network :from-event :A :to-event :C
                :lower-bound 1 :upper-bound 10)

  network))


(defun rul-figure-8-non-dc-network ()
  "
  stnu

  rul-2021 figure 8 (non-dc)


  Figure 8 references Figure 1's network:
        11                 8
  X ------------> C1 <------------ C2
    <------------     ------------>
        -7                    -1
  A1 ==========> C1    A2 ==========> C2
      (A1,1,3,C1)          (A2,1,10,C2)

  Contingent links:
  (A1,1,3,C1) representing
  (LC) A1=>C1 with c:1   (x=1)
  (UC) C1=>A1 with C:-3  (y=3)

  (A2,1,10,C2) representing
  (LC) A2=>C2 with c:1   (x=1)
  (UC) C2=>A2 with C:-10 (y=10)
  "
  (let ((network (tn:make-simple-temporal-network-with-uncertainty :rul-figure-8-non-dc-network)))
  
  ;; Requirement links
  (make-instance 'tn:simple-temporal-constraint
                :network network :from-event :X :to-event :C1
                :lower-bound 7 :upper-bound 11)
  (make-instance 'tn:simple-temporal-constraint
                :network network :from-event :C1 :to-event :C2
                :lower-bound 1 :upper-bound 8)

  ;; Contingent links
  (make-instance 'tn:simple-contingent-temporal-constraint
                :network network :from-event :A1 :to-event :C1
                :lower-bound 1 :upper-bound 3)
  (make-instance 'tn:simple-contingent-temporal-constraint
                :network network :from-event :A2 :to-event :C2
                :lower-bound 1 :upper-bound 10)

  network))