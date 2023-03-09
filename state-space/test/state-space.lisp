(in-package #:state-space/test)

(def-suite :state-space/state-space :in :state-space)
(in-suite :state-space/state-space)

(test test/state-spaces
      (let* ((var-descriptions
               '((a :domain ((1) (2) (3)))
                 (b :domain ((1) (2)))))
             (state-space (make-instance 'state-space :variable-descriptions var-descriptions)))

        (with-slots ((variables state-space::variables) (assignment-ht state-space::assignment-ht)) state-space
          (is (= 5 (hash-table-count assignment-ht)))
          (is (= 2 (length variables)))
          (is (= 2 (state-space::state-variable-index (first (state-space::state-space-variables state-space))))))))

(test test/clause-creation
  (let* ((var-descriptions
          '((a :domain ((1) (2) (3)))
            (b :domain ((1) (2)))
            (c :domain ((1) (2) (3) (4)))))
         ;;create the state space
         (state-space (make-instance 'state-space :variable-descriptions var-descriptions))
	   
         ;;allocate some clauses
         (universal1 (get-clause-from-descriptions state-space nil)) ;two copies of the universal
         (universal2 (get-clause-from-descriptions state-space nil))
         (testa-1 (get-clause-from-descriptions state-space '((= a 1) (= b 2)))) ;two copies of an arbitrary clause
         (testa-2 (get-clause-from-descriptions state-space '((= b 2) (= a 1))))
         (testb (get-clause-from-descriptions state-space '((= a 1) (= a 2))))) ;an invalid clause - two assignments to a
    
    ;;throwaway valid clause
    (get-clause-from-descriptions state-space '((= a 1) (= b 2) (= c 4)))

    ;;bad description, tests for an error
    (signals error (get-clause-from-descriptions state-space '((= a 1) (= b 2) (= c 400))))

    (is (not (null universal1)))
    (is (equal universal1 universal2))
    (is (equal testa-1 testa-2))
    (is (not testb))
    (is (= 3 (hash-table-count (state-space::state-space-clause-ht state-space))))))

;; Test several types of intersections. Subtests:
;; a: {A=1}int{B=1}={A=1,B=1} ;simple intersection (making the result first)
;; b: {A=1}int{nil}={A=1}     ;simple intersection with a universal clause
;; c: {A=1}int{A=2}=nil       ;inconsistency checking
;; d: {A=1,B=1}int{B=1,C=2}={A=1,B=1,C=2} ;int with overlap

;; Clauses below are defined with the letter of the test they first appear in"
(test test/interactions
  (let* ((var-descriptions
           '((a :domain ((1) (2) (3)))
             (b :domain ((1) (2)))
             (c :domain ((1) (2) (3) (4)))))
		 ;;create the state space
		 (state-space (make-instance 'state-space :variable-descriptions var-descriptions))
		 (universal (get-clause-from-descriptions state-space nil))
		 (clause-a0 (get-clause-from-descriptions state-space '((= a 1) (= b 1))))
		 (clause-a1 (get-clause-from-descriptions state-space '((= a 1))))
		 (clause-a2 (get-clause-from-descriptions state-space '((= b 1))))
		 (clause-c (get-clause-from-descriptions state-space '((= a 2))))
		 (clause-d1 (get-clause-from-descriptions state-space '((= b 1) (= c 2))))
		 (clause-d2 (get-clause-from-descriptions state-space '((= a 1) (= b 1) (= c 2)))))

	(is (equal clause-a0 (clause-intersection clause-a1 clause-a2)))
	(is (equal clause-a1 (clause-intersection universal clause-a1)))
	(is (not (clause-intersection clause-a1 clause-c)))
	(is (equal clause-d2 (clause-intersection clause-a0 clause-d1)))))
  

;; "Test the subsumed and contradictory functions. Tests:
;; a:{A=1}subsumed-by{A=1,B=1} = nil
;; b:{A=1,B=1}subsumed-by{A=1} = t
;; c:{B=1}subsumed-by{A=1} = nil
;; d:{A=1}subsumed-by{nil} = t  (note that {nil} is the universal clause, everything is subsumed by it)
;; e:{nil}subsumed-by{A=1} = nil
;; f:{A=1}subsumed-by{A=1} = t
;; g:{A=1}subsumed-by{A=2} = nil
;; h:{nil}subsumed-by{nil} = t  

;; i: {A=1}contradicts{A=1,B=1} = nil
;; j: {A=1}contradicts{B=1} = nil
;; k: {A=1}contradicts{A=2} = t
;; l: {A=1,B=1}contradicts{B=2,C=2} = t
;; m: {A=1}contradicts{nil} = nil"

(test test/subsumed-contradictory
    (let* ((var-descriptions
		  '((a :domain ((1) (2) (3)))
			(b :domain ((1) (2)))
			(c :domain ((1) (2) (3) (4)))))
           ;;create the state space
           (state-space (make-instance 'state-space :variable-descriptions var-descriptions))
           (universal (get-clause-from-descriptions state-space nil))
           (clause-a1 (get-clause-from-descriptions state-space '((= a 1))))
           (clause-a2 (get-clause-from-descriptions state-space '((= a 2))))
           (clause-b1 (get-clause-from-descriptions state-space '((= b 1))))
           (clause-a1b1 (get-clause-from-descriptions state-space '((= a 1) (= b 1))))
           (clause-b2c2 (get-clause-from-descriptions state-space '((= b 2) (= c 2)))))
      
      (is (not (clause-subsumed? clause-a1 clause-a1b1)))
      (is (clause-subsumed? clause-a1b1 clause-a1))
      (is (not (clause-subsumed? clause-b1 clause-a1)))
      (is (clause-subsumed? clause-a1 universal))
      (is (not (clause-subsumed? universal clause-a1)))
      (is (clause-subsumed? clause-a1 clause-a1))
      (is (not (clause-subsumed? clause-a1 clause-a2)))
      (is (clause-subsumed? universal universal))

      (is (not (clauses-contradictory? clause-a1 clause-a1b1)))
      (is (not (clauses-contradictory? clause-a1 clause-b1)))
      (is (clauses-contradictory? clause-a1 clause-a2))
      (is (clauses-contradictory? clause-a1b1 clause-b2c2))
      (is (not (clauses-contradictory? clause-a1 universal)))))



(test test/conflicts
  (let*  ((var-descriptions
            '((a :domain ((1) (2) (3)))
              (b :domain ((1) (2)))
              (c :domain ((1) (2) (3) (4)))))
		  ;;create the state space
		  (state-space (make-instance 'state-space-w-conflicts :variable-descriptions var-descriptions))
		  (universal (get-universal-clause state-space))
		  (clause-a1 (get-clause-from-descriptions state-space '((= a 1))))
		  (clause-a2 (get-clause-from-descriptions state-space '((= a 2))))
		  (clause-a3 (get-clause-from-descriptions state-space '((= a 3))))
		  (clause-b1 (get-clause-from-descriptions state-space '((= b 1))))
		  (clause-b2 (get-clause-from-descriptions state-space '((= b 2))))
		  (clause-a1b1 (get-clause-from-descriptions state-space '((= a 1) (= b 1))))
		  (clause-b1c2 (get-clause-from-descriptions state-space '((= b 1) (= c 2))))
		  (clause-a3b1 (get-clause-from-descriptions state-space '((= a 3) (= b 1))))
		  (clause-a3b2 (get-clause-from-descriptions state-space '((= a 3) (= b 2))))
		  (clause-a2b1 (get-clause-from-descriptions state-space '((= a 2) (= b 1))))
		  (clause-a3c1 (get-clause-from-descriptions state-space '((= a 3) (= c 1))))
          (clause-a2b1c3 (get-clause-from-descriptions state-space '((= a 2) (= b 1) (= c 3)))))

    ;;create clauses for one of the compound ones
    (is (alexandria:set-equal (list clause-b2 clause-a2 clause-a3) (kernels-of-conflict clause-a1b1)) :test #'eql)

    (is (clause-avoids-all-conflicts? universal))

    (is (would-conflicts-remove-all-kernels? (list universal)))

    ;;add conflicts
    (add-conflict! state-space clause-a1)
    (add-conflict! state-space clause-b2)

    ;;test the conflicts
    (is (alexandria:set-equal (list clause-b2 clause-a1) (state-space::state-space-conflicts state-space)) :test #'eql)

    ;;test the kernels
    (is (alexandria:set-equal (list clause-a2b1 clause-a3b1) (state-space-kernels state-space)) :test #'eql)
    
    ;;test valid checking
    (is (clause-valid? clause-b1c2))
    (is (not (clause-valid? clause-a3b2)))
    (is (clause-valid? universal))

    ;;test conflict avoidance
    (is (not (clause-avoids-all-conflicts? clause-a3c1)))
    (is (clause-avoids-all-conflicts? clause-a2b1c3))
    (is (not (clause-avoids-all-conflicts? universal)))

    ;;Test check on the effect of new conflcits
    (is (not (would-conflicts-remove-all-kernels? (list clause-a1))))
    (is (would-conflicts-remove-all-kernels? (list clause-b1)))
    (is (would-conflicts-remove-all-kernels? (list clause-b1 clause-a1)))

    (is (not (null (get-valid-full-assignment state-space))))

    (is (= 8 (length (get-all-consistent-clauses state-space))))

    ;;now make the whole space infeasible
    (add-conflict! state-space clause-b1)
    (is (not (state-space-kernels state-space)))
    ;;make sure the universal clause fails correctly
    (is (not (clause-valid? universal)))
    (is (not (clause-valid? clause-b1c2)))
    (is (not (clause-avoids-all-conflicts? universal)))
    (is (not (clause-avoids-all-conflicts? clause-a2b1c3)))))


(test test/committing
    (let*  ((var-descriptions
              '((a :domain ((1) (2) (3)))
                (b :domain ((1) (2)))
                (c :domain ((1) (2) (3) (4)))))
            ;;create the state space
            (state-space (make-instance 'state-space-w-conflicts :variable-descriptions var-descriptions))
            (universal (get-universal-clause state-space))
            (clause-a1 (get-clause-from-descriptions state-space '((= a 1))))
            (clause-b1 (get-clause-from-descriptions state-space '((= b 1))))
            (clause-b2 (get-clause-from-descriptions state-space '((= b 2))))
            (clause-a2b1 (get-clause-from-descriptions state-space '((= a 2) (= b 1))))
            (clause-a3b1 (get-clause-from-descriptions state-space '((= a 3) (= b 1))))
            (clause-b1c1 (get-clause-from-descriptions state-space '((= b 1) (= c 1))))
            (clause-a2b1c1 (get-clause-from-descriptions state-space '((= a 2) (= b 1) (= c 1))))
            (clause-a3b1c1 (get-clause-from-descriptions state-space '((= a 3) (= b 1) (= c 1)))))

      ;;add conflicts
      (add-conflict! state-space clause-a1)

      (is (commit-to-clause! clause-b1))

      ;;test the conflicts
      (is (alexandria:set-equal (list clause-b2 clause-a1) (state-space::state-space-conflicts state-space))
          :test #'eql)

      ;;test the kernels
      (is (alexandria:set-equal (list clause-a2b1 clause-a3b1) (state-space-kernels state-space) :test #'eql))
	
      ;;Now try another restriction
      (is (commit-to-clause! clause-b1c1))

      (is (not (commit-to-clause! clause-b2)))

      ;;Test a valid clause
      (is (clause-valid? clause-a2b1c1))

      ;;test the kernels
      (is (alexandria:set-equal  (list clause-a2b1c1 clause-a3b1c1) (state-space-kernels state-space) :test #'eql))


      (is (not (clause-avoids-all-conflicts? universal)))
      (is (not (clause-avoids-all-conflicts?  clause-b1c1)))

      
      (is (= 2 (length (get-all-consistent-clauses state-space))))))
