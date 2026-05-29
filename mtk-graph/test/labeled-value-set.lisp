(in-package #:mtk-graph/test)

(def-suite :mtk-graph/labeled-value-set :in :mtk-graph)
(in-suite :mtk-graph/labeled-value-set)

(test test/make-lvs-less-strict
   (let* ((var-descriptions
		  '((a :domain ((1) (2) (3)))
			(b :domain ((1) (2)))
			(c :domain ((1) (2) (3) (4)))))
		 ;;create the state space
		 (state-space (make-instance 'mtk-graph::state-space :variable-descriptions var-descriptions))
		 (lvs (make-instance 'strict-labeled-value-set 
							 :strict-order #'< 
							 :state-space state-space
							 :value-equalp #'eql))

		 (lvs-from-description (make-labeled-value-set-from-description
								state-space 'strict-labeled-value-set
								#'<  #'eql '((2 ()) (3 ((= a 1))) (1 ((= a 2)))
											 (0 ((= a 2))) (3 ((= a 2))) 
											 (4 ((= a 2) (= b 1)))  
											 (-1 ((= a 2) (= b 2)))  ))))


	;;Add some clauses and make sure the right ones stick
	;;first one, keep
	(add-pair-to-lvs-by-description! lvs '(2 ()))
	(add-pair-to-lvs-by-description! lvs '(2 ()))
	(add-pair-to-lvs-by-description! lvs '(3 ((= a 1))))
	;;(format t "~a~%" lvs)
	(is (= 1 (lvs-length lvs)))

	;;1 <= 2, keep
	(add-pair-to-lvs-by-description! lvs '(1 ((= a 2))))
	;;(format t "~a~%" lvs)
	(is (= 2 (lvs-length lvs)))

	;;keep and replace the old one
	(add-pair-to-lvs-by-description! lvs '(0 ((= a 2))))
	;;(format t "~a ~a ~a ~%" lvs (lvs-length lvs) (query-lvs lvs (get-clause-from-descriptions state-space '((= a 2)))))
	(is (= 2 (lvs-length lvs)))
	(is (= 0 (first (query-lvs lvs (get-clause-from-descriptions state-space '((= a 2)))))))

	;;do not keep
	(mtk-graph::add-pair-to-lvs-by-description! lvs '(3 ((= a 2))))
	;;(format t "~a~%" lvs)
	(is (= 2 (lvs-length lvs)))

	;;do not keep
	(add-pair-to-lvs-by-description! lvs '(4 ((= a 2) (= b 1))))
	;;(format t "~a~%" lvs)
	(is (= 2 (lvs-length lvs)))

	;;should keep
	(add-pair-to-lvs-by-description! lvs '(-1 ((= a 2) (= b 2))))
	;;  (format t "~a~%" lvs)
	(is (= 3 (lvs-length lvs)))

	(is (= -1 (first (query-lvs-by-description lvs '((= a 2) (= b 2))))))

	(is (= -1 (first (query-lvs-by-description lvs-from-description '((= a 2) (= b 2))))))
	(is (= 3 (lvs-length lvs-from-description)))))


(test test/lvs-binary-ops
  (let* ((var-descriptions
		  '((a :domain ((1) (2) (3)))
			(b :domain ((1) (2)))
			(c :domain ((1) (2) (3) (4)))))
		 ;;create the state space
		 (state-space (make-instance 'mtk-graph::state-space :variable-descriptions var-descriptions))
		 (lvs1 (make-instance 'strict-labeled-value-set :strict-order #'< 
							  :state-space state-space
							  :value-equalp #'eql))
		 (lvs2 (make-instance 'strict-labeled-value-set :strict-order #'< 
							  :state-space state-space
							  :value-equalp #'eql)))


	;;Add some clauses
	(add-pair-to-lvs-by-description! lvs1 '(7 ()))
	(add-pair-to-lvs-by-description! lvs1 '(5 ((= a 1))))
	(add-pair-to-lvs-by-description! lvs1 '(4 ((= b 1))))

	(add-pair-to-lvs-by-description! lvs2 '(5 ()))
	(add-pair-to-lvs-by-description! lvs2 '(2 ((= b 2))))
	(add-pair-to-lvs-by-description! lvs2 '(1 ((= c 2))))

	(let ((lvs-sum (lvs-binary-function lvs1 lvs2 #'+))
		  (lvs-min (lvs-binary-function lvs1 lvs2 #'min)))


	  (is (= 5 (first (query-lvs lvs-sum (get-clause-from-descriptions state-space '((= b 1) (= c 2)))))))
	  (is (= 8 (first (query-lvs lvs-sum (get-clause-from-descriptions state-space '((= b 2) (= c 2)))))))
	  (is (= 12 (first (query-lvs lvs-sum (get-clause-from-descriptions state-space '())))))

	  (is (=  5 (first (query-lvs lvs-min (get-clause-from-descriptions state-space '())))))
	  (is (= 2 (first (query-lvs lvs-min (get-clause-from-descriptions state-space '((= b 2) (= c 1)))))))
	  (is (= 1 (first (query-lvs lvs-min (get-clause-from-descriptions state-space '((= b 2) (= c 2))))))))))




(test test/lvs-merge
  (let* ((var-descriptions '((x :domain ((1) (2)))
							 (y :domain ((1) (2)))))

		 (state-space (make-instance 'mtk-graph::state-space :variable-descriptions var-descriptions))
		
		 (lvs1 (make-instance 'weak-labeled-value-set 
							 :strict-order #'(lambda (x y) (< x y))
							 :state-space state-space
							 :value-equalp #'equalp))

		 (lvs2 (make-instance 'weak-labeled-value-set 
							 :strict-order #'(lambda (x y) (< x y))
							 :state-space state-space
							 :value-equalp #'equalp)))

	;;Add some clauses and make sure the right ones stick
	;;first one, keep
	;;(add-pair-to-lvs-by-description! lvs '(10 ()))
	(add-pair-to-lvs-by-description! lvs1 '(3 ((= x 1) (= y 1))))
	(add-pair-to-lvs-by-description! lvs1 '(4 ((= x 2) (= y 2))))
	(add-pair-to-lvs-by-description! lvs1 '(1000 ()))

	(add-pair-to-lvs-by-description! lvs2 '(5 ((= x 1) (= y 2))))
	(add-pair-to-lvs-by-description! lvs2 '(2 ((= x 2) (= y 1))))


	(mtk-graph::merge-lvs-in-place-with-completions! lvs1 lvs2)


	lvs1))
