(in-package #:rubato/hierarchical)

(defparameter *max-level-3-rounds* 10)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; MAPPINGS BETWEEN SEARCH VARIABLES AND DISJUNCTIONS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun map-svar-assignment-into-active-disjuncts (svar-assignment-ht nc-maps!)
  (iter
    (for (svar value) in-hashtable svar-assignment-ht)
    (collect
      (let* ((disjunction (bimap/map-backward (srnc-res<=>svar nc-maps!)
                                              svar))
             (disjuncts (expression/arguments disjunction)))
        (nth (1- value) disjuncts)))))

(defun map-disjunction-into-new-search-variable! (disjunction nc-maps!)
  (assert (eql (expression/operator disjunction) :or))
  (let ((new-svar (make-search-variable
                   :lower-bound 1
                   :upper-bound (length (expression/arguments disjunction)))))
    (bimap/add-mapping! (srnc-res<=>svar nc-maps!)
                        :key disjunction :value new-svar)
    new-svar))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; HELPERS FOR NEGATIVE CYCLE MAPPINGS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun copy-cycles-into! (source-nc-maps sink-nc-maps!)
  (with-slots (negcycles nc<=>nc-ra nc-ra<=>nc-res) source-nc-maps
    (iter
      (for nc in (reverse negcycles))
      (for nc-ra = (bimap/map-forward nc<=>nc-ra nc))
      (for nc-ra-res = (bimap/map-forward nc-ra<=>nc-res nc-ra))
      (record-negative-cycle-and-resolution! nc nc-ra nc-ra-res
                                             sink-nc-maps!))))

(defun record-negative-cycles! (unconditional-nc-maps
                                srnc srnc-ra srnc-ra-res
                                nc-maps!)
  (copy-cycles-into! unconditional-nc-maps nc-maps!)
  (when srnc
    (record-negative-cycle-and-resolution! srnc srnc-ra srnc-ra-res
                                           nc-maps!)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; MAIN FUNCTION
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun run-level-3-subroutine (pstn ra-vars rcc stnu! ra-maps)
  (iter
    (with search-vars = `())
    (with svar-assignment-ht = (make-hash-table :test #'eql))
    (with unconditionals = `())
    (with disjunctions = `())
    (with nc-maps! = (make-negative-cycle-mappings))

    (for round from 1)
    ;; (format t "~%      level 3 round ~a" round)

    ;; Query the variable enumerator for the next discrete variable
    ;; assignment. Stop if the search tree is exhausted. The first time,
    ;; though, there are no search variables, so we should continue.
    (for (values next-assignment-p next-assignment-ht)
       first (values t (make-hash-table :test #'eql))
       then (call-variable-enumerator search-vars svar-assignment-ht))
    (unless (and next-assignment-p
                 (< round *max-level-3-rounds*))
      (return-from run-level-3-subroutine
                   (values :infeasible
                           nil nil nil
                           `(,rcc ,@unconditionals ,@disjunctions)
                           nc-maps!)))

    ;; Formulate and send a risk allocation subproblem to Level 2.
    (setf svar-assignment-ht next-assignment-ht)
    (for active-disjuncts = (map-svar-assignment-into-active-disjuncts
                             svar-assignment-ht nc-maps!))
    (for (values status
                 rvar-assignment-ht policy
                 infeasible-constraints
                 srnc srnc-ra srnc-ra-res
                 level-2-nc-maps) =
         (run-level-2-subroutine pstn ra-vars
                                 rcc `(,@unconditionals ,@active-disjuncts)
                                 stnu! ra-maps
                                 :policy-type :dynamic))

    ;; Collect negative cycles from Level 2. They will all be
    ;; unconditional, except possibly an SRNC that has extension
    ;; subpaths, which is returned separately. Save the unconditionals,
    ;; and handle the SRNC below.
    (record-negative-cycles! level-2-nc-maps
                             srnc srnc-ra srnc-ra-res
                             nc-maps!)
    (setf unconditionals (append (negcycles-ra-resolutions level-2-nc-maps)
                                 unconditionals))
    (ecase status

      ;; Return if Level 2 found a valid risk allocation, and no
      ;; disjunctive conflict resolutions need to be handled.
      (:valid
       (return-from run-level-3-subroutine
                    (values :valid
                            rvar-assignment-ht policy
                            `(,@unconditionals ,@active-disjuncts)
                            nil
                            nc-maps!)))

      ;; Ignore Level 2 risk allocation conflicts for now.
      (:infeasible)

      ;; Translate the Level 2 disjunctive risk allocation constraint
      ;; into a Level 3 search variable. Add it to the search tree and
      ;; repeat.
      (:srnc-conflict
       (push srnc-ra-res disjunctions)
       (for new-svar = (map-disjunction-into-new-search-variable!
                        srnc-ra-res nc-maps!))
       (setf search-vars (nconc search-vars `(,new-svar)))))))
