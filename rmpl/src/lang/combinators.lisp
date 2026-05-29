(uiop:define-package #:rmpl/lang/combinators
    (:use #:cl
          #:alexandria
          #:rmpl/doc
          #:rmpl/lang/noop
          #:rmpl/lang/primitives)
  (:shadowing-import-from #:rmpl/lang/symbol-defs
                          #:parallel
                          #:sequence
                         ))

(in-package #:rmpl/lang/combinators)

(defsection @rmpl/lang/combinators (:title "Combinators")
  "This section describes common combinators that decompose into primitive
operators."
  (parallel macro)
  (sequence macro))

(defun slack-at-start-p (slack)
  (member slack '(:start :start-and-end t)))

(defun slack-at-end-p (slack)
  (member slack '(:end :start-and-end t)))

(defun slack-throughout-p (slack)
  (member slack '(:throughout t)))

(defun interleave-noop (body)
  (if (null (rest body))
      body
      (loop
        :for form-sublist :on body
        :collect (first form-sublist)
        :collect '(noop)
        :when (null (rest (rest form-sublist)))
          :collect (second form-sublist)
        :until (null (rest (rest form-sublist))))))


;; * Parallel

(defun maybe-wrap-in-seq (slack form)
  (if slack
      `(sequence (:slack ,(ecase slack
                            ((t :start-and-end)
                             :start-and-end)
                            (:start
                             :start)
                            (:end
                             :end)
                            (:throughout
                             nil)))
         ,form)
      form))

(defmacro parallel ((&key (slack nil)) &body body)
  "Execute all statements in ~BODY~ in parallel.

~:SLACK~ can be one of:

+ ~NIL~ :: Default. Each statement in body must begin and end at the same time.

+ ~:START~ :: Each statement in the body must end at the same time.

+ ~:END~ :: Each statement in the body must start at the same time.

+ ~T~ or ~:START-AND-END~ :: No coordination between statements in the body is enforced."
  (let ((new-body (mapcar (curry #'maybe-wrap-in-seq slack) body)))
    `(simple-parallel
      ,@new-body)))


;; * Sequence

(defun interleave-simple-sequence (body)
  (if (length= 2 body)
      `(simple-sequence ,@body)
      `(simple-sequence ,(first body) ,(interleave-simple-sequence (rest body)))))

;;(defun interleave-small
;;
;;(defmacro small-seq ((&key (slack nil)) &body body)
 ;; (if (length= 1 body)
 ;;     (first body)
 ;;     (interleave-small-seq body slack)))


(defmacro sequence ((&key (slack nil)) &body body)
  "Execute all statements in ~BODY~ in sequence.

~:SLACK~ can be one of:

+ ~NIL~ :: Default. Each statement in body must begin as soon as the previous ends.

+ ~:START~ :: The first statment in body can start at any time.

+ ~:END~ :: The last statement in the body can end any time before the start of
the statement following the sequence.

+ ~:START-AND-END~ :: Combination of ~:START~ and ~:END~.

+ ~:THROUGHOUT~ :: Statements do not need to start as soon as the previous ends.

+ ~T~ :: Combination of ~:START-AND-END~ and ~:THROUGHOUT~."
  (let ((new-body `(,@(when (slack-at-start-p slack)
                        (list '(noop)))
                    ,@(if (slack-throughout-p slack)
                          (interleave-noop body)
                          body)
                    ,@(when (slack-at-end-p slack)
                        (list '(noop))))))
    (if (length= 1 new-body)
        (first new-body)
        (interleave-simple-sequence new-body))))

;;(defmacro choose-between (&body body)
;;  (simple-choice body))
