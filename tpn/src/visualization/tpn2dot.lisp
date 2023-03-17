(in-package #:tpn)

(defmethod dot-print-tpn ((tpn temporal-plan-network) (outfile string))
  (with-output-to-dot (stream outfile)
    (tpn-to-dot-stream tpn stream)))

(defmethod dot-print-tpn ((tpn temporal-plan-network) (outfile pathname))
  (with-output-to-dot (stream outfile)
    (tpn-to-dot-stream tpn stream)))


(defmethod tpn-to-dot-stream ((tpn temporal-plan-network) &optional (stream *standard-output*) &key (rankdir "LR"))
  (format stream  "digraph G {~%")
    (format stream "  rankdir=~a~%" rankdir)
    (format stream "  node [shape = circle];~%")
    (do-events (event tpn)
      (format stream "  \"~a\" [label = \"~a\", shape = ~a, fixedsize = true, width = 0.75, height = 0.75]~%"
                (id event)
                (name event)
                (if (and (typep (guard event) 'boolean-constant) (eql t (boolean-constant-value (guard event))))
                    "doublecircle"
                    "circle"))
      )
    (do-constraints (constraint tpn)
      (format stream "  \"~a\" -> \"~a\""
              (id (from-event constraint))
              (id (to-event constraint)))
      (format stream "   [label = \"")
      ;; print simple temporal constraint
      (when (typep constraint 'simple-temporal-constraint)
        ;;(format t "[~a,~a]~%" (lower-bound constraint)(upper-bound constraint) )
        (format stream "  [~a,~a]"
                ;; (get-pretty-number (if (null (lower-bound constraint))
                ;;                        0 (lower-bound constraint)))
                ;; (get-pretty-number (if (null (upper-bound constraint))
                ;;                        +inf+ (upper-bound constraint)))
                (get-pretty-number (lower-bound constraint))
                (get-pretty-number (upper-bound constraint))))
      ;; print state-constraint
      (when (typep constraint 'guarded-object)
        (format stream "   guard:~a" (guard constraint))
        )
      (when (typep constraint 'episode)
        (format stream "   sc:~a" (episode-state-constraint constraint)) )
      ;; print dispatch
      (when (typep constraint 'dispatchable-object)
        (format stream "   dispatch:~a" (dispatch constraint)))
      (format stream "  \"")
      (format stream "  ]~%"))
  (format stream "}~%"))


(defun get-pretty-number (val)
  "Helper function to pretty-print infinities"
  (cond ((= val float-features:double-float-positive-infinity) "∞") ;; temporal-networks/serialization/xml:+positive-infinity+
		((= val float-features:double-float-negative-infinity) "-∞") ;; temporal-networks/serialization/xml:+negative-infinity+
		(t (format nil "~a" val))))
