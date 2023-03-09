;;;; Copyright (c) 2014 Massachusetts Institute of Technology

;;;; This software may not be redistributed, and can only be retained and used
;;;; with the explicit written consent of the author, subject to the following
;;;; conditions:

;;;; The above copyright notice and this permission notice shall be included in
;;;; all copies or substantial portions of the Software.

;;;; This software may only be used for non-commercial, non-profit, research
;;;; activities.

;;;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESSED
;;;; OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
;;;; FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
;;;; THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
;;;; LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
;;;; FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
;;;; DEALINGS IN THE SOFTWARE.

(in-package :TPN)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; TPN --> STN converter
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


;; Given a TPN object, and a set of choices,
;; output a STN object which encodes the temporal information
;; of all active epidoes and constraints in the TPN.

(defun test-1 ()

  "test if the make-stn-from-tpn function works"
  (let ((i 1))
    (let* ((tpn (parse-network-from-xml-file (asdf:system-relative-pathname :tpn (format nil "tests/jsp-~A.tpn" i))))
           ;; (choice (acons "dv1" "c0" nil))
           (choice (acons "ID-2f091b99-5b82-4d90-a54b-e93e1d87f8d9" "4-661035147" nil))
           (stn nil))

      (setf stn (make-stn-from-tpn tpn choice :ignore-guard? t))
      (write-network-to-xml-file stn (asdf:system-relative-pathname :tpn (format nil "tests/jsp-~A.stn" i)) :if-exists :SUPERSEDE)
      ))

  )

(defun make-stn-from-tpn (tpn choice &key
                                       (ignore-guard? nil))

  "Apply the choices and generate an stn (no choice, all temporal constraints
are unconditional) from the tpn. This STN will only encode the temporal information
 in the tpn (no dispatch), and only active episodes and constraints, according to the
choice, will be included. So the resulting STN may have disconnected components.

Assuming that the choice is a list of pairs, each represent the variable and value names of
an assignment, such as (GoHome? Yes)."


  ;; Collect required features
  (let ((stn-features tn::*stn-features*))
    (do-constraints (constraint tpn)
      (when (or (typep constraint 'simple-guarded-contingent-temporal-constraint)
                (typep constraint 'simple-guarded-contingent-episode))
        (pushnew :simple-contingent-temporal-constraints stn-features)))
    (let ((stn (make-instance 'tn:temporal-network
                              :time-domain (time-domain tpn)
                              :name (name tpn)
                              :features stn-features)))


      ;; iterate through all constraints in the tpn
      ;; check if they are activated by this choice
      ;; and re-cncode it as a new constraint object
      ;; and add to the new stn
      (do-constraints (constraint tpn)

        ;; Is this constraint activated?
        (when (or ignore-guard? (constraint-activated? constraint choice))

          ;; Ok, we need to add it to the new stn
          (let* ((member-id (id constraint))
                 (from-event (from-event constraint))
                 (to-event (to-event constraint))
                 (from-event-id (id from-event))
                 (to-event-id (id to-event))
                 (constraint-name (name constraint))
                 (lb (lower-bound constraint))
                 (ub (upper-bound constraint)))

            (if (or (typep constraint 'simple-guarded-contingent-temporal-constraint)
                    (typep constraint 'simple-guarded-contingent-episode))
                (progn
                  (make-instance 'tn:simple-contingent-temporal-constraint
                                 :from-event from-event-id
                                 :to-event to-event-id
                                 :id member-id
                                 :name constraint-name
                                 :network stn
                                 :upper-bound ub
                                 :lower-bound lb))
                (progn
                  (make-instance 'tn:simple-temporal-constraint
                                 :from-event from-event-id
                                 :to-event to-event-id
                                 :id member-id
                                 :name constraint-name
                                 :network stn
                                 :upper-bound ub
                                 :lower-bound lb))))))
      stn)))

(defun constraint-activated? (constraint choice)

  "Check if the guards of this constraint can be satisfied
by assignments appeared in the choice. Assuming that the choice is
a list of pairs, each represent the variable id and value names of
an assignment, such as (GoHome Yes) and (GoHome No)."

  (let ((guards (guard constraint)))

    (flet ((guard-satisfied? (guard)
             (let ((variable-id (symbol-name (id (decision-variable-assignment-variable guard))))
                   (value (decision-variable-assignment-value guard)))
               (let ((result (equal (cdr (assoc variable-id choice :test #'equal))
                                    value)))
                 result))))

      (cond ((typep guards 'boolean-constant)
             ;; the guard is always true
             t)

            ((typep guards 'decision-variable-assignment)
             ;; the guard is one single assignment
             (guard-satisfied? guards))

            ((typep guards 'boolean-conjunction)
             (every #'guard-satisfied? (boolean-conjunction-conjuncts guards)))))))

