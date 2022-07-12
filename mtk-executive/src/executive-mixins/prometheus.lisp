(in-package #:mtk-executive)

(defclass prometheus-mixin ()
  ((registry
    :reader registry-of
    :initform (prom:make-registry)
    :documentation "Prometheus Registry for collecting metrics")
   (metrics
    :reader metrics-of
    :initform (make-hash-table :test 'equal)
    :documentation "Hashmap of metrics this executive cares about"))
  (:documentation
   "Provides Prometheus integrations to an EXECUTIVE. Allows a user to add unique metrics for their executive"))

(defmethod initialize-counter ((exec prometheus-mixin) &key name help (labels nil))
  "Create a Prometheus counter. Must include NAME and HELP keywords. You can
optionally add a list of additional string labels with LABELS. 'executive' will
be automatically appended to the list of labels"
  (with-slots (registry metrics) exec
    (let ((mylabels (list* "executive" labels)))
      (setf (gethash name metrics)
            (prom:make-counter :name name
                               :registry registry
                               :help help
                               :labels mylabels)))))

(defmethod initialize-histogram ((exec prometheus-mixin) &key name help labels buckets)
  "Create a Prometheus histogram. Must include NAME, HELP, LABELS, and BUCKETS
  keyword arguments. 'executive' will be automatically appended to the list of labels"
  (with-slots (registry metrics) exec
    (let ((mylabels (list* "executive" labels)))
      (setf (gethash name metrics)
            (prom:make-histogram :name name
                                 :registry registry
                                 :help help
                                 :buckets buckets
                                 :labels mylabels)))))

(defclass simple-prometheus-mixin (prometheus-mixin)
  ()
  (:documentation "Prometheus integration with automatically added HTTP request and SBCL metrics"))

(defmethod initialize-instance :after ((exec simple-prometheus-mixin) &key)
  (with-slots (registry) exec
    (initialize-counter exec :name "requests_total"
                             :help "Counts number of requests"
                             :labels '("method" "path"))
    (initialize-histogram exec :name "requests_duration"
                               :help "Binned durations of HTTP requests"
                               :labels '("method" "path")
                               :buckets '(10 25 50 75 100 250 500 750 1000 1500 2000 3000))
    #+sbcl
    (prom.sbcl:make-memory-collector :registry registry)
    #+sbcl
    (prom.sbcl:make-threads-collector :registry registry)
    (prom.process:make-process-collector :registry registry)))

(defmethod counter.inc ((exec prometheus-mixin) &key name (labels nil))
  "Increment a Prometheus counter that has already been initialized"
  (with-accessors ((metrics metrics-of) (registry registry-of) (exec-name executive-name)) exec
    (multiple-value-bind (counter counter-p) (gethash name metrics)
      (if counter-p
        (let ((req-labels (list* exec-name labels)))
          (prom:counter.inc counter :labels req-labels))
        (warn "No such metric: '~A'. Create it first with (initialize-counter)" name)))))

(defmethod call-with-histogram.time ((exec prometheus-mixin) thunk &key name labels)
  "Collect a timing metric for a Prometheus histogram that has already been initialized"
  (with-accessors ((metrics metrics-of) (registry registry-of) (exec-name executive-name)) exec
    (let ((histogram (gethash name metrics))
          (req-labels (list* exec-name labels)))
      (if histogram
          (prom:histogram.time (prom:get-metric histogram req-labels)
            (funcall thunk))
          (progn
            ;; don't let the fact that we don't have a histogram setup get in the way of
            ;; responding to the caller
            (warn "No such metric: '~A'. Create it first with (mtk-executive:initialize-histogram)" name)
            (funcall thunk))))))

(defmacro with-histogram.time (exec (&rest args) &body body)
  "Time the execution of a form and record it to a Prometheus histogram that has
already been initialized"
  (declare (ignore name labels))
  `(call-with-histogram.time ,exec (lambda () ,@body) ,@args))

(defmethod generate-http-metrics ((exec prometheus-mixin))
  "HTTP response with Prometheus metrics"
  (with-slots (registry) exec
    (prom.text:marshal registry)))

(defgeneric has-prometheus-integration-p (executive)
  (:documentation "Returns T iff EXECUTIVE responds to the executive Prometheus API.")
  (:method ((executive prometheus-mixin))
    t)
  (:method (executive)
    nil))

