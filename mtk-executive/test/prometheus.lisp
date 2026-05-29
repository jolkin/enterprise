(in-package #:mtk-executive-test)

(para:define-test prometheus-mixin-simple-exec-test
  ;; make sure prometheus is ready to go for HTTP metrics in simple-executive
  (let ((prom-exec (make-instance 'exec:simple-executive :name "prometheus")))
    (mock:with-dynamic-stubs ((prom:counter.inc nil))
      (para:true (exec:has-prometheus-integration-p prom-exec)
                 "Simple execs should have the Prometheus mixin by default")

      (para:is equal 5 (hash-table-count (exec:metrics-of prom-exec))
               "Simple execs should be initialized with 2 HTTP metrics, 3 planning and context metrics")

      (para:true (gethash "requests_total" (exec:metrics-of prom-exec))
                 "Simple execs should be ready to count requests")

      (para:true (gethash "requests_duration" (exec:metrics-of prom-exec))
                 "Simple execs should be ready to time requests")

      (para:is equal 0 (mock:call-times-for 'prom:counter.inc)
               "counter.inc has not been called yet")
      (exec:counter.inc prom-exec :name "requests_total" :labels (list "GET" "foo"))
      (para:is equal 1 (mock:call-times-for 'prom:counter.inc)
               "counter.inc triggered a Prometheus call to increment the counter")

      (exec:counter.inc prom-exec :name "no_such_counter" :labels (list "GET" "foo"))
      (para:is equal 1 (mock:call-times-for 'prom:counter.inc)
               "no Prometheus call occurs when the counter does not exist"))))

;; omitting tests of prom:histogram.time because mockingbird does not support mocking macros

(para:define-test prometheus-mixin-test
  ;; test adding new metrics
  (exec:define-executive-class test-executive (exec:prometheus-mixin)
    ())
  (let ((prom-exec (make-instance 'test-executive))
        (counter-metric-name "new_counter")
        (histogram-metric-name "new_histogram"))

    (para:is equal 0 (hash-table-count (exec:metrics-of prom-exec))
             "No metrics yet")

    ;; test setting up counter metrics
    (exec:initialize-counter prom-exec :name counter-metric-name
                             :help "count stuff"
                             :labels (list "foo" "bar"))

    (para:true (gethash counter-metric-name (exec:metrics-of prom-exec))
               "The new counter metric exists")

    (para:is equal 1 (hash-table-count (exec:metrics-of prom-exec))
             "The new counter is the only metric")

    ;; test setting up histogram metrics
    (exec:initialize-histogram prom-exec :name histogram-metric-name
                             :help "time stuff"
                             :labels (list "foo" "bar")
                             :buckets '(1 2 3))

    (para:true (gethash histogram-metric-name (exec:metrics-of prom-exec))
               "The new histogram metric exists")))
