(in-package #:telemetry-protocol/tests)

;;; #5: Prometheus text 0.0.4 / OpenMetrics exposition.
;;; Gold files: tests/gold/prometheus/generate.py (prometheus_client).

(defun %gold (name)
  (uiop:read-file-string
   (asdf:system-relative-pathname "telemetry-protocol"
                                  (concatenate 'string "tests/gold/prometheus/" name))))

(defun %prom-scenario ()
  "Same instruments and points as generate.py."
  (let* ((b (make-aggregating-telemetry-backend))
         (req (get-instrument b "http.requests" :counter
                              :description "Requests served."))
         (q (get-instrument b "queue_depth" :gauge
                            :description (format nil "Items waiting.~%Backslash \\ here.")))
         (dur (get-instrument b "request.duration" :histogram
                              :unit "s" :description "Request latency."
                              :boundaries '(0.1d0 0.5d0 1 2.5d0)))
         (act (get-instrument b "active_sessions" :up-down-counter
                              :description "Open sessions."))
         (pay (get-instrument b "payload" :counter
                              :unit "By" :description "Payload size.")))
    (record req 3 :attributes '(:method "get" "code" 200))
    (record req 1 :attributes '(:method "post" "code" 500))
    (record req 2 :attributes '(:method "get" "code" 200))
    (record q 7 :attributes (list "queue" (format nil "a\"b\\c~%d")))
    (record q 12345678 :attributes '("queue" "plain"))
    (dolist (v '(0.0625d0 0.25d0 0.25d0 2 7))
      (record dur v :attributes '("route" "/")))
    (record act 3)
    (record act -1)
    (record pay 1024)
    b))

(deftest prometheus-text-matches-gold
  (ok (string= (%gold "text-0.0.4.txt")
               (render-prometheus (%prom-scenario)))))

(deftest openmetrics-matches-gold
  (ok (string= (%gold "openmetrics.txt")
               (render-prometheus (%prom-scenario) :format :openmetrics))))

(deftest render-to-stream
  (let ((b (%prom-scenario)))
    (ok (string= (render-prometheus b)
                 (with-output-to-string (s)
                   (ok (null (render-prometheus b :stream s))))))))

(deftest render-unknown-format
  (let ((b (make-aggregating-telemetry-backend)))
    (record (get-instrument b "hits" :counter) 1)
    (ok (stringp (render-prometheus b)))
    (ok (signals (render-prometheus b :format :json) 'telemetry-error))))

(deftest content-types
  (ok (equal "text/plain; version=0.0.4; charset=utf-8"
             (prometheus-content-type :prometheus)))
  (ok (equal "application/openmetrics-text; version=1.0.0; charset=utf-8"
             (prometheus-content-type :openmetrics))))

(deftest-parametrize prometheus-names
    ((name unit kind expected)
     ("http.requests" nil :counter "http_requests")
     ("jobs_total" nil :counter "jobs")
     ("gen_ai.client-latency" "s" :histogram "gen_ai_client_latency_seconds")
     ("rtt_seconds" "s" :gauge "rtt_seconds")
     ("payload" "By" :counter "payload_bytes")
     ("wait" "ms" :histogram "wait_milliseconds")
     ("cpu.usage" "1" :gauge "cpu_usage_ratio")
     ("gen_ai.client.token.usage" "{token}" :histogram "gen_ai_client_token_usage")
     ("queue_depth" "items" :gauge "queue_depth_items"))
  (ok (equal expected (prometheus-name name :unit unit :kind kind))))

(deftest histogram-default-boundaries
  (let* ((b (make-aggregating-telemetry-backend))
         (h (get-instrument b "latency" :histogram :description "L.")))
    (record h 3)
    (let ((out (render-prometheus b)))
      (ok (search "latency_bucket{le=\"0.0\"} 0.0" out))
      (ok (search "latency_bucket{le=\"5.0\"} 1.0" out))
      (ok (search "latency_bucket{le=\"10000.0\"} 1.0" out))
      (ok (search "latency_bucket{le=\"+Inf\"} 1.0" out))
      (ok (search "latency_sum 3.0" out)))))

(deftest no-description-no-help
  (let* ((b (make-aggregating-telemetry-backend)))
    (record (get-instrument b "hits" :counter) 1)
    (let ((out (render-prometheus b)))
      (ok (null (search "# HELP" out)))
      (ok (search (format nil "# TYPE hits_total counter~%hits_total 1.0~%") out)))))

(deftest negative-counter-signals
  (let* ((b (make-aggregating-telemetry-backend))
         (c (get-instrument b "hits" :counter :description "H.")))
    (ok (signals (record c -1) 'invalid-metric-value))
    (ok (signals (record c "x") 'invalid-metric-value))))

(deftest negative-counter-restarts
  (let* ((b (make-aggregating-telemetry-backend))
         (c (get-instrument b "hits" :counter :description "H.")))
    (handler-bind ((invalid-metric-value
                     (lambda (e)
                       (declare (ignore e))
                       (invoke-restart 'continue))))
      (record c -5))
    (handler-bind ((invalid-metric-value
                     (lambda (e)
                       (declare (ignore e))
                       (invoke-restart 'use-value 4))))
      (record c -1))
    (record c 1)
    (ok (search (format nil "~%hits_total 5.0~%") (render-prometheus b)))))

(defun %family (families name)
  (find name families :key #'metric-family-name :test #'string=))

(deftest families-from-backend
  (let* ((fams (collect-metrics (%prom-scenario))))
    (ok (equal '("http_requests" "queue_depth" "request_duration_seconds"
                 "active_sessions" "payload_bytes")
               (mapcar #'metric-family-name fams)))
    (ok (equal '(:counter :gauge :histogram :gauge :counter)
               (mapcar #'metric-family-type fams)))
    (ok (equal "seconds" (metric-family-unit (%family fams "request_duration_seconds"))))
    (ok (equal "Requests served." (metric-family-help (%family fams "http_requests"))))))

(defclass static-collector ()
  ((families :initarg :families :reader static-families)))

(defmethod collect-metrics ((c static-collector))
  (static-families c))

(defun %static-collector ()
  (make-instance 'static-collector
                 :families (list (make-metric-family
                                  :name "custom" :type :counter :help "C."
                                  :samples (list (make-metric-sample
                                                  :name "custom_total"
                                                  :labels '(("b" . "2") ("a" . "1"))
                                                  :value 3))))))

(deftest render-family-list
  (ok (equal (format nil "# HELP custom_total C.~%# TYPE custom_total counter~%~
                          custom_total{a=\"1\",b=\"2\"} 3.0~%")
             (render-prometheus (collect-metrics (%static-collector))))))

(deftest collectors-follow-instruments
  (let* ((b (make-aggregating-telemetry-backend))
         (col (%static-collector)))
    (record (get-instrument b "hits" :counter :description "H.") 1)
    (ok (eq col (register-collector b col)))
    (ok (equal (list col) (backend-collectors b)))
    (let ((out (render-prometheus b)))
      (ok (< (search "hits_total" out) (search "custom_total" out))))
    (ok (eq col (unregister-collector b col)))
    (ok (null (backend-collectors b)))
    (ok (null (search "custom_total" (render-prometheus b))))))

(deftest use-aggregating-installs-backend
  (let ((*telemetry-backend* *telemetry-backend*)
        (*tracer-provider* *tracer-provider*))
    (let ((b (use-aggregating-telemetry)))
      (ok (typep b 'aggregating-telemetry-backend))
      (ok (eq b *telemetry-backend*))
      (record-metric b "jobs" 2)
      (ok (search (format nil "~%jobs_total 2.0~%") (render-prometheus b))))))

;;; #15: RECORD from many threads at once loses no update.

(defun %sample-value (families family-name sample-name labels)
  (let ((s (find-if (lambda (s)
                      (and (string= sample-name (metric-sample-name s))
                           (equal labels (metric-sample-labels s))))
                    (metric-family-samples (%family families family-name)))))
    (and s (metric-sample-value s))))

(deftest aggregating-backend-concurrent-records
  (let* ((b (make-aggregating-telemetry-backend))
         (hits (get-instrument b "hits" :counter))
         (lat (get-instrument b "lat" :histogram :boundaries '(1 10)))
         (nthreads 8)
         (per-thread 2000)
         (gate (stack-concurrency:make-semaphore))
         (threads
           (loop for i below nthreads
                 collect (let ((shard (format nil "~d" (mod i 2))))
                           (stack-concurrency:make-thread
                            (lambda ()
                              (stack-concurrency:wait-on-semaphore gate)
                              (loop repeat per-thread
                                    do (record hits 1 :attributes (list "shard" shard))
                                       (record lat 5)))
                            :name "telemetry recorder")))))
    (stack-concurrency:signal-semaphore gate :count nthreads)
    (dolist (th threads) (stack-concurrency:join-thread th :timeout 60))
    (let ((fams (collect-metrics b))
          (half (* per-thread (/ nthreads 2))))
      (ok (eql half (%sample-value fams "hits" "hits_total" '(("shard" . "0")))))
      (ok (eql half (%sample-value fams "hits" "hits_total" '(("shard" . "1")))))
      (ok (eql (* nthreads per-thread)
               (%sample-value fams "lat" "lat_count" nil))))))

;;; #16: GET-INSTRUMENT from many threads at once returns one instrument.

(deftest get-instrument-concurrent-create
  (let* ((b (make-aggregating-telemetry-backend))
         (nthreads 8)
         (per-thread 2000)
         (gate (stack-concurrency:make-semaphore))
         (threads
           (loop repeat nthreads
                 collect (stack-concurrency:make-thread
                          (lambda ()
                            (stack-concurrency:wait-on-semaphore gate)
                            (let ((inst (get-instrument b "hits" :counter)))
                              (loop repeat per-thread
                                    do (record inst 1))
                              inst))
                          :name "telemetry get-instrument"))))
    (stack-concurrency:signal-semaphore gate :count nthreads)
    (let ((insts (loop for th in threads
                       collect (stack-concurrency:join-thread th :timeout 60))))
      (ok (= 1 (length (remove-duplicates insts :test #'eq))))
      (ok (eq (first insts) (get-instrument b "hits" :counter)))
      (ok (eql (* nthreads per-thread)
               (%sample-value (collect-metrics b) "hits" "hits_total" nil))))))

;;; SBCL GC collector: names and types only.

#+sbcl
(deftest sbcl-gc-collector-families
  (let ((fams (collect-metrics (make-sbcl-gc-collector))))
    (loop for (name type) in '(("sbcl_dynamic_space_usage_bytes" :gauge)
                               ("sbcl_dynamic_space_size_bytes" :gauge)
                               ("sbcl_consed_bytes" :counter)
                               ("sbcl_gc_run_time_seconds" :counter)
                               ("sbcl_threads" :gauge))
          do (let ((f (%family fams name)))
               (ok f)
               (ok (eq type (and f (metric-family-type f))))
               (ok (and f (every (lambda (s) (realp (metric-sample-value s)))
                                 (metric-family-samples f))))))
    (let ((b (make-aggregating-telemetry-backend)))
      (register-collector b (make-sbcl-gc-collector))
      (ok (search "# TYPE sbcl_consed_bytes_total counter" (render-prometheus b)))
      (ok (search "# UNIT sbcl_gc_run_time_seconds seconds"
                  (render-prometheus b :format :openmetrics))))))

;;; #10: label values print like Python str() of the same value.
;;; Gold: prometheus_client 0.26.0, Gauge(...).labels(v) → generate_latest.

(defun %label-out (v)
  "Rendered value of label v for attribute value V."
  (let* ((b (make-aggregating-telemetry-backend))
         (out (progn (record (get-instrument b "x" :gauge) 1 :attributes (list "v" v))
                     (render-prometheus b)))
         (start (+ (search "v=\"" out) 3)))
    (subseq out start (position #\" out :start start))))

(deftest-parametrize label-value-numbers
    ((value expected)
     (0.5d0 "0.5")                      ; str(0.5)
     (0.5f0 "0.5")                      ; single prints its own shortest digits
     (0.1f0 "0.1")                      ; str(0.1)
     (-2.5f0 "-2.5")                    ; str(-2.5)
     (1d0 "1.0")                        ; str(1.0)
     (12345678d0 "12345678.0")          ; str(12345678.0): no Go e+07 quirk
     (1d20 "1e+20")                     ; str(1e20)
     (1f20 "1e+20")
     (1d-5 "1e-05")                     ; str(1e-5)
     (0.3333333333333333d0 "0.3333333333333333") ; str(1/3)
     (0d0 "0.0")                        ; str(0.0)
     (-0d0 "-0.0")                      ; str(-0.0)
     (200 "200")                        ; str(200)
     (1/2 "1/2"))                       ; str(Fraction(1, 2))
  (let ((got (%label-out value)))
    (ok (equal expected got) (format nil "~s → ~s" value got))))

#+sbcl
(defun %nan ()
  "A quiet double-float NaN (bits 7FF8000000000000)."
  ;; (- inf inf) gets a wrong derived type (0.0d0) from SBCL's compiler.
  (sb-kernel:make-double-float #x7FF80000 0))

#+sbcl
(deftest label-value-nan-inf
  ;; str(nan) / str(inf) / str(-inf)
  (loop for (value expected) in (list (list (%nan) "nan")
                                      (list sb-ext:double-float-positive-infinity "inf")
                                      (list sb-ext:double-float-negative-infinity "-inf")
                                      (list sb-ext:single-float-positive-infinity "inf"))
        for got = (%label-out value)
        do (ok (equal expected got) (format nil "~s → ~s" expected got))))

;;; #11: NaN observation adds to _sum only (prometheus_client 0.26.0).

#+sbcl
(deftest histogram-nan-observation
  ;; Histogram(buckets=(1, 2)): observe 0.5, nan, 1.5 / nan alone / inf, -inf.
  (let* ((nan (%nan))
         (b (make-aggregating-telemetry-backend))
         (h1 (get-instrument b "nan_obs" :histogram :boundaries '(1 2)))
         (h2 (get-instrument b "nan_only" :histogram :boundaries '(1 2)))
         (h3 (get-instrument b "inf_obs" :histogram :boundaries '(1 2))))
    (dolist (v (list 0.5d0 nan 1.5d0)) (record h1 v))
    (record h2 nan)
    (record h3 sb-ext:double-float-positive-infinity)
    (record h3 sb-ext:double-float-negative-infinity)
    (ok (equal (format nil "# TYPE nan_obs histogram
nan_obs_bucket{le=\"1.0\"} 1.0
nan_obs_bucket{le=\"2.0\"} 2.0
nan_obs_bucket{le=\"+Inf\"} 2.0
nan_obs_count 2.0
nan_obs_sum NaN
# TYPE nan_only histogram
nan_only_bucket{le=\"1.0\"} 0.0
nan_only_bucket{le=\"2.0\"} 0.0
nan_only_bucket{le=\"+Inf\"} 0.0
nan_only_count 0.0
nan_only_sum NaN
# TYPE inf_obs histogram
inf_obs_bucket{le=\"1.0\"} 1.0
inf_obs_bucket{le=\"2.0\"} 1.0
inf_obs_bucket{le=\"+Inf\"} 2.0
inf_obs_count 2.0
inf_obs_sum NaN
")
               (render-prometheus b)))))

;;; #21: series cap with an overflow series; valid label names.

(defun %series-count (backend)
  (loop for f in (collect-metrics backend)
        sum (length (metric-family-samples f))))

(deftest series-limit-default
  (ok (= 2000 (backend-series-limit (make-aggregating-telemetry-backend)))))

(deftest series-limit-overflow
  (let* ((b (make-aggregating-telemetry-backend :series-limit 100))
         (c (get-instrument b "hits" :counter)))
    (dotimes (i 10000)
      (record c 1 :attributes (list "path" (format nil "/~d" i))))
    (let* ((samples (metric-family-samples (first (collect-metrics b))))
           (over (find '(("otel_metric_overflow" . "true")) samples
                       :key #'metric-sample-labels :test #'equal)))
      (ok (= 101 (length samples)))
      (ok over)
      (ok (= 9900 (metric-sample-value over))))
    ;; Known series still take points after the cap.
    (record c 5 :attributes (list "path" "/0"))
    (ok (= 6 (metric-sample-value
              (find '(("path" . "/0"))
                    (metric-family-samples (first (collect-metrics b)))
                    :key #'metric-sample-labels :test #'equal))))
    (ok (= 101 (%series-count b)))))

(deftest histogram-le-and-empty-label-names
  (let* ((b (make-aggregating-telemetry-backend))
         (h (get-instrument b "h" :histogram :boundaries '(1))))
    (record h 0.5 :attributes (list "le" "x" "" "e" nil "n" "k" "v"))
    (ok (equal (format nil "# TYPE h histogram~%~
                            h_bucket{exported_le=\"x\",k=\"v\",le=\"1.0\"} 1.0~%~
                            h_bucket{exported_le=\"x\",k=\"v\",le=\"+Inf\"} 1.0~%~
                            h_count{exported_le=\"x\",k=\"v\"} 1.0~%~
                            h_sum{exported_le=\"x\",k=\"v\"} 0.5~%")
               (render-prometheus b)))))
