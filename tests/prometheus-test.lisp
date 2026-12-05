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
