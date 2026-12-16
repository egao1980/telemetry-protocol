(in-package #:telemetry-protocol)

;;; Optional SBCL GC / heap collector (#5). Opt in with REGISTER-COLLECTOR.
;;; Families: sbcl_dynamic_space_usage_bytes (gauge),
;;; sbcl_dynamic_space_size_bytes (gauge), sbcl_consed_bytes (counter),
;;; sbcl_gc_run_time_seconds (counter), sbcl_threads (gauge).

(defclass sbcl-gc-collector ()
  ()
  (:documentation "Collector for SBCL heap and GC statistics."))

(defun make-sbcl-gc-collector ()
  "A fresh SBCL-GC-COLLECTOR."
  (make-instance 'sbcl-gc-collector))

(defmethod collect-metrics ((collector sbcl-gc-collector))
  (flet ((family (name type unit help value)
           (make-metric-family
            :name name :type type :unit unit :help help
            :samples (list (make-metric-sample
                            :name (if (eq type :counter)
                                      (concatenate 'string name "_total")
                                      name)
                            :value value)))))
    (list (family "sbcl_dynamic_space_usage_bytes" :gauge "bytes"
                  "Dynamic space in use." (sb-kernel:dynamic-usage))
          (family "sbcl_dynamic_space_size_bytes" :gauge "bytes"
                  "Dynamic space size." (sb-ext:dynamic-space-size))
          (family "sbcl_consed_bytes" :counter "bytes"
                  "Bytes allocated since start." (sb-ext:get-bytes-consed))
          (family "sbcl_gc_run_time_seconds" :counter "seconds"
                  "Time spent in GC."
                  (/ (float sb-ext:*gc-run-time* 1d0)
                     internal-time-units-per-second))
          (family "sbcl_threads" :gauge nil
                  "Live Lisp threads." (length (stack-concurrency:all-threads))))))
