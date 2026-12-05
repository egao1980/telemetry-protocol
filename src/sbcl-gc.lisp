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
  (%not-implemented "collect-metrics on sbcl-gc-collector"))
