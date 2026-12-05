(in-package #:telemetry-protocol)

;;; Prometheus text 0.0.4 / OpenMetrics 1.0.0 exposition (#5).
;;; Formatting only. Serving over HTTP is the app's handler.
;;; Brief: cl-stack docs/capabilities/telemetry.md "Prometheus exposition".

(defun %not-implemented (what)
  (error 'telemetry-error :message (format nil "not implemented: ~a" what)))

(define-condition invalid-metric-value (telemetry-error)
  ((instrument :initarg :instrument :reader invalid-metric-value-instrument
               :initform nil)
   (value :initarg :value :reader invalid-metric-value-value :initform nil))
  (:report (lambda (c s)
             (format s "invalid value ~s for instrument ~a"
                     (invalid-metric-value-value c)
                     (let ((i (invalid-metric-value-instrument c)))
                       (if (telemetry-instrument-p i)
                           (telemetry-instrument-name i)
                           i)))))
  (:documentation "Negative or non-real counter increment, non-real gauge or
histogram value. Restarts at the signal site: USE-VALUE (record another
value), CONTINUE (drop the point)."))

;;; Families and samples: what collectors return and the renderer prints.

(defclass metric-sample ()
  ((name :initarg :name :accessor metric-sample-name
         :documentation "Full sample name, e.g. \"x_total\", \"x_bucket\".")
   (labels :initarg :labels :accessor metric-sample-labels :initform nil
           :documentation "Alist of (label-name . value) strings.")
   (value :initarg :value :accessor metric-sample-value)))

(defun make-metric-sample (&key name labels value)
  "One exposition line: NAME{LABELS} VALUE."
  (make-instance 'metric-sample :name name :labels labels :value value))

(defclass metric-family ()
  ((name :initarg :name :accessor metric-family-name
         :documentation "Family name without _total, with unit suffix.")
   (type :initarg :type :accessor metric-family-type
         :documentation ":counter :gauge or :histogram.")
   (help :initarg :help :accessor metric-family-help :initform nil)
   (unit :initarg :unit :accessor metric-family-unit :initform nil
         :documentation "Prometheus unit word (\"seconds\"), or NIL.")
   (samples :initarg :samples :accessor metric-family-samples :initform nil)))

(defun make-metric-family (&key name type help unit samples)
  "A metric family as collected for exposition."
  (make-instance 'metric-family :name name :type type :help help :unit unit
                                :samples samples))

;;; Collectors.

(defgeneric collect-metrics (collector)
  (:documentation "Return the current METRIC-FAMILY list of COLLECTOR.
An AGGREGATING-TELEMETRY-BACKEND collects its instruments in registration
order (no collectors)."))

(defgeneric register-collector (backend collector)
  (:documentation "Add COLLECTOR to BACKEND's exposition. Returns COLLECTOR."))

(defgeneric unregister-collector (backend collector)
  (:documentation "Remove COLLECTOR from BACKEND's exposition. Returns COLLECTOR."))

(defgeneric backend-collectors (backend)
  (:documentation "Registered collectors, in registration order."))

;;; Aggregating backend: keeps per-series state so it can be scraped.

(defclass aggregating-telemetry-backend (telemetry-backend)
  ()
  (:documentation "Aggregates RECORD calls per instrument and attribute set:
counter sum, up-down-counter sum, gauge last value, histogram buckets +
sum + count. Source for RENDER-PROMETHEUS."))

(defun make-aggregating-telemetry-backend ()
  "A fresh AGGREGATING-TELEMETRY-BACKEND."
  (%not-implemented "make-aggregating-telemetry-backend"))

(defun use-aggregating-telemetry ()
  "Install a fresh AGGREGATING-TELEMETRY-BACKEND as *TELEMETRY-BACKEND*."
  (%not-implemented "use-aggregating-telemetry"))

(defmethod record-instrument ((backend aggregating-telemetry-backend) instrument value
                              &key attributes)
  (declare (ignore instrument value attributes))
  (%not-implemented "record-instrument on aggregating-telemetry-backend"))

(defmethod collect-metrics ((backend aggregating-telemetry-backend))
  (%not-implemented "collect-metrics on aggregating-telemetry-backend"))

(defmethod register-collector ((backend aggregating-telemetry-backend) collector)
  (declare (ignore collector))
  (%not-implemented "register-collector"))

(defmethod unregister-collector ((backend aggregating-telemetry-backend) collector)
  (declare (ignore collector))
  (%not-implemented "unregister-collector"))

(defmethod backend-collectors ((backend aggregating-telemetry-backend))
  (%not-implemented "backend-collectors"))

;;; Rendering.

(defun prometheus-name (name &key unit kind)
  "Exposition family name for instrument NAME: invalid characters → _, a
counter's trailing _total dropped, unit suffix appended unless present.
UNIT is a Prometheus word or UCUM s / ms / By / 1; {…} annotations drop."
  (declare (ignore name unit kind))
  (%not-implemented "prometheus-name"))

(defun prometheus-content-type (format)
  "HTTP Content-Type for FORMAT (:prometheus or :openmetrics)."
  (declare (ignore format))
  (%not-implemented "prometheus-content-type"))

(defgeneric render-prometheus (source &key format stream)
  (:documentation "Write SOURCE as Prometheus exposition text.
SOURCE is an AGGREGATING-TELEMETRY-BACKEND (its instruments, then its
collectors) or a list of METRIC-FAMILY. FORMAT is :prometheus (text 0.0.4,
default) or :openmetrics (1.0.0). STREAM NIL returns a string; otherwise
writes to STREAM and returns NIL. Unknown FORMAT signals TELEMETRY-ERROR.")
  (:method (source &key (format :prometheus) stream)
    (declare (ignore source format stream))
    (%not-implemented "render-prometheus")))
