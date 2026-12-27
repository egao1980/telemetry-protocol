(in-package #:telemetry-protocol)

;;; Prometheus text 0.0.4 / OpenMetrics 1.0.0 exposition (#5).
;;; Formatting only. Serving over HTTP is the app's handler.
;;; Brief: cl-stack docs/capabilities/telemetry.md "Prometheus exposition".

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

;;; Float helpers: NaN / Inf arithmetic must not trap.

(defmacro %with-ieee (&body body)
  "Run BODY with float traps masked (NaN / Inf compare and add like IEEE)."
  #+sbcl `(sb-int:with-float-traps-masked
              (:invalid :overflow :divide-by-zero :inexact)
            ,@body)
  #-sbcl `(progn ,@body))

(defun %nan-p (x)
  (and (floatp x)
       #+sbcl (sb-ext:float-nan-p x)
       #-sbcl (%with-ieee (/= x x))))

(defun %infinite-p (x)
  (and (floatp x)
       #+sbcl (sb-ext:float-infinity-p x)
       #-sbcl (%with-ieee (and (= x x) (> (abs x) most-positive-long-float)))))

(defun %to-double (x)
  "Real X as a double; out-of-range rationals become ±infinity."
  (handler-case (coerce x 'double-float)
    (floating-point-overflow ()
      #+sbcl (if (plusp x)
                 sb-ext:double-float-positive-infinity
                 sb-ext:double-float-negative-infinity)
      #-sbcl (error 'telemetry-error
                    :message (format nil "value out of float range: ~s" x)))))

(defun %out-float (x)
  "Floats keep their format; other reals become doubles."
  (if (floatp x) x (%to-double x)))

;;; Aggregating backend: keeps per-series state so it can be scraped.

(defstruct (%series (:constructor %make-series
                        (labels nbuckets
                         &aux (buckets (make-array nbuckets :initial-element 0)))))
  labels                                ; sorted alist, also the hash key
  (value 0)                             ; counter / up-down sum, gauge last
  (count 0)                             ; histogram
  (sum 0)                               ; histogram
  buckets)                              ; per bucket, not cumulative

(defstruct (%istate (:constructor %make-istate (instrument bounds)))
  instrument
  bounds                                ; sorted simple-vector, histogram only
  (table (make-hash-table :test 'equal))
  (series (make-array 4 :adjustable t :fill-pointer 0)))

(defparameter *default-histogram-boundaries*
  '(0 5 10 25 50 75 100 250 500 750 1000 2500 5000 7500 10000)
  "OTel default explicit bucket boundaries.")

(defparameter *default-series-limit* 2000
  "Series kept per instrument by a new AGGREGATING-TELEMETRY-BACKEND (OTel's
default cardinality limit). Points for further attribute sets go to one
overflow series labelled otel_metric_overflow=\"true\".")

(defclass aggregating-telemetry-backend (telemetry-backend)
  ((states :initform (make-hash-table :test 'eq) :reader %backend-states)
   (order :initform (make-array 8 :adjustable t :fill-pointer 0)
          :reader %backend-order)
   (collectors :initform nil :accessor %backend-collectors)
   (series-limit :initarg :series-limit
                 :initform *default-series-limit*
                 :reader backend-series-limit
                 :documentation "Most series per instrument, the overflow
series not counted. NIL: no limit.")
   (lock :initform (stack-concurrency:make-lock :name "aggregating telemetry")
         :reader %backend-lock))
  (:documentation "Aggregates RECORD calls per instrument and attribute set:
counter sum, up-down-counter sum, gauge last value, histogram buckets +
sum + count. At most SERIES-LIMIT series per instrument plus one overflow
series (#21). Source for RENDER-PROMETHEUS."))

(defmacro %with-backend-lock ((backend) &body body)
  "Serialise state access. Never signal or call user code inside."
  `(stack-concurrency:with-lock ((%backend-lock ,backend)) ,@body))

(defun make-aggregating-telemetry-backend (&key (series-limit *default-series-limit*))
  "A fresh AGGREGATING-TELEMETRY-BACKEND keeping at most SERIES-LIMIT series
per instrument (NIL: no limit)."
  (make-instance 'aggregating-telemetry-backend :series-limit series-limit))

(defmethod records-spans-p ((backend aggregating-telemetry-backend))
  nil)

(defun use-aggregating-telemetry (&key (series-limit *default-series-limit*))
  "Install a fresh AGGREGATING-TELEMETRY-BACKEND as *TELEMETRY-BACKEND*."
  (setf *telemetry-backend* (make-aggregating-telemetry-backend
                             :series-limit series-limit)
        *tracer-provider* nil
        *current-span* nil
        *current-trace-id* nil)
  *telemetry-backend*)

(defun %histogram-bounds (instrument)
  "Sorted distinct finite boundaries; rationals → doubles, floats kept."
  (let ((bs (loop for b in (or (histogram-boundaries instrument)
                               *default-histogram-boundaries*)
                  when (and (realp b) (not (%nan-p b)) (not (%infinite-p b)))
                    collect (%out-float b))))
    (coerce (remove-duplicates (sort bs #'<) :test #'=) 'simple-vector)))

(defun %ensure-istate (backend instrument)
  "State of INSTRUMENT, created (and ordered) on first sight. Caller holds the lock."
  (or (gethash instrument (%backend-states backend))
      (let ((st (%make-istate instrument
                              (if (histogram-p instrument)
                                  (%histogram-bounds instrument)
                                  #()))))
        (vector-push-extend st (%backend-order backend))
        (setf (gethash instrument (%backend-states backend)) st))))

;; The provider's instrument table is unordered: track registration order here.
(defmethod get-instrument :around ((provider aggregating-telemetry-backend) name kind
                                   &key unit description boundaries)
  (declare (ignore name kind unit description boundaries))
  (let ((inst (call-next-method)))
    (when (and (telemetry-instrument-p inst)
               (eq provider (telemetry-instrument-provider inst)))
      (%with-backend-lock (provider)
        (%ensure-istate provider inst)))
    inst))

;;; Labels.

(defun %sanitize (string &key (colon t))
  "Chars outside [a-zA-Z0-9_] (and : when COLON) → _; leading digit → _ prefix."
  (let ((s (map 'string (lambda (c)
                          (if (or (char<= #\a c #\z) (char<= #\A c #\Z)
                                  (char<= #\0 c #\9) (char= c #\_)
                                  (and colon (char= c #\:)))
                              c
                              #\_))
                string)))
    (if (and (plusp (length s)) (digit-char-p (char s 0)))
        (concatenate 'string "_" s)
        s)))

(defun %label-value (v)
  "Label value string for attribute value V, as Python str() prints it
(prometheus_client calls str on label values):
- string: as is
- float, any format: shortest digits of its own format, Python style:
  0.5, 1.0, 1e+20, 1e-05, nan, inf, -inf
- integer: decimal, 200
- ratio: N/D, 1/2 (str of fractions.Fraction)
- other: PRINC."
  (cond ((stringp v) v)
        ((floatp v) (%python-str v))
        (t (let ((*print-base* 10) (*print-radix* nil) (*print-pretty* nil))
             (princ-to-string v)))))

(defun %attribute-labels (attributes &optional reserved)
  "Attribute plist → alist (name . value-string) sorted by name. First key
wins. An empty name is dropped; a name in RESERVED (le for a histogram)
becomes exported_<name>."
  (let ((alist '()))
    (loop for (k v) on attributes by #'cddr
          for raw = (%sanitize (%attribute-key-string k) :colon nil)
          for name = (if (member raw reserved :test #'string=)
                         (concatenate 'string "exported_" raw)
                         raw)
          unless (or (string= name "")
                     (assoc name alist :test #'string=))
            do (push (cons name (%label-value v)) alist))
    (sort alist #'string< :key #'car)))

;;; Recording.

(defun %valid-value-p (instrument value)
  (and (realp value)
       (or (not (counter-p instrument))
           (%with-ieee (not (minusp value))))))

(defun %observe (st series instrument value)
  (%with-ieee
    (etypecase instrument
      ((or counter up-down-counter) (incf (%series-value series) value))
      (gauge (setf (%series-value series) value))
      (histogram
       ;; NaN goes to _sum only: no bucket, no _count (prometheus_client).
       (unless (%nan-p value)
         (let ((i (position-if (lambda (b) (<= value b)) (%istate-bounds st))))
           (when i (incf (svref (%series-buckets series) i))))
         (incf (%series-count series)))
       (incf (%series-sum series) value)))))

(defparameter +overflow-labels+ '(("otel_metric_overflow" . "true"))
  "Labels of the series that takes points past the series limit.")

(defun %find-series (backend st labels)
  "Series of LABELS in ST, made when new: past the backend's series limit
the overflow series. Caller holds the lock."
  (let* ((table (%istate-table st))
         (limit (backend-series-limit backend)))
    (flet ((make (labels)
             (let ((new (%make-series labels (length (%istate-bounds st)))))
               (vector-push-extend new (%istate-series st))
               (setf (gethash labels table) new))))
      (or (gethash labels table)
          (if (and limit
                   (>= (- (hash-table-count table)
                          (if (gethash +overflow-labels+ table) 1 0))
                       limit))
              (or (gethash +overflow-labels+ table) (make +overflow-labels+))
              (make labels))))))

(defmethod record-instrument ((backend aggregating-telemetry-backend) instrument value
                              &key attributes)
  (loop until (%valid-value-p instrument value)
        do (restart-case (error 'invalid-metric-value
                                :instrument instrument :value value)
             (use-value (new)
               :report "Record another value."
               :interactive (lambda ()
                              (format *query-io* "Value: ")
                              (force-output *query-io*)
                              (list (read *query-io*)))
               (setf value new))
             (continue ()
               :report "Drop this point."
               (return-from record-instrument nil))))
  (let ((labels (%attribute-labels attributes
                                   (and (histogram-p instrument) '("le")))))
    (%with-backend-lock (backend)
      (let* ((st (%ensure-istate backend instrument))
             (series (%find-series backend st labels)))
        (%observe st series instrument value))))
  value)

;;; Collectors.

(defmethod register-collector ((backend aggregating-telemetry-backend) collector)
  (%with-backend-lock (backend)
    (unless (member collector (%backend-collectors backend))
      (setf (%backend-collectors backend)
            (append (%backend-collectors backend) (list collector)))))
  collector)

(defmethod unregister-collector ((backend aggregating-telemetry-backend) collector)
  (%with-backend-lock (backend)
    (setf (%backend-collectors backend)
          (remove collector (%backend-collectors backend))))
  collector)

(defmethod backend-collectors ((backend aggregating-telemetry-backend))
  (%with-backend-lock (backend)
    (copy-list (%backend-collectors backend))))

;;; Names.

(defun %suffix-p (suffix string)
  (let ((n (- (length string) (length suffix))))
    (and (>= n 0) (string= suffix string :start2 n))))

(defun %strip-annotations (unit)
  "UNIT without {…} annotations, trimmed."
  (string-trim " "
               (with-output-to-string (o)
                 (loop with depth = 0
                       for c across unit
                       do (case c
                            (#\{ (incf depth))
                            (#\} (setf depth (max 0 (1- depth))))
                            (t (when (zerop depth) (write-char c o))))))))

(defun %prometheus-unit (unit)
  "UCUM s / ms / By / 1 or a Prometheus word → Prometheus word, or NIL."
  (when unit
    (let ((u (%strip-annotations (string unit))))
      (cond ((string= u "") nil)
            ((cdr (assoc u '(("s" . "seconds") ("ms" . "milliseconds")
                             ("By" . "bytes") ("1" . "ratio"))
                         :test #'string=)))
            (t (%sanitize u :colon nil))))))

(defun prometheus-name (name &key unit kind)
  "Exposition family name for instrument NAME: invalid characters → _, a
counter's trailing _total dropped, unit suffix appended unless present.
UNIT is a Prometheus word or UCUM s / ms / By / 1; {…} annotations drop."
  (let* ((n (%sanitize (%instrument-name name)))
         (n (if (and (eq kind :counter) (%suffix-p "_total" n) (> (length n) 6))
                (subseq n 0 (- (length n) 6))
                n))
         (u (%prometheus-unit unit)))
    (if (and u (not (%suffix-p (concatenate 'string "_" u) n)))
        (concatenate 'string n "_" u)
        n)))

;;; Backend → families.

(defun %sample (name labels value)
  (make-metric-sample :name name :labels labels :value value))

(defun %series-samples (kind name st series)
  (let ((labels (%series-labels series)))
    (ecase kind
      (:counter
       (list (%sample (concatenate 'string name "_total") labels
                      (%series-value series))))
      ((:gauge :up-down-counter)
       (list (%sample name labels (%series-value series))))
      (:histogram
       (let ((bucket (concatenate 'string name "_bucket"))
             (cum 0))
         (append
          (loop for b across (%istate-bounds st)
                for c across (%series-buckets series)
                do (incf cum c)
                collect (%sample bucket (acons "le" (%go-float b) labels) cum))
          (list (%sample bucket (acons "le" "+Inf" labels) (%series-count series))
                (%sample (concatenate 'string name "_count") labels
                         (%series-count series))
                (%sample (concatenate 'string name "_sum") labels
                         (%series-sum series)))))))))

(defun %family-type (kind)
  (case kind
    (:counter :counter)
    (:histogram :histogram)
    (t :gauge)))

(defmethod collect-metrics ((backend aggregating-telemetry-backend))
  (%with-backend-lock (backend)
    (loop for st across (%backend-order backend)
          for i = (%istate-instrument st)
          for kind = (telemetry-instrument-kind i)
          for unit = (telemetry-instrument-unit i)
          for name = (prometheus-name (telemetry-instrument-name i)
                                      :unit unit :kind kind)
          ;; Never recorded → no family.
          when (plusp (fill-pointer (%istate-series st)))
            collect (make-metric-family
                     :name name
                     :type (%family-type kind)
                     :help (telemetry-instrument-description i)
                     :unit (%prometheus-unit unit)
                     :samples (loop for s across (%istate-series st)
                                    append (%series-samples kind name st s))))))

;;; Numbers: prometheus_client floatToGoString.

(defun %float-digits (x)
  "Positive finite float X → (values DIGITS K), X = 0.DIGITS × 10^K.
Shortest round-trip digits for X's own float format."
  (let* ((s (with-standard-io-syntax
              (let ((*read-default-float-format*
                      (if (typep x 'double-float)
                          'double-float
                          (type-of x))))
                (prin1-to-string x))))
         (e (position-if (lambda (c) (find c "eEdDfFsSlL")) s))
         (exp (if e (parse-integer s :start (1+ e)) 0))
         (m (subseq s 0 e))
         (dot (position #\. m))
         (digits (remove #\. m))
         (k (+ (or dot (length m)) exp))
         (lead (or (position #\0 digits :test-not #'char=) 0)))
    (values (string-right-trim "0" (subseq digits lead)) (- k lead))))

(defun %python-repr (digits k)
  "CPython repr of 0.DIGITS × 10^K (positive)."
  (let ((n (length digits))
        (e (1- k)))
    (flet ((zeros (i) (make-string i :initial-element #\0)))
      (cond ((not (<= -4 e 15))
             (format nil "~a~@[.~a~]e~:[+~;-~]~2,'0d"
                     (char digits 0) (and (> n 1) (subseq digits 1))
                     (minusp e) (abs e)))
            ((<= k 0) (concatenate 'string "0." (zeros (- k)) digits))
            ((< k n) (concatenate 'string (subseq digits 0 k) "." (subseq digits k)))
            (t (concatenate 'string digits (zeros (- k n)) ".0"))))))

(defun %python-str (x)
  "Float X as Python str() prints it; X keeps its own float format."
  (cond ((%nan-p x) "nan")
        ((%infinite-p x) (if (plusp x) "inf" "-inf"))
        ((zerop x) (if (minusp (float-sign x)) "-0.0" "0.0"))
        (t (multiple-value-bind (digits k) (%float-digits (abs x))
             (concatenate 'string (if (minusp x) "-" "")
                          (%python-repr digits k))))))

(defun %go-float (x)
  "X as prometheus_client floatToGoString prints it."
  (let ((x (%out-float x)))
    (cond ((%nan-p x) "NaN")
          ((%infinite-p x) (if (plusp x) "+Inf" "-Inf"))
          ((zerop x) (if (minusp (float-sign x)) "-0.0" "0.0"))
          (t
           (multiple-value-bind (digits k) (%float-digits (abs x))
             (if (and (plusp x) (<= 7 k 16))
                 ;; Go quirk: positive with more than 6 integer digits.
                 (format nil "~a~@[.~a~]e+~2,'0d"
                         (char digits 0)
                         (and (> (length digits) 1) (subseq digits 1))
                         (1- k))
                 (concatenate 'string (if (minusp x) "-" "")
                              (%python-repr digits k))))))))

;;; Rendering.

(defun %openmetrics-p (format)
  "T for :openmetrics, NIL for :prometheus; other FORMAT signals TELEMETRY-ERROR."
  (case format
    (:prometheus nil)
    (:openmetrics t)
    (t (error 'telemetry-error
              :message (format nil "unknown exposition format: ~s" format)))))

(defun prometheus-content-type (format)
  "HTTP Content-Type for FORMAT (:prometheus or :openmetrics)."
  (if (%openmetrics-p format)
      "application/openmetrics-text; version=1.0.0; charset=utf-8"
      "text/plain; version=0.0.4; charset=utf-8"))

(defun %escape (string chars)
  "Backslash-escape the characters of CHARS (among \\ \" newline) in STRING."
  (with-output-to-string (o)
    (loop for c across string
          do (cond ((not (find c chars)) (write-char c o))
                   ((char= c #\Newline) (write-string "\\n" o))
                   (t (write-char #\\ o) (write-char c o))))))

(defparameter *label-escapes* (coerce '(#\\ #\" #\Newline) 'string))
(defparameter *text-help-escapes* (coerce '(#\\ #\Newline) 'string))

(defun %write-family (family om stream)
  (let* ((name (metric-family-name family))
         (type (metric-family-type family))
         (head (if (and (not om) (eq type :counter))
                   (concatenate 'string name "_total")
                   name))
         (help (metric-family-help family)))
    (when help
      (format stream "# HELP ~a ~a~%" head
              (%escape help (if om *label-escapes* *text-help-escapes*))))
    (format stream "# TYPE ~a ~(~a~)~%" head type)
    (when (and om (metric-family-unit family))
      (format stream "# UNIT ~a ~a~%" name (metric-family-unit family)))
    (dolist (sample (metric-family-samples family))
      (write-string (metric-sample-name sample) stream)
      (let ((labels (sort (copy-list (metric-sample-labels sample))
                          #'string< :key #'car)))
        (when labels
          (write-char #\{ stream)
          (loop for (k . v) in labels
                for first = t then nil
                do (unless first (write-char #\, stream))
                   (format stream "~a=\"~a\"" k
                           (%escape (%label-value v) *label-escapes*)))
          (write-char #\} stream)))
      (format stream " ~a~%" (%go-float (metric-sample-value sample))))))

(defun %render-families (families om stream)
  (flet ((emit (s)
           (let ((*print-pretty* nil))
             (dolist (f families) (%write-family f om s))
             (when om (format s "# EOF~%")))))
    (if stream
        (progn (emit (if (eq stream t) *standard-output* stream)) nil)
        (with-output-to-string (s) (emit s)))))

(defgeneric render-prometheus (source &key format stream)
  (:documentation "Write SOURCE as Prometheus exposition text.
SOURCE is an AGGREGATING-TELEMETRY-BACKEND (its instruments, then its
collectors) or a list of METRIC-FAMILY. FORMAT is :prometheus (text 0.0.4,
default) or :openmetrics (1.0.0). STREAM NIL returns a string; otherwise
writes to STREAM and returns NIL. Unknown FORMAT signals TELEMETRY-ERROR.")
  (:method (source &key (format :prometheus) stream)
    (declare (ignore stream))
    (%openmetrics-p format)
    (error 'telemetry-error
           :message (format nil "cannot render ~s as Prometheus exposition" source)))
  (:method ((source list) &key (format :prometheus) stream)
    (%render-families source (%openmetrics-p format) stream))
  (:method ((source aggregating-telemetry-backend) &key (format :prometheus) stream)
    (let ((om (%openmetrics-p format)))  ; before collecting anything
      (%render-families
       (append (collect-metrics source)
               ;; A collector may return a list it keeps: never splice it.
               (loop for c in (backend-collectors source)
                     append (copy-list (collect-metrics c))))
       om stream))))
