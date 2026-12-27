(in-package #:telemetry-protocol)

;;; OTel semantic-convention keys (string names on the wire).
;;; Libs set these as attribute keys; backends may remap.

(defparameter +gen-ai-operation-name+ "gen_ai.operation.name")
(defparameter +gen-ai-request-model+ "gen_ai.request.model")
(defparameter +gen-ai-response-model+ "gen_ai.response.model")
(defparameter +gen-ai-response-id+ "gen_ai.response.id")
(defparameter +gen-ai-usage-input-tokens+ "gen_ai.usage.input_tokens")
(defparameter +gen-ai-usage-output-tokens+ "gen_ai.usage.output_tokens")
(defparameter +gen-ai-tool-name+ "gen_ai.tool.name")
(defparameter +gen-ai-agent-name+ "gen_ai.agent.name")

(defparameter +user-id+ "user.id")
(defparameter +session-id+ "session.id")
(defparameter +gen-ai-conversation-id+ "gen_ai.conversation.id")
(defparameter +gen-ai-provider-name+ "gen_ai.provider.name")
(defparameter +gen-ai-response-finish-reasons+ "gen_ai.response.finish_reasons")
(defparameter +error-type+ "error.type")
(defparameter +gen-ai-usage-cache-read-input-tokens+ "gen_ai.usage.cache_read.input_tokens")
(defparameter +gen-ai-usage-cache-creation-input-tokens+ "gen_ai.usage.cache_creation.input_tokens")

(defparameter +gen-ai-usage-cache-write-input-tokens+ "gen_ai.usage.cache_write.input_tokens"
  "Name since the GenAI conventions v0.1.0; it replaces cache_creation.")
(defparameter +gen-ai-usage-reasoning-output-tokens+ "gen_ai.usage.reasoning.output_tokens")

(defun telemetry-unix-nano ()
  "Unix time in nanoseconds, from one reading of DATETIME-PROTOCOL:NOW
(*CLOCK*; sub-second on SBCL, whole seconds elsewhere). Never mixes two
clocks, so successive calls do not go back (#20)."
  (let ((now (datetime-protocol:now)))
    (+ (* (datetime-protocol:instant-seconds now) 1000000000)
       (datetime-protocol:instant-nanos now))))

(defun %duration-ns (start-internal end-internal)
  (max 0 (floor (* (- end-internal start-internal) 1000000000)
                internal-time-units-per-second)))

(defvar *id-random-state* nil
  "State for ids. Seeded from the OS entropy source (MAKE-RANDOM-STATE T) on
first use in each image.")

(defvar **id-lock** (stack-concurrency:make-lock :name "telemetry ids"))

#+sbcl
(pushnew (lambda () (setf *id-random-state* nil)) sb-ext:*init-hooks*)

(defmacro %with-id-lock (&body body)
  "One shared state is not thread-safe: draw under a lock (#13)."
  `(stack-concurrency:with-lock (**id-lock**) ,@body))

(defun %draw-hex (nbytes)
  "2*NBYTES lowercase hex from one locked draw on the shared state."
  (let ((n (%with-id-lock
             (random (ash 1 (* 8 nbytes))
                     (or *id-random-state*
                         (setf *id-random-state* (make-random-state t)))))))
    (format nil "~(~v,'0x~)" (* 2 nbytes) n)))

(defun %hex-id (nbytes &optional (draw #'%draw-hex))
  "W3C trace-context id: 2*NBYTES lowercase hex, never all zero.
   From a locked state seeded from OS entropy once per image: an id is unique,
   not secret, and a span must be cheap. DRAW is for tests."
  (loop for id = (funcall draw nbytes)
        unless (every (lambda (c) (char= c #\0)) id)
          return id))

(defclass telemetry-span ()
  ((name :initarg :name :accessor telemetry-span-name)
   (trace-id :initarg :trace-id :accessor telemetry-span-trace-id)
   (span-id :initarg :span-id :accessor telemetry-span-id)
   (parent-id :initarg :parent-id :accessor telemetry-span-parent-id :initform nil)
   (context :accessor telemetry-span-context :initform nil
            :documentation "The TRACE-CONTEXT that INJECT-TRACE-CONTEXT sends for
this span, or NIL.")
   (kind :initarg :kind :accessor telemetry-span-kind :initform :internal)
   (attributes :initarg :attributes :accessor telemetry-span-attributes
               :initform nil)
   (events :initarg :events :accessor telemetry-span-events :initform nil)
   (status :initarg :status :accessor telemetry-span-status :initform :unset)
   (start-internal :initarg :start-internal :accessor telemetry-span-start-internal
                   :initform (get-internal-real-time))
   (end-internal :initarg :end-internal :accessor telemetry-span-end-internal
                 :initform nil)
   (start-unix-ns :initarg :start-unix-ns :accessor telemetry-span-start-unix-ns
                  :initform nil)
   (end-unix-ns :initarg :end-unix-ns :accessor telemetry-span-end-unix-ns
                :initform nil)))

(defun make-telemetry-span (&key name trace-id span-id parent-id (kind :internal)
                              attributes)
  (make-instance 'telemetry-span
                 :name name
                 :trace-id (or trace-id (%hex-id 16))
                 :span-id (or span-id (%hex-id 8))
                 :parent-id parent-id
                 :kind kind
                 :attributes (copy-list attributes)
                 :start-internal (get-internal-real-time)
                 :start-unix-ns (telemetry-unix-nano)))

(defun telemetry-span-p (x)
  (typep x 'telemetry-span))

(defun telemetry-span-ended-p (span)
  (and span (telemetry-span-end-internal span)))

(defclass telemetry-event ()
  ((name :initarg :name :accessor telemetry-event-name)
   (attributes :initarg :attributes :accessor telemetry-event-attributes :initform nil)
   (time-internal :initarg :time-internal :accessor telemetry-event-time-internal
                  :initform (get-internal-real-time))
   (time-unix-ns :initarg :time-unix-ns :accessor telemetry-event-time-unix-ns
                 :initform nil)))

(defun make-telemetry-event (&key name attributes)
  (make-instance 'telemetry-event
                 :name name
                 :attributes (copy-list attributes)
                 :time-internal (get-internal-real-time)
                 :time-unix-ns (telemetry-unix-nano)))

(defun telemetry-event-p (x)
  (typep x 'telemetry-event))

(defclass telemetry-metric ()
  ((name :initarg :name :accessor telemetry-metric-name)
   (value :initarg :value :accessor telemetry-metric-value)
   (unit :initarg :unit :accessor telemetry-metric-unit :initform nil)
   (attributes :initarg :attributes :accessor telemetry-metric-attributes
               :initform nil)
   (kind :initarg :kind :accessor telemetry-metric-kind :initform nil)
   (boundaries :initarg :boundaries :accessor telemetry-metric-boundaries
               :initform nil)))

(defun make-telemetry-metric (&key name value unit attributes kind boundaries)
  (make-instance 'telemetry-metric
                 :name name :value value :unit unit
                 :attributes (copy-list attributes)
                 :kind kind
                 :boundaries (copy-list boundaries)))

(defun telemetry-metric-p (x)
  (typep x 'telemetry-metric))

;;; Tracer provider + metrics instruments (no views / aggregation).

(defclass tracer-provider ()
  ((instruments :initform (make-hash-table :test 'equal)
                :accessor tracer-provider-instruments)
   (instruments-lock :initform (stack-concurrency:make-lock
                                :name "telemetry instruments")
                     :reader %tracer-provider-instruments-lock)
   (redaction-policy :initarg :redaction-policy
                     :initform nil
                     :accessor tracer-provider-redaction-policy)
   (attribute-count-limit :initarg :attribute-count-limit
                          :initform 128
                          :accessor tracer-provider-attribute-count-limit
                          :documentation "Most attributes kept per span, event
or metric point; extra new keys are dropped. NIL: no limit.")
   (attribute-value-length-limit :initarg :attribute-value-length-limit
                                 :initform nil
                                 :accessor tracer-provider-attribute-value-length-limit
                                 :documentation "String attribute values are cut
to this many characters. NIL (default, as OTel): no limit.")
   (event-count-limit :initarg :event-count-limit
                      :initform 128
                      :accessor tracer-provider-event-count-limit
                      :documentation "Most events kept per span; later events
are dropped. NIL: no limit."))
  (:documentation "Instrument registry and limits. TELEMETRY-BACKEND is a
provider. GET-INSTRUMENT reads and writes INSTRUMENTS under a per-provider
lock. Limit defaults follow the OTel SDK (#21)."))

(defun tracer-provider-p (x)
  (typep x 'tracer-provider))

(defclass telemetry-instrument ()
  ((name :initarg :name :accessor telemetry-instrument-name)
   (kind :initarg :kind :accessor telemetry-instrument-kind)
   (unit :initarg :unit :accessor telemetry-instrument-unit :initform nil)
   (description :initarg :description :accessor telemetry-instrument-description
                :initform nil)
   (provider :initarg :provider :accessor telemetry-instrument-provider
             :initform nil)))

(defun telemetry-instrument-p (x)
  (typep x 'telemetry-instrument))

(defclass counter (telemetry-instrument) ())

(defun counter-p (x)
  (typep x 'counter))

(defclass up-down-counter (telemetry-instrument) ())

(defun up-down-counter-p (x)
  (typep x 'up-down-counter))

(defclass gauge (telemetry-instrument) ())

(defun gauge-p (x)
  (typep x 'gauge))

(defclass histogram (telemetry-instrument)
  ((boundaries :initarg :boundaries :accessor histogram-boundaries
               :initform nil)))

(defun histogram-p (x)
  (typep x 'histogram))
