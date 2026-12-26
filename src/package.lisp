(defpackage #:telemetry-protocol
  (:use #:cl)
  (:nicknames #:stack-telemetry)
  (:export
   #:telemetry-error
   #:telemetry-error-message

   #:telemetry-backend
   #:telemetry-backend-p
   #:noop-telemetry-backend
   #:make-noop-telemetry-backend
   #:recording-telemetry-backend
   #:make-recording-telemetry-backend
   #:recorded-spans
   #:recorded-metrics
   #:clear-telemetry

   #:tracer-provider
   #:tracer-provider-p
   #:tracer-provider-instruments
   #:tracer-provider-redaction-policy
   #:*tracer-provider*
   #:current-tracer-provider

   #:*telemetry-backend*
   #:*current-span*
   #:*current-trace-id*
   #:*telemetry-attributes*
   #:with-telemetry-attributes
   #:*redaction-policy*

   #:telemetry-span
   #:make-telemetry-span
   #:telemetry-span-p
   #:telemetry-span-name
   #:telemetry-span-trace-id
   #:telemetry-span-id
   #:telemetry-span-parent-id
   #:telemetry-span-kind
   #:telemetry-span-attributes
   #:telemetry-span-events
   #:telemetry-span-status
   #:telemetry-span-start-internal
   #:telemetry-span-end-internal
   #:telemetry-span-start-unix-ns
   #:telemetry-span-end-unix-ns
   #:telemetry-span-ended-p
   #:telemetry-unix-nano

   #:telemetry-event
   #:make-telemetry-event
   #:telemetry-event-p
   #:telemetry-event-name
   #:telemetry-event-attributes
   #:telemetry-event-time-internal
   #:telemetry-event-time-unix-ns

   #:telemetry-metric
   #:make-telemetry-metric
   #:telemetry-metric-p
   #:telemetry-metric-name
   #:telemetry-metric-value
   #:telemetry-metric-unit
   #:telemetry-metric-attributes
   #:telemetry-metric-kind
   #:telemetry-metric-boundaries

   #:telemetry-instrument
   #:telemetry-instrument-p
   #:telemetry-instrument-name
   #:telemetry-instrument-kind
   #:telemetry-instrument-unit
   #:telemetry-instrument-description
   #:telemetry-instrument-provider
   #:counter
   #:counter-p
   #:up-down-counter
   #:up-down-counter-p
   #:gauge
   #:gauge-p
   #:histogram
   #:histogram-p
   #:histogram-boundaries
   #:get-instrument
   #:record
   #:record-instrument

   #:redaction-policy
   #:redaction-policy-p
   #:redaction-policy-patterns
   #:make-default-redaction-policy
   #:redact-attributes

   #:start-span
   #:end-span
   #:add-span-event
   #:set-span-attribute
   #:record-span-exception
   #:record-metric
   #:flush-telemetry
   #:current-span
   #:current-trace-id
   #:current-span-id
   #:with-span
   #:use-recording-telemetry
   #:use-noop-telemetry
   #:instrument-gen-ai-span

   #:invalid-metric-value
   #:invalid-metric-value-instrument
   #:invalid-metric-value-value
   #:aggregating-telemetry-backend
   #:make-aggregating-telemetry-backend
   #:use-aggregating-telemetry
   #:metric-family
   #:make-metric-family
   #:metric-family-name
   #:metric-family-type
   #:metric-family-help
   #:metric-family-unit
   #:metric-family-samples
   #:metric-sample
   #:make-metric-sample
   #:metric-sample-name
   #:metric-sample-labels
   #:metric-sample-value
   #:collect-metrics
   #:register-collector
   #:unregister-collector
   #:backend-collectors
   #:render-prometheus
   #:prometheus-content-type
   #:prometheus-name
   #:sbcl-gc-collector
   #:make-sbcl-gc-collector

   #:+gen-ai-operation-name+
   #:+gen-ai-request-model+
   #:+gen-ai-response-model+
   #:+gen-ai-response-id+
   #:+gen-ai-usage-input-tokens+
   #:+gen-ai-usage-output-tokens+
   #:+gen-ai-tool-name+
   #:+gen-ai-agent-name+
   #:+user-id+
   #:+session-id+
   #:+gen-ai-conversation-id+
   #:+gen-ai-provider-name+
   #:+gen-ai-response-finish-reasons+
   #:+error-type+
   #:+gen-ai-usage-cache-read-input-tokens+
   #:+gen-ai-usage-cache-creation-input-tokens+
   #:tracer-provider-attribute-count-limit
   #:tracer-provider-attribute-value-length-limit
   #:tracer-provider-event-count-limit
   #:*default-redaction-patterns*
   #:backend-series-limit
   #:*default-series-limit*
   #:redact-text
   #:*record-exception-messages*
   #:+gen-ai-usage-cache-write-input-tokens+
   #:+gen-ai-usage-reasoning-output-tokens+))

(in-package #:telemetry-protocol)
