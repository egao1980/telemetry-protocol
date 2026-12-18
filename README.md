# telemetry-protocol

CLOS **traces / spans** (+ thin metrics) for [cl-stack](https://github.com/egao1980/cl-stack). Not logging — that's [`log-protocol`](https://github.com/egao1980/log-protocol).

**Protocol owns:** span lifecycle, current context, attribute/event/exception GFs, metric GF, `flush-telemetry`.  
**Product backends are separate repos.** In-tree: **noop** (default) and **recording** (test sink). OTLP/HTTP JSON is [`telemetry-backend-otlp`](https://github.com/egao1980/telemetry-backend-otlp) — do not add exporters here.

Libs call `with-span` unconditionally. Default backend is a no-op.

```lisp
(asdf:load-system "telemetry-protocol")
(stack-telemetry:use-recording-telemetry)
(stack-telemetry:with-span ("invoke_agent"
                            :attributes (list stack-telemetry:+gen-ai-agent-name+ "researcher"))
  (stack-telemetry:with-span ("chat" :kind :client
                            :attributes (list stack-telemetry:+gen-ai-request-model+ "mock"))
    (stack-telemetry:set-span-attribute
     stack-telemetry:*telemetry-backend* stack-telemetry:*current-span*
     stack-telemetry:+gen-ai-usage-output-tokens+ 32)))
(length (stack-telemetry:recorded-spans stack-telemetry:*telemetry-backend*))
```

Correlate logs: put `trace-id` / `span-id` in `log-protocol:with-context` (`current-trace-id` / `current-span-id`). Do **not** emit spans through `log-protocol`.

Trace and span ids are W3C trace-context ids (32 / 16 lowercase hex). They come from `secrets-protocol` when `*secrets-backend*` is set (e.g. `crypto-backend-ironclad`), else from one locked random state seeded from OS entropy once per image (safe from any thread).

Redaction: bind `*redaction-policy*` (or set a provider's `tracer-provider-redaction-policy`) to `(make-default-redaction-policy)`. Every stored attribute goes through it: `start-span` / `with-span`, `end-span`, `set-span-attribute`, `add-span-event`, `record`. Keys match case-insensitively with camelCase split (`apiKey`, `accessToken`, `Set-Cookie`); defaults are in `*default-redaction-patterns*`.

Limits (OTel SDK defaults), set per provider with initargs:

| Initarg / accessor | Default | Effect |
|---|---|---|
| `:attribute-count-limit` / `tracer-provider-attribute-count-limit` | 128 | new keys past it are dropped (span, event, metric point) |
| `:attribute-value-length-limit` / `tracer-provider-attribute-value-length-limit` | NIL | string values cut to this length |
| `:event-count-limit` / `tracer-provider-event-count-limit` | 128 | later events dropped |
| `make-aggregating-telemetry-backend :series-limit` / `backend-series-limit` | 2000 (`*default-series-limit*`) | further attribute sets go to one `otel_metric_overflow="true"` series |

Prometheus labels: a histogram attribute `le` is exported as `exported_le`; empty label names are dropped.

Span and event times come from `datetime-protocol:now` (`*clock*`), one reading per timestamp.

Attribute names follow [OTel GenAI](https://opentelemetry.io/docs/specs/semconv/gen-ai/) (`gen_ai.*` constants exported). Spans carry `start-unix-ns` / `end-unix-ns` for exporters. `flush-telemetry` is a no-op on noop/recording.

## Scoped attributes

```lisp
(stack-telemetry:with-telemetry-attributes
    ("tenant.id" "sales" "session.id" id
     (:metrics "region") region (:spans "request.id") request-id)
  (run-request))
```

Use flat key and value forms, evaluated once from left to right.
Ordinary keys apply to both spans and metrics. The keys `user.id`,
`session.id` and `gen_ai.conversation.id` default to spans to avoid a
metric series for each ID. Tag a key with `:spans`, `:metrics` or `:both`
to select its destination explicitly. The rule applies to context keys.
Attributes supplied directly to a span or metric keep their meaning.

An inner binding replaces the outer value and destination of the same
key for its dynamic extent. The last binding wins within a scope.
Explicit call attributes take priority, including when space is limited.
Provider limits and redaction apply at recording time. A span captures
the context when it starts. Later events and updates do not add it again.

The macro returns the body's values and restores the outer scope on exit.
When scheduling work, capture and rebind `*telemetry-attributes*` with
the other telemetry specials. Treat its value as opaque. Its default is nil.
Malformed binding lists signal a macro expansion error. Existing conditions
and restarts are unchanged.

## License

MIT — see [LICENSE](LICENSE).
