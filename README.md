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

Trace and span ids are W3C trace-context ids (32 / 16 lowercase hex). They come from one locked random state seeded from OS entropy once per image (safe from any thread): unique, not secret. A span opens no device, so it costs a few microseconds.

Redaction: bind `*redaction-policy*` (or set a provider's `tracer-provider-redaction-policy`) to `(make-default-redaction-policy)`. Every stored attribute goes through it: `start-span` / `with-span`, `end-span`, `set-span-attribute`, `add-span-event`, `record`. Keys match case-insensitively with camelCase split (`apiKey`, `accessToken`, `Set-Cookie`); defaults are in `*default-redaction-patterns*`.

`(redact-text policy string)` does the same inside a string: the values of secret keys in JSON members, `key=value` pairs and `Key: value` lines become `[REDACTED]`, on later lines too (YAML blocks, folded headers, PEM). So does the password in `scheme://user:password@host`. `record-span-exception` passes the message through it. When the end of a value is in doubt, more is redacted: `password=a,b` to the end of the line, for example. NIL policy returns the string as is.

Not found: a secret with no `key:` or `key=` before it (`--password p1`, `:password "p1"`, `<password>p1</password>`), and plural `tokens` keys, which are counts.

0.7.0 redacts more than 0.6.0: `apikey`, `accesstoken`, `passphrase`, `private_key`, and the cases above.

An error message can carry user content, such as a provider error that echoes the prompt. Bind `*record-exception-messages*` to NIL (0.6.0, default T) and `with-span` / `record-span-exception` store `exception.type` only.

Limits (OTel SDK defaults), set per provider with initargs:

| Initarg / accessor | Default | Effect |
|---|---|---|
| `:attribute-count-limit` / `tracer-provider-attribute-count-limit` | 128 | new keys past it are dropped (span, event, metric point) |
| `:attribute-value-length-limit` / `tracer-provider-attribute-value-length-limit` | NIL | string values cut to this length |
| `:event-count-limit` / `tracer-provider-event-count-limit` | 128 | later events dropped |
| `make-aggregating-telemetry-backend :series-limit` / `backend-series-limit` | 2000 (`*default-series-limit*`) | further attribute sets go to one `otel_metric_overflow="true"` series |

Prometheus labels: a histogram attribute `le` is exported as `exported_le`; empty label names are dropped.

Span and event times come from `datetime-protocol:now` (`*clock*`), one reading per timestamp.

Attribute names follow [OTel GenAI](https://opentelemetry.io/docs/specs/semconv/gen-ai/) (`gen_ai.*` constants exported). The conventions now live in [semantic-conventions-genai](https://github.com/open-telemetry/semantic-conventions-genai); v0.1.0 renamed `cache_creation` to `cache_write`: use `+gen-ai-usage-cache-write-input-tokens+` (0.6.0). `+gen-ai-usage-cache-creation-input-tokens+` has the old name and stays for one release. Spans carry `start-unix-ns` / `end-unix-ns` for exporters. `flush-telemetry` is a no-op on noop/recording.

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

## Across processes: W3C trace context

```lisp
;; the sender: headers for a request made inside a span
(stack-telemetry:inject-trace-context)
;; => (("traceparent" . "00-4bf92f35...-00f067aa...-01"))

;; the receiver
(multiple-value-bind (context baggage) (stack-telemetry:extract-trace-context headers)
  (stack-telemetry:with-span ("GET /" :kind :server :parent context)
    ...))
```

- `extract-trace-context` takes an alist or a hash table, names in any case. The environment variables `TRACEPARENT`, `TRACESTATE` and `BAGGAGE` work as an alist too. Malformed headers are ignored: the context is NIL, and `with-span` starts a new trace.
- `tracestate` and the sampled and random flags go on to the children unchanged.
- Nothing is sent unless you call `inject-trace-context`. For a host outside your control, decide whether it should see your trace ids.
- **Baggage can be private and receivers pass it on, so it is never sent by itself.** Name what to send: `(inject-trace-context :baggage '("tenant.id"))` sends that `with-telemetry-attributes` value. An entry `("key" "value" "property")` works too, and so does what `extract-trace-context` returned, to pass baggage on.
- Secret keys (`api_key`, `token`, ...) are left out of baggage and secrets inside values are redacted, with the default policy when none is set.
- Received baggage is what the sender claims. It is returned as a second value and used for nothing.
- Limits: 64 baggage members and 8192 octets in both directions, whole members only; 32 `tracestate` members.
- A backend that keeps no spans (`records-spans-p` is NIL: noop, aggregating) sends the context it received, or nothing. Its own span ids would point to spans that nobody has.

Tested with the cases of the [W3C test suite](https://github.com/w3c/trace-context/tree/main/test).

## License

MIT — see [LICENSE](LICENSE).
