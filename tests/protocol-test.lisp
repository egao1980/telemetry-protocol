(in-package #:telemetry-protocol/tests)

(deftest noop-does-not-error
  (use-noop-telemetry)
  (with-span ("chat" :attributes (list +gen-ai-request-model+ "mock"))
    (ok (telemetry-span-p *current-span*))
    (ok (stringp (current-trace-id)))
    (set-span-attribute *telemetry-backend* *current-span*
                        +gen-ai-usage-input-tokens+ 3)
    (add-span-event *telemetry-backend* *current-span* "first-token"))
  (ok (null *current-span*)))

(defun %span (spans name)
  (find name spans :key #'telemetry-span-name :test #'equal))

(deftest recording-nests-and-records
  (let ((b (use-recording-telemetry)))
    (with-span ("agent")
      (with-span ("generate" :kind :client
                  :attributes (list +gen-ai-operation-name+ "chat"))
        (set-span-attribute b *current-span* +gen-ai-request-model+ "mock")
        (add-span-event b *current-span* "first-token"))
      (with-span ("tool" :attributes (list +gen-ai-tool-name+ "sum"))
        nil))
    (let* ((spans (recorded-spans b))
           (agent (%span spans "agent"))
           (gen (%span spans "generate"))
           (tool (%span spans "tool")))
      (ok (= 3 (length spans)))
      (ok agent)
      (ok gen)
      (ok tool)
      (ok (equal (telemetry-span-trace-id tool)
                 (telemetry-span-trace-id agent)))
      (ok (equal (telemetry-span-id agent)
                 (telemetry-span-parent-id tool)))
      (ok (eq :client (telemetry-span-kind gen)))
      (ok (equal "mock" (getf (telemetry-span-attributes gen)
                              +gen-ai-request-model+)))
      (ok (equal "first-token"
                 (telemetry-event-name
                  (first (telemetry-span-events gen)))))
      (ok (eq :ok (telemetry-span-status tool))))))

(deftest recording-exception-marks-error
  (let ((b (use-recording-telemetry)))
    (handler-case
        (with-span ("boom")
          (error "nope"))
      (error ()))
    (let ((span (first (recorded-spans b))))
      (ok (eq :error (telemetry-span-status span)))
      (ok (equal "exception"
                 (telemetry-event-name (first (telemetry-span-events span))))))))

(deftest record-metric-recording
  (let ((b (use-recording-telemetry)))
    (record-metric b "gen_ai.client.token.usage" 12
                   :unit "token"
                   :attributes (list +gen-ai-request-model+ "mock"))
    (ok (= 1 (length (recorded-metrics b))))
    (ok (equal "gen_ai.client.token.usage"
               (telemetry-metric-name (first (recorded-metrics b)))))))

(deftest parent-none-starts-new-trace
  (let ((b (use-recording-telemetry)))
    (with-span ("outer")
      (let ((outer-id (current-trace-id)))
        (with-span ("other" :parent :none)
          (ok (not (equal outer-id (current-trace-id)))))
        (ok (equal outer-id (current-trace-id)))))
    (ok (= 2 (length (recorded-spans b))))))

(deftest span-unix-ns-set-on-end
  (let ((b (use-recording-telemetry)))
    (with-span ("timed")
      (ok (integerp (telemetry-span-start-unix-ns *current-span*)))
      (ok (plusp (telemetry-span-start-unix-ns *current-span*)))
      (add-span-event b *current-span* "tick"))
    (let* ((span (first (recorded-spans b)))
           (ev (first (telemetry-span-events span))))
      (ok (integerp (telemetry-span-end-unix-ns span)))
      (ok (>= (telemetry-span-end-unix-ns span)
              (telemetry-span-start-unix-ns span)))
      (ok (integerp (telemetry-event-time-unix-ns ev)))
      (ok (plusp (telemetry-event-time-unix-ns ev))))))

(deftest flush-telemetry-noop-on-recording
  (let ((b (use-recording-telemetry)))
    (with-span ("x") nil)
    (ok (eq b (flush-telemetry b)))
    (ok (= 1 (length (recorded-spans b))))))

(defun %metric (metrics name)
  (find name metrics :key #'telemetry-metric-name :test #'equal))

(defun %attr (plist key)
  (loop for (k v) on plist by #'cddr
        when (equal k key) return v))

(deftest instrument-registry-create-or-return
  (let ((b (use-recording-telemetry)))
    (let ((c1 (get-instrument b "hits" :counter :unit "1" :description "hits"))
          (c2 (get-instrument b "hits" :counter)))
      (ok (eq c1 c2))
      (ok (counter-p c1))
      (ok (equal "hits" (telemetry-instrument-name c1)))
      (ok (eq :counter (telemetry-instrument-kind c1)))
      (ok (equal "1" (telemetry-instrument-unit c1)))
      (let ((g (get-instrument b "temp" :gauge)))
        (ok (gauge-p g))
        (ok (not (eq c1 g))))
      (ok (signals (get-instrument b "hits" :gauge) 'telemetry-error))
      (let ((other (get-instrument b "other" :histogram)))
        (ok (eq other
                (handler-bind ((telemetry-error
                                (lambda (c) (use-value other c))))
                  (get-instrument b "hits" :histogram))))))))

(deftest counter-gauge-histogram-record
  (let ((b (use-recording-telemetry)))
    (let ((c (get-instrument b "c" :counter :unit "1"))
          (g (get-instrument b "g" :gauge))
          (u (get-instrument b "u" :up-down-counter))
          (h (get-instrument b "h" :histogram :boundaries '(0.5 1.0 5.0))))
      (record c 1 :attributes (list "route" "/"))
      (record g 42)
      (record u -3)
      (record h 0.7)
      (ok (= 4 (length (recorded-metrics b))))
      (let ((cm (%metric (recorded-metrics b) "c"))
            (gm (%metric (recorded-metrics b) "g"))
            (um (%metric (recorded-metrics b) "u"))
            (hm (%metric (recorded-metrics b) "h")))
        (ok (eq :counter (telemetry-metric-kind cm)))
        (ok (= 1 (telemetry-metric-value cm)))
        (ok (equal "/" (%attr (telemetry-metric-attributes cm) "route")))
        (ok (eq :gauge (telemetry-metric-kind gm)))
        (ok (= 42 (telemetry-metric-value gm)))
        (ok (eq :up-down-counter (telemetry-metric-kind um)))
        (ok (= -3 (telemetry-metric-value um)))
        (ok (eq :histogram (telemetry-metric-kind hm)))
        (ok (= 0.7 (telemetry-metric-value hm)))
        (ok (equal '(0.5 1.0 5.0) (telemetry-metric-boundaries hm)))
        (ok (equal '(0.5 1.0 5.0) (histogram-boundaries h)))))))

(deftest histogram-stores-boundaries
  (let* ((b (use-recording-telemetry))
         (h (get-instrument b "latency" :histogram :boundaries '(1 5 10))))
    (ok (histogram-p h))
    (ok (equal '(1 5 10) (histogram-boundaries h)))
    (record h 4)
    (ok (equal '(1 5 10)
               (telemetry-metric-boundaries (first (recorded-metrics b)))))))

(deftest redaction-strips-secret-attributes
  (let ((*redaction-policy* (make-default-redaction-policy))
        (b (use-recording-telemetry)))
    (with-span ("s")
      (set-span-attribute b *current-span* "password" "hunter2")
      (set-span-attribute b *current-span* "user" "nik")
      (set-span-attribute b *current-span* "authorization" "Bearer x")
      (set-span-attribute b *current-span* "api-key" "sk")
      (set-span-attribute b *current-span* "access-token" "t")
      (add-span-event b *current-span* "login"
                      :attributes (list "secret" "s" "ok" t)))
    (let* ((span (first (recorded-spans b)))
           (attrs (telemetry-span-attributes span))
           (ev (first (telemetry-span-events span))))
      (ok (null (%attr attrs "password")))
      (ok (null (%attr attrs "authorization")))
      (ok (null (%attr attrs "api-key")))
      (ok (null (%attr attrs "access-token")))
      (ok (equal "nik" (%attr attrs "user")))
      (ok (null (%attr (telemetry-event-attributes ev) "secret")))
      (ok (eq t (%attr (telemetry-event-attributes ev) "ok"))))
    (record (get-instrument b "c" :counter) 1
            :attributes (list "api_key" "sk" "route" "/"
                              +gen-ai-usage-input-tokens+ 3))
    (let ((attrs (telemetry-metric-attributes (first (recorded-metrics b)))))
      (ok (null (%attr attrs "api_key")))
      (ok (equal "/" (%attr attrs "route")))
      (ok (= 3 (%attr attrs +gen-ai-usage-input-tokens+))))))

(deftest record-metric-hits-named-counter
  (let ((b (use-recording-telemetry)))
    (record-metric b "gen_ai.client.token.usage" 12 :unit "token")
    (ok (eq :counter (telemetry-metric-kind (first (recorded-metrics b)))))
    (ok (eq (get-instrument b "gen_ai.client.token.usage" :counter)
            (get-instrument b "gen_ai.client.token.usage" :counter)))))

(deftest instrument-gen-ai-span-sets-attributes
  (let ((b (use-recording-telemetry)))
    (with-span ("chat")
      (instrument-gen-ai-span *current-span*
                              :operation-name "chat"
                              :request-model "mock"
                              :input-tokens 3
                              :output-tokens 8
                              :backend b))
    (let ((attrs (telemetry-span-attributes (first (recorded-spans b)))))
      (ok (equal "chat" (%attr attrs +gen-ai-operation-name+)))
      (ok (equal "mock" (%attr attrs +gen-ai-request-model+)))
      (ok (= 3 (%attr attrs +gen-ai-usage-input-tokens+)))
      (ok (= 8 (%attr attrs +gen-ai-usage-output-tokens+))))))

;;; #19: redaction covers every path that stores attributes.

(deftest redaction-covers-start-and-end-span
  (let ((*redaction-policy* (make-default-redaction-policy))
        (b (use-recording-telemetry)))
    (with-span ("s" :attributes (list "authorization" "x" "password" "p"
                                      "user" "nik"))
      (end-span b *current-span* :attributes (list "api-key" "y" "route" "/")))
    (let ((attrs (telemetry-span-attributes (first (recorded-spans b)))))
      (ok (null (%attr attrs "authorization")))
      (ok (null (%attr attrs "password")))
      (ok (null (%attr attrs "api-key")))
      (ok (equal "nik" (%attr attrs "user")))
      (ok (equal "/" (%attr attrs "route"))))))

(deftest redaction-camel-case-and-cookies
  (let ((*redaction-policy* (make-default-redaction-policy))
        (b (use-recording-telemetry)))
    (with-span ("s")
      (dolist (k '("apiKey" "accessToken" "cookie" "Set-Cookie" "passwd"
                   "access_token" "userCredentials" "inputTokens" "userName"))
        (set-span-attribute b *current-span* k "v")))
    (let ((attrs (telemetry-span-attributes (first (recorded-spans b)))))
      (ok (equal '("userName" "v" "inputTokens" "v") attrs)))))

;;; #20: span and event times never go back.

(deftest unix-nano-never-decreases
  (let ((prev (telemetry-unix-nano))
        (back 0)
        (end (+ (get-internal-real-time) (* 2 internal-time-units-per-second))))
    (loop while (< (get-internal-real-time) end)
          do (let ((n (telemetry-unix-nano)))
               (when (< n prev) (incf back))
               (setf prev n)))
    (ok (zerop back))))

;;; #21: span attribute, value length and event limits.

(deftest span-limits-default
  (let ((b (make-recording-telemetry-backend)))
    (ok (= 128 (tracer-provider-attribute-count-limit b)))
    (ok (= 128 (tracer-provider-event-count-limit b)))
    (ok (null (tracer-provider-attribute-value-length-limit b)))))

(deftest span-limits-drop-and-truncate
  (let ((b (make-instance 'recording-telemetry-backend
                          :attribute-count-limit 3
                          :event-count-limit 2
                          :attribute-value-length-limit 4)))
    (let ((sp (start-span b "s" :attributes (list "a" 1 "b" "long-value"))))
      (set-span-attribute b sp "c" 3)
      (set-span-attribute b sp "d" 4)       ; over the limit: dropped
      (set-span-attribute b sp "a" 10)      ; existing key: replaced
      (dotimes (i 5)
        (add-span-event b sp "e" :attributes (list "k" "123456" "x" 1 "y" 2 "z" 3)))
      (end-span b sp :attributes (list "e" 5))
      (let ((attrs (telemetry-span-attributes sp)))
        (ok (= 6 (length attrs)))
        (ok (= 10 (%attr attrs "a")))
        (ok (equal "long" (%attr attrs "b")))
        (ok (= 3 (%attr attrs "c")))
        (ok (null (%attr attrs "d")))
        (ok (null (%attr attrs "e"))))
      (ok (= 2 (length (telemetry-span-events sp))))
      (let ((eattrs (telemetry-event-attributes
                     (first (telemetry-span-events sp)))))
        (ok (= 6 (length eattrs)))
        (ok (equal "1234" (%attr eattrs "k")))))))

(deftest semantic-attribute-names
  (ok (equal (list +user-id+ +session-id+ +gen-ai-conversation-id+
                   +gen-ai-provider-name+ +gen-ai-response-finish-reasons+
                   +error-type+ +gen-ai-usage-cache-read-input-tokens+
                   +gen-ai-usage-cache-creation-input-tokens+)
             '("user.id" "session.id" "gen_ai.conversation.id"
               "gen_ai.provider.name" "gen_ai.response.finish_reasons"
               "error.type" "gen_ai.usage.cache_read.input_tokens"
               "gen_ai.usage.cache_creation.input_tokens"))))

(deftest scoped-attribute-routing
  (let ((b (make-recording-telemetry-backend))
        (*telemetry-attributes* nil)
        (*redaction-policy* (make-default-redaction-policy)))
    (with-telemetry-attributes
        ("tenant.id" "sales" +user-id+ "alice" +session-id+ "s1"
         +gen-ai-conversation-id+ "c1" (:metrics "region") "west"
         (:spans "request") 7 "apiKey" "secret")
      (with-span ("request" :backend b)
        (record-metric b "requests" 1)))
    (let ((span (telemetry-span-attributes (first (recorded-spans b))))
          (point (telemetry-metric-attributes (first (recorded-metrics b)))))
      (ok (equal "sales" (%attr span "tenant.id")))
      (ok (equal "sales" (%attr point "tenant.id")))
      (ok (equal "alice" (%attr span "user.id")))
      (ok (equal "s1" (%attr span "session.id")))
      (ok (equal "c1" (%attr span "gen_ai.conversation.id")))
      (ok (eql 7 (%attr span "request")))
      (ok (null (%attr span "region")))
      (ok (null (%attr span "apiKey")))
      (ok (equal "west" (%attr point "region")))
      (ok (= 4 (length point))))))

(deftest scoped-attributes-shadow-and-unwind
  (let* ((b (make-recording-telemetry-backend))
         (counter (get-instrument b "requests" :counter))
         (*telemetry-attributes* nil)
         (calls 0))
    (ok (equal '(1 2)
               (multiple-value-list
                (with-telemetry-attributes ((progn (incf calls) "k") (incf calls))
                  (values 1 2)))))
    (ok (= 2 calls))
    (with-telemetry-attributes ("k" "old" "k" "outer")
      (catch 'exit
        (with-telemetry-attributes ((:spans "k") "inner" (:both "session.id") "s")
          (record counter 1)
          (let ((attrs (telemetry-metric-attributes (first (recorded-metrics b)))))
            (ok (equal '("session.id" "s") attrs)))
          (let ((span (start-span b "inner")))
            (ok (equal "inner" (%attr (telemetry-span-attributes span) "k")))
            (end-span b span))
          (throw 'exit nil)))
      (let ((span (start-span b "outer")))
        (ok (equal '("k" "outer") (telemetry-span-attributes span)))
        (end-span b span)))
    (ok (null *telemetry-attributes*))
    (ok (signals (macroexpand-1 '(with-telemetry-attributes ("missing"))) 'error))))

(deftest scoped-attributes-respect-limits
  (let ((b (make-instance 'recording-telemetry-backend
                          :attribute-count-limit 2 :attribute-value-length-limit 3))
        (explicit (list "k" "direct" "local" 42)))
    (with-telemetry-attributes ("a" 1 "b" 2 "k" "scope")
      (with-span ("request" :backend b :attributes explicit)
        (record-metric b "requests" 1 :attributes explicit)))
    (dolist (attrs (list (telemetry-span-attributes (first (recorded-spans b)))
                         (telemetry-metric-attributes (first (recorded-metrics b)))))
      (ok (equal "dir" (%attr attrs "k")))
      (ok (eql 42 (%attr attrs "local")))
      (ok (= 4 (length attrs))))
    (ok (equal '("k" "direct" "local" 42) explicit))))

(deftest scoped-attributes-across-workers
  (let ((b (make-aggregating-telemetry-backend)))
    (with-telemetry-attributes ("tenant.id" "sales" "session.id" "private")
      (let ((context *telemetry-attributes*))
        (stack-concurrency:join-thread
         (stack-concurrency:make-thread
          (lambda ()
            (let ((*telemetry-attributes* context))
              (record-metric b "jobs" 1)))
          :name "telemetry context")
         :timeout 30)))
    (let ((text (render-prometheus b)))
      (ok (search "tenant_id=\"sales\"" text))
      (ok (not (search "private" text))))))

;;; #28: text redaction, exception messages, GenAI v0.1.0 names.

(deftest-parametrize redact-text-values
    ((text expected)
     ("{\"api_key\": \"sk-1\", \"city\": \"Oslo\"}"
      "{\"api_key\": \"[REDACTED]\", \"city\": \"Oslo\"}")
     ("{\"accessToken\":\"a\\\"b\",\"n\":1}"
      "{\"accessToken\":\"[REDACTED]\",\"n\":1}")
     ("{\"password\": 1234, \"n\": 1}" "{\"password\": [REDACTED], \"n\": 1}")
     ("{\"secrets\": [\"a\", \"b]\"], \"n\": 1}"
      "{\"secrets\": [REDACTED], \"n\": 1}")
     ("{\\\"token\\\": \\\"abc\\\", \\\"n\\\": 1}"
      "{\\\"token\\\": \\\"[REDACTED]\\\", \\\"n\\\": 1}")
     ("password=hunter2&user=bob" "password=[REDACTED]&user=bob")
     ("Authorization: Digest username=\"bob\", response=\"f00\""
      "Authorization: [REDACTED]")
     ("{\"password\": \"never closed" "{\"password\": \"[REDACTED]\"")
     ("input_tokens: 12, max_tokens=5" "input_tokens: 12, max_tokens=5")
     ("no secrets here" "no secrets here")
     ("password" "password")
     ("" ""))
  (ok (equal expected (redact-text (make-default-redaction-policy) text))))

(deftest redact-text-keeps-the-next-line
  (let ((text (format nil "Cookie: a=1; b=2~%Accept: json")))
    (ok (equal (format nil "Cookie: [REDACTED]~%Accept: json")
               (redact-text (make-default-redaction-policy) text)))
    (ok (equal text (redact-text nil text)))))

(defun %lines (&rest lines)
  (format nil "~{~a~^~%~}" lines))

(defun %redacted (&rest lines)
  (redact-text (make-default-redaction-policy) (apply #'%lines lines)))

(deftest redaction-joined-keys
  (let ((policy (make-default-redaction-policy)))
    (dolist (key '("apikey" "APIKEY" "APIKey" "x-apikey" "OPENAI_APIKEY" "accesstoken"
                   "AUTHTOKEN" "privatekey" "private_key" "passphrase" "api key"))
      (testing key
        (ok (null (redact-attributes policy (list key "v"))))
        (ok (equal (format nil "~a=[REDACTED]" key)
                   (redact-text policy (format nil "~a=v1" key))))))
    (dolist (key '("inputtokens" "max_tokens" "key" "tokenizer" "monkey"))
      (testing key
        (ok (redact-attributes policy (list key "v")))))))

(deftest-parametrize redact-text-keys
    ((text expected)
     ("API key: sk-1" "API key: [REDACTED]")
     ("{\"api key\": \"k\", \"n\": 1}" "{\"api key\": \"[REDACTED]\", \"n\": 1}")
     ("{\"password (old)\": \"k\"}" "{\"password (old)\": \"[REDACTED]\"}")
     ("{\"p\\u0061ssword\": \"k\"}" "{\"p\\u0061ssword\": \"[REDACTED]\"}")
     ("{\"gr\\u00f6sse\": \"k\"}" "{\"gr\\u00f6sse\": \"k\"}")
     ("?api%5Fkey=k1&n=2" "?api%5Fkey=[REDACTED]&n=2")
     ("user[password]=k1&user[name]=bob" "user[password]=[REDACTED]&user[name]=bob")
     ("env['password'] = 'k'" "env['password'] = '[REDACTED]'")
     (":password => \"k\", :n => 1" ":password => \"[REDACTED]\", :n => 1")
     ("**Password**: k" "**Password**: [REDACTED]")
     ("the key: value" "the key: value"))
  (ok (equal expected (redact-text (make-default-redaction-policy) text))))

(deftest-parametrize redact-text-value-ends
    ((text expected)
     ;; an even number of backslashes does not escape the quote
     ("{\"password\":\"a\\\\\",\"n\":1}" "{\"password\":\"[REDACTED]\",\"n\":1}")
     ("{\"password\":\"a\\\\\\\"b\",\"n\":1}" "{\"password\":\"[REDACTED]\",\"n\":1}")
     ;; the same inside a string: \\\\\" ends it, \\\" does not
     ("{\\\"token\\\":\\\"a\\\\\\\\\\\",\\\"n\\\":1}"
      "{\\\"token\\\":\\\"[REDACTED]\\\",\\\"n\\\":1}")
     ("{\\\"token\\\":\\\"a\\\\\\\"b\\\",\\\"n\\\":1}"
      "{\\\"token\\\":\\\"[REDACTED]\\\",\\\"n\\\":1}")
     ;; doubled quotes
     ("password: 'it''s k'" "password: '[REDACTED]'")
     ;; more after the closing quote or bracket
     ("password='it'\\''s k'" "password=[REDACTED]")
     ("password=\"a\"bc" "password=[REDACTED]")
     ("password=[a]bc" "password=[REDACTED]")
     ("Cookie: \"a\"; b=k" "Cookie: [REDACTED]")
     ;; a delimiter ends the value only before another key or the end
     ("password=a,b&c;d" "password=[REDACTED]")
     ("password=a,b, user=bob" "password=[REDACTED], user=bob")
     ("password=a&b&user=bob" "password=[REDACTED]&user=bob")
     ("(password=k)" "(password=[REDACTED])")
     ("\"password\": a,b c" "\"password\": [REDACTED]")
     ("{\"password\": null}" "{\"password\": [REDACTED]}")
     ("{'secrets': ['a]', 'b'], 'n': 1}" "{'secrets': [REDACTED], 'n': 1}")
     ("password=&user=bob" "password=&user=bob"))
  (let ((policy (make-default-redaction-policy)))
    (ok (equal expected (redact-text policy text)))
    (ok (equal expected (redact-text policy (redact-text policy text))) "twice is once")))

(deftest redact-text-values-over-lines
  (testing "the value on the next line"
    (ok (equal (%lines "password:" "  [REDACTED]" "user: bob")
               (%redacted "password:" "  p1" "user: bob")))
    (ok (equal (%lines "password" "  = [REDACTED]" "user: bob")
               (%redacted "password" "  = p1" "user: bob"))))
  (testing "deeper lines belong to the value"
    (ok (equal (%lines "a:" "  password: [REDACTED]" "  user: bob")
               (%redacted "a:" "  password: |" "    p1" "" "    p2" "  user: bob")))
    (ok (equal (%lines "- password: [REDACTED]" "  user: bob")
               (%redacted "- password: p1" "    p2" "  user: bob")))
    (ok (equal (%lines "\"password\": [REDACTED]" "\"user\": bob")
               (%redacted "\"password\": >-" "  p1" "  p2" "\"user\": bob")))
    (ok (equal (%lines "Authorization: [REDACTED]" "Accept: json")
               (%redacted "Authorization: Digest username=\"bob\"," " response=\"f00\""
                          "Accept: json"))))
  (testing "a list at the column of its key"
    (ok (equal (%lines "secrets:" "[REDACTED]" "user: bob")
               (%redacted "secrets:" "- a" "- b" "user: bob"))))
  (testing "a line that ends in a backslash"
    (ok (equal (%lines "password=[REDACTED]" "user=bob")
               (%redacted "password=p1\\" "p2" "user=bob"))))
  (testing "a PEM block"
    (ok (equal (%lines "PRIVATE_KEY=[REDACTED]" "user=bob")
               (%redacted "PRIVATE_KEY=-----BEGIN PRIVATE KEY-----" "MIIB"
                          "-----END PRIVATE KEY-----" "user=bob")))
    (ok (equal "private_key: [REDACTED]"
               (%redacted "private_key: -----BEGIN PRIVATE KEY-----" "MIIB" "cut"))))
  (testing "a quoted value over lines"
    (ok (equal (%lines "password=\"[REDACTED]\"" "user=bob")
               (%redacted "password=\"p1" "p2\"" "user=bob")))))

(deftest-parametrize redact-text-urls
    ((text expected)
     ("see postgres://bob:hunter2@db:5432/x?y=1" "see postgres://bob:[REDACTED]@db:5432/x?y=1")
     ("https://ghp_1@github.com/x" "https://[REDACTED]@github.com/x")
     ("redis://:k@h, redis://u:k@h" "redis://:[REDACTED]@h, redis://u:[REDACTED]@h")
     ("amqp://u:a@b@h/" "amqp://u:[REDACTED]@h/")
     ("amqp://u:a/b#c@h/ amqp://u:a@b/c@h/" "amqp://u:[REDACTED]@h/ amqp://u:[REDACTED]@h/")
     ("{\"u\":\"http:\\/\\/u:k@h\\/x\"}" "{\"u\":\"http:\\/\\/u:[REDACTED]@h\\/x\"}")
     ("http://localhost:8080/@vite/client" "http://localhost:8080/@vite/client")
     ("https://x.org/a?m=bob@x.org" "https://x.org/a?m=bob@x.org")
     ("http://[::1]:80/@a" "http://[::1]:80/@a")
     ("https://x.org/?token=k&n=1" "https://x.org/?token=[REDACTED]&n=1"))
  (ok (equal expected (redact-text (make-default-redaction-policy) text))))

;; every key spelling, separator, value and rest of the text: the parts S1, S2
;; and S3 of the value never stay
(deftest redact-text-leaves-no-part-of-a-value
  (let ((policy (make-default-redaction-policy))
        (leaks '()))
    (dolist (key '("password" "\"password\"" "'api_key'" "apikey" "\\\"token\\\"" "x[secret]"
                   "API key" "  password" "- password"))
      (dolist (separator '("=" ":" ": " " = " " : " ":~%  " "~%: " "=>" " := "))
        (dolist (value '("S1" "\"S1\"" "\\\"S1\\\"" "S1,S2" "S1&S2" "S1;S2;S3" "\"S1\"S2"
                         "'S1'\"S2\"" "'S1''S2'" "\"S1\\\"S2\"" "\"S1\\\\\"" "[S1, S2]"
                         "{S1}S2" "S1 S2" "S1}S2" "S1 \"S2\"" "'S1 S2" "\"S1\" \"S2\""
                         "[\"S1\",\"S2\"]" "|~%      S1~%      S2" "S1~%      S2"
                         "Digest a=\"S1\", b=\"S2\"" "\"\"\"S1\"S2\"\"\"" "https://u:S1@h"
                         "'S1'\\''S2'"))
          (dolist (rest '("" ", \"n\": 1}" "&n=1" "~%user: bob" " end"))
            (let* ((text (concatenate 'string key (format nil separator) (format nil value)
                                      (format nil rest)))
                   (redacted (redact-text policy text)))
              (when (some (lambda (part) (search part redacted)) '("S1" "S2" "S3"))
                (push (list text redacted) leaks)))))))
    (ok (null leaks))))

(deftest redact-text-is-linear
  ;; each of these made a scan start over at every character
  (let ((policy (make-default-redaction-policy)))
    (dolist (unit '("," "\\" "\\\"" "password=," "a://b:c/" "password " "\"password\" " "["))
      (let ((text (with-output-to-string (out)
                    (write-string "password=" out)
                    (loop repeat (floor 200000 (length unit)) do (write-string unit out))
                    (write-string "x" out)))
            (start (get-internal-real-time)))
        (redact-text policy text)
        (redact-text policy (subseq text 9))
        (ok (< (- (get-internal-real-time) start) (* 10 internal-time-units-per-second))
            unit)))))

(deftest exception-message-is-optional
  (flet ((event-attributes ()
           (let ((*telemetry-backend* (make-recording-telemetry-backend)))
             (handler-case (with-span ("s") (error "echo of the prompt"))
               (error () nil))
             (telemetry-event-attributes
              (first (telemetry-span-events
                      (first (recorded-spans *telemetry-backend*))))))))
    (ok (equal "echo of the prompt" (%attr (event-attributes) "exception.message")))
    (let* ((*record-exception-messages* nil)
           (attributes (event-attributes)))
      (ok (null (%attr attributes "exception.message")))
      (ok (equal "SIMPLE-ERROR" (%attr attributes "exception.type"))))))

(deftest exception-message-is-redacted
  (flet ((message (backend)
           (let ((*telemetry-backend* backend))
             (handler-case (with-span ("s") (error "login failed: password=p1"))
               (error () nil))
             (%attr (telemetry-event-attributes
                     (first (telemetry-span-events (first (recorded-spans backend)))))
                    "exception.message"))))
    (ok (equal "login failed: password=p1" (message (make-recording-telemetry-backend)))
        "no policy")
    (let ((*redaction-policy* (make-default-redaction-policy)))
      (ok (equal "login failed: password=[REDACTED]"
                 (message (make-recording-telemetry-backend)))
          "the bound policy"))
    (let ((backend (make-recording-telemetry-backend)))
      (setf (tracer-provider-redaction-policy backend) (make-default-redaction-policy))
      (ok (equal "login failed: password=[REDACTED]" (message backend))
          "the policy of the provider"))))

(deftest gen-ai-usage-names-v0-1-0
  (ok (equal "gen_ai.usage.cache_write.input_tokens"
             +gen-ai-usage-cache-write-input-tokens+))
  (ok (equal "gen_ai.usage.reasoning.output_tokens"
             +gen-ai-usage-reasoning-output-tokens+)))
