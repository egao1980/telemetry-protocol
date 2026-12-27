(defsystem "telemetry-protocol"
  :version "0.9.0"
  :description "CLOS telemetry protocol (traces/spans + metrics instruments) for cl-stack"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "concurrency-protocol" "0.1.0")
               (:version "datetime-protocol" "0.7.1")
               (:version "encoding-protocol" "0.26.0")
               (:version "redaction-protocol" "0.1.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "types")
               (:file "trace-context")
               (:file "protocol")
               (:file "inject")
               (:file "recording")
               (:file "prometheus")
               (:file "sbcl-gc" :if-feature :sbcl))
  :in-order-to ((test-op (test-op "telemetry-protocol/tests"))))

(defsystem "telemetry-protocol/tests"
  :depends-on ("telemetry-protocol" "secrets-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "protocol-test")
               (:file "ids-test")
               (:file "prometheus-test")
               (:file "trace-context-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
