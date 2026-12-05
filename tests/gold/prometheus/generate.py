"""Gold files for telemetry-protocol Prometheus exposition (#5).

Run from the repo root:
  uv run --with prometheus-client python tests/gold/prometheus/generate.py

Mirrors %PROM-SCENARIO in tests/prometheus-test.lisp. Keep them in step.
"""
import importlib.metadata
import pathlib

import prometheus_client
from prometheus_client import CollectorRegistry, Counter, Gauge, Histogram, generate_latest
from prometheus_client.openmetrics.exposition import generate_latest as generate_openmetrics

HERE = pathlib.Path(__file__).resolve().parent

prometheus_client.disable_created_metrics()
r = CollectorRegistry()

# "http.requests" counter, attributes (:method "get" "code" 200)
req = Counter("http_requests", "Requests served.", ["method", "code"], registry=r)
# "queue_depth" gauge
q = Gauge("queue_depth", "Items waiting.\nBackslash \\ here.", ["queue"], registry=r)
# "request.duration" histogram, unit "s"
dur = Histogram("request_duration", "Request latency.", ["route"], unit="seconds",
                buckets=(0.1, 0.5, 1.0, 2.5), registry=r)
# "active_sessions" up-down-counter
act = Gauge("active_sessions", "Open sessions.", registry=r)
# "payload" counter, unit "By"
pay = Counter("payload", "Payload size.", unit="bytes", registry=r)

req.labels("get", "200").inc(3)
req.labels("post", "500").inc(1)
req.labels("get", "200").inc(2)
q.labels('a"b\\c\nd').set(7)
q.labels("plain").set(12345678)
for v in (0.0625, 0.25, 0.25, 2, 7):
    dur.labels("/").observe(v)
act.inc(3)
act.dec(1)
pay.inc(1024)


def write(name, data):
    with open(HERE / name, "w", newline="\n", encoding="utf-8") as f:
        f.write(data)


write("text-0.0.4.txt", generate_latest(r).decode("utf-8"))
write("openmetrics.txt", generate_openmetrics(r).decode("utf-8"))
write("VERSION", "prometheus-client " + importlib.metadata.version("prometheus-client") + "\n")
