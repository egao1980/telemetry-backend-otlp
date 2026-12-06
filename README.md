# telemetry-backend-otlp

[OTLP/HTTP](https://opentelemetry.io/docs/specs/otlp/#otlphttp) JSON exporter for [`telemetry-protocol`](https://github.com/egao1980/telemetry-protocol). Not the protocol — product backends stay in their own repos.

`POST {endpoint}/v1/traces` (`application/json`). Default endpoint `http://127.0.0.1:4318`. gRPC/protobuf is a later backend if ever.

Transport is `http-protocol` — bind [`http-backend-async`](https://github.com/egao1980/http-backend-async) × [`event-backend-libuv`](https://github.com/egao1980/event-backend-libuv). Dexador is maintenance.

```lisp
(asdf:load-system "telemetry-backend-otlp")
(asdf:load-system "event-backend-libuv")
(asdf:load-system "http-backend-async")

(setf http-backend-async:*event-backend-maker*
      #'event-backend-libuv:make-libuv-backend)
(setf http-protocol:*http-backend*
      (http-backend-async:make-async-backend))

(stack-telemetry-otlp:use-otlp-telemetry :service-name "demo")
(stack-telemetry:with-span ("chat" :kind :client) nil)
(stack-telemetry:flush-telemetry stack-telemetry:*telemetry-backend*)
```

Env (when initargs omitted): `OTEL_EXPORTER_OTLP_TRACES_ENDPOINT` / `OTEL_EXPORTER_OTLP_ENDPOINT` / `OTEL_SERVICE_NAME` / `OTEL_EXPORTER_OTLP_HEADERS` (`k=v,k2=v2`) / `OTEL_RESOURCE_ATTRIBUTES` / `OTEL_BSP_SCHEDULE_DELAY` / `OTEL_BSP_MAX_QUEUE_SIZE` / `OTEL_BSP_MAX_EXPORT_BATCH_SIZE` / `OTEL_EXPORTER_OTLP_METRICS_TEMPORALITY_PREFERENCE`.

## Export (0.3.0)

- Thread-safe: spans and metrics can come from any thread.
- A worker thread exports every `:export-interval` seconds (default 5), sooner when `:max-batch` spans (64) are waiting. `:export-interval nil` = no worker: a full batch exports on the caller's thread.
- Failed exports never reach the caller. They are counted (`otlp-failed-exports`, `otlp-last-error`, an `otlp-export-error`) and passed to `:on-error` (default: one line on `*error-output*`). `(flush-telemetry b :errorp t)` signals the first failure.
- Bounded: `:max-queue` spans (2048), `:max-series` metric series (2000); overflow is dropped and counted (`otlp-dropped-spans`, `otlp-dropped-points`).
- `(shutdown-otlp-telemetry b)` stops the worker and exports what is left. `use-otlp-telemetry` shuts down the OTLP backend it replaces.
- The worker uses `:http-backend`, else the `*http-backend*` current when it starts. With http-backend-async, set `*event-backend-maker*` (as above), not a shared global `*event-loop*`: each export makes its own loop.

Metrics are aggregated per instrument and attribute set: counters and up-down counters summed, gauges last value, histograms bucketed (instrument boundaries, else the OTel defaults) with count/sum/min/max. Temporality `:cumulative` (default) or `:delta` (counters and histograms; up-down counters stay cumulative). Only series recorded since the last export are sent. `encode-otlp-metrics` still encodes raw records one point each.

Resource: `service.name`, `service.version` (`:service-version`), `host.name`, `process.pid`, `process.runtime.*`, `telemetry.sdk.*`, then `OTEL_RESOURCE_ATTRIBUTES`, then `:resource-attributes` (plist or alist). `:service-name` / `OTEL_SERVICE_NAME` win for `service.name`.

Logs (`telemetry-backend-otlp/logs`, 0.4.0): same resource; trace/span ids from fields, `log-protocol:*log-context*`, else the current telemetry span.

- `backend-log` encodes the record on the caller's thread and queues it; a worker posts batches to `/v1/logs` (same queue/worker as spans).
- `:export-interval` (1 s, `OTEL_BLRP_SCHEDULE_DELAY` ms), `:max-batch` (512, `OTEL_BLRP_MAX_EXPORT_BATCH_SIZE`), `:max-queue` (2048, `OTEL_BLRP_MAX_QUEUE_SIZE`), `:http-backend`.
- Full queue: record dropped and counted (`otlp-log-dropped-records`). Failed posts: `otlp-log-failed-exports`, `otlp-log-last-error`, `:on-error`; never signalled.
- `flush-telemetry` / `shutdown-otlp-telemetry` work on the log backend too.
- Old per-call POST on the caller's thread: `:export-interval nil :max-batch 1`.

Tests use an injected `request-fn` and a loopback receiver (Hunchentoot on 127.0.0.1, client http-backend-async × libuv).

CI needs published `telemetry-protocol` on GHCR.

Part of [cl-stack](https://github.com/egao1980/cl-stack).

## License

MIT — see [LICENSE](LICENSE).
