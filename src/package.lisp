(defpackage #:telemetry-backend-otlp
  (:use #:cl #:telemetry-protocol)
  (:nicknames #:stack-telemetry-otlp)
  (:export
   #:otlp-telemetry-backend
   #:otlp-batch-exporter
   #:make-otlp-telemetry-backend
   #:use-otlp-telemetry
   #:shutdown-otlp-telemetry
   #:otlp-endpoint
   #:otlp-service-name
   #:otlp-resource-attributes
   #:compute-resource-attributes
   #:otlp-export-interval
   #:otlp-temporality
   #:otlp-dropped-spans
   #:otlp-dropped-points
   #:otlp-failed-exports
   #:otlp-last-error
   #:otlp-export-error
   #:otlp-export-error-signal
   #:otlp-export-error-status
   #:otlp-export-error-cause
   #:report-export-error
   #:post-otlp-json
   #:encode-otlp-metrics
   #:+default-otlp-endpoint+))
