(defpackage #:telemetry-backend-otlp/logs
  (:use #:cl #:telemetry-protocol #:telemetry-backend-otlp)
  (:export #:otlp-log-backend
           #:make-otlp-log-backend
           #:encode-otlp-logs
           #:otlp-log-failed-exports
           #:otlp-log-last-error
           #:otlp-log-dropped-records))

(in-package #:telemetry-backend-otlp/logs)

(defclass otlp-log-backend (otlp-batch-exporter log-protocol:log-backend)
  ;; Same slots as the span exporter (queue, worker, counters); log names.
  ((telemetry-backend-otlp::endpoint :accessor otlp-log-endpoint)
   (telemetry-backend-otlp::headers :accessor otlp-log-headers)
   (telemetry-backend-otlp::service-name :accessor otlp-log-service-name)
   (telemetry-backend-otlp::resource-attributes
    :accessor otlp-log-resource-attributes)
   (telemetry-backend-otlp::request-fn :accessor otlp-log-request-fn)
   (telemetry-backend-otlp::on-error :accessor otlp-log-on-error)
   (telemetry-backend-otlp::dropped :accessor otlp-log-dropped-records)
   (telemetry-backend-otlp::failed-exports :accessor otlp-log-failed-exports)
   (telemetry-backend-otlp::last-error :accessor otlp-log-last-error))
  (:documentation "OTLP/HTTP JSON log exporter. BACKEND-LOG encodes the record
on the caller's thread and queues it; a worker posts batches to /v1/logs.
FLUSH-TELEMETRY and SHUTDOWN-OTLP-TELEMETRY work as for spans."))

(defun %env-number (name)
  (telemetry-backend-otlp::%env-number name))

(defun make-otlp-log-backend (&key endpoint headers service-name service-version
                                resource-attributes request-fn http-backend
                                max-batch max-queue
                                (export-interval nil interval-p)
                                (on-error #'report-export-error))
  "Batching OTLP log exporter. Initargs win over OTEL_* env
(OTEL_BLRP_SCHEDULE_DELAY ms, default 1 s; OTEL_BLRP_MAX_QUEUE_SIZE, 2048;
OTEL_BLRP_MAX_EXPORT_BATCH_SIZE, 512). :EXPORT-INTERVAL NIL :MAX-BATCH 1 =
the pre-0.4 behaviour: one POST per call on the caller's thread."
  (let ((resource (compute-resource-attributes
                   :service-name service-name
                   :service-version service-version
                   :resource-attributes resource-attributes)))
    (make-instance 'otlp-log-backend
                   :endpoint (telemetry-backend-otlp::%logs-url
                              (or endpoint
                                  (telemetry-backend-otlp::%env
                                   "OTEL_EXPORTER_OTLP_LOGS_ENDPOINT")
                                  (telemetry-backend-otlp::%env
                                   "OTEL_EXPORTER_OTLP_ENDPOINT")
                                  +default-otlp-endpoint+))
                   :headers (or headers
                                (telemetry-backend-otlp::%parse-headers
                                 (telemetry-backend-otlp::%env
                                  "OTEL_EXPORTER_OTLP_HEADERS")))
                   :service-name (telemetry-backend-otlp::%getf-string
                                  resource "service.name")
                   :resource-attributes resource
                   :request-fn request-fn
                   :http-backend http-backend
                   :max-batch (or max-batch
                                  (%env-number "OTEL_BLRP_MAX_EXPORT_BATCH_SIZE")
                                  512)
                   :max-queue (or max-queue
                                  (%env-number "OTEL_BLRP_MAX_QUEUE_SIZE")
                                  2048)
                   :export-interval (if interval-p
                                        export-interval
                                        (let ((ms (%env-number "OTEL_BLRP_SCHEDULE_DELAY")))
                                          (if ms (/ ms 1000) 1)))
                   :on-error on-error)))

(defun %plist-get (plist key)
  (or (getf plist key)
      (loop for (k v) on plist by #'cddr
            when (and k (string-equal (string k) (string key)))
              return v)))

(defun %context-id (fields key)
  "KEY from FIELDS, then *LOG-CONTEXT*, then the current telemetry span."
  (or (%plist-get fields key)
      (%plist-get log-protocol:*log-context* key)
      (let ((span *current-span*))
        (and span
             (ecase key
               (:trace-id (telemetry-span-trace-id span))
               (:span-id (telemetry-span-id span)))))))

(defun %severity-number (level)
  (ecase level
    (:trace 1)
    (:debug 5)
    (:info 9)
    (:warn 13)
    (:error 17)
    (:fatal 21)))

(defun %log-attributes (logger-name fields)
  (telemetry-backend-otlp::%attrs
   (append (list "logger" logger-name)
           (loop for (k v) on fields by #'cddr
                 unless (and k (member (string-downcase (string k))
                                       '("trace-id" "span-id" "trace_id" "span_id")
                                       :test #'string=))
                   collect k and collect v))))

(defun %encode-log-record (level logger-name message fields)
  (let ((trace-id (%context-id fields :trace-id))
        (span-id (%context-id fields :span-id)))
    (telemetry-backend-otlp::%ht
     "timeUnixNano" (telemetry-backend-otlp::%ns-string (telemetry-unix-nano))
     "severityNumber" (%severity-number level)
     "severityText" (string-upcase (symbol-name level))
     "body" (telemetry-backend-otlp::%ht "stringValue" (or message ""))
     "attributes" (%log-attributes logger-name fields)
     "traceId" (or trace-id :omit)
     "spanId" (or span-id :omit))))

(defun %logs-payload (backend records)
  (telemetry-backend-otlp::%ht
   "resourceLogs"
   (vector
    (telemetry-backend-otlp::%ht
     "resource" (telemetry-backend-otlp::%resource-ht
                 (or (otlp-log-resource-attributes backend)
                     (otlp-log-service-name backend)))
     "scopeLogs"
     (vector
      (telemetry-backend-otlp::%ht
       "scope" (telemetry-backend-otlp::%scope-ht)
       "logRecords" (coerce records 'vector)))))))

(defun encode-otlp-logs (backend level logger-name message &key fields)
  "Hash-table OTLP/HTTP JSON logs payload (resourceLogs / scopeLogs), one record."
  (%logs-payload backend
                 (list (%encode-log-record level logger-name message (or fields '())))))

(defmethod log-protocol:backend-log ((backend otlp-log-backend) level logger-name
                                     message &key fields layout format)
  "Encode the record here (time, trace/span ids from this thread) and queue it.
Full queue: dropped and counted. Never signals, never waits on the collector
(unless :EXPORT-INTERVAL is NIL and the batch is full)."
  (declare (ignore layout format))
  (telemetry-backend-otlp::%enqueue
   backend (%encode-log-record level logger-name message (or fields '())))
  backend)

(defmethod telemetry-backend-otlp::%drain ((backend otlp-log-backend))
  (let ((records (nreverse (telemetry-backend-otlp::%pending backend))))
    (setf (telemetry-backend-otlp::%pending backend) nil
          (telemetry-backend-otlp::%pending-count backend) 0)
    records))

(defmethod telemetry-backend-otlp::%export-batch ((backend otlp-log-backend) records)
  "POST RECORDS in MAX-BATCH chunks. → first failure or NIL."
  (let ((first-error nil)
        (n (max 1 (telemetry-backend-otlp::otlp-max-batch backend))))
    (loop while records
          do (let ((chunk (loop repeat n while records collect (pop records))))
               (setf first-error
                     (or first-error
                         (telemetry-backend-otlp::%export-json
                          backend (otlp-log-endpoint backend)
                          (%logs-payload backend chunk) "logs")))))
    first-error))
