(defpackage #:telemetry-backend-otlp/logs
  (:use #:cl #:telemetry-protocol #:telemetry-backend-otlp)
  (:export #:otlp-log-backend
           #:make-otlp-log-backend
           #:encode-otlp-logs
           #:otlp-log-failed-exports
           #:otlp-log-last-error))

(in-package #:telemetry-backend-otlp/logs)

(defclass otlp-log-backend (log-protocol:log-backend)
  ((endpoint :initarg :endpoint :accessor otlp-log-endpoint
             :initform +default-otlp-endpoint+)
   (headers :initarg :headers :accessor otlp-log-headers :initform nil)
   (service-name :initarg :service-name :accessor otlp-log-service-name
                 :initform "unknown_service")
   (resource-attributes :initarg :resource-attributes
                        :accessor otlp-log-resource-attributes :initform nil)
   (request-fn :initarg :request-fn :accessor otlp-log-request-fn :initform nil)
   (on-error :initarg :on-error :accessor otlp-log-on-error
             :initform #'report-export-error)
   (lock :initform (bt:make-lock "otlp logs") :reader %log-lock)
   (failed-exports :initform 0 :accessor otlp-log-failed-exports)
   (last-error :initform nil :accessor otlp-log-last-error)))

(defun make-otlp-log-backend (&key endpoint headers service-name service-version
                                resource-attributes request-fn
                                (on-error #'report-export-error))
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

(defun %logs-payload (backend level logger-name message fields)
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
       "logRecords" (vector (%encode-log-record level logger-name message fields))))))))

(defun encode-otlp-logs (backend level logger-name message &key fields)
  "Hash-table OTLP/HTTP JSON logs payload (resourceLogs / scopeLogs)."
  (%logs-payload backend level logger-name message (or fields '())))

(defmethod log-protocol:backend-log ((backend otlp-log-backend) level logger-name
                                     message &key fields layout format)
  "POST one record. A failed export is counted and passed to ON-ERROR; it
never reaches the logging call."
  (declare (ignore layout format))
  (let ((e (post-otlp-json
            (or (otlp-log-request-fn backend)
                #'telemetry-backend-otlp::%http-request)
            (otlp-log-endpoint backend)
            (append '(("content-type" . "application/json")
                      ("accept" . "application/json"))
                    (otlp-log-headers backend))
            (%logs-payload backend level logger-name message (or fields '()))
            "logs")))
    (when e
      (bt:with-lock-held ((%log-lock backend))
        (incf (otlp-log-failed-exports backend))
        (setf (otlp-log-last-error backend) e))
      (let ((fn (otlp-log-on-error backend)))
        (when fn (funcall fn e)))))
  backend)
