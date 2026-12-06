(in-package #:telemetry-backend-otlp/tests)

(deftest otlp-logs-include-trace-id
  (let* ((box (list nil))
         (lb (telemetry-backend-otlp/logs:make-otlp-log-backend
              :endpoint "http://collector.invalid"
              :service-name "unit-test"
              :request-fn (%capture-fn box)))
         (trace-id "0123456789abcdef0123456789abcdef")
         (span-id "0123456789abcdef"))
    (let ((log-protocol:*log-context* (list :trace-id trace-id :span-id span-id)))
      (log-protocol:backend-log lb :info "app" "hello" :fields '()))
    (ok (car box))
    (destructuring-bind (method url headers body) (car box)
      (ok (eq :post method))
      (ok (equal "http://collector.invalid/v1/logs" url))
      (ok (equal "application/json" (cdr (assoc "content-type" headers :test #'equal))))
      (let* ((rl (elt (%ht-get body "resourceLogs") 0))
             (rec (elt (%ht-get (elt (%ht-get rl "scopeLogs") 0) "logRecords") 0)))
        (ok (equal "hello" (%ht-get rec "body" "stringValue")))
        (ok (equal "INFO" (gethash "severityText" rec)))
        (ok (= 9 (gethash "severityNumber" rec)))
        (ok (equal trace-id (gethash "traceId" rec)))
        (ok (equal span-id (gethash "spanId" rec)))))))

(deftest otlp-logs-take-ids-from-current-span
  (let* ((box (list nil))
         (lb (telemetry-backend-otlp/logs:make-otlp-log-backend
              :request-fn (%capture-fn box)))
         (tb (stack-telemetry:make-recording-telemetry-backend))
         (span nil))
    (let ((stack-telemetry:*telemetry-backend* tb)
          (log-protocol:*log-context* nil))
      (stack-telemetry:with-span ("op")
        (setf span stack-telemetry:*current-span*)
        (log-protocol:backend-log lb :info "app" "inside" :fields '())))
    (let ((rec (elt (%ht-get (elt (%ht-get (elt (%ht-get (fourth (car box))
                                                         "resourceLogs") 0)
                                           "scopeLogs") 0)
                             "logRecords") 0)))
      (ok (equal (stack-telemetry:telemetry-span-trace-id span)
                 (gethash "traceId" rec)))
      (ok (equal (stack-telemetry:telemetry-span-id span)
                 (gethash "spanId" rec))))))

(deftest otlp-logs-export-error-does-not-reach-caller
  (let* ((seen nil)
         (lb (telemetry-backend-otlp/logs:make-otlp-log-backend
              :on-error (lambda (c) (setf seen c))
              :request-fn (lambda (&rest _)
                            (declare (ignore _))
                            (error "connection refused")))))
    (ok (eq lb (log-protocol:backend-log lb :error "app" "boom" :fields '())))
    (ok (= 1 (telemetry-backend-otlp/logs:otlp-log-failed-exports lb)))
    (ok (typep seen 'telemetry-backend-otlp:otlp-export-error))))

(deftest otlp-logs-resource-attributes
  (let* ((box (list nil))
         (lb (telemetry-backend-otlp/logs:make-otlp-log-backend
              :service-name "svc" :service-version "1.2.3"
              :request-fn (%capture-fn box))))
    (log-protocol:backend-log lb :info "app" "x" :fields '())
    (let ((attrs (%ht-get (elt (%ht-get (fourth (car box)) "resourceLogs") 0)
                          "resource" "attributes")))
      (ok (equal "svc" (%resource-value attrs "service.name")))
      (ok (equal "1.2.3" (%resource-value attrs "service.version")))
      (ok (%resource-value attrs "process.pid")))))
