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
    (ok (null (car box)) "queued, not posted on the caller's thread")
    (stack-telemetry:flush-telemetry lb)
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
    (stack-telemetry:flush-telemetry lb)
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
    (ok (eq lb (stack-telemetry:flush-telemetry lb)))
    (ok (= 1 (telemetry-backend-otlp/logs:otlp-log-failed-exports lb)))
    (ok (typep seen 'telemetry-backend-otlp:otlp-export-error))))

(defclass refusing-http-backend (http-protocol:http-backend)
  ((sent :initform 0 :accessor sent)))

(defmethod http-protocol:send ((backend refusing-http-backend) client request &key)
  (declare (ignore client request))
  (incf (sent backend))
  (error 'http-protocol:http-connection-error :message "refused"))

(deftest otlp-logs-failed-export-is-not-the-next-record
  (let* ((http-protocol:*http-backend* (make-instance 'refusing-http-backend))
         (lb (telemetry-backend-otlp/logs:make-otlp-log-backend
              :on-error #'identity :export-interval nil))
         (log-protocol:*log-backend* lb))
    (log-protocol:log-error "boom")
    (loop repeat 3 do (stack-telemetry:flush-telemetry lb))
    (ok (= 1 (sent http-protocol:*http-backend*)))))

(deftest otlp-logs-resource-attributes
  (let* ((box (list nil))
         (lb (telemetry-backend-otlp/logs:make-otlp-log-backend
              :service-name "svc" :service-version "1.2.3"
              :request-fn (%capture-fn box))))
    (log-protocol:backend-log lb :info "app" "x" :fields '())
    (stack-telemetry:flush-telemetry lb)
    (let ((attrs (%ht-get (elt (%ht-get (fourth (car box)) "resourceLogs") 0)
                          "resource" "attributes")))
      (ok (equal "svc" (%resource-value attrs "service.name")))
      (ok (equal "1.2.3" (%resource-value attrs "service.version")))
      (ok (%resource-value attrs "process.pid")))))

;;; #5: records are queued and exported in batches off the caller's thread.

(defun %log-collector (&key (delay 0))
  "→ (values request-fn bodies-fn). REQUEST-FN sleeps DELAY, keeps /v1/logs bodies."
  (let ((lock (bt:make-lock "logs"))
        (bodies '()))
    (values
     (lambda (method url &key headers content)
       (declare (ignore method headers))
       (when (plusp delay) (sleep delay))
       (when (search "/v1/logs" url)
         (bt:with-lock-held (lock)
           (push (stack-json:decode content) bodies)))
       (values 200 "{}"))
     (lambda () (bt:with-lock-held (lock) (reverse bodies))))))

(defun %log-bodies (bodies)
  "Message strings of every record in BODIES, in order."
  (loop for body in bodies
        append (loop for rl across (%ht-get body "resourceLogs")
                     append (loop for sl across (%ht-get rl "scopeLogs")
                                  append (map 'list (lambda (r) (%ht-get r "body" "stringValue"))
                                              (%ht-get sl "logRecords"))))))

(deftest otlp-logs-batched-from-threads
  (multiple-value-bind (request-fn bodies-fn) (%log-collector)
    (let ((lb (telemetry-backend-otlp/logs:make-otlp-log-backend
               :max-batch 100 :max-queue 10000 :export-interval 0.1
               :request-fn request-fn)))
      (mapc #'bt:join-thread
            (loop for k below 8
                  collect (let ((k k))
                            (bt:make-thread
                             (lambda ()
                               (dotimes (i 500)
                                 (log-protocol:backend-log
                                  lb :info "app" (format nil "~d/~d" k i) :fields '())))))))
      (telemetry-backend-otlp:shutdown-otlp-telemetry lb)
      (let ((msgs (%log-bodies (funcall bodies-fn))))
        (ok (= 4000 (length msgs)) "every record exported")
        (ok (= 4000 (length (remove-duplicates msgs :test #'equal))) "none twice")
        (ok (<= (length (funcall bodies-fn)) 400) "batched, not one post per record")
        (ok (= 0 (telemetry-backend-otlp/logs:otlp-log-dropped-records lb)))))))

(deftest otlp-logs-slow-collector-does-not-block-caller
  (multiple-value-bind (request-fn bodies-fn) (%log-collector :delay 0.5)
    (let* ((lb (telemetry-backend-otlp/logs:make-otlp-log-backend
                :max-batch 5 :export-interval 0.05 :request-fn request-fn))
           (start (get-internal-real-time)))
      (dotimes (i 20)
        (log-protocol:backend-log lb :info "app" (format nil "m~d" i) :fields '()))
      (let ((secs (/ (- (get-internal-real-time) start)
                     internal-time-units-per-second)))
        (ok (< secs 0.4) (format nil "20 calls took ~,3fs" secs)))
      (telemetry-backend-otlp:shutdown-otlp-telemetry lb)
      (ok (= 20 (length (%log-bodies (funcall bodies-fn))))))))

(deftest otlp-logs-bounded-queue-drops-and-counts
  (multiple-value-bind (request-fn bodies-fn) (%log-collector)
    (let ((lb (telemetry-backend-otlp/logs:make-otlp-log-backend
               :export-interval nil :max-batch 1000 :max-queue 10
               :request-fn request-fn)))
      (dotimes (i 15)
        (log-protocol:backend-log lb :info "app" "q" :fields '()))
      (ok (= 5 (telemetry-backend-otlp/logs:otlp-log-dropped-records lb)))
      (ok (null (funcall bodies-fn)) "nothing sent before flush")
      (stack-telemetry:flush-telemetry lb)
      (ok (= 1 (length (funcall bodies-fn))))
      (ok (= 10 (length (%log-bodies (funcall bodies-fn))))))))

(deftest otlp-logs-flush-errorp-signals
  (let ((lb (telemetry-backend-otlp/logs:make-otlp-log-backend
             :export-interval nil :on-error (constantly nil)
             :request-fn (lambda (&rest _)
                           (declare (ignore _))
                           (values 503 "nope")))))
    (log-protocol:backend-log lb :info "app" "x" :fields '())
    (ok (signals (stack-telemetry:flush-telemetry lb :errorp t)
                 'stack-telemetry:telemetry-error))
    (ok (= 1 (telemetry-backend-otlp/logs:otlp-log-failed-exports lb)))))

(deftest otlp-logs-sync-mode-posts-per-call
  (let* ((box (list nil))
         (lb (telemetry-backend-otlp/logs:make-otlp-log-backend
              :export-interval nil :max-batch 1 :request-fn (%capture-fn box))))
    (log-protocol:backend-log lb :info "app" "now" :fields '())
    (ok (car box) "max-batch 1 + no worker = old per-call post")))
