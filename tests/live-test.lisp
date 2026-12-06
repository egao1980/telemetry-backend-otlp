(in-package #:telemetry-backend-otlp/tests)

;;; Loopback OTLP/HTTP receiver: Hunchentoot on 127.0.0.1, client
;;; http-backend-async × event-backend-libuv. No Docker, no network.

(defun %free-port ()
  (let* ((sock (usocket:socket-listen "127.0.0.1" 0 :reuseaddress t))
         (port (usocket:get-local-port sock)))
    (usocket:socket-close sock)
    port))

(defun %receiver ()
  "→ (values clack-app requests-fn). REQUESTS-FN → ((path . decoded-json) …)."
  (let ((lock (bt:make-lock "receiver"))
        (got '()))
    (values
     (lambda (env)
       (let* ((len (or (getf env :content-length) 0))
              (buf (make-array len :element-type '(unsigned-byte 8))))
         (read-sequence buf (getf env :raw-body))
         (bt:with-lock-held (lock)
           (push (cons (getf env :path-info)
                       (stack-json:decode
                        (babel:octets-to-string buf :encoding :utf-8)))
                 got))
         '(200 (:content-type "application/json") ("{}"))))
     (lambda () (bt:with-lock-held (lock) (reverse got))))))

(defmacro with-loopback-collector ((endpoint requests-fn) &body body)
  "Run BODY with ENDPOINT bound to a live receiver and *HTTP-BACKEND* set to
http-backend-async × libuv (globally, as an app would: the exporter worker
makes its own loop per request)."
  (let ((app (gensym "APP")) (port (gensym "PORT")) (s (gensym "S")))
    `(multiple-value-bind (,app ,requests-fn) (%receiver)
       (http-server-backend-hunchentoot:use-hunchentoot-backend)
       (setf http-backend-async:*event-backend-maker*
             #'event-backend-libuv:make-libuv-backend
             http-protocol:*http-backend* (http-backend-async:make-async-backend))
       (let ((,port (%free-port)))
         (http-server-protocol:with-server (,s ,app :host "127.0.0.1" :port ,port)
           ,s
           (sleep 0.2)
           (let ((,endpoint (format nil "http://127.0.0.1:~a" ,port)))
             ,@body))))))

(defun %wait-for (fn &key (tries 100))
  (loop repeat tries
        thereis (funcall fn)
        do (sleep 0.05)))

(defun %paths (requests)
  (mapcar #'car requests))

(deftest otlp-live-traces-metrics-logs-arrive
  (with-loopback-collector (endpoint requests)
    (let ((b (telemetry-backend-otlp:make-otlp-telemetry-backend
              :endpoint endpoint :service-name "live"
              :export-interval 0.1))
          (lb (telemetry-backend-otlp/logs:make-otlp-log-backend
               :endpoint endpoint :service-name "live"))
          (trace-id nil))
      (unwind-protect
           (let ((stack-telemetry:*telemetry-backend* b))
             (stack-telemetry:with-span ("invoke_agent")
               (setf trace-id stack-telemetry:*current-trace-id*)
               (stack-telemetry:with-span ("chat" :kind :client) nil)
               (stack-telemetry:record-metric b "tokens" 7)
               (log-protocol:backend-log lb :info "app" "hello" :fields '())))
        (telemetry-backend-otlp:shutdown-otlp-telemetry b)
        (telemetry-backend-otlp:shutdown-otlp-telemetry lb))
      (ok (%wait-for (lambda ()
                       (subsetp '("/v1/traces" "/v1/metrics" "/v1/logs")
                                (%paths (funcall requests)) :test #'equal)))
          "traces, metrics and logs reached the receiver")
      (let* ((reqs (funcall requests))
             (spans (loop for (path . body) in reqs
                          when (equal path "/v1/traces")
                            append (coerce (%ht-get (elt (%ht-get (elt (%ht-get body "resourceSpans") 0)
                                                                  "scopeSpans") 0)
                                                    "spans")
                                           'list)))
             (log (cdr (assoc "/v1/logs" reqs :test #'equal)))
             (rec (elt (%ht-get (elt (%ht-get (elt (%ht-get log "resourceLogs") 0)
                                              "scopeLogs") 0)
                                "logRecords") 0)))
        (ok (= 2 (length spans)))
        (ok (every (lambda (s) (equal trace-id (gethash "traceId" s))) spans))
        (ok (equal trace-id (gethash "traceId" rec)) "log links to the trace")
        (ok (= 0 (telemetry-backend-otlp:otlp-failed-exports b)))))))

(deftest otlp-live-concurrent-spans-all-arrive
  (with-loopback-collector (endpoint requests)
    (let ((b (telemetry-backend-otlp:make-otlp-telemetry-backend
              :endpoint endpoint :max-batch 50 :max-queue 5000
              :export-interval 0.1)))
      (%end-spans-on-threads b 4 250)
      (telemetry-backend-otlp:shutdown-otlp-telemetry b)
      (let ((ids (loop for (path . body) in (funcall requests)
                       when (equal path "/v1/traces")
                         append (map 'list #'%span-key
                                     (%ht-get (elt (%ht-get (elt (%ht-get body "resourceSpans") 0)
                                                            "scopeSpans") 0)
                                              "spans")))))
        (ok (= 1000 (length ids)))
        (ok (= 1000 (length (remove-duplicates ids :test #'equal))))
        (ok (= 0 (telemetry-backend-otlp:otlp-failed-exports b)))))))

(deftest otlp-live-collector-down-is-quiet
  (setf http-backend-async:*event-backend-maker*
        #'event-backend-libuv:make-libuv-backend
        http-protocol:*http-backend* (http-backend-async:make-async-backend))
  (let* ((port (%free-port))
         (errors '())
         (b (telemetry-backend-otlp:make-otlp-telemetry-backend
             :endpoint (format nil "http://127.0.0.1:~a" port)
             :max-batch 1 :export-interval 0.1
             :on-error (lambda (c) (push c errors)))))
    (ok (eq :done (let ((stack-telemetry:*telemetry-backend* b))
                    (stack-telemetry:with-span ("x") nil)
                    :done))
        "no condition reaches the span's code")
    (telemetry-backend-otlp:shutdown-otlp-telemetry b)
    (ok (<= 1 (telemetry-backend-otlp:otlp-failed-exports b)))
    (ok (typep (first errors) 'telemetry-backend-otlp:otlp-export-error))))
