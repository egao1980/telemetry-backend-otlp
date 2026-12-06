(in-package #:telemetry-backend-otlp/tests)

;;; Exporter safety (#4): many threads, failing collector.

(defun %span-key (s)
  "The span's \"seq\" attribute (unique per test span), else its span id.
Span ids are not used to spot duplicates: see telemetry-protocol id issue."
  (let ((a (find "seq" (gethash "attributes" s)
                 :key (lambda (x) (gethash "key" x)) :test #'equal)))
    (if a
        (%ht-get a "value" "stringValue")
        (gethash "spanId" s))))

(defun %span-id-collector ()
  "→ (values request-fn ids-fn). REQUEST-FN records every exported span key."
  (let ((lock (bt:make-lock "ids"))
        (ids '()))
    (values
     (lambda (method url &key headers content)
       (declare (ignore method headers))
       (when (search "/v1/traces" url)
         (let ((body (stack-json:decode content)))
           (loop for rs across (%ht-get body "resourceSpans")
                 do (loop for ss across (%ht-get rs "scopeSpans")
                          do (loop for s across (%ht-get ss "spans")
                                   do (bt:with-lock-held (lock)
                                        (push (%span-key s) ids)))))))
       (values 200 "{}"))
     (lambda () (bt:with-lock-held (lock) (copy-list ids))))))

(defun %end-spans-on-threads (backend nthreads nspans)
  (let ((threads
          (loop for k below nthreads
                collect (let ((k k))
                          (bt:make-thread
                           (lambda ()
                             (let ((stack-telemetry:*telemetry-backend* backend))
                               (dotimes (i nspans)
                                 (stack-telemetry:with-span
                                     ("work" :attributes
                                             (list "seq" (format nil "~d/~d" k i)))
                                   i))))
                           :name "span-producer")))))
    (mapc #'bt:join-thread threads)))

(deftest otlp-concurrent-end-span-loses-nothing
  (multiple-value-bind (request-fn ids-fn) (%span-id-collector)
    (let ((b (telemetry-backend-otlp:make-otlp-telemetry-backend
              :max-batch 16 :max-queue 10000 :request-fn request-fn)))
      (%end-spans-on-threads b 8 1000)
      (telemetry-backend-otlp:shutdown-otlp-telemetry b)
      (ok (= 0 (telemetry-backend-otlp:otlp-dropped-spans b)))
      (let ((ids (funcall ids-fn)))
        (ok (= 8000 (length ids)) "every span exported")
        (ok (= 8000 (length (remove-duplicates ids :test #'equal)))
            "no span exported twice")))))

(deftest otlp-collector-error-does-not-reach-caller
  (let* ((errors '())
         (b (telemetry-backend-otlp:make-otlp-telemetry-backend
             :max-batch 1
             :on-error (lambda (c) (push c errors))
             :request-fn (lambda (&rest _)
                           (declare (ignore _))
                           (values 503 "nope")))))
    (ok (eq :done
            (let ((stack-telemetry:*telemetry-backend* b))
              (stack-telemetry:with-span ("x") nil)
              (stack-telemetry:record-metric b "hits" 1)
              (stack-telemetry:flush-telemetry b)
              :done)))
    (telemetry-backend-otlp:shutdown-otlp-telemetry b)
    (ok (<= 2 (telemetry-backend-otlp:otlp-failed-exports b)))
    (ok (typep (first errors) 'stack-telemetry:telemetry-error))
    (ok (search "503" (princ-to-string
                       (telemetry-backend-otlp:otlp-last-error b))))))

(deftest otlp-request-fn-signal-does-not-reach-caller
  (let ((b (telemetry-backend-otlp:make-otlp-telemetry-backend
            :export-interval nil :max-batch 1
            :on-error (constantly nil)
            :request-fn (lambda (&rest _)
                          (declare (ignore _))
                          (error "connection refused")))))
    (ok (eq :done (let ((stack-telemetry:*telemetry-backend* b))
                    (stack-telemetry:with-span ("x") nil)
                    :done)))
    (ok (= 1 (telemetry-backend-otlp:otlp-failed-exports b)))))

(deftest otlp-flush-errorp-signals
  (let ((b (telemetry-backend-otlp:make-otlp-telemetry-backend
            :export-interval nil
            :on-error (constantly nil)
            :request-fn (lambda (&rest _)
                          (declare (ignore _))
                          (values 503 "nope")))))
    (let ((stack-telemetry:*telemetry-backend* b))
      (stack-telemetry:with-span ("x") nil))
    (ok (signals (stack-telemetry:flush-telemetry b :errorp t)
                 'stack-telemetry:telemetry-error))))

(deftest otlp-bounded-queue-drops-and-counts
  (let* ((posted 0)
         (b (telemetry-backend-otlp:make-otlp-telemetry-backend
             :export-interval nil :max-batch 1000 :max-queue 10
             :request-fn (lambda (&rest _)
                           (declare (ignore _))
                           (incf posted)
                           (values 200 "{}")))))
    (let ((stack-telemetry:*telemetry-backend* b))
      (dotimes (i 15)
        (stack-telemetry:with-span ("q") i)))
    (ok (= 5 (telemetry-backend-otlp:otlp-dropped-spans b)))
    (stack-telemetry:flush-telemetry b)
    (ok (= 1 posted))))

(deftest otlp-timed-export-without-flush
  (multiple-value-bind (request-fn ids-fn) (%span-id-collector)
    (let ((b (telemetry-backend-otlp:make-otlp-telemetry-backend
              :export-interval 0.1 :request-fn request-fn)))
      (unwind-protect
           (progn
             (let ((stack-telemetry:*telemetry-backend* b))
               (stack-telemetry:with-span ("tick") nil))
             (ok (loop repeat 100
                       thereis (= 1 (length (funcall ids-fn)))
                       do (sleep 0.05))
                 "worker exported without flush-telemetry"))
        (telemetry-backend-otlp:shutdown-otlp-telemetry b)))))

(deftest otlp-shutdown-exports-pending
  (multiple-value-bind (request-fn ids-fn) (%span-id-collector)
    (let ((b (telemetry-backend-otlp:make-otlp-telemetry-backend
              :export-interval 60 :request-fn request-fn)))
      (let ((stack-telemetry:*telemetry-backend* b))
        (dotimes (i 3) (stack-telemetry:with-span ("s") i)))
      (telemetry-backend-otlp:shutdown-otlp-telemetry b)
      (ok (= 3 (length (funcall ids-fn)))))))

;;; Resource (#4).

(deftest otlp-resource-attributes
  (let ((old (uiop:getenv "OTEL_RESOURCE_ATTRIBUTES")))
    (unwind-protect
         (progn
           (setf (uiop:getenv "OTEL_RESOURCE_ATTRIBUTES")
                 "deployment.environment=test,team=a%2Cb,service.version=0.0.1")
           (let* ((b (telemetry-backend-otlp:make-otlp-telemetry-backend
                      :service-name "svc"
                      :resource-attributes '("team" "override")))
                  (attrs (gethash "attributes"
                                  (telemetry-backend-otlp::%resource-ht b))))
             (ok (equal "svc" (%resource-value attrs "service.name")))
             (ok (equal "0.0.1" (%resource-value attrs "service.version")))
             (ok (equal "test" (%resource-value attrs "deployment.environment")))
             (ok (equal "override" (%resource-value attrs "team"))
                 "initarg beats env")
             (ok (stringp (%resource-value attrs "host.name")))
             (ok (%resource-value attrs "process.pid"))
             (ok (equal "common-lisp" (%resource-value attrs "telemetry.sdk.language")))
             (ok (= 1 (count "service.name" attrs
                             :key (lambda (x) (gethash "key" x)) :test #'equal)))))
      (setf (uiop:getenv "OTEL_RESOURCE_ATTRIBUTES") (or old "")))))

(deftest otlp-resource-env-decodes-percent
  (let ((old (uiop:getenv "OTEL_RESOURCE_ATTRIBUTES")))
    (unwind-protect
         (progn
           (setf (uiop:getenv "OTEL_RESOURCE_ATTRIBUTES") "team=a%2Cb, k = v ")
           (let ((attrs (gethash "attributes"
                                 (telemetry-backend-otlp::%resource-ht
                                  (telemetry-backend-otlp:make-otlp-telemetry-backend)))))
             (ok (equal "a,b" (%resource-value attrs "team")))
             (ok (equal "v" (%resource-value attrs "k")))))
      (setf (uiop:getenv "OTEL_RESOURCE_ATTRIBUTES") (or old "")))))

(deftest otlp-scope-version-is-system-version
  (ok (equal (asdf:component-version (asdf:find-system "telemetry-backend-otlp"))
             (gethash "version" (telemetry-backend-otlp::%scope-ht)))))

;;; Metric aggregation (#4).

(defun %exported-metrics (box)
  "Metric hash tables from the last /v1/metrics body in BOX."
  (let* ((rm (elt (%ht-get (fourth (car box)) "resourceMetrics") 0)))
    (%ht-get (elt (%ht-get rm "scopeMetrics") 0) "metrics")))

(defun %metric (metrics name)
  (find name metrics :key (lambda (m) (gethash "name" m)) :test #'equal))

(deftest otlp-counter-summed-per-attribute-set
  (let* ((box (list nil))
         (b (telemetry-backend-otlp:make-otlp-telemetry-backend
             :export-interval nil :request-fn (%capture-fn box))))
    (stack-telemetry:record-metric b "hits" 2 :attributes '("route" "/"))
    (stack-telemetry:record-metric b "hits" 3 :attributes '("route" "/"))
    (stack-telemetry:record-metric b "hits" 4 :attributes '("route" "/x"))
    (stack-telemetry:flush-telemetry b)
    (let* ((hits (%metric (%exported-metrics box) "hits"))
           (dps (%ht-get hits "sum" "dataPoints")))
      (ok (= 2 (length dps)) "one point per attribute set")
      (ok (equal '("4" "5")
                 (sort (map 'list (lambda (d) (gethash "asInt" d)) dps) #'string<)))
      (ok (= 2 (%ht-get hits "sum" "aggregationTemporality")) "cumulative")
      (ok (every (lambda (d) (stringp (gethash "startTimeUnixNano" d))) dps)))
    ;; Cumulative: next export carries the running total.
    (stack-telemetry:record-metric b "hits" 1 :attributes '("route" "/"))
    (stack-telemetry:flush-telemetry b)
    (let ((dps (%ht-get (%metric (%exported-metrics box) "hits") "sum" "dataPoints")))
      (ok (= 1 (length dps)) "only touched series")
      (ok (equal "6" (gethash "asInt" (elt dps 0)))))))

(deftest otlp-delta-temporality-resets
  (let* ((box (list nil))
         (b (telemetry-backend-otlp:make-otlp-telemetry-backend
             :export-interval nil :temporality :delta
             :request-fn (%capture-fn box))))
    (stack-telemetry:record-metric b "hits" 2)
    (stack-telemetry:record-metric b "hits" 3)
    (stack-telemetry:flush-telemetry b)
    (let ((hits (%metric (%exported-metrics box) "hits")))
      (ok (= 1 (%ht-get hits "sum" "aggregationTemporality")))
      (ok (equal "5" (gethash "asInt" (elt (%ht-get hits "sum" "dataPoints") 0)))))
    (stack-telemetry:record-metric b "hits" 1)
    (stack-telemetry:flush-telemetry b)
    (ok (equal "1" (gethash "asInt" (elt (%ht-get (%metric (%exported-metrics box) "hits")
                                                  "sum" "dataPoints")
                                         0))))))

(deftest otlp-histogram-bucketed
  (let* ((box (list nil))
         (b (telemetry-backend-otlp:make-otlp-telemetry-backend
             :export-interval nil :request-fn (%capture-fn box)))
         (h (stack-telemetry:get-instrument b "latency" :histogram
                                            :unit "s" :boundaries '(0.5 1.0 5.0))))
    (dolist (v '(0.1 0.7 0.9 2 10))
      (stack-telemetry:record h v))
    (stack-telemetry:flush-telemetry b)
    (let* ((lat (%metric (%exported-metrics box) "latency"))
           (dps (%ht-get lat "histogram" "dataPoints"))
           (dp (elt dps 0)))
      (ok (= 1 (length dps)))
      (ok (equal "5" (gethash "count" dp)))
      (ok (equalp #("1" "2" "1" "1") (gethash "bucketCounts" dp)))
      (ok (< 13.69 (gethash "sum" dp) 13.71))
      (ok (= 2 (%ht-get lat "histogram" "aggregationTemporality"))))))

(deftest otlp-gauge-last-value
  (let* ((box (list nil))
         (b (telemetry-backend-otlp:make-otlp-telemetry-backend
             :export-interval nil :request-fn (%capture-fn box)))
         (g (stack-telemetry:get-instrument b "queue" :gauge)))
    (stack-telemetry:record g 3)
    (stack-telemetry:record g 7)
    (stack-telemetry:flush-telemetry b)
    (let ((dps (%ht-get (%metric (%exported-metrics box) "queue") "gauge" "dataPoints")))
      (ok (= 1 (length dps)))
      (ok (equal "7" (gethash "asInt" (elt dps 0)))))))
