(in-package #:telemetry-backend-otlp)

(defparameter +default-otlp-endpoint+ "http://127.0.0.1:4318"
  "Collector base. Traces POST to {endpoint}/v1/traces.")

(defparameter +scope-name+ "telemetry-backend-otlp")
(defparameter +scope-version+
  (let ((s (asdf:find-system "telemetry-backend-otlp" nil)))
    (or (and s (asdf:component-version s)) "0.0.0"))
  "Instrumentation scope version: the system's ASDF version.")

(defparameter *default-histogram-boundaries*
  '(0 5 10 25 50 75 100 250 500 750 1000 2500 5000 7500 10000)
  "OTel default explicit bucket boundaries.")

(defun %env (name)
  (let ((v (uiop:getenv name)))
    (and v (plusp (length v)) v)))

(defun %env-number (name)
  "Env NAME parsed as a non-negative integer, or NIL."
  (let ((v (%env name)))
    (when v
      (let ((n (parse-integer v :junk-allowed t)))
        (and n (not (minusp n)) n)))))

(defun %parse-headers (s)
  (when (and s (plusp (length s)))
    (loop for part in (uiop:split-string s :separator ",")
          for trimmed = (string-trim '(#\Space #\Tab) part)
          for eq = (position #\= trimmed)
          when (and eq (plusp eq))
            collect (cons (subseq trimmed 0 eq)
                          (subseq trimmed (1+ eq))))))

(defun %v1-url (endpoint signal)
  "ENDPOINT may be a collector base or a /v1/{traces|metrics|logs} URL."
  (let* ((base (string-right-trim "/" (or endpoint +default-otlp-endpoint+)))
         (cut (loop for marker in '("/v1/traces" "/v1/metrics" "/v1/logs")
                    for pos = (search marker base)
                    when pos return pos)))
    (format nil "~a/v1/~a" (if cut (subseq base 0 cut) base) signal)))

(defun %traces-url (endpoint)
  (%v1-url endpoint "traces"))

(defun %metrics-url (endpoint)
  (%v1-url endpoint "metrics"))

(defun %logs-url (endpoint)
  (%v1-url endpoint "logs"))

;;; Resource.

(defun %pid ()
  #+sbcl (sb-unix:unix-getpid)
  #+ccl (ccl::getpid)
  #+ecl (ext:getpid)
  #+clisp (os:process-id)
  #-(or sbcl ccl ecl clisp) nil)

(defun %percent-decode (s)
  "W3C Baggage value decode: %XX only, + stays +."
  (handler-case
      (quri:url-decode (uiop:frob-substrings s '("+") "%2B") :lenient t)
    (quri:url-decoding-error () s)))

(defun %parse-resource-attributes (s)
  "OTEL_RESOURCE_ATTRIBUTES (k=v,k2=v2, values percent-encoded) → plist."
  (when s
    (loop for part in (uiop:split-string s :separator ",")
          for eq = (position #\= part)
          for k = (and eq (string-trim '(#\Space #\Tab) (subseq part 0 eq)))
          when (and k (plusp (length k)))
            collect k
            and collect (%percent-decode
                         (string-trim '(#\Space #\Tab) (subseq part (1+ eq)))))))

(defun %plist-put (plist key value)
  "PLIST with string KEY set to VALUE (last write wins, first position kept)."
  (if (loop for (k) on plist by #'cddr thereis (equal k key))
      (loop for (k v) on plist by #'cddr
            collect k collect (if (equal k key) value v))
      (append plist (list key value))))

(defun %key-string (k)
  (if (stringp k) k (string-downcase (string k))))

(defun %merge-attributes (base more)
  "BASE plist overridden by MORE (plist or alist)."
  (let ((pairs (if (and more (consp (first more)))
                   (loop for (k . v) in more collect k collect v)
                   more)))
    (loop for (k v) on pairs by #'cddr
          do (setf base (%plist-put base (%key-string k) v)))
    base))

(defun compute-resource-attributes (&key service-name service-version
                                      resource-attributes)
  "Resource attribute plist (string keys). Lowest to highest precedence:
SDK and process defaults, OTEL_RESOURCE_ATTRIBUTES, RESOURCE-ATTRIBUTES,
OTEL_SERVICE_NAME, SERVICE-NAME / SERVICE-VERSION."
  (let ((attrs (list "telemetry.sdk.name" +scope-name+
                     "telemetry.sdk.language" "common-lisp"
                     "telemetry.sdk.version" +scope-version+
                     "process.runtime.name" (lisp-implementation-type)
                     "process.runtime.version" (lisp-implementation-version))))
    (let ((host (machine-instance)))
      (when (and host (plusp (length host)))
        (setf attrs (%plist-put attrs "host.name" host))))
    (let ((pid (%pid)))
      (when pid
        (setf attrs (%plist-put attrs "process.pid" pid))))
    (setf attrs (%merge-attributes
                 attrs (%parse-resource-attributes
                        (%env "OTEL_RESOURCE_ATTRIBUTES"))))
    (setf attrs (%merge-attributes attrs resource-attributes))
    (let ((name (or service-name (%env "OTEL_SERVICE_NAME"))))
      (when name
        (setf attrs (%plist-put attrs "service.name" name))))
    (unless (%getf-string attrs "service.name")
      (setf attrs (%plist-put attrs "service.name" "unknown_service")))
    (when service-version
      (setf attrs (%plist-put attrs "service.version" service-version)))
    attrs))

(defun %getf-string (plist key)
  (loop for (k v) on plist by #'cddr
        when (equal k key) return v))

;;; Backend.

(defclass otlp-batch-exporter ()
  ((endpoint :initarg :endpoint :accessor otlp-endpoint
             :initform +default-otlp-endpoint+)
   (headers :initarg :headers :accessor otlp-headers :initform nil)
   (service-name :initarg :service-name :accessor otlp-service-name
                 :initform "unknown_service")
   (resource-attributes :initarg :resource-attributes
                        :accessor otlp-resource-attributes :initform nil
                        :documentation "Final resource plist (string keys).")
   (request-fn :initarg :request-fn :accessor otlp-request-fn :initform nil)
   (http-backend :initarg :http-backend :accessor otlp-http-backend
                 :initform nil
                 :documentation "http-protocol backend for exports; NIL =
the *HTTP-BACKEND* seen when the worker starts.")
   (max-batch :initarg :max-batch :accessor otlp-max-batch :initform 64)
   (max-queue :initarg :max-queue :accessor otlp-max-queue :initform 2048)
   (export-interval :initarg :export-interval :accessor otlp-export-interval
                    :initform 5
                    :documentation "Seconds between worker exports; NIL = no
worker (full batches export on the caller's thread, still without signalling).")
   (on-error :initarg :on-error :accessor otlp-on-error
             :initform #'report-export-error)
   ;; State below is guarded by LOCK.
   (lock :initform (bt:make-lock "otlp exporter") :reader %lock)
   (export-lock :initform (bt:make-recursive-lock "otlp export")
                :reader %export-lock
                :documentation "Held while draining + posting: FLUSH-TELEMETRY
waits for an export in flight. Taken before LOCK, never after.")
   (wake :initform (bt:make-condition-variable :name "otlp exporter")
         :reader %wake)
   (worker :initform nil :accessor %worker)
   (stopped :initform nil :accessor %stopped)
   (pending :initform nil :accessor %pending)
   (pending-count :initform 0 :accessor %pending-count)
   (dropped :initform 0 :accessor %dropped)
   (failed-exports :initform 0 :accessor otlp-failed-exports)
   (last-error :initform nil :accessor otlp-last-error))
  (:documentation "Bounded queue + worker thread + failure counters shared by
the span/metric exporter and the log exporter. Subclasses define %DRAIN and
%EXPORT-BATCH."))

(defclass otlp-telemetry-backend (otlp-batch-exporter telemetry-backend)
  ((pending :accessor otlp-pending-spans)
   (dropped :accessor otlp-dropped-spans)
   (max-series :initarg :max-series :accessor otlp-max-series :initform 2000)
   (temporality :initarg :temporality :accessor otlp-temporality
                :initform :cumulative)
   (series :initform (make-hash-table :test 'equal) :reader %series-table)
   (series-order :initform (make-array 8 :adjustable t :fill-pointer 0)
                 :reader %series-order)
   (dropped-points :initform 0 :accessor otlp-dropped-points)))

(define-condition otlp-export-error (telemetry-error)
  ((signal-name :initarg :signal-name :reader otlp-export-error-signal
                :initform nil)
   (status :initarg :status :reader otlp-export-error-status :initform nil)
   (cause :initarg :cause :reader otlp-export-error-cause :initform nil))
  (:documentation "An OTLP export failed: HTTP status not 2xx (STATUS) or a
transport condition (CAUSE).")
  (:report (lambda (c s)
             (format s "OTLP ~@[~a ~]export failed~@[: HTTP ~a~]~@[: ~a~]"
                     (otlp-export-error-signal c)
                     (otlp-export-error-status c)
                     (or (telemetry-error-message c)
                         (otlp-export-error-cause c))))))

(defun report-export-error (condition)
  "Default ON-ERROR: one line on *ERROR-OUTPUT*."
  (format *error-output* "~&;; telemetry-backend-otlp: ~a~%" condition)
  (force-output *error-output*))

(defun %temporality (x)
  (let ((s (and x (string-downcase (string x)))))
    (cond ((null s) :cumulative)
          ((member s '("delta" "lowmemory") :test #'string=) :delta)
          (t :cumulative))))

(defun make-otlp-telemetry-backend (&key endpoint headers service-name
                                      service-version resource-attributes
                                      request-fn http-backend max-batch
                                      max-queue max-series
                                      (export-interval nil interval-p)
                                      temporality
                                      (on-error #'report-export-error))
  "OTLP/HTTP JSON exporter. Initargs win over OTEL_* env."
  (let ((resource (compute-resource-attributes
                   :service-name service-name
                   :service-version service-version
                   :resource-attributes resource-attributes)))
    (make-instance 'otlp-telemetry-backend
                   :endpoint (%traces-url
                              (or endpoint
                                  (%env "OTEL_EXPORTER_OTLP_TRACES_ENDPOINT")
                                  (%env "OTEL_EXPORTER_OTLP_ENDPOINT")
                                  +default-otlp-endpoint+))
                   :headers (or headers (%parse-headers
                                         (%env "OTEL_EXPORTER_OTLP_HEADERS")))
                   :service-name (%getf-string resource "service.name")
                   :resource-attributes resource
                   :request-fn request-fn
                   :http-backend http-backend
                   :max-batch (or max-batch
                                  (%env-number "OTEL_BSP_MAX_EXPORT_BATCH_SIZE")
                                  64)
                   :max-queue (or max-queue
                                  (%env-number "OTEL_BSP_MAX_QUEUE_SIZE")
                                  2048)
                   :max-series (or max-series 2000)
                   :export-interval (if interval-p
                                        export-interval
                                        (let ((ms (%env-number "OTEL_BSP_SCHEDULE_DELAY")))
                                          (if ms (/ ms 1000) 5)))
                   :temporality (%temporality
                                 (or temporality
                                     (%env "OTEL_EXPORTER_OTLP_METRICS_TEMPORALITY_PREFERENCE")))
                   :on-error on-error)))

(defun shutdown-otlp-telemetry (backend)
  "Stop BACKEND's worker (span/metric or log exporter) and export what is
buffered. Later data exports on the caller's thread at MAX-BATCH or
FLUSH-TELEMETRY."
  (let ((worker (bt:with-lock-held ((%lock backend))
                  (setf (%stopped backend) t)
                  (bt:condition-notify (%wake backend))
                  (shiftf (%worker backend) nil))))
    (when (and worker (not (eq worker (bt:current-thread))))
      (bt:join-thread worker)))
  (flush-telemetry backend)
  backend)

(defun use-otlp-telemetry (&rest args &key &allow-other-keys)
  "Install a fresh OTLP backend as *TELEMETRY-BACKEND*; an OTLP backend it
replaces is shut down (pending data exported)."
  (let ((old *telemetry-backend*))
    (when (typep old 'otlp-telemetry-backend)
      (shutdown-otlp-telemetry old)))
  (setf *telemetry-backend* (apply #'make-otlp-telemetry-backend args)
        *tracer-provider* nil
        *current-span* nil
        *current-trace-id* nil)
  *telemetry-backend*)

;;; Encoding.

(defun %ht (&rest kvs)
  (let ((h (make-hash-table :test 'equal)))
    (loop for (k v) on kvs by #'cddr
          unless (or (null k) (eq v :omit))
            do (setf (gethash k h) v))
    h))

(defun %any-value (v)
  (cond
    ((eq v t) (%ht "boolValue" t))
    ((null v) (%ht "boolValue" nil))
    ((stringp v) (%ht "stringValue" v))
    ((integerp v) (%ht "intValue" (princ-to-string v)))
    ((floatp v) (%ht "doubleValue" v))
    (t (%ht "stringValue" (princ-to-string v)))))

(defun %attrs (plist)
  (coerce
   (loop for (k v) on plist by #'cddr
         collect (%ht "key" (%key-string k)
                      "value" (%any-value v)))
   'vector))

(defun %kind (k)
  (ecase k
    ((:internal nil) 1)
    (:server 2)
    (:client 3)))

(defun %status (s)
  (%ht "code" (ecase (or s :unset)
                (:unset 0)
                (:ok 1)
                (:error 2))))

(defun %ns-string (n)
  (princ-to-string (or n 0)))

(defun %encode-event (ev)
  (%ht "timeUnixNano" (%ns-string (telemetry-event-time-unix-ns ev))
       "name" (telemetry-event-name ev)
       "attributes" (%attrs (telemetry-event-attributes ev))))

(defun %encode-span (span)
  (let ((parent (telemetry-span-parent-id span))
        (events (reverse (telemetry-span-events span))))
    (%ht "traceId" (telemetry-span-trace-id span)
         "spanId" (telemetry-span-id span)
         "parentSpanId" (or parent :omit)
         "name" (telemetry-span-name span)
         "kind" (%kind (telemetry-span-kind span))
         "startTimeUnixNano" (%ns-string (telemetry-span-start-unix-ns span))
         "endTimeUnixNano" (%ns-string (telemetry-span-end-unix-ns span))
         "attributes" (%attrs (telemetry-span-attributes span))
         "events" (coerce (mapcar #'%encode-event events) 'vector)
         "status" (%status (telemetry-span-status span)))))

(defun %resource-ht (source)
  "OTLP resource for SOURCE: a backend (its resource attributes), a plist,
or a service-name string."
  (%ht "attributes"
       (%attrs (cond
                 ((typep source 'otlp-batch-exporter)
                  (otlp-resource-attributes source))
                 ((stringp source) (list "service.name" source))
                 (t source)))))

(defun %scope-ht ()
  (%ht "name" +scope-name+ "version" +scope-version+))

(defun %traces-payload (backend spans)
  (%ht "resourceSpans"
       (vector
        (%ht "resource" (%resource-ht backend)
             "scopeSpans"
             (vector
              (%ht "scope" (%scope-ht)
                   "spans" (coerce (mapcar #'%encode-span spans) 'vector)))))))

(defun %number-dp (metric)
  (let ((v (telemetry-metric-value metric)))
    (%ht "attributes" (%attrs (telemetry-metric-attributes metric))
         "timeUnixNano" (%ns-string (telemetry-unix-nano))
         (if (integerp v) "asInt" "asDouble")
         (if (integerp v) (princ-to-string v) (float v 1.0d0)))))

(defun %histogram-index (value bounds)
  (or (position-if (lambda (b) (<= value b)) bounds)
      (length bounds)))

(defun %histogram-dp (metric)
  (let* ((value (telemetry-metric-value metric))
         (bounds (or (telemetry-metric-boundaries metric) '()))
         (counts (make-array (1+ (length bounds)) :initial-element 0)))
    (incf (aref counts (%histogram-index value bounds)))
    (%ht "attributes" (%attrs (telemetry-metric-attributes metric))
         "timeUnixNano" (%ns-string (telemetry-unix-nano))
         "count" "1"
         "sum" (float value 1.0d0)
         "bucketCounts" (map 'vector #'princ-to-string counts)
         "explicitBounds" (coerce bounds 'vector))))

(defun %encode-metric (metric)
  (let* ((kind (or (telemetry-metric-kind metric) :counter))
         (name (telemetry-metric-name metric))
         (unit (or (telemetry-metric-unit metric) ""))
         (dp (%number-dp metric)))
    (ecase kind
      (:counter
       (%ht "name" name "unit" unit
            "sum" (%ht "aggregationTemporality" 1
                       "isMonotonic" t
                       "dataPoints" (vector dp))))
      (:up-down-counter
       (%ht "name" name "unit" unit
            "sum" (%ht "aggregationTemporality" 1
                       "isMonotonic" nil
                       "dataPoints" (vector dp))))
      (:gauge
       (%ht "name" name "unit" unit
            "gauge" (%ht "dataPoints" (vector dp))))
      (:histogram
       (%ht "name" name "unit" unit
            "histogram" (%ht "aggregationTemporality" 1
                             "dataPoints" (vector (%histogram-dp metric))))))))

(defun %metrics-envelope (backend metric-hts)
  (%ht "resourceMetrics"
       (vector
        (%ht "resource" (%resource-ht backend)
             "scopeMetrics"
             (vector
              (%ht "scope" (%scope-ht)
                   "metrics" (coerce metric-hts 'vector)))))))

(defun encode-otlp-metrics (backend metrics)
  "Hash-table OTLP/HTTP JSON metrics payload (resourceMetrics / scopeMetrics),
one data point per TELEMETRY-METRIC record (no aggregation). The exporter
itself sends aggregated series."
  (%metrics-envelope backend (mapcar #'%encode-metric metrics)))

;;; Metric aggregation: one series per instrument and attribute set.

(defstruct (%series (:constructor %make-series (instrument attributes bounds start-ns)))
  instrument
  attributes                            ; plist as recorded (first sight)
  bounds                                ; histogram: list of reals
  start-ns
  (value 0)                             ; sum / last gauge value
  (count 0)
  (sum 0)
  (min nil)
  (max nil)
  (buckets nil)
  (touched nil))

(defun %canonical-attributes (attrs)
  (sort (loop for (k v) on attrs by #'cddr
              collect (cons (%key-string k) v))
        #'string< :key #'car))

(defun %instrument-bounds (instrument)
  (let ((bs (or (and (histogram-p instrument) (histogram-boundaries instrument))
                *default-histogram-boundaries*)))
    (sort (remove-duplicates (remove-if-not #'realp (copy-list bs)) :test #'=)
          #'<)))

(defun %observe (series kind value)
  (setf (%series-touched series) t)
  (ecase kind
    ((:counter :up-down-counter)
     (incf (%series-value series) value))
    (:gauge
     (setf (%series-value series) value))
    (:histogram
     (unless (%series-buckets series)
       (setf (%series-buckets series)
             (make-array (1+ (length (%series-bounds series))) :initial-element 0)))
     (incf (aref (%series-buckets series)
                 (%histogram-index value (%series-bounds series))))
     (incf (%series-count series))
     (incf (%series-sum series) value)
     (setf (%series-min series) (if (%series-min series)
                                    (min value (%series-min series))
                                    value)
           (%series-max series) (if (%series-max series)
                                    (max value (%series-max series))
                                    value)))))

(defun %series-delta-p (backend kind)
  (and (eq (otlp-temporality backend) :delta)
       (member kind '(:counter :histogram))))

(defun %number-value-ht (ht v)
  (if (integerp v)
      (setf (gethash "asInt" ht) (princ-to-string v))
      (setf (gethash "asDouble" ht) (float v 1.0d0)))
  ht)

(defun %series-dp (series kind now)
  "Data point hash table for SERIES. Caller holds the lock."
  (let ((attrs (%attrs (%series-attributes series)))
        (start (%ns-string (%series-start-ns series)))
        (time (%ns-string now)))
    (ecase kind
      ((:counter :up-down-counter)
       (%number-value-ht (%ht "attributes" attrs
                              "startTimeUnixNano" start
                              "timeUnixNano" time)
                         (%series-value series)))
      (:gauge
       (%number-value-ht (%ht "attributes" attrs "timeUnixNano" time)
                         (%series-value series)))
      (:histogram
       (%ht "attributes" attrs
            "startTimeUnixNano" start
            "timeUnixNano" time
            "count" (princ-to-string (%series-count series))
            "sum" (float (%series-sum series) 1.0d0)
            "min" (if (%series-min series) (float (%series-min series) 1.0d0) :omit)
            "max" (if (%series-max series) (float (%series-max series) 1.0d0) :omit)
            "bucketCounts" (map 'vector #'princ-to-string
                                (or (%series-buckets series)
                                    (make-array (1+ (length (%series-bounds series)))
                                                :initial-element 0)))
            "explicitBounds" (map 'vector (lambda (b) (float b 1.0d0))
                                  (%series-bounds series)))))))

(defun %reset-series (series now)
  (setf (%series-value series) 0
        (%series-count series) 0
        (%series-sum series) 0
        (%series-min series) nil
        (%series-max series) nil
        (%series-buckets series) nil
        (%series-start-ns series) now))

(defun %collect-metrics (backend)
  "Metric hash tables for series touched since the last collect.
Delta series reset. Caller holds the lock."
  (let ((now (telemetry-unix-nano))
        (by-instrument '()))
    (loop for series across (%series-order backend)
          when (%series-touched series)
            do (let* ((inst (%series-instrument series))
                      (kind (telemetry-instrument-kind inst))
                      (cell (or (assoc inst by-instrument)
                                (car (push (list inst) by-instrument)))))
                 (push (%series-dp series kind now) (cdr cell))
                 (setf (%series-touched series) nil)
                 (when (%series-delta-p backend kind)
                   (%reset-series series now))))
    (loop for (inst . dps) in (nreverse by-instrument)
          for kind = (telemetry-instrument-kind inst)
          for points = (coerce (nreverse dps) 'vector)
          for temporality = (if (%series-delta-p backend kind) 1 2)
          collect (%ht "name" (telemetry-instrument-name inst)
                       "unit" (or (telemetry-instrument-unit inst) "")
                       "description" (or (telemetry-instrument-description inst) :omit)
                       (if (member kind '(:counter :up-down-counter)) "sum"
                           (if (eq kind :gauge) "gauge" "histogram"))
                       (ecase kind
                         (:counter (%ht "aggregationTemporality" temporality
                                        "isMonotonic" t
                                        "dataPoints" points))
                         (:up-down-counter (%ht "aggregationTemporality" 2
                                                "isMonotonic" nil
                                                "dataPoints" points))
                         (:gauge (%ht "dataPoints" points))
                         (:histogram (%ht "aggregationTemporality" temporality
                                          "dataPoints" points)))))))

;;; Transport.

(defun %headers (backend)
  (append '(("content-type" . "application/json")
            ("accept" . "application/json"))
          (otlp-headers backend)))

(defun %body-string (response)
  (let ((b (http-protocol:response-body response)))
    (cond
      ((stringp b) b)
      ((and (vectorp b) (not (stringp b)))
       (babel:octets-to-string b :encoding :utf-8))
      (t ""))))

(defun %http-request (method url &key headers content)
  (unless http-protocol:*http-backend*
    (error 'telemetry-error
           :message "*http-backend* is nil — bind an http-protocol backend"))
  (let ((res (apply #'http:request method url
                    :headers headers
                    :timeout 10
                    (and content (list :content content)))))
    (values (http-protocol:response-status res) (%body-string res))))

(defun post-otlp-json (request-fn url headers payload what)
  "POST PAYLOAD with REQUEST-FN. → NIL, or an OTLP-EXPORT-ERROR (not 2xx, or
the transport signalled). Never signals: telemetry must not break the caller."
  (handler-case
      (multiple-value-bind (status body)
          (let ((*telemetry-backend* (make-noop-telemetry-backend))
                ;; nor a log line: with the OTLP log backend it is the next export
                (http-protocol:*http-telemetry* nil))
            (funcall request-fn :post url :headers headers
                                :content (stack-json:encode payload)))
        (unless (and (integerp status) (<= 200 status 299))
          (make-condition 'otlp-export-error
                          :signal-name what :status status
                          :message (and body (plusp (length body))
                                        (subseq body 0 (min 200 (length body)))))))
    ;; The export boundary: a transport condition becomes a value.
    (error (c)
      (make-condition 'otlp-export-error :signal-name what :cause c))))

(defun %note-failure (backend condition)
  "Count CONDITION and hand it to ON-ERROR (which must not signal)."
  (bt:with-lock-held ((%lock backend))
    (incf (otlp-failed-exports backend))
    (setf (otlp-last-error backend) condition))
  (let ((fn (otlp-on-error backend)))
    (when fn
      (funcall fn condition))))

(defun %export-json (backend url payload what)
  "POST PAYLOAD. → NIL, or the condition on failure (counted, reported)."
  (let ((e (post-otlp-json (or (otlp-request-fn backend) #'%http-request)
                           url (%headers backend) payload what)))
    (when e
      (%note-failure backend e))
    e))

(defun %export-traces (backend spans)
  "Export SPANS in MAX-BATCH chunks. → first failure or NIL."
  (let ((first-error nil)
        (n (max 1 (otlp-max-batch backend))))
    (loop while spans
          do (let ((chunk (loop repeat n while spans collect (pop spans))))
               (let ((e (%export-json backend (otlp-endpoint backend)
                                      (%traces-payload backend chunk) "traces")))
                 (setf first-error (or first-error e)))))
    first-error))

(defun %export-metrics (backend metric-hts)
  (%export-json backend (%metrics-url (otlp-endpoint backend))
                (%metrics-envelope backend metric-hts) "metrics"))

;;; Buffers and worker.

(defgeneric %drain (backend)
  (:documentation "Take everything queued out of BACKEND → one batch object
for %EXPORT-BATCH. Caller holds the lock."))

(defgeneric %export-batch (backend batch)
  (:documentation "Export BATCH (from %DRAIN). → first failure or NIL."))

(defmethod %drain ((backend otlp-telemetry-backend))
  (let ((spans (nreverse (otlp-pending-spans backend))))
    (setf (otlp-pending-spans backend) nil
          (%pending-count backend) 0)
    (cons spans (%collect-metrics backend))))

(defmethod %export-batch ((backend otlp-telemetry-backend) batch)
  (destructuring-bind (spans . metric-hts) batch
    (let ((e1 (and spans (%export-traces backend spans)))
          (e2 (and metric-hts (%export-metrics backend metric-hts))))
      (or e1 e2))))

(defun %worker-loop (backend http-backend)
  (let ((http-protocol:*http-backend* http-backend)
        (*telemetry-backend* (make-noop-telemetry-backend))
        (*current-span* nil)
        (*current-trace-id* nil))
    (loop
      (bt:with-lock-held ((%lock backend))
        (unless (or (%stopped backend)
                    (>= (%pending-count backend) (otlp-max-batch backend)))
          (bt:condition-wait (%wake backend) (%lock backend)
                             :timeout (max 0.01 (otlp-export-interval backend)))))
      (let ((stop (bt:with-recursive-lock-held ((%export-lock backend))
                    (multiple-value-bind (batch stop)
                        (bt:with-lock-held ((%lock backend))
                          (values (%drain backend) (%stopped backend)))
                      (%export-batch backend batch)
                      stop))))
        (when stop (return))))))

(defun %ensure-worker (backend)
  "Start the worker on first data. Caller holds the lock."
  (when (and (otlp-export-interval backend)
             (not (%stopped backend))
             (null (%worker backend)))
    (let ((http-backend (or (otlp-http-backend backend)
                            http-protocol:*http-backend*)))
      (setf (%worker backend)
            (bt:make-thread (lambda () (%worker-loop backend http-backend))
                            :name "telemetry-backend-otlp exporter")))))

(defun %after-enqueue (backend full-p)
  "Batch full: wake the worker, or export here when there is none. Never signals."
  (when full-p
    (if (bt:with-lock-held ((%lock backend))
          (when (%worker backend)
            (bt:condition-notify (%wake backend))
            t))
        nil
        (flush-telemetry backend))))

(defun %enqueue (backend item)
  "Queue ITEM (dropped and counted past MAX-QUEUE); wake or export when a
batch is full. Never signals."
  (let ((full-p
          (bt:with-lock-held ((%lock backend))
            (cond
              ((>= (%pending-count backend) (otlp-max-queue backend))
               (incf (%dropped backend))
               nil)
              (t
               (push item (%pending backend))
               (%ensure-worker backend)
               (>= (incf (%pending-count backend)) (otlp-max-batch backend)))))))
    (%after-enqueue backend full-p)))

(defmethod end-span :after ((backend otlp-telemetry-backend) span
                            &key status attributes)
  (declare (ignore status attributes))
  (when (and span (telemetry-span-ended-p span))
    (%enqueue backend span)))

(defmethod record-instrument ((backend otlp-telemetry-backend) instrument value
                              &key attributes)
  (if (not (realp value))
      (bt:with-lock-held ((%lock backend))
        (incf (otlp-dropped-points backend))
        nil)
      (let ((kind (telemetry-instrument-kind instrument))
            (key (list instrument (%canonical-attributes attributes))))
        (bt:with-lock-held ((%lock backend))
          (let ((series (gethash key (%series-table backend))))
            (unless series
              (when (< (length (%series-order backend)) (otlp-max-series backend))
                (setf series (%make-series instrument (copy-list attributes)
                                           (and (eq kind :histogram)
                                                (%instrument-bounds instrument))
                                           (telemetry-unix-nano)))
                (vector-push-extend series (%series-order backend))
                (setf (gethash key (%series-table backend)) series)))
            (cond
              (series
               (%observe series kind value)
               (%ensure-worker backend))
              (t (incf (otlp-dropped-points backend))))))
        (make-telemetry-metric
         :name (telemetry-instrument-name instrument)
         :value value
         :unit (telemetry-instrument-unit instrument)
         :attributes attributes
         :kind kind
         :boundaries (and (histogram-p instrument)
                          (histogram-boundaries instrument))))))

(defmethod flush-telemetry ((backend otlp-batch-exporter) &key errorp)
  "Export everything buffered now, on this thread. Failures are counted and
passed to ON-ERROR; with ERRORP the first one is also signalled."
  (let ((e (bt:with-recursive-lock-held ((%export-lock backend))
             (let ((batch (bt:with-lock-held ((%lock backend))
                            (%drain backend))))
               (%export-batch backend batch)))))
    (when (and e errorp)
      (error e)))
  backend)
