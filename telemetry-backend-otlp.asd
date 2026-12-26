(defsystem "telemetry-backend-otlp"
  :version "0.4.2"
  :description "OTLP/HTTP JSON exporter for telemetry-protocol (traces + metrics)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "telemetry-protocol" "0.3.2")
               (:version "http-protocol" "0.15.0") (:version "json-protocol" "0.22.0") "babel"
               "bordeaux-threads" "quri")
  :properties (:cl-repo (:ci (:with ("dissect" "log-protocol"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "backend"))
  :in-order-to ((test-op (test-op "telemetry-backend-otlp/tests"))))

(defsystem "telemetry-backend-otlp/logs"
  :version "0.4.2"
  :description "OTLP/HTTP JSON log-protocol backend"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("telemetry-backend-otlp" "log-protocol" "bordeaux-threads")
  :pathname "src/logs"
  :components ((:file "backend")))

(defsystem "telemetry-backend-otlp/tests"
  :depends-on ("telemetry-backend-otlp" "telemetry-backend-otlp/logs" (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2")
               "bordeaux-threads" "usocket"
               "http-server-protocol" "http-server-backend-hunchentoot"
               "http-backend-async" "event-backend-libuv")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "backend-test")
               (:file "logs-test")
               (:file "exporter-test")
               (:file "live-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
