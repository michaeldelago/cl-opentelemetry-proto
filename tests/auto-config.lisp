(in-package :opentelemetry/tests)

(define-test "let-env"
  (opentelemetry::let-env ((home "HOME"))
    (is equal home (uiop:getenv "HOME")))
  (opentelemetry::let-env ((test-var "NON_EXISTENT_VAR" :default "default_value"))
    (is equal test-var "default_value"))
  (opentelemetry::let-env ((bool-var "BOOL_TEST_VAR" :type boolean :default nil))
    (setf (uiop:getenv "BOOL_TEST_VAR") "true")
    (is equal (opentelemetry::otel-env-boolean "BOOL_TEST_VAR") t)
    (setf (uiop:getenv "BOOL_TEST_VAR") "TRUE")
    (is equal (opentelemetry::otel-env-boolean "BOOL_TEST_VAR") t)
    (setf (uiop:getenv "BOOL_TEST_VAR") "false")
    (is equal (opentelemetry::otel-env-boolean "BOOL_TEST_VAR") nil)
    (setf (uiop:getenv "BOOL_TEST_VAR") "")
    (is equal (opentelemetry::otel-env-boolean "BOOL_TEST_VAR") nil)
    (setf (uiop:getenv "BOOL_TEST_VAR") "invalid")
    (is equal (opentelemetry::otel-env-boolean "BOOL_TEST_VAR") nil)
    (is equal bool-var nil))
  (opentelemetry::let-env ((int-var "INT_TEST_VAR" :type integer :default 0))
    (setf (uiop:getenv "INT_TEST_VAR") "123")
    (is equal (opentelemetry::otel-env-int "INT_TEST_VAR") 123)
    (setf (uiop:getenv "INT_TEST_VAR") "-45")
    (is equal (opentelemetry::otel-env-int "INT_TEST_VAR") nil)
    (setf (uiop:getenv "INT_TEST_VAR") "abc")
    (is equal (opentelemetry::otel-env-int "INT_TEST_VAR") nil)
    (is equal int-var 0))
  (opentelemetry::let-env ((plist-var "PLIST_TEST_VAR" :type :plist :default '(:a 1)))
    (setf (uiop:getenv "PLIST_TEST_VAR") "key1=value1,key2=value2")
    (is equal (opentelemetry::otel-env-plist "PLIST_TEST_VAR") '("key1" "value1" "key2" "value2"))
    (is equal plist-var '(:a 1))))

(define-test "Automatic Configuration from env vars"
  (define-test "minimal config"
    (let ((opentelemetry:*tracer* nil)
          (opentelemetry:*resource* nil)
          (opentelemetry:*scope* nil))
      (setf (uiop:getenv "OTEL_SERVICE_NAME") "my-test-service")
      (opentelemetry:tracer-from-env)
      (true opentelemetry:*tracer*)
      (is equal (otel.resource:resource.attributes opentelemetry:*resource*)
          (list :service.name "my-test-service"
                :telemetry.sdk.language "common-lisp"
                :telemetry.sdk.name "cl-opentelemetry"
                :telemetry.sdk.version (opentelemetry::asdf-version :cl-opentelemetry)))
      (is equal (otel.common:instrumentation-scope.name opentelemetry:*scope*) "opentelemetry-cl")))



  ;; Test with OTLP endpoint and headers
  (define-test "OTLP endpoint and headers"
    (let ((opentelemetry:*tracer* nil)
          (opentelemetry:*resource* nil)
          (opentelemetry:*scope* nil))
      (setf (uiop:getenv "OTEL_EXPORTER_OTLP_ENDPOINT") "http://localhost:4318/v1/traces")
      (setf (uiop:getenv "OTEL_EXPORTER_OTLP_HEADERS") "X-Custom-Header=my-value,Another-Header=another-value")
      (opentelemetry:tracer-from-env)
      (true opentelemetry:*tracer*)
      (true (slot-value opentelemetry:*tracer* 'export-fn))))

  ;; Test with SDK disabled
  (define-test "sdk disabled"
    (let ((opentelemetry:*tracer* nil)
          (opentelemetry:*resource* nil)
          (opentelemetry:*scope* nil)
          (opentelemetry:*sdk-disabled* nil))
      (setf (uiop:getenv "OTEL_SDK_DISABLED") "true")
      (opentelemetry:tracer-from-env)
      (true opentelemetry:*sdk-disabled*)
      (false opentelemetry:*tracer*)
      (setf (uiop:getenv "OTEL_SDK_DISABLED") nil)))

  ;; Test with resource attributes
  (define-test "get resource attributes"
    (let ((opentelemetry:*tracer* nil)
          (opentelemetry:*resource* nil)
          (opentelemetry:*scope* nil))
      (setf (uiop:getenv "OTEL_RESOURCE_ATTRIBUTES") "key1=value1,key2=value2")
      (setf (uiop:getenv "OTEL_SERVICE_NAME") "service-with-attrs")
      (opentelemetry:tracer-from-env)
      (true opentelemetry:*tracer*)
      (true opentelemetry:*resource*)
      (is equal (otel.resource:resource.attributes opentelemetry:*resource*)
          (list :service.name "service-with-attrs"
                :telemetry.sdk.language "common-lisp"
                :telemetry.sdk.name "cl-opentelemetry"
                :telemetry.sdk.version (opentelemetry::asdf-version :cl-opentelemetry)
                :key1 "value1"
                :key2 "value2")))))
