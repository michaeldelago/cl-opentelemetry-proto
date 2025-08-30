(in-package :opentelemetry)

(defun tracer-from-env (&optional (default-attributes nil))
  "Set up OpenTelemetry resource, scope, and service name from standard environment variables.

   Reads the following environment variables:
   - OTEL_SERVICE_NAME: Sets the service name for the resource
   - OTEL_RESOURCE_ATTRIBUTES: Sets additional resource attributes
   - OTEL_SDK_DISABLED: If set to 'true', disables OpenTelemetry
   - OTEL_EXPORTER_OTLP_ENDPOINT: Sets the OTLP endpoint for trace export

   Returns T if setup was successful, NIL if disabled.

   Args:
     default-attributes: A plist of default attributes to merge with the environment attributes."
  (let ((service-name (or (uiop:getenv "OTEL_SERVICE_NAME") "unknown_service"))
        (sdk-disabled (string-equal (uiop:getenv "OTEL_SDK_DISABLED") "true"))
        (otlp-endpoint (uiop:getenv "OTEL_EXPORTER_OTLP_ENDPOINT"))
        (otlp-headers (uiop:getenv "OTLP_EXPORTER_OTLP_HEADERS")))
    (when sdk-disabled
      (setf *sdk-disabled* t))
    ;; Set up the resource with service name and default attributes
    (setf *resource* (create-resource (append default-attributes (list :service.name service-name))))

    ;; Update the scope with the service name
    (setf *scope* (otel.common:make-instrumentation-scope
                   :name "opentelemetry-cl"
                   :version (asdf-version cl-opentelemetry)
                   :attributes (list :service.name service-name)))

    ;; Set up the tracer with the OTLP endpoint if provided
    (when otlp-endpoint
      (setf *tracer* (make-tracer otlp-endpoint)))
    t))
