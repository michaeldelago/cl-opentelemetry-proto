(in-package :opentelemetry)

(defun make-otlp-protobuf-exporter-fn (endpoint headers)
  "TODO doc"
  (lambda (spans)
    (let* ((scope-spans (otel.trace:make-scope-spans :scope *scope*
                                                     :spans spans))
           (resource-spans (otel.trace:make-resource-spans :resource *resource*
                                                           :scope-spans (list scope-spans)))
           (raw-req (otel.service.trace:make-export-trace-service-request :resource-spans (list resource-spans)))
           (request-content (cl-protobufs:serialize-to-bytes raw-req 'otel.service.trace:export-trace-service-request)))
      (multiple-value-bind (body status)
          (handler-case
              (dexador:post endpoint :headers '((:content-type . "application/x-protobuf")) :content request-content)
            (error (c)
              (log:error "exporting spans" (princ-to-string c) 'http/protobuf endpoint)))))))
