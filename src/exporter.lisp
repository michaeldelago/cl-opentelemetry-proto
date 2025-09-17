(in-package :opentelemetry)

(defun make-console-exporter-fn ()
  "Creates an exporter function that logs spans to the console using log:info."
  (lambda (spans)
    (log:info "Exporting spans:" spans)))

(defun make-otlp-protobuf-exporter-fn (endpoint headers &key insecure)
  "TODO doc"
  (let ((full-headers (push (cons :content-type "application/x-protobuf") headers)))
    (flet ((serialize-spans-for-export (spans)
             (serapeum:~> spans
                          (otel.trace:make-scope-spans :scope *scope* :spans _)
                          (list)
                          (otel.trace:make-resource-spans :resource *resource* :scope-spans _)
                          (list)
                          (otel.service.trace:make-export-trace-service-request :resource-spans _)
                          (cl-protobufs:serialize-to-bytes _ 'otel.service.trace:export-trace-service-request))))
      (lambda (spans)
        (multiple-value-bind (body status)
            (handler-case
                (dexador:post endpoint :headers full-headers :content (serialize-spans-for-export spans) :insecure insecure)
              (error (c)
                (log:error "exporting spans" (princ-to-string c) 'http/protobuf endpoint)))
          (log:trace "exported spans" body status))))))
