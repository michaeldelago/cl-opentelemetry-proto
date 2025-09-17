(in-package :opentelemetry)

;; This file exists to help make things "easier" and minimize nested code that effectively just becomes noise for the reader. Additionally, this implements the standard environment variables for opentelemetry that automation (ie Kubernetes OpenTelemetry Operator's Instrumentation objects) will inject into the env of this program.
;;
;; Code when using this should effectively just be:
;;
;; (opentelemetry:tracer-from-env)
;; (opentelemetry:run-exporter opentelemetry:*tracer*)
;;
;; Main philosophy for this file:
;;
;; Magic = unseen/undetectable behavior that may affect business logic, without a "breadcrumb" to debug. Improved by keeping SRP in check, and leaning towards "pure" functions. Sometimes referred to as "imperative shell, functional core"
;; Complexity = multiple things happening at once, "interwoven" systems. Improved by minimizing magic as much as possible, commenting steps and "flow" of data in code.
;; Difficulty (as in easy or hard) = Refers to use of things that are known by the reader. An answer to the question "how many of the functions called and macros expanded are in the standard library vs thrid-party libraries?". Improved by preferring standard library, de-facto standard libraries, good names for functions/macros, and (most importantly) aggressive use of doc strings.
;;
;; Complexity is bad when it's not necessary, magic is really bad in almost every situation, and low difficulty should always be a goal.

(defun otel-env-boolean (env-var)
  (declare (type string env-var)
           (values (or null t)))
  "Function with the intent to match the OpenTelemetry spec:

   - Any value that represents a Boolean MUST be set to true only by the case-insensitive string \"true\", meaning \"True\" or \"TRUE\" are also accepted, as true.
   - An implementation MUST NOT extend this definition and define additional values that are interpreted as true.
   - Any value not explicitly defined here as a true value, including unset and empty values, MUST be interpreted as false.
   - If any value other than a true value, case-insensitive string \"false\", empty, or unset is used, a warning SHOULD be logged to inform users about the fallback to false being applied.
   - All Boolean environment variables SHOULD be named and defined such that false is the expected safe default behavior.
   - Renaming or changing the default value MUST NOT happen without a major version upgrade.

   https://opentelemetry.io/docs/specs/otel/configuration/sdk-environment-variables/#boolean"
  (let ((val (uiop:getenv env-var)))
    (when val                           ; when returns nil if val is nil
      (serapeum:string-case (string-downcase val)
        ("true" t)
        (("" "false") nil)
        (otherwise (log:warn "Value for environment variable ~s should either be \"true\", \"false\", or empty. Got: ~s" env-var val)
                   nil)))))

(defun otel-env-int (env-var)
  (declare (type string env-var)
           (values (or null integer)))
  "y Retrieves an integer value from the specified environment variable.

   If the environment variable is not set, returns NIL. If the value is set but cannot be parsed as an integer, returns NIL. If the parsed value is negative, returns NIL. Otherwise, returns the parsed integer.

   Args:
     env-var: The name of the environment variable to read.

   Returns:
     The integer value of the environment variable, or NIL if the variable is not set, cannot be parsed, or contains a negative value."
  (let ((val (uiop:getenv env-var)))
    (when val
      (let ((intval (handler-case
                        (parse-integer val)
                      (parse-error
                        nil))))
        (when (and intval (>= intval 0))
          intval)))))

(defun otel-env-plist (env-var)
  (declare (type string env-var)
           (values (or null list)))
  "Parses an environment variable into a property list (plist).

   The environment variable's value is expected to be a comma-separated list of key-value pairs, where each pair is separated by an equals sign (e.g., \"key1=value1,key2=value2\"). The function splits the string accordingly and returns the resulting plist.

   Args:
     env-var: The name of the environment variable to read.

   Returns:
     A plist containing the parsed key-value pairs, or NIL if the environment variable is not set."
  (let ((val (uiop:getenv env-var)))
    (when val
      (let ((pairs (uiop:split-string val :separator '(#\,))))
        (alexandria:flatten
         (mapcar (lambda (pair) (uiop:split-string pair :separator '(#\=))) pairs))))))

(serapeum:eval-always
  (defun env-var-spec-to-binding (var env-var &key type default)
    (declare (type symbol var)
             (type string env-var)
             (type (or null (member boolean integer fixnum real number plist)) type)
             (values list))
    "Generates a binding for `let-env` based on the specified environment variable and type.

   This function constructs a list that represents a binding in the form (var value), where `value` is derived from the environment variable `env-var` according to the specified `type` and `default` value.

   Args:
     var: The symbol to bind.
     env-var: The name of the environment variable to read.
     type: (optional) Specifies how to parse the value. Supported types are:
       - boolean: Parses the value as a boolean using `otel-env-boolean`.
       - integer, fixnum, real, number: Parses the value as an integer using `otel-env-int`.
       - plist, :plist: Parses the value as a property list using `otel-env-plist`.
       - Default: Uses `uiop:getenv` directly.
     default: (optional) If provided, uses this value if the environment variable is not set.

   Returns:
     A list representing the binding in the form (var value), where `value` is computed based on the environment variable and type."
    (let ((out (list))
          (get-val (case type
                     (boolean                      `(otel-env-boolean ,env-var))
                     ((integer fixnum real number) `(otel-env-int ,env-var))
                     (plist                        `(otel-env-plist ,env-var))
                     (otherwise                    `(uiop:getenv ,env-var)))))
      (push var out)
      (if default
          (push (list 'or get-val default) out)
          (push get-val out))
      (reverse out))))

(defmacro let-env (bindings &body body)
  "Binds variables based on environment variables, with support for different types and default values.

   Each binding in `bindings` is a list of the form (var env-var &key type default), where:
   - `var` is the symbol to bind.
   - `env-var` is the name of the environment variable to read.
   - `type` (optional) specifies how to parse the value. Supported types are:
     - :boolean: Parses the value as a boolean using `otel-env-boolean`.
     - :integer, :fixnum, :real, :number: Parses the value as an integer using `otel-env-int`.
     - :plist: Parses the value as a property list using `otel-env-plist`.
     - Default: Uses `uiop:getenv` directly.
   - `default` (optional): If provided, uses this value if the environment variable is not set.

   Example:
   (let-env ((var1 \"ENV_VAR1\" :type boolean :default nil)
             (var2 \"ENV_VAR2\" :type integer :default 42))
     (format nil \"~a ~a\" var1 var2)

   This macro is useful for reading and parsing environment variables in a structured way, with type safety and default values."
  `(let ,(loop for spec in bindings collect (apply #'env-var-spec-to-binding spec))
     ,@body))

(defun tracer-from-env ()
  "Set up OpenTelemetry resource, scope, and service name from standard environment variables.

   Reads the following environment variables:
   - OTEL_SERVICE_NAME: Sets the service name for the resource
   - OTEL_RESOURCE_ATTRIBUTES: Sets additional resource attributes
   - OTEL_SDK_DISABLED: If set to 'true', disables OpenTelemetry
   - OTEL_EXPORTER_OTLP_ENDPOINT: Sets the OTLP endpoint for trace export

   Returns the tracer if setup was successful, NIL if disabled.

   Args:
     default-resource-attributes: A plist of default attributes to merge with the environment attributes."
  (let-env ((service-name "OTEL_SERVICE_NAME" :default "unknown_service")
            (sdk-disabled "OTEL_SDK_DISABLED" :type boolean)
            (otlp-endpoint "OTEL_EXPORTER_OTLP_ENDPOINT")
            (otlp-insecure "OTEL_EXPORTER_OTLP_INSECURE" :type boolean)
            (otlp-headers "OTEL_EXPORTER_OTLP_HEADERS" :type plist)
            (otel-resource-attributes "OTEL_RESOURCE_ATTRIBUTES" :type plist))
    (if (or sdk-disabled *sdk-disabled*)
        (setf *sdk-disabled* t)
        (progn
          ;; Set up the resource with service name and default attributes
          (setf *resource* (create-resource (append otel-resource-attributes
                                                    (list :service.name service-name
                                                          :telemetry.sdk.language "common-lisp"
                                                          :telemetry.sdk.name "cl-opentelemetry"
                                                          :telemetry.sdk.version (asdf-version cl-opentelemetry)))))

          ;; Update the scope with the service name
          (setf *scope* (otel.common:make-instrumentation-scope
                         :name "opentelemetry-cl"
                         :version (asdf-version cl-opentelemetry)
                         :attributes (list :service.name service-name)))

          ;; Set up the tracer with the OTLP endpoint if provided
          (setf *tracer* (make-tracer :export-fn (make-otlp-protobuf-exporter-fn otlp-endpoint otlp-headers :insecure otlp-insecure)))))))
