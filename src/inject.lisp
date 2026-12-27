(in-package #:telemetry-protocol)

;;; Writing the W3C headers.

(defparameter *baggage-safe* "!#$&'()*/:<=>?@[]^`{|}"
  "What a baggage value may hold unencoded. + is left out: some readers take it for
a space.")

(defun %context-attribute (key)
  "The value of KEY in WITH-TELEMETRY-ATTRIBUTES, or NIL."
  (destructuring-bind (&optional spans &rest metrics) *telemetry-attributes*
    (flet ((value (attributes)
             (loop for (k v) on attributes by #'cddr
                   when (string= key (%attribute-key-string k)) return v)))
      (or (value spans) (value metrics)))))

(defun %baggage-entry (item)
  "ITEM of :BAGGAGE as (KEY VALUE PROPERTY...); NIL for a key without a value."
  (if (consp item)
      (destructuring-bind (key value &rest properties) item
        (list* (%attribute-key-string key) value properties))
      (let* ((key (%attribute-key-string item))
             (value (%context-attribute key)))
        (and value (list key value)))))

(defun %baggage-member (entry policy)
  "ENTRY as a list member. NIL when POLICY says that its key is secret."
  (destructuring-bind (key value &rest properties) entry
    (unless (%token-p key)
      (error 'telemetry-error :message (format nil "not a baggage key: ~s" key)))
    (let ((clean (redact-attributes policy (list key (if (stringp value)
                                                         value
                                                         (princ-to-string value))))))
      (when clean
        (format nil "~a=~a~{;~a~}" key
                (encoding-protocol:percent-encode (second clean) :safe *baggage-safe*)
                (loop for property in properties
                      collect (or (%baggage-property property)
                                  (error 'telemetry-error
                                         :message (format nil "not a baggage property: ~s"
                                                          property)))))))))

(defun %baggage-header (items)
  "The baggage header for ITEMS, whole members only up to the limits, or NIL."
  (let ((policy (or (%effective-redaction-policy) (make-default-redaction-policy)))
        (octets -1)
        (members '()))
    (dolist (entry (remove nil (mapcar #'%baggage-entry items)))
      (let ((member (%baggage-member entry policy)))
        (when (and member
                   (< (length members) *baggage-member-limit*)
                   (<= (+ octets 1 (length member)) *baggage-octet-limit*))
          (incf octets (1+ (length member)))
          (push member members))))
    (and members (format nil "~{~a~^,~}" (nreverse members)))))

(defun inject-trace-context (&key (span *current-span*) baggage)
  "The headers that make the receiver's spans children of SPAN: an alist with
traceparent, tracestate and baggage, each only when there is something to send.
SPAN is a span or a TRACE-CONTEXT.

BAGGAGE is what to tell the receiver, and by default nothing: it can be private,
and receivers pass it on. Each item is the key of a WITH-TELEMETRY-ATTRIBUTES
attribute, or an entry (KEY VALUE PROPERTY...) as EXTRACT-TRACE-CONTEXT returns
them. Secret keys are left out, by the redaction policy in force or else the
default one."
  (let ((context (if (trace-context-p span)
                     span
                     (and span (telemetry-span-context span))))
        (baggage (%baggage-header baggage)))
    (nconc
     (when context
       (list* (cons "traceparent"
                    (format nil "00-~a-~a-~(~2,'0x~)" (trace-context-trace-id context)
                            (trace-context-span-id context) (trace-context-flags context)))
              (when (trace-context-state context)
                (list (cons "tracestate" (trace-context-state context))))))
     (when baggage
       (list (cons "baggage" baggage))))))
