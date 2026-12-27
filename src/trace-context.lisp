(in-package #:telemetry-protocol)

;;; Reading the W3C headers: traceparent and tracestate (Trace Context), baggage.
;;; They come from outside: what does not follow the grammar is ignored, never an error.

(defclass trace-context ()
  ((trace-id :initarg :trace-id :reader trace-context-trace-id)
   (span-id :initarg :span-id :reader trace-context-span-id)
   (flags :initarg :flags :initform 1 :reader trace-context-flags
          :documentation "Bit 0: sampled. Bit 1: the trace id is random.")
   (state :initarg :state :initform nil :reader trace-context-state
          :documentation "The tracestate list as a string, or NIL."))
  (:documentation "The place of a span in a trace, as traceparent and tracestate say it.
A :PARENT for START-SPAN and WITH-SPAN."))

(defun trace-context-p (x)
  (typep x 'trace-context))

(defun trace-context-sampled-p (context)
  (logbitp 0 (trace-context-flags context)))

(defmethod print-object ((context trace-context) stream)
  (print-unreadable-object (context stream :type t)
    (format stream "~a ~a ~2,'0x" (trace-context-trace-id context)
            (trace-context-span-id context) (trace-context-flags context))))

(defparameter *header-space* (coerce '(#\Space #\Tab) 'string))

(defun %trim (string)
  (string-trim *header-space* string))

(defun %split (string separator)
  (loop for start = 0 then (1+ end)
        for end = (position separator string :start start)
        collect (%trim (subseq string start end))
        while end))

(defun %header-values (headers name)
  "The values of the header NAME, in order, in an alist or a hash table; any case."
  (let ((values '()))
    (flet ((note (key value)
             (when (and (typep key '(or string symbol)) (string-equal key name))
               (dolist (v (if (listp value) value (list value)))
                 (when (stringp v) (push v values))))))
      (if (hash-table-p headers)
          (maphash #'note headers)
          (loop for (key . value) in headers do (note key value))))
    (nreverse values)))

;;; traceparent

(defun %lower-hex-p (string)
  (every (lambda (c) (find c "0123456789abcdef")) string))

(defun %id-p (string)
  (and (%lower-hex-p string) (find #\0 string :test #'char/=)))

(defun %parse-traceparent (string)
  "Trace id, span id and flags, or NIL. A version after 00 is read as 00, and may
go on after a further dash."
  (let* ((s (%trim string))
         (n (length s)))
    (when (and (>= n 55)
               (char= #\- (char s 2) (char s 35) (char s 52))
               (%lower-hex-p (subseq s 0 2))
               (string/= "ff" s :end2 2)
               (or (= n 55)
                   (and (string/= "00" s :end2 2) (char= #\- (char s 55))))
               (%id-p (subseq s 3 35))
               (%id-p (subseq s 36 52))
               (%lower-hex-p (subseq s 53 55)))
      (values (subseq s 3 35) (subseq s 36 52)
              ;; the two flags with a meaning; the others are sent as 0
              (logand #b11 (parse-integer s :start 53 :end 55 :radix 16))))))

;;; tracestate

(defun %state-key-p (string)
  (flet ((alnum (c) (or (char<= #\a c #\z) (char<= #\0 c #\9))))
    (and (<= 1 (length string) 256)
         (alnum (char string 0))
         (every (lambda (c) (or (alnum c) (find c "_-*/@"))) string))))

(defun %state-value-p (string)
  (and (<= 1 (length string) 256)
       (every (lambda (c) (and (char<= #\Space c #\~) (not (find c ",=")))) string)))

(defun %parse-tracestate (strings)
  "The members of all the headers as one list in a string. NIL when there is none,
one is malformed or there are more than 32."
  (let ((members (loop for string in strings
                       append (remove "" (%split string #\,) :test #'string=))))
    (when (and (<= 1 (length members) 32)
               (every (lambda (member)
                        (let ((split (position #\= member)))
                          (and split
                               (%state-key-p (subseq member 0 split))
                               (%state-value-p (subseq member (1+ split))))))
                      members))
      (format nil "~{~a~^,~}" members))))

;;; baggage

(defparameter *baggage-member-limit* 64)
(defparameter *baggage-octet-limit* 8192)

(defun %token-p (string)
  "Is STRING an HTTP token, as a baggage key must be?"
  (and (plusp (length string))
       (every (lambda (c)
                (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9)
                    (find c "!#$%&'*+-.^_`|~")))
              string)))

(defun %baggage-value-p (string)
  (every (lambda (c) (and (char< #\Space c (code-char 127)) (not (find c "\",;\\"))))
         string))

(defun %baggage-pair (string)
  "Key and undecoded value of KEY=VALUE, the value NIL without =; NIL if malformed."
  (let* ((split (position #\= string))
         (key (%trim (subseq string 0 split)))
         (value (and split (%trim (subseq string (1+ split))))))
    (when (and (%token-p key) (%baggage-value-p value))
      (values key value))))

(defun %baggage-property (string)
  "The property STRING without blanks around its =, or NIL if malformed."
  (multiple-value-bind (key value) (%baggage-pair string)
    (and key (format nil "~a~@[=~a~]" key value))))

(defun %parse-baggage (strings)
  "Entries (KEY VALUE PROPERTY...) of all the headers, up to the limits of the
specification. A malformed member or property is left out."
  (let ((octets 0)
        (entries '()))
    (dolist (member (loop for string in strings append (%split string #\,)))
      (incf octets (1+ (length member)))
      (when (or (> (1- octets) *baggage-octet-limit*)
                (= (length entries) *baggage-member-limit*))
        (return))
      (destructuring-bind (pair &rest properties) (%split member #\;)
        (multiple-value-bind (key value) (%baggage-pair pair)
          (when value
            (push (list* key (encoding-protocol:percent-decode value :lenient t)
                         (remove nil (mapcar #'%baggage-property properties)))
                  entries)))))
    (nreverse entries)))

(defun extract-trace-context (headers)
  "The TRACE-CONTEXT that HEADERS carry, or NIL, and their baggage as a list of
entries (KEY VALUE PROPERTY...). HEADERS is an alist or a hash table of strings;
the case of names does not matter, so the environment variables TRACEPARENT,
TRACESTATE and BAGGAGE work too. Give the context to WITH-SPAN as :PARENT.
Malformed headers are ignored. The baggage is what the sender claims: check it
before you rely on it."
  (values
   (let ((parents (%header-values headers "traceparent")))
     (when (= 1 (length parents))
       (multiple-value-bind (trace-id span-id flags) (%parse-traceparent (first parents))
         (when trace-id
           (make-instance 'trace-context
                          :trace-id trace-id :span-id span-id :flags flags
                          :state (%parse-tracestate
                                  (%header-values headers "tracestate")))))))
   (%parse-baggage (%header-values headers "baggage"))))
