(in-package #:telemetry-protocol/tests)

;;; The cases of https://github.com/w3c/trace-context/blob/main/test/test.py at strict
;;; level 2. As there, a service gets the headers and sends headers on.

(defparameter *trace* "12345678901234567890123456789012")
(defparameter *span* "1234567890123456")
(defparameter *parent* (format nil "00-~a-~a-01" *trace* *span*))

(defun header (name headers)
  (cdr (assoc name headers :test #'string=)))

(defun serve (headers &key baggage)
  "The headers that a service which got HEADERS sends to the next one."
  (let ((*telemetry-backend* (make-recording-telemetry-backend))
        (*current-span* nil)
        (*current-trace-id* nil))
    (with-span ("GET /" :kind :server :parent (extract-trace-context headers))
      (with-span ("call" :kind :client)
        (inject-trace-context :baggage baggage)))))

(defun sent-trace (headers)
  (trace-context-trace-id (extract-trace-context (serve headers))))

(defun sent-state (&rest states)
  "The tracestate sent on for these headers, together with a valid traceparent."
  (header "tracestate"
          (serve (acons "traceparent" *parent*
                        (loop for state in states collect (cons "tracestate" state))))))

(deftest w3c-traceparent-missing
  (ok (= 55 (length (header "traceparent" (serve '())))))
  (ok (null (header "tracestate" (serve '(("tracestate" . "foo=1"))))) "tracestate alone"))

(deftest w3c-traceparent-goes-on
  (dolist (value (list *parent*
                       (substitute #\c #\0 *parent* :end 2)
                       (format nil "cc-~a-~a-01-what-the-future-will-be-like" *trace* *span*)
                       (format nil " ~a" *parent*)
                       (format nil "~c~a" #\Tab *parent*)
                       (format nil "~a " *parent*)
                       (format nil "~a~c" *parent* #\Tab)
                       (format nil "~c ~a ~:*~:*~c" #\Tab *parent*)))
    (let ((sent (extract-trace-context (serve (list (cons "traceparent" value))))))
      (ok (equal *trace* (trace-context-trace-id sent)) value)
      (ok (string/= *span* (trace-context-span-id sent)) "a new parent id")))
  (dolist (name '("TraceParent" "TrAcEpArEnT" "TRACEPARENT"))
    (ok (equal *trace* (sent-trace (list (cons name *parent*)))) name)))

(deftest w3c-traceparent-is-refused
  (dolist (value (list (format nil "~a." *parent*)
                       (format nil "~a-what-the-future-will-be-like" *parent*)
                       (format nil "cc-~a-~a-01.what-the-future-will-be-like" *trace* *span*)
                       (format nil "ff-~a-~a-01" *trace* *span*)
                       (format nil ".0-~a-~a-01" *trace* *span*)
                       (format nil "0.-~a-~a-01" *trace* *span*)
                       (format nil "000-~a-~a-01" *trace* *span*)
                       (format nil "0000-~a-~a-01" *trace* *span*)
                       (format nil "0-~a-~a-01" *trace* *span*)
                       (format nil "00-~a-~a-01" (make-string 32 :initial-element #\0) *span*)
                       (format nil "00-.~a-~a-01" (subseq *trace* 1) *span*)
                       (format nil "00-~a.-~a-01" (subseq *trace* 1) *span*)
                       (format nil "00-~a3-~a-01" *trace* *span*)
                       (format nil "00-~a-~a-01" (subseq *trace* 1) *span*)
                       (format nil "00-~a-0000000000000000-01" *trace*)
                       (format nil "00-~a-.~a-01" *trace* (subseq *span* 1))
                       (format nil "00-~a-~a.-01" *trace* (subseq *span* 1))
                       (format nil "00-~a-~a7-01" *trace* *span*)
                       (format nil "00-~a-~a-01" *trace* (subseq *span* 1))
                       (format nil "00-~a-~a-.0" *trace* *span*)
                       (format nil "00-~a-~a-0." *trace* *span*)
                       (format nil "00-~a-~a-001" *trace* *span*)
                       (format nil "00-~a-~a-1" *trace* *span*)
                       (format nil "00-~aA-~a-01" (subseq *trace* 1) *span*)
                       "" "-"))
    (ok (null (extract-trace-context (list (cons "traceparent" value)))) (format nil "~s" value))
    (ok (string/= *trace* (sent-trace (list (cons "traceparent" value)))) "a new trace"))
  (dolist (name '("trace-parent" "trace.parent"))
    (ok (string/= *trace* (sent-trace (list (cons name *parent*)))) name))
  (ok (null (extract-trace-context (list (cons "traceparent" *parent*)
                                         (cons "traceparent" *parent*))))
      "sent twice"))

(deftest w3c-flags
  (flet ((flags (in)
           (trace-context-flags
            (extract-trace-context
             (serve `(("traceparent" . ,(format nil "00-~a-~a-~a" *trace* *span* in))))))))
    (ok (= 2 (flags "02")) "random goes on")
    (ok (= 0 (flags "00")) "not sampled goes on")
    (ok (= 3 (flags "ff")) "unknown flags do not")))

(deftest w3c-tracestate-goes-on
  (loop for (want . states) in
        `(("foo=1,bar=2" "foo=1,bar=2")
          (nil "")
          ("foo=1" "foo=1" "")
          ("foo=1" "" "foo=1")
          ("foo=1,bar=2,rojo=1,congo=2,baz=3" "foo=1,bar=2" "rojo=1,congo=2" "baz=3")
          ("foo=1,foo=2" "foo=1" "foo=2")
          ("foo=1,bar=2,baz=3" ,(substitute #\Tab #\_ "foo=1 _ , _ bar=2, _ baz=3"))
          ("foo=1" ,(substitute #\Tab #\_ "_ foo=1 _"))
          ("foo@=1,bar=2" "foo@=1,bar=2")
          ("foo@@bar=1,bar=2" "foo@@bar=1,bar=2")
          ("foo@bar@baz=1,bar=2" "foo@bar@baz=1,bar=2"))
        do (ok (equal want (apply #'sent-state states)) (format nil "~s" states)))
  (let* ((value (remove #\, (remove #\= (coerce (loop for code from 32 to 126
                                                      collect (code-char code))
                                                'string))))
         (member (format nil "abcdefghijklmnopqrstuvwxyz0123456789_-*/@a-z0-9_-*/=~a" value)))
    (ok (equal member (sent-state member)) "all characters"))
  (dolist (key (list (make-string 256 :initial-element #\z)
                     (format nil "~a@~a" (make-string 241 :initial-element #\t)
                             (make-string 14 :initial-element #\v))))
    (ok (equal (format nil "foo=1,~a=1" key) (sent-state (format nil "foo=1,~a=1" key))))))

(defun members (from to)
  (format nil "~{bar~2,'0d=~:*~2,'0d~^,~}" (loop for i from from to to collect i)))

(deftest w3c-tracestate-is-refused
  (dolist (state (list "foo =1" "FOO=1" "foo.bar=1" "@foo=1,bar=2" "foo=bar=baz" "foo=,bar=3"
                       (format nil "foo=1,~a=1" (make-string 257 :initial-element #\z))
                       (format nil "foo=~a" (make-string 257 :initial-element #\z))
                       (format nil "foo=~a" (code-char 233))
                       (format nil "foo=1~aX: y" (coerce '(#\Return #\Newline) 'string))))
    (ok (null (sent-state state)) (format nil "~s" state)))
  (ok (equal (members 1 32) (sent-state (members 1 10) (members 11 32))) "32 members")
  (ok (null (sent-state (members 1 10) (members 11 33))) "33 members"))

;;; The rest of this file is about our own choices.

(deftest remote-parent-of-a-span
  (let* ((b (make-recording-telemetry-backend))
         (context (extract-trace-context (list (cons "traceparent" *parent*)))))
    (with-span ("server" :backend b :parent context) nil)
    (let ((span (first (recorded-spans b))))
      (ok (equal *trace* (telemetry-span-trace-id span)))
      (ok (equal *span* (telemetry-span-parent-id span))))
    (ok (trace-context-sampled-p context))
    (ok (equal (list (cons "traceparent" *parent*)) (inject-trace-context :span context))
        "a context goes on as it is")
    (ok (signals (start-span b "x" :parent "no") 'telemetry-error))))

(deftest headers-as-hash-table-and-environment
  (let ((table (make-hash-table :test #'equal)))
    (setf (gethash "traceparent" table) *parent*
          (gethash "tracestate" table) (list "a=1" "b=2"))
    (ok (equal "a=1,b=2" (trace-context-state (extract-trace-context table)))))
  (ok (extract-trace-context `(("PATH" . "/bin") (:traceparent . ,*parent*) ("X" . 1)))))

(deftest backends-without-spans-name-none-of-theirs
  (dolist (backend (list (make-noop-telemetry-backend) (make-aggregating-telemetry-backend)))
    (let ((*telemetry-backend* backend)
          (*current-span* nil)
          (headers (list (cons "traceparent" *parent*) (cons "tracestate" "a=1"))))
      (ok (not (records-spans-p backend)))
      (with-span ("root")
        (ok (null (inject-trace-context)) "no trace of our own"))
      (with-span ("server" :parent (extract-trace-context headers))
        (with-span ("client")
          (ok (equal headers (inject-trace-context)) "what came in goes on")))))
  (let ((*current-span* nil))
    (ok (null (inject-trace-context)) "no span")))

(defun baggage (&rest strings)
  (nth-value 1 (extract-trace-context
                (loop for string in strings collect (cons "baggage" string)))))

(deftest w3c-baggage-is-read
  (ok (equal '(("key1" "value1" "property1" "property2") ("key2" "value2")
               ("key3" "value3" "propertyKey=propertyValue"))
             (baggage "key1=value1;property1;property2, key2 = value2, key3=value3; propertyKey=propertyValue")))
  (ok (equal `(("userId" ,(format nil "Am~alie" (code-char 233))) ("serverNode" "DF 28")
               ("isProduction" "false"))
             (baggage "userId=Am%C3%A9lie,serverNode=DF%2028,isProduction=false")))
  (ok (equal '(("userId" "alice") ("serverNode" "DF 28") ("isProduction" "false"))
             (baggage "userId =   alice" "serverNode = DF%2028, isProduction = false")))
  (ok (equal `(("a" ,(string (code-char #xfffd)))) (baggage "a=%FF")) "not UTF-8")
  (ok (equal '(("a" "b=c+d") ("e" "")) (baggage "a=b=c+d,e=")))
  (ok (equal '(("ok" "1")) (baggage "no-value,=1,b c=1,x=\"q\",ok=1,,")) "malformed members")
  (ok (= 64 (length (baggage (format nil "~{k~d=1~^,~}" (loop for i below 100 collect i))))))
  (ok (equal '("a") (mapcar #'first (baggage (format nil "a=1,b=~a" (make-string 9000 :initial-element #\x)))))))

(deftest baggage-is-sent-only-by-choice
  (with-telemetry-attributes ("user.id" "alice" "tenant" "DF 28,x" :region 7 "api_key" "k-1")
    (ok (null (inject-trace-context)))
    (ok (null (header "baggage" (serve '(("baggage" . "userId=alice")))))
        "what came in stays here")
    (ok (equal '(("baggage" . "tenant=DF%2028%2Cx,region=7"))
               (inject-trace-context :baggage '("tenant" :region "missing"))))
    (ok (null (inject-trace-context :baggage '("api_key"))) "a secret key, named or not")
    (ok (null (search "hunter2" (header "baggage" (inject-trace-context
                                                  :baggage '(("note" "password=hunter2")))))))))

(deftest baggage-round-trip
  (let ((entries `(("key1" "value1" "property1" "k=v")
                   ("key2" ,(format nil "a+b %~a \"\\" (code-char 233)))
                   ("key3" ""))))
    (ok (equal entries (apply #'baggage
                              (mapcar #'cdr (inject-trace-context :baggage entries))))))
  (ok (signals (inject-trace-context :baggage '(("a b" "1"))) 'telemetry-error))
  (ok (signals (inject-trace-context :baggage '(("a" "1" "x,y"))) 'telemetry-error)))

(deftest baggage-limits
  (flet ((sent (entries) (baggage (header "baggage" (inject-trace-context :baggage entries)))))
    (ok (= 64 (length (sent (loop for i below 100 collect (list (format nil "k~d" i) "1"))))))
    (ok (equal '("a" "c")
               (mapcar #'first (sent `(("a" "1") ("b" ,(make-string 9000 :initial-element #\x))
                                       ("c" "1")))))
        "whole members only")))
