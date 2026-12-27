(in-package #:telemetry-protocol)

;;;; Redaction inside text (#28, #30): the value after a secret key, and the
;;;; password in a URL. When the end of a value is in doubt, more is redacted.
;;;; Every scan resumes where the last one stopped: the time is linear.

(defun %one-of (characters)
  (lambda (char) (find char characters)))

(defun %newline-char-p (char)
  (member char '(#\Newline #\Return)))

(defun %blank-char-p (char)
  (member char '(#\Space #\Tab)))

(defun %text-key-char-p (char)
  (or (alphanumericp char) (find char "-_.%")))

;;; Keys

(defun %decode-key (string)
  "STRING with its %XX and \\uXXXX escapes decoded."
  (with-output-to-string (out)
    (loop with pos = 0
          while (< pos (length string))
          do (let* ((char (char string pos))
                    (letter (and (char= char #\\)
                                 (position #\\ string :start pos :test #'char/=)))
                    (start (cond ((char= char #\%) (1+ pos))
                                 ((and letter (char= (char string letter) #\u)) (1+ letter))))
                    (end (and start (+ start (if (char= char #\%) 2 4))))
                    (code (and end
                               (<= end (length string))
                               (every (lambda (c) (digit-char-p c 16)) (subseq string start end))
                               (parse-integer string :start start :end end :radix 16))))
               (write-char (or (and code (code-char code)) char) out)
               (setf pos (if code end (1+ pos)))))))

(defun %text-secret-key-p (text key key-end separator patterns)
  "True when the word KEY to KEY-END, before the : or = at SEPARATOR, names a
secret: the word, the whole quoted key it ends, or it and the word before."
  (flet ((secretp (string patterns)
           (%secret-attribute-key-p (%decode-key string) patterns)))
    (let ((quote-pos (position-if (%one-of "\"'") text :start key-end :end separator))
          (before (position-if-not #'%blank-char-p text :end key :from-end t)))
      (cond
        ((secretp (subseq text key key-end) patterns))
        (quote-pos
         (let ((open (position (char text quote-pos) text
                               :start (max 0 (- key 100)) :end key :from-end t)))
           (and open (secretp (subseq text (1+ open) quote-pos) patterns))))
        ((and before (< (1+ before) key) (%text-key-char-p (char text before)))
         (let ((word (position-if-not #'%text-key-char-p text :end before :from-end t)))
           (secretp (format nil "~a-~a"
                            (subseq text (if word (1+ word) 0) (1+ before))
                            (subseq text key key-end))
                    (remove-if-not (lambda (p) (find-if (%one-of "-_") p)) patterns))))))))

(defun %text-separator (text key-end)
  "Position of the : or = that follows the key ending at KEY-END, or NIL."
  (let ((pos (position-if-not (lambda (c)
                                (or (%blank-char-p c) (%newline-char-p c)
                                    (find c "\"'`\\])*?!")))
                              text :start key-end)))
    (and pos (find (char text pos) ":=") pos)))

(defun %text-value-start (text key-end separator)
  "→ (values START STYLE). STYLE is :JSON (quoted key), :HEADER (key: value) or
:ASSIGN (key=value). The value may be on a later line."
  (let ((after (position-if-not (%one-of "=:>") text :start separator)))
    (values (or (and after
                     (position-if-not (lambda (c) (or (%blank-char-p c) (%newline-char-p c)))
                                      text :start after))
                (length text))
            (cond ((char= (char text separator) #\=) :assign)
                  ((find-if (%one-of "\"'") text :start key-end :end separator) :json)
                  (t :header)))))

;;; Value ends

(defun %text-quote-end (text open)
  "End of the string whose opening quote is at OPEN. Inside other strings the
quote has 1, 3, 7 … backslashes; twice as many, and the same again, are
escaped backslashes of the value."
  (flet ((backslashes (pos)
           (loop for i downfrom (1- pos) to 0
                 while (char= (char text i) #\\) count t)))
    (loop with mark = (char text open)
          with depth = (backslashes open)
          with start = (1+ open)
          for pos = (position mark text :start start)
          for count = (and pos (backslashes pos))
          do (cond
               ((null pos) (return (length text)))
               ;; the string around it ends here
               ((< count depth) (return pos))
               ((/= depth (mod count (* 2 (1+ depth)))) (setf start (1+ pos)))
               ;; '' in YAML and SQL, "" in CSV
               ((and (zerop depth)
                     (< (1+ pos) (length text))
                     (char= mark (char text (1+ pos))))
                (setf start (+ pos 2)))
               (t (return (1+ pos)))))))

(defun %text-group-end (text start)
  "End of the [...] or {...} group at START, strings skipped."
  (loop with depth = 0
        with pos = start
        while (< pos (length text))
        do (case (char text pos)
             ((#\[ #\{) (incf depth) (incf pos))
             ((#\] #\}) (decf depth) (incf pos)
              (when (zerop depth) (return pos)))
             ((#\" #\') (setf pos (%text-quote-end text pos)))
             (t (incf pos)))
        finally (return (length text))))

(defun %text-key-column (text key)
  "Column where the entry with the key at KEY begins, a YAML - left out."
  (let* ((newline (position-if #'%newline-char-p text :end key :from-end t))
         (line (if newline (1+ newline) 0)))
    (- (or (position-if-not (%one-of '(#\Space #\Tab #\- #\?)) text :start line :end key)
           key)
       line)))

(defun %text-line-end (text start key)
  "End of the line at START with the lines that may belong to its value: deeper
than KEY, list items at its column, after a backslash, the rest of a PEM block."
  (loop with column = (%text-key-column text key)
        with pos = start
        for end = (or (position-if #'%newline-char-p text :start pos) (length text))
        for pem = (search "-----BEGIN" text :start2 pos :end2 end)
        do (if pem
               (let ((close (search "-----END" text :start2 pem)))
                 (unless close (return (length text)))
                 (setf pos (+ close (length "-----END"))))
               (let* ((next (position-if-not (lambda (c) (or (%blank-char-p c) (%newline-char-p c)))
                                             text :start end))
                      (indent (and next
                                   (- next 1 (position-if #'%newline-char-p text
                                                          :end next :from-end t)))))
                 (if (and next
                          (or (> indent column)
                              (and (= indent column) (char= (char text next) #\-))
                              (and (> end pos) (char= (char text (1- end)) #\\))))
                     (setf pos next)
                     (return end))))))

(defun %text-pair-end-p (text pos separators)
  "True when the delimiter at POS ends a pair: nothing more on the line, or
another key with one of SEPARATORS. Second value: where the look ahead stopped."
  (let ((next (position-if-not (lambda (c) (or (%blank-char-p c) (find c ",;&:}])\"'\\")))
                               text :start pos)))
    (if (or (null next) (%newline-char-p (char text next)))
        (values t (or next (length text)))
        (let* ((key-end (position-if-not (lambda (c) (or (%text-key-char-p c) (find c "[")))
                                         text :start next))
               (separator (and key-end (> key-end next)
                               (position-if-not (lambda (c)
                                                  (or (%blank-char-p c) (find c "\"'\\]")))
                                                text :start key-end))))
          (values (and separator (find (char text separator) separators) t)
                  next)))))

(defun %text-assign-end (text pos start key)
  "End of an unquoted key=value that begins at START, looked for from POS on."
  (loop
    (let ((end (position-if (lambda (c) (or (%newline-char-p c) (find c ",;&}])"))) text
                            :start pos)))
      (when (or (null end)
                (%newline-char-p (char text end))
                ;; Digest a="1", b="2"
                (find-if #'%blank-char-p text :start pos :end end))
        (return (%text-line-end text start key)))
      (multiple-value-bind (endp next) (%text-pair-end-p text end ":=")
        (when endp
          (let ((line (if (and (< next (length text)) (%newline-char-p (char text next)))
                          (%text-line-end text start key)
                          next)))
            (return (if (> line next) line end))))
        (setf pos (max next (1+ end)))))))

(defun %text-scalar-end (text start key)
  "End of a JSON number or word at START, or NIL when it is none."
  (let* ((end (or (position-if-not (lambda (c) (or (alphanumericp c) (find c "+-._")))
                                   text :start start)
                  (length text)))
         (next (position-if-not (lambda (c) (or (%blank-char-p c) (find c ",}]")))
                                text :start end)))
    (when (> end start)
      (cond ((null next) end)
            ((%newline-char-p (char text next))
             (let ((line (%text-line-end text start key)))
               (if (> line next) line end)))
            ((and (find-if (%one-of ",}]") text :start end :end next)
                  (find (char text next) "\"'\\{["))
             end)))))

(defun %text-closed-p (text end style)
  "True when what follows the quoted or bracketed value that ends at END is not
more of the value."
  (let* ((next (position-if-not #'%blank-char-p text :start end))
         (char (and next (char text next)))
         (after (and next (< (1+ next) (length text)) (char text (1+ next)))))
    (cond
      ((or (null next) (%newline-char-p char)) t)
      ((find char ",;&}])")
       (ecase style
         (:json t)
         (:header (and (not (find char ";&")) (%text-pair-end-p text next ":")))
         (:assign (values (%text-pair-end-p text next ":=")))))
      ((> next end) (or (char= char #\#) (and (eq style :assign) (not (find char "\"'")))))
      ;; the end of a string around it
      ((find char "\"'`")
       (or (null after) (%blank-char-p after) (%newline-char-p after) (find after ",;:}])>\\")))
      ((char= char #\\) (and after (find after "nrt\"\\")))
      (t (and (eq style :assign) (find char "<>/|"))))))

(defun %text-value-end (text start style key)
  "→ (values END REPLACEMENT) for the value at START."
  (flet ((unquoted-end (pos)
           (ecase style
             (:assign (%text-assign-end text pos start key))
             (:json (or (%text-scalar-end text start key) (%text-line-end text start key)))
             (:header (%text-line-end text start key)))))
    (let* ((quote-pos (position #\\ text :start start :test #'char/=))
           (quoted (and quote-pos (find (char text quote-pos) "\"'")))
           (end (cond (quoted (%text-quote-end text quote-pos))
                      ((find (char text start) "[{") (%text-group-end text start)))))
      (cond
        ((null end) (values (unquoted-end start) "[REDACTED]"))
        ((not (%text-closed-p text end style))
         ;; the value can end lines below START
         (values (max (unquoted-end end) (%text-line-end text end key)) "[REDACTED]"))
        (quoted
         (let ((mark (subseq text start (1+ quote-pos))))
           (values end (concatenate 'string mark "[REDACTED]" mark))))
        (t (values end "[REDACTED]"))))))

;;; URLs

(defun %text-after-slashes (text colon)
  "Position after the // that follows COLON, also written \\/\\/, or NIL."
  (loop with pos = (1+ colon)
        repeat 2
        do (setf pos (position #\\ text :start pos :test #'char/=))
           (unless (and pos (char= (char text pos) #\/)) (return nil))
           (incf pos)
        finally (return pos)))

(defun %text-url-secret (text start)
  "→ (values BEGIN END NEXT) for the URL whose authority begins at START: the
password, or a user name that stands alone and may be a token. BEGIN is NIL
when there is none."
  (flet ((end-of (characters)
           (or (position-if (lambda (c)
                              (or (%blank-char-p c) (%newline-char-p c) (find c characters)))
                            text :start start)
               (length text))))
    (let* ((end (end-of "/?#\\\"<>"))
           (at (position #\@ text :start start :end end :from-end t))
           (colon (position #\: text :start start :end (or at end)))
           (next end))
      ;; a password may hold an unescaped / ? or #: up to the last @ of the URL,
      ;; unless a port follows the colon
      (when (and colon
                 (or at
                     (and (char/= (char text start) #\[)
                          (find-if-not #'digit-char-p text :start (1+ colon) :end end))))
        (setf next (end-of "\"<>")
              at (position #\@ text :start start :end next :from-end t)))
      (if at
          (values (if colon (1+ colon) start) at at)
          (values nil nil next)))))

(defun %redact-url-passwords (text)
  (with-output-to-string (out)
    (loop with pos = 0
          for colon = (position #\: text :start pos)
          for start = (and colon (%text-after-slashes text colon))
          while colon
          do (if (and start (< start (length text)))
                 (multiple-value-bind (begin end next) (%text-url-secret text start)
                   (write-string text out :start pos :end (or begin next))
                   (when (and begin (< begin end))
                     (write-string "[REDACTED]" out))
                   (setf pos next))
                 (progn (write-string text out :start pos :end (1+ colon))
                        (setf pos (1+ colon))))
          finally (write-string text out :start pos))))

;;; Keys and values

(defun %redact-key-values (text patterns)
  (with-output-to-string (out)
    (loop with pos = 0
          for key = (position-if #'%text-key-char-p text :start pos)
          while key
          do (let* ((key-end (or (position-if-not #'%text-key-char-p text :start key)
                                 (length text)))
                    (separator (%text-separator text key-end)))
               (write-string text out :start pos :end key-end)
               (setf pos key-end)
               (when (and separator
                          (%text-secret-key-p text key key-end separator patterns))
                 (multiple-value-bind (start style) (%text-value-start text key-end separator)
                   (when (< start (length text))
                     (multiple-value-bind (end replacement)
                         (%text-value-end text start style key)
                       (when (< start end)
                         (write-string text out :start key-end :end start)
                         (write-string replacement out)
                         (setf pos end)))))))
          finally (write-string text out :start pos))))

(defgeneric redact-text (policy text)
  (:documentation "TEXT with the values of secret keys replaced by [REDACTED]:
JSON members, key=value and \"Key: value\" lines, by the key patterns of POLICY
(as REDACT-ATTRIBUTES), over several lines too. The password in a URL,
scheme://user:password@host, as well. When the end of a value is in doubt, more
is replaced. NIL policy is identity. A secret with no key next to it is not
found.")
  (:method ((policy null) text)
    text)
  (:method ((policy redaction-policy) text)
    (check-type text string)
    (%redact-key-values (%redact-url-passwords text) (redaction-policy-patterns policy))))
