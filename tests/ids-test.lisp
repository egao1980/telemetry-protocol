(in-package #:telemetry-protocol/tests)

;;; #4: W3C trace-context ids — random per process, lowercase hex, not all zero.

(defun %w3c-id-p (id nchars)
  (and (stringp id)
       (= nchars (length id))
       (every (lambda (c) (find c "0123456789abcdef")) id)
       (notevery (lambda (c) (char= c #\0)) id)))

(deftest ids-are-w3c-shaped
  (let ((secrets-protocol:*secrets-backend* nil))
    (dotimes (i 50)
      (let ((span (make-telemetry-span :name "s")))
        (ok (%w3c-id-p (telemetry-span-trace-id span) 32))
        (ok (%w3c-id-p (telemetry-span-id span) 16))))))

(deftest ids-differ-between-calls
  (let ((secrets-protocol:*secrets-backend* nil))
    (let ((a (make-telemetry-span :name "a"))
          (b (make-telemetry-span :name "b")))
      (ok (string/= (telemetry-span-trace-id a) (telemetry-span-trace-id b)))
      (ok (string/= (telemetry-span-id a) (telemetry-span-id b))))))

(deftest ids-ignore-global-random-state
  (let ((secrets-protocol:*secrets-backend* nil)
        (seed (make-random-state nil)))
    (let ((a (let ((*random-state* (make-random-state seed)))
               (telemetry-span-trace-id (make-telemetry-span :name "a"))))
          (b (let ((*random-state* (make-random-state seed)))
               (telemetry-span-trace-id (make-telemetry-span :name "b")))))
      (ok (string/= a b)))))

;;; A secrets backend, when set, is the source. All-zero output is retried.

(defclass scripted-secrets (secrets-protocol:secrets-backend)
  ((chunks :initarg :chunks :accessor scripted-chunks)))

(defmethod secrets-protocol:backend-random-bytes ((b scripted-secrets) n)
  (let ((chunk (or (pop (scripted-chunks b)) (list n 7))))
    (make-array (first chunk) :element-type '(unsigned-byte 8)
                              :initial-element (second chunk))))

(deftest ids-come-from-secrets-backend
  (let ((secrets-protocol:*secrets-backend*
          (make-instance 'scripted-secrets
                         :chunks (list (list 16 0) (list 16 #xab)
                                       (list 8 #x0c)))))
    (let ((span (make-telemetry-span :name "s")))
      (ok (equal "abababababababababababababababab"
                 (telemetry-span-trace-id span)))
      (ok (equal "0c0c0c0c0c0c0c0c" (telemetry-span-id span))))))

;;; Fresh images must not repeat ids (SBCL seeds *random-state* the same way
;;; in every image). One child process; both sides pin *random-state* to the
;;; same seed, so ids taken from it would match.

#+sbcl
(defun %system-dirs (name &optional seen)
  (let ((sys (asdf:find-system name)))
    (if (or (null sys) (member (asdf:component-name sys) seen :test #'string=))
        seen
        (let ((seen (cons (asdf:component-name sys) seen)))
          (dolist (dep (asdf:system-depends-on sys) seen)
            (let ((dep-name (cond ((stringp dep) dep)
                                  ((and (consp dep) (eq :version (first dep)))
                                   (second dep)))))
              (when dep-name
                (setf seen (%system-dirs (asdf:primary-system-name dep-name) seen)))))))))

#+sbcl
(defun %child-trace-id ()
  (let* ((dirs (remove-duplicates
                (mapcar (lambda (n)
                          (namestring (asdf:system-source-directory n)))
                        (%system-dirs "telemetry-protocol"))
                :test #'string=))
         (load-form (format nil "(progn (setf asdf:*central-registry* '~s) ~
                                  (asdf:load-system \"telemetry-protocol\"))"
                            dirs))
         (id-form "(let ((*random-state* (sb-ext:seed-random-state 0)))
                     (format t \"~&ID:~a~%\"
                      (telemetry-protocol:telemetry-span-trace-id
                       (telemetry-protocol:make-telemetry-span :name \"x\"))))")
         (out (uiop:run-program
               (list (namestring sb-ext:*runtime-pathname*)
                     "--core" (namestring sb-ext:*core-pathname*)
                     "--noinform" "--non-interactive"
                     "--no-sysinit" "--no-userinit"
                     "--eval" "(require :asdf)"
                     "--eval" load-form
                     "--eval" id-form)
               :output :string :error-output :output :ignore-error-status t))
         (line (find-if (lambda (l) (and (> (length l) 3) (string= "ID:" l :end2 3)))
                        (uiop:split-string out :separator '(#\Newline)))))
    (unless line
      (format *error-output* "~&child image output:~%~a~%" out))
    (and line (string-trim " " (subseq line 3)))))

(deftest ids-differ-across-images
  #+sbcl
  (let ((child (%child-trace-id))
        (here (let ((*random-state* (sb-ext:seed-random-state 0)))
                (telemetry-span-trace-id (make-telemetry-span :name "x")))))
    (ok (%w3c-id-p child 32))
    (ok (string/= child here)))
  #-sbcl
  (skip "child image check is SBCL-only"))

;;; #13: ids drawn on several threads at once never repeat.

(defun %ids-from-threads (nthreads per-thread)
  (let* ((gate (stack-concurrency:make-semaphore))
         (threads
           (loop repeat nthreads
                 collect (stack-concurrency:make-thread
                          (lambda ()
                            (let ((secrets-protocol:*secrets-backend* nil))
                              (stack-concurrency:wait-on-semaphore gate)
                              (loop repeat per-thread
                                    collect (telemetry-span-id
                                             (make-telemetry-span :name "t")))))))))
    (stack-concurrency:signal-semaphore gate :count nthreads)
    (loop for th in threads append (stack-concurrency:join-thread th))))

(deftest ids-unique-across-threads
  (let ((ids (%ids-from-threads 8 10000))
        (seen (make-hash-table :test 'equal)))
    (dolist (id ids) (setf (gethash id seen) t))
    (ok (= 80000 (length ids)))
    (ok (every (lambda (id) (%w3c-id-p id 16)) ids))
    (ok (= 80000 (hash-table-count seen)))))

;;; The fallback path retries an all-zero draw too.

(deftest fallback-retries-all-zero
  (let ((secrets-protocol:*secrets-backend* nil)
        (draws (list (make-string 16 :initial-element #\0) "00000000000000a1")))
    (ok (equal "00000000000000a1"
               (telemetry-protocol::%hex-id 8 (lambda (n)
                                                 (declare (ignore n))
                                                 (pop draws)))))))
