(in-package #:repl-protocol)

;;; A Swank-family wire connection: one socket, one reader thread that
;;; dispatches :RETURN by continuation id and queues everything else.
;;; Backends (swank, slynk) subclass it and map protocol GFs to RPCs.

(defclass wire-connection (repl-connection)
  ((socket :initarg :socket :reader wire-socket)
   (host :initarg :host :initform "127.0.0.1" :reader wire-host)
   (port :initarg :port :initform nil :reader wire-port)
   (stream :initarg :stream :reader wire-stream)
   (rpc-package :initarg :rpc-package :reader wire-connection-rpc-package
                :documentation "Package of the server's RPC functions, e.g. \"SWANK\".")
   (lock :initform (bt2:make-lock :name "repl wire") :reader wire-lock)
   (send-lock :initform (bt2:make-lock :name "repl wire send") :reader wire-send-lock)
   (cv :initform (bt2:make-condition-variable) :reader wire-cv)
   (next-id :initform 0 :accessor wire-next-id)
   (pending :initform (make-hash-table) :reader wire-pending
            :documentation "Continuation id → (:waiting) / (:ok value) / (:abort reason).")
   (debuggers :initform '() :accessor wire-debuggers
              :documentation "Active DEBUGGER-STATEs, innermost first.")
   (debug-serial :initform 0 :accessor wire-debug-serial)
   (output :initform (make-string-output-stream) :accessor wire-output)
   (events :initform '() :accessor wire-events)
   (indentation :initform '() :accessor wire-indentation)
   (channels :initform (make-hash-table) :reader wire-channels
             :documentation "Remote id → REPL-CHANNEL.")
   (next-channel-id :initform 0 :accessor wire-next-channel-id)
   (event-listener :initform nil :initarg :event-listener :accessor wire-event-listener)
   (closed :initform nil :accessor wire-closed)
   (ended-by-image :initform nil :accessor wire-ended-by-image
                   :documentation "True when the image, not REPL-DISCONNECT, ended the connection.")
   (released :initform nil :accessor wire-released
             :documentation "True once the socket has been shut down and closed.")
   (close-reason :initform nil :accessor wire-close-reason)
   (reader :initform nil :accessor wire-reader-thread)
   (waits :initform '() :accessor wire-waits
          :documentation "One (REQUEST-ID CLIENT-THREAD IMAGE-THREAD) per running WIRE-AWAIT, newest first.")
   (read-string-function :initarg :read-string-function :initform (constantly "")
                         :accessor wire-read-string-function
                         :documentation "Called with (thread tag) when the image reads *standard-input*.")
   (prompt-function :initarg :prompt-function :initform (constantly nil)
                    :accessor wire-prompt-function
                    :documentation "Called with (kind thread tag prompt) when the image asks the
client a question: KIND :READ-FROM-MINIBUFFER (PROMPT, answer a string or NIL)
or :Y-OR-N-P (answer T or NIL). NIL is what SLIME sends for C-g: the image
gets no value, so an interactive restart or prompt fails at once."))
  (:documentation "A REPL-CONNECTION over a framed socket wire (Swank/Slynk style): a reader thread, pending requests and debugger states."))

(defun wire-log (level conn message &rest fields)
  "Log MESSAGE with FIELDS and the address of CONN (or NIL). A log backend that
fails must not end a reader thread or a request. Never call it with a lock of
CONN held: the backend may use the connection."
  (when (stack-log:level-enabled-p level)
    (handler-case
        (apply (ecase level
                 (:debug #'stack-log:debug)
                 (:info #'stack-log:info)
                 (:warn #'stack-log:warn))
               message
               (if conn
                   (list* :repl (format nil "~A:~@[~D~]" (wire-host conn) (wire-port conn)) fields)
                   fields))
      (error () nil)))
  nil)

(defun log-wire-error (conn what error)
  "ERROR ended WHAT and goes no further: a warning, and only a debug message once
CONN is closed, when failures are expected."
  (wire-log (if (wire-closed conn) :debug :warn) conn (format nil "~A failed" what)
            :error (princ-to-string error)))

(defun random-token ()
  "Eight random letters and digits."
  (format nil "~36,8,'0R" (random (expt 36 8) (make-random-state t))))

(defun deadline-after (seconds)
  "The internal real time SECONDS from now, an integer. ABCL counts from the
epoch: a float tick count there rounds to minutes."
  (+ (get-internal-real-time) (round (* seconds internal-time-units-per-second))))

(defun connect-wire-stream (host port connect-timeout write-timeout)
  "IO-SOCKET:DEADLINE-STREAM to HOST:PORT. No read timeout: the reader thread
waits for events as long as the connection lives, and a request's wait for its
reply is bounded by its own :TIMEOUT (*REPL-TIMEOUT*). Failures become
REPL-CONNECTION-ERROR with the io-socket (or usocket resolver) condition as
cause."
  (handler-case
      (io-socket:socket-connect host port :connect-timeout connect-timeout
                                          :write-timeout write-timeout)
    ((or io-socket:io-timeout io-socket:io-socket-error
         usocket:socket-error usocket:ns-error)
        (e)
      (error 'repl-connection-error
             :message (format nil "cannot connect to ~A:~D" host port) :cause e))))

(defun open-wire-connection (class host port &rest initargs
                             &key (connect-timeout *connect-timeout*)
                               (write-timeout *write-timeout*)
                             &allow-other-keys)
  "Connect to HOST:PORT and start the reader thread. → instance of CLASS.
CONNECT-TIMEOUT bounds the TCP connect, WRITE-TIMEOUT is the idle window of
every send (seconds or NIL; defaults *CONNECT-TIMEOUT*, *WRITE-TIMEOUT*).
The other INITARGS go to MAKE-INSTANCE."
  (let* ((stream (connect-wire-stream host port connect-timeout write-timeout))
         (conn (apply #'make-instance class
                      :socket (io-socket:deadline-stream-socket stream)
                      :host host :port port :stream stream
                      (alexandria:remove-from-plist initargs :connect-timeout :write-timeout))))
    (setf (wire-reader-thread conn)
          (bt2:make-thread (lambda () (reader-loop conn))
                           :name (format nil "repl wire reader ~A:~D" host port)))
    (wire-log :debug conn "repl connected")
    (wire-after-open conn)
    conn))

(defgeneric wire-after-open (connection)
  (:documentation "Called by OPEN-WIRE-CONNECTION once the reader runs. Must not
wait for a reply: the server may be slow or silent.")
  (:method ((connection t)) nil))

(defun wire-send (conn form)
  "Write FORM as one message. A write that makes no progress within the
connection's write timeout leaves a partial frame on the wire: the connection
is dropped and REPL-CONNECTION-ERROR is signalled with the IO-WRITE-TIMEOUT as
cause."
  (when (wire-closed conn)
    (error 'repl-connection-error :message (or (wire-close-reason conn) "connection is closed")))
  (let* ((octets (encode-message form)) ; signals before anything is on the wire
         (stream (wire-stream conn))
         (failure
           (bt2:with-lock-held ((wire-send-lock conn))
             (handler-case (progn (write-sequence octets stream) (finish-output stream) nil)
               (io-socket:io-timeout (e)
                 (list (format nil "write timed out (no progress for ~A s): the image stopped reading"
                               (io-socket:io-timeout-seconds e))
                       e))
               (stream-error (e)
                 (list "write failed" e))))))
    (when failure
      (destructuring-bind (message cause) failure
        (when (typep cause 'io-socket:io-timeout)
          ;; the frame is cut short: nothing more can be sent on this wire
          (bt2:with-lock-held ((wire-lock conn))
            (setf (wire-close-reason conn) (or (wire-close-reason conn) message)))
          (wire-close conn))
        (error 'repl-connection-error :message message :cause cause)))))

(defmacro ignoring-wire-errors ((conn what) &body body)
  "Run BODY, which does WHAT (a string) on CONN; a broken connection there is not
the caller's problem, only logged."
  `(handler-case (progn ,@body)
     ((or repl-error stream-error usocket:socket-error
          ;; usocket does not wrap shutdown(2) failures on every platform
          #+sbcl sb-bsd-sockets:socket-error)
         (e) (log-wire-error ,conn ,what e))))

(defun wire-close (conn)
  "Close CONN once: mark it closed, wake waiters, shut the socket down and join the reader thread."
  (when (bt2:with-lock-held ((wire-lock conn))
          (unless (wire-closed conn)
            (setf (wire-closed conn) t
                  (wire-close-reason conn) (or (wire-close-reason conn) "closed by client"))
            (bt2:condition-broadcast (wire-cv conn))
            t))
    (wire-log :debug conn "repl closed" :reason (wire-close-reason conn)))
  ;; Shut down first so the reader thread's blocking read returns, join it,
  ;; and only then free the descriptor: closing an fd another thread is
  ;; selecting on can corrupt SBCL's fd handling. Idempotent.
  (unless (bt2:with-lock-held ((wire-lock conn))
            (shiftf (wire-released conn) t))
    ;; wakes the reader's WAIT-READABLE on every OS (io-socket 0.3.0,
    ;; egao1980/io-protocol#12)
    (ignoring-wire-errors (conn "socket shutdown") (io-socket:deadline-stream-shutdown (wire-stream conn)))
    (dolist (channel (bt2:with-lock-held ((wire-lock conn))
                       (alexandria:hash-table-values (wire-channels conn))))
      (setf (repl-channel-closed-p channel) t)
      (let ((socket (repl-channel-output-socket channel)))
        (when socket
          (ignoring-wire-errors (conn "channel output shutdown") (usocket:socket-shutdown socket :io)))))
    (let ((reader (wire-reader-thread conn)))
      (when (and reader (not (eq reader (bt2:current-thread))))
        (loop repeat 200
              while (bt2:thread-alive-p reader)
              do (sleep 0.01))))
    ;; abort: never wait on a flush to a peer that stopped reading
    (ignoring-wire-errors (conn "socket close") (close (wire-stream conn) :abort t)))
  conn)

;;; Reader thread

(defun await-message (conn)
  "Wait, with no time limit, until the next message can be read. → T, or NIL
once the connection is closed. WIRE-CLOSE wakes the wait through
DEADLINE-STREAM-SHUTDOWN on every OS (io-socket 0.3.0)."
  (and (not (wire-closed conn))
       (io-socket:wait-readable (wire-stream conn))
       (not (wire-closed conn))))

(defun reader-loop (conn)
  ;; Thread boundary: any failure here (closed socket, bad frame, an SBCL
  ;; fd error after WIRE-CLOSE) ends the connection and is reported to
  ;; waiters through CLOSE-REASON instead of killing the thread.
  (let ((reason (handler-case
                    (progn (loop while (await-message conn)
                                 do (dispatch-event conn (read-message (wire-stream conn))))
                      "connection closed")
                  (error (e) (princ-to-string e))))
        (peer nil))
    (bt2:with-lock-held ((wire-lock conn))
      (unless (wire-closed conn)
        (setf peer t
              (wire-ended-by-image conn) t
              (wire-closed conn) t))
      (setf (wire-close-reason conn) (or (wire-close-reason conn) reason))
      (bt2:condition-broadcast (wire-cv conn)))
    ;; 0.6.0: the image ended it (exited, socket closed): tell the listener
    ;; once; a close by the client sends nothing
    (when peer
      (wire-log :debug conn "repl closed by the image" :reason (wire-close-reason conn))
      (notify-listener conn :closed (wire-close-reason conn)))))

(defun event-head (form)
  (and (consp form) (symbol-name-of (first form))))

(defgeneric parse-debugger-event (conn form)
  (:documentation "DEBUGGER-STATE from a (:debug thread level condition restarts frames conts) event."))

(defmethod parse-debugger-event ((conn wire-connection) form)
  (destructuring-bind (thread level condition restarts frames &optional (conts :unknown) &rest more) (rest form)
    (declare (ignore more))
    (make-instance 'debugger-state
                   :thread thread :level level
                   :continuations (if (listp conts) (remove-if-not #'integerp conts) :unknown)
                   :condition (if (consp condition) (first condition) condition)
                   :condition-type (and (consp condition) (second condition))
                   :restarts (loop for (name description) in restarts
                                   for i from 0
                                   collect (make-instance 'restart-info :index i :name name
                                                                        :description description))
                   :frames (mapcar #'parse-frame frames))))

(defun parse-frame (frame)
  (destructuring-bind (index description &optional plist) frame
    (make-instance 'frame-info :index index :description description
                               :restartable (and (listp plist) (wire-plist-get plist "RESTARTABLE")))))

(defun copy-channel-output (conn channel stream)
  "Copy what the image writes to STREAM into CHANNEL's output until its end. Text
is taken in blocks of what has arrived (#94). REPL-CHANNEL-OUTPUT-AT is NIL while
there is more to read."
  (let ((buffer (make-string 65536)))
    (loop for first = (read-char stream nil nil)
          while first
          do (bt2:with-lock-held ((wire-lock conn))
               (setf (repl-channel-output-at channel) nil))
             (setf (char buffer 0) first)
             (let ((end (loop for i from 1 below (length buffer)
                              for c = (and (listen stream) (read-char stream nil nil))
                              while c
                              do (setf (char buffer i) c)
                              finally (return i))))
               (bt2:with-lock-held ((wire-lock conn))
                 (write-string buffer (repl-channel-output channel) :end end)
                 (setf (repl-channel-output-at channel)
                       (if (listen stream) nil (get-internal-real-time)))
                 (bt2:condition-broadcast (wire-cv conn)))))))

(defun open-channel-output (conn channel port)
  "The image wants a dedicated output socket for CHANNEL on PORT (Slynk mrepl):
connect and copy its text into the channel's output buffer. The channel has the
socket until the image closes its side."
  (bt2:make-thread
   (lambda ()
     (let ((socket (handler-case (usocket:socket-connect (wire-host conn) port :element-type 'character)
                     (usocket:socket-error (e) (log-wire-error conn "channel output connect" e)))))
       (when socket
         (setf (repl-channel-output-socket channel) socket)
         ;; thread boundary: the socket is shut down when the connection closes
         (handler-case (copy-channel-output conn channel (usocket:socket-stream socket))
           (error (e) (log-wire-error conn "channel output" e)))
         (bt2:with-lock-held ((wire-lock conn))
           (setf (repl-channel-output-socket channel) nil
                 (repl-channel-output-at channel) 0)
           (bt2:condition-broadcast (wire-cv conn)))
         (ignoring-wire-errors (conn "channel output close") (usocket:socket-close socket)))))
   :name (format nil "repl channel ~A output" (repl-channel-remote-id channel))))

(defun answer-image (conn head thread tag default function)
  "Answer a question the image's THREAD asks (TAG) with what FUNCTION returns, as
a HEAD message, from another thread (the reader must go on). The image waits
for it: an error in FUNCTION becomes a warning and the answer DEFAULT (#96)."
  (bt2:make-thread
   (lambda ()
     (let ((answer (handler-case (let ((answer (funcall function)))
                                   (wire-form-string answer) ; it can be sent
                                   answer)
                     (error (e)
                       (warn "REPL ~(~A~) function failed: ~A" head e)
                       default))))
       (ignoring-wire-errors (conn "answer to the image") (wire-send conn (list head thread tag answer)))))
   :name "repl answer"))

(defun answer-prompt (conn kind args)
  "Answer a prompt of the image (ARGS: thread tag prompt …) with the connection's
prompt function."
  (destructuring-bind (thread tag &optional prompt &rest more) args
    (declare (ignore more))
    (let ((fn (wire-prompt-function conn)))
      (answer-image conn :emacs-return thread tag nil
                    (lambda () (funcall fn kind thread tag prompt))))))

(defun same-restarts-p (old new)
  "True when debugger states OLD and NEW offer the same restarts (names and descriptions)."
  (let ((before (debugger-state-restarts old))
        (after (debugger-state-restarts new)))
    (and (= (length before) (length after))
         (every (lambda (a b) (and (equal (restart-info-name a) (restart-info-name b))
                                   (equal (restart-info-description a) (restart-info-description b))))
                before after))))

(defun note-reply (conn id reply)
  "Keep REPLY for whoever waits for request ID. Nobody waits for an abandoned
request (its caller timed out and unwound), and a request sent without waiting,
as a restart is, has no entry: those replies are dropped. → true for a late
reply. Call with the lock held."
  (let ((state (first (gethash id (wire-pending conn)))))
    (if (member state '(nil :abandoned))
        (remhash id (wire-pending conn))
        (setf (gethash id (wire-pending conn)) reply))
    (eq state :abandoned)))

(defun dispatch-event (conn form)
  (let ((head (event-head form))
        (notice nil)
        (late nil))
    (bt2:with-lock-held ((wire-lock conn))
      (alexandria:switch (head :test #'equal)
        ("RETURN"
         (destructuring-bind (value id) (rest form)
           (when (note-reply conn id (if (and (consp value) (wire-symbol= (first value) "OK"))
                                         (list :ok (second value))
                                         (list :abort (and (consp value) (second value)))))
             (setf late id))))
        ("DEBUG"
         (let* ((state (parse-debugger-event conn form))
                (old (find-if (lambda (d) (and (equal (debugger-state-thread d) (debugger-state-thread state))
                                               (eql (debugger-state-level d) (debugger-state-level state))))
                              (wire-debuggers conn))))
           ;; #45: Slynk re-sends :debug for a pending level (after an abort back to
           ;; it). The same level stays the same state, with its request and restart
           ;; classes.
           (cond ((and old (same-restarts-p old state))
                  (setf state old))
                 (t
                  (when old
                    (unless (debugger-state-request-id state)
                      (setf (debugger-state-request-id state) (debugger-state-request-id old))))
                  (setf (wire-debuggers conn)
                        (cons state (remove-if (lambda (d) (and (equal (debugger-state-thread d) (debugger-state-thread state))
                                                                (>= (debugger-state-level d) (debugger-state-level state))))
                                               (wire-debuggers conn))))))
           (incf (wire-debug-serial conn))
           (setf notice (list :debug state))))
        ("DEBUG-RETURN"
         (destructuring-bind (thread level &rest more) (rest form)
           (declare (ignore more))
           (setf notice (list :debug-return (list thread level)))
           (setf (wire-debuggers conn)
                 (remove-if (lambda (d) (and (equal (debugger-state-thread d) thread)
                                             (>= (debugger-state-level d) level)))
                            (wire-debuggers conn)))))
        ("DEBUG-ACTIVATE" nil)
        ("WRITE-STRING"
         (write-string (second form) (wire-output conn))
         (setf notice (list :output (second form))))
        ("PING"
         (destructuring-bind (thread tag) (rest form)
           (bt2:make-thread (lambda () (ignoring-wire-errors (conn "pong")
                                         (wire-send conn (list :emacs-pong thread tag))))
                            :name "repl pong")))
        ("READ-STRING"
         (destructuring-bind (thread tag) (rest form)
           (let ((fn (wire-read-string-function conn)))
             (answer-image conn :emacs-return-string thread tag ""
                           (lambda () (funcall fn thread tag))))))
        ;; #10: an interactive restart or a prompt waits for this answer;
        ;; without one its thread hangs
        ("READ-FROM-MINIBUFFER" (answer-prompt conn :read-from-minibuffer (rest form)))
        ("Y-OR-N-P" (answer-prompt conn :y-or-n-p (rest form)))
        ("INDENTATION-UPDATE"
         (setf (wire-indentation conn)
               (append (second form) (wire-indentation conn)))
         (setf notice (list :indentation (second form))))
        ("CHANNEL-SEND"
         (destructuring-bind (remote-id message) (rest form)
           (let ((channel (gethash remote-id (wire-channels conn))))
             (cond (channel
                    (when (and (consp message) (wire-symbol= (first message) "PROMPT"))
                      (setf (repl-channel-package channel) (second message)))
                    (when (and (consp message) (wire-symbol= (first message) "OPEN-DEDICATED-OUTPUT-STREAM"))
                      (open-channel-output conn channel (second message)))
                    (vector-push-extend message (repl-channel-inbox channel))
                    (setf notice (list :channel (list channel message))))
                   ;; #87: what the image's code told NOTIFY (IMAGE-SUPPORT-CODE)
                   ((equal remote-id "repl-protocol")
                    (setf notice (list :image (rest message))))
                   (t
                    (push (make-instance 'repl-event :kind head :data (rest form)) (wire-events conn)))))))
        ("INVALID-RPC"
         (destructuring-bind (id message) (rest form)
           (when (note-reply conn id (list :abort message))
             (setf late id))))
        (t (push (make-instance 'repl-event :kind head :data (rest form)) (wire-events conn))))
      (bt2:condition-broadcast (wire-cv conn)))
    (when late (wire-log :debug conn "late reply dropped" :request late))
    (when notice
      (notify-listener conn (first notice) (second notice)))))

;;; Requests

(defun wire-latest-debugger (conn)
  "The newest DEBUGGER-STATE of CONN, or NIL."
  (bt2:with-lock-held ((wire-lock conn))
    (first (wire-debuggers conn))))

(defgeneric wire-request-form (connection id form)
  (:documentation "What request ID sends to evaluate FORM in a new thread of the image: FORM,
or FORM in a call that records the thread for WIRE-REQUEST-THREAD.")
  (:method ((connection t) id form)
    (declare (ignore id))
    form))

(defgeneric wire-request-thread (connection id)
  (:documentation "The image thread that runs request ID now, or NIL when the image knows none.")
  (:method ((connection t) id)
    (declare (ignore id))
    nil))

(defgeneric wire-request-succeeded (connection)
  (:documentation "A request sent as WIRE-REQUEST-FORM says was answered with a value.")
  (:method ((connection t)) nil))

(defun wire-rex (conn form &key package (thread t) (timeout *repl-timeout*))
  "Send (:emacs-rex FORM PACKAGE THREAD id) and wait.
→ (values status value): :OK value, :ABORT reason, or :DEBUG DEBUGGER-STATE when
the image entered the debugger before replying. The request then stays pending
and its reply is collected by WIRE-AWAIT after a restart."
  ;; read the debug serial before sending: the image may enter the debugger
  ;; before this thread gets to wait
  (multiple-value-bind (id serial)
      (bt2:with-lock-held ((wire-lock conn))
        (let ((id (incf (wire-next-id conn))))
          (setf (gethash id (wire-pending conn)) (list :waiting))
          (values id (wire-debug-serial conn))))
    (wire-log :debug conn "request" :request id :op (event-head form) :thread thread)
    (let ((sent nil))
      (unwind-protect
           (progn (wire-send conn (list :emacs-rex (if (eq thread t) (wire-request-form conn id form) form)
                                        (or package "COMMON-LISP-USER") thread id))
             (setf sent t))
        (unless sent
          (bt2:with-lock-held ((wire-lock conn)) (remhash id (wire-pending conn))))))
    (multiple-value-bind (status value)
        (wire-await conn id :timeout timeout :serial serial :thread thread)
      (when (and (eq status :ok) (eq thread t))
        (wire-request-succeeded conn))
      (values status value))))

(defun wire-await (conn id &key (timeout *repl-timeout*) (serial nil) (resumed nil) (trigger nil) (thread t))
  "Wait for the reply to request ID, or for a new debugger level entered while
ID is pending in the debugged thread (another request's debugger, or one in a
thread with no request, does not end the wait). RESUMED is the level the
request was resumed from: the image sending it again (#45) ends the wait only
once request TRIGGER (what resumed it) has its reply, its abort back to that
level; a re-send left over from an earlier abort does not. THREAD is the image
thread the request runs in, T when only the image knows. If the wait is left
without a reply (a REPL-TIMEOUT handler unwound), the request is marked
abandoned and its late reply is dropped; waiting on it again reclaims it."
  (let ((deadline (and timeout (deadline-after timeout)))
        (serial (or serial (bt2:with-lock-held ((wire-lock conn)) (wire-debug-serial conn))))
        (wait (list id (bt2:current-thread) thread))
        (start (get-internal-real-time))
        (outcome nil))
    (bt2:with-lock-held ((wire-lock conn))
      (push wait (wire-waits conn))
      (when (eq (first (gethash id (wire-pending conn))) :abandoned)
        (setf (gethash id (wire-pending conn)) (list :waiting))))
    (unwind-protect
         (multiple-value-bind (status value) (await-loop conn id deadline serial timeout resumed trigger)
           (setf outcome status)
           (values status value))
      (bt2:with-lock-held ((wire-lock conn))
        (setf (wire-waits conn) (remove wait (wire-waits conn) :test #'eq))
        (when (and (not outcome) (eq (first (gethash id (wire-pending conn))) :waiting))
          (setf (gethash id (wire-pending conn)) (list :abandoned))))
      (wire-log :debug conn "request ended"
                :request id :outcome (or outcome :abandoned)
                :ms (round (* 1000 (- (get-internal-real-time) start)) internal-time-units-per-second)))))

(defun wire-interrupt (conn thread)
  "Interrupt THREAD of the image; T is the server's newest request thread. → T"
  (wire-send conn (list :emacs-interrupt thread))
  t)

(defun request-running-p (conn id)
  "True while request ID has no reply."
  (bt2:with-lock-held ((wire-lock conn))
    (member (first (gethash id (wire-pending conn))) '(:waiting :abandoned))))

(defun request-image-thread (conn id)
  "What :EMACS-INTERRUPT takes to reach running request ID, or NIL."
  (destructuring-bind (&optional thread alone)
      (bt2:with-lock-held ((wire-lock conn))
        (list (third (assoc id (wire-waits conn)))
              (= 1 (hash-table-count (wire-pending conn)))))
    (cond ((and thread (not (eq thread t))) thread)
          ;; the server's newest thread is the only request's own
          (alone t)
          (t (wire-request-thread conn id)))))

(defun interrupt-request (conn id &optional (seconds 5))
  "Interrupt the image thread that runs request ID, and no other (#93). → T, or
NIL when it is not running or the image does not name its thread within SECONDS
(it may not have started the request yet)."
  (loop with deadline = (deadline-after seconds)
        while (request-running-p conn id)
        do (let ((thread (request-image-thread conn id)))
             (when thread (return (wire-interrupt conn thread)))
             (when (>= (get-internal-real-time) deadline) (return nil))
             (sleep 0.05))))

(defun await-loop (conn id deadline serial timeout &optional resumed trigger)
  (let ((serial serial))
    (loop
      (multiple-value-bind (status value)
          (bt2:with-lock-held ((wire-lock conn))
            (loop
              (let ((cell (gethash id (wire-pending conn))))
                (cond ((null cell)
                       ;; #60: another call already collected this reply
                       (return (values :abort "the reply went to another call")))
                      ((not (member (first cell) '(:waiting :abandoned)))
                       (remhash id (wire-pending conn))
                       (return (values (first cell) (second cell))))
                      ((/= serial (wire-debug-serial conn))
                       (setf serial (wire-debug-serial conn))
                       ;; innermost level first; a level that opened and closed
                       ;; before we woke is gone: keep waiting
                       (let ((state (find-if (lambda (d) (and (or (not (eq d resumed))
                                                                  (and trigger (not (eq (first (gethash trigger (wire-pending conn))) :watching))))
                                                              (debugger-state-owns-request-p d id)))
                                             (wire-debuggers conn))))
                         (when state
                           (unless (debugger-state-request-id state) ; a re-sent level keeps its own (#45)
                             (setf (debugger-state-request-id state) id))
                           (return (values :debug state)))))
                      ((wire-closed conn)
                       (return (values :closed (wire-close-reason conn))))
                      ((and deadline (>= (get-internal-real-time) deadline))
                       (return (values :timeout nil)))
                      (t (bt2:condition-wait (wire-cv conn) (wire-lock conn)
                                             :timeout (if deadline
                                                          (max 0.01 (/ (- deadline (get-internal-real-time))
                                                                       internal-time-units-per-second))
                                                          1)))))))
        (case status
          (:closed (error 'repl-connection-error :message (or value "connection closed")))
          (:timeout
           (wire-log :debug conn "request timed out" :request id :seconds timeout)
           (restart-case (error 'repl-timeout :seconds timeout :request id)
             (keep-waiting ()
               :report "Keep waiting for the reply"
               (setf deadline (and timeout (deadline-after timeout))))
             (interrupt ()
               :report "Interrupt the request in the image"
               (interrupt-request conn id)
               (setf deadline (and timeout (deadline-after timeout))))))
          (t (return (values status value))))))))

(defun wire-call (conn form &key package (timeout *repl-timeout*))
  "WIRE-REX that expects a plain value: :ABORT signals REPL-REMOTE-ERROR,
a debugger entry returns the DEBUGGER-STATE as the value."
  (multiple-value-bind (status value) (wire-rex conn form :package package :timeout timeout)
    (ecase status
      (:ok value)
      (:debug value)
      (:abort (error 'repl-remote-error :reason value)))))

;;; Generic protocol methods shared by Swank-family backends

(defmethod repl-connected-p ((conn wire-connection))
  (not (wire-closed conn)))

(defmethod repl-debugger-state ((conn wire-connection))
  (wire-latest-debugger conn))

(defmethod repl-debugger-states ((conn wire-connection))
  (bt2:with-lock-held ((wire-lock conn))
    (copy-list (wire-debuggers conn))))

(defmethod repl-output ((conn wire-connection) &key clear)
  (bt2:with-lock-held ((wire-lock conn))
    (let ((text (get-output-stream-string (wire-output conn))))
      (unless clear (write-string text (wire-output conn)))
      text)))

(defmethod repl-events ((conn wire-connection) &key clear)
  (bt2:with-lock-held ((wire-lock conn))
    (prog1 (reverse (wire-events conn))
      (when clear (setf (wire-events conn) '())))))

(defmethod repl-event-listener ((conn wire-connection))
  (wire-event-listener conn))

(defmethod (setf repl-event-listener) (function (conn wire-connection))
  (setf (wire-event-listener conn) function))

(defmethod repl-indentation ((conn wire-connection))
  (bt2:with-lock-held ((wire-lock conn))
    (copy-list (wire-indentation conn))))

(defmethod repl-interrupt ((conn wire-connection) &key thread request)
  (if request
      (let ((id (if (integerp request)
                    request
                    (first (bt2:with-lock-held ((wire-lock conn))
                             (find request (wire-waits conn) :key #'second))))))
        (and id (interrupt-request conn id)))
      (wire-interrupt conn (or thread t))))

(defun kill-image (process)
  "Force-kill a spawned image PROCESS and its descendants. A launcher may run
the Lisp as a child instead of exec-ing it (Roswell's ros.exe on Windows does):
killing only the direct child would leave that image running, holding its
working directory. SPAWN-IMAGE launches with :PROCESS-GROUP T where the
backend supports it; otherwise the direct child alone is killed (the
PROCESS-GROUP-ERROR CONTINUE restart). Errors from an exited or unkillable
process are dropped. → NIL"
  (handler-case
      (handler-bind ((process-protocol:process-group-error
                       (lambda (c)
                         (let ((restart (find-restart 'continue c)))
                           (when restart (invoke-restart restart))))))
        (process-protocol:kill process :force t :tree t))
    (process-protocol:process-error () nil))
  nil)

(defun delete-file-quietly (path)
  "Delete PATH; a file that is missing or cannot go is no error. → NIL"
  (handler-case (uiop:delete-file-if-exists path)
    ((or file-error stream-error simple-error) () nil))
  nil)

(defun discard-image (process log-file &optional (seconds 5))
  "Stop PROCESS (or NIL) and delete LOG-FILE (or NIL), which Windows only allows
once the process has ended: wait for that at most SECONDS. → NIL"
  (when process
    (kill-image process)
    (loop with deadline = (deadline-after seconds)
          while (and (process-protocol:alive-p process) (< (get-internal-real-time) deadline))
          do (sleep 0.02)))
  (when log-file (delete-file-quietly log-file)))

(defmethod repl-disconnect ((conn wire-connection) &key kill)
  (let ((ended (wire-ended-by-image conn)))
    (wire-close conn)
    (when (and kill (connection-process conn))
      ;; the log of an image that ended by itself says why: it stays (#98)
      (discard-image (connection-process conn) (unless ended (connection-log-file conn)))
      (unless ended (setf (connection-log-file conn) nil))))
  conn)
