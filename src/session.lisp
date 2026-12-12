(in-package #:repl-protocol)

;;; Bookkeeping every non-Swank backend needs: buffered output, queued events,
;;; the listener and the stack of debugger stops. A backend subclasses
;;; SESSION-CONNECTION and calls the SESSION-* functions from its reader.

(defclass session-connection (repl-connection)
  ((lock :initform (bt2:make-lock :name "repl session") :reader session-lock)
   (output :initform (make-string-output-stream) :accessor session-output)
   (events :initform '() :accessor session-events)
   (event-listener :initform nil :initarg :event-listener :accessor session-event-listener)
   (debuggers :initform '() :accessor session-debuggers
              :documentation "Active DEBUGGER-STATEs, innermost first.")
   (closed :initform nil :accessor session-closed-p))
  (:documentation "A connection that keeps output, events and debugger stops
the way the Swank family does."))

(defparameter *session-event-limit* 1000
  "Queued events kept per connection; older ones are dropped.")

(defun notify-listener (conn kind data)
  "Call the connection's event listener. Its errors become warnings: they must
not end the reader thread."
  (let ((fn (repl-event-listener conn)))
    (when fn
      (handler-case (funcall fn kind data)
        (error (e) (warn "REPL event listener failed on ~S: ~A" kind e))))))

(defun session-note-event (conn kind data)
  "Queue event KIND with DATA and tell the listener."
  (bt2:with-lock-held ((session-lock conn))
    (push (make-instance 'repl-event :kind kind :data data) (session-events conn))
    (when (> (length (session-events conn)) *session-event-limit*)
      (setf (session-events conn) (subseq (session-events conn) 0 *session-event-limit*))))
  (notify-listener conn kind data))

(defun session-note-output (conn text)
  "Record TEXT written outside an evaluation's own result."
  (when (plusp (length text))
    (bt2:with-lock-held ((session-lock conn))
      (write-string text (session-output conn)))
    (notify-listener conn :output text)))

(defun session-note-closed (conn reason)
  "0.6.0: the other side ended CONN (its process exited, its socket closed).
Mark it closed and send the listener :CLOSED with REASON, once. → true when
this call closed it."
  (when (bt2:with-lock-held ((session-lock conn))
          (unless (session-closed-p conn)
            (setf (session-closed-p conn) t)))
    (notify-listener conn :closed reason)
    t))

(defun session-enter-debugger (conn state)
  "STATE became the innermost stop. → STATE."
  (bt2:with-lock-held ((session-lock conn))
    (push state (session-debuggers conn)))
  (notify-listener conn :debug state)
  state)

(defun session-leave-debugger (conn &optional (state (repl-debugger-state conn)))
  "STATE (default: the innermost stop) is over."
  (when state
    (bt2:with-lock-held ((session-lock conn))
      (setf (session-debuggers conn) (remove state (session-debuggers conn))))
    (notify-listener conn :debug-return
                     (list (debugger-state-thread state) (debugger-state-level state)))))

(defun session-require-debugger (conn)
  "The innermost DEBUGGER-STATE, or signal REPL-NOT-IN-DEBUGGER."
  (or (repl-debugger-state conn) (error 'repl-not-in-debugger)))

(defun find-program (name)
  "Full path of program NAME found on PATH, or NAME itself when it has a
directory part or is not found; the second value is true when it was found.
On Windows the .exe/.cmd/.bat/.com extensions are tried too: CreateProcess
does not search for them."
  (if (or (find #\/ name) (find #\\ name))
      (values name (and (uiop:file-exists-p name) t))
      (let* ((windows (uiop:os-windows-p))
             (separator (if windows #\; #\:))
             (extensions (if (and windows (not (pathname-type name)))
                             '("" ".exe" ".cmd" ".bat" ".com")
                             '(""))))
        (loop for dir in (uiop:split-string (or (uiop:getenv "PATH") "") :separator (list separator))
              when (plusp (length dir))
                do (loop for ext in extensions
                         for candidate = (uiop:merge-pathnames*
                                          (uiop:parse-native-namestring (concatenate 'string name ext))
                                          (uiop:ensure-directory-pathname (uiop:parse-native-namestring dir)))
                         when (uiop:file-exists-p candidate)
                           do (return-from find-program (values (uiop:native-namestring candidate) t))))
        (values name nil))))

(defmethod repl-connected-p ((conn session-connection))
  (not (session-closed-p conn)))

(defmethod repl-debugger-state ((conn session-connection))
  (bt2:with-lock-held ((session-lock conn))
    (first (session-debuggers conn))))

(defmethod repl-debugger-states ((conn session-connection))
  (bt2:with-lock-held ((session-lock conn))
    (copy-list (session-debuggers conn))))

(defmethod repl-output ((conn session-connection) &key clear)
  (bt2:with-lock-held ((session-lock conn))
    (let ((text (get-output-stream-string (session-output conn))))
      (unless clear (write-string text (session-output conn)))
      text)))

(defmethod repl-events ((conn session-connection) &key clear)
  (bt2:with-lock-held ((session-lock conn))
    (prog1 (reverse (session-events conn))
      (when clear (setf (session-events conn) '())))))

(defmethod repl-event-listener ((conn session-connection))
  (session-event-listener conn))

(defmethod (setf repl-event-listener) (function (conn session-connection))
  (setf (session-event-listener conn) function))
