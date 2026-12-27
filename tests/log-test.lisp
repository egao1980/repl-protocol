(in-package #:repl-protocol/tests)

;;; #99: what the wire layer logs.

(defclass recording-log (stack-log:log-backend)
  ((lock :initform (bt2:make-lock) :reader recording-lock)
   (records :initform '() :accessor recording-records)))

(defmethod stack-log:backend-log ((backend recording-log) level logger-name message
                                  &key fields layout format)
  (declare (ignore logger-name layout format))
  (bt2:with-lock-held ((recording-lock backend))
    (push (list* level message fields) (recording-records backend))))

(defclass failing-log (stack-log:log-backend) ())

(defmethod stack-log:backend-log ((backend failing-log) level logger-name message &key &allow-other-keys)
  (declare (ignore level logger-name))
  (error "cannot log ~A" message))

(defun call-with-log (backend level function)
  "Call FUNCTION while every thread logs to BACKEND from LEVEL on."
  (let ((old-backend stack-log:*log-backend*) (old-level stack-log:*log-level*))
    (unwind-protect
         (progn (setf stack-log:*log-backend* backend
                      stack-log:*log-level* level)
           (funcall function))
      (setf stack-log:*log-backend* old-backend
            stack-log:*log-level* old-level))))

(defun logged (backend message &optional (seconds 5))
  "The records with MESSAGE, oldest first; waits for the first one."
  (loop with deadline = (repl-protocol::deadline-after seconds)
        for found = (bt2:with-lock-held ((recording-lock backend))
                      (reverse (remove message (recording-records backend) :key #'second :test-not #'equal)))
        until (or found (> (get-internal-real-time) deadline))
        do (sleep 0.01)
        finally (return found)))

(defun field (record key) (getf (cddr record) key))

(deftest one-request-can-be-followed-in-the-log
  (let ((log (make-instance 'recording-log)))
    (call-with-log
     log :debug
     (lambda ()
       (with-fake-server (conn)
         (ok (signals (wire-rex conn (list (wsym "T" "LATE")) :timeout 0.1) 'repl-timeout))
         (let ((id (repl-protocol::wire-next-id conn))
               (repl (field (first (logged log "repl connected")) :repl)))
           (ok (stringp repl))
           (loop for (message . fields) in '(("request" :op "LATE") ("request timed out" :seconds 0.1)
                                             ("request ended" :outcome :abandoned) ("late reply dropped"))
                 for (record) = (logged log message)
                 do (testing message
                      (ok (eq :debug (first record)))
                      (ok (eql id (field record :request)))
                      (ok (equal repl (field record :repl)))
                      (loop for (key value) on fields by #'cddr
                            do (ok (equal value (field record key))))))
           (ok (signals (wire-rex conn (list (wsym "T" "HANGUP")) :timeout 10) 'repl-connection-error))
           (let ((record (first (logged log "repl closed by the image"))))
             (ok (eq :debug (first record)))
             (ok (stringp (field record :reason))))))
       (ok (null (logged log "repl closed" 0)) "closed once")))))

(deftest nothing-is-logged-by-default
  ;; the client of a stdio server reads its stderr; the caller knows of a closed
  ;; connection from the :CLOSED event (#105)
  (let ((log (make-instance 'recording-log)))
    (call-with-log
     log :info
     (lambda ()
       (with-fake-server (conn)
         (ok (wire-rex conn (list (wsym "T" "VALUES")) :timeout 10))
         (ok (signals (wire-rex conn (list (wsym "T" "HANGUP")) :timeout 10) 'repl-connection-error)))
       (ok (null (recording-records log)))))))

(deftest swallowed-error-is-a-warning-while-connected
  (let ((log (make-instance 'recording-log)))
    (call-with-log
     log :debug
     (lambda ()
       (with-fake-server (conn)
         (flet ((fail ()
                  (repl-protocol::ignoring-wire-errors (conn "pong")
                    (error 'repl-connection-error :message "no way"))))
           (ok (null (fail)))
           (wire-close conn)
           (fail)
           (let ((records (logged log "pong failed")))
             (ok (equal '(:warn :debug) (mapcar #'first records)))
             (ok (search "no way" (field (first records) :error))))))))))

(deftest failing-log-backend-breaks-nothing
  (call-with-log
   (make-instance 'failing-log) :info
   (lambda ()
     (with-fake-server (conn)
       (progn
         ;; the requests too; io-socket's own debug messages are not guarded
         (setf stack-log:*log-level* :debug)
         (ok (wire-rex conn (list (wsym "T" "VALUES")) :timeout 10))
         (setf stack-log:*log-level* :info))
       (ok (repl-connected-p conn))))))
