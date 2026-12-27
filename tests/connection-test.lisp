(in-package #:repl-protocol/tests)

;;; A scripted in-process server speaking the Swank framing.

(defun requested-form (form)
  "What a request evaluates, out of the call that records its thread (#93)."
  (if (eq (third form) :run)
      (let ((quoted (fifth form))) (if (consp quoted) (second quoted) quoted))
      form))

(defun fake-server-loop (stream)
  (let ((pending-debug nil) (drops 3))
    (loop
      (let* ((msg (handler-case (read-message stream)
                    ;; the client closed (possibly with a reset)
                    ((or repl-error stream-error) () (return))))
             (head (symbol-name (first msg))))
        (flet ((send (form) (write-message stream form)))
          (cond
            ((string= head "EMACS-REX")
             (destructuring-bind (form package thread id) (rest msg)
               (declare (ignore package))
               (setf form (requested-form form))
               (let ((op (repl-protocol::symbol-name-of (first form))))
                 (cond ((string= op "ECHO") (send (list :return (list :ok (second form)) id)))
                       ((eql 0 (search "CONNECTION-INFO-" op))
                        ;; #53: the image's implementation is the rest of the name
                        (send (list :return (list :ok (list :pid 1 :lisp-implementation
                                                            (list :type (subseq op (length "CONNECTION-INFO-")) :version "1")))
                                    id)))
                       ((eq (third form) :eval)
                        ;; #38: a REPL-EVAL; its one value is the thread it was sent to.
                        ;; #54: code that calls ASDF comes back as it arrived
                        (let ((code (find-if (lambda (x) (and (stringp x) (eql 0 (search "(asdf:" x))))
                                             (alexandria:flatten form))))
                          (send (list :return (list :ok (list "" (list (or code (prin1-to-string thread))) 1)) id))))
                       ((string= op "OUT")
                        (send (list :write-string "hello "))
                        (send (list :return (list :ok "done") id)))
                       ((string= op "FAIL")
                        (setf pending-debug id)
                        (send (list :debug 1 1 (list "boom" "SIMPLE-ERROR")
                                    (list (list "ABORT" "Return to top level")
                                          (list "USE-VALUE" "Use a value"))
                                    (list (list 0 "(FOO)" (list :restartable t)) (list 1 "(BAR)"))
                                    (list id)))
                        (send (list :debug-activate 1 1 nil)))
                       ((string= op "RESTART")
                        (send (list :debug-return 1 1 nil))
                        (send (list :return (list :abort "restarted") pending-debug))
                        (send (list :return (list :ok nil) id)))
                       ((or (string= op "RESTART-FRAME")
                            (and (eq (third form) :frame) (search "restart-frame" (fifth form))))
                        ;; #25: the frame is re-entered: the request that asked aborts, the
                        ;; level closes, and the interrupted request goes on to its reply
                        (send (list :return (list :abort nil) id))
                        (send (list :debug-return 1 1 nil))
                        (send (list :return (list :ok (list "" (list "7") 1)) pending-debug)))
                       ((eq (third form) :frame)
                        ;; #70: (eval-in-frame-aux frame string package print); the print
                        ;; function's list of PRIN1 strings comes back
                        (let ((code (fifth form)))
                          (when (search "defun" code)
                            ;; #26: a redefinition in the frame prints its warning, then returns the name
                            (send (list :write-string (format nil "WARNING: redefining COMMON-LISP-USER::F in DEFUN~%"))))
                          (send (list :return (list :ok (cond ((search "defun" code) (list "F"))
                                                              ((search "(values 1 2)" code) (list "1" "2"))
                                                              ((search "(values)" code) nil)
                                                              (t (list "42"))))
                                      id))))
                       ((and (string= op "APPLY") (search "(cancel)" (prin1-to-string (alexandria:flatten form))))
                        ;; #45: the restart's read is left: its request aborts back to the level,
                        ;; which the image sends again
                        (send (list :return (list :abort nil) id))
                        (send (list :debug 1 1 (list "boom" "SIMPLE-ERROR")
                                    (list (list "ABORT" "Return to top level")
                                          (list "USE-VALUE" "Use a value"))
                                    (list (list 0 "(FOO)" (list :restartable t)) (list 1 "(BAR)"))
                                    (list pending-debug))))
                       ((string= op "APPLY")
                        ;; #41: a restart invoked with arguments; the interrupted request
                        ;; returns the argument forms it was sent
                        (when (search "(resend)" (prin1-to-string (remove-if-not #'stringp (alexandria:flatten form))))
                          ;; #45: the level is sent again first
                          (send (list :debug 1 1 (list "boom" "SIMPLE-ERROR")
                                      (list (list "ABORT" "Return to top level")
                                            (list "USE-VALUE" "Use a value"))
                                      (list (list 0 "(FOO)" (list :restartable t)) (list 1 "(BAR)"))
                                      (list pending-debug id))))
                        (send (list :debug-return 1 1 nil))
                        (send (list :return (list :ok (list "" (remove-if-not #'stringp (alexandria:flatten form)) 1))
                                    pending-debug))
                        (send (list :return (list :abort nil) id)))
                       ((string= op "LIST")
                        ;; #41, #43: which restarts of the level take arguments, and which read them;
                        ;; #102: what the evaluation has written
                        (send (list :return (list :ok (list (list (list "NONE" "NIL") (list "SOME" "T")) "so far")) id)))
                       ((string= op "RESEND")
                        ;; #45: Slynk re-sends :debug for a level (after an abort back to it)
                        (send (list :debug 1 1 (list "boom" "SIMPLE-ERROR")
                                    (list (list "ABORT" "Return to top level")
                                          (list "USE-VALUE" "Use a value"))
                                    (list (list 0 "(FOO)" (list :restartable t)) (list 1 "(BAR)"))
                                    (list pending-debug)))
                        (send (list :return (list :ok "resent") id)))
                       ((string= op "ASK")
                        ;; #10: the image asks a question; the client must answer it
                        (send (if (equal (second form) "read")
                                  (list :read-string 1 7)
                                  (list (if (equal (second form) "yn") :y-or-n-p :read-from-minibuffer)
                                        1 7 "Value: " nil)))
                        (let ((answer (loop for m = (read-message stream)
                                            when (member (symbol-name (first m)) '("EMACS-RETURN" "EMACS-RETURN-STRING") :test #'string=)
                                              return m)))
                          (send (list :return (list :ok (list (symbol-name (first answer))
                                                              (second answer) (third answer)
                                                              (fourth answer)))
                                      id))))
                       ((string= op "PING")
                        (send (list :ping 1 7))
                        (let ((pong (read-message stream)))
                          (send (list :return (list :ok (repl-protocol::symbol-name-of (first pong))) id))))
                       ((string= op "BLIP")
                        ;; a debugger level that opens and closes before the reply
                        (send (list :debug 2 1 (list "blip" "SIMPLE-ERROR") (list (list "ABORT" "x")) nil nil))
                        (send (list :debug-return 2 1 nil))
                        (send (list :return (list :ok "after") id)))
                       ((string= op "FOREIGN")
                        ;; another thread (no request of ours pending there) enters the debugger
                        (send (list :debug 5 1 (list "other" "SIMPLE-ERROR") (list (list "ABORT" "x")) nil (list 999)))
                        (send (list :return (list :ok "mine") id)))
                       ((string= op "LATE")
                        (bt2:make-thread (lambda () (sleep 0.5) (send (list :return (list :ok "late") id)))
                                         :name "fake late reply"))
                       ((string= op "HANGUP")
                        ;; 0.6.0: the image goes away without a reply
                        (return))
                       ((string= op "DEFS")
                        ;; #47: find-definitions; the name is the wire text of the location to return
                        (send (list :return (list :ok (list (list "(DEFUN F)" (read-wire-form (second form))))) id)))
                       ((string= op "COMPILE-IN")
                        ;; lisp-mcp#185: one note, whose message names the buffer that was sent
                        (send (list :return
                                    (list :ok (list :compilation-result
                                                    (list (list :severity :warning
                                                                :message (format nil "buffer ~A" (third form))
                                                                :location (list :location (list :buffer (third form))
                                                                                (list :offset 4 0) nil)))
                                                    t 0.1 nil nil))
                                    id)))
                       ((string= op "SLOW") nil)
                       ((string= op "DELAY")
                        ;; a long evaluation: the reply comes after a few silent seconds
                        (sleep (second form))
                        (send (list :return (list :ok "slow done") id)))
                       ((string= op "MREPL-MODE")
                        ;; a channel thread draining its input after an abort
                        (send (list :return (list :ok (if (plusp drops) (progn (decf drops) :drop) :eval)) id)))
                       (t (send (list :return (list :abort "unknown") id)))))))
            ((string= head "EMACS-INTERRUPT") nil)))))))

(deffixture fake-server ()
  "The port of a scripted server that takes one connection."
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t
                                                        :element-type '(unsigned-byte 8)))
         (thread (bt2:make-thread
                  (lambda ()
                    (let ((client (handler-case (usocket:socket-accept listener)
                                    ;; the body was done, and the listener closed, before the accept
                                    (usocket:socket-error () nil))))
                      (when client
                        (unwind-protect
                             (handler-case (fake-server-loop (usocket:socket-stream client))
                               (stream-error () nil))
                          (handler-case (usocket:socket-close client)
                            (stream-error () nil))))))
                  :name "fake swank")))
    (yield (usocket:get-local-port listener))
    (usocket:socket-close listener)
    (bt2:join-thread thread)))

(defmacro with-fake-server ((conn &optional (class (quote (quote wire-connection)))) &body body)
  "BODY with CONN, a connection of CLASS to a FAKE-SERVER."
  (let ((port (gensym "PORT")))
    `(with-fixture (,port fake-server)
       (let ((,conn (open-wire-connection ,class "127.0.0.1" ,port :rpc-package "SWANK")))
         (unwind-protect (progn ,@body)
           (wire-close ,conn))))))

(deftest rex-returns-values
  (with-fake-server (conn)
    (ok (equal (multiple-value-list (wire-rex conn (list (wsym "T" "ECHO") "hi"))) '(:ok "hi")))
    (ok (equal (multiple-value-list (wire-rex conn (list (wsym "T" "NOPE")))) '(:abort "unknown")))
    (ok (signals (wire-call conn (list (wsym "T" "NOPE"))) 'repl-remote-error))))

(deftest debugger-entry-is-a-value
  (with-fake-server (conn)
    (multiple-value-bind (status state) (wire-rex conn (list (wsym "T" "FAIL")))
      (ok (eq status :debug))
      (ok (typep state 'debugger-state))
      (ok (equal (debugger-state-condition state) "boom"))
      (ok (= 2 (length (debugger-state-restarts state))))
      (ok (frame-info-restartable-p (first (debugger-state-frames state))))
      (ok (eq (repl-debugger-state conn) state))
      ;; the interrupted request completes after a restart
      (let ((request (debugger-state-request-id state)))
        (ok (equal (multiple-value-list (wire-rex conn (list (wsym "T" "RESTART")))) '(:ok nil)))
        (ok (equal (multiple-value-list (repl-protocol::wire-await conn request)) '(:abort "restarted")))
        (ok (null (repl-debugger-state conn)))))))

(deftest output-and-ping
  (with-fake-server (conn)
    (ok (equal (wire-call conn (list (wsym "T" "OUT"))) "done"))
    (ok (string= (repl-output conn :clear t) "hello "))
    (ok (string= (repl-output conn) ""))
    (ok (equal (wire-call conn (list (wsym "T" "PING"))) "EMACS-PONG"))))

(deftest timeout-offers-restarts
  (with-fake-server (conn)
    (ok (signals (wire-rex conn (list (wsym "T" "SLOW")) :timeout 0.2) 'repl-timeout))
    (let ((attempts 0))
      (ok (signals (handler-bind ((repl-timeout (lambda (c)
                                                  (declare (ignore c))
                                                  (when (< (incf attempts) 3)
                                                    (invoke-restart 'keep-waiting)))))
                     (wire-rex conn (list (wsym "T" "SLOW")) :timeout 0.1))
                   'repl-timeout))
      (ok (= attempts 3)))))

(deftest closed-connection-signals
  (with-fake-server (conn)
    (wire-close conn)
    (ok (not (repl-connected-p conn)))
    (ok (signals (wire-rex conn (list (wsym "T" "ECHO") 1)) 'repl-connection-error))))

(deftest close-is-idempotent
  (with-fake-server (conn)
    (wire-close conn)
    (ok (wire-close conn))
    (ok (wire-close conn))))

(deftest peer-close-sends-closed-once
  ;; 0.6.0: the image ending the connection reaches the listener as :CLOSED, once
  (with-fake-server (conn)
    (let ((events '()) (lock (bt2:make-lock)))
      (setf (repl-event-listener conn)
            (lambda (kind data) (bt2:with-lock-held (lock) (push (list kind data) events))))
      (ok (signals (wire-rex conn (list (wsym "T" "HANGUP")) :timeout 10) 'repl-connection-error))
      (loop repeat 200
            until (bt2:with-lock-held (lock) events)
            do (sleep 0.01))
      (ok (not (repl-connected-p conn)))
      (wire-close conn)
      (let ((closed (remove :closed (bt2:with-lock-held (lock) events) :key #'first :test-not #'eq)))
        (ok (= 1 (length closed)))
        (ok (stringp (second (first closed))))))))

(deftest client-close-sends-no-closed
  (with-fake-server (conn)
    (let ((events '()))
      (setf (repl-event-listener conn) (lambda (kind data) (push (list kind data) events)))
      (wire-close conn)
      (ok (null (assoc :closed events))))))

(deftest find-program-on-path
  ;; a program that exists on every CI runner's PATH resolves to a full path
  (let ((found (repl-protocol::find-program (if (uiop:os-windows-p) "cmd" "sh"))))
    (ok (or (find #\/ found) (find #\\ found))))
  ;; paths and unknown names are returned unchanged
  (ok (equal "/bin/x" (repl-protocol::find-program "/bin/x")))
  (ok (null (nth-value 1 (repl-protocol::find-program "no-such-program-5a1c"))))
  (ok (equal "no-such-program-5a1c" (repl-protocol::find-program "no-such-program-5a1c"))))

#+sbcl
(deftest default-command-falls-back-to-this-lisp
  (let ((repl-protocol:*default-image-command* '("no-such-ros-5a1c" "run" "--")))
    (let ((cmd (repl-protocol::image-command repl-protocol:*default-image-command* '("(+ 1 2)"))))
      (ok (equal (first cmd) (uiop:native-namestring sb-ext:*runtime-pathname*)))
      (ok (equal (last cmd 2) '("--eval" "(+ 1 2)")))))
  ;; an explicit command is used as given
  (ok (equal (first (repl-protocol::image-command '("my-lisp") '())) "my-lisp")))

#+sbcl
(deftest fallback-image-really-starts
  (let ((repl-protocol:*default-image-command* '("no-such-ros-5a1c" "run" "--"))
        (process-protocol:*process-backend* (or process-protocol:*process-backend*
                                                (process-backend-uiop:use-uiop-process-backend))))
    (let ((port (repl-protocol:spawn-image
                 (lambda (port-file)
                   (list (format nil "(with-open-file (o ~S :direction :output :if-exists :supersede) (write 4242 :stream o))" port-file)
                         "(sleep 1)" "(uiop:quit 0)"))
                 :timeout 60)))
      (ok (= port 4242)))))

(deftest debugger-level-gone-before-wakeup
  (with-fake-server (conn)
    (dotimes (i 20)
      (multiple-value-bind (status value) (wire-rex conn (list (wsym "SWANK" "BLIP")) :timeout 5)
        (ok (member status '(:ok :debug)))
        (when (eq status :ok) (ok (equal value "after")))))))

(deftest system-registry-form-names-found-directories
  (let ((form (repl-protocol:system-registry-form '("repl-protocol" "no-such-system-7c2e"))))
    (ok (stringp form))
    (ok (search (prin1-to-string (uiop:native-namestring (asdf:system-source-directory "repl-protocol"))) form))
    (ok (not (search "no-such-system-7c2e" form))))
  (ok (null (repl-protocol:system-registry-form '("no-such-system-7c2e")))))

#+sbcl
(deftest child-finds-systems-through-registry-form
  ;; a fresh image without init files finds repl-protocol only through the form
  (let ((repl-protocol:*default-image-command* '("no-such-ros-5a1c" "run" "--"))
        (process-protocol:*process-backend* (or process-protocol:*process-backend*
                                                (process-backend-uiop:use-uiop-process-backend))))
    (let ((port (repl-protocol:spawn-image
                 (lambda (port-file)
                   (list "(require :asdf)"
                         (repl-protocol:system-registry-form '("repl-protocol"))
                         (format nil "(with-open-file (o ~S :direction :output :if-exists :supersede) (write (if (asdf:find-system \"repl-protocol\" nil) 4243 1) :stream o))" port-file)
                         "(sleep 1)" "(uiop:quit 0)"))
                 :timeout 60)))
      (ok (= port 4243)))))

(defun tty-probe-forms (file probe)
  "Report the signal dispositions inherited by a child of the spawned Lisp."
  (list "(require :asdf)"
        (format nil "(let ((output (uiop:run-program '~S :output :string)))
                       (with-open-file (out ~S :direction :output :if-exists :supersede)
                         (write (if (string= output \"IGNOREIGNORE\") 4244 1) :stream out)))"
                probe file)
        "(sleep 1)"
        "(uiop:quit 0)"))

(deftest spawned-image-ignores-tty-job-control-stops
  (let ((signals '(:ttin :ttou)))
    (cond
      ((not (and (process-protocol:signals-supported-p)
                 (subsetp signals (process-protocol:valid-signals))))
       (skip "No terminal stop signals on this platform"))
      ((null (repl-protocol:current-lisp-command))
       (skip "This Lisp cannot start itself again"))
      (t
       (let* ((process-protocol:*process-backend*
                (or process-protocol:*process-backend*
                    (process-backend-uiop:use-uiop-process-backend)))
              (before (mapcar #'process-protocol:get-signal signals))
              (probe '("/usr/bin/env" "perl" "-e" "print $SIG{TTOU}, $SIG{TTIN}"))
              (inherited (nth-value 1 (process-protocol:run probe :output :string))))
         (flet ((restored-p ()
                  (and (equal before (mapcar #'process-protocol:get-signal signals))
                       (equal inherited (nth-value 1 (process-protocol:run probe :output :string))))))
           (ok (= 4244 (repl-protocol:spawn-image
                        (lambda (file) (tty-probe-forms file probe))
                        :command (repl-protocol:current-lisp-command) :timeout 60))
               "the image ignores both terminal stop signals")
           (ok (restored-p) "the parent keeps its original handlers")
           (ok (signals (repl-protocol:spawn-image
                         (constantly nil) :command '("no-such-lisp-5a1c") :timeout 5)
                        'repl-protocol:repl-spawn-error))
           (ok (restored-p) "failed launch also restores the parent")))))))

#+sbcl
(deftest startup-error-fails-fast
  ;; a server form that errors makes the image exit: spawn-image reports it
  ;; with the log tail at once, not after TIMEOUT
  (let ((repl-protocol:*default-image-command* '("no-such-ros-5a1c" "run" "--"))
        (process-protocol:*process-backend* (or process-protocol:*process-backend*
                                                (process-backend-uiop:use-uiop-process-backend)))
        (start (get-internal-real-time)))
    (let ((e (handler-case (progn (repl-protocol:spawn-image
                                   (lambda (port-file) (declare (ignore port-file))
                                     (list "(error \"no swank here 7c2e\")" "(sleep 600)"))
                                   :timeout 120)
                             nil)
               (repl-protocol:repl-spawn-error (c) c))))
      (ok e "spawn-image signals REPL-SPAWN-ERROR")
      (ok (< (- (get-internal-real-time) start) (* 60 internal-time-units-per-second))
          "well before the 120 s timeout")
      (ok (search "no swank here 7c2e" (princ-to-string e)) "the report carries the error"))))

(deftest foreign-debugger-does-not-end-the-wait
  (with-fake-server (conn)
    ;; a level whose continuations do not include this request belongs to someone else
    (ok (equal (multiple-value-list (wire-rex conn (list (wsym "T" "FOREIGN")) :timeout 5)) '(:ok "mine")))
    (let ((other (repl-debugger-state conn)))
      (ok (equal (debugger-state-continuations other) '(999)))
      (ok (null (debugger-state-request-id other)))
      (ok (not (debugger-state-owns-request-p other 1))))))

(deftest abandoned-request-drops-its-reply
  (with-fake-server (conn)
    (ok (signals (wire-rex conn (list (wsym "T" "LATE")) :timeout 0.1) 'repl-timeout))
    (let ((id (repl-protocol::wire-next-id conn)))
      (ok (eq :abandoned (first (gethash id (repl-protocol::wire-pending conn)))))
      (loop repeat 100
            while (gethash id (repl-protocol::wire-pending conn))
            do (sleep 0.02))
      (ok (null (gethash id (repl-protocol::wire-pending conn)))))))

(deftest refused-request-nobody-waits-for-is-dropped
  ;; Swank answers a request for a thread that ended with :INVALID-RPC
  (with-fake-server (conn)
    (repl-protocol::dispatch-event conn (list :invalid-rpc 4711 "Thread not found"))
    (ok (zerop (hash-table-count (repl-protocol::wire-pending conn))))))

(deftest abandoned-request-can-be-reclaimed
  (with-fake-server (conn)
    (ok (signals (wire-rex conn (list (wsym "T" "LATE")) :timeout 0.1) 'repl-timeout))
    (ok (equal (multiple-value-list (repl-protocol::wire-await conn (repl-protocol::wire-next-id conn) :timeout 5))
               '(:ok "late")))))

(defclass mrepl-test-connection (repl-protocol::swank-family-connection) ())

(defmethod rpc-symbol ((conn mrepl-test-connection) operation)
  (ecase operation
    (:channel-mode (wsym "T" "MREPL-MODE"))
    (:find-channel (wsym "T" "FIND-CHANNEL"))))

(deftest channel-settle-waits-out-the-drop
  ;; Slynk drops channel input queued right after an abort: settling asks the
  ;; channel thread for its mode until it is no longer :DROP
  (with-fake-server (conn 'mrepl-test-connection)
    (let ((channel (make-instance 'repl-channel :connection conn :remote-id 1)))
      (setf (repl-channel-id channel) 1 (repl-channel-thread channel) 1)
      (repl-protocol::channel-settle channel)
      (ok (equal (multiple-value-list
                  (wire-rex conn (list (wsym "T" "MREPL-MODE") (list (wsym "T" "FIND-CHANNEL") 1))))
                 '(:ok :eval))
          "every :DROP reply was consumed by the settle"))))

(defun call-with-channel-output (conn image-side function)
  "Call FUNCTION with a channel of CONN whose dedicated output socket IMAGE-SIDE, a
function of its stream, writes to in another thread."
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t))
         (channel (make-instance 'repl-channel :connection conn :remote-id 1))
         (writer (bt2:make-thread
                  (lambda ()
                    (let ((socket (usocket:socket-accept listener)))
                      (unwind-protect
                           (handler-case (funcall image-side (usocket:socket-stream socket))
                             (error (e) e))
                        (handler-case (usocket:socket-close socket)
                          (error () nil)))))
                  :name "fake channel output")))
    (unwind-protect
         (progn
           (repl-protocol::open-channel-output conn channel (usocket:get-local-port listener))
           (funcall function channel writer))
      (usocket:socket-close listener))))

(deftest channel-output-comes-back-whole
  ;; #94: everything sent before the prompt belongs to this evaluation
  (let ((size #+sbcl 5000000 #-sbcl 1000000)
        (sent nil) (go-on nil))
    (with-fake-server (conn)
      (call-with-channel-output
       conn
       (lambda (stream)
         (write-string (make-string size :initial-element #\a) stream)
         (finish-output stream)
         (setf sent t)
         (loop until go-on do (sleep 0.01))
         (write-string "next" stream)
         (finish-output stream)
         (setf sent :next)
         (sleep 0.5))
       (lambda (channel writer)
         (loop until sent do (sleep 0.01))
         (ok (= (length (repl-protocol::drain-channel-output channel)) size))
         (setf go-on t)
         (loop until (eq sent :next) do (sleep 0.01))
         (ok (equal (repl-protocol::drain-channel-output channel) "next"))
         (bt2:join-thread writer))))))

(deftest close-channel-waits-for-the-image
  ;; #100: the image can still flush, and has closed its side on return
  (let ((closing nil))
    (with-fake-server (conn)
      (call-with-channel-output
       conn
       (lambda (stream)
         (write-string "hello" stream)
         (finish-output stream)
         (loop until closing do (sleep 0.01))
         (sleep 0.3)
         (write-string "bye" stream)
         (finish-output stream)
         :flushed)
       (lambda (channel writer)
         (loop repeat 500 until (repl-protocol::repl-channel-output-socket channel) do (sleep 0.01))
         (sleep 0.1)
         (setf closing t)
         (ok (repl-close-channel channel))
         (ok (null (repl-protocol::repl-channel-output-socket channel)))
         (ok (eq (bt2:join-thread writer) :flushed)))))))

(deftest repl-eval-thread-option
  ;; #38: :THREAD picks the thread the request runs in; NIL or none is T
  (with-fake-server (conn 'mrepl-test-connection)
    (ok (equal (eval-result-values (repl-eval conn "1" :timeout 5)) '("T")))
    (ok (equal (eval-result-values (repl-eval conn "1" :thread nil :timeout 5)) '("T")))
    (ok (equal (eval-result-values (repl-eval conn "1" :thread 7 :timeout 5)) '("7")))
    (ok (equal (eval-result-values (repl-eval conn "1" :thread :repl-thread :timeout 5)) '(":REPL-THREAD")))))

(defclass debugger-test-connection (repl-protocol::swank-family-connection) ())

(defmethod rpc-symbol ((conn debugger-test-connection) operation)
  (case operation
    (:invoke-restart (wsym "T" "RESTART"))
    (:eval-in-frame (wsym "T" "EVAL-IN-FRAME"))
    ((:restart-frame :return-from-frame) (wsym "T" "RESTART-FRAME"))
    ;; #48: a look-up that fails in the image and opens a level
    (:describe-symbol (wsym "T" "FAIL"))
    (t (error 'repl-protocol-error :message (format nil "no RPC for ~S" operation)))))

(defun fail-request (conn)
  "Enter the fake debugger the way REPL-EVAL does. → DEBUGGER-STATE."
  (call-with-result conn (list (wsym "T" "FAIL")) (repl-protocol::eval-values-parser 1) :timeout 5))

(deftest restart-with-arguments
  ;; #41: argument forms go to the restart; the resumed request's result comes back
  (with-fake-server (conn 'debugger-test-connection)
    (let ((state (fail-request conn)))
      (ok (typep state 'debugger-state))
      (ok (equal (mapcar #'restart-info-arguments (debugger-state-restarts state)) '(:none :some))
          "the level says which restarts take arguments")
      (let ((r (repl-invoke-restart conn 1 :arguments '("(+ 40 2)" "'x") :package "KEYWORD")))
        (ok (typep r 'eval-result))
        (ok (equal (eval-result-values r) '("(+ 40 2)" "'x"))))
      (ok (null (repl-debugger-state conn))))
    (fail-request conn)
    (ok (signals (repl-invoke-restart conn 5 :arguments '("1")) 'repl-invalid-restart))
    (ok (eval-result-aborted-p (repl-invoke-restart conn 0)) "a plain restart still works")))

(deftest restart-info-arguments-default
  ;; #41: a backend that cannot tell says :UNKNOWN
  (ok (eq (restart-info-arguments (make-instance 'restart-info :index 0 :name "ABORT" :description "x"))
          :unknown)))

(deftest restart-info-interactive
  ;; #43: whether a restart reads its own arguments (:INTERACTIVE)
  (ok (eq (restart-info-interactive-p (make-instance 'restart-info :index 0 :name "ABORT" :description "x"))
          :unknown)
      "unknown until the backend checked")
  (with-fake-server (conn 'debugger-test-connection)
    (let ((state (fail-request conn)))
      (ok (equal (mapcar #'restart-info-interactive-p (debugger-state-restarts state)) '(nil t))))
    (repl-invoke-restart conn 0)))

(deftest debugger-state-has-the-output-so-far
  ;; #102
  (ok (equal (debugger-state-output (make-instance 'debugger-state)) "") "none until the backend asked")
  (with-fake-server (conn 'debugger-test-connection)
    (ok (equal (debugger-state-output (fail-request conn)) "so far"))
    (repl-invoke-restart conn 0)))

(deftest restart-classifier-reads-interactive
  ;; #49: the image-side classifier finds a restart's :INTERACTIVE reader
  ;; where the Lisp keeps it (SBCL, CCL, ECL, ABCL); a missing restart is unknown
  (let ((classify (eval (read-from-string repl-protocol::+restart-arguments-classifier+))))
    (restart-case
        (let ((answer (funcall classify (list (find-restart 'classifier-ask) (find-restart 'classifier-plain) nil))))
          #+(or sbcl ccl ecl abcl)
          (ok (equal (mapcar #'second answer) '("T" "NIL" "UNKNOWN")))
          #-(or sbcl ccl ecl abcl)
          (ok (equal (third answer) '("UNKNOWN" "UNKNOWN")))
          #+(or sbcl ccl ecl abcl)
          (ok (equal (first (first answer)) "SOME") "a reader means arguments"))
      (classifier-ask (v) :interactive (lambda () (list 1)) v)
      (classifier-plain (v) v))))

(deftest resent-level-keeps-its-request
  ;; #45: a re-sent :debug for a pending level keeps that level's state: its
  ;; restarts' classes and the interrupted request, so a value given there
  ;; comes back
  (with-fake-server (conn 'debugger-test-connection)
    (let ((state (fail-request conn)))
      (ok (equal (wire-call conn (list (wsym "T" "RESEND")) :timeout 5) "resent"))
      (let ((again (repl-debugger-state conn)))
        (ok (eq again state) "the same level stays the same state")
        (ok (equal (repl-debugger-states conn) (list state)))
        (ok (equal (mapcar #'restart-info-arguments (debugger-state-restarts again)) '(:none :some)))
        (ok (equal (mapcar #'restart-info-interactive-p (debugger-state-restarts again)) '(nil t)))
        (ok (debugger-state-request-id again)))
      (let ((r (repl-invoke-restart conn 1 :arguments '("(+ 40 2)"))))
        (ok (and (typep r 'eval-result) (equal (eval-result-values r) '("(+ 40 2)")))
            "the interrupted request's values come back")))))

(deftest resent-level-does-not-end-a-resumed-wait
  ;; #45: the image re-sends the level a restart resumes from before the
  ;; restart's reply: the wait goes on to the interrupted request's result
  (with-fake-server (conn 'debugger-test-connection)
    (fail-request conn)
    (let ((r (repl-invoke-restart conn 1 :arguments '("(resend)"))))
      (ok (and (typep r 'eval-result) (equal (eval-result-values r) '("(resend)")))))))

(deftest resent-level-after-the-restart-aborts
  ;; #45: the level sent again after the restart's own request aborted: the
  ;; restart returned to it, so that level is the answer
  (with-fake-server (conn 'debugger-test-connection)
    (let* ((state (fail-request conn))
           (r (let ((*repl-timeout* 5)) (repl-invoke-restart conn 1 :arguments '("(cancel)")))))
      (ok (eq r state) "back at the same level")
      (ok (equal (repl-debugger-states conn) (list state))))
    (repl-invoke-restart conn 0)))

(deftest look-up-in-the-debugger-signals
  ;; #48: a look-up that enters the image's debugger signals, with the level's
  ;; state, and aborts that level: the debugger depth is as before
  (with-fake-server (conn 'debugger-test-connection)
    (let ((c (handler-case (progn (repl-describe conn "x") nil)
               (repl-remote-debugger-error (e) e))))
      (ok (typep c 'repl-remote-debugger-error))
      (ok (typep c 'repl-remote-error) "a REPL-REMOTE-ERROR")
      (ok (and c (equal (repl-remote-error-reason c) "boom")) "the condition text is the reason")
      (ok (and c (typep (repl-remote-debugger-error-state c) 'debugger-state)) "the level's state")
      (ok (and c (search "boom" (princ-to-string c)))))
    (ok (null (repl-debugger-states conn)) "the level it opened is gone")
    (ok (equal (wire-call conn (list (wsym "T" "ECHO") "after") :timeout 5) "after") "the connection still works")))

(deftest pending-debugger-levels
  ;; #27: every pending level, innermost first
  (with-fake-server (conn 'debugger-test-connection)
    (ok (null (repl-debugger-states conn)))
    (let ((state (fail-request conn)))
      (let ((states (repl-debugger-states conn)))
        (ok (equal states (list state)))
        (setf (cdr (last states)) (list :junk))
        (ok (equal (repl-debugger-states conn) (list state)) "a fresh list"))
      (repl-invoke-restart conn 0)
      (ok (null (repl-debugger-states conn))))))

(deftest resumed-request-is-followed
  ;; #25: a frame restarted by code in the frame, or by REPL-RESTART-FRAME,
  ;; gives the resumed request's outcome, not an abort
  (with-fake-server (conn 'debugger-test-connection)
    (fail-request conn)
    (let ((r (repl-eval-in-frame conn 0 "(restart-frame 0)")))
      (ok (typep r 'eval-result))
      (ok (and (typep r 'eval-result) (equal (eval-result-values r) '("7")))))
    (ok (null (repl-debugger-state conn)))
    (fail-request conn)
    (let ((r (repl-restart-frame conn 0)))
      (ok (and (typep r 'eval-result) (equal (eval-result-values r) '("7")))))
    (fail-request conn)
    (let ((r (repl-return-from-frame conn 0 "7")))
      (ok (and (typep r 'eval-result) (equal (eval-result-values r) '("7")))))
    (let ((state (fail-request conn)))
      (ok (equal (repl-eval-in-frame conn 0 "(+ 40 2)") "42") "a plain frame eval is unchanged")
      (ok (eq (repl-debugger-state conn) state) "and the level stays"))
    (ok (eval-result-aborted-p (repl-invoke-restart conn 0)))))

(deftest frame-eval-redefinition-keeps-the-level
  ;; #26: a defun evaluated in a frame redefines with a warning: its value
  ;; comes back, the warning is output, and the level stays
  (with-fake-server (conn 'debugger-test-connection)
    (let ((state (fail-request conn))
          (seen '()))
      (setf (repl-event-listener conn) (lambda (kind data) (push (list kind data) seen)))
      (ok (equal (repl-eval-in-frame conn 0 "(defun f () :new)") "F"))
      (ok (eq (repl-debugger-state conn) state) "the level stays")
      (ok (equal (repl-debugger-states conn) (list state)))
      (ok (find-if (lambda (e) (and (eq (first e) :output) (search "redefining" (second e)))) seen)
          "the warning is output"))
    (ok (eval-result-aborted-p (repl-invoke-restart conn 0)))))

(deftest frame-eval-values-one-per-line
  ;; #70: each value printed with PRIN1, one per line, on Swank and Slynk alike
  (with-fake-server (conn 'debugger-test-connection)
    (let ((state (fail-request conn)))
      (ok (equal (repl-eval-in-frame conn 0 "(values 1 2)") (format nil "1~%2")))
      (ok (equal (repl-eval-in-frame conn 0 "(values)") "") "no values: empty string")
      (ok (eq (repl-debugger-state conn) state) "the level stays"))
    (repl-invoke-restart conn 0)))

(deftest prompts-get-an-answer
  ;; #10: :read-from-minibuffer / :y-or-n-p are answered, NIL (C-g) by default
  (with-fake-server (conn)
    (ok (equal (wire-call conn (list (wsym "T" "ASK") "line") :timeout 5) '("EMACS-RETURN" 1 7 nil)))
    (ok (equal (wire-call conn (list (wsym "T" "ASK") "yn") :timeout 5) '("EMACS-RETURN" 1 7 nil)))
    (let ((asked '()))
      (setf (wire-prompt-function conn)
            (lambda (kind thread tag prompt) (push (list kind thread tag prompt) asked) "42"))
      (ok (equal (wire-call conn (list (wsym "T" "ASK") "line") :timeout 5) '("EMACS-RETURN" 1 7 "42")))
      (ok (equal asked '((:read-from-minibuffer 1 7 "Value: ")))))))

(deftest failing-prompt-functions-answer-the-default
  ;; #96: the image waits for the answer, whatever the function does
  (with-fake-server (conn)
    (flet ((ask (what) (wire-call conn (list (wsym "T" "ASK") what) :timeout 5)))
      (setf (wire-prompt-function conn) (lambda (&rest args) (declare (ignore args)) (error "failed"))
            (wire-read-string-function conn) (lambda (&rest args) (declare (ignore args)) (error "failed")))
      (testing "an error"
        (ok (equal (ask "line") '("EMACS-RETURN" 1 7 nil)))
        (ok (equal (ask "yn") '("EMACS-RETURN" 1 7 nil)))
        (ok (equal (ask "read") '("EMACS-RETURN-STRING" 1 7 ""))))
      (testing "an answer that cannot be sent"
        (setf (wire-prompt-function conn) (constantly #'car))
        (ok (equal (ask "line") '("EMACS-RETURN" 1 7 nil))))
      (ok (repl-connected-p conn)))))

(deftest swank-open-isolates-input
  ;; #10: a Swank connection without an environment reads end of file from
  ;; *standard-input* / *query-io* (not the image's stdin pipe)
  (let ((text (repl-protocol::wire-form-string
               (repl-protocol::isolate-input-form
                (make-instance 'repl-protocol::swank-family-connection :rpc-package "SWANK")))))
    (ok (search "swank::connection.env" (string-downcase text)) text)
    (ok (search "*query-io*" (string-downcase text)))
    (ok (search "*standard-input*" (string-downcase text)))
    (ok (search "ignore-errors" (string-downcase text)))))

;;; #54: forms the host prints for an image of another Lisp. SBCL prints a
;;; base-string (its namestrings, often the caller's names) as #A((n) BASE-CHAR
;;; . "…") when *PRINT-READABLY* is true and *READ-EVAL* false, as lisp-mcp
;;; prints; CCL, ECL and ABCL cannot read that.

(defun %base (string) (coerce string 'base-string))

(defmacro with-readable-printer (&body body)
  `(let ((*print-readably* t) (*read-eval* nil)) ,@body))

(deftest forms-for-the-image-print-base-strings-plainly
  (with-readable-printer
    (ok (equal (repl-protocol::load-system-form (%base "my-system")) "(asdf:load-system \"my-system\")"))
    (ok (equal (repl-protocol::load-system-form :my-system) "(asdf:load-system \"my-system\")")
        "a symbol names the system as ASDF does")
    (ok (equal (repl-protocol::in-package-form (%base "MY-PACKAGE")) "(in-package \"MY-PACKAGE\")"))
    (ok (equal (wire-form-string (%base "a\"b")) "\"a\\\"b\""))
    (let ((form (system-registry-form '("repl-protocol")))
          (dir (uiop:native-namestring (asdf:system-source-directory "repl-protocol"))))
      (ok (not (search "#A" form)) form)
      (ok (search (format nil "(:directory ~A)" (wire-form-string dir)) form)))))

(deftest load-system-sends-plain-strings
  (with-fake-server (conn 'mrepl-test-connection)
    (with-readable-printer
      (ok (equal (eval-result-values (repl-load-system conn (%base "my-system")))
                 '("(asdf:load-system \"my-system\")"))))))

(defclass image-kind-test-connection (repl-protocol::swank-family-connection)
  ((kind :initarg :kind :reader test-image-kind)))

(defmethod rpc-symbol ((conn image-kind-test-connection) operation)
  (case operation
    (:connection-info (wsym "T" (format nil "CONNECTION-INFO-~A" (test-image-kind conn))))
    (:compile-string (wsym "T" "COMPILE-IN"))
    (t (error 'repl-protocol-error :message (format nil "no RPC for ~S" operation)))))

(deftest step-only-on-images-that-step
  ;; #53: Swank and Slynk step only in SBCL; elsewhere STEP is the image's own
  ;; terminal stepper, which waits on a terminal nobody answers
  (dolist (case '(("SBCL" t) ("ECL" nil) ("Clozure Common Lisp" nil) ("ABCL" nil)))
    (destructuring-bind (kind steps) case
      (with-fake-server (conn 'image-kind-test-connection)
        (setf (slot-value conn 'kind) kind)
        (ok (eq (repl-capability-p conn :step) steps) kind)
        (ok (repl-capability-p conn :eval))
        (unless steps (ok (signals (repl-step conn 0) 'repl-not-supported) "REPL-STEP refuses"))
        (ok (eq (and (assoc :step (repl-capability-gaps conn)) t) (not steps)) "a missing stepper is a gap")))))

(deftest frame-ops-only-where-the-image-backend-has-them
  ;; #40: Swank and Slynk lack frame operations on some Lisps (cl-stack-micro#9):
  ;; the capability is not claimed, the gap says why, the operation refuses
  (dolist (case '(("SBCL" ())
                  ("ECL" (:eval-in-frame :restart-frame :return-from-frame))
                  ("Armed Bear Common Lisp" (:eval-in-frame :restart-frame :return-from-frame))
                  ("Clozure Common Lisp" (:restart-frame :return-from-frame))))
    (destructuring-bind (kind missing) case
      (with-fake-server (conn 'image-kind-test-connection)
        (setf (slot-value conn 'kind) kind)
        (let ((gaps (repl-capability-gaps conn)))
          (dolist (capability '(:eval-in-frame :restart-frame :return-from-frame))
            (let ((gone (member capability missing)))
              (ok (eq (not (repl-capability-p conn capability)) (and gone t))
                  (format nil "~A ~(~A~)" kind capability))
              (ok (eq (and (stringp (cdr (assoc capability gaps))) t) (and gone t))
                  (format nil "~A ~(~A~) has a reason" kind capability))))
          (ok (every (lambda (gap) (not (repl-capability-p conn (car gap)))) gaps)
              "a gap is never claimed"))
        (when (member :eval-in-frame missing)
          (ok (signals (repl-eval-in-frame conn 0 "1") 'repl-not-supported) "REPL-EVAL-IN-FRAME refuses"))
        (when (member :restart-frame missing)
          (ok (signals (repl-restart-frame conn 0) 'repl-not-supported) "REPL-RESTART-FRAME refuses"))
        (when (member :return-from-frame missing)
          (ok (signals (repl-return-from-frame conn 0 "1") 'repl-not-supported) "REPL-RETURN-FROM-FRAME refuses"))))))

(deftest compile-string-names-a-buffer-the-image-takes
  ;; lisp-mcp#185: ABCL's backend makes a pathname with the buffer as its :NAME,
  ;; and a name with a / in it is an error there
  (dolist (case '(("SBCL" "/tmp/src/a.lisp" "/tmp/src/a.lisp")
                  ("Armed Bear Common Lisp" "/tmp/src/a.lisp" "a.lisp")
                  ("Armed Bear Common Lisp" "C:\\src\\a.lisp" "a.lisp")
                  ("Armed Bear Common Lisp" nil "repl")))
    (destructuring-bind (kind filename buffer) case
      (with-fake-server (conn 'image-kind-test-connection)
        (setf (slot-value conn 'kind) kind)
        (let ((note (first (compile-result-notes
                            (repl-compile-string conn "(foo)" :filename filename)))))
          (ok (equal (format nil "buffer ~A" buffer) (compiler-note-message note))
              (format nil "~A, ~A: buffer ~A" kind filename buffer))
          (ok (equal (or filename "repl") (source-location-file (compiler-note-location note)))
              "a note is in the file that was given"))))))

(deftest open-channel-without-mrepl-names-the-protocol-function
  ;; #23: Swank has no CREATE-MREPL; the refusal names REPL-OPEN-CHANNEL, which
  ;; OPERATION-CAPABILITY maps to :CHANNELS
  (with-fake-server (conn 'image-kind-test-connection)
    (setf (slot-value conn 'kind) "SBCL")
    (ok (not (repl-capability-p conn :channels)))
    (let ((operation (handler-case (progn (repl-open-channel conn) :opened)
                       (repl-not-supported (c) (repl-not-supported-operation c)))))
      (ok (eq operation 'repl-open-channel) (prin1-to-string operation))
      (ok (eq (operation-capability operation) :channels)))))

(defun %starts-as-itself (impl)
  "True when `ros -L IMPL` starts that Lisp, with the environment SPAWN-IMAGE
gives a child. Otherwise prints what it printed (cl-workspace#243)."
  (let ((expect (cdr (assoc (repl-protocol::lisp-family impl)
                            '(("ccl" . "Clozure") ("ecl" . "ECL") ("abcl" . "Armed Bear"))
                            :test #'string=)))
        (command (list "ros" "-L" impl "+Q" "-e" "(princ (lisp-implementation-type))" "-q")))
    (multiple-value-bind (code out err)
        (handler-case (process-protocol:run command :output :string :error-output :string
                                                    :env (repl-protocol::image-environment command nil))
          (error (e) (values nil "" (princ-to-string e))))
      (or (and (eql code 0) expect (search expect out) t)
          (progn (format t "~&;; ~A does not start as itself (exit ~A):~%~A~A~%" impl code out err)
            nil)))))

(defun %other-lisps ()
  "Roswell impls installed here for CCL, ECL and ABCL, one per family, that
start as that Lisp (a CI slot's Roswell may start another)."
  (multiple-value-bind (code out)
      (handler-case (process-protocol:run '("ros" "list" "installed") :output :string)
        (error () nil))
    (when (eql code 0)
      (remove-if-not
       #'%starts-as-itself
       (remove-duplicates
        (loop for line in (uiop:split-string out :separator '(#\Newline))
              for impl = (subseq line 0 (or (position #\/ line) (length line)))
              when (and (position #\/ line)
                        (member (repl-protocol::lisp-family impl) '("ccl" "ecl" "abcl") :test #'string=))
                collect impl)
        :test #'string=)))))

(deftest image-forms-read-on-other-lisps
  ;; each installed Lisp reads the registry and load-system forms this host prints
  (let ((process-protocol:*process-backend* (or process-protocol:*process-backend*
                                                (process-backend-uiop:use-uiop-process-backend)))
        (lisps (%other-lisps)))
    (unless lisps (skip "no CCL, ECL or ABCL under Roswell"))
    (dolist (impl lisps)
      (testing impl
        (multiple-value-bind (port process)
            (with-readable-printer
              (spawn-image
               (lambda (port-file)
                 (list "(require :asdf)"
                       (system-registry-form '("repl-protocol"))
                       (format nil "(with-open-file (o ~A :direction :output :if-exists :supersede) (write (if (and (asdf:find-system \"repl-protocol\" nil) (equal (read-from-string ~A) '(asdf:load-system \"my-system\"))) 4243 1) :stream o))"
                               (wire-form-string port-file)
                               (wire-form-string (repl-protocol::load-system-form (%base "my-system"))))
                       "(sleep 1)" "(uiop:quit 0)"))
               :command (list "ros" "-L" impl "+Q" "run" "--") :timeout 180))
          (ok (eql port 4243))
          (kill-image process))))))

#+sbcl ; base-strings are SBCL's; the fallback image is this Lisp
(deftest port-file-prints-plainly
  ;; backends print the port file into their start form with ~S
  (let ((process-protocol:*process-backend* (or process-protocol:*process-backend*
                                                (process-backend-uiop:use-uiop-process-backend)))
        (repl-protocol:*default-image-command* '("no-such-ros-5a1c" "run" "--"))
        (printed nil))
    (multiple-value-bind (port process)
        (with-readable-printer
          (spawn-image
           (lambda (port-file)
             (setf printed (format nil "~S" port-file))
             (list "(require :asdf)"
                   (format nil "(with-open-file (o ~S :direction :output :if-exists :supersede) (write 4244 :stream o))" port-file)
                   "(sleep 1)" "(uiop:quit 0)"))
           :timeout 60))
      (ok (eql port 4244))
      (ok (eql 0 (search "\"" printed)) printed)
      (kill-image process))))
