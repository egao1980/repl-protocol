(in-package #:repl-protocol/tests)

;;; Bounded network I/O (io-socket, egao1980/io-protocol#7): connect and send
;;; are bounded; waiting for a reply is bounded only by the request's own
;;; :TIMEOUT, so long evaluations still work with the defaults.

(defun seconds-since (start)
  (/ (- (get-internal-real-time) start) internal-time-units-per-second))

(defmacro timed (&body body)
  "→ (values result-or-condition seconds). An error is returned, not signalled."
  (let ((start (gensym "START")))
    `(let ((,start (get-internal-real-time)))
       (values (handler-case (progn ,@body) (error (e) e))
               (seconds-since ,start)))))

(defun call-with-mute-peer (fn)
  "A loopback listener whose one accepted connection is never read or written
until FN (called with the port) returns."
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t
                                                        :element-type '(unsigned-byte 8)))
         (release (list nil))
         (thread (bt2:make-thread
                  (lambda ()
                    (let ((client (handler-case (usocket:socket-accept listener)
                                    (error () nil))))
                      (when client
                        (loop until (car release) do (sleep 0.02))
                        (handler-case (usocket:socket-close client)
                          (error () nil)))))
                  :name "mute peer")))
    (unwind-protect (funcall fn (usocket:get-local-port listener))
      (setf (car release) t)
      (handler-case (usocket:socket-close listener)
        (error () nil))
      (bt2:join-thread thread))))

(defmacro with-mute-peer ((port) &body body)
  `(call-with-mute-peer (lambda (,port) ,@body)))

(defun try-connect-timeout (port tries)
  "Open connections to PORT (a listener with backlog 1 that never accepts) until
one runs into its 0.5 s connect timeout. → that condition and its seconds, or
NIL when every connect succeeded or failed otherwise."
  (let ((held '()))
    (unwind-protect
         (loop repeat tries
               do (multiple-value-bind (r secs)
                      (timed (open-wire-connection 'wire-connection "127.0.0.1" port
                                                   :connect-timeout 0.5 :rpc-package "SWANK"))
                    (cond ((and (typep r 'repl-connection-error)
                                (typep (repl-connection-error-cause r) 'io-socket:io-connect-timeout))
                           (return (values r secs)))
                          ((typep r 'wire-connection) (push r held))
                          (t (return nil)))))
      (mapc #'wire-close held))))

(deftest connect-times-out
  ;; A full backlog drops SYNs on Linux and macOS; Windows refuses instead.
  (let ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t :backlog 1
                                                       :element-type '(unsigned-byte 8))))
    (unwind-protect
         (multiple-value-bind (r secs) (try-connect-timeout (usocket:get-local-port listener) 64)
           (if r
               (progn
                 (ok (typep r 'repl-connection-error))
                 (ok (<= 0.4 secs 3) (format nil "~,3f s" secs)))
               (skip "no connect hangs here (a full backlog refuses)")))
      (usocket:socket-close listener))))

(deftest refused-connect-is-a-connection-error
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t))
         (port (usocket:get-local-port listener)))
    (usocket:socket-close listener)
    (let ((r (timed (open-wire-connection 'wire-connection "127.0.0.1" port
                                          :rpc-package "SWANK"))))
      (ok (typep r 'repl-connection-error) (princ-to-string r))
      (ok (typep (repl-connection-error-cause r) 'io-socket:io-socket-error)))))

(deftest silent-server-first-request-times-out
  ;; accepts and never answers: the connect is quick, the first request
  ;; (lisp-mcp asks for connection-info) ends at its own timeout
  (with-mute-peer (port)
    (multiple-value-bind (conn secs)
        (timed (open-wire-connection 'wire-connection "127.0.0.1" port
                                     :connect-timeout 2 :rpc-package "SWANK"))
      (ok (typep conn 'wire-connection) (princ-to-string conn))
      (ok (< secs 2))
      (when (typep conn 'wire-connection)
        (unwind-protect
             (multiple-value-bind (r secs)
                 (timed (let ((*repl-timeout* 0.5))
                          (wire-call conn (list (wsym "SWANK" "CONNECTION-INFO")))))
               (ok (typep r 'repl-timeout) (princ-to-string r))
               (ok (<= 0.4 secs 3) (format nil "~,3f s" secs)))
          (wire-close conn))))))

(deftest send-to-image-that-stopped-reading-times-out
  (with-mute-peer (port)
    (let ((conn (open-wire-connection 'wire-connection "127.0.0.1" port
                                      :write-timeout 0.5 :rpc-package "SWANK"))
          ;; 15 MB forms (inside the 24-bit frame length) until a send stalls:
          ;; Windows accepts a whole 15 MB send while its buffer is not full
          (big (make-string 15000000 :initial-element #\x)))
      (unwind-protect
           (multiple-value-bind (r secs)
               (timed (loop for id from 1 to 16
                            do (repl-protocol::wire-send conn (list :emacs-rex big "CL-USER" t id))
                            finally (return :never-stalled)))
             (ok (typep r 'repl-connection-error) (princ-to-string r))
             (ok (typep (repl-connection-error-cause r) 'io-socket:io-write-timeout))
             (if (member :abcl *features*)
                 (skip "Babel encodes the 15 MB frame in about 70 s on ABCL (egao1980/encoding-protocol#28)")
                 (ok (< secs 20) (format nil "~,3f s" secs)))
             ;; the frame is cut short: the connection is gone
             (ok (not (repl-connected-p conn)))
             (ok (signals (wire-rex conn (list (wsym "T" "ECHO") 1) :timeout 2)
                          'repl-connection-error)))
        (wire-close conn)))))

(deftest slow-evaluation-succeeds-with-defaults
  ;; no read idle limit: a reply after several silent seconds still arrives
  (with-fake-server (conn)
    (multiple-value-bind (r secs) (timed (wire-call conn (list (wsym "T" "DELAY") 4)))
      (ok (equal r "slow done") (princ-to-string r))
      (ok (>= secs 3.9)))))

(deftest close-of-idle-connection-is-prompt
  (with-fake-server (conn)
    (sleep 0.2)
    (multiple-value-bind (r secs) (timed (wire-close conn))
      (ok (eq r conn))
      (ok (< secs 1.5) (format nil "~,3f s" secs)))))
