(in-package #:repl-protocol/tests)

;;; #97, #98: what a spawned image leaves behind: its process and its files. The
;;; image is this Lisp (no such Roswell), and its server is a loopback listener
;;; of this process.

(defmacro with-own-lisp (&body body)
  `(let ((repl-protocol:*default-image-command* '("no-such-ros-5a1c" "run" "--"))
         (process-protocol:*process-backend* (or process-protocol:*process-backend*
                                                 (process-backend-uiop:use-uiop-process-backend))))
     ,@body))

(defun log-of (port-file)
  (make-pathname :type "log" :defaults (pathname port-file)))

(defun port-form (port-file port)
  (format nil "(with-open-file (o ~S :direction :output :if-exists :supersede) (write ~D :stream o))"
          port-file port))

(defun marker-file ()
  (merge-pathnames (format nil "repl-cleanup-~A.mark" (repl-protocol::random-token)) (uiop:temporary-directory)))

(defun late-marker-form (marker)
  "The image that still runs after 5 s writes MARKER."
  (format nil "(progn (sleep 5) (with-open-file (o ~S :direction :output)))" (uiop:native-namestring marker)))

#+sbcl
(deftest unwound-spawn-leaves-nothing
  ;; #97: any way out of the wait but with a port
  (with-own-lisp
    (let ((marker (marker-file)) (port-file nil))
      (unwind-protect
           (progn
             (ok (eq :unwound
                     (handler-case
                         (sb-ext:with-timeout 2
                           (spawn-image (lambda (file)
                                          (setf port-file file)
                                          (list (late-marker-form marker) "(sleep 600)"))))
                       (sb-ext:timeout () :unwound))))
             (ok (not (probe-file (log-of port-file))))
             (sleep 6)
             (ok (not (probe-file marker)) "the image was stopped"))
        (uiop:delete-file-if-exists marker)))))

#+sbcl
(deftest failed-connect-stops-the-image
  ;; #97: the image is up, the connection to it fails
  (with-own-lisp
    (let ((marker (marker-file)) (port-file nil))
      (unwind-protect
           (progn
             (ok (signals (spawn-connection
                           (lambda (file)
                             (setf port-file file)
                             (list (port-form file 4244) (late-marker-form marker) "(sleep 600)"))
                           (lambda (port)
                             (error 'repl-connection-error :message (format nil "no server at ~D" port)))
                           :timeout 60)
                          'repl-connection-error))
             (ok (not (probe-file port-file)))
             (ok (not (probe-file (log-of port-file))))
             (sleep 6)
             (ok (not (probe-file marker)) "the image was stopped"))
        (uiop:delete-file-if-exists marker)))))

#+sbcl
(deftest log-file-goes-with-the-image
  ;; #98
  (with-own-lisp
    (loop for ended in '(nil t)
          do (testing (if ended "an image that ended by itself keeps its log" "disconnect :kill deletes it")
               (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t :element-type '(unsigned-byte 8)))
                      (port (usocket:get-local-port listener))
                      (conn (spawn-connection
                             (lambda (file) (list "(format t \"last words~%\")" (port-form file port) "(sleep 600)"))
                             (lambda (port) (open-wire-connection 'wire-connection "127.0.0.1" port :rpc-package "SWANK"))
                             :timeout 60))
                      (server (usocket:socket-accept listener))
                      (log (connection-log-file conn))
                      (process (connection-process conn)))
                 (unwind-protect
                      (progn
                        (ok (search "last words" (uiop:read-file-string log)))
                        (when ended
                          (usocket:socket-close server)
                          (loop repeat 200 while (repl-connected-p conn) do (sleep 0.01)))
                        (repl-disconnect conn :kill t)
                        (ok (not (process-protocol:alive-p process)))
                        (if ended
                            (ok (and (equal (connection-log-file conn) log) (probe-file log)))
                            (ok (not (or (connection-log-file conn) (probe-file log))))))
                   (repl-protocol::discard-image process log)
                   (unless ended (usocket:socket-close server))
                   (usocket:socket-close listener)))))))
