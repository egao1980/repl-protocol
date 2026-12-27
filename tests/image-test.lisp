;;; A server package with what the support code uses of Swank and Slynk, and a
;;; server that really evaluates requests, each in its own thread. The backends'
;;; own tests run the same code in a real image.

(defpackage #:repl-protocol/fake-image
  (:use #:cl)
  (:export #:*emacs-connection* #:*connection-closed-hook* #:init-inspector #:*thread-id*))

(in-package #:repl-protocol/fake-image)

(defvar *emacs-connection* nil)
(defvar *connection-closed-hook* '())

(defvar *thread-id* nil)

(defvar *send-counter*)

(defun current-thread-id () *thread-id*)

(defun send-to-remote-channel (id message)
  "A connection is (:connection SEND)."
  (funcall (second *emacs-connection*) (list :channel-send id message)))

(defmacro with-buffer-syntax ((&optional package) &body body)
  (declare (ignore package))
  `(progn ,@body))

(defun eval-in-frame (form frame)
  "FORM's values; this server's frames have no variables."
  (declare (ignore frame))
  (eval form))

(defun init-inspector (string)
  "A view titled with the value of the form in STRING, and no parts."
  (list :title (prin1-to-string (eval (read-from-string string))) :id 1 :content (list nil 0 0 0)))

(in-package #:repl-protocol/tests)

(defclass image-test-connection (swank-family-connection) ())

(defmethod rpc-symbol ((conn image-test-connection) operation)
  (ecase operation
    (:init-inspector (wsym "REPL-PROTOCOL/FAKE-IMAGE" "INIT-INSPECTOR"))))

(defvar *interrupted* '() "Threads the server was asked to interrupt, newest first.")

(defun evaluate-request (stream lock connection form package id)
  (let* ((value (handler-case
                    (let ((repl-protocol/fake-image:*emacs-connection* connection)
                          (repl-protocol/fake-image:*thread-id* (+ 1000 id))
                          (*package* (find-package package)))
                      (list :ok (eval (read-from-string (wire-form-string form)))))
                  (error (e) (list :abort (princ-to-string e))))))
    (bt2:with-lock-held (lock)
      (write-message stream (list :return value id)))))

(defun evaluating-server-loop (stream)
  (let ((lock (bt2:make-lock)) (threads '()))
    (let ((connection (list :connection (lambda (event) (bt2:with-lock-held (lock) (write-message stream event))))))
      (loop for message = (handler-case (read-message stream)
                            ((or repl-error stream-error) () nil))
                while message
                do (when (string= (symbol-name (first message)) "EMACS-REX")
                     (destructuring-bind (form package thread id) (rest message)
                       (declare (ignore thread))
                       (push (bt2:make-thread
                              (lambda () (evaluate-request stream lock connection form package id))
                              :name "fake image worker")
                             threads)))
                   (when (string= (symbol-name (first message)) "EMACS-INTERRUPT")
                     (push (second message) *interrupted*)))
      (mapc #'bt2:join-thread threads)
      (dolist (hook repl-protocol/fake-image:*connection-closed-hook*) (funcall hook connection)))))

(defun call-with-evaluating-server (count function)
  "Call FUNCTION with COUNT connections to one evaluating server."
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t :element-type '(unsigned-byte 8)))
         (servers '())
         (conns '()))
    (unwind-protect
         (progn
           (dotimes (i count)
             (push (open-wire-connection 'image-test-connection "127.0.0.1"
                                         (usocket:get-local-port listener)
                                         :rpc-package "REPL-PROTOCOL/FAKE-IMAGE")
                   conns)
             (let ((client (usocket:socket-accept listener)))
               (push (bt2:make-thread
                      (lambda ()
                        (unwind-protect (evaluating-server-loop (usocket:socket-stream client))
                          (handler-case (usocket:socket-close client)
                            (stream-error () nil))))
                      :name "evaluating server")
                     servers)))
           (apply function (reverse conns)))
      (mapc #'wire-close conns)
      (usocket:socket-close listener)
      (mapc #'bt2:join-thread servers))))

(defun kept-symbols ()
  "Names of the results the fake image holds."
  (let ((names '()))
    (do-symbols (symbol '#:repl-protocol/fake-image names)
      (when (eql 0 (search "REPL-PROTOCOL-RESULT-" (symbol-name symbol)))
        (push (symbol-name symbol) names)))))

(deftest evaluation-reads-like-a-repl
  (call-with-evaluating-server
   1
   (lambda (conn)
     (let ((r (repl-eval conn "(princ \"out\") (values 1 :two \"three\")")))
       (ok (equal (eval-result-values r) '("1" ":TWO" "\"three\"")))
       (ok (equal (eval-result-output r) "out")))
     (ok (equal (eval-result-values (repl-eval conn "")) '()))
     (ok (eval-result-aborted-p (repl-eval conn "(error \"no\")"))))))

(deftest results-belong-to-their-connection
  ;; #92: ids start at 1 on every connection
  (call-with-evaluating-server
   2
   (lambda (one two)
     (let ((first (repl-eval one "(list :from-one)"))
           (second (repl-eval two "(list :from-two)")))
       (ok (eql (eval-result-id first) (eval-result-id second)))
       (ok (equal (inspector-view-title (repl-inspect-result one first)) "(:FROM-ONE)"))
       (ok (equal (inspector-view-title (repl-inspect-result two second)) "(:FROM-TWO)"))))))

(deftest image-keeps-the-last-results
  ;; #92
  (let ((*kept-results* 3))
    (call-with-evaluating-server
     1
     (lambda (conn)
       (let ((results (loop for i below 8 collect (repl-eval conn (format nil "(values ~D :b)" i)))))
         (ok (= (length (kept-symbols)) 3))
         (ok (equal (inspector-view-title (repl-inspect-result conn (sixth results))) "5"))
         (ok (equal (inspector-view-title (repl-inspect-result conn (eighth results) 1)) ":B"))
         (ok (signals (repl-inspect-result conn (fifth results)) 'repl-remote-error)))
       (testing "an aborted evaluation keeps nothing"
         (let ((aborted (repl-eval conn "(error \"no\")")))
           (ok (= (length (kept-symbols)) 2))
           (ok (signals (repl-inspect-result conn aborted) 'repl-remote-error))))))
    (testing "a closed connection leaves nothing"
      (ok (null (kept-symbols))))))

(deftest reply-is-cut-to-fit-a-message
  ;; #95
  (call-with-evaluating-server
     1
     (lambda (conn)
       ;; the first request brings the support code, which is over the limit used here
       (repl-eval conn "nil")
       (let ((repl-protocol::*message-limit* 20000))
         (flet ((octets (r)
                  (length (encode-message (list :return (list :ok (list (eval-result-output r) (eval-result-values r)))
                                                1)))))
           (testing "what fits is whole"
             (let ((r (repl-eval conn "(progn (write-string (make-string 8000 :initial-element #\\a))
                                            (make-string 8000 :initial-element #\\b))")))
               (ok (= (length (eval-result-output r)) 8000))
               (ok (= (length (first (eval-result-values r))) 8002))))
           (loop for (what code) in '(("output" "(progn (write-string (make-string 20001 :initial-element #\\a)) nil)")
                                      ("a value" "(make-string 20001 :initial-element #\\b)")
                                      ("escaped characters" "(make-string 15000 :initial-element #\\\")")
                                      ("characters of 3 octets"
                                       "(progn (write-string (make-string 15000 :initial-element (code-char 8364))) nil)")
                                      ("both, and several values"
                                       "(progn (write-string (make-string 30000 :initial-element #\\a))
                                        (values 1 (make-string 30000 :initial-element #\\b) 3))"))
                 do (testing what
                      (let ((r (repl-eval conn code)))
                        (ok (search "[cut by repl-protocol: "
                                    (format nil "~A~{~A~}" (eval-result-output r) (eval-result-values r))))
                        (ok (< 9000 (octets r) 20007)))))
           (testing "a request over the limit is refused before it is sent"
             (ok (signals (repl-eval conn (make-string 20001 :initial-element #\Space)) 'repl-protocol-error)))
           (ok (equal (eval-result-values (repl-eval conn "(+ 1 2)")) '("3"))))))))

(deftest image-tells-the-connections-that-asked
  ;; #87
  (call-with-evaluating-server
   3
   (lambda (one two gone)
     (let ((seen-one '()) (seen-two '()))
       (setf (repl-event-listener one) (lambda (kind data) (push (list kind data) seen-one))
             (repl-event-listener two) (lambda (kind data) (push (list kind data) seen-two)))
       (flet ((tell (conn code)
                (eval-result-values (repl-eval conn (format nil "(repl-protocol.image:notify ~A)" code)))))
         (repl-image-events one)
         (ok (equal (tell two "\"run\" '(7 \"done\" :ok nil)") '("1")) "only those that asked")
         (repl-image-events two)
         (repl-image-events two)
         (ok (equal (tell two "'commit 8") '("2")) "each once")
         (repl-image-events gone)
         (wire-close gone)
         (ok (loop repeat 100 thereis (equal (tell one "\"later\" t") '("2")) do (sleep 0.05))
             "a closed connection is told nothing")
         (testing "data that would not read back is refused, and the connection goes on"
           (dolist (data '("(vector 1)" "'(1 . 2)" "'cl-user::foo" "1.5"))
             (ok (eval-result-aborted-p (repl-eval one (format nil "(repl-protocol.image:notify \"x\" ~A)" data)))
                 data)))
         (testing "so is data larger than a message"
           (let ((repl-protocol::*message-limit* 20000))
             (repl-image-events one)
             (ok (eval-result-aborted-p
                  (repl-eval one "(repl-protocol.image:notify \"x\" (make-string 19000 :initial-element #\\a))")))))
         (ok (equal (first (last seen-one)) '(:image ("run" (7 "done" :ok nil)))))
         (ok (equal (first (last seen-two)) '(:image ("COMMIT" 8)))))))))

(deftest support-code-is-sent-once
  (call-with-evaluating-server
   1
   (lambda (conn)
     (repl-eval conn "1")
     (let ((repl-protocol::*message-limit* 2500))
       (ok (equal (eval-result-values (repl-eval conn "(+ 1 2)")) '("3")))))))

(deftest interrupt-names-its-request
  ;; #93: the server is asked for the request's own thread, not its newest
  (call-with-evaluating-server
   1
   (lambda (conn)
     (flet ((start (code &rest options)
              (bt2:make-thread (lambda () (apply #'repl-eval conn code options)) :name "caller"))
            (thread-of (thread) (first (eval-result-values (bt2:join-thread thread)))))
       (let ((code "(progn (sleep 1.5) (repl-protocol/fake-image::current-thread-id))"))
         (testing "by the thread that waits, and by the id"
           (setf *interrupted* '())
           (let ((slow (start code)))
             (sleep 0.3)
             (let ((other (start code)))
               (sleep 0.3)
               (ok (repl-interrupt conn :request slow))
               (ok (repl-interrupt conn :request 1))
               (sleep 0.2)
               (let ((id (thread-of slow)))
                 (ok (equal (mapcar #'princ-to-string *interrupted*) (list id id)))
                 (ok (not (equal id (thread-of other)))))
               (ok (null (repl-interrupt conn :request slow)) "a request that is over"))))
         (testing "the restart of a timeout"
           (setf *interrupted* '())
           (let ((slow (bt2:make-thread
                        (lambda ()
                          (handler-bind ((repl-timeout (lambda (c)
                                                         (declare (ignore c))
                                                         (invoke-restart 'interrupt))))
                            (repl-eval conn code :timeout 1)))
                        :name "caller")))
             (sleep 0.3)
             (let ((other (start code)) (id (thread-of slow)))
               (bt2:join-thread other)
               (ok (equal (mapcar #'princ-to-string *interrupted*) (list id))))))
         (testing "without :REQUEST: the server's newest"
           (setf *interrupted* '())
           (ok (repl-interrupt conn))
           (repl-eval conn "1")
           (ok (equal *interrupted* '(t)))))))))
