(in-package #:repl-protocol/tests)

;;; #60: calls on one connection from several threads. A connection whose
;;; wire cannot run them side by side gets them one at a time; debugger calls
;;; take turns on every connection.

(defclass counting-connection (repl-connection)
  ((lock :initform (bt2:make-lock) :reader counting-lock)
   (inside :initform 0 :accessor counting-inside)
   (most :initform 0 :accessor counting-most)
   (concurrent :initarg :concurrent :initform nil :reader counting-concurrent)
   (stop :initarg :stop :initform nil :reader counting-stop
         :documentation "REPL-EVAL returns this DEBUGGER-STATE when set.")))

(defmethod repl-concurrent-p ((conn counting-connection))
  (counting-concurrent conn))

(defun counted (conn seconds value)
  "VALUE after SECONDS, noting how many calls on CONN run at once."
  (bt2:with-lock-held ((counting-lock conn))
    (setf (counting-most conn) (max (counting-most conn) (incf (counting-inside conn)))))
  (sleep seconds)
  (bt2:with-lock-held ((counting-lock conn))
    (decf (counting-inside conn)))
  value)

(defmethod repl-eval ((conn counting-connection) string &key package timeout)
  (declare (ignore package timeout))
  (or (counting-stop conn)
      (counted conn (if (equal string "slow") 1.5 0.05)
               (make-instance 'eval-result :values (list string)))))

(defmethod repl-describe ((conn counting-connection) name &key package)
  (declare (ignore package))
  (counted conn 0.05 name))

(defmethod repl-backtrace ((conn counting-connection) &key start end)
  (declare (ignore start end))
  (counted conn 0.05 '()))

(defun most-at-once (conn count function)
  "Call FUNCTION with 0 … COUNT-1, each in its own thread; → the most calls on CONN that ran at once."
  (mapc #'bt2:join-thread
        (loop for i below count
              collect (let ((i i)) (bt2:make-thread (lambda () (funcall function i))))))
  (counting-most conn))

(deftest serial-connection-takes-turns
  (let ((conn (make-instance 'counting-connection)))
    (ok (not (repl-concurrent-p conn)) "a connection is serial unless its backend says otherwise")
    (flet ((call (i)
             (if (evenp i)
                 (repl-eval conn (princ-to-string i))
                 (repl-describe conn "x"))))
      (ok (= 1 (most-at-once conn 8 #'call)) "one call at a time"))))

(deftest concurrent-connection-runs-calls-together
  (let ((conn (make-instance 'counting-connection :concurrent t)))
    (ok (< 1 (most-at-once conn 8 (lambda (i) (repl-eval conn (princ-to-string i)))))
        "evaluations run side by side"))
  (let ((conn (make-instance 'counting-connection :concurrent t)))
    (ok (= 1 (most-at-once conn 8 (lambda (i) (declare (ignore i)) (repl-backtrace conn))))
        "debugger calls take turns")))

(deftest debugger-entry-ends-the-turn
  ;; an evaluation that stops returns its DEBUGGER-STATE: the next debugger call
  ;; does not wait for it
  (let* ((state (make-instance 'debugger-state :thread 1 :level 1 :condition "boom"))
         (conn (make-instance 'counting-connection :stop state)))
    (ok (eq state (repl-eval conn "boom")))
    (let ((done nil))
      (bt2:join-thread (bt2:make-thread (lambda () (setf done (listp (repl-backtrace conn))))))
      (ok done))))

(deftest busy-connection-times-out
  (let* ((conn (make-instance 'counting-connection))
         (slow (bt2:make-thread (lambda () (repl-eval conn "slow")))))
    (sleep 0.2)
    (ok (signals (let ((*repl-timeout* 0.2)) (repl-describe conn "x")) 'repl-timeout)
        "a call that cannot get its turn in time")
    (ok (equal "x" (handler-bind ((repl-timeout (lambda (c) (invoke-restart (find-restart 'keep-waiting c)))))
                     (let ((*repl-timeout* 0.2)) (repl-describe conn "x"))))
        "KEEP-WAITING waits for the turn")
    (bt2:join-thread slow)))

(deftest restart-arguments-still-checked
  ;; the turn's :AROUND on REPL-INVOKE-RESTART keeps the capability check
  (let ((conn (make-instance 'counting-connection)))
    (ok (signals (repl-invoke-restart conn 0 :arguments '("1")) 'repl-not-supported))))

;;; #63: the inspector is one per connection; a sequence of inspector calls
;;; holds the turn with WITH-REPL-TURN.

(defclass inspector-connection (counting-connection)
  ((current :initform nil :accessor inspector-current)))

(defmethod repl-inspect ((conn inspector-connection) string &key package)
  (declare (ignore package))
  (setf (inspector-current conn) string)
  (counted conn 0.02 (make-instance 'inspector-view :title string)))

(defmethod repl-inspect-part ((conn inspector-connection) index)
  (counted conn 0.02 (make-instance 'inspector-view
                                    :title (format nil "~A/~D" (inspector-current conn) index))))

(deftest inspector-calls-take-turns
  (let ((conn (make-instance 'inspector-connection :concurrent t)))
    (ok (= 1 (most-at-once conn 8 (lambda (i)
                                    (if (evenp i)
                                        (repl-inspect conn (princ-to-string i))
                                        (repl-inspect-part conn 0)))))
        "one inspector call at a time, also on a concurrent connection")))

(deftest inspect-sequence-holds-the-turn
  (let* ((conn (make-instance 'inspector-connection :concurrent t))
         (titles (make-array 8)))
    (most-at-once conn 8 (lambda (i)
                           (setf (aref titles i)
                                 (with-repl-turn (conn)
                                   (repl-inspect conn (princ-to-string i))
                                   (inspector-view-title (repl-inspect-part conn 0))))))
    (ok (every (lambda (i) (equal (format nil "~D/0" i) (aref titles i))) '(0 1 2 3 4 5 6 7))
        (format nil "each sequence sees its own object: ~S" titles))))

;;; #63: a call whose thread enters the debugger gives the turn back first.

(defmethod repl-documentation ((conn counting-connection) name &key package)
  (declare (ignore package))
  ;; what an unhandled ERROR does next; CCL in --batch quits inside ERROR,
  ;; before any debugger hook
  (invoke-debugger (make-condition 'simple-error :format-control "documentation of ~A failed"
                                                 :format-arguments (list name))))

(defun describe-in-time (conn name)
  "REPL-DESCRIBE on another thread with a short turn timeout; → its value or :TIMEOUT."
  (bt2:join-thread
   (bt2:make-thread (lambda ()
                      (handler-case (let ((*repl-timeout* 1)) (repl-describe conn name))
                        (repl-timeout () :timeout))))))

(deftest debugger-in-a-turn-gives-it-back
  (let* ((conn (make-instance 'counting-connection))
         (stopped (bt2:make-semaphore))
         (resume (bt2:make-semaphore))
         (finished (bt2:make-semaphore)))
    (bt2:make-thread
     (lambda ()
       (catch 'out
         (let* ((person (lambda (condition hook)
                          (declare (ignore condition hook))
                          ;; a person looking at the debugger
                          (bt2:signal-semaphore stopped)
                          (bt2:wait-on-semaphore resume :timeout 30)
                          (throw 'out nil)))
                (*debugger-hook* person)
                ;; SBCL runs this one first; --disable-debugger quits there
                #+sbcl (sb-ext:*invoke-debugger-hook* person))
           (repl-documentation conn "x")))
       ;; bordeaux-threads 2 reports the error at JOIN-THREAD: not joined
       (bt2:signal-semaphore finished)))
    (ok (bt2:wait-on-semaphore stopped :timeout 5) "the call entered the debugger")
    (ok (equal "y" (describe-in-time conn "y")) "other calls go on while it sits there")
    (bt2:signal-semaphore resume)
    (ok (bt2:wait-on-semaphore finished :timeout 5) "the call unwound")
    (ok (equal "z" (describe-in-time conn "z")) "unwinding gives nothing back twice")
    (ok (equal "w" (describe-in-time conn "w")))))

(deftest nested-turn-survives-a-handled-error
  ;; a handled error is no debugger entry: the outer call keeps its turn
  (let ((conn (make-instance 'counting-connection)))
    (ok (equal "after"
               (with-repl-turn (conn)
                 ;; no method: REPL-NOT-SUPPORTED
                 (handler-case (repl-compile-string conn "x") (error () nil))
                 (repl-describe conn "after"))))
    (ok (equal "v" (describe-in-time conn "v")))))

(deftest swank-eval-ids-are-unique
  ;; each evaluation's values are kept in the image under their own id
  (let ((conn (make-instance 'swank-family-connection :socket nil :stream nil :rpc-package "SWANK")))
    (mapc #'bt2:join-thread
          (loop repeat 8
                collect (bt2:make-thread
                         (lambda () (loop repeat 2000 do (repl-protocol::eval-form conn "1"))))))
    (ok (= (* 8 2000) (repl-protocol::connection-eval-counter conn)))))
