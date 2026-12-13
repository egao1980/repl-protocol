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

(deftest swank-eval-ids-are-unique
  ;; each evaluation's values are kept in the image under their own id
  (let ((conn (make-instance 'swank-family-connection :socket nil :stream nil :rpc-package "SWANK")))
    (mapc #'bt2:join-thread
          (loop repeat 8
                collect (bt2:make-thread
                         (lambda () (loop repeat 2000 do (repl-protocol::eval-form conn "1"))))))
    (ok (= (* 8 2000) (repl-protocol::connection-eval-counter conn)))))
