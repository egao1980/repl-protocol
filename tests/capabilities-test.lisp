(in-package #:repl-protocol/tests)

;;; The core without any wire: capability table, refusing defaults, session
;;; bookkeeping.

(defclass bare-connection (repl-connection) ())

(defclass toy-connection (session-connection) ())

(defmethod repl-capabilities ((conn toy-connection)) '(:eval :output))

(defmethod repl-eval ((conn toy-connection) string &key context package timeout)
  (declare (ignore package timeout))
  (make-instance 'eval-result :values (list string) :output (or context "")))

(deftest capability-table
  (ok (member :eval (known-capabilities)))
  (ok (= (length (known-capabilities)) (length (remove-duplicates (known-capabilities)))))
  (ok (eq (operation-capability 'repl-eval) :eval))
  (ok (eq (operation-capability 'repl-untrace) :trace-function))
  (ok (member 'repl-inspect-part (capability-operations :inspect)))
  (ok (stringp (capability-description :restarts)))
  (ok (every (lambda (capability)
               (every #'fboundp (capability-operations capability)))
             (known-capabilities))
      "every listed operation is a protocol function"))

(deftest defaults-refuse
  (let ((conn (make-instance 'bare-connection)))
    (ok (null (repl-capabilities conn)))
    (ok (null (repl-capability-gaps conn)) "#40: no gaps by default")
    (ok (not (repl-capability-p conn :eval)))
    (ok (signals (repl-eval conn "1") 'repl-not-supported))
    (ok (signals (repl-eval conn "1" :context "x" :timeout 1) 'repl-not-supported))
    (ok (signals (repl-backtrace conn :start 0 :end 1) 'repl-not-supported))
    (ok (signals (repl-inspect-result conn nil 0) 'repl-not-supported))
    (ok (signals (repl-trace conn "f") 'repl-not-supported))
    (ok (signals (require-capability conn :step) 'repl-not-supported))
    (ok (signals (repl-invoke-restart conn 0 :arguments '("1")) 'repl-not-supported)
        "#41: restart arguments need :restart-arguments")
    (ok (eq (handler-case (repl-step conn 0)
              (repl-not-supported (c) (repl-not-supported-operation c)))
            'repl-step))
    (ok (null (repl-indentation conn)))))

(deftest session-bookkeeping
  (let ((conn (make-instance 'toy-connection))
        (seen '()))
    (ok (repl-capability-p conn :eval))
    (ok (equal (eval-result-output (repl-eval conn "x" :context "ctx")) "ctx"))
    (ok (signals (repl-load-system conn "x") 'repl-not-supported))
    (ok (repl-connected-p conn))
    (setf (repl-event-listener conn) (lambda (kind data) (push (list kind data) seen)))
    (session-note-output conn "a")
    (session-note-output conn "b")
    (ok (equal (repl-output conn) "ab"))
    (ok (equal (repl-output conn :clear t) "ab"))
    (ok (equal (repl-output conn) ""))
    (session-note-event conn :trace "t1")
    (ok (equal (mapcar #'repl-event-kind (repl-events conn :clear t)) '(:trace)))
    (ok (null (repl-events conn)))
    (ok (signals (session-require-debugger conn) 'repl-not-in-debugger))
    (let ((state (make-instance 'debugger-state :thread 1 :level 1 :condition "boom")))
      (ok (eq (session-enter-debugger conn state) state))
      (ok (eq (repl-debugger-state conn) state))
      (ok (equal (repl-debugger-states conn) (list state)) "#27")
      (ok (eq (session-require-debugger conn) state))
      (session-leave-debugger conn)
      (ok (null (repl-debugger-state conn))))
    (ok (equal (mapcar #'first (reverse seen)) '(:output :output :trace :debug :debug-return)))
    ;; a failing listener is a warning, not an error
    (setf (repl-event-listener conn) (lambda (kind data) (declare (ignore kind data)) (error "no")))
    (ok (handler-bind ((warning #'muffle-warning))
          (session-note-output conn "c")
          t))))

(deftest session-note-closed-once
  ;; 0.6.0: a backend's reader reports the other side's end once
  (let ((conn (make-instance 'toy-connection)) (seen '()))
    (setf (repl-event-listener conn) (lambda (kind data) (push (list kind data) seen)))
    (ok (session-note-closed conn "gone"))
    (ok (not (session-note-closed conn "again")))
    (ok (not (repl-connected-p conn)))
    (ok (equal seen '((:closed "gone"))))))

(deftest connection-info-context-falls-back-to-package
  (ok (equal (connection-info-context (make-instance 'connection-info :package "CL-USER")) "CL-USER"))
  (ok (equal (connection-info-context (make-instance 'connection-info :context "/tmp" :language :shell))
             "/tmp")))
