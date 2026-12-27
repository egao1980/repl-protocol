(in-package #:repl-protocol)

;;; #60: one connection, calls from several threads (lisp-mcp serves each
;;; request on its own thread).
;;;
;;; Rule: a call takes the connection's turn (a recursive lock, so a call may
;;; make others) and keeps it until it returns. On a serial connection
;;; (REPL-CONCURRENT-P false) every protocol call takes it; on a concurrent one
;;; only the debugger calls, which act on the innermost stop and resume its
;;; request, and the inspector calls, which share one inspector (#63;
;;; WITH-REPL-TURN holds the turn for a sequence). An evaluation that enters
;;; the debugger returns its DEBUGGER-STATE and so gives the turn back: the
;;; next debugger call never waits for it. A restart that resumes a long
;;; computation keeps the turn until that request returns, stops again or times
;;; out. A thread that enters the host's debugger gives the turn up (#63).
;;; REPL-INTERRUPT, REPL-LIST-THREADS and the bookkeeping readers (output,
;;; events, debugger states) never take it. A call that waits longer than its
;;; :TIMEOUT (default *REPL-TIMEOUT*) for the turn signals REPL-TIMEOUT with a
;;; KEEP-WAITING restart.

(defun take-turn (turn timeout)
  "Make this thread TURN's owner (again, if it is). → true, or NIL when
another thread kept it for TIMEOUT seconds (NIL: no limit). bordeaux-threads
has no timed wait on a recursive lock on SBCL."
  (let ((me (bt2:current-thread))
        (deadline (and timeout (+ (get-internal-real-time)
                                  (round (* timeout internal-time-units-per-second))))))
    (bt2:with-lock-held ((turn-lock turn))
      (loop
        (when (or (null (turn-owner turn)) (eq (turn-owner turn) me))
          (setf (turn-owner turn) me)
          (incf (turn-depth turn))
          (return t))
        (let ((left (and deadline (/ (- deadline (get-internal-real-time)) internal-time-units-per-second))))
          (when (and left (<= left 0))
            (return nil))
          (bt2:condition-wait (turn-cv turn) (turn-lock turn) :timeout (if left (max left 0.01) 1)))))))

(defun give-turn (turn)
  "Undo one TAKE-TURN of this thread. A turn this thread gave up (FORFEIT-TURN)
is not given back again."
  (bt2:with-lock-held ((turn-lock turn))
    (when (and (eq (turn-owner turn) (bt2:current-thread))
               (zerop (decf (turn-depth turn))))
      (setf (turn-owner turn) nil)
      (bt2:condition-broadcast (turn-cv turn)))))

(defun forfeit-turn (turn)
  "#63: this thread gives up TURN, however deep it holds it."
  (bt2:with-lock-held ((turn-lock turn))
    (when (eq (turn-owner turn) (bt2:current-thread))
      (setf (turn-owner turn) nil
            (turn-depth turn) 0)
      (bt2:condition-broadcast (turn-cv turn)))))

(defun turn-debugger-hook (turn outer)
  "A *DEBUGGER-HOOK* for a call that holds TURN (#63): an unhandled error stops
the thread in the debugger before anything unwinds, so give the turn up first,
then go on as OUTER (the hook outside the call) would."
  (lambda (condition hook)
    (declare (ignore hook))
    (forfeit-turn turn)
    (when outer
      (funcall outer condition outer))))

(defun call-with-turn (conn timeout function)
  "FUNCTION's values, called while this thread has CONN's turn. The turn is
given back when FUNCTION returns or unwinds, and as soon as the thread enters
the debugger (#63): after that the call runs on without it."
  (let ((turn (connection-turn conn)))
    (loop
      (when (take-turn turn timeout)
        (return (unwind-protect
                     (let ((*debugger-hook* (turn-debugger-hook turn *debugger-hook*))
                           ;; SBCL runs this one first (Swank installs its debugger here)
                           #+sbcl (sb-ext:*invoke-debugger-hook* (turn-debugger-hook turn sb-ext:*invoke-debugger-hook*)))
                       (funcall function))
                  (give-turn turn))))
      (restart-case (error 'repl-timeout :seconds timeout
                                         :request "the connection's turn (another call has it)")
        (keep-waiting ()
          :report "Keep waiting for the connection"
          nil)))))

(defmacro with-turn ((conn &key (timeout '*repl-timeout*) (when t)) &body body)
  "Run BODY with CONN's turn when WHEN is true (see the rule above)."
  (let ((fn (gensym "BODY")))
    `(flet ((,fn () ,@body))
       (if ,when
           (call-with-turn ,conn ,timeout #',fn)
           (,fn)))))

(defmacro with-repl-turn ((connection &key (timeout '*repl-timeout*)) &body body)
  "Run BODY holding CONNECTION's turn, on every connection: calls on it from
other threads wait (up to their :TIMEOUT) until BODY returns; this thread's own
calls in BODY go ahead. For a sequence that must not interleave with other
threads' calls, e.g. REPL-INSPECT then REPL-INSPECT-PART on the connection's
one inspector (#63). Waiting longer than TIMEOUT for the turn signals
REPL-TIMEOUT with KEEP-WAITING."
  `(call-with-turn ,connection ,timeout (lambda () ,@body)))

(defmacro define-turn (name lambda-list &key always (timeout '*repl-timeout*))
  "An :AROUND method of generic NAME on REPL-CONNECTION that takes the turn:
always when ALWAYS (a form, may use the parameters), else on a serial
connection. LAMBDA-LIST follows the connection parameter."
  `(defmethod ,name :around ((connection repl-connection) ,@lambda-list)
     (declare (ignorable ,@(remove-if (lambda (p) (member p lambda-list-keywords))
                                      (mapcar (lambda (p) (if (consp p) (first p) p)) lambda-list))))
     (with-turn (connection :timeout ,timeout
                            :when (or ,always (not (repl-concurrent-p connection))))
       (call-next-method))))

;;; Calls a serial connection gives one at a time

(define-turn repl-eval (string &rest keys &key timeout thread &allow-other-keys)
  ;; with a debugger's thread the code runs inside that stop and may resume it
  :always (and thread (not (eq thread t)))
  :timeout (or timeout *repl-timeout*))
(define-turn repl-connection-info ())
(define-turn repl-compile-string (string &rest keys &key &allow-other-keys))
(define-turn repl-compile-file (pathname &rest keys &key &allow-other-keys))
(define-turn repl-load-system (name))
(define-turn repl-describe (name &rest keys &key &allow-other-keys))
(define-turn repl-documentation (name &rest keys &key &allow-other-keys))
(define-turn repl-arglist (name &rest keys &key &allow-other-keys))
(define-turn repl-apropos (pattern &rest keys &key &allow-other-keys))
(define-turn repl-completions (prefix &rest keys &key &allow-other-keys))
(define-turn repl-macroexpand (string &rest keys &key &allow-other-keys))
(define-turn repl-xref (type name &rest keys &key &allow-other-keys))
(define-turn repl-find-definitions (name &rest keys &key &allow-other-keys))
(define-turn repl-kill-thread (index))

(define-turn repl-save-image (pathname &key &allow-other-keys) :always t)
(define-turn repl-trace (spec &rest keys &key &allow-other-keys))
(define-turn repl-untrace (spec &rest keys &key &allow-other-keys))
(define-turn repl-open-channel (&rest keys &key &allow-other-keys))

;;; Debugger calls: one at a time on every connection

(define-turn repl-backtrace (&rest keys &key &allow-other-keys) :always t)
(define-turn repl-frame-locals (frame) :always t)
(define-turn repl-frame-source (frame) :always t)
(define-turn repl-eval-in-frame (frame string &rest keys &key &allow-other-keys) :always t)
(defmethod repl-invoke-restart :around ((connection repl-connection) restart
                                        &key level (arguments nil arguments-p) package
                                        &allow-other-keys)
  ;; one :AROUND per class and qualifier: the capability check lives here too
  (declare (ignore restart level arguments package))
  (when arguments-p
    (require-capability connection :restart-arguments 'repl-invoke-restart))
  (with-turn (connection)
    (call-next-method)))
(define-turn repl-step (frame &rest keys &key &allow-other-keys) :always t)
(define-turn repl-return-from-frame (frame string) :always t)
(define-turn repl-restart-frame (frame) :always t)
(define-turn repl-inspect-frame-var (frame var) :always t)
(define-turn repl-inspect-condition () :always t)

;;; Inspector calls (#63): one at a time on every connection, since the
;;; inspector is one per connection. A sequence holds the turn with
;;; WITH-REPL-TURN.

(define-turn repl-inspect-result (result &optional index) :always t)
(define-turn repl-inspect (string &rest keys &key &allow-other-keys) :always t)
(define-turn repl-inspect-part (index) :always t)
(define-turn repl-inspector-action (index) :always t)
(define-turn repl-inspector-pop () :always t)
(define-turn repl-inspector-next () :always t)
