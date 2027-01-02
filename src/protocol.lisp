(in-package #:repl-protocol)

(defvar *repl-timeout* 60
  "Default seconds to wait for a reply from the image.")

(defvar *connect-timeout* 30
  "Default seconds for the TCP connect to a Swank/Slynk server, or NIL (no
bound). A connect that runs past it signals REPL-CONNECTION-ERROR whose cause
is an IO-SOCKET:IO-CONNECT-TIMEOUT.")

(defvar *write-timeout* 60
  "Default idle write window in seconds, or NIL (no bound): a send that makes
no progress for this long (an image that stopped reading) drops the connection
and signals REPL-CONNECTION-ERROR whose cause is an IO-SOCKET:IO-WRITE-TIMEOUT.
Every octet sent restarts the window, so a large form to a reading image never
trips it.")

(defclass repl-backend () ()
  (:documentation "A wire dialect (Swank, Slynk, …). Backends subclass."))

(defstruct (turn (:constructor make-turn ()))
  "Whose turn it is on a connection (#60): a recursive lock whose waits can time out."
  (lock (bt2:make-lock :name "repl turn"))
  (cv (bt2:make-condition-variable))
  (owner nil)
  (depth 0 :type fixnum))

(defclass repl-connection ()
  ((backend :initarg :backend :reader connection-backend)
   (process :initarg :process :initform nil :accessor connection-process
            :documentation "PROCESS-PROTOCOL handle when the image was spawned.")
   (log-file :initform nil :accessor connection-log-file
             :documentation "File with the standard output and error of a spawned image, or NIL.
REPL-DISCONNECT with :KILL deletes it, unless the image ended by itself.")
   (turn :initform (make-turn) :reader connection-turn
         :documentation "Held by the call whose turn it is (#60): every call on a
serial connection, debugger calls on any connection. See WITH-TURN."))
  (:documentation "A live session with one Lisp image."))

;;; Lifecycle

(defgeneric repl-connect (backend &key host port)
  (:documentation "Attach to a running server. → REPL-CONNECTION."))

(defgeneric repl-spawn (backend &key command directory env timeout)
  (:documentation "Start a fresh image that serves BACKEND's wire, attach to it."))

(defgeneric repl-disconnect (connection &key kill)
  (:documentation "Close CONNECTION; with KILL also stop a spawned image."))

(defgeneric repl-save-image (connection pathname &key timeout)
  (:documentation "Write CONNECTION's image to file PATHNAME and end its process; the connection
is closed. → the command (a list of strings) that starts an image from the file:
REPL-SPAWN takes it as :COMMAND.

The started image has the definitions, variables and packages. Threads, open
files, sockets and foreign memory are gone; foreign libraries are opened again.
A file already at PATHNAME is replaced once the new one is complete. A request
that runs meanwhile is lost.

Signals REPL-SAVE-ERROR, which says whether the image still runs: it does when it
is in the debugger or the file cannot be written. An image that has not saved and
ended within TIMEOUT seconds is stopped."))

(defgeneric repl-close-listener (connection &key timeout)
  (:documentation "Have CONNECTION's image take no further connection. CONNECTION and the
others that are open go on. → T once a connect is refused, NIL when nothing listened.
A server of the Swank family asks nobody who they are, and its port is open to every process
of the machine: close it when the image may do what its neighbours may not. A connection
that is lost after that cannot be made again. TIMEOUT (seconds) over: REPL-CONNECTION-ERROR."))

(defgeneric repl-connected-p (connection) (:documentation "True while CONNECTION's wire is open."))

(defgeneric repl-concurrent-p (connection)
  (:documentation "True when calls on CONNECTION from several threads may run side
by side: its wire matches each reply to its request and keeps output per
request (the Swank family). NIL, the default: repl-protocol gives the calls
one at a time. Debugger calls take turns on every connection (#60).")
  (:method ((connection t)) nil))

(defgeneric repl-connection-info (connection)
  (:documentation "→ CONNECTION-INFO."))

;;; Evaluation

(defgeneric repl-eval (connection string &key package timeout)
  (:documentation "Read and evaluate STRING in the image. → EVAL-RESULT, or a
DEBUGGER-STATE when evaluation entered the debugger.

More keys a backend may take: :CONTEXT (see the capabilities) and :THREAD,
the image thread that runs the request (a thread id such as
DEBUGGER-STATE-THREAD, or :REPL-THREAD). Default (NIL or T): a new request
thread. With the id of a thread in the debugger the request runs inside that
debugger, with the stopped thread's dynamic bindings; the Swank family
honors it, a backend without threads ignores it."))

(defgeneric repl-interrupt (connection &key thread)
  (:documentation "Interrupt THREAD of the session (default: the one running the last request).
:REQUEST in place of THREAD names one request: its id (REPL-TIMEOUT-REQUEST), or
the thread of this Lisp that waits for its reply. Then nothing else is
interrupted, and the answer is NIL when that request is not running. Backends
whose session runs one request at a time ignore :REQUEST.")
  (:method :around ((connection repl-connection) &key thread request)
    (declare (ignore thread request)) ; every backend takes :REQUEST
    (call-next-method)))

(defgeneric repl-compile-string (connection string &key package filename position)
  (:documentation "Compile STRING as if it were at POSITION of FILENAME. → COMPILE-RESULT.
A Lisp image also takes :READTABLE, the text of a form that gives the readtable
STRING is written for, e.g. \"(named-readtables:find-readtable :x)\". It is
evaluated in the image, in PACKAGE. Other runtimes ignore it."))

(defgeneric repl-compile-file (connection pathname &key load)
  (:documentation "→ COMPILE-RESULT."))

(defgeneric repl-load-system (connection name)
  (:documentation "ASDF-load system NAME in the image. → EVAL-RESULT or DEBUGGER-STATE."))

;;; Debugger

(defgeneric repl-debugger-state (connection)
  (:documentation "Innermost active DEBUGGER-STATE, or NIL."))

(defgeneric repl-debugger-states (connection)
  (:documentation "Every pending DEBUGGER-STATE, innermost first: a fresh list.")
  (:method ((connection repl-connection))
    (let ((state (repl-debugger-state connection)))
      (and state (list state)))))

(defgeneric repl-backtrace (connection &key start end) (:documentation "Frames START (default 0) below END of the debugger's thread. → list of FRAME-INFO."))
(defgeneric repl-frame-locals (connection frame) (:documentation "Local variables of frame index FRAME. → list of FRAME-LOCAL."))
(defgeneric repl-frame-source (connection frame) (:documentation "Source of frame index FRAME. → SOURCE-LOCATION."))
(defgeneric repl-eval-in-frame (connection frame string &key package)
  (:documentation "Evaluate STRING in the lexical scope of frame index FRAME. → its printed
value, or a DEBUGGER-STATE. Code that leaves the level by resuming the
thread (restarting or returning from a frame) gives what the interrupted
request returns next, as REPL-RESTART-FRAME does."))

(defgeneric repl-invoke-restart (connection restart &key level)
  (:documentation "Invoke restart index RESTART of debugger LEVEL (default innermost).
→ the result of the interrupted request: EVAL-RESULT or another DEBUGGER-STATE.

More keys: :ARGUMENTS, a list of form strings evaluated in the debugger's
thread with *PACKAGE* from :PACKAGE; their values are passed to the restart,
which is invoked without its interactive reader (no prompt). An argument form
that fails opens a deeper debugger level, returned as the result. Needs the
:RESTART-ARGUMENTS capability (else REPL-NOT-SUPPORTED) and the innermost
level. RESTART-INFO-ARGUMENTS says whether a restart takes any."))

(defgeneric repl-step (connection frame &key mode)
  (:documentation "Resume the debugger's thread stepping from FRAME. MODE is :INTO
(default), :NEXT or :OUT. Returns like REPL-INVOKE-RESTART: the next stepper
stop as a DEBUGGER-STATE, or the request's result."))

(defgeneric repl-return-from-frame (connection frame string)
  (:documentation "Return the value of STRING, evaluated in the image, from frame index FRAME.
→ like REPL-INVOKE-RESTART: what the interrupted request returns next."))
(defgeneric repl-restart-frame (connection frame)
  (:documentation "Re-enter frame index FRAME with its original arguments.
→ like REPL-INVOKE-RESTART: what the interrupted request returns next."))

;;; Inspector

(defgeneric repl-inspect-result (connection result &optional index)
  (:documentation "Inspect value INDEX of an earlier EVAL-RESULT. → INSPECTOR-VIEW."))

(defgeneric repl-inspect (connection string &key package)
  (:documentation "Evaluate STRING and inspect the value. → INSPECTOR-VIEW."))

(defgeneric repl-inspect-part (connection index) (:documentation "Inspect part INDEX of the current inspector view. → INSPECTOR-VIEW."))
(defgeneric repl-inspector-action (connection index) (:documentation "Run action INDEX of the current inspector view. → INSPECTOR-VIEW."))
(defgeneric repl-inspector-pop (connection) (:documentation "Go back to the previous inspected object. → INSPECTOR-VIEW or NIL."))
(defgeneric repl-inspector-next (connection) (:documentation "Go forward again after REPL-INSPECTOR-POP. → INSPECTOR-VIEW or NIL."))
(defgeneric repl-inspect-frame-var (connection frame var) (:documentation "Inspect local VAR (index) of frame index FRAME. → INSPECTOR-VIEW."))
(defgeneric repl-inspect-condition (connection) (:documentation "Inspect the condition that entered the debugger. → INSPECTOR-VIEW."))

;;; Introspection

(defgeneric repl-describe (connection name &key package) (:documentation "DESCRIBE output for symbol NAME, read in PACKAGE. → string."))
(defgeneric repl-documentation (connection name &key package) (:documentation "Documentation strings of symbol NAME, read in PACKAGE. → string."))
(defgeneric repl-arglist (connection name &key package) (:documentation "Lambda list of operator NAME, read in PACKAGE. → string or NIL."))
(defgeneric repl-apropos (connection pattern &key package external-only) (:documentation "Symbols matching PATTERN, in PACKAGE or all packages; EXTERNAL-ONLY limits them to exported ones."))
(defgeneric repl-completions (connection prefix &key package) (:documentation "Completions of symbol-name PREFIX in PACKAGE, as the backend reports them."))
(defgeneric repl-macroexpand (connection string &key package all) (:documentation "Macroexpand the form in STRING once, or fully with ALL. → string."))

(defgeneric repl-xref (connection type name &key package)
  (:documentation "TYPE is one of :CALLS :REFERENCES :BINDS :SETS :MACROEXPANDS
:SPECIALIZES (who-calls NAME, …). → list of XREF-ENTRY."))

(defgeneric repl-find-definitions (connection name &key package)
  (:documentation "→ list of XREF-ENTRY (definition specifier + location).
This and the other look-ups above (describe, arglist, xref, ...) signal
REPL-REMOTE-DEBUGGER-ERROR when the request fails in the image; the level it
opened there is aborted, so the debugger depth stays as it was (#48)."))

;;; Threads

(defgeneric repl-list-threads (connection) (:documentation "Threads of the image. → list of THREAD-INFO."))
(defgeneric repl-kill-thread (connection index) (:documentation "Kill the thread at INDEX of the last REPL-LIST-THREADS."))

;;; Context
;;;
;;; Operations that take :PACKAGE also take :CONTEXT in every backend: the
;;; place names resolve in for one call. A package in Lisp, a module in
;;; Python, an execution context in JavaScript, a directory in a shell.
;;; :PACKAGE is the Lisp name of the same argument and wins when both are given.

;;; Trace

(defgeneric repl-trace (connection spec &key)
  (:documentation "Trace SPEC: a function name (string), or :ALL where the
runtime can trace everything. → list of traced names (strings), or a
DEBUGGER-STATE. Entries arrive as :TRACE events (a string each) when the
runtime keeps them apart from output, else in the output."))

(defgeneric repl-untrace (connection spec &key)
  (:documentation "Stop tracing SPEC; :ALL stops every trace."))

;;; Streams / events

(defgeneric repl-output (connection &key clear)
  (:documentation "Output written by the image outside eval results (e.g. other threads)."))

(defgeneric repl-events (connection &key clear)
  (:documentation "Unhandled wire events, oldest first, as REPL-EVENTs."))

(defgeneric repl-event-listener (connection)
  (:documentation "Function called with (KIND DATA) from the connection's reader thread
for :OUTPUT (a string), :DEBUG (a DEBUGGER-STATE), :DEBUG-RETURN (thread level),
:TRACE (a string), :INDENTATION (alist), :CHANNEL (a REPL-CHANNEL and its
message) and :CLOSED (a reason string), or NIL. 0.6.0: :CLOSED comes once,
when the other side ended the connection (the runtime exited, its socket
closed); REPL-DISCONNECT sends none."))

(defgeneric (setf repl-event-listener) (function connection))

(defgeneric repl-image-events (connection)
  (:documentation "Let code in the image send events to CONNECTION. → the name of
the image's function for it, a string to put into code: called with KIND (a
string or symbol) and DATA (a string, an integer, a keyword, T, NIL or a list of
those) in any thread, it gives every connection that asked the event :IMAGE with
the data (KIND DATA), KIND a string, and returns how many there are. It ends
with the connection. Safe to call again."))

;;; Channels (several REPLs on one connection)

(defgeneric repl-open-channel (connection &key package)
  (:documentation "A new REPL-CHANNEL with its own thread in the image. Signals
REPL-NOT-SUPPORTED when the backend has no channels."))

(defgeneric repl-channel-eval (channel string &key timeout)
  (:documentation "Read and evaluate STRING in CHANNEL. → EVAL-RESULT (with an ENTRY
for #v references) or DEBUGGER-STATE."))

(defgeneric repl-channel-inspect (channel entry &optional index)
  (:documentation "Inspect value INDEX (default 0) of history ENTRY. → INSPECTOR-VIEW."))

(defgeneric repl-close-channel (channel) (:documentation "Close CHANNEL and stop its thread in the image."))

(defgeneric repl-indentation (connection)
  (:documentation "Indentation hints sent by the image: alist of name → spec."))
