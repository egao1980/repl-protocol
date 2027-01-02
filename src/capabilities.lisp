(in-package #:repl-protocol)

;;; Capabilities: what one connection's runtime can do. A backend for Lisp,
;;; Python, JavaScript or a shell reports its own set; callers ask first and
;;; hide what is missing. An operation without its capability signals
;;; REPL-NOT-SUPPORTED.

(defparameter *capabilities*
  '(;; eval
    (:eval "Evaluate code, get printed values" repl-eval)
    (:output "Output is captured per evaluation and for background writers" repl-output)
    (:interrupt "Stop a running evaluation" repl-interrupt)
    (:eval-context "Per-call :CONTEXT (package, module, execution context, directory)")
    (:namespaces "Contexts keep definitions apart")
    ;; load
    (:load-unit "Load a unit by name or path (system, module, script)" repl-load-system)
    (:reload-unit "Loading a unit again picks up its changes")
    ;; redefine
    (:compile-string "Define code from a string as if at a file position" repl-compile-string)
    (:compile-file "Compile or load a file" repl-compile-file)
    (:compiler-notes "Compile results carry located notes")
    (:redefine-function "A redefined function is seen by existing callers")
    (:redefine-class-in-place "A redefined class updates existing instances")
    (:patch-live-frame "A frame can be re-entered with redefined code")
    ;; debug
    (:break-on-error "An error stops as a DEBUGGER-STATE with live frames"
                     repl-invoke-restart)
    (:backtrace "Frames of the stopped thread" repl-backtrace)
    (:frame-locals "Local variables of a frame" repl-frame-locals)
    (:frame-source "Source location of a frame" repl-frame-source)
    (:eval-in-frame "Evaluate in a frame's scope" repl-eval-in-frame)
    (:step "Step into, over and out" repl-step)
    ;; resume
    (:restarts "Restarts defined by the running code, which can supply values")
    (:restart-arguments "Restarts take argument values from the caller (REPL-INVOKE-RESTART :ARGUMENTS)")
    (:restart-frame "Run a frame again" repl-restart-frame)
    (:return-from-frame "Return a value from a frame" repl-return-from-frame)
    ;; inspect
    (:inspect "Walk a value's parts"
              repl-inspect repl-inspect-result repl-inspect-part repl-inspector-pop repl-inspector-next)
    (:inspect-actions "Inspector views offer actions" repl-inspector-action)
    (:inspect-frame-var "Inspect a frame's local" repl-inspect-frame-var)
    (:inspect-condition "Inspect the error that stopped the thread" repl-inspect-condition)
    ;; look-up
    (:describe "What a name is" repl-describe)
    (:documentation "Documentation of a name" repl-documentation)
    (:arglist "Parameters of a callable" repl-arglist)
    (:completions "Names starting with a prefix" repl-completions)
    (:apropos "Names matching a pattern" repl-apropos)
    (:find-definitions "Where a name is defined" repl-find-definitions)
    (:xref "Who calls, references, binds or sets a name" repl-xref)
    (:macroexpand "Show code after expansion, without running it" repl-macroexpand)
    ;; trace
    (:trace-function "Trace calls of named functions" repl-trace repl-untrace)
    (:trace-all "Trace everything that runs")
    (:trace-values "Trace entries carry arguments and return values")
    ;; runtime
    (:threads "List threads, jobs or workers" repl-list-threads)
    (:kill-thread "Stop one of them" repl-kill-thread)
    (:channels "Several REPLs on one connection" repl-open-channel)
    (:image-events "Code in the image sends the client events" repl-image-events)
    (:save-image "Write the image to a file that starts again" repl-save-image)
    (:close-listener "The runtime can stop taking connections" repl-close-listener))
  "Known capabilities: (KEYWORD DESCRIPTION . OPERATIONS). OPERATIONS are the
protocol functions that need the capability; a capability without operations
describes behaviour.")

(defun known-capabilities ()
  "Every capability keyword, in table order."
  (mapcar #'first *capabilities*))

(defun capability-description (capability)
  "One-line description of CAPABILITY from *CAPABILITIES*, or NIL."
  (second (assoc capability *capabilities*)))

(defun capability-operations (capability)
  "Protocol functions that need CAPABILITY."
  (cddr (assoc capability *capabilities*)))

(defun operation-capability (operation)
  "The capability protocol function OPERATION (a symbol) needs, or NIL."
  (first (find-if (lambda (entry) (member operation (cddr entry))) *capabilities*)))

(defgeneric repl-capabilities (connection)
  (:documentation "Capability keywords of CONNECTION's runtime (see *CAPABILITIES*).
Reported per connection: two sessions of one backend can differ (bash against
plain sh).")
  (:method ((connection repl-connection)) '()))

(defgeneric repl-capability-gaps (connection)
  (:documentation "Capabilities CONNECTION's kind of runtime has elsewhere that this one
lacks: an alist (CAPABILITY . REASON). None of them is in REPL-CAPABILITIES;
REASON says why, for a caller that hides the operation or a test that skips
it (#40).")
  (:method ((connection repl-connection)) '()))

(defun repl-capability-p (connection capability)
  "True when CONNECTION reports CAPABILITY in REPL-CAPABILITIES."
  (and (member capability (repl-capabilities connection)) t))

(defun require-capability (connection capability &optional (operation capability))
  "Signal REPL-NOT-SUPPORTED for OPERATION unless CONNECTION has CAPABILITY."
  (unless (repl-capability-p connection capability)
    (error 'repl-not-supported :operation operation)))

;;; Every operation has a default that refuses, so a backend defines only
;;; what its runtime can do.

(defmacro define-unsupported (name required &optional (tail :keys))
  "Default method of NAME on REPL-CONNECTION, with REQUIRED more required
parameters. TAIL says what follows them in the generic function: :KEYS (any
keys), :NONE, or the number of optional parameters."
  (let ((req (loop repeat required collect (gensym "ARG")))
        (opt (when (integerp tail) (loop repeat tail collect (gensym "OPT")))))
    `(defmethod ,name ((connection repl-connection) ,@req
                       ,@(when opt `(&optional ,@opt))
                       ,@(when (eq tail :keys) '(&key &allow-other-keys)))
       (declare (ignore ,@req ,@opt))
       (error 'repl-not-supported :operation ',name))))

(define-unsupported repl-eval 1)
(define-unsupported repl-interrupt 0)
(define-unsupported repl-compile-string 1)
(define-unsupported repl-compile-file 1)
(define-unsupported repl-load-system 1 :none)
(define-unsupported repl-backtrace 0)
(define-unsupported repl-frame-locals 1 :none)
(define-unsupported repl-frame-source 1 :none)
(define-unsupported repl-eval-in-frame 2)
(define-unsupported repl-invoke-restart 1)
(define-unsupported repl-step 1)
(define-unsupported repl-return-from-frame 2 :none)
(define-unsupported repl-restart-frame 1 :none)
(define-unsupported repl-inspect-result 1 1)
(define-unsupported repl-inspect 1)
(define-unsupported repl-inspect-part 1 :none)
(define-unsupported repl-inspector-action 1 :none)
(define-unsupported repl-inspector-pop 0 :none)
(define-unsupported repl-inspector-next 0 :none)
(define-unsupported repl-inspect-frame-var 2 :none)
(define-unsupported repl-inspect-condition 0 :none)
(define-unsupported repl-describe 1)
(define-unsupported repl-documentation 1)
(define-unsupported repl-arglist 1)
(define-unsupported repl-apropos 1)
(define-unsupported repl-completions 1)
(define-unsupported repl-macroexpand 1)
(define-unsupported repl-xref 2)
(define-unsupported repl-find-definitions 1)
(define-unsupported repl-list-threads 0 :none)
(define-unsupported repl-kill-thread 1 :none)
(define-unsupported repl-open-channel 0)
(define-unsupported repl-trace 1)
(define-unsupported repl-untrace 1)

(define-unsupported repl-image-events 0 :none)

(define-unsupported repl-save-image 1)

(define-unsupported repl-close-listener 0)

(defmethod repl-indentation ((connection repl-connection)) '())
