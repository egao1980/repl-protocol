(in-package #:cl-user)

#+sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; #20: a newer version may add exports to the loaded, locked package
  (when (find-package '#:repl-protocol)
    (sb-ext:unlock-package '#:repl-protocol)))

(defpackage #:repl-protocol
  (:use #:cl)
  (:nicknames #:stack-repl)
  (:export
   ;; conditions
   #:repl-error
   #:repl-connection-error
   #:repl-connection-error-cause
   #:repl-timeout
   #:repl-timeout-seconds
   #:repl-timeout-request
   #:repl-remote-error
   #:repl-remote-error-reason
   #:repl-protocol-error
   #:repl-protocol-error-message
   #:repl-spawn-error
   #:repl-spawn-error-log
   #:repl-not-in-debugger
   #:keep-waiting
   #:interrupt
   ;; types
   #:source-location
   #:source-location-file
   #:source-location-position
   #:source-location-line
   #:source-location-snippet
   #:source-location-error
   #:connection-info
   #:connection-info-pid
   #:connection-info-implementation
   #:connection-info-version
   #:connection-info-features
   #:connection-info-package
   #:connection-info-server-version
   #:eval-result
   #:eval-result-values
   #:eval-result-output
   #:eval-result-aborted-p
   #:eval-result-reason
   #:eval-result-id
   #:debugger-state
   #:debugger-state-thread
   #:debugger-state-level
   #:debugger-state-condition
   #:debugger-state-condition-type
   #:debugger-state-restarts
   #:debugger-state-frames
   #:debugger-state-request-id
   #:debugger-state-continuations
   #:debugger-state-output
   #:debugger-state-owns-request-p
   #:restart-info
   #:restart-info-index
   #:restart-info-name
   #:restart-info-description
   #:frame-info
   #:frame-info-index
   #:frame-info-description
   #:frame-info-restartable-p
   #:frame-local
   #:frame-local-name
   #:frame-local-id
   #:frame-local-value
   #:inspector-view
   #:inspector-view-title
   #:inspector-view-id
   #:inspector-view-parts
   #:inspector-part
   #:inspector-part-kind
   #:inspector-part-text
   #:inspector-part-index
   #:compile-result
   #:compile-result-success-p
   #:compile-result-notes
   #:compile-result-duration
   #:compiler-note
   #:compiler-note-severity
   #:compiler-note-message
   #:compiler-note-location
   #:xref-entry
   #:xref-entry-name
   #:xref-entry-location
   #:thread-info
   #:thread-info-index
   #:thread-info-id
   #:thread-info-name
   #:thread-info-status
   #:repl-event
   #:repl-event-kind
   #:repl-event-data
   ;; protocol
   #:repl-backend
   #:repl-connection
   #:connection-backend
   #:connection-process
   #:connection-log-file
   #:repl-connect
   #:repl-spawn
   #:repl-disconnect
   #:repl-connected-p
   #:repl-connection-info
   #:repl-eval
   #:repl-interrupt
   #:repl-compile-string
   #:repl-compile-file
   #:repl-load-system
   #:repl-debugger-state
   #:repl-backtrace
   #:repl-frame-locals
   #:repl-frame-source
   #:repl-eval-in-frame
   #:repl-invoke-restart
   #:repl-return-from-frame
   #:repl-restart-frame
   #:repl-inspect
   #:repl-inspect-result
   #:*kept-results*
   #:repl-inspect-part
   #:repl-inspector-action
   #:repl-inspector-pop
   #:repl-inspector-next
   #:repl-inspect-frame-var
   #:repl-inspect-condition
   #:repl-describe
   #:repl-documentation
   #:repl-arglist
   #:repl-apropos
   #:repl-completions
   #:repl-macroexpand
   #:repl-xref
   #:repl-find-definitions
   #:repl-list-threads
   #:repl-kill-thread
   #:repl-step
   #:repl-event-listener
   #:repl-image-events
   #:repl-open-channel
   #:repl-channel-eval
   #:repl-channel-inspect
   #:repl-close-channel
   #:repl-channel
   #:repl-channel-connection
   #:repl-channel-id
   #:repl-channel-remote-id
   #:repl-channel-thread
   #:repl-channel-package
   #:repl-channel-closed-p
   #:eval-result-entry
   #:compile-result-fasl
   #:compile-result-loaded-p
   #:repl-not-supported
   #:repl-invalid-restart
   #:repl-not-supported-operation
   #:find-program
   #:repl-output
   #:repl-events
   #:repl-indentation
   #:*repl-timeout*
   ;; wire
   #:wire-symbol
   #:make-wire-symbol
   #:wire-symbol-p
   #:wire-symbol-package
   #:wire-symbol-name
   #:wsym
   #:wire-symbol=
   #:read-wire-form
   #:write-wire-form
   #:wire-form-string
   #:encode-message
   #:read-message
   #:write-message
   #:wire-plist-get
   ;; connection
   #:wire-connection
   #:wire-connection-rpc-package
   #:open-wire-connection
   #:wire-send
   #:wire-rex
   #:wire-call
   #:wire-close
   #:wire-latest-debugger
   #:wire-read-string-function
   #:wire-prompt-function
   #:wire-after-open
   ;; swank family
   #:swank-family-connection
   #:rpc-symbol
   #:rpc
   #:in-debugger
   #:call-with-result
   #:parse-location
   ;; spawn
   #:spawn-image
   #:spawn-connection
   #:kill-image
   #:image-command
   #:system-registry-form
   #:project-image-command
   #:cl-repo-project-p
   #:*cl-repo-program*
   #:*default-image-command*
   #:*connect-timeout*
   #:*write-timeout*
   ;; capabilities
   #:*capabilities*
   #:known-capabilities
   #:capability-description
   #:capability-operations
   #:operation-capability
   #:repl-capabilities
   #:repl-capability-p
   #:require-capability
   #:define-unsupported
   ;; trace
   #:repl-trace
   #:repl-untrace
   ;; connection info
   #:connection-info-language
   #:connection-info-context
   ;; session bookkeeping for backends
   #:session-connection
   #:session-lock
   #:session-closed-p
   #:session-note-event
   #:session-note-output
   #:session-enter-debugger
   #:session-leave-debugger
   #:session-require-debugger
   #:notify-listener
   #:session-debuggers
   #:session-note-closed
   #:restart-info-arguments
   #:restart-info-interactive-p
   #:repl-debugger-states
   #:repl-concurrent-p
   #:with-repl-turn
   #:current-lisp-command
   #:repl-capability-gaps
   #:repl-remote-debugger-error
   #:repl-remote-debugger-error-state
   ;; saved images (0.18.0)
   #:repl-save-image
   #:repl-save-error
   #:repl-save-error-message
   #:repl-save-error-image-running-p
   #:repl-save-error-log
   #:server-loader-forms
   #:*image-launcher*
   #:repl-close-listener))

#+sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; #20: backends :USE this package. Locked, a DEFUN, DEFMACRO, FLET or
  ;; DEFSTRUCT of a protocol name in a backend signals
  ;; SB-EXT:PACKAGE-LOCK-VIOLATION instead of replacing the helper for the
  ;; whole image. Methods on the protocol's generic functions stay allowed;
  ;; this package's own files (in-package REPL-PROTOCOL) are not affected.
  (sb-ext:lock-package '#:repl-protocol))
