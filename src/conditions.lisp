(in-package #:repl-protocol)

(define-condition repl-error (error) ()
  (:documentation "Root of repl-protocol errors."))

(define-condition repl-connection-error (repl-error)
  ((cause :initarg :cause :initform nil :reader repl-connection-error-cause)
   (message :initarg :message :initform "connection failed" :reader repl-connection-error-message))
  (:report (lambda (c s)
             (format s "REPL connection error: ~A~@[ (~A)~]"
                     (repl-connection-error-message c) (repl-connection-error-cause c)))))

(define-condition repl-timeout (repl-error)
  ((seconds :initarg :seconds :reader repl-timeout-seconds)
   (request :initarg :request :initform nil :reader repl-timeout-request))
  (:report (lambda (c s)
             (format s "No reply from the session within ~A s~@[ for ~A~]"
                     (repl-timeout-seconds c) (repl-timeout-request c)))))

(define-condition repl-remote-error (repl-error)
  ((reason :initarg :reason :initform nil :reader repl-remote-error-reason))
  (:report (lambda (c s)
             (format s "The session aborted the request~@[: ~A~]" (repl-remote-error-reason c)))))

(define-condition repl-remote-debugger-error (repl-remote-error)
  ((state :initarg :state :initform nil :reader repl-remote-debugger-error-state
          :documentation "The DEBUGGER-STATE of the level the request opened (already aborted)."))
  (:report (lambda (c s)
             (format s "The request failed in the image~@[: ~A~]" (repl-remote-error-reason c))))
  (:documentation "A request that only reads the image (a look-up: describe, arglist,
find-definitions, xref, ...) entered the image's debugger. The backend aborted
that level, so the debugger depth is as before the call (#48). REASON is the
image's condition text, STATE the level it opened."))

(define-condition repl-protocol-error (repl-error)
  ((message :initarg :message :reader repl-protocol-error-message))
  (:report (lambda (c s)
             (format s "REPL wire protocol error: ~A" (repl-protocol-error-message c)))))

(define-condition repl-spawn-error (repl-connection-error)
  ((log :initarg :log :initform nil :reader repl-spawn-error-log
        :documentation "Tail of the child process's output."))
  (:report (lambda (c s)
             (format s "Could not start the session: ~A~@[~%--- its output ---~%~A~]"
                     (repl-connection-error-message c) (repl-spawn-error-log c)))))

(define-condition repl-save-error (repl-error)
  ((message :initarg :message :initform nil :reader repl-save-error-message)
   (image-running-p :initarg :image-running-p :initform nil :reader repl-save-error-image-running-p
                    :documentation "True when the image runs on and the connection is usable; NIL
when both are gone.")
   (log :initarg :log :initform nil :reader repl-save-error-log
        :documentation "Tail of the image's output, when it is gone."))
  (:report (lambda (c s)
             (format s "The image was not saved, and ~:[is gone~;runs on~]: ~A~@[~%--- its output ---~%~A~]"
                     (repl-save-error-image-running-p c) (repl-save-error-message c) (repl-save-error-log c)))))

(define-condition repl-not-in-debugger (repl-error) ()
  (:report "The image is not in the debugger"))

(define-condition repl-invalid-restart (repl-error)
  ((index :initarg :index :reader repl-invalid-restart-index)
   (count :initarg :count :reader repl-invalid-restart-count))
  (:report (lambda (c s)
             (format s "No restart ~A: the debugger has ~D restart~:P (0..~D)"
                     (repl-invalid-restart-index c) (repl-invalid-restart-count c)
                     (1- (repl-invalid-restart-count c))))))

(define-condition repl-not-supported (repl-error)
  ((operation :initarg :operation :reader repl-not-supported-operation))
  (:report (lambda (c s)
             (format s "This backend does not support ~(~A~)" (repl-not-supported-operation c)))))
