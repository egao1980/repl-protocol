(in-package #:repl-protocol)

;;; Plain CLOS values returned by the protocol. Everything printed by the
;;; image arrives as strings; nothing from the image is interned locally.

(defclass source-location ()
  ((file :initarg :file :initform nil :reader source-location-file)
   (position :initarg :position :initform nil :reader source-location-position
             :documentation "0-based character offset in FILE, when known. As the image sent it
(SBCL and CCL send octets) unless this host could read FILE.")
   (line :initarg :line :initform nil :reader source-location-line
         :documentation "1-based line: sent by the image, or found in FILE from POSITION and SNIPPET
when this host can read it (Swank and Slynk send only a position).")
   (snippet :initarg :snippet :initform nil :reader source-location-snippet)
   (error :initarg :error :initform nil :reader source-location-error
          :documentation "Why the location is unknown, as reported by the image."))
  (:documentation "Where a definition or note lives: FILE, POSITION, LINE and a SNIPPET, or ERROR when unknown."))

(defmethod print-object ((l source-location) stream)
  (print-unreadable-object (l stream :type t)
    (if (source-location-error l)
        (format stream "error: ~A" (source-location-error l))
        (format stream "~A~@[@~D~]" (source-location-file l) (source-location-position l)))))

(defclass connection-info ()
  ((pid :initarg :pid :initform nil :reader connection-info-pid)
   (language :initarg :language :initform nil :reader connection-info-language
             :documentation "Keyword: :COMMON-LISP :PYTHON :JAVASCRIPT :SHELL …")
   (implementation :initarg :implementation :initform nil :reader connection-info-implementation)
   (version :initarg :version :initform nil :reader connection-info-version)
   (features :initarg :features :initform '() :reader connection-info-features
             :documentation "Feature names as strings.")
   (package :initarg :package :initform nil :reader connection-info-package)
   (context :initarg :context :initform nil
            :documentation "Current eval context when it is not a package.")
   (server-version :initarg :server-version :initform nil :reader connection-info-server-version))
  (:documentation "What the attached image reports about itself: PID, language, implementation, version, features, current package."))

(defun connection-info-context (info)
  "Current eval context: the package for Lisp, else what the backend reported."
  (or (slot-value info 'context) (connection-info-package info)))

(defmethod print-object ((i connection-info) stream)
  (print-unreadable-object (i stream :type t)
    (format stream "~A ~A pid ~A" (connection-info-implementation i)
            (connection-info-version i) (connection-info-pid i))))

(defclass eval-result ()
  ((values :initarg :values :initform '() :reader eval-result-values
           :documentation "Printed representations of the returned values.")
   (output :initarg :output :initform "" :reader eval-result-output)
   (id :initarg :id :initform nil :reader eval-result-id
       :documentation "Server-side handle of the values, for REPL-INSPECT-RESULT.")
   (entry :initarg :entry :initform nil :reader eval-result-entry
          :documentation "History entry of a channel evaluation: value I is #v<entry>:<I>.")
   (aborted :initarg :aborted :initform nil :reader eval-result-aborted-p)
   (reason :initarg :reason :initform nil :reader eval-result-reason))
  (:documentation "An evaluation's printed VALUES and OUTPUT, or ABORTED-P with a REASON."))

(defmethod print-object ((r eval-result) stream)
  (print-unreadable-object (r stream :type t)
    (if (eval-result-aborted-p r)
        (format stream "aborted~@[: ~A~]" (eval-result-reason r))
        (format stream "~{~A~^, ~}" (eval-result-values r)))))

(defclass restart-info ()
  ((index :initarg :index :reader restart-info-index)
   (name :initarg :name :reader restart-info-name)
   (description :initarg :description :reader restart-info-description)
   (arguments :initarg :arguments :initform nil :accessor restart-info-arguments-slot
              :documentation "NIL until the backend has checked; see RESTART-INFO-ARGUMENTS.")
   (interactive :initarg :interactive :initform :unknown :accessor restart-info-interactive-slot
                :documentation "T, NIL or :UNKNOWN; see RESTART-INFO-INTERACTIVE-P."))
  (:documentation "One restart offered by a DEBUGGER-STATE: INDEX, NAME, DESCRIPTION,
whether it takes arguments (RESTART-INFO-ARGUMENTS) and whether it reads them
itself (RESTART-INFO-INTERACTIVE-P)."))

(defun restart-info-arguments (restart)
  "Whether RESTART takes arguments: :SOME when it has a required parameter or
an :INTERACTIVE reader, :NONE when it can be invoked with none (only &OPTIONAL /
&REST, as Slynk's ABORT), :UNKNOWN when the backend or the Lisp cannot tell.
Pass them with REPL-INVOKE-RESTART's :ARGUMENTS."
  (or (restart-info-arguments-slot restart) :unknown))

(defun restart-info-interactive-p (restart)
  "Whether RESTART has its own :INTERACTIVE reader: T, NIL, or :UNKNOWN when the
backend or the Lisp cannot tell. A plain REPL-INVOKE-RESTART runs that reader,
which asks for each value with the restart's own prompt (on Swank and Slynk a
:READ-FROM-MINIBUFFER question). A restart that takes arguments without a
reader needs REPL-INVOKE-RESTART's :ARGUMENTS."
  (restart-info-interactive-slot restart))

(defclass frame-info ()
  ((index :initarg :index :reader frame-info-index)
   (description :initarg :description :reader frame-info-description)
   (restartable :initarg :restartable :initform nil :reader frame-info-restartable-p))
  (:documentation "One backtrace frame: INDEX, printed DESCRIPTION, RESTARTABLE-P."))

(defclass frame-local ()
  ((name :initarg :name :reader frame-local-name)
   (id :initarg :id :initform 0 :reader frame-local-id)
   (value :initarg :value :reader frame-local-value))
  (:documentation "A local variable of a frame: NAME, ID among same-named locals, printed VALUE."))

(defclass debugger-state ()
  ((thread :initarg :thread :reader debugger-state-thread)
   (level :initarg :level :reader debugger-state-level)
   (condition :initarg :condition :reader debugger-state-condition
              :documentation "Printed condition.")
   (condition-type :initarg :condition-type :initform nil :reader debugger-state-condition-type)
   (restarts :initarg :restarts :initform '() :reader debugger-state-restarts)
   (frames :initarg :frames :initform '() :reader debugger-state-frames)
   (request-id :initarg :request-id :initform nil :accessor debugger-state-request-id
               :documentation "Pending request that entered this debugger level, if known.")
   (continuations :initarg :continuations :initform :unknown :reader debugger-state-continuations
                  :documentation "Request ids pending in the debugged thread (Swank and Slynk send
them with :DEBUG), or :UNKNOWN when the server did not say.")
   (output :initarg :output :initform "" :accessor debugger-state-output
           :documentation "What the evaluation wrote before it stopped here (#102). It is
in the EVAL-RESULT too when the evaluation finishes, and only here when it is
aborted. \"\" for a stop outside an evaluation and in a channel."))
  (:documentation "The image entered the debugger. Not a condition: the caller
decides what to do (invoke a restart, inspect frames, …)."))

(defmethod print-object ((d debugger-state) stream)
  (print-unreadable-object (d stream :type t)
    (format stream "level ~D thread ~A: ~A" (debugger-state-level d)
            (debugger-state-thread d) (debugger-state-condition d))))

(defclass inspector-part ()
  ((kind :initarg :kind :reader inspector-part-kind :type (member :text :value :action))
   (text :initarg :text :reader inspector-part-text)
   (index :initarg :index :initform nil :reader inspector-part-index
          :documentation "Part or action index for :VALUE / :ACTION parts."))
  (:documentation "One line of an INSPECTOR-VIEW: text, an inspectable value or an action."))

(defclass inspector-view ()
  ((title :initarg :title :reader inspector-view-title)
   (id :initarg :id :initform nil :reader inspector-view-id)
   (parts :initarg :parts :initform '() :reader inspector-view-parts))
  (:documentation "The inspector's current object: TITLE, ID and its INSPECTOR-PARTs."))

(defmethod print-object ((v inspector-view) stream)
  (print-unreadable-object (v stream :type t)
    (format stream "~A (~D parts)" (inspector-view-title v) (length (inspector-view-parts v)))))

(defclass compiler-note ()
  ((severity :initarg :severity :reader compiler-note-severity
             :documentation "Keyword such as :ERROR :WARNING :STYLE-WARNING :NOTE.")
   (message :initarg :message :reader compiler-note-message)
   (location :initarg :location :initform nil :reader compiler-note-location))
  (:documentation "A compiler diagnostic: SEVERITY, MESSAGE and its source LOCATION."))

(defclass compile-result ()
  ((success :initarg :success :reader compile-result-success-p)
   (notes :initarg :notes :initform '() :reader compile-result-notes)
   (duration :initarg :duration :initform nil :reader compile-result-duration)
   (fasl :initarg :fasl :initform nil :reader compile-result-fasl
         :documentation "Fasl written by a file compilation, when there is one.")
   (loaded :initarg :loaded :initform nil :accessor compile-result-loaded-p
           :documentation "True once the fasl was loaded into the image."))
  (:documentation "Outcome of a compilation: SUCCESS-P, NOTES, DURATION, FASL and LOADED-P."))

(defmethod print-object ((r compile-result) stream)
  (print-unreadable-object (r stream :type t)
    (format stream "~:[failed~;ok~] ~D note~:P" (compile-result-success-p r)
            (length (compile-result-notes r)))))

(defclass xref-entry ()
  ((name :initarg :name :reader xref-entry-name)
   (location :initarg :location :initform nil :reader xref-entry-location))
  (:documentation "A cross-reference or definition: NAME (specifier) and its SOURCE-LOCATION."))

(defclass thread-info ()
  ((index :initarg :index :reader thread-info-index)
   (id :initarg :id :initform nil :reader thread-info-id)
   (name :initarg :name :reader thread-info-name)
   (status :initarg :status :initform nil :reader thread-info-status))
  (:documentation "A thread in the image: INDEX for the protocol, ID, NAME, STATUS."))

(defclass repl-event ()
  ((kind :initarg :kind :reader repl-event-kind)
   (data :initarg :data :initform nil :reader repl-event-data))
  (:documentation "A wire event no request claimed: KIND and DATA."))

(defclass repl-channel ()
  ((connection :initarg :connection :reader repl-channel-connection)
   (remote-id :initarg :remote-id :reader repl-channel-remote-id
              :documentation "Our id for the channel; the image addresses its messages to it.")
   (id :initform nil :accessor repl-channel-id :documentation "The image's id for the channel.")
   (thread :initform nil :accessor repl-channel-thread
           :documentation "Thread designator of the channel's REPL thread in the image.")
   (package :initform nil :accessor repl-channel-package
            :documentation "Package name from the channel's last prompt.")
   (inbox :initform (make-array 8 :adjustable t :fill-pointer 0) :reader repl-channel-inbox
          :documentation "Messages from the image, oldest first.")
   (cursor :initform 0 :accessor repl-channel-cursor
           :documentation "Inbox index where the next evaluation starts reading.")
   (recovering :initform nil :accessor repl-channel-recovering
               :documentation "True after an evaluation entered the debugger: its closing prompt is still due.")
   (output :initform (make-string-output-stream) :accessor repl-channel-output
           :documentation "Text from the channel's dedicated output socket, not yet collected.")
   (output-at :initform 0 :accessor repl-channel-output-at
              :documentation "Internal real time of the last output received, or NIL while more is being read.")
   (output-socket :initform nil :accessor repl-channel-output-socket)
   (closed :initform nil :accessor repl-channel-closed-p))
  (:documentation "A separate REPL in the image (Slynk mrepl): its own thread, package
and value history. Values are referenced as #v<entry>:<index> in later input."))

(defmethod print-object ((c repl-channel) stream)
  (print-unreadable-object (c stream :type t)
    (format stream "~A~@[ ~A~]~:[~; closed~]" (repl-channel-remote-id c) (repl-channel-package c)
            (repl-channel-closed-p c))))

(defun debugger-state-owns-request-p (state id)
  "True when request ID is pending in STATE's thread, or the server did not
send the thread's continuations (then any new level may be ID's)."
  (let ((conts (debugger-state-continuations state)))
    (or (eq conts :unknown) (and (member id conts) t))))
