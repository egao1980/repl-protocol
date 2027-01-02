(in-package #:repl-protocol)

;;; Protocol methods shared by the Swank family (SLIME's Swank, Sly's Slynk).
;;; Both expose the same RPC set under different symbol names; a backend
;;; subclasses SWANK-FAMILY-CONNECTION and maps each operation keyword to a
;;; wire symbol with RPC-SYMBOL.

(defclass swank-family-connection (wire-connection)
  ((parsers :initform (make-hash-table) :reader connection-parsers
            :documentation "Request id → function turning its :OK value into a result.")
   (eval-counter :initform 0 :accessor connection-eval-counter)
   (kept-results :initform '() :accessor connection-kept-results
                 :documentation "Ids of the evaluations whose results the image may hold, newest first.")
   (token :initform (random-token) :reader connection-token
          :documentation "Tells this connection's results in the image from another's.")
   (image-support :accessor connection-image-support
                  :documentation "MAKE-IMAGE-SUPPORT's form for this server.")
   (image-support-name :accessor connection-image-support-name
                       :documentation "The form that takes its place once the image has the code.")
   (image-implementation :initform :unknown :accessor connection-image-implementation
                         :documentation "IMAGE-IMPLEMENTATION's answer, once asked."))
  (:documentation "A wire connection to a Swank-like server."))

(defmethod initialize-instance :after ((conn swank-family-connection) &key)
  (setf (values (connection-image-support conn) (connection-image-support-name conn))
        (make-image-support (wire-connection-rpc-package conn))))

(defmethod wire-request-succeeded ((conn swank-family-connection))
  ;; the image has the code now, so its name is enough: 12 KB less per use
  (setf (connection-image-support conn) (connection-image-support-name conn)))

(defmethod repl-concurrent-p ((conn swank-family-connection))
  ;; each request runs in its own image thread and its reply comes by id; an
  ;; evaluation captures its own output (#60)
  t)

(defgeneric rpc-symbol (connection operation)
  (:documentation "Wire symbol of the server function implementing OPERATION
(a keyword such as :EVAL-AND-GRAB-OUTPUT or :RETURN-FROM-FRAME)."))

(defun quote-arg (x)
  "Swank evaluates :EMACS-REX forms, so list (and symbol) arguments are quoted."
  (if (or (consp x) (wire-symbol-p x))
      (list (wsym "COMMON-LISP" "QUOTE") x)
      x))

(defun rpc (conn operation &rest args)
  "Wire form calling the server's OPERATION with ARGS, each quoted."
  (cons (rpc-symbol conn operation) (mapcar #'quote-arg args)))

(defun cl-form (name &rest args)
  (cons (wsym "COMMON-LISP" name) args))

(defun server-form (conn name &rest args)
  "Call NAME in the server's own package (internal helpers)."
  (cons (wsym (wire-connection-rpc-package conn) name) args))

;;; Results

(defun wire-name-string (x)
  (cond ((stringp x) x)
        ((symbol-name-of x))
        (t (princ-to-string x))))

(defun parse-location (form)
  "SOURCE-LOCATION from (:location (:file f) (:position p) …) or (:error msg).
A file location without (:line n) gets its line from the file when this host
can read it (FILE-POSITION-LINE; for ABCL's (:function-name n), FILE-DEFINITION-LINE,
#40), and its POSITION becomes that character offset. (:align t) means the form
that starts at or after the position (#107)."
  (cond ((and (consp form) (wire-symbol= (first form) "ERROR"))
         (make-instance 'source-location :error (second form)))
        ((and (consp form) (wire-symbol= (first form) "LOCATION"))
         (let (file from-file position line snippet function-name align)
           (dolist (part (rest form))
             (when (consp part)
               (let ((k (symbol-name-of (first part))))
                 (cond ((equal k "FILE") (setf file (second part) from-file (stringp (second part))))
                       ((equal k "BUFFER") (setf file (or file (second part))))
                       ((equal k "POSITION") (setf position (and (integerp (second part))
                                                                 (max 0 (1- (second part))))))
                       ((equal k "OFFSET") (setf position (and (integerp (second part))
                                                               (+ (second part) (or (third part) 0)))))
                       ((equal k "LINE") (setf line (second part)))
                       ((equal k "SNIPPET") (setf snippet (second part)))
                       ((equal k "ALIGN") (setf align (second part)))
                       ((equal k "FUNCTION-NAME") (setf function-name (and (stringp (second part)) (second part))))))))
           (when (and from-file (null line))
             (multiple-value-bind (found-line char)
                 (cond ((or position snippet) (file-position-line file position snippet align))
                       (function-name (file-definition-line file function-name)))
               (when found-line
                 (setf line found-line position char))))
           (make-instance 'source-location :file file :position position :line line :snippet snippet)))
        (t nil)))

(defun parse-compile-result (form)
  ;; (:compilation-result notes successp duration loadp faslfile)
  (destructuring-bind (&optional head notes successp duration loadp fasl &rest more) form
    (declare (ignore head loadp more))
    (make-instance 'compile-result
                   :success (and successp t)
                   :duration duration
                   :fasl (and (stringp fasl) fasl)
                   :notes (loop for note in notes
                                collect (make-instance
                                         'compiler-note
                                         :severity (let ((s (wire-plist-get note "SEVERITY")))
                                                     (or (and (keywordp s) s)
                                                         (wire-name-string s)))
                                         :message (wire-plist-get note "MESSAGE")
                                         :location (parse-location (wire-plist-get note "LOCATION")))))))

(defun parse-inspector (form)
  ;; (:title "…" :id n :content (parts length start end))
  (let ((content (first (wire-plist-get form "CONTENT"))))
    (make-instance 'inspector-view
                   :title (wire-plist-get form "TITLE")
                   :id (wire-plist-get form "ID")
                   :parts (loop for part in content
                                collect (cond ((stringp part)
                                               (make-instance 'inspector-part :kind :text :text part))
                                              ((wire-symbol= (first part) "VALUE")
                                               (make-instance 'inspector-part :kind :value
                                                                              :text (second part) :index (third part)))
                                              ((wire-symbol= (first part) "ACTION")
                                               (make-instance 'inspector-part :kind :action
                                                                              :text (second part) :index (third part)))
                                              (t (make-instance 'inspector-part :kind :text
                                                                                :text (wire-name-string (second part)))))))))

(defun parse-xrefs (form)
  (when (listp form)
    (loop for entry in form
          when (consp entry)
            collect (make-instance 'xref-entry :name (wire-name-string (first entry))
                                               :location (parse-location (second entry))))))

(defun eval-values-parser (id)
  "Parser of the reply to evaluation ID: (output (printed-value …))."
  (lambda (value)
    (destructuring-bind (output printed &rest more) value
      (declare (ignore more))
      (make-instance 'eval-result :output output :values printed :id id))))

(defparameter +restart-arguments-classifier+
  "(cl:lambda (#1=#:restarts)
  (cl:mapcar
   (cl:lambda (#2=#:r)
     (cl:let* ((#3=#:lambda-list
                 #+sbcl (cl:handler-case
                            (sb-kernel:%fun-lambda-list
                             (sb-kernel:%fun-fun (sb-kernel::restart-function #2#)))
                          (cl:error () :unknown))
                 #-sbcl :unknown)
               (#4=#:interactive
                 (cl:handler-case
                     (cl:if #+sbcl (sb-kernel::restart-interactive-function #2#)
                            #+ccl (ccl::%restart-interactive #2#)
                            #+ecl (si::restart-interactive-function #2#)
                            #+abcl (system::restart-interactive-function #2#)
                            #-(or sbcl ccl ecl abcl)
                            (cl:if (cl:and #2# (cl:member (cl:restart-name #2#) '(cl:abort cl:continue cl:muffle-warning)))
                                   cl:nil (cl:error \"unknown\"))
                            \"T\" \"NIL\")
                   (cl:error () \"UNKNOWN\")))
               (#5=#:required
                 (cl:and (cl:listp #3#)
                         (cl:loop for #6=#:p in #3#
                                  until (cl:member #6# cl:lambda-list-keywords)
                                  count cl:t))))
       (cl:list
        (cl:cond ((cl:null #2#) \"UNKNOWN\")
                 ((cl:equal #4# \"T\") \"SOME\")
                 ((cl:listp #3#) (cl:if (cl:plusp #5#) \"SOME\" \"NONE\"))
                 ((cl:member (cl:restart-name #2#) '(cl:use-value cl:store-value)) \"SOME\")
                 ((cl:member (cl:restart-name #2#) '(cl:abort cl:continue cl:muffle-warning)) \"NONE\")
                 (cl:t \"UNKNOWN\"))
        (cl:if #2# #4# \"UNKNOWN\"))))
   #1#))"
  "Read and run in the image: restarts → (arguments interactive) each, arguments
\"NONE\", \"SOME\" or \"UNKNOWN\", interactive \"T\", \"NIL\" or \"UNKNOWN\".
An :INTERACTIVE reader or a required parameter means arguments (only &OPTIONAL /
&REST: none). The reader where the Lisp keeps it (SBCL, CCL, ECL, ABCL: #49),
the lambda list on SBCL, else what CLHS says of the standard restarts.")

(defun complete-debugger-state (conn state)
  "Ask the image, once, in the debugger's thread, what :DEBUG does not say: which
of STATE's restarts take arguments (RESTART-INFO-ARGUMENTS) and what the
evaluation has written (DEBUGGER-STATE-OUTPUT). No answer leaves :UNKNOWN and \"\".
→ STATE."
  (let ((restarts (debugger-state-restarts state)))
    (when (and restarts (null (restart-info-arguments-slot (first restarts))))
      (destructuring-bind (&optional classes output)
          (handler-case
              (multiple-value-bind (status value)
                  (wire-rex conn (cl-form "LIST"
                                          (cl-form "FUNCALL"
                                                   (cl-form "EVAL" (cl-form "READ-FROM-STRING" +restart-arguments-classifier+))
                                                   (apply #'cl-form "LIST"
                                                          (loop for r in restarts
                                                                collect (server-form conn "NTH-RESTART" (restart-info-index r)))))
                                          (image-call (connection-image-support conn) :output nil (reply-text-limit)))
                            :thread (debugger-state-thread state) :timeout 10)
                (and (eq status :ok) (listp value) value))
            (repl-error (e) (log-wire-error conn "question about a debugger level" e)))
        (when (stringp output)
          (setf (debugger-state-output state) output))
        (loop for r in restarts
              for a = (nth (restart-info-index r) classes)
              for kind = (if (consp a) (first a) a)
              for reads = (and (consp a) (second a))
              do (setf (restart-info-arguments-slot r)
                       (cond ((equal kind "NONE") :none)
                             ((equal kind "SOME") :some)
                             (t :unknown))
                       (restart-info-interactive-slot r)
                       (cond ((equal reads "T") t)
                             ((equal reads "NIL") nil)
                             (t :unknown))))))
    state))

(defun result-from (conn status value parser)
  (ecase status
    (:ok (funcall parser value))
    (:abort (make-instance 'eval-result :aborted t :reason value))
    (:debug (let ((state value))
              (bt2:with-lock-held ((wire-lock conn))
                (setf (gethash (debugger-state-request-id state) (connection-parsers conn)) parser))
              (complete-debugger-state conn state)))))

(defun call-with-result (conn form parser &key package (thread t) (timeout *repl-timeout*))
  "Send FORM with WIRE-REX and turn the reply into a result: PARSER on a value, else an aborted EVAL-RESULT or a DEBUGGER-STATE."
  (multiple-value-bind (status value) (wire-rex conn form :package package :thread thread :timeout timeout)
    (result-from conn status value parser)))

(defun debugger-thread (conn)
  (let ((state (repl-debugger-state conn)))
    (unless state (error 'repl-not-in-debugger))
    state))

(defun level-closed-p (conn state &optional (seconds 2))
  "True once debugger STATE is no longer pending. Swank sends a request's
abort before the level's :DEBUG-RETURN, so wait up to SECONDS for it."
  (let ((deadline (deadline-after seconds)))
    (bt2:with-lock-held ((wire-lock conn))
      (loop (unless (member state (wire-debuggers conn)) (return t))
            (when (>= (get-internal-real-time) deadline) (return nil))
            (bt2:condition-wait (wire-cv conn) (wire-lock conn) :timeout 0.05)))))

(defun collect-resumed (conn state serial &optional trigger)
  "What the request that entered debugger STATE returns now that its thread
runs again: a result or a new DEBUGGER-STATE. SERIAL is the debug serial read
before the thread was resumed; TRIGGER, the request that resumed it (WIRE-AWAIT)."
  (let* ((request (debugger-state-request-id state))
         (parser (or (and request (bt2:with-lock-held ((wire-lock conn))
                                    (gethash request (connection-parsers conn))))
                     #'identity)))
    (if request
        (multiple-value-bind (status value)
            (wire-await conn request :serial serial :resumed state :trigger trigger
                                     :thread (debugger-state-thread state))
          (unless (eq status :debug)
            (bt2:with-lock-held ((wire-lock conn))
              (remhash request (connection-parsers conn))))
          (result-from conn status value parser))
        (make-instance 'eval-result :values '() :aborted nil))))

(defun in-debugger (conn form &key package follow)
  "Run FORM in the innermost debugger's thread; signal REPL-REMOTE-ERROR on abort.
FOLLOW: an abort that closed the level (FORM resumed the thread: restarted or
returned from a frame, #25) gives what the interrupted request returns next."
  (let ((state (debugger-thread conn))
        (serial (bt2:with-lock-held ((wire-lock conn)) (wire-debug-serial conn))))
    (multiple-value-bind (status value)
        (wire-rex conn form :package package :thread (debugger-state-thread state))
      (case status
        (:ok value)
        (:debug (complete-debugger-state conn value))
        (t (if (and follow (level-closed-p conn state))
               (collect-resumed conn state serial)
               (error 'repl-remote-error :reason value)))))))

;;; Connection info


;;; #10: Swank without its REPL contrib binds no streams for a request, so
;;; *STANDARD-INPUT* and *QUERY-IO* are the image process's own stdin. An
;;; interactive restart (SBCL's USE-VALUE reads a form from *QUERY-IO*) or a
;;; READ in evaluated code then waits on that pipe for ever. On open, an empty
;;; connection environment gets both bound to an input stream at end of file,
;;; so such a read fails at once with END-OF-FILE (a debugger level the caller
;;; sees), as it does on Slynk, whose listener streams ask the client
;;; (WIRE-READ-STRING-FUNCTION, "" by default). Output still goes where it went.

(defun isolate-input-form (conn)
  "Server form: when this request's connection has no environment, bind
*STANDARD-INPUT* and *QUERY-IO* in it to end-of-file input. Never signals."
  (let* ((rpc (wire-connection-rpc-package conn))
         (c (wsym rpc "C"))
         (env (wsym rpc "CONNECTION.ENV"))
         (quote (wsym "COMMON-LISP" "QUOTE")))
    (cl-form "IGNORE-ERRORS"
             (cl-form "LET" (list (list c (wsym rpc "*EMACS-CONNECTION*")))
                      (cl-form "WHEN" (cl-form "AND" c (cl-form "NULL" (list env c)))
                               (cl-form "SETF" (list env c)
                                        (cl-form "LIST"
                                                 (cl-form "CONS" (list quote (wsym "COMMON-LISP" "*STANDARD-INPUT*"))
                                                          (cl-form "MAKE-STRING-INPUT-STREAM" ""))
                                                 (cl-form "CONS" (list quote (wsym "COMMON-LISP" "*QUERY-IO*"))
                                                          (cl-form "MAKE-TWO-WAY-STREAM"
                                                                   (cl-form "MAKE-STRING-INPUT-STREAM" "")
                                                                   (wsym "COMMON-LISP" "*STANDARD-OUTPUT*"))))))
                      (wsym "COMMON-LISP" "T")))))

(defmethod wire-after-open ((conn swank-family-connection))
  ;; Slynk's connections always have listener streams; this is Swank's case.
  ;; Sent without waiting (no pending entry): its reply is dropped.
  (when (equal (wire-connection-rpc-package conn) "SWANK")
    (ignoring-wire-errors (conn "input isolation")
      (wire-send conn (list :emacs-rex (isolate-input-form conn) "COMMON-LISP-USER" t
                            (bt2:with-lock-held ((wire-lock conn)) (incf (wire-next-id conn))))))))

(defmethod repl-connection-info ((conn swank-family-connection))
  (let* ((plist (lookup-call conn (rpc conn :connection-info)))
         (impl (wire-plist-get plist "LISP-IMPLEMENTATION")))
    (make-instance 'connection-info
                   :pid (wire-plist-get plist "PID")
                   :language :common-lisp
                   :implementation (wire-plist-get impl "TYPE")
                   :version (wire-plist-get impl "VERSION")
                   :features (mapcar #'wire-name-string (wire-plist-get plist "FEATURES"))
                   :package (wire-plist-get (wire-plist-get plist "PACKAGE") "NAME")
                   :server-version (wire-plist-get plist "VERSION"))))

;;; Evaluation

(defun result-name (conn id)
  "Name of the symbol that holds evaluation ID's values in the image."
  (format nil "REPL-PROTOCOL-RESULT-~A-~D" (connection-token conn) id))

(defun request-name (conn id)
  "Name of the symbol that holds request ID's thread in the image."
  (format nil "REPL-PROTOCOL-REQUEST-~A-~D" (connection-token conn) id))

(defmethod wire-request-form ((conn swank-family-connection) id form)
  (image-call (connection-image-support conn) :run (request-name conn id) form))

(defmethod wire-request-thread ((conn swank-family-connection) id)
  (handler-case
      (multiple-value-bind (status thread)
          (wire-rex conn (image-call (connection-image-support conn) :thread (request-name conn id))
                    :timeout 5)
        (and (eq status :ok) thread))
    (repl-error () nil)))

(defun note-evaluation (conn)
  "→ (values id forgotten): the ID of a new evaluation, and the ids whose results
the image drops to keep the last *KEPT-RESULTS*."
  (bt2:with-lock-held ((wire-lock conn))
    (let* ((id (incf (connection-eval-counter conn)))
           (ids (cons id (connection-kept-results conn)))
           (keep (min (max 1 *kept-results*) (length ids))))
      (setf (connection-kept-results conn) (subseq ids 0 keep))
      (values id (nthcdr keep ids)))))

(defun reply-text-limit ()
  "Octets of text a reply may hold: room for its own syntax and notes on what was cut."
  (max 0 (- *message-limit* 2000)))

(defun eval-form (conn string)
  "→ (values form id): a server form that evaluates STRING (IMAGE-SUPPORT-CODE)
and keeps its values for REPL-INSPECT-RESULT under ID."
  (multiple-value-bind (id forgotten) (note-evaluation conn)
    (values (image-call (connection-image-support conn) :eval (result-name conn id) string
                        (loop for old in forgotten collect (result-name conn old))
                        (reply-text-limit))
            id)))

(defmethod repl-eval ((conn swank-family-connection) string &key package (timeout *repl-timeout*) thread)
  ;; #25: code run in a debugger's thread may resume it (restart a frame):
  ;; then the interrupted request's outcome is the answer
  (multiple-value-bind (form id) (eval-form conn string)
    (let ((state (and thread (find thread (repl-debugger-states conn) :key #'debugger-state-thread :test #'equal)))
          (serial (bt2:with-lock-held ((wire-lock conn)) (wire-debug-serial conn)))
          (result (call-with-result conn form (eval-values-parser id)
                                    :package package :thread (or thread t) :timeout timeout)))
      (if (and state (typep result 'eval-result) (eval-result-aborted-p result) (level-closed-p conn state))
          (collect-resumed conn state serial)
          result))))

(defmethod repl-inspect-result ((conn swank-family-connection) (result eval-result) &optional (index 0))
  (let ((id (eval-result-id result)))
    (unless (and id (member id (bt2:with-lock-held ((wire-lock conn)) (connection-kept-results conn))))
      (error 'repl-remote-error
             :reason (if id
                         (format nil "the values of result ~D are gone: the image keeps the last ~D of a connection"
                                 id *kept-results*)
                         "this result kept no values")))
    (repl-inspect conn (format nil "(cl:nth ~D (cl:symbol-value (cl:find-symbol ~S ~S)))"
                               index (plain-string (result-name conn id))
                               (plain-string (wire-connection-rpc-package conn))))))

(defmethod repl-image-events ((conn swank-family-connection))
  (wire-call conn (image-call (connection-image-support conn) :listen
                              (format nil "REPL-PROTOCOL-LISTENER-~A" (connection-token conn))
                              (reply-text-limit))))

(defun compile-buffer (conn filename)
  "The buffer name for a compile request of code from FILENAME (a string or NIL).
FILENAME itself, so that notes and definitions name the file; on ABCL its last
part: the backend there makes a pathname with the buffer as :NAME, which may
hold no / (lisp-mcp#185)."
  (cond ((null filename) "repl")
        ((equalp (image-implementation conn) "Armed Bear Common Lisp")
         (subseq filename (1+ (or (position-if (lambda (char) (find char "/\\")) filename
                                               :from-end t)
                                  -1))))
        (t filename)))

(defun with-buffer-syntax-form (conn form)
  (list (wsym (wire-connection-rpc-package conn) "WITH-BUFFER-SYNTAX") nil form))

(defun with-readtable-form (conn readtable form)
  "Server form: FORM, reading source with the readtable that the text READTABLE
gives when it is read and evaluated in the request package. Another value is an
error here: with it in place ABCL's debugger could not read either."
  (let* ((rpc (wire-connection-rpc-package conn))
         (table (wsym rpc "TABLE")))
    (cl-form "LET*"
             (list (list table (with-buffer-syntax-form
                                   conn (cl-form "EVAL" (cl-form "READ-FROM-STRING" readtable))))
                   (list (wsym rpc "*BUFFER-READTABLE*")
                         (cl-form "IF" (cl-form "READTABLEP" table)
                                  table
                                  (cl-form "ERROR" "The :READTABLE form gave ~S, not a readtable."
                                           table))))
             form)))

(defmethod repl-compile-string ((conn swank-family-connection) string
                                &key package filename (position 0) readtable)
  (let* ((buffer (compile-buffer conn filename))
         (form (rpc conn :compile-string string buffer (list (list :position (1+ position)))
                    filename nil)))
    (call-with-result conn (if readtable (with-readtable-form conn readtable form) form)
                      (lambda (form)
                        ;; the notes name the buffer: give them the file again
                        (parse-compile-result
                         (if (or (null filename) (string= buffer filename))
                             form
                             (subst filename buffer form :test #'equal))))
                      :package package)))

(defmethod repl-compile-file ((conn swank-family-connection) pathname &key load)
  ;; COMPILE-FILE-FOR-EMACS only compiles; the client loads the fasl, as SLIME does.
  (let ((result (call-with-result conn (rpc conn :compile-file (namestring pathname) (and load t))
                                  #'parse-compile-result)))
    (if (and load (typep result 'compile-result) (compile-result-success-p result) (compile-result-fasl result))
        (let ((loaded (wire-call conn (rpc conn :load-file (compile-result-fasl result)))))
          (if (typep loaded 'debugger-state)
              loaded
              (progn (setf (compile-result-loaded-p result) t) result)))
        result)))

(defun load-system-form (name)
  "Code that loads system NAME (a string, or a symbol named as ASDF does).
Strings go out in WIRE-FORM-STRING's plain syntax: SBCL prints a base-string
readably as #A((n) BASE-CHAR . \"…\"), which other Lisps cannot read (#54)."
  (format nil "(asdf:load-system ~A)"
          (wire-form-string (if (symbolp name) (string-downcase name) (string name)))))

(defun in-package-form (package)
  (format nil "(in-package ~A)" (wire-form-string (string package))))

(defmethod repl-load-system ((conn swank-family-connection) name)
  (repl-eval conn (load-system-form name)))

;;; Debugger

(defmethod repl-backtrace ((conn swank-family-connection) &key (start 0) (end 100))
  (mapcar #'parse-frame (in-debugger conn (rpc conn :backtrace start end))))

(defmethod repl-frame-locals ((conn swank-family-connection) frame)
  (loop for local in (first (in-debugger conn (rpc conn :frame-locals frame)))
        collect (make-instance 'frame-local :name (wire-plist-get local "NAME")
                                            :id (wire-plist-get local "ID")
                                            :value (wire-plist-get local "VALUE"))))

(defmethod repl-frame-source ((conn swank-family-connection) frame)
  (parse-location (in-debugger conn (rpc conn :frame-source-location frame))))

(defmethod repl-eval-in-frame ((conn swank-family-connection) frame string &key package)
  (require-capability conn :eval-in-frame 'repl-eval-in-frame)
  ;; #68, #70: Swank's and Slynk's own requests print differently; here each
  ;; value is printed with PRIN1, one per line
  (let ((r (in-debugger conn (image-call (connection-image-support conn) :frame (or package "COMMON-LISP-USER")
                                         string frame (reply-text-limit))
                        :package package :follow t)))
    (if (listp r)
        (format nil "~{~A~^~%~}" r)
        r)))

(defun resume-debugger (conn form &key package (state (debugger-thread conn)))
  "Send FORM in debugger STATE's thread (default the innermost; it resumes the
thread: a restart or a stepper command), then collect what the request that
entered the debugger returns next: a result, or a new DEBUGGER-STATE."
  (let* ((serial (bt2:with-lock-held ((wire-lock conn)) (wire-debug-serial conn)))
         ;; FORM's own reply is only watched for: its abort is how a re-sent
         ;; level tells that FORM returned to it (#45)
         (id (bt2:with-lock-held ((wire-lock conn))
               (let ((id (incf (wire-next-id conn))))
                 (setf (gethash id (wire-pending conn)) (list :watching))
                 id))))
    (unwind-protect
         (progn
           (wire-send conn (list :emacs-rex form (or package "COMMON-LISP-USER") (debugger-state-thread state) id))
           (collect-resumed conn state serial id))
      (bt2:with-lock-held ((wire-lock conn))
        (if (eq (first (gethash id (wire-pending conn))) :watching)
            ;; its late reply is dropped
            (setf (gethash id (wire-pending conn)) (list :abandoned))
            (remhash id (wire-pending conn)))))))

(defun restart-arguments-form (conn restart arguments)
  "Server form: invoke restart index RESTART of the level (not interactively)
with the values of the form strings ARGUMENTS, read in the request package."
  (let ((arg (wsym (wire-connection-rpc-package conn) "ARG")))
    (cl-form "APPLY" (list (wsym "COMMON-LISP" "FUNCTION") (wsym "COMMON-LISP" "INVOKE-RESTART"))
             (server-form conn "NTH-RESTART" restart)
             (with-buffer-syntax-form
                 conn
               (cl-form "MAPCAR"
                        (list (wsym "COMMON-LISP" "LAMBDA") (list arg)
                              (cl-form "EVAL" (cl-form "READ-FROM-STRING" arg)))
                        (quote-arg arguments))))))

(defmethod repl-invoke-restart ((conn swank-family-connection) restart
                                &key level (arguments nil arguments-p) package)
  (let* ((state (debugger-thread conn))
         (count (length (debugger-state-restarts state))))
    ;; the server does not answer an out-of-range index
    (unless (and (integerp restart) (< -1 restart count))
      (error 'repl-invalid-restart :index restart :count count))
    (cond ((not arguments-p)
           (resume-debugger conn (rpc conn :invoke-restart (or level (debugger-state-level state)) restart)))
          (t
           (check-type arguments list)
           (assert (every #'stringp arguments) (arguments) "Restart arguments are form strings: ~S" arguments)
           (when (and level (/= level (debugger-state-level state)))
             (error 'repl-not-in-debugger))
           (resume-debugger conn (restart-arguments-form conn restart arguments) :package package)))))

(defmethod repl-step ((conn swank-family-connection) frame &key (mode :into))
  (require-capability conn :step 'repl-step)
  (resume-debugger conn (rpc conn (ecase mode (:into :step-into) (:next :step-next) (:out :step-out)) frame)))

(defmethod repl-return-from-frame ((conn swank-family-connection) frame string)
  (require-capability conn :return-from-frame 'repl-return-from-frame)
  (in-debugger conn (rpc conn :return-from-frame frame string) :follow t))

(defmethod repl-restart-frame ((conn swank-family-connection) frame)
  (require-capability conn :restart-frame 'repl-restart-frame)
  (in-debugger conn (rpc conn :restart-frame frame) :follow t))

;;; Inspector

(defmethod repl-inspect ((conn swank-family-connection) string &key package)
  (let ((value (wire-call conn (rpc conn :init-inspector string) :package package)))
    (if (typep value 'debugger-state) value (parse-inspector value))))

(defmethod repl-inspect-part ((conn swank-family-connection) index)
  (parse-inspector (wire-call conn (rpc conn :inspect-nth-part index))))

(defmethod repl-inspector-action ((conn swank-family-connection) index)
  (parse-inspector (wire-call conn (rpc conn :inspector-call-nth-action index))))

(defmethod repl-inspector-pop ((conn swank-family-connection))
  (let ((v (wire-call conn (rpc conn :inspector-pop)))) (and v (parse-inspector v))))

(defmethod repl-inspector-next ((conn swank-family-connection))
  (let ((v (wire-call conn (rpc conn :inspector-next)))) (and v (parse-inspector v))))

(defmethod repl-inspect-frame-var ((conn swank-family-connection) frame var)
  (parse-inspector (in-debugger conn (rpc conn :inspect-frame-var frame var))))

(defmethod repl-inspect-condition ((conn swank-family-connection))
  (parse-inspector (in-debugger conn (rpc conn :inspect-current-condition))))

;;; Introspection

(defun abort-request-level (conn state)
  "Abort debugger STATE, a level a look-up request opened, with its first ABORT
restart (else its last), and wait for the level to close. Never signals."
  (let* ((restarts (debugger-state-restarts state))
         (abort (or (find "ABORT" restarts
                          :key (lambda (r) (string-left-trim "*" (restart-info-name r)))
                          :test #'string-equal)
                    (car (last restarts)))))
    (when abort
      (handler-case
          (let ((*repl-timeout* (min 10 (or *repl-timeout* 10))))
            (resume-debugger conn (rpc conn :invoke-restart (debugger-state-level state) (restart-info-index abort))
                             :state state))
        (repl-error () nil))
      (level-closed-p conn state))))

(defun lookup-call (conn form &key package (timeout *repl-timeout*))
  "WIRE-CALL for a request that only reads the image (#48): a debugger level it
opens is aborted, then REPL-REMOTE-DEBUGGER-ERROR is signalled, so the
caller's debugger depth is as before."
  (multiple-value-bind (status value) (wire-rex conn form :package package :timeout timeout)
    (ecase status
      (:ok value)
      (:abort (error 'repl-remote-error :reason value))
      (:debug (abort-request-level conn value)
              (error 'repl-remote-debugger-error :reason (debugger-state-condition value) :state value)))))

(defmethod repl-describe ((conn swank-family-connection) name &key package)
  (lookup-call conn (rpc conn :describe-symbol name) :package package))

(defmethod repl-documentation ((conn swank-family-connection) name &key package)
  (lookup-call conn (rpc conn :documentation-symbol name) :package package))

(defmethod repl-arglist ((conn swank-family-connection) name &key package)
  (lookup-call conn (rpc conn :operator-arglist name (or package "COMMON-LISP-USER")) :package package))

(defmethod repl-apropos ((conn swank-family-connection) pattern &key package external-only)
  ;; Swank: a printed name; Slynk: (name package external-p)
  (loop for entry in (lookup-call conn (rpc conn :apropos pattern (and external-only t) nil package))
        for designator = (wire-plist-get entry "DESIGNATOR")
        collect (if (consp designator)
                    (destructuring-bind (name symbol-package &optional external) designator
                      (format nil "~A~:[::~;:~]~A" symbol-package external name))
                    designator)))

(defmethod repl-completions ((conn swank-family-connection) prefix &key package)
  ;; Swank: ((name classification …) …); Slynk: ((name …) common-prefix).
  (let ((v (lookup-call conn (rpc conn :completions prefix (or package "COMMON-LISP-USER")))))
    (if (and (consp v) (= (length v) 2) (listp (first v)) (stringp (second v)))
        (first v)
        (loop for e in v collect (if (consp e) (first e) e)))))

(defmethod repl-macroexpand ((conn swank-family-connection) string &key package all)
  (lookup-call conn (rpc conn (if all :macroexpand-all :macroexpand-1) string) :package package))

(defmethod repl-xref ((conn swank-family-connection) type name &key package)
  (parse-xrefs (lookup-call conn (rpc conn :xref type name) :package package)))

(defmethod repl-find-definitions ((conn swank-family-connection) name &key package)
  (parse-xrefs (lookup-call conn (rpc conn :find-definitions name) :package package)))

;;; Threads

(defmethod repl-list-threads ((conn swank-family-connection))
  (let ((table (lookup-call conn (rpc conn :list-threads))))
    (loop for row in (rest table)
          for i from 0
          collect (make-instance 'thread-info :index i :id (first row)
                                              :name (second row) :status (third row)))))

(defmethod repl-kill-thread ((conn swank-family-connection) index)
  (lookup-call conn (rpc conn :kill-thread index)))

(defun listening-p (host port)
  "Does somebody take a TCP connection at HOST:PORT?"
  (handler-case
      (progn (usocket:socket-close (usocket:socket-connect host port)) t)
    (usocket:socket-error () nil)))

(defmethod repl-close-listener ((conn swank-family-connection) &key (timeout 10))
  (let ((host (wire-host conn)) (port (wire-port conn))
        (deadline (deadline-after timeout)))
    (when (listening-p host port)
      (wire-call conn (server-form conn "STOP-SERVER" port) :timeout timeout)
      ;; Slynk answers before its sentinel thread has closed the socket
      (loop while (listening-p host port)
            do (when (> (get-internal-real-time) deadline)
                 (error 'repl-connection-error
                        :message (format nil "the image still listens on port ~D after ~D s"
                                         port timeout)))
               (sleep 0.05))
      t)))

;;; Channels (Slynk mrepl)

(defun prompt-message-p (message)
  (and (consp message) (wire-symbol= (first message) "PROMPT")))

(defun error-prompt-p (message)
  ;; (:prompt package nickname error-level entry-index [condition])
  (and (prompt-message-p message) (> (length message) 5)))

(defun channel-wait (channel start &key (timeout *repl-timeout*) serial)
  "Wait for a normal prompt at or after inbox index START. → (values :prompt index),
(values :debug state) when SERIAL is given and the channel's thread entered the
debugger, or (values :timeout nil)."
  (let* ((conn (repl-channel-connection channel))
         (deadline (and timeout (deadline-after timeout))))
    (bt2:with-lock-held ((wire-lock conn))
      (loop
        (let* ((inbox (repl-channel-inbox channel))
               (index (position-if (lambda (m) (and (prompt-message-p m) (not (error-prompt-p m))))
                                   inbox :start (min start (length inbox)))))
          (cond (index (return (values :prompt index)))
                ((and serial (/= serial (wire-debug-serial conn))
                      (let ((state (first (wire-debuggers conn))))
                        (and state (equal (debugger-state-thread state) (repl-channel-thread channel)))))
                 (return (values :debug (first (wire-debuggers conn)))))
                ((wire-closed conn)
                 (error 'repl-connection-error :message (or (wire-close-reason conn) "connection closed")))
                ((and deadline (>= (get-internal-real-time) deadline))
                 (return (values :timeout nil)))
                (t (bt2:condition-wait (wire-cv conn) (wire-lock conn)
                                       :timeout (if deadline
                                                    (max 0.01 (/ (- deadline (get-internal-real-time))
                                                                 internal-time-units-per-second))
                                                    1)))))))))

(defun drain-channel-output (channel &key (timeout *repl-timeout*))
  "Output from the dedicated socket. The image flushes it before the prompt, but
the socket is read by another thread: wait until it has been quiet for 50 ms, at
most TIMEOUT seconds. After half a second a pause of 10 ms is enough, for a
program that goes on printing."
  (let* ((conn (repl-channel-connection channel))
         (start (get-internal-real-time))
         (deadline (and timeout (deadline-after timeout)))
         (ms (/ internal-time-units-per-second 1000)))
    (flet ((quiet-p (now)
             (let ((at (repl-channel-output-at channel)))
               (and at
                    ;; the reader has had time to see what came with the prompt
                    (>= (- now start) (* 10 ms))
                    (>= (- now at) (* ms (if (< (- now start) (* 500 ms)) 50 10)))))))
      (bt2:with-lock-held ((wire-lock conn))
        (loop for now = (get-internal-real-time)
              while (and (repl-channel-output-socket channel)
                         (not (quiet-p now))
                         (or (null deadline) (< now deadline)))
              do (bt2:condition-wait (wire-cv conn) (wire-lock conn) :timeout 0.01))
        (get-output-stream-string (repl-channel-output channel))))))

(defun channel-result (channel start end timeout)
  "EVAL-RESULT from the inbox messages in [START, END), plus dedicated-socket output."
  (let ((output (make-string-output-stream)) (values '()) (entry nil) (aborted nil) (reason nil))
    (loop for i from start below end
          for message = (aref (repl-channel-inbox channel) i)
          for kind = (and (consp message) (symbol-name-of (first message)))
          do (alexandria:switch (kind :test #'equal)
               ("WRITE-STRING" (write-string (second message) output))
               ("WRITE-VALUES"
                ;; (presentation entry-index copy-string): numbers are presented as
                ;; "3 (2 bits, #x3, …)"; keep the plain number
                (loop for (printed index copy) in (second message)
                      for text = (if (stringp printed) printed (wire-name-string printed))
                      do (setf entry (or entry index))
                         (push (if (and (stringp copy)
                                        (> (length text) (+ (length copy) 1))
                                        (string= copy text :end2 (length copy))
                                        (string= " (" text :start2 (length copy) :end2 (+ 2 (length copy))))
                                   copy
                                   text)
                               values)))
               ("EVALUATION-ABORTED" (setf aborted t reason (second message)))))
    (write-string (drain-channel-output channel :timeout timeout) output)
    (make-instance 'eval-result :output (get-output-stream-string output) :values (nreverse values)
                                :entry entry :aborted aborted :reason reason)))

(defmethod repl-open-channel ((conn swank-family-connection) &key package)
  (require-capability conn :channels 'repl-open-channel)
  (let* ((remote-id (bt2:with-lock-held ((wire-lock conn)) (incf (wire-next-channel-id conn))))
         (channel (make-instance 'repl-channel :connection conn :remote-id remote-id)))
    (bt2:with-lock-held ((wire-lock conn))
      (setf (gethash remote-id (wire-channels conn)) channel))
    (let ((value (wire-call conn (rpc conn :create-mrepl remote-id))))
      (unless (and (consp value) (integerp (first value)))
        (error 'repl-remote-error :reason (format nil "could not create a channel: ~A" value)))
      (setf (repl-channel-id channel) (first value)
            (repl-channel-thread channel) (second value)))
    (multiple-value-bind (status index) (channel-wait channel 0 :timeout 30)
      (when (eq status :timeout)
        (error 'repl-timeout :seconds 30 :request :open-channel))
      (setf (repl-channel-cursor channel) (1+ index)))
    (drain-channel-output channel)          ; the banner
    (when package
      (repl-channel-eval channel (in-package-form package)))
    channel))

(defun channel-settle (channel &key (timeout 5))
  "Wait until the channel's thread is past the drain that follows a debugger
abort. Slynk's ABORT sends the channel's prompt and only then drops the input
already queued for the channel (mode :DROP), so input sent on that prompt can
be lost. A request in the channel's own thread runs during the drain or after
it: ask for the mode until it is no longer :DROP. A backend without the
:CHANNEL-MODE operation skips this."
  (let ((conn (repl-channel-connection channel)))
    (when (handler-case (and (rpc-symbol conn :channel-mode) (rpc-symbol conn :find-channel))
            (repl-protocol-error () nil))
      (let ((form (list (rpc-symbol conn :channel-mode)
                        (list (rpc-symbol conn :find-channel) (repl-channel-id channel))))
            (deadline (deadline-after timeout)))
        (loop
          (multiple-value-bind (status value)
              (handler-case (wire-rex conn form :thread (repl-channel-thread channel) :timeout timeout)
                (repl-timeout () (values :timeout nil)))
            (when (or (not (and (eq status :ok) (wire-symbol= value "DROP")))
                      (>= (get-internal-real-time) deadline))
              (return))))))))

(defmethod repl-channel-eval ((channel repl-channel) string &key (timeout *repl-timeout*))
  (when (repl-channel-closed-p channel)
    (error 'repl-connection-error :message "channel is closed"))
  (let ((conn (repl-channel-connection channel)))
    ;; an evaluation that entered the debugger closes with a prompt after its restart
    (when (repl-channel-recovering channel)
      (multiple-value-bind (status index) (channel-wait channel (repl-channel-cursor channel) :timeout 5)
        (when (eq status :prompt)
          (setf (repl-channel-cursor channel) (1+ index))))
      (channel-settle channel)
      (setf (repl-channel-recovering channel) nil))
    (let ((start (repl-channel-cursor channel))
          (serial (bt2:with-lock-held ((wire-lock conn)) (wire-debug-serial conn))))
      (wire-send conn (list :emacs-channel-send (repl-channel-id channel) (list :process string)))
      (loop
        (multiple-value-bind (status value) (channel-wait channel start :timeout timeout :serial serial)
          (ecase status
            (:prompt
             (setf (repl-channel-cursor channel) (1+ value))
             (return (channel-result channel start value timeout)))
            (:debug
             (setf (repl-channel-recovering channel) t)
             (return value))
            (:timeout
             (restart-case (error 'repl-timeout :seconds timeout :request :channel-eval)
               (keep-waiting () :report "Keep waiting for the channel" nil)
               (interrupt ()
                 :report "Interrupt the channel's thread"
                 (wire-send conn (list :emacs-interrupt (repl-channel-thread channel))))))))))))

(defmethod repl-channel-inspect ((channel repl-channel) entry &optional (index 0))
  (let* ((conn (repl-channel-connection channel))
         ;; mrepl functions must run in the channel's own thread
         (value (multiple-value-bind (status value)
                    (wire-rex conn (rpc conn :inspect-entry (repl-channel-remote-id channel) entry index)
                              :thread (repl-channel-thread channel))
                  (ecase status
                    ((:ok :debug) value)
                    (:abort (error 'repl-remote-error :reason value))))))
    (if (typep value 'debugger-state) value (parse-inspector value))))

(defun await-channel-output-end (channel &optional (seconds 1))
  "Wait until the image has closed CHANNEL's output socket. It does so when it
tears the channel down; Slynk cannot tear down two at once (#100)."
  (let ((conn (repl-channel-connection channel)) (deadline (deadline-after seconds)))
    (bt2:with-lock-held ((wire-lock conn))
      (loop while (and (repl-channel-output-socket channel)
                       (not (wire-closed conn))
                       (< (get-internal-real-time) deadline))
            do (bt2:condition-wait (wire-cv conn) (wire-lock conn) :timeout 0.05)))))

(defmethod repl-close-channel ((channel repl-channel))
  (let ((conn (repl-channel-connection channel)))
    (unless (repl-channel-closed-p channel)
      (setf (repl-channel-closed-p channel) t)
      (ignoring-wire-errors (conn "channel teardown")
        (wire-send conn (list :emacs-channel-send (repl-channel-id channel) (list :teardown)))
        (await-channel-output-end channel))
      (bt2:with-lock-held ((wire-lock conn))
        (remhash (repl-channel-remote-id channel) (wire-channels conn)))
      ;; shut down only: the output thread is blocked reading and closes it
      (let ((socket (repl-channel-output-socket channel)))
        (when socket
          (ignoring-wire-errors (conn "channel output shutdown") (usocket:socket-shutdown socket :io)))))
    t))

;;; Capabilities

(defparameter *swank-family-capabilities*
  '(:eval :output :interrupt :eval-context :namespaces
    :load-unit :reload-unit
    :compile-string :compile-file :compiler-notes
    :redefine-function :redefine-class-in-place :patch-live-frame
    :break-on-error :backtrace :frame-locals :frame-source :eval-in-frame :step
    :restarts :restart-arguments :restart-frame :return-from-frame
    :inspect :inspect-actions :inspect-frame-var :inspect-condition
    :describe :documentation :arglist :completions :apropos :find-definitions
    :xref :macroexpand
    :trace-function
    :threads :kill-thread :image-events :save-image :close-listener))

(defparameter *stepping-implementations* '("SBCL" "Miser")
  "Images whose Swank / Slynk backend steps (SLDB-STEP-INTO and the rest). In
the others STEP is the image's own terminal stepper: it waits on a terminal
nobody answers (#53).")

(defparameter *image-frame-gaps*
  '(("ECL"
     (:eval-in-frame . "ECL's Swank / Slynk backend evaluates with SI:EVAL-WITH-ENV in the frame's environment, which dies with a segmentation violation (ECL 26.5.5); REPL-EVAL with the debugger's :THREAD sees its dynamic bindings")
     (:restart-frame . "ECL's Swank / Slynk backend has no RESTART-FRAME")
     (:return-from-frame . "ECL's Swank / Slynk backend has no RETURN-FROM-FRAME"))
    ("Armed Bear Common Lisp"
     (:eval-in-frame . "ABCL's Swank / Slynk backend has no EVAL-IN-FRAME; REPL-EVAL with the debugger's :THREAD sees its dynamic bindings")
     (:restart-frame . "ABCL's Swank / Slynk backend has no RESTART-FRAME")
     (:return-from-frame . "ABCL's Swank / Slynk backend has no RETURN-FROM-FRAME"))
    ("Clozure Common Lisp"
     (:restart-frame . "CCL's APPLY-IN-FRAME, which RESTART-FRAME needs, is not implemented on ARM64 and has bitrotted on x86-64")
     (:return-from-frame . "CCL's APPLY-IN-FRAME, which RETURN-FROM-FRAME needs, is not implemented on ARM64 and has bitrotted on x86-64")))
  "Frame operations an image's Swank / Slynk backend lacks or breaks, by
implementation type: (TYPE (CAPABILITY . REASON) …). Third-party gaps
(cl-stack-micro#9, #40): the capability is not claimed, the operation refuses.")

(defparameter *no-stepper-reason*
  "Swank and Slynk step only in SBCL and Miser; elsewhere STEP is the image's own terminal stepper, which waits on a terminal nobody answers (#53)")

(defun image-implementation (conn)
  "The image's implementation type (\"SBCL\", \"ECL\" …), asked once; NIL when
the image cannot say (closed, no server)."
  (let ((known (connection-image-implementation conn)))
    (if (eq known :unknown)
        (setf (connection-image-implementation conn)
              (and (repl-connected-p conn)
                   (handler-case (connection-info-implementation (repl-connection-info conn))
                     (repl-error (e) (log-wire-error conn "question about the image's Lisp" e)))))
        known)))

(defun save-image-gap (conn)
  "Why CONN's image cannot be saved, or NIL."
  (cond ((null (connection-process conn))
         "the image was not started by REPL-SPAWN, and a save ends its process")
        ((not (member (image-implementation conn) '("SBCL" "Clozure Common Lisp") :test #'equalp))
         "only SBCL and CCL images can be saved")
        ;; a spawned image runs on this host's system
        ((uiop:os-windows-p)
         "on Windows the image's main thread cannot be interrupted while it reads its input")))

(defmethod repl-capability-gaps ((conn swank-family-connection))
  (let ((implementation (image-implementation conn))
        (unsaved (save-image-gap conn)))
    (append (unless (member implementation *stepping-implementations* :test #'equalp)
              (list (cons :step *no-stepper-reason*)))
            (when unsaved (list (cons :save-image unsaved)))
            (cdr (assoc implementation *image-frame-gaps* :test #'equalp)))))

(defmethod repl-capabilities ((conn swank-family-connection))
  (let ((caps (if (handler-case (rpc-symbol conn :create-mrepl)
                    (repl-protocol-error () nil))
                  (append *swank-family-capabilities* '(:channels))
                  *swank-family-capabilities*))
        (gaps (repl-capability-gaps conn)))
    (remove-if (lambda (capability) (assoc capability gaps)) caps)))

;;; :CONTEXT is the package

(defmacro define-context-is-package (name &rest required)
  `(defmethod ,name :around ((conn swank-family-connection) ,@required
                             &rest keys &key context package &allow-other-keys)
     (if context
         (apply #'call-next-method conn ,@required
                :package (or package context)
                (alexandria:remove-from-plist keys :context :package))
         (call-next-method))))

(define-context-is-package repl-eval string)
(define-context-is-package repl-compile-string string)
(define-context-is-package repl-eval-in-frame frame string)
(define-context-is-package repl-inspect string)
(define-context-is-package repl-describe name)
(define-context-is-package repl-documentation name)
(define-context-is-package repl-arglist name)
(define-context-is-package repl-apropos pattern)
(define-context-is-package repl-completions prefix)
(define-context-is-package repl-macroexpand string)
(define-context-is-package repl-xref type name)
(define-context-is-package repl-find-definitions name)
(define-context-is-package repl-open-channel)
(define-context-is-package repl-trace spec)
(define-context-is-package repl-untrace spec)

;;; Trace: CL:TRACE in the image; entries go to the output

(defun trace-names (conn form package)
  (let ((r (repl-eval conn (format nil "(cl:dolist (n ~A) (cl:prin1 n) (cl:terpri))" form)
                      :package package)))
    (if (typep r 'eval-result)
        (remove "" (uiop:split-string (eval-result-output r) :separator '(#\Newline))
                :test #'string=)
        r)))

(defmethod repl-trace ((conn swank-family-connection) spec &key package)
  (when (eq spec :all) (error 'repl-not-supported :operation :trace-all))
  (trace-names conn (format nil "(cl:trace ~A)" spec) package))

(defmethod repl-untrace ((conn swank-family-connection) spec &key package)
  (trace-names conn (if (eq spec :all) "(cl:untrace)" (format nil "(cl:progn (cl:untrace ~A) '(~A))" spec spec))
               package))
