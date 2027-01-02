(in-package #:repl-protocol)

;;; Spawning an image: run COMMAND with --eval forms that load a server and
;;; write its port to a file, then wait for the file. Needs a PROCESS-PROTOCOL
;;; backend (e.g. process-backend-uiop) to be active.

(defparameter *default-image-command* '("ros" "+Q" "run" "--")
  "Command prefix for a fresh image; arguments after it go to the Lisp.
+Q keeps Roswell's Quicklisp out: servers load with ASDF, from the directories
this image's own registry finds them in (SYSTEM-REGISTRY-FORM). When this
Lisp runs under Roswell, IMAGE-COMMAND adds `-L <impl>` (ROSWELL-IMPL), so the
image is the same Lisp as this one.")

(defun current-lisp-command ()
  "Command that starts this Lisp again without init files (SBCL: its runtime
and core; CCL: its kernel and heap image; ECL: its binary; Miser: its
executable, which reads no init file outside its REPL). NIL when the
implementation is not supported (ABCL). The child gets no Quicklisp: servers
load with ASDF (see SYSTEM-REGISTRY-FORM)."
  #+sbcl
  (list (uiop:native-namestring sb-ext:*runtime-pathname*)
        "--core" (uiop:native-namestring sb-ext:*core-pathname*)
        "--noinform" "--no-sysinit" "--no-userinit")
  #+ccl
  (list (uiop:native-namestring (ccl::kernel-path))
        "--image-name" (uiop:native-namestring ccl::*heap-image-name*)
        "--no-init" "--quiet")
  #+ecl
  (list (si:argv 0) "--norc")
  #+miser
  (list (uiop:native-namestring (miser-sys:executable-pathname)))
  #-(or sbcl ccl ecl miser) nil)

(defun lisp-family (name)
  "Implementation family of a Roswell impl NAME (\"ccl-bin/1.14\" → \"ccl\")."
  (let* ((base (subseq name 0 (or (position #\/ name) (length name))))
         (end (search "-bin" base :from-end t)))
    (string-downcase (if (and end (= end (- (length base) 4))) (subseq base 0 end) base))))

(defun this-lisp-family ()
  "This Lisp's family as Roswell names it, or NIL."
  #+sbcl "sbcl" #+ccl "ccl" #+ecl "ecl" #+abcl "abcl" #+clisp "clisp"
  #+allegro "allegro" #+cmucl "cmu" #+miser "miser"
  #-(or sbcl ccl ecl abcl clisp allegro cmucl miser) nil)

(defun roswell-impl (&optional (opts (uiop:getenv "ROS_OPTS")))
  "The Roswell impl this Lisp runs as (\"ccl-bin/1.14\"), from OPTS (Roswell's
ROS_OPTS), or NIL: not under Roswell, or OPTS names another family (inherited
from a parent)."
  (let* ((key "(\"impl\"\"")
         (start (and opts (search key opts)))
         (from (and start (+ start (length key))))
         (end (and from (position #\" opts :start from)))
         (impl (and end (subseq opts from end))))
    (and impl (plusp (length impl))
         (equal (lisp-family impl) (this-lisp-family))
         impl)))

(defparameter *lisp-program-families*
  '(("sbcl" . "sbcl") ("ecl" . "ecl") ("abcl" . "abcl") ("clisp" . "clisp")
    ("miser" . "miser")
    ("ccl" . "ccl") ("ccl64" . "ccl") ("armcl" . "ccl") ("darm64cl" . "ccl")
    ("dx86cl" . "ccl") ("dx86cl64" . "ccl") ("lx86cl" . "ccl") ("lx86cl64" . "ccl")
    ("wx86cl" . "ccl") ("wx86cl64" . "ccl")
    ("alisp" . "allegro") ("mlisp" . "allegro"))
  "Program names (no directory or type) of Lisps and their families as Roswell
names them (LISP-FAMILY): PROGRAM-LISP-FAMILY's table.")

(defun program-lisp-family (program)
  "Family of the Lisp PROGRAM (a name or path) is, from its name (\"/x/dx86cl64\"
-> \"ccl\"), or NIL: a program that names no Lisp (`ros`, a wrapper script)."
  (and (stringp program)
       (let ((name (pathname-name (uiop:parse-native-namestring program))))
         (and name (cdr (assoc name *lisp-program-families* :test #'string-equal))))))

(defun cl-repo-program-p (program)
  "True when PROGRAM (a name or path) is the cl-repo CLI."
  (and (stringp program)
       (string-equal (pathname-name (uiop:parse-native-namestring program)) "cl-repo")))

(defun command-lisp-program (command)
  "The tail of COMMAND that starts at the program it runs: COMMAND, or for
`cl-repo run -- <program> ...` the part after `--`."
  (if (cl-repo-program-p (first command))
      (rest (member "--" command :test #'equal))
      command))

(defun command-lisp-family (command)
  "Family of the Lisp COMMAND runs: the `-L`/`--lisp` argument when given, else
the family its program names (PROGRAM-LISP-FAMILY, after `cl-repo run --`),
else NIL (`ros` with no -L, an unknown program): never this Lisp's, which
says nothing about the program (#75)."
  (let ((tail (or (member "-L" command :test #'equal)
                  (member "--lisp" command :test #'equal))))
    (if (and tail (second tail))
        (lisp-family (second tail))
        (program-lisp-family (first (command-lisp-program command))))))

(defun names-lisp-p (command)
  "True when COMMAND picks its Lisp itself (a `-L` / `--lisp` argument)."
  (and (or (member "-L" command :test #'equal)
           (member "--lisp" command :test #'equal))
       t))

(defun roswell-program-p (program)
  "True when PROGRAM (a name or path) is Roswell's `ros`."
  (and (stringp program)
       (string-equal (pathname-name (uiop:parse-native-namestring program)) "ros")))

(defun with-roswell-impl (command &optional (impl (roswell-impl)))
  "COMMAND (the default) with `-L IMPL` after the program when the program is
Roswell and this Lisp runs under Roswell as IMPL (ROSWELL-IMPL), so the image
is this same Lisp. A command that names its own Lisp (NAMES-LISP-P) is kept:
a second `-L` ran that Lisp with this one's options (#58)."
  (if (and impl (roswell-program-p (first command)) (not (names-lisp-p command)))
      (list* (first command) "-L" impl (rest command))
      command))

(defparameter *roswell-environment-variables* '("SBCL_HOME" "CMUCLLIB" "CCL_DEFAULT_DIRECTORY")
  "Variables Roswell sets (or clears) for the Lisp it runs, besides ROS_OPTS
(roswell src/cmd-run*.c). A Roswell child sets them again for its own Lisp;
inherited, they point at this one's (SBCL_HOME: another SBCL's core).")

(defun runs-roswell-p (command)
  "True when COMMAND runs `ros`: as its program, or after `--` (`cl-repo run --
ros …`)."
  (or (roswell-program-p (first command))
      (roswell-program-p (second (member "--" command :test #'equal)))))

(defun image-environment (command env)
  "The :ENV for a spawned image running COMMAND: ROS_OPTS unset (it describes
this Lisp's Roswell run, not the child's), and, when COMMAND runs Roswell,
*ROSWELL-ENVIRONMENT-VARIABLES* too; then ENV, which wins (#58)."
  (append (mapcar (lambda (name) (cons name nil))
                  (cons "ROS_OPTS" (and (runs-roswell-p command) *roswell-environment-variables*)))
          env))

(defun eval-arguments (forms)
  (loop for f in forms append (list "--eval" f)))

(defun system-directories (names)
  "Native namestrings of the source directories of systems NAMES as this image's
ASDF registry finds them (e.g. a cl-repo install tree), skipping the ones it
does not find. Only the .asd files are read: nothing is loaded."
  (remove-duplicates
   (loop for name in names
         for system = (asdf:find-system name nil)
         for dir = (and system (asdf:system-source-directory system))
         when dir collect (uiop:native-namestring dir))
   :test #'string=))

(defun system-registry-form (names)
  "--eval form (a string) that puts the directories where this image finds
systems NAMES in front of the child's own ASDF source registry, so the child
loads them with ASDF:LOAD-SYSTEM from the same cl-repo install tree. The
child's registry (a `cl-repo run` form, CL_SOURCE_REGISTRY, the defaults) is
kept after them. NIL when this image finds none of NAMES."
  (let ((dirs (system-directories names)))
    (when dirs
      (format nil "(let ((p asdf/source-registry:*source-registry-parameter*)) (asdf:initialize-source-registry (append '(:source-registry~{ (:directory ~A)~}) (if (and (consp p) (eq (first p) :source-registry)) (rest p) '(:inherit-configuration)))))"
              ;; SBCL namestrings are base-strings: plain syntax for any Lisp (#54)
              (mapcar #'wire-form-string dirs)))))

(defun miser-floor-form (server symbols)
  "--eval form (a string) that, on Miser, stops with an error naming the Miser
SERVER needs when MISER-EXT does not export one of SYMBOLS (names). Elsewhere
it does nothing."
  (format nil "(let ((p (find-package \"MISER-EXT\"))) (when p (let ((missing (remove-if (lambda (n) (eq :external (nth-value 1 (find-symbol n p)))) '~A))) (when missing (error \"~A on Miser needs Miser 0.4.0 or later: this Miser (~~A) does not export ~~{MISER-EXT:~~A~~^, ~~}.\" (lisp-implementation-version) missing)))))"
          (wire-form-string symbols) server))

(defun server-loader-forms (server port-file &key (systems (list server)) miser-symbols)
  "--eval forms that load SERVER (\"slynk\", the name of its system and package) with
ASDF and start it, writing its port to PORT-FILE. SYSTEMS are loaded in order.
The server resolves from the directory this image finds it in (the cl-repo
install tree), else from the child's own registry; never from Quicklisp. An image
that has the server (REPL-SAVE-IMAGE wrote it) keeps the registry it was saved with.
MISER-SYMBOLS: see MISER-FLOOR-FORM."
  (let ((registry (system-registry-form (list server)))
        (package (wire-form-string (string-upcase server))))
    (append (list "(require :asdf)")
            (when registry (list (format nil "(unless (find-package ~A) ~A)" package registry)))
            (when miser-symbols (list (miser-floor-form (string-capitalize server) miser-symbols)))
            (loop for system in systems
                  collect (format nil "(asdf:load-system ~A)" (wire-form-string system)))
            (list (format nil "(funcall (intern \"START-SERVER\" ~A) ~A :dont-close t)"
                          package (wire-form-string port-file))))))

(defun with-runtime-options (command)
  "COMMAND with the option the Lisp it runs (COMMAND-LISP-FAMILY) needs to host a
server, when it has none yet.
SBCL: --noinform. A `-L`/`--lisp` command gets it at the end (Roswell passes it
after its own options); a bare SBCL program right after the program, since
runtime options come before toplevel ones. SBCL without it only prints its
banner to the log.
Miser: --interactive, at the end. Without it Miser runs its options and exits,
so the server would be gone as soon as it had written its port (#83).
Any other or unknown Lisp: unchanged (CCL and ECL reject --noinform)."
  (let ((family (command-lisp-family command)))
    (cond ((equal family "miser")
           (if (or (member "--interactive" command :test #'equal)
                   (member "-i" command :test #'equal))
               command
               (append command (list "--interactive"))))
          ((or (not (equal family "sbcl"))
               (member "--noinform" command :test #'equal))
           command)
          ((names-lisp-p command) (append command (list "--noinform")))
          (t (let ((after (rest (command-lisp-program command))))
               (append (ldiff command after) (list "--noinform") after))))))

(defun image-command (command forms)
  "Argument list for COMMAND running FORMS. When COMMAND is the default (Roswell),
it runs this same Lisp (WITH-ROSWELL-IMPL); when Roswell is not on PATH, the
image is this Lisp's own runtime instead. Either way the Lisp gets the option
it needs to host a server (WITH-RUNTIME-OPTIONS)."
  (multiple-value-bind (program found) (find-program (first command))
    (let* ((default (equal command *default-image-command*))
           (prefix (and (not found) default (current-lisp-command)))
           (command (if (and found default) (with-roswell-impl command) command)))
      (append (with-runtime-options (or prefix (cons program (rest command))))
              (eval-arguments forms)))))

(defparameter *cl-repo-program* "cl-repo"
  "The cl-repo CLI that PROJECT-IMAGE-COMMAND runs an image through.")

(defun cl-repo-project-p (directory)
  "True when DIRECTORY holds an .asd file at its top: a project `cl-repo run`
can start an image for."
  (and directory
       (uiop:directory-exists-p directory)
       (uiop:directory-files (uiop:ensure-directory-pathname directory) "*.asd")
       t))

(defun project-image-command (directory &key (command *default-image-command*)
                                          (cl-repo (multiple-value-bind (path found)
                                                       (find-program *cl-repo-program*)
                                                     (and found path))))
  "The command a spawned image for project DIRECTORY runs. When DIRECTORY is a
cl-repo project (CL-REPO-PROJECT-P) and CL-REPO (the CLI's path, found on PATH
by default) is given, COMMAND runs as `cl-repo run -- COMMAND`: cl-repo syncs
the project and starts the image with its source registry (the checkout and
the systems `cl-repo sync` installed) and cl-repo's fasl root, as `cl-repo
test` sees them. Without it the child's registry has neither the project nor
its OCI dependencies, and (asdf:load-system \"<project>\") enters the
debugger with MISSING-COMPONENT. When COMMAND is the default, the inner
command runs this same Lisp: `ros -L <impl>` under Roswell
(WITH-ROSWELL-IMPL), this Lisp's own runtime when Roswell is not on PATH
(IMAGE-COMMAND's fallback). A cl-repo found as a .cmd/.bat script is not used
(cmd.exe would re-parse the --eval forms); neither is one when DIRECTORY is
not a project. Otherwise → COMMAND."
  (if (and cl-repo
           (not (member (pathname-type (uiop:parse-native-namestring cl-repo))
                        '("cmd" "bat") :test #'equalp))
           (cl-repo-project-p directory))
      (let* ((default (equal command *default-image-command*))
             (ros (nth-value 1 (find-program (first command))))
             (inner (cond ((not default) command)
                          (ros (with-roswell-impl command))
                          (t (or (current-lisp-command) command)))))
        (append (list cl-repo "run" "--") inner))
      command))

(defun file-tail (path &optional (max 4000))
  (when (and path (probe-file path))
    (let ((text (handler-case (alexandria:read-file-into-string path :external-format :utf-8)
                  (stream-error () ""))))
      (subseq text (max 0 (- (length text) max))))))

(defun read-port-file (path)
  (when (probe-file path)
    (let ((text (handler-case (alexandria:read-file-into-string path)
                  (stream-error () ""))))
      (parse-integer text :junk-allowed t))))

(defparameter *startup-debugger-hook-form*
  "(setf *debugger-hook* (lambda (c h) (declare (ignore h)) (ignore-errors (format *error-output* \"~&;; repl spawn: startup failed: ~A~%\" c) (let ((bt (and (find-package \"UIOP\") (find-symbol \"PRINT-BACKTRACE\" \"UIOP\")))) (when bt (funcall bt :stream *error-output* :count 25))) (finish-output *error-output*)) (let ((quit (and (find-package \"UIOP\") (find-symbol \"QUIT\" \"UIOP\")))) (if quit (funcall quit 1) #+sbcl (sb-ext:exit :code 1 :abort t) #-sbcl (abort)))))"
  "--eval form run before the server forms: an error while loading or starting
the server prints it and its backtrace (UIOP's, once ASDF is loaded: #51)
and exits the image, so SPAWN-IMAGE reports it at once (with the log tail)
instead of the child idling in the debugger until TIMEOUT.")

(defun startup-forms (forms)
  "FORMS between the fail-fast debugger hook and a form that removes it again:
once the server runs, its own threads handle errors (Swank/Slynk bind their
own debugger hooks)."
  (append (list *startup-debugger-hook-form*) forms (list "(setf *debugger-hook* nil)")))

(defvar *tty-stop-lock* (bt:make-lock "repl-protocol tty stops")
  "Serializes CALL-IGNORING-TTY-STOPS: the signal dispositions are process-wide.")

(defun tty-stop-signals ()
  "Return the terminal stop signals supported by this runtime."
  (when (process-protocol:signals-supported-p)
    (intersection '(:ttin :ttou) (process-protocol:valid-signals))))

(defun call-ignoring-tty-stops (thunk)
  "Ignore terminal stops during launch so background images inherit that
disposition across exec. Restore the parent's handlers even if launch fails."
  (let ((signals (tty-stop-signals)))
    (unless signals
      (return-from call-ignoring-tty-stops (funcall thunk)))
    (bt:with-lock-held (*tty-stop-lock*)
      (let ((previous (mapcar #'process-protocol:get-signal signals)))
        (unwind-protect
             (progn
               (dolist (signal signals)
                 (process-protocol:set-signal signal :ignore))
               (funcall thunk))
          (mapc #'process-protocol:set-signal signals previous))))))

(defun plain-string (string)
  "STRING as a string of CHARACTER. SBCL namestrings are base-strings, which
it prints readably as #A((n) BASE-CHAR . \"…\"): other Lisps cannot read
that (#54)."
  (coerce string '(simple-array character (*))))

(defun launch-with-process-protocol (argv &key output directory env)
  "The default *IMAGE-LAUNCHER*: a child of this process, output and error output in the
file OUTPUT."
  (process-protocol:launch
   argv :output output :error :output :directory directory :env env
   ;; KILL-IMAGE must also reach a launcher's child.
   :process-group (not (null (process-protocol:supports-p :process-group)))))

(defvar *image-launcher* 'launch-with-process-protocol
  "Who starts the process of an image (REPL-SPAWN of the Swank family). A function of the
argv, a list of strings, and the keywords OUTPUT (the log file of the image), DIRECTORY and
ENV (as PROCESS-PROTOCOL:LAUNCH takes it). It returns at once with a handle that has
methods on PROCESS-PROTOCOL's PROCESS-ALIVE-P, PROCESS-PID and PROCESS-KILL; killing takes
the descendants too. An error in it is a REPL-SPAWN-ERROR with that cause.

Bind it around REPL-SPAWN when something else owns the processes, such as a supervisor. A
launcher that keeps the output elsewhere leaves OUTPUT out: REPL-SPAWN-ERROR-LOG is NIL then.
REPL-DISCONNECT :KILL T stops the process through the handle.")

(defun launch-image-process (command forms log-file directory env)
  (let ((cmd (image-command command (startup-forms forms))))
    (handler-case
        (call-ignoring-tty-stops
         (lambda ()
           (funcall *image-launcher* cmd :output log-file :directory directory
                                         :env (image-environment cmd env))))
      (error (cause)
        (error 'repl-spawn-error :message (format nil "cannot run ~{~A~^ ~}" command)
                                 :cause cause)))))

(defun spawn-image (forms-function &key (command *default-image-command*) directory env (timeout 180))
  "Launch an image. FORMS-FUNCTION gets the port-file namestring and returns the
--eval forms (strings) that start a server writing its port there. The image
starts with SIGTTIN and SIGTTOU ignored (CALL-IGNORING-TTY-STOPS).
→ (values port process-handle log-path): the caller stops the process and deletes
the log (SPAWN-CONNECTION and REPL-DISCONNECT :KILL do). Any other exit, an
unwind through it too, leaves no process and no file."
  (let* ((stamp (random-token))
         (dir (uiop:temporary-directory))
         (port-file (merge-pathnames (format nil "repl-~A.port" stamp) dir))
         (log-file (merge-pathnames (format nil "repl-~A.log" stamp) dir))
         (forms (funcall forms-function (plain-string (namestring port-file))))
         (process nil)
         (port nil))
    (unwind-protect
         (let ((start (get-internal-real-time)) (deadline (deadline-after timeout)))
           (setf process (launch-image-process command forms log-file directory env))
           (wire-log :debug nil "image started" :command (format nil "~{~A~^ ~}" command)
                     :pid (process-protocol:pid process) :log (namestring log-file))
           (loop
             (setf port (read-port-file port-file))
             (when port
               (wire-log :debug nil "image serves" :pid (process-protocol:pid process) :port port
                         :ms (round (* 1000 (- (get-internal-real-time) start))
                                    internal-time-units-per-second))
               (return (values port process log-file)))
             (unless (process-protocol:alive-p process)
               (error 'repl-spawn-error :message "the image exited before starting its server"
                                        :log (file-tail log-file)))
             (when (> (get-internal-real-time) deadline)
               (error 'repl-spawn-error :message (format nil "no server port after ~D s" timeout)
                                        :log (file-tail log-file)))
             (sleep 0.1)))
      (unless port (discard-image process log-file))
      (delete-file-quietly port-file))))

(defun spawn-connection (forms-function connect &rest options &key command directory env timeout)
  "SPAWN-IMAGE with OPTIONS, then CONNECT, a function of the port that returns a
connection. The connection gets the process and the log (CONNECTION-PROCESS,
CONNECTION-LOG-FILE). When CONNECT does not return, the image is stopped."
  (declare (ignore command directory env timeout))
  (multiple-value-bind (port process log-file) (apply #'spawn-image forms-function options)
    (let ((conn nil))
      (unwind-protect
           (progn
             (setf conn (funcall connect port)
                   (connection-process conn) process
                   (connection-log-file conn) log-file)
             conn)
        (unless conn (discard-image process log-file))))))
