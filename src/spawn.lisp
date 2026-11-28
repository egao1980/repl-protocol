(in-package #:repl-protocol)

;;; Spawning an image: run COMMAND with --eval forms that load a server and
;;; write its port to a file, then wait for the file. Needs a PROCESS-PROTOCOL
;;; backend (e.g. process-backend-uiop) to be active.

(defparameter *default-image-command* '("ros" "+Q" "run" "--")
  "Command prefix for a fresh image; arguments after it go to SBCL.
+Q keeps Roswell's Quicklisp out: servers load with ASDF, from the directories
this image's own registry finds them in (SYSTEM-REGISTRY-FORM).")

(defun find-program (name)
  "Full path of program NAME found on PATH, or NAME itself when it has a
directory part or is not found; the second value is true when it was found.
On Windows the .exe/.cmd/.bat/.com extensions are tried too: CreateProcess
does not search for them."
  (if (or (find #\/ name) (find #\\ name))
      (values name (and (uiop:file-exists-p name) t))
      (let* ((windows (uiop:os-windows-p))
             (separator (if windows #\; #\:))
             (extensions (if (and windows (not (pathname-type name)))
                             '("" ".exe" ".cmd" ".bat" ".com")
                             '(""))))
        (loop for dir in (uiop:split-string (or (uiop:getenv "PATH") "") :separator (list separator))
              when (plusp (length dir))
                do (loop for ext in extensions
                         for candidate = (uiop:merge-pathnames*
                                          (uiop:parse-native-namestring (concatenate 'string name ext))
                                          (uiop:ensure-directory-pathname (uiop:parse-native-namestring dir)))
                         when (uiop:file-exists-p candidate)
                           do (return-from find-program (values (uiop:native-namestring candidate) t))))
        (values name nil))))

(defun current-lisp-command ()
  "Command that starts this Lisp again (SBCL: its runtime and core, without
init files). NIL when the implementation is not supported. The child gets no
Quicklisp: servers load with ASDF (see SYSTEM-REGISTRY-FORM)."
  #+sbcl
  (list (uiop:native-namestring sb-ext:*runtime-pathname*)
        "--core" (uiop:native-namestring sb-ext:*core-pathname*)
        "--noinform" "--no-sysinit" "--no-userinit")
  #-sbcl nil)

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
      (format nil "(let ((p asdf/source-registry:*source-registry-parameter*)) (asdf:initialize-source-registry (append '(:source-registry~{ (:directory ~S)~}) (if (and (consp p) (eq (first p) :source-registry)) (rest p) '(:inherit-configuration)))))"
              dirs))))

(defun image-command (command forms)
  "Argument list for COMMAND running FORMS. When COMMAND is the default (Roswell)
and Roswell is not on PATH, the image is this Lisp's own runtime instead."
  (multiple-value-bind (program found) (find-program (first command))
    (let ((prefix (and (not found) (equal command *default-image-command*) (current-lisp-command))))
      (if prefix
          (append prefix (eval-arguments forms))
          (append (cons program (rest command))
                  ;; once given (a `cl-repo run -- <this Lisp>` prefix), a
                  ;; second --noinform after the toplevel options is fatal
                  (unless (member "--noinform" command :test #'equal) (list "--noinform"))
                  (eval-arguments forms))))))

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
debugger with MISSING-COMPONENT. When COMMAND is the default and Roswell is
not on PATH, the inner command is this Lisp's own runtime (IMAGE-COMMAND's
fallback). A cl-repo found as a .cmd/.bat script is not used (cmd.exe would
re-parse the --eval forms); neither is one when DIRECTORY is not a project.
Otherwise → COMMAND."
  (if (and cl-repo
           (not (member (pathname-type (uiop:parse-native-namestring cl-repo))
                        '("cmd" "bat") :test #'equalp))
           (cl-repo-project-p directory))
      (let ((inner (or (and (equal command *default-image-command*)
                            (not (nth-value 1 (find-program (first command))))
                            (current-lisp-command))
                       command)))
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
  "(setf *debugger-hook* (lambda (c h) (declare (ignore h)) (ignore-errors (format *error-output* \"~&;; repl spawn: startup failed: ~A~%\" c) (finish-output *error-output*)) (let ((quit (and (find-package \"UIOP\") (find-symbol \"QUIT\" \"UIOP\")))) (if quit (funcall quit 1) #+sbcl (sb-ext:exit :code 1 :abort t) #-sbcl (abort)))))"
  "--eval form run before the server forms: an error while loading or starting
the server prints it and exits the image, so SPAWN-IMAGE reports it at once
(with the log tail) instead of the child idling in the debugger until TIMEOUT.")

(defun startup-forms (forms)
  "FORMS between the fail-fast debugger hook and a form that removes it again:
once the server runs, its own threads handle errors (Swank/Slynk bind their
own debugger hooks)."
  (append (list *startup-debugger-hook-form*) forms (list "(setf *debugger-hook* nil)")))

(defvar *tty-stop-lock* (bt:make-lock "repl-protocol tty stops")
  "Serializes CALL-IGNORING-TTY-STOPS: the signal dispositions are process-wide.")

(defun call-ignoring-tty-stops (thunk)
  "0.2.10 (lisp-mcp#37): call THUNK (which launches a process) with SIGTTIN and
SIGTTOU ignored, then restore their default action. A child inherits ignored
dispositions across exec, so a spawned image, which runs in a background
process group on the host's terminal, gets EIO from a tty read and writes or
sets the terminal modes instead of being stopped with its whole group (state
T: the image and the launcher hung until killed). SBCL on Unix; elsewhere
THUNK is just called."
  #+(and sbcl unix)
  (bt:with-lock-held (*tty-stop-lock*)
    (sb-sys:enable-interrupt sb-unix:sigttin :ignore)
    (sb-sys:enable-interrupt sb-unix:sigttou :ignore)
    (unwind-protect (funcall thunk)
      (sb-sys:enable-interrupt sb-unix:sigttin :default)
      (sb-sys:enable-interrupt sb-unix:sigttou :default)))
  #-(and sbcl unix)
  (funcall thunk))

(defun spawn-image (forms-function &key (command *default-image-command*) directory env (timeout 180))
  "Launch an image. FORMS-FUNCTION gets the port-file namestring and returns the
--eval forms (strings) that start a server writing its port there. The image
starts with SIGTTIN and SIGTTOU ignored (CALL-IGNORING-TTY-STOPS).
→ (values port process-handle log-path)."
  (let* ((stamp (format nil "~36R" (random (expt 36 8) (make-random-state t))))
         (dir (uiop:temporary-directory))
         (port-file (merge-pathnames (format nil "repl-~A.port" stamp) dir))
         (log-file (merge-pathnames (format nil "repl-~A.log" stamp) dir))
         (cmd (image-command command (startup-forms (funcall forms-function (namestring port-file)))))
         (process (handler-case
                      (call-ignoring-tty-stops
                       (lambda ()
                         (process-protocol:launch cmd :output log-file :error :output
                                                      :directory directory :env env
                                                  ;; so KILL-IMAGE reaches an image a
                                                  ;; launcher (ros.exe) runs as its child
                                                      :process-group (and (process-protocol:supports-p :process-group) t))))
                    ;; SBCL's RUN-PROGRAM signals a SIMPLE-ERROR for a missing program
                    ((or process-protocol:process-error file-error simple-error) (e)
                      (error 'repl-spawn-error :message (format nil "cannot run ~{~A~^ ~}" command)
                                               :cause e)))))
    (let ((deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
      (loop
        (let ((port (read-port-file port-file)))
          (when port
            (uiop:delete-file-if-exists port-file)
            (return (values port process log-file))))
        (unless (process-protocol:alive-p process)
          (error 'repl-spawn-error :message "the image exited before starting its server"
                                   :log (file-tail log-file)))
        (when (> (get-internal-real-time) deadline)
          (kill-image process)
          (error 'repl-spawn-error :message (format nil "no server port after ~D s" timeout)
                                   :log (file-tail log-file)))
        (sleep 0.1)))))
