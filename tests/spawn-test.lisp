(in-package #:repl-protocol/tests)

;;; KILL-IMAGE stops the spawned image's descendants too. Roswell's ros.exe on
;;; Windows runs SBCL as its child instead of exec-ing it, so killing the
;;; direct child alone left the image running (holding its working
;;; directory). Modelled here by a launcher that runs the Lisp as its child: a
;;; marker file appears a few seconds after the port unless the kill reached
;;; the Lisp.

#+sbcl
(defun %this-lisp ()
  (list (uiop:native-namestring sb-ext:*runtime-pathname*)
        "--core" (uiop:native-namestring sb-ext:*core-pathname*)
        "--noinform" "--no-sysinit" "--no-userinit"))

#+sbcl
(defun %late-marker-form (marker)
  (format nil "(progn (sleep 4) (with-open-file (o ~S :direction :output :if-exists :supersede) (write 1 :stream o)))"
          marker))

#+sbcl
(defun %launcher-and-forms (marker)
  "→ (values command extra-forms). Unix: sh runs the Lisp as its child (not
exec), and the Lisp writes MARKER late. Windows (no sh assumed): the Lisp
launches a second Lisp that writes MARKER late (job-object descendants)."
  (if (uiop:os-windows-p)
      (values repl-protocol:*default-image-command* ; no ros: this Lisp
              (list "(require :asdf)"
                    (format nil "(uiop:launch-program (list ~{~S~^ ~} \"--non-interactive\" \"--eval\" ~S) :output nil :error-output nil)"
                            (%this-lisp) (%late-marker-form marker))))
      (values (list "sh" "-c"
                    ;; `sh` names no Lisp: IMAGE-COMMAND adds no flags after these (#75)
                    "r=$1; c=$2; shift 2; \"$r\" --core \"$c\" --noinform --no-sysinit --no-userinit \"$@\"; exit $?"
                    "sh" (uiop:native-namestring sb-ext:*runtime-pathname*)
                    (uiop:native-namestring sb-ext:*core-pathname*))
              '())))

#+sbcl
(deftest kill-image-reaches-descendants
  (let* ((repl-protocol:*default-image-command* '("no-such-ros-5a1c" "run" "--"))
         (process-protocol:*process-backend* (or process-protocol:*process-backend*
                                                 (process-backend-uiop:use-uiop-process-backend)))
         (marker (uiop:native-namestring
                  (merge-pathnames (format nil "repl-descendant-~36R.mark"
                                           (random (expt 36 8) (make-random-state t)))
                                   (uiop:temporary-directory)))))
    (unwind-protect
         (multiple-value-bind (command extra) (%launcher-and-forms marker)
           (multiple-value-bind (port process)
               (repl-protocol:spawn-image
                (lambda (port-file)
                  (append extra
                          (list (format nil "(with-open-file (o ~S :direction :output :if-exists :supersede) (write 4244 :stream o))" port-file)
                                (%late-marker-form marker)
                                "(sleep 600)")))
                :command command :timeout 60)
             (ok (= port 4244))
             (ok (null (repl-protocol:kill-image process)))
             (process-protocol:wait process :timeout 20)
             (ok (not (process-protocol:alive-p process)) "the launcher exited")
             (sleep 6)
             (ok (not (probe-file marker)) "the Lisp under the launcher was killed with it")))
      (uiop:delete-file-if-exists marker))))

;;; PROJECT-IMAGE-COMMAND: an image spawned for a cl-repo project runs under
;;; `cl-repo run --`, so its registry has the project and the systems cl-repo
;;; installed for it. Without that, (asdf:load-system "<project>") entered
;;; the debugger with MISSING-COMPONENT (cl-stack-code's spawned image on
;;; cl-stack-sample).

(defun %scratch-directory ()
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "repl-project-~36R" (random (expt 36 8) (make-random-state t)))
                               (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    dir))

(deftest project-image-command-runs-through-cl-repo
  ;; PROGRAM stands in for Roswell: any program every PATH has (Windows
  ;; outside Git Bash has no sh).
  (let* ((project (%scratch-directory))
         (plain (%scratch-directory))
         (cl-repo "/opt/cl-repo/bin/cl-repo")
         (program (if (uiop:os-windows-p) "cmd" "sh"))
         (default (list program "run" "--"))
         (repl-protocol:*default-image-command* default))
    (unwind-protect
         (progn
           (with-open-file (o (merge-pathnames "demo.asd" project) :direction :output)
             (write-string "(defsystem \"demo\")" o))
           (ok (cl-repo-project-p project))
           (ok (not (cl-repo-project-p plain)) "no .asd: not a project")
           (ok (not (cl-repo-project-p nil)))
           (ok (equal (list* cl-repo "run" "--" default)
                      (project-image-command project :cl-repo cl-repo))
               "a project: cl-repo run -- <command>")
           (ok (equal (list cl-repo "run" "--" "my-lisp" "-q")
                      (project-image-command project :cl-repo cl-repo :command '("my-lisp" "-q")))
               "an explicit command is wrapped as given")
           (ok (equal default (project-image-command plain :cl-repo cl-repo))
               "not a project: the command unchanged")
           (ok (equal default (project-image-command project :cl-repo nil))
               "no cl-repo: the command unchanged")
           (ok (equal default (project-image-command project :cl-repo "C:/bin/cl-repo.cmd"))
               "a .cmd cl-repo is not used"))
      (uiop:delete-directory-tree project :validate t :if-does-not-exist :ignore)
      (uiop:delete-directory-tree plain :validate t :if-does-not-exist :ignore))))

;;; The default image is this same Lisp: under Roswell, `ros -L <impl>` from
;;; ROS_OPTS; --noinform only for SBCL (CCL and ECL reject it).

(deftest roswell-impl-names-this-lisp
  (ok (equal "ccl" (repl-protocol::lisp-family "ccl-bin/1.14")))
  (ok (equal "ecl" (repl-protocol::lisp-family "ecl/26.5.5")))
  (ok (equal "abcl" (repl-protocol::lisp-family "abcl-bin")))
  (ok (equal "miser" (repl-protocol::lisp-family "miser/fork-1b01b16-ffi")))
  (ok (stringp (repl-protocol::this-lisp-family))
      "this Lisp has a Roswell family: an unknown host cannot name its own image (#81)")
  (let* ((family (repl-protocol::this-lisp-family))
         (impl (format nil "~A-bin/1.0" family))
         (opts (format nil "((\"verbose\"\"0\")(\"impl\"\"~A\")(\"lisp\"\"~A\"))" impl impl)))
    (ok (equal impl (repl-protocol::roswell-impl opts)) "this Lisp's impl")
    (ok (null (repl-protocol::roswell-impl "((\"impl\"\"no-such-lisp/1\"))"))
        "another family (inherited from a parent): not used")
    (ok (null (repl-protocol::roswell-impl nil)) "not under Roswell")
    (ok (equal (list "/usr/bin/ros" "-L" impl "+Q" "run" "--")
               (repl-protocol::with-roswell-impl '("/usr/bin/ros" "+Q" "run" "--") impl)))
    (ok (equal '("sh" "run" "--") (repl-protocol::with-roswell-impl '("sh" "run" "--") impl))
        "not Roswell: unchanged")))

(deftest noinform-only-for-sbcl
  (flet ((noinform-p (command)
           (member "--noinform" (repl-protocol::image-command command '("(+ 1 2)")) :test #'equal)))
    (ok (not (noinform-p '("sh" "-L" "ccl-bin" "run" "--"))) "CCL: none")
    (ok (not (noinform-p '("sh" "--lisp" "ecl" "run" "--"))) "ECL: none")
    (ok (noinform-p '("sh" "-L" "sbcl-bin/2.6.7" "run" "--")) "SBCL: one")
    (ok (not (noinform-p '("sh" "run" "--")))
        "no -L, a program that names no Lisp: none, whatever this Lisp is (#75)")))

(deftest interactive-for-miser
  ;; #83: Miser runs its options and exits unless told to stay.
  (flet ((command (command)
           (repl-protocol::image-command command '("(+ 1 2)"))))
    (ok (member "--interactive" (command '("sh" "-L" "miser/fork-1" "run" "--")) :test #'equal)
        "a Miser image stays up after its options")
    (ok (= 1 (count "--interactive" (command '("sh" "-L" "miser/1" "run" "--" "--interactive"))
                    :test #'equal))
        "not twice")
    (ok (not (member "--interactive" (command '("sh" "-L" "sbcl-bin/2.6.7" "run" "--")) :test #'equal))
        "SBCL: none")
    (ok (member "--interactive" (command '("/opt/miser/miser")) :test #'equal)
        "a bare Miser program")))

(deftest program-lisp-family-from-its-name
  (ok (equal "sbcl" (repl-protocol::program-lisp-family "sbcl")))
  (ok (equal "sbcl" (repl-protocol::program-lisp-family "/opt/homebrew/bin/sbcl")))
  (ok (equal "sbcl" (repl-protocol::program-lisp-family "C:/SBCL/sbcl.exe")))
  (ok (equal "ecl" (repl-protocol::program-lisp-family "/opt/homebrew/bin/ecl")))
  (ok (equal "ccl" (repl-protocol::program-lisp-family "ccl")))
  (ok (equal "ccl" (repl-protocol::program-lisp-family "/x/ccl-bin/1.14/darm64cl")))
  (ok (equal "ccl" (repl-protocol::program-lisp-family "/x/ccl-bin/1.14/dx86cl64")))
  (ok (equal "abcl" (repl-protocol::program-lisp-family "abcl")))
  (ok (null (repl-protocol::program-lisp-family "my-lisp")) "unknown: NIL")
  (ok (null (repl-protocol::program-lisp-family "ros")) "Roswell picks its Lisp itself")
  (ok (null (repl-protocol::program-lisp-family nil))))

(deftest bare-lisp-program-gets-its-own-flags
  ;; the program itself may come back as its path on PATH: compare the rest
  (flet ((cmd (command) (rest (repl-protocol::image-command command '("(+ 1 2)"))))
         (noinform-count (list) (count "--noinform" list :test #'equal)))
    (dolist (program '("ecl" "ccl" "dx86cl64" "abcl" "clisp" "my-lisp"))
      (ok (equal (cmd (list program)) '("--eval" "(+ 1 2)")) (format nil "~A: no --noinform" program)))
    (ok (equal (cmd '("sbcl")) '("--noinform" "--eval" "(+ 1 2)")) "sbcl: one")
    (ok (equal (cmd '("sbcl" "--non-interactive"))
               '("--noinform" "--non-interactive" "--eval" "(+ 1 2)"))
        "a runtime option: right after the program, before toplevel options")
    (ok (= 1 (noinform-count (cmd '("sbcl" "--noinform")))) "given: not twice")
    (ok (zerop (noinform-count (cmd '("/x/cl-repo" "run" "--" "ecl")))) "cl-repo run -- ecl: none")
    (ok (equal (cmd '("/x/cl-repo" "run" "--" "sbcl" "--non-interactive"))
               '("run" "--" "sbcl" "--noinform" "--non-interactive" "--eval" "(+ 1 2)"))
        "cl-repo run -- sbcl: after the inner program")
    (ok (zerop (noinform-count (cmd '("/x/cl-repo" "run" "--" "my-lisp")))) "cl-repo run -- unknown: none")))

;;; #58: a command that names its own Lisp (`ros -L ccl-bin …`) runs that
;;; Lisp, also when it is *DEFAULT-IMAGE-COMMAND* and this Lisp runs under
;;; Roswell: no second `-L <this impl>`, no SBCL-only options. The child
;;; gets none of the variables Roswell set for this Lisp.

(deftest command-with-its-own-lisp-keeps-it
  (let ((impl "sbcl-bin/system"))
    (ok (equal '("/usr/bin/ros" "-L" "ccl-bin" "+Q" "run" "--")
               (repl-protocol::with-roswell-impl '("/usr/bin/ros" "-L" "ccl-bin" "+Q" "run" "--") impl))
        "-L given: not added")
    (ok (equal '("ros" "--lisp" "ecl" "run" "--")
               (repl-protocol::with-roswell-impl '("ros" "--lisp" "ecl" "run" "--") impl))
        "--lisp given: not added")))

(deftest image-environment-drops-roswell-variables
  (flet ((unset-p (name env)
           (let ((entry (assoc name env :test #'equal)))
             (and entry (null (cdr entry))))))
    (let ((ros (repl-protocol::image-environment '("/opt/bin/ros" "-L" "ccl-bin" "+Q" "run" "--") nil)))
      (ok (unset-p "ROS_OPTS" ros) "ros child: no ROS_OPTS")
      (ok (unset-p "SBCL_HOME" ros) "ros child: no SBCL_HOME"))
    (let ((inner (repl-protocol::image-environment '("cl-repo" "run" "--" "ros" "-L" "ccl-bin" "+Q" "run" "--") nil)))
      (ok (unset-p "SBCL_HOME" inner) "ros after cl-repo run --: as ros"))
    (let ((plain (repl-protocol::image-environment '("/usr/bin/sbcl" "--core" "x.core") nil)))
      (ok (unset-p "ROS_OPTS" plain) "any child: no ROS_OPTS")
      (ok (not (assoc "SBCL_HOME" plain :test #'equal)) "not ros: SBCL_HOME kept"))
    (let ((env (repl-protocol::image-environment '("ros" "run" "--") '(("ROS_OPTS" . "x") ("A" . "b")))))
      (ok (equal "x" (cdr (assoc "ROS_OPTS" (process-protocol:merge-environment env) :test #'equal)))
          "the caller's ENV wins")
      (ok (equal "b" (cdr (assoc "A" (process-protocol:merge-environment env) :test #'equal)))))))

(defun %spawn-lisp-type (impl &key default)
  "Spawn `ros -L IMPL` (as *DEFAULT-IMAGE-COMMAND* when DEFAULT) while this
process looks like an SBCL run by Roswell (ROS_OPTS). → port: 4246 when the
image is Clozure CL."
  (let* ((process-protocol:*process-backend* (or process-protocol:*process-backend*
                                                 (process-backend-uiop:use-uiop-process-backend)))
         (command (list "ros" "-L" impl "+Q" "run" "--"))
         (repl-protocol:*default-image-command* (if default command repl-protocol:*default-image-command*))
         (saved (process-protocol:environment-variable "ROS_OPTS")))
    (setf (process-protocol:environment-variable "ROS_OPTS")
          "((\"verbose\"\"0\")(\"impl\"\"sbcl-bin/system\")(\"dynamic-space-size\"\"4096\"))")
    (unwind-protect
         (multiple-value-bind (port process)
             (with-readable-printer
               (spawn-image
                (lambda (port-file)
                  (list (format nil "(with-open-file (o ~A :direction :output :if-exists :supersede) (write (if (search \"Clozure\" (lisp-implementation-type)) 4246 1) :stream o))"
                                (wire-form-string port-file))
                        "(sleep 1)"))
                :command (if default repl-protocol:*default-image-command* command)
                :timeout 120))
           (kill-image process)
           port)
      (setf (process-protocol:environment-variable "ROS_OPTS") saved))))

(deftest ros-child-of-a-roswell-host-runs-its-own-lisp
  (let ((ccl (find "ccl" (%other-lisps) :key #'repl-protocol::lisp-family :test #'string=)))
    (unless ccl (skip "no CCL that ros starts as itself"))
    (when ccl
      (ok (eql 4246 (%spawn-lisp-type ccl :default t)) "as the default command")
      (ok (eql 4246 (%spawn-lisp-type ccl)) "as :command"))))

#+sbcl
(deftest project-image-command-without-ros-wraps-this-lisp
  (let ((project (%scratch-directory))
        (repl-protocol:*default-image-command* '("no-such-ros-5a1c" "run" "--")))
    (unwind-protect
         (progn
           (with-open-file (o (merge-pathnames "demo.asd" project) :direction :output)
             (write-string "(defsystem \"demo\")" o))
           (let ((cmd (project-image-command project :cl-repo "/x/cl-repo")))
             (ok (equal '("/x/cl-repo" "run" "--") (subseq cmd 0 3)))
             (ok (equal (fourth cmd) (uiop:native-namestring sb-ext:*runtime-pathname*)))
             (ok (equal (last (repl-protocol::image-command cmd '("(+ 1 2)")) 2) '("--eval" "(+ 1 2)")))
             (ok (= 1 (count "--noinform" (repl-protocol::image-command cmd '("(+ 1 2)")) :test #'equal))
                 "one --noinform: a second one after the toplevel options is fatal")))
      (uiop:delete-directory-tree project :validate t :if-does-not-exist :ignore))))

(deftest current-lisp-command-is-exported
  ;; #64: callers that start a child of this Lisp use it by its exported name
  (ok (eq :external (nth-value 1 (find-symbol "CURRENT-LISP-COMMAND" '#:repl-protocol))))
  (let ((command (repl-protocol:current-lisp-command)))
    #+(or sbcl ccl ecl miser) (ok (and (consp command) (every #'stringp command)) "argv of this Lisp")
    #+sbcl (ok (equal (first command) (uiop:native-namestring sb-ext:*runtime-pathname*)))
    #+sbcl (ok (member "--no-userinit" command :test #'equal) "without init files")
    #-(or sbcl ccl ecl miser) (ok (null command) "NIL where this Lisp cannot start itself")))

;;; The forms that start a server in an image, shared by the two Lisp backends.

(deftest server-loader-forms-in-order
  (let ((forms (server-loader-forms "slynk" "/tmp/x.port" :systems '("slynk" "slynk/mrepl"))))
    (ok (equal (first forms) "(require :asdf)"))
    (ok (equal (last forms 3)
               '("(asdf:load-system \"slynk\")"
                 "(asdf:load-system \"slynk/mrepl\")"
                 "(funcall (intern \"START-SERVER\" \"SLYNK\") \"/tmp/x.port\" :dont-close t)")))
    (ng (find-if (lambda (form) (search "MISER-EXT" form)) forms))))

(deftest miser-floor
  ;; on a Miser whose MISER-EXT lacks what the server's Miser backend uses (0.1.0),
  ;; the spawn stops with an error naming Miser 0.4.0, not a reader error
  (let* ((forms (server-loader-forms "swank" "/tmp/x.port"
                                     :miser-symbols '("STRING-TO-OCTETS" "WHO-CALLS")))
         (form (find-if (lambda (form) (search "MISER-EXT" form)) forms)))
    (ok (< (position form forms)
           (position "(asdf:load-system \"swank\")" forms :test #'equal))
        "checked before the server loads")
    (if (find-package "MISER-EXT")
        (skip "a real MISER-EXT is loaded")
        (let ((package nil))
          (ok (null (eval (read-from-string form))) "this Lisp passes")
          (unwind-protect
               (progn
                 (setf package (make-package "MISER-EXT" :use '()))
                 (export (intern "STRING-TO-OCTETS" package) package)
                 (let ((message (handler-case (progn (eval (read-from-string form)) "")
                                  (error (e) (princ-to-string e)))))
                   (ok (search "Swank on Miser needs Miser 0.4.0 or later" message) "names the Miser it needs")
                   (ok (search "MISER-EXT:WHO-CALLS" message) "names a missing symbol")
                   (ng (search "MISER-EXT:STRING-TO-OCTETS" message) "not an exported one")))
            (when package (delete-package package)))))))

;;; #51: a startup failure prints its backtrace to the log, so a failure seen
;;; once ("NIL is not a pathname") says where it came from.

#+sbcl
(deftest startup-failure-log-has-backtrace
  (let ((repl-protocol:*default-image-command* '("no-such-ros-5a1c" "run" "--"))
        (process-protocol:*process-backend* (or process-protocol:*process-backend*
                                                (process-backend-uiop:use-uiop-process-backend))))
    (let ((e (handler-case
                 (repl-protocol:spawn-image
                  (lambda (port-file)
                    (declare (ignore port-file))
                    (list "(require :asdf)"
                          "(defun cl-user::repl-startup-probe-7d1a () (error \"probe failed 7d1a\"))"
                          "(cl-user::repl-startup-probe-7d1a)"))
                  :timeout 60)
               (repl-spawn-error (e) e))))
      (ok (typep e 'repl-spawn-error))
      (when (typep e 'repl-spawn-error)
        (ok (search "probe failed 7d1a" (repl-spawn-error-log e)))
        (ok (search "REPL-STARTUP-PROBE-7D1A" (string-upcase (repl-spawn-error-log e)))
            "the backtrace names the failing frame")))))
