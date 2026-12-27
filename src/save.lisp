(in-package #:repl-protocol)

;;; #108: an image written to a file. The image checks that it can write there,
;;; answers with the command that will start the file, and waits for this
;;; connection to close; then it ends its other threads, saves and exits. From
;;; there on nobody can ask it anything: the process's end and the file tell.

(defparameter +save-image-code+
  "(lambda (part file)
  (close (open part :direction :output :if-exists :supersede))
  (let ((connection *emacs-connection*))
    (labels ((await (done)
               (loop repeat 40 until (funcall done) do (sleep 0.05)))
             (lisp-thread-p (thread)
               ;; one that the Lisp itself needs until the save
               (or (eq thread (current-thread))
                   #+sbcl (eq thread (sb-thread:main-thread))
                   #+ccl (or (eq thread ccl::*initial-process*)
                             (typep thread 'ccl::tty-listener))))
             (others ()
               (remove-if-not (function thread-alive-p)
                              (remove-if (function lisp-thread-p) (all-threads))))
             (end (threads)
               (dolist (thread threads)
                 (ignore-errors (kill-thread thread)))
               (await (lambda () (notany (function thread-alive-p) threads))))
             ;; A thread that is killed inside malloc leaves its lock held, and the
             ;; save dies of that. So threads end by themselves where they can, and
             ;; the listeners end before their sockets close: else each stands in
             ;; the debugger, printing
             (end-threads ()
               (await (lambda () (not (member connection *connections*))))
               (end (remove nil (mapcar (function third) *servers*)))
               (dolist (server *servers*)
                 (ignore-errors (stop-server (second server))))
               (await (lambda () (null (remove (find-registered 'sentinel) (others)))))
               (loop repeat 5 while (others) do (end (others)))
               (setq *servers* nil *connections* nil)
               ;; a new server starts this thread only when none is registered
               (register-thread 'sentinel nil))
             (fail (condition stream)
               (format stream \"~&;; the image was not saved: ~A~%\" condition)
               (finish-output stream)))
      #+sbcl
      (progn
        ;; only the main thread can save
        (sb-thread:interrupt-thread
         (sb-thread:main-thread)
         (lambda ()
           (handler-bind ((error (lambda (e)
                                   (fail e sb-sys:*stderr*)
                                   (sb-ext:exit :code 1 :abort t))))
             (end-threads)
             (sb-ext:save-lisp-and-die part))))
        (list (sb-ext:native-namestring sb-ext:*runtime-pathname*) \"--core\" file
              \"--dynamic-space-size\" (format nil \"~DMB\" (ceiling (sb-ext:dynamic-space-size) 1048576))
              \"--no-sysinit\" \"--no-userinit\"))
      #+ccl
      (progn
        ;; hands the save to the initial thread
        (ccl:process-run-function \"save image\"
          (lambda ()
            (handler-case (progn (end-threads) (ccl:save-application part))
              (error (e) (fail e ccl::*stderr*) (ccl:quit 1)))))
        (list (ccl:native-translated-namestring (ccl::kernel-path)) \"--image-name\" file
              \"--no-init\" \"--quiet\")))))"
  "Read in the server's package, in the image: PART, FILE → the command that starts
FILE. The image writes PART; whoever sees it end well renames that.")

(defun save-image-form (conn part file)
  "Server form: +SAVE-IMAGE-CODE+ on the native namestrings PART and FILE."
  (let ((package (wire-connection-rpc-package conn)))
    (image-form package
                `(funcall (eval (let ((*package* (find-package ,package)))
                                  (read-from-string ,+save-image-code+)))
                          ,part ,file))))

(defun await-image-end (process timeout)
  "Wait for PROCESS at most TIMEOUT seconds. → its exit code, or NIL when it runs on."
  (loop with deadline = (deadline-after timeout)
        while (process-protocol:alive-p process)
        do (when (> (get-internal-real-time) deadline)
             (return nil))
           (sleep 0.05)
        finally (return (process-protocol:exit-code process))))

(defmethod repl-save-image ((conn swank-family-connection) pathname &key (timeout 120))
  (require-capability conn :save-image 'repl-save-image)
  (when (repl-debugger-states conn)
    (error 'repl-save-error :message "it is in the debugger" :image-running-p t))
  (let* ((file (plain-string (uiop:native-namestring (uiop:ensure-absolute-pathname pathname #'uiop:getcwd))))
         (part (concatenate 'string file ".part"))
         (part-path (uiop:parse-native-namestring part))
         (process (connection-process conn))
         (log-file (connection-log-file conn))
         (saved nil))
    (let ((command (handler-case (lookup-call conn (save-image-form conn part file))
                     (repl-remote-error (e)
                       (error 'repl-save-error :message (repl-remote-error-reason e) :image-running-p t)))))
      ;; the image waits for this
      (wire-close conn)
      (unwind-protect
           (let ((code (await-image-end process timeout)))
             (unless (and (eql code 0) (uiop:file-exists-p part-path))
               (error 'repl-save-error
                      :message (if code
                                   (format nil "it ended with exit code ~D" code)
                                   (format nil "it had not ended after ~D s" timeout))
                      :log (file-tail log-file)))
             (uiop:rename-file-overwriting-target part-path (uiop:parse-native-namestring file))
             (setf saved t)
             command)
        (discard-image process (when saved log-file))
        (when saved (setf (connection-log-file conn) nil))
        (delete-file-quietly part-path)))))
