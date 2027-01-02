(defpackage #:repl-protocol/conformance
  (:use #:cl #:rove #:repl-protocol)
  (:export #:run-conformance
           #:run-capability-conformance
           #:*lisp-phrases*
           #:run-concurrency-conformance
           #:run-save-conformance))

(in-package #:repl-protocol/conformance)

;;; Shared checks for a backend connected to a live image. Call
;;; RUN-CONFORMANCE inside a Rove DEFTEST of the backend's own test system.

(defun restart-index (state name)
  (let ((r (find-if (lambda (r) (search name (string (restart-info-name r)) :test #'char-equal))
                    (debugger-state-restarts state))))
    (and r (restart-info-index r))))

(defun abort-debugger (conn)
  (loop for state = (repl-debugger-state conn)
        while state
        do (handler-case (repl-invoke-restart conn (or (restart-index state "ABORT") 0))
             ;; the level returned between the check and the restart
             (repl-not-in-debugger () (return)))))

(defun frame-index (conn name)
  "Index of the first frame whose description mentions NAME, or NIL."
  (let ((frame (find-if (lambda (f) (search name (frame-info-description f) :test #'char-equal))
                        (repl-backtrace conn :start 0 :end 30))))
    (and frame (frame-info-index frame))))

;;; Capability conformance: for any runtime. The backend's tests pass PHRASES,
;;; snippets in the runtime's own language; each check runs when the connection
;;; claims the capability and the phrase is there. A claimed capability that
;;; does not deliver fails; an operation without its capability must refuse.
;;;
;;; PHRASES is a plist. EXPECT is text searched in the values and output.
;;;   :value (CODE PRINTED)            one value, printed exactly as PRINTED
;;;   :output (CODE EXPECT)            CODE writes EXPECT
;;;   :state (SET-CODE GET-CODE EXPECT) state survives between evaluations
;;;   :error (CODE EXPECT)             CODE fails with EXPECT in the message
;;;   :output-before-stop (CODE EXPECT) CODE writes EXPECT, then stops
;;;   :eval-while-stopped (CODE EXPECT) CODE runs while the :error stop is open
;;;   :continue (CODE RESTART EXPECT)  CODE stops; RESTART (part of its name) lets it
;;;                                    finish with EXPECT
;;;   :long CODE                       runs 30 s or more unless interrupted
;;;   :context (CONTEXT CODE EXPECT)   CODE evaluated with :CONTEXT
;;;   :load-unit FUNCTION              (CONN DIRECTORY) → (NAME CODE EXPECT [DEFINED-NAME [LINE]]):
;;;                                    writes a unit under DIRECTORY; after
;;;                                    REPL-LOAD-SYSTEM NAME, CODE gives EXPECT;
;;;                                    DEFINED-NAME is found at LINE
;;;   :reload-unit FUNCTION            (CONN DIRECTORY VERSION) → (NAME CODE EXPECT):
;;;                                    writes the unit's VERSION, 1 and later 2
;;;   :compile-file FUNCTION           (CONN DIRECTORY) → (PATH CODE EXPECT)
;;;   :redefine (DEFINE REDEFINE CALL EXPECT-1 EXPECT-2)
;;;   :bad-code CODE or (CODE LINE)    compiles with a note (at LINE) or fails
;;;   :frame-eval (CODE EXPECT)        in frame 0 of the :error stop
;;;   :step CODE                       stops in the stepper, finishes by stepping out;
;;;                                    a runtime may step from where it stopped,
;;;                                    whatever the frame
;;;   :inspect (CODE TITLE-EXPECT)     REPL-INSPECT
;;;   :inspect-result (CODE TITLE-EXPECT) REPL-INSPECT-RESULT
;;;   :describe / :documentation / :arglist (NAME EXPECT)
;;;   :completions (PREFIX NAME)  :apropos (PATTERN NAME)
;;;   :macroexpand (CODE EXPECT)
;;;   :trace (NAME CALL-CODE EXPECT)   EXPECT shows in output or :TRACE events
;;;   :trace-values (NAME CALL-CODE EXPECT …) so do the arguments and the value
;;;   :kill-thread (CODE NAME)         CODE starts a thread NAME that would run on
;;;   :image-event (FUNCTION DATA)     FUNCTION: the name from REPL-IMAGE-EVENTS → code
;;;                                    that sends "first" with DATA, "second" with NIL
;;; Every DEBUGGER-STATE must offer a restart whose name contains ABORT.

(defun result-text (result)
  (if (typep result 'eval-result)
      (format nil "~{~A~^ ~} ~A~@[ ~A~]" (eval-result-values result) (eval-result-output result)
              (eval-result-reason result))
      (princ-to-string result)))

(defun shows (expect result)
  (search expect (result-text result) :test #'char-equal))

(defun recover (conn code &optional (seconds 10))
  "Leave every debugger level and wait until CODE evaluates again."
  (loop with deadline = (+ (get-internal-real-time) (round (* seconds internal-time-units-per-second)))
        do (abort-debugger conn)
           (let ((r (handler-case (repl-eval conn code :timeout 2)
                      (repl-timeout () nil))))
             (when (and (typep r 'eval-result) (not (eval-result-aborted-p r)))
               (return t)))
           (when (> (get-internal-real-time) deadline) (return nil))
           (sleep 0.2)))

;;; #60: concurrent calls on one connection (lisp-mcp serves each request on
;;; its own thread). Phrase :CONCURRENT is a function (I) → (CODE VALUE OUTPUT):
;;; CODE returns one value printed as VALUE and writes exactly OUTPUT, both
;;; unique to I.

(defun run-in-threads (count function &key (seconds 120))
  "Call FUNCTION with 0 … COUNT-1, each in its own thread, all started together.
→ a vector of what each returned (a caught error as (:ERROR text)), and true
when every call finished within SECONDS."
  (let* ((results (make-array count :initial-element :hung))
         (lock (bt2:make-lock :name "conformance threads"))
         (cv (bt2:make-condition-variable))
         (done 0)
         (go nil))
    (dotimes (i count)
      (let ((i i))
        (bt2:make-thread
         (lambda ()
           (bt2:with-lock-held (lock)
             (loop until go do (bt2:condition-wait cv lock :timeout 1)))
           (let ((r (handler-case (funcall function i)
                      (error (e) (list :error (princ-to-string e))))))
             (bt2:with-lock-held (lock)
               (setf (aref results i) r)
               (incf done)
               (bt2:condition-broadcast cv))))
         :name (format nil "conformance concurrent ~D" i))))
    (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
      (bt2:with-lock-held (lock)
        (setf go t)
        (bt2:condition-broadcast cv)
        (loop while (and (< done count) (< (get-internal-real-time) deadline))
              do (bt2:condition-wait cv lock :timeout 1))
        (values (copy-seq results) (= done count))))))

(defun concurrent-eval-ok (conn phrase i &key (output-p t))
  "Evaluate phrase :CONCURRENT for I; → :OK, or what came back instead.
OUTPUT-P false: the value alone is checked."
  (destructuring-bind (code value output) (funcall phrase i)
    (let ((r (repl-eval conn code :timeout 60)))
      (if (and (typep r 'eval-result)
               (not (eval-result-aborted-p r))
               (equal (eval-result-values r) (list value))
               (or (not output-p)
                   (equal (string-trim '(#\Space #\Newline #\Return) (or (eval-result-output r) "")) output)))
          :ok
          (list :expected value output :got (result-text r))))))

(defun run-concurrency-conformance (conn phrases &key (threads 8) (rounds 3))
  "Rove checks for concurrent calls on CONN from THREADS threads (#60): each
gets its own result, none hangs, output is not mixed. PHRASES as for
RUN-CAPABILITY-CONFORMANCE; needs :CONCURRENT."
  (let ((caps (repl-capabilities conn))
        (concurrent (getf phrases :concurrent)))
    (flet ((has (capability) (member capability caps))
           (phrase (key) (getf phrases key))
           (bad (results) (remove :ok (coerce results 'list))))
      (when concurrent
        (testing "concurrent evaluations on one connection (#60)"
          (multiple-value-bind (results finished)
              (run-in-threads threads
                              (lambda (i)
                                (loop for round below rounds
                                      for r = (concurrent-eval-ok conn concurrent (+ (* round threads) i))
                                      unless (eq r :ok) return r
                                      finally (return :ok))))
            (ok finished "no call hangs")
            (ok (null (bad results)) (format nil "each thread gets its own value and output: ~S" (bad results)))))

        (testing "concurrent mixed operations on one connection (#60)"
          (let ((ops (remove nil
                             (list (lambda (i) (concurrent-eval-ok conn concurrent i))
                                   (when (and (has :describe) (phrase :describe))
                                     (lambda (i) (declare (ignore i))
                                       (destructuring-bind (name expect) (phrase :describe)
                                         (let ((r (repl-describe conn name)))
                                           (if (search expect (princ-to-string r) :test #'char-equal) :ok (list :describe r))))))
                                   (when (and (has :completions) (phrase :completions))
                                     (lambda (i) (declare (ignore i))
                                       (destructuring-bind (prefix name) (phrase :completions)
                                         (let ((r (repl-completions conn prefix)))
                                           (if (member name r :test #'string-equal) :ok (list :completions r))))))
                                   (when (and (has :inspect) (phrase :inspect))
                                     (lambda (i) (declare (ignore i))
                                       (destructuring-bind (code expect) (phrase :inspect)
                                         (let ((r (repl-inspect conn code)))
                                           (if (and (typep r 'inspector-view)
                                                    (search expect (inspector-view-title r) :test #'char-equal))
                                               :ok
                                               (list :inspect (result-text r)))))))
                                   (when (and (has :arglist) (phrase :arglist))
                                     (lambda (i) (declare (ignore i))
                                       (destructuring-bind (name expect) (phrase :arglist)
                                         (let ((r (repl-arglist conn name)))
                                           (if (search expect (princ-to-string r) :test #'char-equal) :ok (list :arglist r))))))))))
            (multiple-value-bind (results finished)
                (run-in-threads (* threads 2)
                                (lambda (i) (funcall (nth (mod i (length ops)) ops) (+ 1000 i))))
              (ok finished "no call hangs")
              (ok (null (bad results)) (format nil "each call gets its own result: ~S" (bad results))))))
        (when (and (has :inspect) (phrase :inspect))
          (testing "concurrent inspect sequences under WITH-REPL-TURN (#63)"
            (destructuring-bind (code expect) (phrase :inspect)
              (multiple-value-bind (results finished)
                  (run-in-threads threads
                                  (lambda (i)
                                    (declare (ignore i))
                                    (with-repl-turn (conn)
                                      (let* ((view (repl-inspect conn code))
                                             (part (and (typep view 'inspector-view)
                                                        (find :value (inspector-view-parts view)
                                                              :key #'inspector-part-kind))))
                                        (cond ((not (typep view 'inspector-view)) (list :inspect (result-text view)))
                                              ((null part) :ok)
                                              (t (repl-inspect-part conn (inspector-part-index part))
                                                 (let ((back (repl-inspector-pop conn)))
                                                   (if (and (typep back 'inspector-view)
                                                            (search expect (inspector-view-title back) :test #'char-equal))
                                                       :ok
                                                       (list :pop (and back (inspector-view-title back)))))))))))
                (ok finished "no sequence hangs")
                (ok (null (bad results)) (format nil "each sequence finds its own object again: ~S" (bad results)))))))

        (when (and (has :break-on-error) (phrase :error))
          (testing "a debugger stop beside concurrent evaluations (#60)"
            (destructuring-bind (code expect) (phrase :error)
              (multiple-value-bind (results finished)
                  (run-in-threads threads
                                  (lambda (i)
                                    (if (zerop i)
                                        (let ((state (repl-eval conn code :timeout 60)))
                                          (if (and (typep state 'debugger-state)
                                                   (search expect (debugger-state-condition state) :test #'char-equal))
                                              :ok
                                              (list :stop (result-text state))))
                                        ;; output written while another request is stopped: not every runtime
                                        ;; delivers it then (repl-backend-cdp: paused Node)
                                        (concurrent-eval-ok conn concurrent (+ 2000 i) :output-p nil))))
                (ok finished "no call hangs")
                (ok (null (bad results)) (format nil "the stop and each evaluation get their own result: ~S" (bad results))))
              (ok (repl-debugger-state conn) "the stop is pending")
              (when (and (has :backtrace) (repl-debugger-state conn))
                (ok (plusp (length (repl-backtrace conn :start 0 :end 5))) "debug calls still answer"))
              (abort-debugger conn)
              (ok (null (repl-debugger-state conn)))
              (ok (eq :ok (concurrent-eval-ok conn concurrent 3000)) "the session works after the stop")))
          (testing "concurrent restarts each leave one stop (#60)"
            (destructuring-bind (code expect) (phrase :error)
              (declare (ignore expect))
              (run-in-threads (min threads 4) (lambda (i) (declare (ignore i)) (repl-eval conn code :timeout 60)))
              (let ((stops (length (repl-debugger-states conn))))
                (ok (plusp stops) "the errors stopped")
                (multiple-value-bind (results finished)
                    (run-in-threads (min threads 4)
                                    (lambda (i)
                                      (declare (ignore i))
                                      (handler-case
                                          (let* ((state (repl-debugger-state conn))
                                                 (r (and state (repl-invoke-restart conn (or (restart-index state "ABORT") 0)))))
                                            (if (or (null state) (typep r '(or eval-result debugger-state)))
                                                :ok
                                                (list :restart (result-text r))))
                                        ;; the stop this thread saw was left by another thread first
                                        (repl-not-in-debugger () :ok))))
                  (ok finished "no call hangs")
                  (ok (null (bad results)) (format nil "each restart gets an outcome: ~S" (bad results)))
                  (ok (<= (length (repl-debugger-states conn)) (max 0 (- stops (min threads 4))))
                      "each restart left one stop"))
                (abort-debugger conn)
                (ok (eq :ok (concurrent-eval-ok conn concurrent 4000)) "the session works after the restarts")))))))))

(defun unsupported-probes (conn)
  "((CAPABILITY FUNCTION) …): FUNCTION calls an operation that needs CAPABILITY."
  `((:interrupt ,(lambda () (repl-interrupt conn)))
    (:load-unit ,(lambda () (repl-load-system conn "conformance-none")))
    (:compile-string ,(lambda () (repl-compile-string conn "1")))
    (:compile-file ,(lambda () (repl-compile-file conn "conformance-none")))
    (:break-on-error ,(lambda () (repl-invoke-restart conn 0)))
    (:backtrace ,(lambda () (repl-backtrace conn)))
    (:frame-locals ,(lambda () (repl-frame-locals conn 0)))
    (:frame-source ,(lambda () (repl-frame-source conn 0)))
    (:eval-in-frame ,(lambda () (repl-eval-in-frame conn 0 "1")))
    (:step ,(lambda () (repl-step conn 0)))
    (:restart-frame ,(lambda () (repl-restart-frame conn 0)))
    (:return-from-frame ,(lambda () (repl-return-from-frame conn 0 "1")))
    (:inspect ,(lambda () (repl-inspect conn "1")))
    (:inspect-actions ,(lambda () (repl-inspector-action conn 0)))
    (:inspect-frame-var ,(lambda () (repl-inspect-frame-var conn 0 0)))
    (:inspect-condition ,(lambda () (repl-inspect-condition conn)))
    (:describe ,(lambda () (repl-describe conn "x")))
    (:documentation ,(lambda () (repl-documentation conn "x")))
    (:arglist ,(lambda () (repl-arglist conn "x")))
    (:completions ,(lambda () (repl-completions conn "x")))
    (:apropos ,(lambda () (repl-apropos conn "x")))
    (:find-definitions ,(lambda () (repl-find-definitions conn "x")))
    (:xref ,(lambda () (repl-xref conn :calls "x")))
    (:macroexpand ,(lambda () (repl-macroexpand conn "x")))
    (:trace-function ,(lambda () (repl-trace conn "x")))
    (:threads ,(lambda () (repl-list-threads conn)))
    (:kill-thread ,(lambda () (repl-kill-thread conn 0)))
    (:channels ,(lambda () (repl-open-channel conn)))
    (:image-events ,(lambda () (repl-image-events conn)))
    (:save-image ,(lambda () (repl-save-image conn "conformance-none")))
    (:close-listener ,(lambda () (repl-close-listener conn)))))

(defun call-with-unit-directory (function)
  "Call FUNCTION with a fresh directory, deleted afterwards."
  (let ((directory (uiop:ensure-directory-pathname
                    (uiop:merge-pathnames*
                     (format nil "repl-conformance-~36R/" (random (expt 36 8) (make-random-state t)))
                     (uiop:temporary-directory)))))
    (ensure-directories-exist directory)
    (unwind-protect (funcall function directory)
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defun thread-named (conn name)
  (find-if (lambda (thread) (search name (or (thread-info-name thread) ""))) (repl-list-threads conn)))

(defun run-extended-conformance (conn phrases settle)
  "The checks of #21, each for a phrase that a backend may leave out. SETTLE leaves
every debugger level."
  (flet ((phrase (capability key)
           (and (repl-capability-p conn capability) (getf phrases key))))
    (when (phrase :compile-file :compile-file)
      (testing "compile a file"
        (call-with-unit-directory
         (lambda (directory)
           (destructuring-bind (path code expect) (funcall (phrase :compile-file :compile-file) conn directory)
             (let ((r (repl-compile-file conn path :load t)))
               (ok (typep r 'compile-result))
               (ok (compile-result-success-p r))
               (ok (shows expect (repl-eval conn code)) ":LOAD defines")))))))
    (when (phrase :reload-unit :reload-unit)
      (testing "loading a unit again picks up its changes"
        (call-with-unit-directory
         (lambda (directory)
           (dolist (version '(1 2))
             ;; file dates may count whole seconds
             (when (= version 2) (sleep 1.1))
             (destructuring-bind (name code expect)
                 (funcall (phrase :reload-unit :reload-unit) conn directory version)
               (repl-load-system conn name)
               (ok (shows expect (repl-eval conn code)) (format nil "version ~D" version))))))))
    (when (phrase :inspect :inspect-result)
      (testing "inspect an evaluation's value"
        (destructuring-bind (code expect) (phrase :inspect :inspect-result)
          (let ((result (repl-eval conn code)))
            (repl-eval conn (first (getf phrases :value)))
            (ok (search expect (inspector-view-title (repl-inspect-result conn result)) :test #'char-equal)
                "also after another evaluation")))))
    (when (phrase :kill-thread :kill-thread)
      (testing "kill a thread"
        (destructuring-bind (code name) (phrase :kill-thread :kill-thread)
          (repl-eval conn code)
          (let ((thread (thread-named conn name)))
            (ok thread "it is listed")
            (when thread
              (repl-kill-thread conn (thread-info-index thread))
              (ok (loop repeat 100 thereis (null (thread-named conn name)) do (sleep 0.05))
                  "and gone after"))))))
    (when (phrase :break-on-error :eval-while-stopped)
      (testing "an evaluation while another one is stopped"
        (destructuring-bind (code expect) (phrase :break-on-error :eval-while-stopped)
          (let ((state (repl-eval conn (first (getf phrases :error)))))
            (ok (typep state 'debugger-state))
            (ok (shows expect (repl-eval conn code)))
            (ok (eq state (repl-debugger-state conn)) "the stop stays")
            (when (repl-capability-p conn :frame-source)
              (ok (typep (repl-frame-source conn 0) '(or null source-location)) "source of a frame"))))
        (funcall settle)))
    (when (phrase :break-on-error :continue)
      (testing "a restart resumes the evaluation"
        (destructuring-bind (code restart expect) (phrase :break-on-error :continue)
          (let* ((state (repl-eval conn code))
                 (index (and (typep state 'debugger-state) (restart-index state restart))))
            (ok index)
            (when index
              (let ((r (repl-invoke-restart conn index)))
                (ok (and (typep r 'eval-result) (not (eval-result-aborted-p r)) (shows expect r)))))))
        (funcall settle)))
    (when (phrase :break-on-error :output-before-stop)
      (testing "a stop has what the evaluation wrote before it (#102)"
        (destructuring-bind (code expect) (phrase :break-on-error :output-before-stop)
          (let ((state (repl-eval conn code)))
            (ok (typep state 'debugger-state))
            (when (typep state 'debugger-state)
              (ok (search expect (debugger-state-output state))))))
        (funcall settle)))
    (when (phrase :trace-values :trace-values)
      (testing "trace entries carry values"
        (destructuring-bind (name code &rest expected) (phrase :trace-values :trace-values)
          (let ((entries '()) (before (repl-event-listener conn)))
            (setf (repl-event-listener conn)
                  (lambda (kind data) (when (eq kind :trace) (push (princ-to-string data) entries))))
            (unwind-protect
                 (progn
                   (repl-output conn :clear t)
                   (repl-trace conn name)
                   (let ((r (repl-eval conn code)))
                     (sleep 0.3)
                     (let ((text (format nil "~A ~A ~{~A~^ ~}" (result-text r) (repl-output conn) entries)))
                       (dolist (expect expected)
                         (ok (search expect text) expect)))))
              (repl-untrace conn name)
              (setf (repl-event-listener conn) before))))))))

(defun run-capability-conformance (conn phrases)
  "Rove checks for every capability CONN reports, plus REPL-NOT-SUPPORTED for the rest. PHRASES is a plist of runtime source snippets (see *LISP-PHRASES*)."
  (let* ((caps (repl-capabilities conn))
         (value (getf phrases :value))
         (alive (first value)))
    (labels ((has (capability) (member capability caps))
             (phrase (key) (getf phrases key))
             (settle () (if alive (recover conn alive) (abort-debugger conn))))
      (testing "capabilities"
        (ok (has :eval))
        (ok (null (set-difference caps (known-capabilities))) "only known keywords")
        (ok (keywordp (connection-info-language (repl-connection-info conn)))))

      (testing "capability gaps (#40)"
        ;; what this runtime lacks against its kind: never claimed, skipped with the reason
        (loop for (capability . reason) in (repl-capability-gaps conn)
              do (ok (and (keywordp capability) (stringp reason) (not (has capability)))
                     (format nil "~(~A~) is a gap" capability))
                 (skip (format nil "~(~A~): ~A" capability reason))))
      (testing "an operation without its capability refuses"
        (loop for (capability probe) in (append (unsupported-probes conn)
                                                (list (list :trace-all (lambda () (repl-trace conn :all))) (list :restart-arguments (lambda () (repl-invoke-restart conn 0 :arguments '("1"))))))
              unless (has capability)
                do (ok (signals (funcall probe) 'repl-not-supported)
                       (format nil "~(~A~)" capability))))

      (when value
        (testing "eval"
          (ok (equal (eval-result-values (repl-eval conn (first value))) (list (second value))))))

      (when (and (has :output) (phrase :output))
        (testing "output"
          (destructuring-bind (code expect) (phrase :output)
            (ok (search expect (eval-result-output (repl-eval conn code)))))))

      (when (phrase :state)
        (testing "state survives between evaluations"
          (destructuring-bind (set get expect) (phrase :state)
            (repl-eval conn set)
            (ok (shows expect (repl-eval conn get))))))

      (when (and (has :eval-context) (phrase :context))
        (testing "eval context"
          (destructuring-bind (context code expect)
              (let ((given (phrase :context)))
                (if (functionp given) (funcall given conn) given))
            (ok (shows expect (repl-eval conn code :context context))))))

      (when (phrase :error)
        (destructuring-bind (code expect) (phrase :error)
          (if (has :break-on-error)
              (testing "an error stops as a value"
                (let ((state (repl-eval conn code)))
                  (ok (typep state 'debugger-state))
                  (when (typep state 'debugger-state)
                    (ok (search expect (debugger-state-condition state) :test #'char-equal))
                    (ok (restart-index state "ABORT"))
                    (ok (eq state (repl-debugger-state conn)))
                    (when (has :backtrace)
                      (ok (plusp (length (repl-backtrace conn :start 0 :end 5)))))
                    (when (has :frame-locals)
                      (ok (listp (repl-frame-locals conn 0))))
                    (when (and (has :eval-in-frame) (phrase :frame-eval))
                      (destructuring-bind (frame-code frame-expect) (phrase :frame-eval)
                        (ok (search frame-expect (princ-to-string (repl-eval-in-frame conn 0 frame-code))))))
                    (when (has :inspect-condition)
                      (ok (typep (repl-inspect-condition conn) 'inspector-view)))
                    (ok (signals (repl-invoke-restart conn 99) 'repl-invalid-restart))
                    (let ((r (repl-invoke-restart conn (restart-index state "ABORT"))))
                      (ok (typep r 'eval-result))
                      (ok (and (typep r 'eval-result) (eval-result-aborted-p r))))
                    (ok (null (repl-debugger-state conn))))))
              (testing "an error is an aborted result"
                (let ((r (repl-eval conn code)))
                  (ok (typep r 'eval-result))
                  (ok (eval-result-aborted-p r))
                  (ok (shows expect r)))))
          (settle)))

      (when (and (has :interrupt) (phrase :long))
        (testing "interrupt a running evaluation"
          (let* ((result nil)
                 (worker (bt2:make-thread
                          (lambda () (setf result (repl-eval conn (phrase :long) :timeout 30)))
                          :name "conformance eval")))
            (sleep 1)
            (repl-interrupt conn)
            (bt2:join-thread worker)
            (ok (or (typep result 'debugger-state)
                    (and (typep result 'eval-result) (eval-result-aborted-p result))))
            (ok (settle) "the session works again")))
        (testing "timeout is a condition"
          (ok (signals (repl-eval conn (phrase :long) :timeout 0.3) 'repl-timeout))
          (repl-interrupt conn)
          ;; the abandoned request's stop may arrive a moment later
          (sleep 0.5)
          (ok (settle) "the session works again")))

      (when (and (has :load-unit) (phrase :load-unit))
        (testing "load a unit"
          (call-with-unit-directory
           (lambda (directory)
             (destructuring-bind (name code expect &optional defined defined-line)
                 (funcall (phrase :load-unit) conn directory)
               (ok (typep (repl-load-system conn name) 'eval-result))
               (ok (shows expect (repl-eval conn code)))
               (when (and defined (has :find-definitions))
                 (let ((found (repl-find-definitions conn defined)))
                   (ok (plusp (length found)))
                   (ok (and found (xref-entry-location (first found))
                            (source-location-file (xref-entry-location (first found)))))
                   (when defined-line
                     ;; #47: Swank and Slynk send only a position; the line comes from the file
                     (ok (and found (eql (source-location-line (xref-entry-location (first found))) defined-line))
                         "the definition's line")))))))
          (settle)))

      (when (and (has :compile-string) (phrase :redefine))
        (testing "redefine in place"
          (destructuring-bind (define redefine call expect-1 expect-2) (phrase :redefine)
            (ok (compile-result-success-p (repl-compile-string conn define)))
            (ok (shows expect-1 (repl-eval conn call)))
            (ok (compile-result-success-p (repl-compile-string conn redefine)))
            (when (has :redefine-function)
              (ok (shows expect-2 (repl-eval conn call)))))))

      (when (and (has :compiler-notes) (phrase :bad-code))
        (testing "compiler notes"
          (destructuring-bind (code &optional line) (alexandria:ensure-list (phrase :bad-code))
            (let ((r (repl-compile-string conn code)))
              (ok (typep r 'compile-result))
              (ok (or (not (compile-result-success-p r)) (compile-result-notes r)))
              (when line
                (ok (some (lambda (note)
                            (let ((location (compiler-note-location note)))
                              (and location (eql (source-location-line location) line))))
                          (compile-result-notes r))
                    "a note at the line"))))
          (settle)))

      (when (and (has :step) (phrase :step))
        (testing "stepping"
          (let ((state (repl-eval conn (phrase :step))))
            (ok (typep state 'debugger-state))
            (ok (typep (loop repeat 50
                             for r = (repl-step conn 0 :mode :out)
                             unless (typep r 'debugger-state) return r)
                       'eval-result)))
          (settle)))

      (when (and (has :inspect) (phrase :inspect))
        (testing "inspector"
          (destructuring-bind (code expect) (phrase :inspect)
            (let ((view (repl-inspect conn code)))
              (ok (typep view 'inspector-view))
              (ok (search expect (inspector-view-title view) :test #'char-equal))
              (let ((part (find :value (inspector-view-parts view) :key #'inspector-part-kind)))
                (when part
                  (ok (typep (repl-inspect-part conn (inspector-part-index part)) 'inspector-view))
                  (ok (typep (repl-inspector-pop conn) 'inspector-view))))))))

      (testing "look-up"
        (loop for (capability function) in `((:describe ,#'repl-describe)
                                             (:documentation ,#'repl-documentation)
                                             (:arglist ,#'repl-arglist))
              when (and (has capability) (phrase capability))
                do (destructuring-bind (name expect &optional setup) (phrase capability)
                     ;; #40: SETUP defines NAME where the runtime documents nothing of its own (ABCL, CCL)
                     (when setup (repl-eval conn setup))
                     (ok (search expect (princ-to-string (funcall function conn name)) :test #'char-equal)
                         (format nil "~(~A~)" capability))))
        (when (and (has :completions) (phrase :completions))
          (destructuring-bind (prefix name) (phrase :completions)
            (ok (member name (repl-completions conn prefix) :test #'string-equal) "completions")))
        (when (and (has :apropos) (phrase :apropos))
          (destructuring-bind (pattern name) (phrase :apropos)
            (ok (some (lambda (found) (search name found :test #'char-equal)) (repl-apropos conn pattern))
                "apropos")))
        (when (and (has :macroexpand) (phrase :macroexpand))
          (destructuring-bind (code expect) (phrase :macroexpand)
            (ok (search expect (repl-macroexpand conn code) :test #'char-equal) "macroexpand")))
        (when (has :threads)
          (ok (plusp (length (repl-list-threads conn))) "threads")))

      (when (and (has :trace-function) (phrase :trace))
        (testing "trace"
          (destructuring-bind (name call expect) (phrase :trace)
            (let ((traced '()) (before (repl-event-listener conn)))
              (setf (repl-event-listener conn)
                    (lambda (kind data) (when (eq kind :trace) (push (princ-to-string data) traced))))
              (unwind-protect
                   (progn
                     (repl-output conn :clear t)
                     (ok (listp (repl-trace conn name)))
                     (let ((r (repl-eval conn call)))
                       (sleep 0.3)
                       (ok (search expect (format nil "~A ~A ~{~A~^ ~}" (result-text r) (repl-output conn) traced)
                                   :test #'char-equal)))
                     (repl-untrace conn name))
                (setf (repl-event-listener conn) before))))))
      (when (and (has :trace-all) (phrase :trace-all))
        (testing "trace everything"
          (destructuring-bind (call expect) (phrase :trace-all)
            (let ((traced '()) (before (repl-event-listener conn)))
              (setf (repl-event-listener conn)
                    (lambda (kind data) (when (eq kind :trace) (push (princ-to-string data) traced))))
              (unwind-protect
                   (progn
                     (repl-output conn :clear t)
                     (repl-trace conn :all)
                     (let ((r (repl-eval conn call)))
                       (repl-untrace conn :all)
                       (sleep 0.3)
                       (ok (search expect (format nil "~A ~A ~{~A~^ ~}" (result-text r) (repl-output conn) traced)
                                   :test #'char-equal))))
                (setf (repl-event-listener conn) before))))))
      (when (and (has :image-events) (phrase :image-event))
        (testing "image events"
          (destructuring-bind (code data) (phrase :image-event)
            (let ((seen '()) (before (repl-event-listener conn)) (notify (repl-image-events conn)))
              (ok (stringp notify))
              (ok (equal notify (repl-image-events conn)) "asked again")
              (setf (repl-event-listener conn)
                    (lambda (kind data) (when (eq kind :image) (push data seen))))
              (unwind-protect
                   (progn
                     (repl-eval conn (funcall code notify))
                     (loop repeat 100 until (rest seen) do (sleep 0.05))
                     (ok (equal (reverse seen) (list (list "first" data) (list "second" nil)))
                         "each event once, in order"))
                (setf (repl-event-listener conn) before))))))
      (run-extended-conformance conn phrases #'settle)
      (when (phrase :concurrent)
        (settle)
        (run-concurrency-conformance conn phrases))
      (settle))))

(defparameter *lisp-phrases*
  (list :value '("(+ 1 2)" "3")
        :output '("(progn (princ \"hi\") 42)" "hi")
        :state '("(defparameter *conformance-s* 41)" "(1+ *conformance-s*)" "42")
        :error '("(error \"boom ~A\" 1)" "boom 1")
        :long "(loop (sleep 0.01))"
        :context '("KEYWORD" "(cl:package-name cl:*package*)" "KEYWORD")
        :load-unit (lambda (conn directory)
                     (with-open-file (out (merge-pathnames "conformance-unit.asd" directory)
                                          :direction :output)
                       (write-string "(defsystem \"conformance-unit\" :components ((:file \"unit\")))" out))
                     (with-open-file (out (merge-pathnames "unit.lisp" directory) :direction :output)
                       (write-string (format nil ";;; conformance unit~%(defun cl-user::conformance-unit-f () :unit-loaded)~%") out))
                     (repl-eval conn (format nil "(push ~S asdf:*central-registry*)" (namestring directory)))
                     '("conformance-unit" "(cl-user::conformance-unit-f)" "UNIT-LOADED"
                       "cl-user::conformance-unit-f"
                       2))
        :redefine '("(defun conformance-r () :one)" "(defun conformance-r () :two)" "(conformance-r)"
                    ":ONE" ":TWO")
        :bad-code "(defun conformance-b (x) (+ x conformance-undefined-b))"
        :frame-eval '("(+ 40 2)" "42")
        :inspect '("(list 1 2 3)" "CONS")
        :describe '("car" "CAR")
        :documentation '("cl-user::conformance-documented" "documented for conformance"
                         "(defun cl-user::conformance-documented () \"Documented for conformance.\" nil)")
        :arglist '("mapcar" "FUNCTION")
        :completions '("mapc" "mapcar")
        :apropos '("mapcar" "mapcar")
        :macroexpand '("(when a b)" "IF")
        :trace '("conformance-r" "(conformance-r)" "CONFORMANCE-R")
        :concurrent
        (lambda (i)
          (list (format nil "(progn (princ \"c~D-out\") (* ~D 7))" i i)
                (format nil "~D" (* i 7))
                (format nil "c~D-out" i)))
        :image-event
        (list (lambda (notify)
                (format nil "(progn (~A \"first\" '(1 \"two\" (:three nil t))) (~:*~A \"second\" nil))" notify))
              '(1 "two" (:three nil t)))
        :compile-file
        (lambda (conn directory)
          (declare (ignore conn))
          (let ((path (merge-pathnames "conformance-file.lisp" directory)))
            (with-open-file (out path :direction :output)
              (write-string "(defun cl-user::conformance-file-f () :from-file)" out))
            (list path "(cl-user::conformance-file-f)" "FROM-FILE")))
        :reload-unit
        (lambda (conn directory version)
          (with-open-file (out (merge-pathnames "conformance-reload.asd" directory)
                               :direction :output :if-exists :supersede)
            (write-string "(defsystem \"conformance-reload\" :components ((:file \"reload\")))" out))
          (with-open-file (out (merge-pathnames "reload.lisp" directory) :direction :output :if-exists :supersede)
            (format out "(defun cl-user::conformance-reload-f () :version-~D)~%" version))
          (when (= version 1)
            (repl-eval conn (format nil "(push ~S asdf:*central-registry*)" (namestring directory))))
          (list "conformance-reload" "(cl-user::conformance-reload-f)" (format nil "VERSION-~D" version)))
        :inspect-result
        '("(list 1 2 3)" "CONS")
        :eval-while-stopped
        '("(* 6 7)" "42")
        :continue
        '("(progn (cerror \"Go on.\" \"stopped\") :went-on)" "CONTINUE" "WENT-ON")
        :output-before-stop
        '("(progn (princ \"half\") (error \"no\"))" "half")
        :kill-thread
        '(";; ABCL ends a thread only between two calls
(flet ((idle () (loop repeat 600 do (sleep 0.1))))
  #+sbcl (sb-thread:make-thread #'idle :name \"conformance victim\")
  #+ccl (ccl:process-run-function \"conformance victim\" #'idle)
  #+ecl (mp:process-run-function \"conformance victim\" #'idle)
  #+abcl (threads:make-thread #'idle :name \"conformance victim\"))"
          "conformance victim"))
  "Phrases for a Common Lisp image.")

(defun sbcl-image-p (conn)
  "True when CONN's image is SBCL (it reads restart lambda lists)."
  (string-equal (connection-info-implementation (repl-connection-info conn)) "SBCL"))

(defun deeper-error (conn outer code)
  "Evaluate CODE, which signals, one level deeper than debugger state OUTER: in
frame 0, else (no :EVAL-IN-FRAME, #40) in OUTER's thread."
  (if (repl-capability-p conn :eval-in-frame)
      (repl-eval-in-frame conn 0 code)
      (repl-eval conn code :thread (debugger-state-thread outer))))

(defun run-conformance (conn)
  "Full Rove conformance suite for a backend CONN attached to a live Lisp image."
  (abort-debugger conn)
  (testing "capabilities: the full Lisp set, less the image's gaps (#40)"
    (ok (null (set-difference (set-difference '(:eval :output :interrupt :eval-context :namespaces :load-unit
                                                :compile-string :compile-file :compiler-notes :redefine-function
                                                :break-on-error :backtrace :frame-locals :eval-in-frame
                                                :restarts :restart-arguments :restart-frame :return-from-frame :inspect
                                                :describe :documentation :arglist :completions :apropos
                                                :find-definitions :xref :macroexpand :trace-function :threads)
                                              (mapcar #'car (repl-capability-gaps conn)))
                              (repl-capabilities conn))))
    (ok (eq (connection-info-language (repl-connection-info conn)) :common-lisp)))
  (run-capability-conformance conn *lisp-phrases*)
  (testing "connection info"
    (let ((info (repl-connection-info conn)))
      (ok (stringp (connection-info-implementation info)))
      (ok (integerp (connection-info-pid info)))
      (ok (member "COMMON-LISP" (connection-info-features info) :test #'string-equal))))

  (abort-debugger conn)
  (testing "eval values, output, package"
    (ok (equal (eval-result-values (repl-eval conn "(+ 1 2)")) '("3")))
    (ok (equal (eval-result-values (repl-eval conn "(values 1 :a \"s\")")) '("1" ":A" "\"s\"")))
    ;; every form runs, in order; the values are the last form's
    (ok (equal (eval-result-values (repl-eval conn "(defparameter *conformance-x* 1) (incf *conformance-x*)"))
               '("2")))
    (let ((r (repl-eval conn "(progn (princ \"hi\") 42)")))
      (ok (equal (eval-result-output r) "hi"))
      (ok (equal (eval-result-values r) '("42"))))
    (ok (equal (eval-result-values (repl-eval conn "(cl:package-name cl:*package*)" :package "KEYWORD"))
               '("\"KEYWORD\""))))

  (abort-debugger conn)
  (testing "error enters the debugger as a value"
    (let ((state (repl-eval conn "(error \"boom ~A\" 1)")))
      (ok (typep state 'debugger-state))
      (ok (search "boom 1" (debugger-state-condition state)))
      (ok (restart-index state "ABORT"))
      (ok (plusp (length (repl-backtrace conn :start 0 :end 5))))
      (ok (listp (repl-frame-locals conn 0)))
      (ok (typep (repl-inspect-condition conn) 'inspector-view))
      (ok (signals (repl-invoke-restart conn 99) 'repl-invalid-restart))
      (let ((r (repl-invoke-restart conn (restart-index state "ABORT"))))
        (ok (typep r 'eval-result))
        (ok (eval-result-aborted-p r)))
      (ok (null (repl-debugger-state conn)))))

  (abort-debugger conn)
  (testing "a restart can return a value"
    (let ((state (repl-eval conn "(restart-case (error \"x\") (use-forty-two () 42))")))
      (ok (typep state 'debugger-state))
      (let ((r (repl-invoke-restart conn (restart-index state "USE-FORTY-TWO"))))
        (ok (equal (eval-result-values r) '("42"))))
      (ok (null (repl-debugger-state conn)))))
  (abort-debugger conn)
  (testing "a resumed evaluation gives its whole output (#102)"
    (let ((state (repl-eval conn "(progn (princ \"half\") (cerror \"Go on.\" \"x\") (princ \" whole\") (cerror \"Go on.\" \"y\") 1)")))
      (ok (equal (debugger-state-output state) "half"))
      (let ((next (repl-invoke-restart conn (restart-index state "CONTINUE"))))
        (ok (equal (debugger-state-output next) "half whole"))
        (ok (equal (eval-result-output (repl-invoke-restart conn (restart-index next "CONTINUE"))) "half whole")))))
  (abort-debugger conn)
  (testing "restarts with arguments (#41)"
    (let* ((code "(restart-case (error \"x\")
                  (conformance-use (v) v)
                  (conformance-skip () 0)
                  (conformance-ask (v) :interactive (lambda () (list (read *query-io*))) v))")
           (state (repl-eval conn code)))
      (ok (typep state 'debugger-state))
      (flet ((takes (name)
               (restart-info-arguments (nth (restart-index state name) (debugger-state-restarts state))))
             (reads (name)
               (restart-info-interactive-p (nth (restart-index state name) (debugger-state-restarts state))))
             (known (value expected)
               ;; #40: the image decides, not this host's features. A Lisp that cannot
               ;; tell says :UNKNOWN; SBCL reads the lambda list, so it always can.
               (or (eq value expected)
                   (and (eq value :unknown) (not (sbcl-image-p conn))))))
        (ok (every (lambda (r) (member (restart-info-arguments r) '(:none :some :unknown)))
                   (debugger-state-restarts state)))
        ;; #43, #49: only a restart with its own :interactive reader reads its arguments
        (ok (known (reads "CONFORMANCE-ASK") t))
        (ok (known (reads "CONFORMANCE-USE") nil))
        (ok (known (reads "CONFORMANCE-SKIP") nil))
        (ok (known (takes "CONFORMANCE-ASK") :some))
        (ok (known (takes "CONFORMANCE-USE") :some))
        (ok (known (takes "CONFORMANCE-SKIP") :none))
        ;; #44: an abort takes no value, whatever its &rest / &optional parameters
        (ok (every (lambda (r) (known (restart-info-arguments r) :none))
                   (remove-if-not (lambda (r) (search "ABORT" (string (restart-info-name r)) :test #'char-equal))
                                  (debugger-state-restarts state)))))
      (let ((r (repl-invoke-restart conn (restart-index state "CONFORMANCE-USE") :arguments '("(+ 40 2)"))))
        (ok (and (typep r 'eval-result) (equal (eval-result-values r) '("42")))))
      (ok (null (repl-debugger-state conn)))
      (testing "an interactive restart given arguments does not prompt"
        (let* ((state (repl-eval conn code))
               (r (repl-invoke-restart conn (restart-index state "CONFORMANCE-ASK") :arguments '(":given"))))
          (ok (and (typep r 'eval-result) (equal (eval-result-values r) '(":GIVEN"))))))
      (testing "argument forms are read in :PACKAGE"
        (let* ((state (repl-eval conn code))
               (r (repl-invoke-restart conn (restart-index state "CONFORMANCE-USE")
                                       :arguments '("(cl:list (cl:package-name cl:*package*) 'given)") :package "KEYWORD")))
          (ok (and (typep r 'eval-result) (equal (eval-result-values r) '("(\"KEYWORD\" :GIVEN)"))))))
      (testing "an argument form that fails opens a deeper level"
        (let* ((state (repl-eval conn code))
               (r (repl-invoke-restart conn (restart-index state "CONFORMANCE-USE")
                                       :arguments '("(error \"bad argument\")"))))
          (ok (typep r 'debugger-state))
          (when (typep r 'debugger-state)
            (ok (search "bad argument" (debugger-state-condition r)))
            (ok (> (debugger-state-level r) (debugger-state-level state))))))))
  (abort-debugger conn)
  (testing "pending debugger levels (#27)"
    (let* ((outer (repl-eval conn "(error \"outer\")"))
           (inner (deeper-error conn outer "(error \"inner\")")))
      (ok (equal (repl-debugger-states conn) (list inner outer)))
      (abort-debugger conn)
      (ok (null (repl-debugger-states conn)))))
  (abort-debugger conn)
  (testing "a level returned to by an abort keeps its restarts and request (#45)"
    (let* ((outer (repl-eval conn "(list (restart-case (error \"x\") (conformance-use (v) v)) :ok)"))
           (inner (repl-eval conn "(error \"inner\")" :thread (debugger-state-thread outer))))
      (ok (typep inner 'debugger-state))
      (repl-invoke-restart conn (restart-index inner "ABORT"))
      (let ((level (repl-debugger-state conn)))
        (ok (and level (= (debugger-state-level level) (debugger-state-level outer))))
        (when (sbcl-image-p conn)
          (ok (eq (restart-info-arguments (nth (restart-index level "CONFORMANCE-USE") (debugger-state-restarts level)))
                  :some)))
        (let ((r (repl-invoke-restart conn (restart-index level "CONFORMANCE-USE") :arguments '("(+ 40 2)"))))
          (ok (and (typep r 'eval-result) (equal (eval-result-values r) '("(42 :OK)")))
              "a value given there comes back")))))
  (when (or (repl-capability-p conn :restart-frame) (repl-capability-p conn :return-from-frame))
    (abort-debugger conn)
    (testing "a restarted frame gives the resumed request's result (#25)"
      (repl-eval conn "(defvar cl-user::*conformance-runs* 0)")
      (repl-eval conn "(defun cl-user::conformance-again ()
                       (declare (optimize (debug 3)))
                       (if (oddp (incf cl-user::*conformance-runs*)) (error \"again\") :done))")
      (flet ((stop ()
               (repl-eval conn "(setf cl-user::*conformance-runs* 0)")
               (let ((state (repl-eval conn "(cl-user::conformance-again)")))
                 (ok (typep state 'debugger-state))
                 (frame-index conn "CONFORMANCE-AGAIN")))
             (done-p (r) (and (typep r 'eval-result) (equal (eval-result-values r) '(":DONE")))))
        (when (repl-capability-p conn :restart-frame)
          (when (repl-capability-p conn :eval-in-frame)
            (let ((frame (stop)))
              (ok (done-p (repl-eval-in-frame
                           conn frame
                           (format nil "(funcall (find-symbol \"RESTART-FRAME\" (or (find-package \"SLYNK\") (find-package \"SWANK\"))) ~D)"
                                   frame)))
                  "restart-frame called as code")
              (ok (null (repl-debugger-state conn)))))
          (ok (done-p (repl-restart-frame conn (stop))) "repl-restart-frame"))
        (when (repl-capability-p conn :return-from-frame)
          (let ((r (repl-return-from-frame conn (stop) ":returned")))
            (ok (and (typep r 'eval-result) (equal (eval-result-values r) '(":RETURNED")))
                "repl-return-from-frame")))
        (ok (null (repl-debugger-state conn))))))
  (abort-debugger conn)
  (testing "nested debugger levels"
    (let* ((outer (repl-eval conn "(error \"outer\")"))
           (value (and (repl-capability-p conn :eval-in-frame) (repl-eval-in-frame conn 0 "(+ 40 2)")))
           (inner (deeper-error conn outer "(error \"inner\")")))
      ;; a frame eval that returns gives its printed value (Swank's
      ;; EVAL-STRING-IN-FRAME with NIL width opened a level instead)
      (when (repl-capability-p conn :eval-in-frame)
        (ok (stringp value))
        (ok (search "42" value)))
      (ok (typep inner 'debugger-state))
      (ok (search "inner" (debugger-state-condition inner)) "the eval itself raised")
      (ok (> (debugger-state-level inner) (debugger-state-level outer)))
      (abort-debugger conn)
      (ok (null (repl-debugger-state conn)))))
  (abort-debugger conn)
  (when (repl-capability-p conn :eval-in-frame)
    (testing "a frame eval gives the bare printed value (#68)"
      (let ((outer (repl-eval conn "(error \"outer\")")))
        (ok (typep outer 'debugger-state))
        (let ((r (repl-eval-in-frame conn 0 ":conformance-name")))
          (ok (equal r ":CONFORMANCE-NAME") (format nil "no wrapping newlines: ~S" r)))
        ;; #70: a number is PRIN1'd (no radix echo), values one per line
        (let ((r (repl-eval-in-frame conn 0 "42")))
          (ok (equal r "42") (format nil "a number prints plain: ~S" r)))
        (let ((r (repl-eval-in-frame conn 0 "(values 1 :two \"three\")")))
          (ok (equal r (format nil "1~%:TWO~%\"three\"")) (format nil "values one per line: ~S" r)))
        (let ((r (repl-eval-in-frame conn 0 "(values)")))
          (ok (equal r "") (format nil "no values: ~S" r))))))
  (abort-debugger conn)
  (when (repl-capability-p conn :eval-in-frame)
    (testing "a defun in a frame redefines and keeps the level (#26)"
      (repl-eval conn "(defun cl-user::conformance-redef (x) (error \"redef ~A\" x))")
      (let* ((state (repl-eval conn "(cl-user::conformance-redef 1)"))
             (frame (and (typep state 'debugger-state) (or (frame-index conn "CONFORMANCE-REDEF") 0))))
        (ok (typep state 'debugger-state))
        (when frame
          (let ((r (repl-eval-in-frame conn frame "(defun cl-user::conformance-redef (x) (* 2 x))")))
            (ok (and (stringp r) (search "CONFORMANCE-REDEF" r :test #'char-equal))
                (format nil "the defun's name comes back: ~A" r)))
          (let ((r (repl-eval-in-frame conn frame "(defun cl-user::conformance-redef (x) (+ x conformance-redef-undefined))")))
            (ok (and (stringp r) (search "CONFORMANCE-REDEF" r :test #'char-equal))
                (format nil "a full warning too: ~A" r)))
          (ok (eq (repl-debugger-state conn) state) "the level stays")
          (ok (equal (repl-debugger-states conn) (list state)))
          (repl-eval-in-frame conn frame "(defun cl-user::conformance-redef (x) (* 2 x))")
          (abort-debugger conn)
          (ok (equal (eval-result-values (repl-eval conn "(cl-user::conformance-redef 21)")) '("42"))
              "the new definition is in effect")))))
  (abort-debugger conn)
  (testing "eval in the debugger's thread (:thread, #38)"
    (let ((state (repl-eval conn "(let ((cl-user::*conformance-tl* :in-debugger)) (declare (special cl-user::*conformance-tl*)) (error \"stopped\"))"))
          (probe "(if (boundp 'cl-user::*conformance-tl*) (symbol-value 'cl-user::*conformance-tl*) :unbound)"))
      (ok (typep state 'debugger-state))
      (let ((r (repl-eval conn probe :thread (debugger-state-thread state))))
        (ok (typep r 'eval-result))
        (ok (equal (eval-result-values r) '(":IN-DEBUGGER")) "sees the stopped thread's bindings"))
      (ok (equal (eval-result-values (repl-eval conn probe)) '(":UNBOUND")) "a new thread does not")
      (ok (eq (repl-debugger-state conn) state) "the debugger stays")
      (abort-debugger conn)
      (ok (null (repl-debugger-state conn)))))

  (abort-debugger conn)
  (testing "inspector"
    (let* ((r (repl-eval conn "(list 1 2 3)"))
           (view (repl-inspect-result conn r)))
      (ok (typep view 'inspector-view))
      (ok (search "CONS" (inspector-view-title view) :test #'char-equal))
      (let ((part (find :value (inspector-view-parts view) :key #'inspector-part-kind)))
        (ok part)
        (ok (typep (repl-inspect-part conn (inspector-part-index part)) 'inspector-view))
        (ok (typep (repl-inspector-pop conn) 'inspector-view)))))

  (abort-debugger conn)
  (testing "compiler notes and introspection"
    (let ((c (repl-compile-string conn "(defun conformance-f (x) (+ x conformance-undefined-var))")))
      (ok (typep c 'compile-result))
      (ok (some (lambda (n) (search "CONFORMANCE-UNDEFINED-VAR" (compiler-note-message n) :test #'char-equal))
                (compile-result-notes c))))
    (repl-compile-string conn "(defun conformance-caller () (conformance-f 1))")
    (ok (listp (repl-xref conn :calls "conformance-f")))
    (ok (search "CAR" (repl-describe conn "car") :test #'char-equal))
    (ok (search "FUNCTION" (repl-arglist conn "mapcar") :test #'char-equal))
    (ok (member "mapcar" (repl-completions conn "mapc") :test #'string-equal))
    (ok (search "IF" (repl-macroexpand conn "(when a b)") :test #'char-equal))
    (ok (plusp (length (repl-find-definitions conn "conformance-f"))))
    (ok (plusp (length (repl-list-threads conn)))))

  (abort-debugger conn)
  (testing "a look-up that fails in the image signals and keeps the debugger depth (#48)"
    (let ((outer (repl-eval conn "(error \"conformance outer 48\")")))
      (ok (typep outer 'debugger-state))
      (let ((depth (length (repl-debugger-states conn))))
        (ok (signals (repl-describe conn "conformance-no-such-package-48::x") 'repl-remote-error)
            "describe of a symbol in no package")
        (ok (= depth (length (repl-debugger-states conn))) "the depth is unchanged")
        (ok (eq outer (repl-debugger-state conn)) "the outer level is still the innermost")
        ;; #48: Slynk on ECL fails on a function defined by eval; elsewhere a list
        (repl-eval conn "(defun cl-user::conformance-evaled-48 () 1)" :thread t)
        (let ((r (handler-case (repl-find-definitions conn "conformance-evaled-48")
                   (repl-remote-debugger-error () :signalled))))
          (ok (or (listp r) (eq r :signalled)) "find-definitions: a list or the condition"))
        (ok (= depth (length (repl-debugger-states conn))) "still unchanged"))))
  (abort-debugger conn)
  (testing "compile-string reads with :readtable (#79)"
    ;; the file's own syntax: [1 2] is a list, by a readtable that a form in the image names
    (repl-eval conn "(defun conformance-readtable ()
    (let ((table (copy-readtable nil)))
      (set-macro-character #\\[ (lambda (s c) (declare (ignore c)) (cons 'list (read-delimited-list #\\] s t))) nil table)
      (set-syntax-from-char #\\] #\\) table)
      table))")
    (let ((r (repl-compile-string conn "(defun conformance-bracket () [1 2])"
                                  :readtable "(conformance-readtable)")))
      (ok (typep r 'compile-result))
      (ok (compile-result-success-p r)))
    (ok (equal (eval-result-values (repl-eval conn "(conformance-bracket)")) '("(1 2)")))
    (ok (equal (eval-result-values (repl-eval conn "(length '(a [b))")) '("2"))
        "the readtable is gone after the compile")
    (let ((state (repl-compile-string conn "(defun conformance-bracket () [3])" :readtable "42")))
      (ok (typep state 'debugger-state) "a form that gives no readtable is an error in the image")
      (ok (search "42, not a readtable" (debugger-state-condition state))))
    (abort-debugger conn)
    (ok (equal (eval-result-values (repl-eval conn "(conformance-bracket)")) '("(1 2)"))))
  (testing "compile-file loads the result"
    (let ((file (uiop:with-temporary-file (:pathname p :type "lisp" :keep t)
                  (with-open-file (out p :direction :output :if-exists :supersede)
                    (write-string "(defun conformance-from-file () :loaded)" out))
                  p)))
      (unwind-protect
           (let ((r (repl-compile-file conn file :load t)))
             (ok (typep r 'compile-result))
             (ok (compile-result-loaded-p r))
             (ok (equal (eval-result-values (repl-eval conn "(conformance-from-file)")) '(":LOADED"))))
        (uiop:delete-file-if-exists file)
        (uiop:delete-file-if-exists (make-pathname :type "fasl" :defaults file)))))

  (abort-debugger conn)
  (testing "interrupt a running evaluation"
    (let* ((result nil)
           (worker (bt2:make-thread (lambda () (setf result (repl-eval conn "(loop (sleep 0.01))" :timeout 30)))
                                    :name "conformance eval")))
      (sleep 1)
      (repl-interrupt conn)
      (bt2:join-thread worker)
      (ok (typep result 'debugger-state))
      (abort-debugger conn)))

  (abort-debugger conn)
  (testing "a timeout's INTERRUPT stops its own request, not a newer one (#93)"
    (let* ((slow (bt2:make-thread
                  (lambda ()
                    (handler-bind ((repl-timeout (lambda (c)
                                                   (declare (ignore c))
                                                   (invoke-restart 'interrupt))))
                      (repl-eval conn "(progn (sleep 20) :slow)" :timeout 1.5)))
                  :name "conformance slow"))
           (newer (progn (sleep 0.5)
                    (bt2:make-thread (lambda () (repl-eval conn "(progn (sleep 3) :newer)"))
                                     :name "conformance newer")))
           (stopped (bt2:join-thread slow)))
      (ok (typep stopped 'debugger-state))
      (let ((r (bt2:join-thread newer)))
        (ok (typep r 'eval-result))
        (ok (and (typep r 'eval-result) (equal (eval-result-values r) '(":NEWER")))))
      (abort-debugger conn)))
  (testing "REPL-INSPECT-RESULT shows the evaluation's own value (#92)"
    (let ((r (repl-eval conn "(values 1 (list :kept 'result))")))
      (ok (search "KEPT" (format nil "~A~{~A~}" (inspector-view-title (repl-inspect-result conn r 1))
                                 (mapcar #'inspector-part-text (inspector-view-parts (repl-inspect-result conn r 1))))))))
  (testing "timeout is a condition with restarts"
    (ok (signals (repl-eval conn "(sleep 3)" :timeout 0.3) 'repl-timeout)))

  (abort-debugger conn)
  (testing "event listener sees debugger entries and output"
    (let ((seen '()))
      (setf (repl-event-listener conn) (lambda (kind data) (declare (ignore data)) (push kind seen)))
      (unwind-protect
           (progn
             (repl-eval conn "(error \"listened\")")
             (abort-debugger conn)
             (ok (member :debug seen))
             (ok (member :debug-return seen)))
        (setf (repl-event-listener conn) nil))))

  (abort-debugger conn)
  (when (repl-capability-p conn :step)
    (testing "stepping"
      (repl-eval conn "(defun conformance-step (x) (declare (optimize (debug 3) (speed 0))) (let ((y (1+ x))) (* y 2)))")
      (let ((state (repl-eval conn "(step (conformance-step 1))")))
        (ok (typep state 'debugger-state) "STEP enters the stepper")
        (let ((result (loop repeat 20
                            for r = (repl-step conn 0 :mode :out)
                            unless (typep r 'debugger-state) return r)))
          (ok (typep result 'eval-result) "stepping out finishes the evaluation")
          (ok (equal (and result (eval-result-values result)) '("4")))))))

  (abort-debugger conn)
  (let ((channel (handler-case (repl-open-channel conn)
                   (repl-not-supported () nil))))
    (when channel
      (testing "channels: separate REPLs with value references"
        (unwind-protect
             (let ((other (repl-open-channel conn :package "KEYWORD")))
               (unwind-protect
                    (progn
                      (let ((r (repl-channel-eval channel "(list 1 2 3)")))
                        (ok (equal (eval-result-values r) '("(1 2 3)")))
                        (ok (integerp (eval-result-entry r)))
                        (let ((r2 (repl-channel-eval channel
                                                     (format nil "(length #v~D:0)" (eval-result-entry r)))))
                          (ok (equal (eval-result-values r2) '("3"))))
                        (ok (typep (repl-channel-inspect channel (eval-result-entry r)) 'inspector-view)))
                      (ok (equal (eval-result-output (repl-channel-eval channel "(princ \"out\")")) "out"))
                      (ok (equal (repl-channel-package other) "KEYWORD"))
                      (ok (not (equal (repl-channel-thread channel) (repl-channel-thread other))))
                      (let ((state (repl-channel-eval channel "(error \"in channel\")")))
                        (ok (typep state 'debugger-state))
                        (abort-debugger conn)
                        (ok (equal (eval-result-values (repl-channel-eval channel "(+ 1 1)")) '("2")))))
                 (repl-close-channel other)))
          (repl-close-channel channel))
        (ok (repl-channel-closed-p channel)))))
  (when (repl-capability-p conn :close-listener)
    ;; #114, last: a lost connection cannot be made again
    (testing "the listener closes and the connection goes on"
      (ok (eq t (repl-close-listener conn)))
      (ok (null (repl-close-listener conn)) "nothing listens any more")
      (ok (equal (eval-result-values (repl-eval conn "(+ 20 22)")) '("42")))
      (let ((state (repl-eval conn "(error \"still debugged\")")))
        (ok (typep state 'debugger-state))
        (abort-debugger conn)))))

(defun run-save-conformance (backend &rest options)
  "Rove checks for REPL-SAVE-IMAGE (#108) on images that BACKEND spawns with OPTIONS
(REPL-SPAWN's): what a saved image keeps and loses, and what a refused save says."
  (call-with-unit-directory
   (lambda (directory)
     (let* ((file (merge-pathnames "saved.image" directory))
            (conn (apply #'repl-spawn backend options))
            (gap (cdr (assoc :save-image (repl-capability-gaps conn)))))
       (flet ((value (code)
                (first (eval-result-values (repl-eval conn code)))))
         (unwind-protect
              (if gap
                  (testing (format nil "no saved image: ~A" gap)
                    (ok (signals (repl-save-image conn file) 'repl-not-supported))
                    (ok (equal (value "(+ 1 1)") "2") "the image runs on"))
                  (progn
                    (repl-eval conn "(defpackage conformance-saved (:use cl) (:export f))
                                     (defparameter *conformance-saved* (list 1 \"two\"))
                                     (defun conformance-saved:f (x) (* x 6))
                                     #+sbcl (sb-alien:load-shared-object #+darwin \"libz.dylib\" #-darwin \"libz.so.1\")
                                     #+ccl (ccl:open-shared-library #+darwin \"libz.dylib\" #-darwin \"libz.so.1\")")
                    (testing "a save is refused in the debugger, and the image runs on"
                      (let ((state (repl-eval conn "(error \"stopped\")")))
                        (ok (handler-case (progn (repl-save-image conn file) nil)
                              (repl-save-error (e) (repl-save-error-image-running-p e))))
                        (ok (eq state (repl-debugger-state conn)))
                        (abort-debugger conn)))
                    (testing "so is one to a file that cannot be written"
                      ;; below a file: CCL's OPEN makes a directory that is missing
                      (let ((plain (merge-pathnames "plain" directory)))
                        (with-open-file (out plain :direction :output) (write-line "a file" out))
                        (ok (handler-case
                                (progn (repl-save-image conn (merge-pathnames "plain/saved.image" directory)) nil)
                              (repl-save-error (e) (repl-save-error-image-running-p e)))))
                      (ok (null (repl-debugger-state conn)))
                      (ok (equal (value "(+ 1 1)") "2")))
                    (testing "a saved image starts again"
                      (let ((pid (connection-info-pid (repl-connection-info conn)))
                            (command (repl-save-image conn file)))
                        (ok (probe-file file))
                        (ok (not (repl-connected-p conn)) "the connection is closed")
                        (setf conn (repl-spawn backend :command command))
                        (ok (not (eql pid (connection-info-pid (repl-connection-info conn)))))
                        (ok (equal (value "*conformance-saved*") "(1 \"two\")"))
                        (ok (equal (value "(conformance-saved:f 7)") "42"))
                        (ok (search "1." (value "#+sbcl (sb-alien:alien-funcall (sb-alien:extern-alien \"zlibVersion\" (function sb-alien:c-string)))
                                                 #+ccl (ccl:%get-cstring (ccl:external-call \"zlibVersion\" :address))"))
                            "its foreign library is open")))
                    (testing "and can be saved again"
                      (setf conn (repl-spawn backend :command (repl-save-image conn file)))
                      (ok (equal (value "(conformance-saved:f 7)") "42")))))
           (repl-disconnect conn :kill t)))))))
