(in-package #:repl-protocol/tests)

;;; #112: the host starts the process of an image (*IMAGE-LAUNCHER*).

(defclass owned-process ()
  ((process :initarg :process :reader owned-process-process)
   (killed :initform nil :accessor owned-process-killed)))

(defmethod process-protocol:process-alive-p ((handle owned-process))
  (process-protocol:alive-p (owned-process-process handle)))

(defmethod process-protocol:process-pid ((handle owned-process))
  (process-protocol:pid (owned-process-process handle)))

(defmethod process-protocol:process-kill ((handle owned-process) &key force tree &allow-other-keys)
  (setf (owned-process-killed handle) (list :force force :tree tree))
  (process-protocol:kill (owned-process-process handle) :force force))

(defun owned-launcher (note)
  "A launcher that gives NOTE the handle and the keywords it was called with."
  (lambda (argv &rest keys &key output directory env)
    (declare (ignore output))
    (let ((handle (make-instance 'owned-process
                                 :process (process-protocol:launch argv :output nil :error nil
                                                                        :directory directory
                                                                        :env env))))
      (funcall note handle argv keys)
      handle)))

#+sbcl
(deftest the-host-starts-the-image
  (with-own-lisp
    (let ((handle nil) (argv nil) (keys nil))
      (let ((*image-launcher* (owned-launcher (lambda (h a k) (setf handle h argv a keys k)))))
        (multiple-value-bind (port process log-file)
            (spawn-image (lambda (file) (list (port-form file 4245) "(sleep 600)"))
                         :directory (uiop:temporary-directory)
                         :env '(("IMAGE_LAUNCHER_TEST" . "1")) :timeout 60)
          (ok (eql 4245 port))
          (ok (eq handle process))
          (ok (every #'stringp argv))
          (ok (equal (namestring log-file) (namestring (getf keys :output))))
          (ok (equal (uiop:temporary-directory) (getf keys :directory)))
          (ok (member '("IMAGE_LAUNCHER_TEST" . "1") (getf keys :env) :test #'equal))
          (kill-image process)
          (ok (equal '(:force t :tree t) (owned-process-killed handle)))
          (ok (integerp (process-protocol:wait (owned-process-process handle) :timeout 10))))))))

#+sbcl
(deftest a-failed-start-is-stopped-through-the-handle
  (with-own-lisp
    (let* ((handle nil)
           (*image-launcher* (owned-launcher (lambda (h a k)
                                               (declare (ignore a k))
                                               (setf handle h))))
           (condition (handler-case (spawn-image (constantly (list "(sleep 600)")) :timeout 1)
                        (repl-spawn-error (condition) condition))))
      (ok (typep condition 'repl-spawn-error))
      (ok (null (repl-spawn-error-log condition)))
      (ok (owned-process-killed handle))
      (ok (integerp (process-protocol:wait (owned-process-process handle) :timeout 10))))))

(deftest a-launcher-that-fails
  (let* ((*image-launcher* (lambda (argv &key &allow-other-keys)
                             (declare (ignore argv))
                             (error "no more images today")))
         (condition (handler-case (spawn-image (constantly '()) :timeout 1)
                      (repl-spawn-error (condition) condition))))
    (ok (typep condition 'repl-spawn-error))
    (ok (search "no more images today"
                (princ-to-string (repl-connection-error-cause condition))))))
