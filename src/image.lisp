(in-package #:repl-protocol)

;;; Code this library runs inside the image: evaluation with its output and
;;; values kept, bounded and named by request. It is written here as plain Lisp
;;; data and sent as text. Symbols that are not in COMMON-LISP go to the server's
;;; package. The image evaluates the text once; later requests call it by name.

(defvar *kept-results* 50
  "How many evaluation results the image keeps per connection for
REPL-INSPECT-RESULT. An older one can be collected.")

(defun image-form (rpc form)
  "FORM, plain Lisp data, as a wire form: its symbols are in COMMON-LISP or in
the server package RPC. WIRE-SYMBOLs in it stay."
  (cond ((consp form) (cons (image-form rpc (car form)) (image-form rpc (cdr form))))
        ((or (null form) (eq form t) (keywordp form) (not (symbolp form))) form)
        ((eq (symbol-package form) (find-package '#:common-lisp))
         (wsym "COMMON-LISP" (symbol-name form)))
        (t (wsym rpc (symbol-name form)))))

(defun image-support-code (rpc)
  "A lambda expression for the image: operation, name, arguments. Results are the
values of symbols interned in RPC, as INTERN and UNINTERN are safe between
threads on every Lisp."
  `(lambda (op name &rest args)
     (let ((home (find-package ,rpc)))
       (flet ((forget (name)
                (let ((symbol (find-symbol name home)))
                  (when symbol (unintern symbol home)))))
         (ecase op
           ;; NAME STRING FORGOTTEN: evaluate STRING's forms in order, as a REPL
           ;; would (an IN-PACKAGE applies to the forms after it), and keep the
           ;; last one's values under NAME. → (output printed-values)
           (:eval
            (destructuring-bind (string forgotten) args
              (mapc #'forget forgotten)
              (let ((symbol (intern name home))
                    (out (make-string-output-stream))
                    (in (make-string-input-stream string))
                    (vals nil)
                    (done nil))
                (setf (get symbol 'repl-protocol-connection) *emacs-connection*)
                (unwind-protect
                     (progn
                       (with-buffer-syntax ()
                         ;; the image's own *TRACE-OUTPUT* is the process's stdout
                         (let ((*standard-output* out) (*trace-output* out))
                           (do ((form (read in nil in) (read in nil in)))
                               ((eq form in))
                             (setq vals (multiple-value-list (eval form)))))
                         (set symbol vals)
                         (setq vals (mapcar #'prin1-to-string vals)))
                       (setq done t)
                       (list (get-output-stream-string out) vals))
                  (unless done (forget name))))))
           ;; connection NAME closed: its results go
           (:closed
            (let ((symbols '()))
              (do-symbols (symbol home)
                (when (eq (get symbol 'repl-protocol-connection) name)
                  (push symbol symbols)))
              (dolist (symbol symbols) (unintern symbol home)))))))))

(defun make-image-support (rpc)
  "Server form that gives the support function's name, and defines the function
the first time. The name follows from the code, so clients of different versions
can share an image."
  (let* ((code (wire-form-string (image-form rpc (image-support-code rpc))))
         (base (format nil "REPL-PROTOCOL-IMAGE-~36R" (sxhash code)))
         (name `(quote ,(wsym rpc base)))
         (hook `(quote ,(wsym rpc (concatenate 'string base "-CLOSED"))))
         (install `(progn (setf (symbol-function ,name) (eval (read-from-string ,code))
                                (symbol-function ,hook) (lambda (connection)
                                                          (funcall ,name :closed connection)))
                          (pushnew ,hook *connection-closed-hook*)
                          ,name)))
    (image-form rpc `(if (fboundp ,name)
                         ,name
                         (eval (read-from-string ,(wire-form-string (image-form rpc install))))))))

(defun image-call (support operation name &rest args)
  "Server form: call the support function (SUPPORT: from MAKE-IMAGE-SUPPORT)."
  (list* (wsym "COMMON-LISP" "FUNCALL") support operation name
         (loop for arg in args
               collect (if (consp arg) (list (wsym "COMMON-LISP" "QUOTE") arg) arg))))
