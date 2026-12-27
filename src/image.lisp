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
     (let* ((home (find-package ,rpc))
            ;; → (values text octets): STRING, cut when it takes more than LIMIT
            ;; octets on the wire (UTF-8, \" and \\ escaped). OCTETS is a bound
            (cut (lambda (string limit)
                   (let ((length (length string)) (octets 0))
                     (if (<= (* 4 length) limit)
                         (values string (* 4 length))
                         (dotimes (i length (values string octets))
                           (let* ((char (char string i))
                                  (code (char-code char))
                                  (size (cond ((or (char= char #\") (char= char #\\)) 2)
                                              ((< code 128) 1)
                                              ((< code 2048) 2)
                                              ((< code 65536) 3)
                                              (t 4))))
                             (when (> (+ octets size) limit)
                               (return (values (format nil "~A~%[cut by repl-protocol: ~D of ~D characters]"
                                                       (subseq string 0 i) i length)
                                               octets)))
                             (incf octets size)))))))
            ;; → the STRINGS, at most LIMIT octets together
            (cut-all (lambda (strings limit)
                       (mapcar (lambda (string)
                                 (multiple-value-bind (text octets) (funcall cut string limit)
                                   (setq limit (max 0 (- limit octets)))
                                   text))
                               strings))))
       (flet ((forget (name)
                (let ((symbol (find-symbol name home)))
                  (when symbol (unintern symbol home)))))
         (ecase op
           ;; NAME STRING FORGOTTEN LIMIT: evaluate STRING's forms in order, as a REPL
           ;; would (an IN-PACKAGE applies to the forms after it), and keep the last
           ;; one's values under NAME. → (output printed-values), at most LIMIT octets
           ;; of text (#95): the output gets what the values leave, half at least
           (:eval
            (destructuring-bind (string forgotten limit) args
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
                           (progv (list (intern "REPL-PROTOCOL-OUTPUT" home)) (list out)
                             (do ((form (read in nil in) (read in nil in)))
                                 ((eq form in))
                               (setq vals (multiple-value-list (eval form))))))
                         (set symbol vals)
                         (setq vals (mapcar #'prin1-to-string vals)))
                       (setq done t)
                       (multiple-value-bind (output octets)
                           (funcall cut (get-output-stream-string out)
                                    (max (floor limit 2)
                                         (- limit (* 4 (reduce #'+ vals :key #'length)))))
                         (list output (funcall cut-all vals (- limit octets)))))
                  (unless done (forget name))))))
           ;; NAME (a package) STRING FRAME LIMIT: the printed values of the form in
           ;; STRING, evaluated in FRAME (#72: EVAL-IN-FRAME is the servers' interface
           ;; to each Lisp)
           (:frame
            (destructuring-bind (string frame limit) args
              (let ((vals (multiple-value-list
                           (eval-in-frame (with-buffer-syntax (name) (read-from-string string)) frame))))
                (with-buffer-syntax (name)
                  (funcall cut-all (mapcar #'prin1-to-string vals) limit)))))
           ;; LIMIT: what the evaluation that this thread runs has written so far (#102)
           (:output
            (let* ((symbol (find-symbol "REPL-PROTOCOL-OUTPUT" home))
                   (out (and symbol (boundp symbol) (symbol-value symbol))))
              (if out
                  (let ((text (get-output-stream-string out)))
                    ;; reading a string stream empties it
                    (write-string text out)
                    (values (funcall cut text (first args))))
                  "")))
           ;; NAME FORM: evaluate FORM; meanwhile NAME's value is this thread's id (#93)
           (:run
            (let ((symbol (intern name home)))
              (set symbol (current-thread-id))
              (unwind-protect (eval (first args))
                (forget name))))
           ;; the id of the thread that runs request NAME, or NIL
           (:thread
            (let ((symbol (find-symbol name home)))
              (and symbol (boundp symbol) (symbol-value symbol))))
           ;; NAME LIMIT: this connection gets what the image's code tells NOTIFY (#87).
           ;; DATA must read back on the other side, so it is checked before it is sent
           (:listen
            (let* ((limit (first args))
                   (symbol (intern name home))
                   (package (or (find-package "REPL-PROTOCOL.IMAGE")
                                (ignore-errors (make-package "REPL-PROTOCOL.IMAGE" :use '()))
                                (find-package "REPL-PROTOCOL.IMAGE")))
                   (notify (intern "NOTIFY" package)))
              (setf (get symbol 'repl-protocol-connection) *emacs-connection*
                    (get symbol 'repl-protocol-listener) t)
              (setf (symbol-function notify)
                    (lambda (kind data)
                      (labels ((octets (data)
                                 (typecase data
                                   (string (+ 3 (* 4 (length data))))
                                   ((or null (eql t)) 4)
                                   (keyword (+ 4 (* 4 (length (symbol-name data)))))
                                   (integer (+ 3 (ceiling (integer-length data) 3)))
                                   (cons
                                    (let ((sum 3))
                                      (do ((rest data (cdr rest)))
                                          ((atom rest)
                                           (when rest (error "NOTIFY cannot send a dotted list"))
                                           sum)
                                        (incf sum (octets (car rest)))
                                        (when (> sum limit)
                                          (error "NOTIFY: the data takes more than ~D octets" limit)))))
                                   (t (error "NOTIFY sends strings, integers, keywords, T, NIL and lists of them, not a ~S"
                                             (type-of data))))))
                        (let* ((kind (string kind))
                               (message (list :image kind data))
                               (connections '()))
                          (when (> (octets message) limit)
                            (error "NOTIFY: the data takes more than ~D octets" limit))
                          (do-symbols (symbol home)
                            (when (get symbol 'repl-protocol-listener)
                              (pushnew (get symbol 'repl-protocol-connection) connections)))
                          (dolist (connection connections (length connections))
                            (let ((*emacs-connection* connection) (*send-counter* 0))
                              (send-to-remote-channel "repl-protocol" message)))))))
              (export notify package)
              "REPL-PROTOCOL.IMAGE:NOTIFY"))
           ;; connection NAME closed: its results go
           (:closed
            (let ((symbols '()))
              (do-symbols (symbol home)
                (when (eq (get symbol 'repl-protocol-connection) name)
                  (push symbol symbols)))
              (dolist (symbol symbols) (unintern symbol home)))))))))

(defun make-image-support (rpc)
  "→ (values form name-form). FORM gives the support function's name in the image,
and defines the function the first time; NAME-FORM only gives the name. The name
follows from the code, so clients of different versions can share an image."
  (let* ((code (wire-form-string (image-form rpc (image-support-code rpc))))
         (base (format nil "REPL-PROTOCOL-IMAGE-~36R" (sxhash code)))
         (name `(quote ,(wsym rpc base)))
         (hook `(quote ,(wsym rpc (concatenate 'string base "-CLOSED"))))
         (install `(progn (setf (symbol-function ,name) (eval (read-from-string ,code))
                                (symbol-function ,hook) (lambda (connection)
                                                          (funcall ,name :closed connection)))
                     (pushnew ,hook *connection-closed-hook*)
                     ,name)))
    (values (image-form rpc `(if (fboundp ,name)
                                 ,name
                                 (eval (read-from-string ,(wire-form-string (image-form rpc install))))))
            (image-form rpc name))))

(defun image-call (support operation name &rest args)
  "Server form: call the support function (SUPPORT: from MAKE-IMAGE-SUPPORT)."
  (list* (wsym "COMMON-LISP" "FUNCALL") support operation name
         (loop for arg in args
               collect (if (consp arg) (list (wsym "COMMON-LISP" "QUOTE") arg) arg))))
