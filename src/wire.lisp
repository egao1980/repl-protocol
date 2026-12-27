(in-package #:repl-protocol)

;;; The Swank/Slynk wire: a 6-digit hex length (UTF-8 octets) followed by a
;;; printed s-expression. Incoming forms are read by a small dedicated
;;; reader: no #., no interning. Symbols become WIRE-SYMBOLs, except NIL,
;;; T and keywords that already exist locally.

(defstruct (wire-symbol (:constructor make-wire-symbol (package name)))
  "A symbol on the wire. PACKAGE is a name string, \"KEYWORD\", or NIL (#:sym)."
  (package nil :read-only t)
  (name "" :type string :read-only t))

(defmethod print-object ((s wire-symbol) stream)
  (if *print-readably*
      (call-next-method)
      (format stream "#<WIRE ~@[~A~]~:[#~;::~]~A>"
              (wire-symbol-package s) (wire-symbol-package s) (wire-symbol-name s))))

(defun wsym (package name)
  "Wire symbol PACKAGE::NAME (both upcased)."
  (make-wire-symbol (and package (string-upcase package)) (string-upcase name)))

(defun symbol-name-of (x)
  (cond ((wire-symbol-p x) (wire-symbol-name x))
        ((symbolp x) (symbol-name x))))

(defun wire-symbol= (x name)
  "True when wire value X is a symbol (wire or local) named NAME."
  (let ((n (symbol-name-of x)))
    (and n (string-equal n name))))

(defun wire-plist-get (plist key)
  "Value after the first key in PLIST whose symbol name is KEY."
  (loop for (k v) on plist by #'cddr
        when (wire-symbol= k key) do (return v)))

;;; Reader

(defun delimiterp (c)
  (or (member c '(#\( #\) #\" #\' #\; #\` #\,))
      (member c '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed))))

(defun wire-error (control &rest args)
  (error 'repl-protocol-error :message (apply #'format nil control args)))

(defun number-token-p (token)
  "True when TOKEN has decimal integer, ratio or float syntax (CLHS 2.3.1),
so READ-FROM-STRING on it can only return a number."
  (let ((i 0) (n (length token)))
    (labels ((digits ()
               (let ((s i))
                 (loop while (and (< i n) (digit-char-p (char token i))) do (incf i))
                 (- i s)))
             (opt (chars)
               (when (and (< i n) (find (char token i) chars)) (incf i) t)))
      (opt "+-")
      (let ((int (digits)))
        (cond ((= i n) (plusp int))
              ((char= (char token i) #\/)
               (incf i) (and (plusp int) (plusp (digits)) (= i n)))
              (t
               (let ((frac (if (opt ".") (digits) 0)))
                 (cond ((= i n) (or (plusp int) (plusp frac)))
                       ((and (or (plusp int) (plusp frac)) (opt "eEdDfFsSlL"))
                        (opt "+-")
                        (and (plusp (digits)) (= i n)))
                       (t nil)))))))))

(defun parse-number-token (token)
  (handler-case
      (let ((*read-eval* nil)
            (*read-base* 10)
            (*read-default-float-format* 'double-float))
        (let ((v (let ((*package* (find-package "KEYWORD"))) (read-from-string token))))
          (if (numberp v) v (wire-error "bad number ~S" token))))
    (reader-error () (wire-error "bad number ~S" token))))

(defun intern-free-symbol (package name)
  "NIL / T / existing keyword, or a WIRE-SYMBOL."
  (cond ((and (member package '(nil "COMMON-LISP" "CL") :test #'equal)
              (string= name "NIL"))
         nil)
        ((and (member package '(nil "COMMON-LISP" "CL") :test #'equal)
              (string= name "T"))
         t)
        ((equal package "KEYWORD")
         (multiple-value-bind (sym status) (find-symbol name "KEYWORD")
           (if status sym (make-wire-symbol "KEYWORD" name))))
        (t (make-wire-symbol package name))))

;; The reader is top-level functions over a WIRE-TEXT. They call each other in
;; a cycle, and as LABELS closures CCL 1.14 and older can lose them to another
;; thread's collection (egao1980/cl-stack#1359).
(defstruct (wire-text (:constructor make-wire-text (string pos &aux (end (length string)))))
  "The text READ-WIRE-FORM reads, and how far it got."
  (string "" :type string)
  (pos 0 :type fixnum)
  (end 0 :type fixnum))

(declaim (inline text-peek))
(defun text-peek (text)
  "The next character of TEXT, or NIL at its end."
  (let ((pos (wire-text-pos text)))
    (and (< pos (wire-text-end text)) (char (wire-text-string text) pos))))

(defun text-next (text)
  "The next character of TEXT, consumed."
  (let ((c (text-peek text)))
    (unless c (wire-error "unexpected end of message"))
    (incf (wire-text-pos text))
    c))

(defun skip-wire-blanks (text)
  "Skip whitespace and ; comments."
  (loop for c = (text-peek text)
        while c
        do (cond ((member c '(#\Space #\Tab #\Newline #\Return #\Page)) (text-next text))
                 ((char= c #\;)
                  (loop for d = (text-peek text)
                        while (and d (char/= d #\Newline))
                        do (text-next text)))
                 (t (return)))))

(defun read-wire-token (text)
  "→ (values token-with-case-folding package-marker-positions)."
  (let ((out (make-string-output-stream))
        (markers '())
        (i 0))
    (loop for c = (text-peek text)
          while (and c (not (delimiterp c)))
          do (text-next text)
             (case c
               (#\\ (when (text-peek text) (write-char (text-next text) out)) (incf i))
               (#\| (loop for d = (text-peek text)
                          while (and d (char/= d #\|))
                          do (text-next text)
                             (write-char (if (char= d #\\) (text-next text) d) out)
                             (incf i))
                (when (text-peek text) (text-next text)))
               (#\: (push i markers) (write-char c out) (incf i))
               (t (write-char (char-upcase c) out) (incf i))))
    (values (get-output-stream-string out) (nreverse markers))))

(defun read-wire-atom (text)
  (multiple-value-bind (token markers) (read-wire-token text)
    (cond ((null markers)
           (if (number-token-p token)
               (parse-number-token token)
               (intern-free-symbol nil token)))
          ((zerop (first markers))
           (intern-free-symbol "KEYWORD" (subseq token (1+ (car (last markers))))))
          (t (intern-free-symbol (subseq token 0 (first markers))
                                 (subseq token (1+ (car (last markers)))))))))

(defun read-wire-string (text)
  "The rest of a string whose opening quote is consumed."
  (with-output-to-string (out)
    (loop
      (let* ((start (wire-text-pos text))
             (stop (position-if (lambda (c) (or (char= c #\") (char= c #\\)))
                                (wire-text-string text) :start start)))
        (unless stop (wire-error "unterminated string"))
        (write-string (wire-text-string text) out :start start :end stop)
        (setf (wire-text-pos text) (1+ stop))
        (if (char= (char (wire-text-string text) stop) #\")
            (return)
            (write-char (text-next text) out))))))

(defun read-wire-list (text)
  "The rest of a list whose opening parenthesis is consumed."
  (let ((items '()) (tail nil))
    (loop
      (skip-wire-blanks text)
      (let ((c (text-peek text))
            (after (1+ (wire-text-pos text))))
        (cond ((null c) (wire-error "unterminated list"))
              ((char= c #\)) (text-next text) (return))
              ((and (char= c #\.) (< after (wire-text-end text))
                    (delimiterp (char (wire-text-string text) after)))
               (text-next text)
               (unless items (wire-error "bad dotted list"))
               (setf tail (read-wire-value text))
               (skip-wire-blanks text)
               (unless (eql (text-peek text) #\)) (wire-error "bad dotted list"))
               (text-next text)
               (return))
              (t (push (read-wire-value text) items)))))
    (nreconc items tail)))

(defun read-wire-dispatch (text)
  "The rest of a # syntax."
  (let ((c (text-peek text)))
    (when c (text-next text))
    (case c
      (#\: (make-wire-symbol nil (values (read-wire-token text))))
      (#\\ (let ((start (wire-text-pos text)))
             (text-next text)
             (loop for d = (text-peek text)
                   while (and d (not (delimiterp d)))
                   do (text-next text))
             (let ((name (subseq (wire-text-string text) start (wire-text-pos text))))
               (or (if (= (length name) 1) (char name 0) (name-char name))
                   (wire-error "unknown character ~S" name)))))
      (#\( (coerce (read-wire-list text) 'vector))
      (t (wire-error "unsupported #~@[~C~] syntax at ~D" c (wire-text-pos text))))))

(defun read-wire-value (text)
  "The next form of TEXT."
  (skip-wire-blanks text)
  (case (text-peek text)
    ((nil) (wire-error "unexpected end of message"))
    (#\( (text-next text) (read-wire-list text))
    (#\) (wire-error "unexpected ) at ~D" (wire-text-pos text)))
    (#\" (text-next text) (read-wire-string text))
    (#\' (text-next text) (list (make-wire-symbol "COMMON-LISP" "QUOTE") (read-wire-value text)))
    (#\# (text-next text) (read-wire-dispatch text))
    (t (read-wire-atom text))))

(defun read-wire-form (string &key (start 0))
  "Read one wire form from STRING. → (values form next-position)."
  (let ((text (make-wire-text string start)))
    (values (read-wire-value text) (wire-text-pos text))))

;;; Writer

(defun symbol-token-needs-escape-p (name)
  (or (zerop (length name))
      (some (lambda (c) (or (lower-case-p c) (delimiterp c) (find c "|\\:#"))) name)
      (number-token-p name)))

(defun write-symbol-name (name stream)
  (if (symbol-token-needs-escape-p name)
      (progn (write-char #\| stream)
        (loop for c across name
              do (when (find c "|\\") (write-char #\\ stream))
                 (write-char c stream))
        (write-char #\| stream))
      (write-string name stream)))

(defun write-wire-string (string stream)
  "Print STRING quoted, the text between two escapes at once: a WRITE-CHAR per
character takes 10 s for 15 MB on ABCL (#50)."
  (write-char #\" stream)
  (loop with start = 0
        for escape = (position-if (lambda (c) (or (char= c #\") (char= c #\\))) string :start start)
        do (write-string string stream :start start :end escape)
        while escape
        do (write-char #\\ stream)
           (write-char (char string escape) stream)
           (setf start (1+ escape)))
  (write-char #\" stream))

(defun write-wire-character (character stream)
  "Print CHARACTER so that every Lisp reads it: a visible one as itself, others by
name. PRIN1 with *PRINT-READABLY* gives SBCL's own names, #\\QUOTATION_MARK (#105)."
  (write-string "#\\" stream)
  (if (and (graphic-char-p character) (char/= character #\Space))
      (write-char character stream)
      (write-string (char-name character) stream)))

(defun write-wire-form (form stream)
  "Print FORM for the image. Only lists, strings, numbers, characters, NIL,
T, keywords and WIRE-SYMBOLs are allowed."
  (cond ((null form) (write-string "nil" stream))
        ((eq form t) (write-string "t" stream))
        ((stringp form) (write-wire-string form stream))
        ((integerp form) (format stream "~D" form))
        ((or (rationalp form) (floatp form))
         (let ((*read-default-float-format* 'single-float)) (prin1 form stream)))
        ((characterp form) (write-wire-character form stream))
        ((keywordp form) (write-char #\: stream) (write-symbol-name (symbol-name form) stream))
        ((wire-symbol-p form)
         (cond ((null (wire-symbol-package form)) (write-string "#:" stream))
               ((equal (wire-symbol-package form) "KEYWORD") (write-char #\: stream))
               (t (write-symbol-name (wire-symbol-package form) stream)
                  (write-string "::" stream)))
         (write-symbol-name (wire-symbol-name form) stream))
        ((consp form)
         (write-char #\( stream)
         (loop for (x . rest) on form
               do (write-wire-form x stream)
                  (cond ((null rest))
                        ((consp rest) (write-char #\Space stream))
                        (t (write-string " . " stream) (write-wire-form rest stream))))
         (write-char #\) stream))
        ((vectorp form)
         (write-string "#" stream) (write-wire-form (coerce form 'list) stream))
        (t (error 'repl-protocol-error :message (format nil "cannot send ~S" form)))))

(defun wire-form-string (form)
  "FORM printed in the wire syntax, as a string."
  (with-output-to-string (s) (write-wire-form form s)))

;;; Framing

(defvar *message-limit* #xFFFFFF
  "Octets one message can hold: its length is six hex digits.")

(defun encode-message (form)
  "Octets of FORM framed for the wire. REPL-PROTOCOL-ERROR when they do not fit
one message."
  (let* ((payload (encoding-protocol:encode-utf-8 (wire-form-string form)))
         (size (length payload)))
    (when (> size *message-limit*)
      (wire-error "a message of ~D octets is over the wire's limit of ~D" size *message-limit*))
    (let ((octets (make-array (+ 6 size) :element-type '(unsigned-byte 8))))
      (replace octets (encoding-protocol:encode-utf-8 (format nil "~6,'0X" size)))
      (replace octets payload :start1 6))))

(defun write-message (stream form)
  "Write FORM to STREAM as one framed message and flush."
  (write-sequence (encode-message form) stream)
  (finish-output stream))

(defun read-exactly (stream n)
  (let* ((buf (make-array n :element-type '(unsigned-byte 8)))
         (got (read-sequence buf stream)))
    (when (< got n)
      (error 'repl-connection-error :message "connection closed by the image"))
    buf))

(defun read-message (stream)
  "Read one framed message from binary STREAM. → form. An octet that is no UTF-8
becomes U+FFFD: a string the image printed must not end the connection."
  (let* ((header (encoding-protocol:decode-utf-8-lenient (read-exactly stream 6)))
         (length (handler-case (parse-integer header :radix 16)
                   (parse-error () (wire-error "bad header ~S" header)))))
    (values (read-wire-form (encoding-protocol:decode-utf-8-lenient (read-exactly stream length))))))
