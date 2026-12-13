(in-package #:repl-protocol)

;;; Line of a (:file f) (:position p) location (#47), the way SLIME finds it:
;;; the position, checked against the snippet, else the snippet nearest to it.
;;; Swank's protocol says p is Emacs's 1-based character position, but SBCL
;;; and CCL send the 1-based file position (octets in a UTF-8 file), so both
;;; readings are tried. Files are read as octets once and kept while their
;;; date and length stay the same.

(defstruct (source-file (:constructor %make-source-file))
  (date nil)
  (octets #() :type (simple-array (unsigned-byte 8) (*)))
  (encoding :utf-8 :type keyword)
  (line-starts #() :type simple-vector))

(defvar *source-files* (make-hash-table :test 'equal)
  "File namestring → SOURCE-FILE.")

(defvar *source-files-lock* (bt2:make-lock :name "repl-protocol source files"))

(defparameter *source-files-limit* 32
  "Files kept at most; the table starts afresh when it is full.")

(defun coding-cookie-encoding (octets)
  "Encoding named by an Emacs coding cookie (-*- coding: x -*-) in the first
line of OCTETS: :LATIN-1, :UTF-8 or NIL."
  (let* ((end (or (position 10 octets) (length octets)))
         (line (map 'string #'code-char (subseq octets 0 (min end 200))))
         (at (search "coding:" line :test #'char-equal)))
    (when at
      (let* ((start (or (position-if-not (lambda (c) (member c '(#\Space #\Tab)))
                                         line :start (+ at 7))
                        (length line)))
             (name (string-downcase
                    (subseq line start (or (position-if (lambda (c) (member c '(#\Space #\Tab #\;)))
                                                        line :start start)
                                           (length line))))))
        (cond ((some (lambda (n) (search n name)) '("latin-1" "latin1" "8859-1" "ascii")) :latin-1)
              ((search "utf" name) :utf-8))))))

(defun octets-encoding (octets)
  "The file's coding cookie, else :UTF-8 when the octets decode as UTF-8, else :LATIN-1."
  (or (coding-cookie-encoding octets)
      (handler-case (progn (babel:octets-to-string octets :encoding :utf-8 :errorp t) :utf-8)
        (error () :latin-1))))

(defun line-starts (octets)
  (coerce (cons 0 (loop for i from 0 below (length octets)
                        when (= (aref octets i) 10) collect (1+ i)))
          'simple-vector))

(defun read-source-file (namestring)
  "SOURCE-FILE for NAMESTRING, from the cache while the file's date and length
are unchanged. NIL when it cannot be read."
  (handler-case
      (with-open-file (in namestring :element-type '(unsigned-byte 8))
        (let ((date (file-write-date in))
              (length (file-length in)))
          (bt2:with-lock-held (*source-files-lock*)
            (let ((known (gethash namestring *source-files*)))
              (when (and known (eql (source-file-date known) date)
                         (= (length (source-file-octets known)) length))
                (return-from read-source-file known))))
          (let ((octets (make-array length :element-type '(unsigned-byte 8))))
            (setf octets (subseq octets 0 (read-sequence octets in)))
            (let ((file (%make-source-file :date date :octets octets
                                           :encoding (octets-encoding octets)
                                           :line-starts (line-starts octets))))
              (bt2:with-lock-held (*source-files-lock*)
                (when (>= (hash-table-count *source-files*) *source-files-limit*)
                  (clrhash *source-files*))
                (setf (gethash namestring *source-files*) file))))))
    (error () nil)))

(defun utf-8-continuation-p (octet)
  (= (logand octet #xC0) #x80))

(defun octet-to-char-index (file octet)
  "Characters before octet OCTET of FILE."
  (if (eq (source-file-encoding file) :utf-8)
      (count-if-not #'utf-8-continuation-p (source-file-octets file) :end octet)
      octet))

(defun char-to-octet-index (file char)
  "Octet where character CHAR of FILE starts, or NIL past the end."
  (let ((octets (source-file-octets file)))
    (if (eq (source-file-encoding file) :utf-8)
        (let ((seen -1))
          (loop for i from 0 below (length octets)
                unless (utf-8-continuation-p (aref octets i))
                  do (when (= (incf seen) char) (return i))
                finally (return (and (= (1+ seen) char) (length octets)))))
        (and (<= char (length octets)) char))))

(defun octet-line (file octet)
  "1-based line holding octet OCTET of FILE."
  (let ((starts (source-file-line-starts file)) (low 0))
    ;; the last line start at or before OCTET
    (let ((high (length starts)))
      (loop while (< (1+ low) high)
            do (let ((mid (floor (+ low high) 2)))
                 (if (<= (svref starts mid) octet) (setf low mid) (setf high mid)))))
    (1+ low)))

(defun snippet-key (file snippet)
  "The first line of SNIPPET, trimmed, in FILE's encoding; NIL when empty."
  (when (stringp snippet)
    (let* ((line (subseq snippet 0 (or (position #\Newline snippet) (length snippet))))
           (key (string-trim '(#\Space #\Tab #\Return) line)))
      (when (plusp (length key))
        (handler-case
            (babel:string-to-octets (subseq key 0 (min (length key) 80))
                                    :encoding (source-file-encoding file) :errorp t)
          (error () nil))))))

(defun key-at-p (file key octet)
  "Octet where KEY starts at OCTET of FILE, blanks skipped, or NIL."
  (let* ((octets (source-file-octets file))
         (start (position-if-not (lambda (o) (member o '(9 10 13 32))) octets :start octet)))
    (and start
         (<= (+ start (length key)) (length octets))
         (null (mismatch key octets :start2 start :end2 (+ start (length key))))
         start)))

(defun nearest-key (file key near)
  "Octet of the occurrence of KEY in FILE nearest to octet NEAR, or NIL."
  (let ((octets (source-file-octets file)) (best nil))
    (loop for at = (search key octets) then (search key octets :start2 (1+ at))
          while at
          do (when (or (null best) (< (abs (- at near)) (abs (- best near))))
               (setf best at)))
    best))

(defun file-position-line (namestring position snippet)
  "Line and character position of 0-based POSITION in file NAMESTRING, checked
against SNIPPET: (values line char-position), or NIL when the file cannot be
read or nothing there matches."
  (let ((file (read-source-file namestring)))
    (when file
      (let* ((size (length (source-file-octets file)))
             (key (snippet-key file snippet))
             (as-octet (and position (< position size) position))
             (as-char (and position (let ((o (char-to-octet-index file position)))
                                      (and o (< o size) o))))
             (octet (cond ((null key) (or as-octet as-char))
                          ((and as-octet (key-at-p file key as-octet)))
                          ((and as-char (key-at-p file key as-char)))
                          (t (or (nearest-key file key (or as-octet as-char 0))
                                 as-octet as-char)))))
        (when octet
          (values (octet-line file octet) (octet-to-char-index file octet)))))))
