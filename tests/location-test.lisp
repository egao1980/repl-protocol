(in-package #:repl-protocol/tests)

;;; #47: a location with (:file f) (:position p) gets its 1-based LINE from the file.

(defclass location-test-connection (repl-protocol::swank-family-connection) ())

(defmethod rpc-symbol ((conn location-test-connection) operation)
  (ecase operation
    (:find-definitions (wsym "T" "DEFS"))))

(defun location-of (conn wire-text)
  "The SOURCE-LOCATION the fake server returns for WIRE-TEXT."
  (xref-entry-location (first (repl-find-definitions conn wire-text))))

(defun write-octets (path string encoding)
  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8)
                            :if-exists :supersede)
    (write-sequence (flexi-streams:string-to-octets
                     ;; LF as written: flexi-streams' default on Windows is CRLF
                     string :external-format (flexi-streams:make-external-format encoding :eol-style :lf)) out))
  path)

(deffixture location-dir ()
  "A fresh directory, deleted afterwards."
  (let ((dir (uiop:ensure-directory-pathname
              (uiop:merge-pathnames*
               (format nil "repl-location-~36R/" (random (expt 36 8) (make-random-state t)))
               (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    (yield dir)
    (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))

(defun text (&rest lines)
  "LINES joined, each ended by a newline; a string ending in a CR keeps it (CRLF)."
  (format nil "~{~A~%~}" lines))

(defparameter *lambdas* (format nil ";; ~A" (make-string 30 :initial-element (code-char 955))))
(defparameter *e-acutes* (format nil ";; ~A" (make-string 30 :initial-element (code-char 233))))
(defparameter *cr* (string #\Return))

(deftest-parametrize location-line-from-position
    ((content encoding location line position)
     ;; #107: ABCL sends where reading began; (:align t) moves on to the form
     ((text ";;; unit" "(defun f () 1)") :utf-8
      "(:location (:file ~S) (:position 1) (:align t))" 2 9)
     ;; comments and blanks of every kind
     ((text "(defun f () 1) ; one" "#| a #| nested |# b" "|#" "" "  (defun g () 2)") :utf-8
      "(:location (:file ~S) (:position 15) (:align t))" 5 47)
     ;; without it the position stands
     ((text ";;; unit" "(defun f () 1)") :utf-8
      "(:location (:file ~S) (:position 1))" 1 0)
     ;; nothing but a comment follows: the position stands
     ((text "(defun f () 1)" ";; end") :utf-8
      "(:location (:file ~S) (:position 16) (:align t))" 2 15)
     ((text "(defun f () 1)" "#| open") :utf-8
      "(:location (:file ~S) (:position 16) (:align t))" 2 15)
     ;; a snippet is found first
     ((text ";; one" "(defun f () 1)" ";; two" "(defun g () 2)") :utf-8
      "(:location (:file ~S) (:position 1) (:snippet \"(defun g () 2)\") (:align t))" 4 29)
     ;; LF; the position is 1-based, as Swank and Slynk send it
     ((text ";; line 1" "" "(defun f () 1)") :utf-8
      "(:location (:file ~S) (:position 12) (:snippet \"(defun f () 1)\"))" 3 11)
     ;; no snippet
     ((text ";; line 1" "" "(defun f () 1)") :utf-8
      "(:location (:file ~S) (:position 12))" 3 11)
     ;; CRLF: the CR is a character, as the image reads it
     ((text (format nil ";; line 1~A" *cr*) *cr* (format nil "(defun f () 1)~A" *cr*)) :utf-8
      "(:location (:file ~S) (:position 14) (:snippet \"(defun f () 1)\"))" 3 13)
     ;; UTF-8: SBCL and CCL send the file position (octets) …
     ((text *lambdas* *lambdas* "(defun f () 1)") :utf-8
      "(:location (:file ~S) (:position 129) (:snippet \"(defun f () 1)\"))" 3 68)
     ;; … Emacs counts characters; the snippet says which
     ((text *lambdas* *lambdas* "(defun f () 1)") :utf-8
      "(:location (:file ~S) (:position 69) (:snippet \"(defun f () 1)\"))" 3 68)
     ;; the snippet finds a definition the position misses
     ((text ";; one" "(defun f () 1)" "" "(defun g () 2)") :utf-8
      "(:location (:file ~S) (:position 1) (:snippet \"(defun g () 2)\"))" 4 23)
     ;; Emacs coding cookie: a Latin-1 file, its snippet encoded the same way
     ((text ";; -*- coding: latin-1 -*-" *e-acutes* (format nil "(defun f~C () 1)" (code-char 233))) :latin-1
      (format nil "(:location (:file ~~S) (:position 1) (:snippet \"(defun f~C () 1)\"))" (code-char 233)) 3 61)
     ;; an explicit line is kept
     ((text "(defun f () 1)") :utf-8
      "(:location (:file ~S) (:line 7))" 7 nil)
     ;; past the end, no snippet: no line
     ((text "(defun f () 1)") :utf-8
      "(:location (:file ~S) (:position 10000))" nil 9999)
     ;; a buffer is no file, even when its name is a path
     ((text "(defun f () 1)") :utf-8
      "(:location (:buffer ~S) (:position 1))" nil 0)
     ;; #40: ABCL names the definition, the way SLIME searches for it
     ((text ";; one" "(defun f () 1)" "" "(defun g () 2)") :utf-8
      "(:location (:file ~S) (:function-name \"G\") (:align t))" 4 23)
     ((text ";; (defun g)" "(defgeneric g (x))" "  (defmethod g ((x t)) x)") :utf-8
      "(:location (:file ~S) (:function-name \"g\"))" 2 13)
     ;; the file names the package; ABCL sends the bare name
     ((text ";;; unit" "(defun cl-user::conformance-unit-f () :unit-loaded)") :utf-8
      "(:location (:file ~S) (:function-name \"CONFORMANCE-UNIT-F\") (:align t))" 2 9)
     ;; a name the file does not define: no line
     ((text "(defun f () 1)") :utf-8
      "(:location (:file ~S) (:function-name \"G\"))" nil nil))
  (with-fixture (dir location-dir)
    (let ((path (write-octets (merge-pathnames "unit.lisp" dir) content encoding)))
      (with-fake-server (conn 'location-test-connection)
        (let ((location (location-of conn (format nil location (uiop:native-namestring path)))))
          (ok (eql (source-location-line location) line))
          (ok (eql (source-location-position location) position)))))))

(deftest location-of-missing-file-has-no-line
  (with-fake-server (conn 'location-test-connection)
    (let ((location (location-of conn "(:location (:file \"/no/such/dir-47/unit.lisp\") (:position 12) (:snippet \"(defun\"))")))
      (ok (equal (source-location-file location) "/no/such/dir-47/unit.lisp"))
      (ok (null (source-location-line location)))
      (ok (eql (source-location-position location) 11)))))

(deftest location-follows-a-changed-file
  (with-fixture (dir location-dir)
    (let* ((path (merge-pathnames "unit.lisp" dir))
           (wire (format nil "(:location (:file ~S) (:position 1) (:snippet \"(defun f () 1)\"))"
                         (uiop:native-namestring path))))
      (with-fake-server (conn 'location-test-connection)
        (write-octets path (text "(defun f () 1)") :utf-8)
        (ok (eql (source-location-line (location-of conn wire)) 1))
        (write-octets path (text ";; moved" ";; down" "(defun f () 1)") :utf-8)
        (ok (eql (source-location-line (location-of conn wire)) 3))))))
