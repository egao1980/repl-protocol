(in-package #:repl-protocol/tests)

;;; #20: a backend package uses REPL-PROTOCOL; a DEFUN of the same name there
;;; must not replace a protocol helper for the whole image.

(deftest protocol-helpers-cannot-be-redefined
  #+sbcl
  (progn
    (ok (sb-ext:package-locked-p '#:repl-protocol) "the protocol package is locked")
    (dolist (name '(repl-protocol:parse-location repl-protocol:find-program
                    repl-protocol:wsym repl-protocol:notify-listener))
      (let ((before (fdefinition name)))
        (unwind-protect
             (ok (signals (let ((*package* (find-package '#:repl-protocol/tests)))
                            (eval `(defun ,name (&rest args) args)))
                          'sb-ext:package-lock-violation)
                 (format nil "~S stays the protocol's" name))
          (sb-ext:without-package-locks (setf (fdefinition name) before)))))
    (let ((before (macro-function 'repl-protocol:define-unsupported)))
      (unwind-protect
           (ok (signals (let ((*package* (find-package '#:repl-protocol/tests)))
                          (eval '(defmacro repl-protocol:define-unsupported (&body body) body)))
                        'sb-ext:package-lock-violation)
               "a protocol macro stays too")
        (sb-ext:without-package-locks (setf (macro-function 'repl-protocol:define-unsupported) before)))))
  #-sbcl
  (skip "package locks are SBCL only"))

(defclass helper-test-connection (repl-connection) ())

(deftest backends-still-specialize-protocol-functions
  ;; methods from another package are what backends are for
  (let ((*package* (find-package '#:repl-protocol/tests)))
    (eval '(defmethod repl-arglist ((conn helper-test-connection) name &key package)
            (declare (ignore package))
            (list :arglist name))))
  (ok (equal '(:arglist "f") (repl-arglist (make-instance 'helper-test-connection) "f"))))

(deftest runtimes-without-readtables-ignore-the-option
  ;; #79: a method that knows no :READTABLE still takes the call
  (let ((*package* (find-package '#:repl-protocol/tests)))
    (eval '(defmethod repl-compile-string ((conn helper-test-connection) string
                                           &key package filename position)
            (declare (ignore package filename position))
            (list :compiled string))))
  (ok (equal '(:compiled "x")
             (repl-compile-string (make-instance 'helper-test-connection) "x" :readtable "r"))))
