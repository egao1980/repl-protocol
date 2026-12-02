(defsystem "repl-protocol"
  :version "0.3.1"
  :description "CLOS protocol for a live Lisp image session: eval, debugger, inspector, xref, threads"
  :author "egao1980"
  :license "MIT"
  :depends-on ("alexandria" "bordeaux-threads" "usocket" (:version "io-socket" "0.3.0") "babel" (:version "process-protocol" "0.4.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "types")
               (:file "protocol")
               (:file "wire")
               (:file "connection")
               (:file "swank-family")
               (:file "spawn"))
  :in-order-to ((test-op (test-op "repl-protocol/tests"))))

(defsystem "repl-protocol/conformance"
  :description "Shared conformance suite for repl-protocol backends (needs a live image)"
  :depends-on ("repl-protocol" "rove")
  :pathname "tests"
  :components ((:file "conformance")))

(defsystem "repl-protocol/tests"
  :depends-on ("repl-protocol" "rove" "flexi-streams" "usocket" "io-socket" (:version "process-backend-uiop" "0.3.1"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "wire-test")
               (:file "connection-test")
               (:file "spawn-test")
               (:file "timeout-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
