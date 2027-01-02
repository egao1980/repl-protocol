(defsystem "repl-protocol"
  :version "0.19.0"
  :description "CLOS protocol for a session with a live runtime (Lisp image, Python, JavaScript, shell): eval, debugger, inspector, look-up, trace, capabilities"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("alexandria" "bordeaux-threads")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "types")
               (:file "protocol")
               (:file "capabilities")
               (:file "turns")
               (:file "session"))
  :in-order-to ((test-op (test-op "repl-protocol/tests"))))

(defsystem "repl-protocol/swank-family"
  :description "Shared layer of the Swank and Slynk backends: wire format, socket connection, Lisp image spawn"
  :depends-on ("repl-protocol" "usocket" (:version "io-socket" "0.10.1") (:version "log-protocol" "0.4.0") (:version "encoding-protocol" "0.26.0") (:version "process-protocol" "0.9.0"))
  :serial t
  :pathname "src"
  :components ((:file "wire")
               (:file "connection")
               (:file "image")
               (:file "source-file")
               (:file "swank-family")
               (:file "spawn")
               (:file "save")))

(defsystem "repl-protocol/conformance"
  :description "Shared conformance suite for repl-protocol backends (needs a live session)"
  :depends-on ("repl-protocol" "alexandria" (:version "rove" "0.15.1"))
  :pathname "tests"
  :components ((:file "conformance")))

(defsystem "repl-protocol/tests"
  :depends-on ("repl-protocol/swank-family" "repl-protocol/conformance" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2") "flexi-streams" "usocket" "io-socket"
               (:version "process-backend-uiop" "0.3.1"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "wire-test")
               (:file "connection-test")
               (:file "image-test")
               (:file "log-test")
               (:file "spawn-test")
               (:file "spawn-cleanup-test")
               (:file "launcher-test")
               (:file "timeout-test")
               (:file "capabilities-test")
               (:file "location-test")
               (:file "concurrency-test")
               (:file "helpers-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
