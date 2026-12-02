# repl-protocol

CLOS protocol for a session with a live Lisp image: eval, output, debugger, inspector, compiler notes, xref, threads. Nick: `stack-repl`. Third pillar of [`lisp-mcp`](https://github.com/egao1980/lisp-mcp).

| Backend | Wire |
|---------|------|
| [`repl-backend-swank`](https://github.com/egao1980/repl-backend-swank) | SLIME Swank |
| [`repl-backend-slynk`](https://github.com/egao1980/repl-backend-slynk) | Sly Slynk |

```lisp
(asdf:load-system "repl-backend-swank")
(asdf:load-system "process-backend-uiop")
(process-backend-uiop:use-uiop-process-backend)

(let ((conn (stack-repl:repl-spawn (repl-backend-swank:make-swank-backend))))
  (unwind-protect
       (let ((state (stack-repl:repl-eval conn "(error \"boom\")")))
         ;; entering the debugger is a returned DEBUGGER-STATE, not a hang
         (stack-repl:repl-backtrace conn :end 5)
         (stack-repl:repl-invoke-restart conn 0))   ; → aborted EVAL-RESULT
    (stack-repl:repl-disconnect conn :kill t)))
```

- **The client never evaluates or interns anything from the image.** The wire reader is a small dedicated parser: symbols become `wire-symbol`s (only `nil`, `t` and keywords that already exist map to local symbols), `#.` is refused, and numbers are parsed only from strict number syntax.
- **The debugger is a value.** `repl-eval` returns an `eval-result` or a `debugger-state`. `repl-invoke-restart` resumes the interrupted request and returns its outcome, which may be another `debugger-state`. A request claims only a debugger level whose thread has it pending (`debugger-state-continuations`, sent by Swank and Slynk), so concurrent requests on one connection do not steal each other's debugger.
- **Stepping:** `repl-step conn frame :mode :into|:next|:out` resumes the stepper (code compiled with `(debug 3)`, entered with `cl:step`) and returns the next stop or the result.
- **Channels** (Slynk): `repl-open-channel` gives a separate REPL with its own thread, package and value history. `repl-channel-eval` returns an `eval-result` whose `eval-result-entry` names the history entry, so later input can say `#v3:0`; `repl-channel-inspect` inspects an entry. After a debugger abort the next `repl-channel-eval` waits until the channel thread has finished dropping queued input (Slynk sends the prompt first, then drains), via the backend's `:channel-mode` and `:find-channel` RPCs. Swank signals `repl-not-supported`.
- **Events:** `(setf repl-event-listener)` gets `(kind data)` from the reader thread for `:output`, `:debug`, `:debug-return`, `:indentation` (Swank/Slynk indentation updates, also kept in `repl-indentation`) and `:channel`. A failing listener becomes a warning, never a dead connection.
- **Conditions:** `repl-timeout` (restarts `keep-waiting`, `interrupt`); a caller that unwinds from it abandons the request (its late reply is dropped, `wire-await` on the id reclaims it), `repl-connection-error`, `repl-spawn-error` (with the image's output), `repl-remote-error`, `repl-protocol-error`, `repl-not-supported`.
- **Timeouts:** the connection is an [io-socket](https://github.com/egao1980/io-protocol#io-socket-deadline-bounded-socket-streams) `deadline-stream` (a non-blocking socket whose every wait is bounded) on every OS. `open-wire-connection` takes `:connect-timeout` and `:write-timeout` (seconds or `nil`); `repl-connect` / `repl-spawn` use the defaults, which you can rebind:

  | Variable | Default | |
  |----------|---------|--|
  | `*connect-timeout*` | `30` | The TCP connect. A host that never answers fails with `repl-connection-error`. |
  | `*write-timeout*` | `60` | Idle window of each send: every octet sent restarts it, so a large form to a reading image never trips it. An image that stops reading drops the connection (the frame is cut short) with `repl-connection-error`. |
  | `*repl-timeout*` | `60` | Each request's wait for its reply (`:timeout` per call), signalled as `repl-timeout` with `keep-waiting` / `interrupt`. |

  There is no socket read timeout: the reader thread waits for events as long as the connection lives, so a long evaluation is bounded only by its request's `:timeout` (and a caller that keeps waiting can wait forever). Swank and Slynk have no connect handshake; a server that accepts and stays silent is caught by the first request's `:timeout` (lisp-mcp asks for `repl-connection-info` right after connecting). `repl-connection-error-cause` gives the io-socket condition (`io-socket:io-connect-timeout`, `io-write-timeout`, `io-socket-error`) or the usocket resolver error. A Slynk channel's dedicated output socket is still a plain usocket stream on its own thread.
- **Spawning:** `repl-spawn` runs `*default-image-command*` (`ros +Q run --`: no Quicklisp) with forms that load the server and write its port file. It needs a `process-protocol` backend. Servers load with `asdf:load-system`; `system-registry-form` puts the directories where this image finds them (the cl-repo install tree) in front of the child's own source registry, which is kept (a `cl-repo run --` command prefix composes). The program is looked up on `PATH` (`find-program`), trying `.exe`/`.cmd`/`.bat` on Windows. When the default `ros` is not found, the image is this Lisp's own runtime and core (SBCL), without init files. `project-image-command` gives the command for a project directory: with an `.asd` at its top and `cl-repo` on `PATH`, `cl-repo run -- <command>`, so the image starts with the project's source registry (the checkout and the systems `cl-repo sync` installed) and cl-repo's fasl root. Callers that spawn for a project (lisp-mcp) use it; without it `asdf:load-system` of the project enters the debugger with `MISSING-COMPONENT`.
- **Shared layer:** `swank-family-connection` implements every GF once. A backend supplies an `rpc-symbol` table and spawn forms.
- **Conformance:** `repl-protocol/conformance` is one suite that every backend runs against a spawned image.

## License

MIT
