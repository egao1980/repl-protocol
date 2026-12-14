# repl-protocol

CLOS protocol for a session with a live runtime: eval, output, debugger, inspector, compiler notes, look-up, trace, threads. It started with Lisp images; since 0.4.0 the core is language-neutral and a connection reports its **capabilities**, so Python, JavaScript, shell and PowerShell sessions fit the same API. Nick: `stack-repl`. Third pillar of [`lisp-mcp`](https://github.com/egao1980/lisp-mcp).

| Backend | Wire |
|---------|------|
| [`repl-backend-swank`](https://github.com/egao1980/repl-backend-swank) | SLIME Swank |
| [`repl-backend-slynk`](https://github.com/egao1980/repl-backend-slynk) | Sly Slynk |
| [`repl-backend-python`](https://github.com/egao1980/repl-backend-python) | CPython, a stdlib helper on a loopback socket |
| [`repl-backend-shell`](https://github.com/egao1980/repl-backend-shell) | bash, zsh, sh: one long-lived shell process |
| [`repl-backend-cdp`](https://github.com/egao1980/repl-backend-cdp) | Node.js and browser pages, Chrome DevTools Protocol |
| [`repl-backend-powershell`](https://github.com/egao1980/repl-backend-powershell) | PowerShell 7 (5.1 without the debugger), a helper script |

Measured capability matrix and a recorded run: [cl-stack-demos `harness/repl`](https://github.com/egao1980/cl-stack-demos/tree/main/harness/repl).

| System | What |
|--------|------|
| `repl-protocol` | Core: types, generic functions, capabilities, `session-connection`. Depends on alexandria and bordeaux-threads only. |
| `repl-protocol/swank-family` | Shared layer of the two Lisp backends: wire format, socket connection, image spawn. Was part of the core before 0.4.0; backends depend on it. |
| `repl-protocol/conformance` | The conformance suites (below). |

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
- **Concurrent calls (0.11.0, #60).** Several threads may call on one connection (lisp-mcp serves each request on its own thread). Each call gets its own result and output. `repl-concurrent-p conn` says whether the backend's wire runs calls side by side: Swank, Slynk, Python, shell and PowerShell do; on any other connection (the default, e.g. CDP) repl-protocol gives the calls one at a time. Debugger calls (`repl-backtrace`, `repl-frame-*`, `repl-eval-in-frame`, `repl-invoke-restart`, `repl-step`, `repl-return-from-frame`, `repl-restart-frame`, `repl-inspect-frame-var`, `repl-inspect-condition`, and `repl-eval` with a debugger's `:thread`) take turns on every connection: they act on the innermost stop, so two restarts at once each leave one stop. The rule: a call keeps the connection's turn until it returns. An evaluation that enters the debugger returns its `debugger-state` and so gives the turn back: the next debugger call never waits for it. A restart that resumes a long computation keeps the turn until that request returns, stops again or times out. `repl-interrupt`, `repl-list-threads` and the bookkeeping readers (`repl-output`, `repl-events`, `repl-debugger-state(s)`) never wait. A call that cannot get the turn within its `:timeout` (default `*repl-timeout*`) signals `repl-timeout` with `keep-waiting`. The conformance suites check all this (`run-concurrency-conformance`, phrase `:concurrent`).
- **Inspector and debugger turns (0.12.0, #63).** The inspector is one per connection, so inspector calls (`repl-inspect`, `repl-inspect-result`, `repl-inspect-part`, `repl-inspector-action`, `repl-inspector-pop`, `repl-inspector-next`) take turns on every connection too. A sequence that must not interleave with other threads holds the turn with `with-repl-turn`; this thread's own calls inside go ahead:

  ```lisp
  (stack-repl:with-repl-turn (conn)
    (let ((view (stack-repl:repl-inspect conn "(list 1 2 3)")))
      (stack-repl:repl-inspect-part conn 1)
      (stack-repl:repl-inspector-pop conn)))   ; → VIEW's object again
  ```

  A thread that enters the host's debugger while it holds the turn (an unhandled error in a call) gives the turn up first, so other calls go on while it sits there; after that it runs without the turn.
- **Locked package (0.12.0, #20).** Backends `:use` `repl-protocol`. On SBCL the package is locked, so a backend's `defun`, `defmacro`, `flet` or `defstruct` of a protocol name (`parse-location`, `find-program`, …) signals `sb-ext:package-lock-violation` instead of replacing the helper for the whole image. `defmethod` on the protocol's generic functions stays allowed; loading a newer version unlocks it while its `defpackage` runs.
- **Redefining in a frame (0.12.1, #26).** `repl-eval-in-frame` of a `defun` of an existing function returns the name; the redefinition warning is output and the stop stays (same `debugger-state`). The conformance suite checks it. On abort, Slynk and Swank report the last condition signalled during the request, so an abort's reason can name a warning that did not cause it.
- **Frame eval value (0.12.2, #68).** `repl-eval-in-frame` returns the printed value without wrapping newlines on both Swank and Slynk (Swank's pprint added them). The conformance suite checks it.
- **Frame eval values (0.12.3, #70).** `repl-eval-in-frame` prints each value with `prin1`, one per line, the same on Swank and Slynk: `42` (no `#x2A` radix echo from Slynk), `(values 1 2)` gives `"1\n2"`, no values gives `""`. The conformance suite checks it.
- **Capability gaps (0.13.0, #40).** `(repl-capability-gaps conn)` gives what this runtime lacks against its kind, as `(capability . reason)`; none of them is in `repl-capabilities`, and the operation signals `repl-not-supported`. Swank and Slynk images: ECL has no `:eval-in-frame` (its backend's `si:eval-with-env` segfaults in 26.5.5), `:restart-frame` or `:return-from-frame`; ABCL has none of the three; CCL has no `:restart-frame` or `:return-from-frame` (`apply-in-frame` is missing on ARM64, bitrotted on x86-64); `:step` is SBCL only. Where `:eval-in-frame` is missing, `repl-eval` with the debugger's `:thread` sees the stopped thread's bindings. The conformance suites skip each gap with its reason and decide by what the image reports, not by the host Lisp's features. ABCL's `(:function-name n)` locations get their line the way SLIME finds them.
- **Questions from the image (0.5.0).** An interactive restart or prompt never hangs. `:read-from-minibuffer` and `:y-or-n-p` are answered with `wire-prompt-function` (`(kind thread tag prompt)`, default `nil`, what SLIME sends for C-g); `:read-string` with `wire-read-string-function` (default `""`, end of file). Swank without its REPL contrib reads `*standard-input*` and `*query-io*` from the image's own stdin, so a Swank connection binds both to end-of-file input when it opens (`wire-after-open`). SBCL's `USE-VALUE` on an undefined function then gives a second debugger level (`END-OF-FILE`) at once; call the restart from code instead: `(invoke-restart 'use-value …)` with `repl-eval-in-frame`.
- **Eval in a thread (0.8.0):** `repl-eval conn string :thread id` runs the request in that image thread. Pass `debugger-state-thread` to evaluate inside a pending debugger with the stopped thread's dynamic bindings (a fallback where `repl-eval-in-frame` cannot see locals); the debugger stays. `nil` or `t` (default): a new request thread. Swank and Slynk honor it; backends without threads ignore it.
- **Stepping:** `repl-step conn frame :mode :into|:next|:out` resumes the stepper (code compiled with `(debug 3)`, entered with `cl:step`) and returns the next stop or the result.
- **Restarts with arguments (0.9.0):** `repl-invoke-restart conn i :arguments '("(+ 40 2)") :package "CL-USER"` evaluates the forms in the debugger's thread and calls the restart with their values, without its interactive reader (no prompt). A failing form opens a deeper level. `restart-info-arguments` says whether a restart takes any: `:none`, `:some` or `:unknown` (SBCL reads the lambda list; elsewhere an `:interactive` reader or the CLHS standard restarts decide). Needs the `:restart-arguments` capability (Swank, Slynk); other backends signal `repl-not-supported`.
- **Resumed requests (0.9.0):** `repl-restart-frame` and `repl-return-from-frame` return what the interrupted request gives next (an `eval-result` or the next `debugger-state`), like `repl-invoke-restart`. So does `repl-eval-in-frame`, or `repl-eval` with a debugger's `:thread`, when the code itself restarts or returns from a frame.
- **Pending levels (0.9.0):** `repl-debugger-states conn` lists every pending `debugger-state`, innermost first (a fresh list).
- **Restart readers (0.10.0):** `restart-info-interactive-p` says whether a restart has its own `:interactive` reader: `t`, `nil` or `:unknown`. A plain `repl-invoke-restart` runs that reader, which asks for each value with the restart's own prompt (`:read-from-minibuffer`, answered by `wire-prompt-function`); a restart with required arguments and no reader needs `:arguments`. SBCL, CCL, ECL and ABCL say `t` or `nil` (0.10.1); other Lisps `:unknown`, apart from ABORT, CONTINUE and MUFFLE-WARNING. `restart-info-arguments` is `:some` only for a required parameter or a reader: a restart with only `&optional` / `&rest` (Slynk's ABORT) is `:none`.
- **Re-sent levels (0.10.0):** Slynk sends `:debug` again for a level an ABORT returns to. That level keeps its `debugger-state` (same object, restart classes, interrupted request), so a restart invoked there returns the interrupted request's values.
- **Forms for other Lisps (0.10.2):** what the host prints for an image (`repl-load-system`, a channel's `in-package`, the registry form, the port file a backend's start form names) uses plain string syntax, so SBCL base-strings no longer reach CCL, ECL or ABCL as `#A((n) BASE-CHAR …)` when the caller prints readably. `:step` is claimed only for SBCL images (Swank and Slynk step only there); elsewhere `repl-step` signals `repl-not-supported`. On a server without channels (Swank), `repl-open-channel` refuses as `repl-open-channel`, which `operation-capability` maps to `:channels` (0.10.3).
- **Source lines (0.10.4):** a `source-location` from Swank or Slynk has `source-location-line` (1-based) even though they send only a position: the host reads the file (once, cached while its date and length stay the same) and finds the line the way SLIME does. The position is tried as Emacs characters and as file octets (what SBCL and CCL send), checked against the snippet; when neither matches, the snippet nearest to it wins. A file with an Emacs `coding: latin-1` cookie, or one that is not valid UTF-8, is read as Latin-1; a CR is a character. `source-location-position` then becomes the character offset. A buffer, a missing or unreadable file, or a position past the end gives `line` NIL and keeps the position as sent.
- **Channels** (Slynk): `repl-open-channel` gives a separate REPL with its own thread, package and value history. `repl-channel-eval` returns an `eval-result` whose `eval-result-entry` names the history entry, so later input can say `#v3:0`; `repl-channel-inspect` inspects an entry. After a debugger abort the next `repl-channel-eval` waits until the channel thread has finished dropping queued input (Slynk sends the prompt first, then drains), via the backend's `:channel-mode` and `:find-channel` RPCs. Swank signals `repl-not-supported`.
- **Events:** `(setf repl-event-listener)` gets `(kind data)` from the reader thread for `:output`, `:debug`, `:debug-return`, `:indentation` (Swank/Slynk indentation updates, also kept in `repl-indentation`), `:channel` and `:closed` (0.6.0: a reason string, once, when the image ends the connection: it exited or its socket closed; `repl-disconnect` sends none). A failing listener becomes a warning, never a dead connection.
- **Conditions:** `repl-timeout` (restarts `keep-waiting`, `interrupt`); a caller that unwinds from it abandons the request (its late reply is dropped, `wire-await` on the id reclaims it), `repl-connection-error`, `repl-spawn-error` (with the image's output), `repl-remote-error`, `repl-protocol-error`, `repl-not-supported`.
- **Timeouts:** the connection is an [io-socket](https://github.com/egao1980/io-protocol#io-socket-deadline-bounded-socket-streams) `deadline-stream` (a non-blocking socket whose every wait is bounded) on every OS. `open-wire-connection` takes `:connect-timeout` and `:write-timeout` (seconds or `nil`); `repl-connect` / `repl-spawn` use the defaults, which you can rebind:

  | Variable | Default | |
  |----------|---------|--|
  | `*connect-timeout*` | `30` | The TCP connect. A host that never answers fails with `repl-connection-error`. |
  | `*write-timeout*` | `60` | Idle window of each send: every octet sent restarts it, so a large form to a reading image never trips it. An image that stops reading drops the connection (the frame is cut short) with `repl-connection-error`. |
  | `*repl-timeout*` | `60` | Each request's wait for its reply (`:timeout` per call), signalled as `repl-timeout` with `keep-waiting` / `interrupt`. |

  There is no socket read timeout: the reader thread waits for events as long as the connection lives, so a long evaluation is bounded only by its request's `:timeout` (and a caller that keeps waiting can wait forever). Swank and Slynk have no connect handshake; a server that accepts and stays silent is caught by the first request's `:timeout` (lisp-mcp asks for `repl-connection-info` right after connecting). `repl-connection-error-cause` gives the io-socket condition (`io-socket:io-connect-timeout`, `io-write-timeout`, `io-socket-error`) or the usocket resolver error. A Slynk channel's dedicated output socket is still a plain usocket stream on its own thread.
- **Spawning:** `repl-spawn` runs `*default-image-command*` (`ros +Q run --`: no Quicklisp) with forms that load the server and write its port file. It needs a `process-protocol` backend. Servers load with `asdf:load-system`; `system-registry-form` puts the directories where this image finds them (the cl-repo install tree) in front of the child's own source registry, which is kept (a `cl-repo run --` command prefix composes). The program is looked up on `PATH` (`find-program`), trying `.exe`/`.cmd`/`.bat` on Windows. The image is the same Lisp as this one (0.7.0): under Roswell the default gets `-L <impl>` from `ROS_OPTS`; when `ros` is not found, it is this Lisp's own runtime (SBCL, CCL, ECL), without init files: `current-lisp-command` gives that argv, or NIL on ABCL (exported in 0.11.2). `--noinform` goes only to SBCL. A command that names its own Lisp (`ros -L ccl-bin …`) keeps it, also as `*default-image-command*`, and the child never inherits `ROS_OPTS`; a `ros` child (or `cl-repo run -- ros …`) also gets no `SBCL_HOME`, `CMUCLLIB` or `CCL_DEFAULT_DIRECTORY` from this Lisp's Roswell run (0.10.5). `:env` still wins. `project-image-command` gives the command for a project directory: with an `.asd` at its top and `cl-repo` on `PATH`, `cl-repo run -- <command>`, so the image starts with the project's source registry (the checkout and the systems `cl-repo sync` installed) and cl-repo's fasl root. Callers that spawn for a project (lisp-mcp) use it; without it `asdf:load-system` of the project enters the debugger with `MISSING-COMPONENT`.
- **Capabilities:** `(repl-capabilities conn)` gives keywords from `*capabilities*` (`known-capabilities` lists them in table order); `repl-capability-p`, `operation-capability` (which capability a protocol function needs), `capability-operations`. They are per connection. An operation without its capability signals `repl-not-supported`: every protocol function has a default method that does, so a backend defines only what its runtime can do (`define-unsupported` for its own additions).

  | Group | Keywords |
  |-------|----------|
  | Eval | `:eval` `:output` `:interrupt` `:eval-context` `:namespaces` |
  | Load | `:load-unit` `:reload-unit` |
  | Redefine | `:compile-string` `:compile-file` `:compiler-notes` `:redefine-function` `:redefine-class-in-place` `:patch-live-frame` |
  | Debug | `:break-on-error` `:backtrace` `:frame-locals` `:frame-source` `:eval-in-frame` `:step` |
  | Resume | `:restarts` `:restart-arguments` `:restart-frame` `:return-from-frame` |
  | Inspect | `:inspect` `:inspect-actions` `:inspect-frame-var` `:inspect-condition` |
  | Look-up | `:describe` `:documentation` `:arglist` `:completions` `:apropos` `:find-definitions` `:xref` `:macroexpand` |
  | Trace | `:trace-function` `:trace-all` `:trace-values` |
  | Runtime | `:threads` `:kill-thread` `:channels` |

  Swank and Slynk have all of them except `:trace-all` and `:trace-values`, less the image's gaps (`repl-capability-gaps`); `:channels` is Slynk only.
- **Context:** every operation that takes `:package` also takes `:context`, the place names resolve in for one call: a package in Lisp, a module in Python, an execution context in JavaScript, a directory in a shell. `connection-info-language` and `connection-info-context` say what the session is.
- **Trace:** `repl-trace conn "name"` / `repl-untrace conn "name"` (or `:all`). Entries come as `:trace` events where the runtime keeps them apart, else in the output. In a Lisp image this is `cl:trace`; an evaluation's `*trace-output*` is captured with its output.
- **Writing a backend:** subclass `session-connection` for buffered output, queued events, the listener and the debugger stack (`session-note-output`, `session-note-event`, `session-enter-debugger`, `session-leave-debugger`, `session-require-debugger`, `session-debuggers`; `session-note-closed` when the runtime goes away, which sends `:closed`). Every `debugger-state` offers a restart whose name contains `ABORT`. An error in a runtime without `:break-on-error` is an aborted `eval-result` with the message as its reason.
- **Shared layer:** `swank-family-connection` implements every GF once. A backend supplies an `rpc-symbol` table and spawn forms.
- **Conformance:** `repl-protocol/conformance` has two suites. `run-capability-conformance conn phrases` works for any runtime: `phrases` are snippets in the runtime's language (`*lisp-phrases*` is the Lisp set; the keys are listed in `tests/conformance.lisp`), each check runs when the connection claims the capability, a claimed capability that does not deliver fails, and an operation without its capability must refuse. `run-conformance conn` is the Lisp suite (restarts, nested levels, channels) and runs the first one too.

## License

MIT
