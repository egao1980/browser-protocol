# browser-protocol

Lispy **CLOS** headless-browser API for [cl-stack](https://github.com/egao1980/cl-stack) — CDP JSON `{id, method, params}`, a mock backend, and a computer-use loop over `llm-protocol`.

| System | Role | Repo |
|--------|------|------|
| `browser-protocol` (`stack-browser`) | Protocol / CDP client / mock / computer-use | this repo |
| `browser-protocol/capability` | `:world` browser adapter | this repo |
| `browser-protocol/launch` | `launch-browser` / `with-browser` / `connect-cdp`: Chrome, Chromium or Edge over a CDP websocket | this repo |
| `browser-protocol/record` (`stack-browser/record`) | Record a page with sound into one MP4: screencast frames, the page's Web Audio, external WAV clips (0.3.0, BR1; pause and clip ends 0.4.0) | this repo |

Chromium conceptually runs *inside* an A9 `compute-protocol` sandbox. A compute backend slot is accepted; podman is **not** required. CDP I/O goes through `send-fn` / `recv-fn` (JSON text, hash-tables or plists), so tests need no browser. `browser-protocol/launch` wires them to a real browser.

JSON goes through [`json-protocol`](https://github.com/egao1980/json-protocol) (any backend; its built-in one by default: objects → string-key hash-tables, `false` → `NIL`, `null` → `:null`), screenshot / PDF base64 through [`encoding-protocol`](https://github.com/egao1980/encoding-protocol). Malformed JSON or base64 from the browser is a `browser-error` whose `browser-error-cause` is the stack condition.

## Launch a real browser (0.2.0)

```lisp
(asdf:load-system "browser-protocol/launch")

;; Playwright: with sync_playwright() as p: b = p.chromium.launch(); page = b.new_page()
(stack-browser:with-browser (b)                 ; headless, temporary profile
  (stack-browser:navigate b "https://example.com") ; waits for the load event
  (stack-browser:eval-js b "document.title")       ; => "Example Domain"
  (stack-browser:screenshot b))                    ; PNG octets

(let ((b (stack-browser:launch-browser :headless nil :args '("--window-size=1280,800"))))
  (unwind-protect (stack-browser:navigate b "https://example.com" :wait-until :domcontentloaded)
    (stack-browser:close-browser b)))            ; Browser.close, process tree stopped, profile deleted

;; An already running browser (chrome --remote-debugging-port=9222):
(stack-browser:connect-cdp "ws://127.0.0.1:9222/devtools/browser/<id>") ; close-browser only detaches
```

`launch-browser` finds the browser with `find-browser-executable` (`CHROME_PATH`, the usual macOS / Windows install paths, then `google-chrome`, `chromium`, … on `PATH`), starts it with `--remote-debugging-port=0` and a temporary `--user-data-dir`, reads the port from `DevToolsActivePort`, opens the browser websocket (`ws-protocol`, websocket-driver backend) and attaches to a page target with a flattened session. Keys: `:executable` `:headless` (default `t`) `:args` `:user-data-dir` (kept on close) `:url` `:timeout` (seconds, start and each command; default 30) `:sandbox` (`nil` adds `--no-sandbox`; the default as root). It always passes `--use-mock-keychain`, as Puppeteer and Playwright do: on macOS under a HOME with no login keychain (a CI runner's fresh HOME) Chrome otherwise waits on a keychain dialog and every network request hangs (0.4.1, #22). The browser's output goes to `chrome.log` in the temporary directory, and its last lines are in the error when it fails to start (`browser-error-log-tail`). The process runs in its own process group (`process-protocol`), so close stops its helpers too. A launched browser still open when the image exits (`uiop:quit`, the end of a `--non-interactive` script, an unhandled error there) or dumps itself is stopped by an exit hook (`process-protocol`, on SBCL, CCL, ECL and ABCL; 0.4.3, #26), and its temporary files go (0.4.0). A Lisp killed with SIGKILL runs no hook: a small watchdog process next to the browser (`sh`; `cmd` on Windows) sees its pipe from the Lisp close, stops the browser and deletes the files (0.5.0, #21).

## Page options (0.4.0)

```lisp
(stack-browser:screenshot b :full-page t)                  ; whole scrollable page
(stack-browser:screenshot b :selector "#chart" :format :jpeg :quality 80)
(stack-browser:screenshot b :clip '(:x 0 :y 0 :width 400 :height 300))
(stack-browser:print-pdf b :prefer-css-page-size t :print-background t) ; @page { size: A4 } wins
(stack-browser:print-pdf b :page-size :a4 :margins 0.5 :landscape t)    ; inches
(stack-browser:set-input-files b "input[type=file]" '(#p"/tmp/report.csv"))
(stack-browser:eval-js b "fetch('/api').then(r => r.status)") ; promises are awaited
```

`print-pdf` sends only the options given, so no options keep Chrome's defaults (Letter, 0.4 in margins). The mock backend records options (`mock-browser-screenshot-options`, `mock-browser-pdf-options`, `mock-browser-input-files`).

`screenshot` (0.4.2, #23) restores the root scrollbar and layout after a `:full-page`, `:clip` or `:selector` shot: Chrome's `captureBeyondViewport` hides scrollbars and leaves the layout scrollbar-less unless it is laid out again, so when the layout viewport grows the backend sends a one-pixel device-metrics override and clears it. The capture's temporary layout (and that restore) can fire page `resize` events; the final layout is the one from before the call.

## Page tests (0.5.0)

```lisp
(stack-browser:installed-browsers)                       ; => ((:chrome . "/Applications/…") (:edge . "…"))
(stack-browser:with-browser (b :browser :edge)           ; by name; the default is the first installed
  (stack-browser:with-page-log (log b)                   ; start it before navigate
    (stack-browser:navigate b "http://127.0.0.1:8080/")
    (stack-browser:wait-for b "document.querySelector('#ready')") ; a JS expression until it is true
    (stack-browser:click-element b "button" :text "Save") ; a real mouse click
    (stack-browser:type-text b "Ada" :selector "#name")
    (stack-browser:wait-for b (lambda () (stack-browser:page-log-requests log)) :timeout 5)
    (stack-browser:page-log-errors log)                  ; uncaught errors: page-error-text / -url / -line
    (stack-browser:page-log-console log)                 ; console-message-level / -text / -url / -line
    (mapcar #'stack-browser:network-request-url (stack-browser:page-log-requests log))))
```

- `wait-for`: a JavaScript expression until its value is true, or a function until it returns true; → the value. A `browser-error` on the way counts as "not yet"; past `:timeout` it is a `browser-timeout` whose `browser-error-cause` is the last one.
- `start-page-log` / `stop-page-log` / `with-page-log`: console messages (Chrome's own too: failed loads, Content-Security-Policy violations), uncaught errors and network requests (`network-request-url` `-method` `-type` `-status` `-error`; a redirect is its own request, WebSockets are included) of the page, across navigations. Requests of other targets (a worker, an out-of-process iframe) are not seen.
- `click-element`: scrolls the element into view and clicks its middle with the mouse, so the page gets trusted events (`click :selector` calls the element's `click()`). `:text`, `:button`, `:count`; an element that is missing, not shown or covered is a `browser-error` (`:force t` clicks anyway).

**Plist params.** `cdp-call` params may be a hash-table, plist or alist. A key spelled as Lisp code is camelCased (`:request-id` → `requestId`, `:url-pattern` → `urlPattern`); a key with lowercase letters keeps them (`:|requestId|`); strings stay as they are. Plists nest, also inside lists and vectors: `(cdp-call b "Fetch.enable" (list :patterns (vector (list :url-pattern "*"))))`.

**Replies and events.** `cdp-call` sends a command and returns the result of the reply with its id. Whoever reads the transport files what it reads: a reply goes to the command waiting for that id (a reply to an abandoned command is dropped), an event goes to a buffer (`*cdp-event-buffer-limit*`, default 1000) and then to its `on-cdp-event` handlers (`(on-cdp-event b "Network.requestWillBeSent" (lambda (params) …))`, removed with `off-cdp-event`). `wait-for-cdp-event` takes its event from that buffer. A handler given with `:consume t` (or a predicate on the params) keeps its events out of the buffer: for streams only it wants, like screencast frames. `pump-cdp-events` reads and dispatches for `:timeout` seconds while there is no command to send; call it in a loop on a thread of its own for a steady reader. Handlers then run on that thread, which sees global values of specials only. One thread reads at a time; other threads wait until it files something, each until its own deadline. Handlers run on the reading thread with no lock held, so a handler may send commands itself (Playwright's `page.route` + `route.continue_()` is a `Fetch.requestPaused` handler that calls `Fetch.continueRequest`): replies and events it reads still reach the commands and waits they belong to, and several threads can share one backend. An error from a handler propagates from the call that read the event. `*cdp-receive-timeout*` is bound around each `recv-fn` call so a custom transport can time out; `recv-fn` returning `NIL` means the transport closed (`browser-disconnected`).

**JavaScript values.** `eval-js` (and `dom-snapshot`) evaluate with `returnByValue` and `awaitPromise` (a Promise's value is the result; a rejection signals `browser-error`; for the Promise RemoteObject itself use `cdp-call` `Runtime.evaluate`) and map the RemoteObject: its value as json-protocol decodes it (`false` → `NIL`, `null` → `:null`, arrays → vectors, objects → hash-tables), `undefined` → `NIL`, a BigInt → an integer, `-0` → `-0.0d0`, `NaN` / `Infinity` / `-Infinity` → `:nan` / `:infinity` / `:-infinity`; a value Chrome cannot serialize (a function) comes back as the RemoteObject hash-table. A JavaScript exception signals `browser-error` with its text, as Playwright's `evaluate` raises; `click` / `type-text` on a selector that matches nothing signal it too. To send JSON `false` in `cdp-call` params use `NIL` (json-protocol's convention).

**`navigate`** takes Playwright's `:wait-until`: `:load` (default), `:domcontentloaded`, `:commit` / `nil` (return on the `Page.navigate` reply), and `:timeout` (seconds, default `cdp-timeout`). It sends `Page.enable` once per backend. It waits for the document its own navigation committed: the backend follows the main frame's documents in the order their events are read. A main-frame `Page.frameNavigated` starts a document with its `loaderId`, and the `Page.domContentEventFired` / `Page.loadEventFired` that follow (or a `Page.lifecycleEvent` with that `loaderId`) belong to it. So the load event of the previous page, still unread after a `:commit` or `:domcontentloaded` navigation, does not end the next navigation. If a script replaces the document before it loads, `navigate` waits for the new document's load, like Playwright's `goto`. A peer that never sends a main-frame `Page.frameNavigated` cannot be followed this way; for it, the first load event read after the reply ends the wait. A failed navigation (`errorText`, e.g. `net::ERR_NAME_NOT_RESOLVED`) signals `browser-error` with the URL; a same-document navigation (`#fragment`) has nothing to wait for. Past the timeout: `browser-timeout`. Once `navigate` returns, its load events are no longer in the buffer, so a later `wait-for-cdp-event` waits for the next one.

## Record a page with sound (0.3.0, BR1)

> **Implemented.** The file headers under `src/record/` are the specification and `tests/record/` is the suite the sources pass. Brief: [cl-stack `docs/capabilities/browser.md`, BR1](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/browser.md#br1-page-recording-with-sound-030).

```lisp
(asdf:load-system "browser-protocol/launch")
(asdf:load-system "browser-protocol/record")

(stack-browser:with-browser (b :args '("--autoplay-policy=no-user-gesture-required"))
  (stack-browser/record:with-recording (r b)          ; screencast + Web Audio tap
    (stack-browser:navigate b "https://example.test/tone")
    (stack-browser:click b :selector "#play")
    (sleep 3)
    ;; a WAV on the recording's clock (seconds from the first frame), or :epoch
    (stack-browser/record:add-audio-file r #p"voice.wav" :at 1.5)
    ;; a fake microphone that stopped after 8 s: cut there (or :end, :loop t)
    (stack-browser/record:add-audio-file r #p"mic.wav" :epoch started :duration 8)
    ;; a full-page screenshot resizes the page: keep it out of the film
    (stack-browser/record:with-recording-paused (r)
      (stack-browser:screenshot b :full-page t))
    (stack-browser/record:stop-recording r)
    (stack-browser/record:write-video r #p"page.mp4") ; H.264 + AAC, ffmpeg
    (stack-browser/record:discard-recording r)))      ; delete the frames
```

- **Video:** `Page.startScreencast` (JPEG), every frame kept with its `metadata.timestamp` and acked; `write-video` turns them into a constant frame rate (`:fps`, default 30): slot k shows the frame current at k/fps, the last frame held until the recording stopped (`:tail`). Even dimensions, yuv420p, `+faststart`.
- **Page audio:** a tap injected over CDP (`Page.addScriptToEvaluateOnNewDocument` and `Runtime.evaluate`; not subject to the page's CSP, and it loads nothing a strict CSP would refuse) patches `AudioNode.prototype.connect`, so whatever a page sends to an `AudioContext`'s destination also reaches a `ScriptProcessorNode`. 16-bit PCM chunks of 2048 frames come back through `Runtime.addBinding` as they are produced, placed by `getOutputTimestamp()` on the frames' clock. `<audio>` / `<video>` elements are not captured.
- **Mix and mux:** audio-protocol resamples to 48 kHz, places every track and clip at its exact sample, sums and clamps; ffmpeg (`FFMPEG_PATH`, `PATH`, or `*ffmpeg-program*`) runs through process-protocol. No audio at all gives a video without an audio stream.
- **Pause:** `pause-recording` / `resume-recording` / `with-recording-paused` stop and restart the screencast (same parameters); the last frame holds meanwhile, page audio keeps running (0.4.0).
- **Threads:** the recording's reader thread runs the backend's other event handlers too, without the caller's `let` bindings, and maybe at the same time as the caller's thread. `:initial-bindings` (an alist of symbol and value) gives it bindings; shared state needs a lock.
- **Conditions:** `recording-stopped` (`continue`), `recording-no-frames` (`use-value`, `continue`), `ffmpeg-error` / `ffmpeg-not-found` with the stderr tail (`retry`, `use-value`), all `browser-error`s; dropped frames or payloads are `recording-warning`s, also kept in `recording-warnings`.

```sh
cl-repo test browser-protocol/record   # live tests skip without Chrome / ffmpeg
```

## Without a browser

```lisp
(asdf:load-system "browser-protocol")

(let ((b (stack-browser:make-mock-browser-backend)))
  (stack-browser:navigate b "https://example.test")
  (stack-browser:click b :selector "#go")
  (stack-browser:screenshot b))

;; CDP commands without Chromium:
(stack-browser:encode-cdp-command 1 "Page.navigate"
                                  '(:url "https://example.test"))

(let ((b (stack-browser:make-cdp-browser-backend
          :send-fn #'send-over-ws
          :recv-fn #'recv-from-ws)))
  (stack-browser:navigate b "https://example.test"))
```

| Role | GF / fn | In-tree |
|------|---------|---------|
| page | `navigate` `dom-snapshot` `screenshot` `click` `type-text` `scroll` `eval-js` `print-pdf` `set-input-files` | `mock-browser-backend`, `cdp-browser-backend` |
| session | `connect-browser` `close-browser` `list-targets` | same |
| CDP | `encode-cdp-command` / `decode-cdp-message` | hash-table `{id, method, params}` |
| computer use | `computer-use-step` / `computer-use-loop` | screenshot → `llm-image-part` → action tools |
| capability | `navigate` / `screenshot` / … on `browser-adapter` | `browser-protocol/capability` |

`screenshot` and `print-pdf` return `(vector (unsigned-byte 8))`. `dom-snapshot` is a string or node plist.

Conditions: `browser-error`, `browser-timeout`, `browser-disconnected`. Operations establish `retry` and `use-value`.

`browser-disconnected` says why (0.5.0): `browser-disconnected-process-status` is `:exited` (with `browser-disconnected-exit-code`), `:running` (only the connection ended) or `nil` (not a browser `launch-browser` started); `browser-disconnected-close-code` / `-close-reason` come from the websocket's Close frame; `browser-error-log-tail` has the last lines the browser wrote. The report prints all of it.

Logs and spans (0.5.0): with a `log-protocol` backend, info for a browser started and stopped (pid, port), warn for a lost connection (close code, reason, whether the browser runs, exit code), for the first event dropped from a full buffer and for a recording a lost connection ended, debug per command (method, id, ms). With a `telemetry-protocol` backend, the spans `browser.launch`, `browser.navigate` (`url.full`) and `browser.command` (`cdp.method`). Neither has command params, typed text, scripts or page data; URLs are without user, query and fragment.

capability-protocol's `:world` has no `:browser`. `make-browser-catalogue` of the capability subsystem is a `:world` catalogue with it added and an adapter registered:

```lisp
(asdf:load-system "browser-protocol/capability")
(let* ((b (stack-browser:make-mock-browser-backend))
       (host (stack-browser:make-browser-catalogue b)))
  (capability-protocol:invoke-operation
   (capability-protocol:get-capability host :browser)
   'stack-browser:navigate "https://ex.test"))
```

Computer-use tools: `click`, `type`, `scroll`, `navigate`, `done`. `computer-use-loop` keeps the conversation (0.5.0): each step sees the earlier calls and their results, and the newest screenshot only. Bad arguments, an unknown action or a `browser-error` become an error result the model can answer (`:error` in `computer-use-step-actions`); `browser-disconnected` ends the loop. With `computer-use-step`, pass the last step's `computer-use-step-turns` as `:turns`. Image *input* wire encoding lives in `llm-protocol-openai` / `llm-protocol-anthropic` (`encode-image-part`). Image generation is out of scope.

## License

MIT — see [LICENSE](LICENSE).
