(in-package #:browser-protocol)

;;; browser-protocol/launch (#2): Chrome / Chromium / Edge over CDP on a
;;; websocket (ws-protocol), started as a process (process-protocol).
;;; Playwright's chromium.launch() / new_page() and connect_over_cdp().
;;;
;;; LAUNCH-BROWSER starts the browser headless with its own temporary profile
;;; and --remote-debugging-port=0, reads the port from DevToolsActivePort in
;;; the profile, opens the browser websocket and attaches (flatten) to a page
;;; target: one socket, page commands carry the sessionId. CLOSE-BROWSER sends
;;; Browser.close, stops the process tree and deletes the temporary files.
;;; A launched browser still open when the image exits (or dumps itself) is
;;; stopped and its files deleted by an exit hook (#7), and by a watchdog
;;; process when the Lisp dies without running exit hooks (SIGKILL, #21).

(defparameter *browser-executable-candidates*
  '("/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
    "/Applications/Chromium.app/Contents/MacOS/Chromium"
    "/Applications/Google Chrome Canary.app/Contents/MacOS/Google Chrome Canary"
    "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge"
    "C:/Program Files/Google/Chrome/Application/chrome.exe"
    "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe"
    "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe")
  "Absolute paths FIND-BROWSER-EXECUTABLE tries after CHROME_PATH.")

(defparameter *browser-executable-names*
  '("google-chrome" "google-chrome-stable" "chromium" "chromium-browser"
    "chrome" "microsoft-edge")
  "Program names FIND-BROWSER-EXECUTABLE looks up on PATH.")

(defun %on-path (name)
  (let ((file (if (uiop:os-windows-p) (concatenate 'string name ".exe") name)))
    (loop for dir in (uiop:split-string (or (uiop:getenv "PATH") "")
                                        :separator (if (uiop:os-windows-p) ";" ":"))
          for found = (and (plusp (length dir))
                           (probe-file
                            (uiop:merge-pathnames*
                             (uiop:parse-unix-namestring file)
                             (uiop:ensure-directory-pathname
                              (uiop:parse-native-namestring dir)))))
          when found
            return found)))

(defun %browser-name (program)
  "The browser PROGRAM (a path or a program name) is, or NIL."
  (let ((name (string-downcase (or (pathname-name (uiop:parse-native-namestring program)) ""))))
    (loop for (part browser) in '(("canary" :chrome-canary) ("edge" :edge)
                                  ("chromium" :chromium) ("chrome" :chrome))
          when (search part name)
            return browser)))

(defun installed-browsers ()
  "The browsers LAUNCH-BROWSER can start, best first: a list of (NAME . PROGRAM),
   NAME :CHROME, :CHROMIUM, :CHROME-CANARY, :EDGE or NIL (another program in
   $CHROME_PATH), PROGRAM a native namestring. Looks at $CHROME_PATH, then
   *BROWSER-EXECUTABLE-CANDIDATES*, then *BROWSER-EXECUTABLE-NAMES* on PATH."
  (let ((found '())
        (env (uiop:getenv "CHROME_PATH")))
    (flet ((add (program file)
             (when file
               (let ((native (uiop:native-namestring file)))
                 (unless (rassoc native found :test #'string=)
                   (push (cons (%browser-name program) native) found))))))
      (when (and env (plusp (length env)))
        (add env (probe-file env)))
      (dolist (path *browser-executable-candidates*)
        (add path (probe-file path)))
      (dolist (name *browser-executable-names*)
        (add name (%on-path name))))
    (nreverse found)))

(defun find-browser-executable (&optional name)
  "The program of the first of INSTALLED-BROWSERS, or of the first with NAME
   (:CHROME, :EDGE, ...). → native namestring, or NIL."
  (let ((browsers (installed-browsers)))
    (cdr (if name (assoc name browsers) (first browsers)))))

;;; --- websocket transport -------------------------------------------------

(defstruct (%inbox (:constructor %make-inbox ()))
  "Messages the websocket reader thread hands to the thread reading CDP."
  (lock (bt2:make-lock :name "browser-protocol cdp inbox"))
  (ready (bt2:make-condition-variable :name "browser-protocol cdp inbox"))
  (head '())
  (tail '())
  (closed nil))

(defun %inbox-push (inbox message)
  (bt2:with-lock-held ((%inbox-lock inbox))
    (let ((cell (list message)))
      (if (%inbox-tail inbox)
          (setf (cdr (%inbox-tail inbox)) cell)
          (setf (%inbox-head inbox) cell))
      (setf (%inbox-tail inbox) cell))
    (bt2:condition-notify (%inbox-ready inbox))))

(defun %inbox-close (inbox &key code reason error)
  "The socket closed. An :ERROR event comes before its :CLOSE: keep both."
  (bt2:with-lock-held ((%inbox-lock inbox))
    (let ((closed (%inbox-closed inbox)))
      (setf (%inbox-closed inbox)
            (list :code (or (getf closed :code) code)
                  :reason (or (getf closed :reason) reason)
                  :error (or (getf closed :error) error))))
    (bt2:condition-broadcast (%inbox-ready inbox))))

(defun %inbox-pop (inbox timeout)
  "→ the next message, or NIL once the socket closed and nothing is left.
   BROWSER-TIMEOUT after TIMEOUT seconds (NIL: wait)."
  (let ((deadline (%deadline timeout)))
    (bt2:with-lock-held ((%inbox-lock inbox))
      (loop
        (let ((cell (%inbox-head inbox)))
          (when cell
            (setf (%inbox-head inbox) (cdr cell))
            (unless (cdr cell)
              (setf (%inbox-tail inbox) nil))
            (return (car cell))))
        (when (%inbox-closed inbox)
          (return nil))
        (let ((left (%seconds-left deadline)))
          (when (and left (<= left 0))
            (error 'browser-timeout
                   :limit timeout
                   :message (format nil "no CDP message within ~,1fs" timeout)))
          (bt2:condition-wait (%inbox-ready inbox) (%inbox-lock inbox)
                              :timeout (and left (float left 1d0))))))))

(defparameter +chrome-log-name+ "chrome.log"
  "The browser's output, in the run directory.")

(defclass chrome-browser-backend (cdp-browser-backend)
  ((connection :initform nil :accessor %chrome-connection)
   (process :initarg :process :initform nil :accessor chrome-browser-process
            :documentation "process-protocol handle when LAUNCH-BROWSER started it.")
   (profile :initarg :profile :initform nil :accessor chrome-browser-profile
            :documentation "The --user-data-dir.")
   (run-directory :initarg :run-directory :initform nil :accessor %chrome-run-directory
                  :documentation "Temporary directory (profile, log) removed on close.")
   (watchdog :initform nil :accessor %chrome-watchdog
             :documentation "Process handle of %START-WATCHDOG's process.")
   (target-id :initform nil :accessor chrome-browser-target-id)
   (closing-p :initform nil :accessor %chrome-closing-p
              :documentation "True once we end the connection or the browser: no news then."))
  (:documentation
   "CDP over a websocket to Chrome / Chromium / Edge. From LAUNCH-BROWSER
    (CLOSE-BROWSER closes the browser) or CONNECT-CDP (CLOSE-BROWSER detaches
    and leaves the browser running)."))

(defun chrome-browser-backend-p (object)
  (typep object 'chrome-browser-backend))

(defun %log-tail (backend &key (lines 20) (octets 8192))
  "The last LINES lines (at most OCTETS octets) of BACKEND's chrome.log, or
   NIL when there is no log or it is empty."
  (let ((dir (%chrome-run-directory backend)))
    (handler-case
        (with-open-file (in (merge-pathnames +chrome-log-name+ (or dir (return-from %log-tail nil)))
                            :element-type '(unsigned-byte 8))
          (let* ((length (file-length in))
                 (start (max 0 (- length octets)))
                 (buffer (make-array (- length start) :element-type '(unsigned-byte 8))))
            (file-position in start)
            (let* ((end (read-sequence buffer in))
                   (text (encoding-protocol:decode (subseq buffer 0 end) :replacement #\?))
                   (all (remove "" (uiop:split-string (remove #\Return text)
                                                      :separator '(#\Newline))
                                :test #'string=)))
              (and all (format nil "~{~a~^~%~}" (last all lines))))))
      (file-error () nil))))

(defun %process-status (process)
  "→ :EXITED and the exit code, :RUNNING, or NIL without a PROCESS. The
   socket of a dying browser closes a moment before its process ends: wait
   up to half a second for that."
  (when process
    (handler-case (stack-process:wait process :timeout 0.5)
      (stack-process:process-error () nil))
    (if (stack-process:alive-p process)
        :running
        (values :exited (stack-process:exit-code process)))))

(defun %signal-disconnected (backend inbox message &rest initargs)
  "BROWSER-DISCONNECTED with what is known of why the connection ended."
  (multiple-value-bind (status exit-code) (%process-status (chrome-browser-process backend))
    (let ((closed (%inbox-closed inbox)))
      (apply #'error 'browser-disconnected
             :url (cdp-ws-url backend)
             :message (format nil "~a~@[ (~a)~]" message (getf closed :error))
             :close-code (getf closed :code)
             :close-reason (getf closed :reason)
             :process-status status
             :exit-code exit-code
             :log-tail (%log-tail backend)
             (append initargs (list :cause (getf closed :error)))))))

(defun %log-lost-transport (backend inbox)
  (multiple-value-bind (status exit-code) (%process-status (chrome-browser-process backend))
    (let* ((closed (%inbox-closed inbox))
           (problem (getf closed :error)))
      (log-protocol:log-warn "browser connection lost"
                             :close-code (getf closed :code)
                             :close-reason (getf closed :reason)
                             :error (and problem (princ-to-string problem))
                             :browser status
                             :exit-code exit-code))))

(defun %open-transport (backend ws-url ws-backend)
  (let* ((inbox (%make-inbox))
         (conn (handler-case
                   (ws:connect ws-url
                               :backend (or ws-backend
                                            (ws-backend-websocket-driver:make-websocket-driver-backend))
                               :transport :http/1.1)
                 (ws-protocol:ws-error (c)
                   (error 'browser-disconnected
                          :url ws-url :cause c :log-tail (%log-tail backend)
                          :message (format nil "cannot open ~a: ~a" ws-url c))))))
    (ws:on conn :message
           (lambda (message)
             (%inbox-push inbox (if (stringp message)
                                    message
                                    (encoding-protocol:decode message)))))
    (ws:on conn :close
           (lambda (&key code reason &allow-other-keys)
             (progn
               (%inbox-close inbox :code code :reason reason)
               (unless (%chrome-closing-p backend)
                 (%log-lost-transport backend inbox)))))
    (ws:on conn :error
           (lambda (&optional error &rest more)
             (declare (ignore more))
             (%inbox-close inbox :error (or error "websocket error"))))
    (setf (%chrome-connection backend) conn
          (cdp-ws-url backend) ws-url
          (cdp-send-fn backend)
          (lambda (cmd)
            (handler-case (ws:send conn (%encode-json-string cmd))
              (ws-protocol:ws-error (c)
                (%signal-disconnected backend inbox (format nil "cannot send: ~a" c)
                                      :cause c :method (gethash "method" cmd)))))
          (cdp-recv-fn backend)
          (lambda () (or (%inbox-pop inbox *cdp-receive-timeout*)
                         (%signal-disconnected backend inbox "the CDP websocket closed"))))
    backend))

(defun %close-transport (backend)
  (setf (%chrome-closing-p backend) t)
  (let ((conn (%chrome-connection backend)))
    (setf (%chrome-connection backend) nil
          (cdp-send-fn backend) nil
          (cdp-recv-fn backend) nil)
    (when conn
      (handler-case (ws:close conn)
        (ws-protocol:ws-error () nil)))))

(defun %attach-page (backend)
  "Browser endpoint: attach (flatten) to the first page target, creating one
   when there is none. Page commands then carry the session id."
  (let* ((infos (%jget (%cdp-browser-call backend "Target.getTargets") "targetInfos"))
         (page (find-if (lambda (info) (equal "page" (%jget info "type")))
                        (and infos (coerce infos 'list))))
         (target-id (if page
                        (%jget page "targetId")
                        (%jget (%cdp-browser-call backend "Target.createTarget"
                                                  (%ht "url" "about:blank"))
                               "targetId")))
         (session (%jget (%cdp-browser-call backend "Target.attachToTarget"
                                            (%ht "targetId" target-id "flatten" t))
                         "sessionId")))
    (setf (chrome-browser-target-id backend) target-id
          (cdp-session-id backend) session)
    backend))

(defun %connect-backend (backend ws-url ws-backend)
  "Open WS-URL, attach to a page unless WS-URL is already a page endpoint,
   CONNECT-BROWSER. Closes the socket again when any step fails."
  (let ((done nil))
    (unwind-protect
         (progn
           (%open-transport backend ws-url ws-backend)
           (unless (search "/devtools/page/" ws-url)
             (%attach-page backend))
           (connect-browser backend :ws-url ws-url)
           (setf done t)
           backend)
      (unless done
        (%close-transport backend)))))

(defun connect-cdp (ws-url &key (timeout 30) ws-backend)
  "Connect to a running browser's DevTools websocket WS-URL: the browser
   endpoint ws://HOST:PORT/devtools/browser/ID (DevToolsActivePort,
   /json/version) or a page endpoint ws://HOST:PORT/devtools/page/ID.
   → a connected CHROME-BROWSER-BACKEND on a page. TIMEOUT is the per-command
   limit in seconds. WS-BACKEND defaults to a websocket-driver backend.
   CLOSE-BROWSER detaches and leaves the browser running."
  (%connect-backend (make-instance 'chrome-browser-backend :timeout timeout)
                    ws-url ws-backend))

(defvar *root-p* :unknown
  "%ROOT-P's answer; :UNKNOWN again in a dumped image.")

(defun %root-p ()
  "True when this process runs as root. Asked once: starting a program takes
   0.1 s in a large image."
  (when (eq *root-p* :unknown)
    (setf *root-p*
          (and (not (uiop:os-windows-p))
               (handler-case
                   (string= "0" (string-trim '(#\Newline)
                                             (nth-value 1 (stack-process:run '("id" "-u")
                                                                             :output :string))))
                 (stack-process:process-error () nil)))))
  *root-p*)

(defun %devtools-ws-url (backend timeout)
  "Poll DevToolsActivePort (port, then the browser websocket path) in BACKEND's
   profile."
  (let ((file (merge-pathnames "DevToolsActivePort" (chrome-browser-profile backend)))
        (process (chrome-browser-process backend))
        (deadline (%deadline timeout)))
    (loop
      (let ((lines (and (probe-file file)
                        (handler-case (uiop:read-file-lines file)
                          (file-error () nil)))))
        (when (and (>= (length lines) 2)
                   (plusp (length (second lines))))
          (let ((port (parse-integer (first lines) :junk-allowed t)))
            (when port
              (return (format nil "ws://127.0.0.1:~d~a" port (second lines)))))))
      (unless (stack-process:alive-p process)
        (error 'browser-error
               :log-tail (%log-tail backend)
               :message (format nil "the browser exited (code ~a) before DevTools was ready"
                                (stack-process:exit-code process))))
      (let ((left (%seconds-left deadline)))
        (when (and left (<= left 0))
          (error 'browser-timeout
                 :limit timeout
                 :log-tail (%log-tail backend)
                 :message (format nil "no DevToolsActivePort within ~as" timeout))))
      (sleep 0.05))))

(defun launch-browser (&key executable browser (headless t) args user-data-dir
                         (url "about:blank") (timeout 30)
                         (sandbox (not (%root-p))) ws-backend)
  "Start Chrome / Chromium / Edge with remote debugging and → a connected
   CHROME-BROWSER-BACKEND on its page (Playwright's chromium.launch() +
   new_page()). EXECUTABLE defaults to FIND-BROWSER-EXECUTABLE of BROWSER, a
   name of INSTALLED-BROWSERS (:CHROME, :EDGE, ...; NIL: the first). HEADLESS
   adds --headless=new. USER-DATA-DIR defaults to a temporary profile,
   deleted on CLOSE-BROWSER. ARGS are extra command-line flags; URL is the
   first page. TIMEOUT (seconds) bounds the start and each command. SANDBOX
   NIL adds --no-sandbox (the default when running as root, where Chrome
   refuses to start sandboxed). The browser's output goes to chrome.log in
   the temporary directory."
  (%with-span ("browser.launch")
    (let* ((exe (or executable
                    (find-browser-executable browser)
                    (error 'browser-error
                           :message (format nil "no ~:[Chrome / Chromium / Edge~;~:*~(~a~)~] found~@[ (installed: ~{~(~a~)~^, ~})~]: pass :executable or set CHROME_PATH"
                                            browser (mapcar #'car (installed-browsers))))))
           (run-dir (cl-stack-pathlib:path-pathname
                     (cl-stack-pathlib:make-temp-directory :prefix "browser-protocol-")))
           (profile (uiop:ensure-directory-pathname
                     (or user-data-dir (merge-pathnames "profile/" run-dir))))
           (log (merge-pathnames +chrome-log-name+ run-dir))
           (port-file (merge-pathnames "DevToolsActivePort" profile))
           (argv (append (list (uiop:native-namestring exe))
                         (when headless (list "--headless=new"))
                         (list "--remote-debugging-port=0"
                               (format nil "--user-data-dir=~a" (uiop:native-namestring profile))
                               "--no-first-run"
                               "--no-default-browser-check"
                               "--disable-background-networking"
                               "--disable-sync"
                               ;; macOS: no login keychain under a fresh HOME (CI) means a
                               ;; SecurityAgent dialog nobody answers, and every network
                               ;; request hangs (#22). Puppeteer and Playwright pass it too.
                               "--use-mock-keychain")
                         (unless sandbox (list "--no-sandbox"))
                         args
                         (list url)))
           (backend (make-instance 'chrome-browser-backend
                                   :timeout timeout :profile profile :run-directory run-dir))
           (done nil))
      (ensure-directories-exist profile)
      ;; A reused profile keeps the file of its last run, with a dead port.
      (when (probe-file port-file)
        (delete-file port-file))
      (unwind-protect
           (progn
             (setf (chrome-browser-process backend)
                   (handler-case
                       (stack-process:launch argv :output log :error-output :output
                                                  :process-group t)
                     (stack-process:process-error (c)
                       (error 'browser-error
                              :cause c
                              :message (format nil "cannot start ~a: ~a" exe c)))))
             (%register-launched backend)
             (%start-watchdog backend)
             (let ((ws-url (%devtools-ws-url backend timeout)))
               (%connect-backend backend ws-url ws-backend)
               (log-protocol:log-info "browser started"
                                      :program (uiop:native-namestring exe)
                                      :pid (stack-process:pid (chrome-browser-process backend))
                                      :port (parse-integer ws-url :start (length "ws://127.0.0.1:")
                                                                  :junk-allowed t)))
             (setf done t)
             backend)
        (unless done
          (%stop-browser-process backend)
          (%remove-run-directory backend)
          (%stop-watchdog backend))))))

(defvar *launched-browsers* '()
  "CHROME-BROWSER-BACKENDs LAUNCH-BROWSER started and CLOSE-BROWSER has not
   stopped yet: %CLOSE-LAUNCHED-BROWSERS stops them at image exit.")

(defvar *launched-browsers-lock* (bt2:make-lock :name "browser-protocol launched"))

(defun %register-launched (backend)
  (bt2:with-lock-held (*launched-browsers-lock*)
    (pushnew backend *launched-browsers*)))

(defun %unregister-launched (backend)
  (bt2:with-lock-held (*launched-browsers-lock*)
    (setf *launched-browsers* (remove backend *launched-browsers*))))

(defun %close-launched-browsers ()
  "Exit / image-dump hook: stop every launched browser still running (its
   whole process group, no Browser.close) and delete its temporary files."
  (setf *root-p* :unknown)
  (let ((backends (bt2:with-lock-held (*launched-browsers-lock*)
                    (shiftf *launched-browsers* '()))))
    (dolist (backend backends)
      (ignore-errors (%stop-browser-process backend :grace 0))
      (ignore-errors (%remove-run-directory backend))
      (ignore-errors (%stop-watchdog backend)))))

;;; process-protocol's exit hooks cover SBCL, CCL, ECL and ABCL.
(when (stack-process:exit-hooks-supported-p)
  (stack-process:add-exit-hook '%close-launched-browsers))
;;; A process handle does not survive SAVE-LISP-AND-DIE.
(uiop:register-image-dump-hook '%close-launched-browsers)

;;; A Lisp killed with SIGKILL runs no exit hook (#21). The watchdog reads its
;;; standard input, a pipe only this Lisp writes to. The line DONE: the
;;; browser was closed. End of file: the Lisp is gone.

(defparameter +unix-watchdog+
  "trap '' HUP INT TERM
read -r line && exit 0
kill -s KILL -- \"-$1\" 2>/dev/null
rm -rf -- \"$2\" 2>/dev/null || { sleep 1; rm -rf -- \"$2\"; }"
  "sh script; $1: the browser's process group, $2: the run directory.")

(defparameter +windows-watchdog+
  "set /p x= || (taskkill /T /F /PID %BROWSER_PID% & ping -n 3 127.0.0.1 & rmdir /s /q %BROWSER_RUN_DIRECTORY%)"
  "cmd line: the same.")

(defun %start-watchdog (backend)
  "Start the process that stops BACKEND's browser and deletes its temporary
   files when this Lisp dies without doing it."
  (let ((pid (stack-process:pid (chrome-browser-process backend)))
        (dir (string-right-trim "/\\" (uiop:native-namestring (%chrome-run-directory backend)))))
    (when pid
      (setf (%chrome-watchdog backend)
            (handler-case
                (if (uiop:os-windows-p)
                    (stack-process:launch (list "cmd" "/d" "/c" +windows-watchdog+)
                                          :output nil :error-output nil
                                          :env `(("BROWSER_PID" . ,(princ-to-string pid))
                                                 ("BROWSER_RUN_DIRECTORY" . ,(format nil "\"~a\"" dir))))
                    (stack-process:launch (list "/bin/sh" "-c" +unix-watchdog+ "browser-watchdog"
                                                (princ-to-string pid) dir)
                                          :output nil :error-output nil :process-group t))
              ;; The browser works without it.
              (stack-process:process-error () nil))))))

(defun %stop-watchdog (backend)
  (let ((watchdog (shiftf (%chrome-watchdog backend) nil)))
    (when watchdog
      (handler-case
          (let ((in (stack-process:stdin watchdog)))
            (write-line "done" in)
            (close in))
        (stream-error () nil))
      (handler-case (stack-process:wait watchdog :timeout 5)
        (stack-process:process-error () nil)))))

(defun %stop-browser-process (backend &key (grace 5))
  "Wait up to GRACE seconds for the browser to exit, then stop its whole
   process group."
  (let ((process (chrome-browser-process backend)))
    (%unregister-launched backend)
    (when process
      (setf (%chrome-closing-p backend) t
            (chrome-browser-process backend) nil)
      (when (plusp grace)
        (handler-case (stack-process:wait process :timeout grace)
          (stack-process:process-error () nil)))
      ;; Renderer / GPU helpers share the group, also after the parent exited.
      (handler-case (stack-process:kill process :tree t :force t)
        (stack-process:process-error () nil))
      (handler-case (stack-process:wait process :timeout 5)
        (stack-process:process-error () nil))
      (log-protocol:log-info "browser stopped"
                             :pid (stack-process:pid process)
                             :exit-code (nth-value 1 (%process-status process))))))

(defparameter *run-directory-removal-patience* 10
  "Seconds %REMOVE-RUN-DIRECTORY keeps retrying on Windows (#14).")

(defun %remove-run-directory (backend)
  "Delete BACKEND's temporary directory. On Windows a file the browser's
   processes held may stay locked for a moment after they were stopped
   (the profile's leveldb LOCK): retry for up to
   *RUN-DIRECTORY-REMOVAL-PATIENCE* seconds. Still failing: a warning."
  (let ((dir (%chrome-run-directory backend)))
    (when dir
      (setf (%chrome-run-directory backend) nil)
      (let ((deadline (%deadline *run-directory-removal-patience*)))
        (loop
          (handler-case
              (return (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))
            (file-error (c)
              (let ((left (%seconds-left deadline)))
                (if (and (uiop:os-windows-p) (plusp left))
                    (sleep 0.25)
                    (return (log-protocol:log-warn "could not remove the browser's temporary directory"
                                                   :directory (uiop:native-namestring dir)
                                                   :error (princ-to-string c))))))))))))

(defmethod close-browser ((backend chrome-browser-backend))
  (setf (%chrome-closing-p backend) t)
  (unwind-protect
       (cond
         ;; Launched: Browser.close (CDP-BROWSER-BACKEND's method).
         ((chrome-browser-process backend) (call-next-method))
         ;; Connected: leave the browser running, drop our session.
         ((and (cdp-session-id backend) (%chrome-connection backend))
          (handler-case
              (%cdp-browser-call backend "Target.detachFromTarget"
                                 (%ht "sessionId" (cdp-session-id backend)) 5)
            (browser-error () nil))))
    (%close-transport backend)
    (%stop-browser-process backend)
    (%remove-run-directory backend)
    (%stop-watchdog backend)
    (setf (cdp-connected-p backend) nil))
  t)

(defmacro with-browser ((var &rest options) &body body)
  "Bind VAR, and *BROWSER-BACKEND*, to (LAUNCH-BROWSER ,@OPTIONS) around BODY;
   CLOSE-BROWSER on the way out."
  `(let* ((,var (launch-browser ,@options))
          (*browser-backend* ,var))
     (unwind-protect (progn ,@body)
       (close-browser ,var))))
