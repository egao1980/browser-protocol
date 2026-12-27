(in-package #:browser-protocol)

;;; What a page test needs on top of the page operations (#33): wait for a
;;; condition, collect what the page logs, throws and requests, click with a
;;; real mouse.

;;; --- wait for a condition --------------------------------------------------

(defun %js-true-p (value)
  "True unless VALUE (as EVAL-JS returns it) is falsy in JavaScript."
  (not (or (member value '(nil :null :nan))
           (and (numberp value) (zerop value))
           (equal value ""))))

(defun %pause (backend seconds)
  "Let SECONDS pass; a CDP backend reads its events meanwhile."
  (if (and (cdp-browser-backend-p backend) (not *%cdp-in-handler*))
      (pump-cdp-events backend :timeout seconds)
      (sleep seconds)))

(defun wait-for (backend condition &key timeout (interval 0.05))
  "Wait until CONDITION holds on BACKEND's page: a JavaScript expression (a
   string) until its value is true, or a function of no arguments until it
   returns true. → that value. It is tried every INTERVAL seconds, and once at
   least. A BROWSER-ERROR it signals (no such element yet, a page that is just
   being replaced) counts as not yet. After TIMEOUT seconds (default
   CDP-TIMEOUT, else 30): BROWSER-TIMEOUT, whose cause is the last such error.
   BROWSER-DISCONNECTED signals at once. Playwright's wait_for_function."
  (check-type condition (or string function))
  (call-with-browser-restarts
   (lambda ()
     (let* ((backend (%ensure-backend backend))
            (cdp (cdp-browser-backend-p backend))
            (limit (or timeout (and cdp (cdp-timeout backend)) 30))
            (deadline (%deadline limit))
            (last-error nil))
       (flet ((try ()
                (if (functionp condition)
                    (funcall condition)
                    (let ((value (if cdp
                                     (%evaluate backend condition
                                                (max 0.1 (%seconds-left deadline)))
                                     (eval-js backend condition))))
                      (and (%js-true-p value) value)))))
         (loop
           (let ((value (handler-case (try)
                          (browser-disconnected (c) (error c))
                          (browser-error (c)
                            (setf last-error c)
                            nil))))
             (when value
               (return value)))
           (let ((left (%seconds-left deadline)))
             (when (<= left 0)
               (error 'browser-timeout
                      :method "wait-for" :limit limit :cause last-error
                      :message (format nil "~:[the condition~;~:*~a~] did not hold within ~as~@[; last error: ~a~]"
                                       (and (stringp condition) condition) limit last-error)))
             (%pause backend (min interval left)))))))))

;;; --- what the page logs, throws and requests -------------------------------

(defstruct (console-message (:constructor %make-console-message (level text url line)))
  "One console message. LEVEL is Chrome's name for it: log, info, warning,
   error, debug, ... LINE counts from 1."
  (level nil :read-only t)
  (text nil :read-only t)
  (url nil :read-only t)
  (line nil :read-only t))

(defstruct (page-error (:constructor %make-page-error (text url line)))
  "An uncaught exception or unhandled rejection. LINE counts from 1."
  (text nil :read-only t)
  (url nil :read-only t)
  (line nil :read-only t))

(defstruct (network-request (:constructor %make-network-request (url method type)))
  "One request. TYPE is Chrome's resource type (Document, Script, Fetch,
   WebSocket, ...). STATUS is NIL until the answer came, ERROR the text of a
   failure (net::ERR_..., or why it was blocked)."
  (url nil :read-only t)
  (method nil :read-only t)
  (type nil :read-only t)
  (status nil)
  (error nil))

(defclass page-log ()
  ((backend :initarg :backend :reader page-log-backend)
   (handlers :initform '() :accessor %page-log-handlers
             :documentation "(method . handler), as given to ON-CDP-EVENT.")
   (lock :initform (bt2:make-lock :name "browser-protocol page-log") :reader %page-log-lock
         :documentation "Guards the slots below: handlers run on any reading thread.")
   (console :initform '() :accessor %page-log-console :documentation "Newest first.")
   (errors :initform '() :accessor %page-log-errors :documentation "Newest first.")
   (requests :initform '() :accessor %page-log-requests :documentation "Newest first.")
   (open :initform (make-hash-table :test 'equal) :reader %page-log-open
         :documentation "requestId → its NETWORK-REQUEST."))
  (:documentation "What a page logged, threw and requested since START-PAGE-LOG."))

(defun %line (object)
  "OBJECT's lineNumber, which CDP counts from 0, from 1."
  (let ((line (%jget object "lineNumber")))
    (and (integerp line) (1+ line))))

(defun %console-argument-text (object)
  "The RemoteObject OBJECT as the console shows it, on one line."
  (let ((value (%jget object "value")))
    (cond
      ((equal "string" (%jget object "type")) value)
      ((%jget object "description"))
      ((%jget object "unserializableValue"))
      ((equal "undefined" (%jget object "type")) "undefined")
      ((equal "boolean" (%jget object "type")) (if value "true" "false"))
      (t (%encode-json-string value)))))

(defun %log-console-call (log params)
  (let ((frame (let ((frames (%jget (%jget params "stackTrace") "callFrames")))
                 (and (plusp (length frames)) (elt frames 0)))))
    (push (%make-console-message (%jget params "type")
                                 (format nil "~{~a~^ ~}"
                                         (map 'list #'%console-argument-text
                                              (%jget params "args")))
                                 (%jget frame "url") (%line frame))
          (%page-log-console log))))

(defun %log-entry (log params)
  "Chrome's own messages: a failed load, a policy violation, ..."
  (let ((entry (%jget params "entry")))
    (push (%make-console-message (%jget entry "level") (%jget entry "text")
                                 (%jget entry "url") (%line entry))
          (%page-log-console log))))

(defun %log-exception (log params)
  (let ((details (%jget params "exceptionDetails")))
    (push (%make-page-error (%exception-text details) (%jget details "url") (%line details))
          (%page-log-errors log))))

(defun %log-request (log id url method type)
  (let ((request (%make-network-request url method type)))
    (push request (%page-log-requests log))
    (setf (gethash id (%page-log-open log)) request)))

(defun %log-answer (log id &key status error)
  (let ((request (gethash id (%page-log-open log))))
    (when request
      (when status (setf (network-request-status request) status))
      (when error (setf (network-request-error request) error)))))

(defparameter +page-log-events+
  (flet ((id (params) (%jget params "requestId")))
    `(("Runtime.consoleAPICalled" . %log-console-call)
      ("Log.entryAdded" . %log-entry)
      ("Runtime.exceptionThrown" . %log-exception)
      ("Network.requestWillBeSent"
       . ,(lambda (log params)
            ;; A redirect keeps the id: this answers the request before it.
            (let ((redirect (%jget params "redirectResponse"))
                  (request (%jget params "request")))
              (when redirect
                (%log-answer log (id params) :status (%jget redirect "status")))
              (%log-request log (id params) (%jget request "url") (%jget request "method")
                            (%jget params "type")))))
      ("Network.responseReceived"
       . ,(lambda (log params)
            (%log-answer log (id params)
                         :status (%jget (%jget params "response") "status"))))
      ("Network.loadingFailed"
       . ,(lambda (log params)
            (%log-answer log (id params)
                         :error (or (%jget params "blockedReason")
                                    (%jget params "errorText")))))
      ("Network.webSocketCreated"
       . ,(lambda (log params)
            (%log-request log (id params) (%jget params "url") "GET" "WebSocket")))
      ("Network.webSocketHandshakeResponseReceived"
       . ,(lambda (log params)
            (%log-answer log (id params)
                         :status (%jget (%jget params "response") "status"))))
      ("Network.webSocketFrameError"
       . ,(lambda (log params)
            (%log-answer log (id params) :error (%jget params "errorMessage"))))))
  "Event method → function of the page log and the event's params, called with
   the log's lock held.")

(defun start-page-log (backend)
  "Collect what BACKEND's page logs to the console, its uncaught errors and its
   network requests, across navigations. Start it before NAVIGATE: of an open
   page only the messages Chrome kept are seen, not its requests. → a
   PAGE-LOG; read it with PAGE-LOG-CONSOLE, PAGE-LOG-ERRORS and
   PAGE-LOG-REQUESTS, end it with STOP-PAGE-LOG."
  (check-type backend cdp-browser-backend)
  (let ((log (make-instance 'page-log :backend backend)))
    (loop for (method . function) in +page-log-events+
          do (let* ((function function)
                    (handler (lambda (params)
                               (bt2:with-lock-held ((%page-log-lock log))
                                 (funcall function log params)))))
               (push (cons method handler) (%page-log-handlers log))
               (on-cdp-event backend method handler)))
    (let ((done nil))
      (unwind-protect
           (progn
             (dolist (method '("Runtime.enable" "Log.enable" "Network.enable"))
               (cdp-call backend method))
             (setf done t)
             log)
        (unless done
          (stop-page-log log))))))

(defun stop-page-log (log)
  "Stop collecting; what LOG has stays readable. → LOG."
  (loop for (method . handler) in (shiftf (%page-log-handlers log) '())
        do (off-cdp-event (page-log-backend log) method handler))
  log)

(defmacro with-page-log ((var backend) &body body)
  "Bind VAR to (START-PAGE-LOG BACKEND) around BODY."
  `(let ((,var (start-page-log ,backend)))
     (unwind-protect (progn ,@body)
       (stop-page-log ,var))))

(defun %page-log-entries (log accessor)
  "Oldest first. Chrome answers in order: once this command has its reply, the
   events sent before it were read."
  (when (%page-log-handlers log)
    (let ((backend (page-log-backend log)))
      (handler-case (%cdp-command backend "Runtime.evaluate" (%ht "expression" "0")
                                  (cdp-session-id backend) 5)
        (browser-error () nil))))
  (bt2:with-lock-held ((%page-log-lock log))
    (reverse (funcall accessor log))))

(defun page-log-console (log)
  "The CONSOLE-MESSAGEs of LOG, oldest first: console.* calls and Chrome's own
   (a failed load, a Content-Security-Policy violation)."
  (%page-log-entries log #'%page-log-console))

(defun page-log-errors (log)
  "The PAGE-ERRORs of LOG, oldest first."
  (%page-log-entries log #'%page-log-errors))

(defun page-log-requests (log)
  "The NETWORK-REQUESTs of LOG, oldest first, WebSockets included. A redirect is
   a request of its own."
  (%page-log-entries log #'%page-log-requests))

;;; --- a real click ----------------------------------------------------------

(defun %js-click-point (selector text force)
  (format nil "(function(selector, text, force) {
  const label = e => (e.innerText || e.textContent || e.getAttribute('aria-label') || '').trim();
  const e = Array.from(document.querySelectorAll(selector)).find(e => text === null || label(e) === text);
  if (!e) throw 'no element';
  e.scrollIntoView({block: 'center', inline: 'center', behavior: 'instant'});
  const box = Array.from(e.getClientRects()).find(r => r.width > 0 && r.height > 0);
  if (!box) throw 'the element is not shown';
  const x = box.left + box.width / 2, y = box.top + box.height / 2;
  const hit = document.elementFromPoint(x, y);
  if (!force && !e.contains(hit))
    throw 'the element is covered by ' + (hit ? hit.cloneNode(false).outerHTML : 'nothing: it is outside the window');
  return [x, y];
})(~a, ~:[null~;~:*~a~], ~:[false~;true~])"
          (%js-string selector) (and text (%js-string text)) force))

(defun click-element (backend selector &key text (button :left) (count 1) force)
  "Click the middle of the first element SELECTOR matches with the mouse: the
   page gets trusted mousemove, mousedown, mouseup and click events, as from a
   person (CLICK with :SELECTOR calls the element's click method). The element
   is scrolled into view first. TEXT picks the match with that text or
   aria-label. BUTTON is :LEFT, :MIDDLE or :RIGHT; COUNT 2 is a double click.
   No such element, one that is not shown, or one covered by another element
   (unless FORCE) signals BROWSER-ERROR. A backend without a real mouse gets
   CLICK. → T."
  (check-type selector string)
  (check-type button (member :left :middle :right))
  (check-type count (integer 1))
  (call-with-browser-restarts
   (lambda ()
     (let ((backend (%ensure-backend backend)))
       (if (not (cdp-browser-backend-p backend))
           (click backend :selector selector)
           (let* ((point (%evaluate backend (%js-click-point selector text force)))
                  (x (elt point 0))
                  (y (elt point 1)))
             (flet ((mouse (type count)
                      (cdp-call backend "Input.dispatchMouseEvent"
                                (%ht "type" type "x" x "y" y
                                     "button" (if (plusp count) (string-downcase button) "none")
                                     "clickCount" count))))
               (mouse "mouseMoved" 0)
               (loop for n from 1 to count
                     do (mouse "mousePressed" n)
                        (mouse "mouseReleased" n)))))
       t))))
