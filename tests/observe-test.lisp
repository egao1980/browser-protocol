(in-package #:browser-protocol/tests)

;;; Log lines and spans (#45).

(defun %logged (level thunk)
  "The log lines from LEVEL up that THUNK writes, as one string."
  (let ((previous log-protocol:*log-backend*)
        (previous-level log-protocol:*log-level*)
        (stream (make-string-output-stream)))
    ;; Global: the websocket's reader thread logs too.
    (setf log-protocol:*log-backend* (log-protocol:make-stream-log-backend :stream stream)
          log-protocol:*log-level* level)
    (unwind-protect (progn (funcall thunk) (get-output-stream-string stream))
      (setf log-protocol:*log-backend* previous
            log-protocol:*log-level* previous-level))))

(defun %count-lines (text log)
  (count-if (lambda (line) (search text line)) (uiop:split-string log :separator '(#\Newline))))

(deftest log-url-has-no-secrets
  (loop for (url logged) in '(("https://ex.test/a?token=1#b" "https://ex.test/a")
                              ("https://me:pw@ex.test:8080/a@b" "https://ex.test:8080/a@b")
                              ("https://me:pw@ex.test" "https://ex.test")
                              ("https://ex.test?q=a/b@c" "https://ex.test")
                              ("file:///tmp/a.html" "file:///tmp/a.html")
                              ("data:text/html,secret" "data:")
                              ("about:blank" "about:")
                              ("nonsense" ""))
        do (ok (equal logged (browser-protocol::%log-url url)) url)))

(deftest lost-transport-gives-one-line
  (let* ((ws (make-instance 'fake-ws-backend))
         (b (connect-fake ws))
         (log (%logged :info
                       (lambda ()
                         (fake-ws-drop ws :code 1009 :reason "too big")
                         (%disconnection (lambda () (browser-protocol:eval-js b "1")))
                         (browser-protocol:close-browser b)))))
    (ok (= 1 (%count-lines "WARN" log)) log)
    (ok (search "1009" log))
    (ok (search "too big" log))))

(deftest first-dropped-event-gives-one-line
  (let* ((ws (make-instance 'fake-ws-backend))
         (b (connect-fake ws))
         (log (%logged :info
                       (lambda ()
                         (let ((browser-protocol:*cdp-event-buffer-limit* 2))
                           (dotimes (i 5)
                             (%fake-ws-emit (fake-ws-connection ws) :message
                                            "{\"method\":\"Page.x\",\"params\":{\"text\":\"secret\"}}"))
                           (browser-protocol:cdp-call b "Page.enable"))))))
    (ok (= 1 (%count-lines "WARN" log)) log)
    (ok (search "Page.x" log))
    (ok (not (search "secret" log)))))

(deftest commands-are-logged-without-params
  (let* ((b (connect-fake (make-instance 'fake-ws-backend)))
         (log (%logged :debug
                       (lambda ()
                         (browser-protocol:cdp-call b "Input.insertText" '(:text "secret"))))))
    (ok (= 1 (%count-lines "Input.insertText" log)) log)
    (ok (not (search "secret" log)))))

(deftest navigate-span-holds-its-command
  (let* ((telemetry (telemetry-protocol:make-recording-telemetry-backend))
         (telemetry-protocol:*telemetry-backend* telemetry)
         (b (connect-fake (make-instance 'fake-ws-backend))))
    (browser-protocol:navigate b "https://ex.test/a?token=1" :wait-until :commit)
    (flet ((span (name method)
             (find-if (lambda (span)
                        (and (equal name (telemetry-protocol:telemetry-span-name span))
                             (or (null method)
                                 (member method (telemetry-protocol:telemetry-span-attributes span)
                                         :test #'equal))))
                      (telemetry-protocol:recorded-spans telemetry))))
      (let ((navigate (span "browser.navigate" nil))
            (command (span "browser.command" "Page.navigate")))
        (ok (equal '("url.full" "https://ex.test/a")
                   (telemetry-protocol:telemetry-span-attributes navigate)))
        (ok (equal (telemetry-protocol:telemetry-span-id navigate)
                   (telemetry-protocol:telemetry-span-parent-id command)))))))

(deftest browser-life-is-logged
  (let* ((pid nil)
         (log (%logged :info
                       (lambda ()
                         (with-real-browser (b)
                           (setf pid (stack-process:pid (browser-protocol:chrome-browser-process b))))))))
    (when pid
      (ok (= 2 (%count-lines (format nil "pid=~d" pid) log)) "started and stopped")
      (ok (zerop (%count-lines "WARN" log)) "closing it is no lost transport"))))
