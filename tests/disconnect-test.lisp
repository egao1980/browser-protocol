(in-package #:browser-protocol/tests)

;;; #36: BROWSER-DISCONNECTED says whether the browser ended or only the
;;; connection did.

(defun %disconnection (thunk)
  "The BROWSER-DISCONNECTED that THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (browser-protocol:browser-disconnected (c) c)))

(deftest disconnected-has-the-close-code
  (let* ((ws (make-instance 'fake-ws-backend))
         (b (connect-fake ws)))
    (fake-ws-drop ws :code 1009 :reason "too big")
    (dolist (use (list (lambda () (browser-protocol:cdp-call b "Page.enable")) ; send
                       (lambda () (browser-protocol:pump-cdp-events b :timeout 1)))) ; receive
      (let ((c (%disconnection use)))
        (ok c)
        (ok (eql 1009 (browser-protocol:browser-disconnected-close-code c)))
        (ok (equal "too big" (browser-protocol:browser-disconnected-close-reason c)))
        (ok (null (browser-protocol:browser-disconnected-process-status c))
            "not our process: unknown")
        (ok (search "close code 1009 (too big)" (princ-to-string c)))))))

(deftest disconnected-after-the-browser-died
  (with-real-browser (b)
    (stack-process:kill (browser-protocol:chrome-browser-process b) :force t)
    (dotimes (i 2)                      ; on the read, then on the send
      (let ((c (%disconnection (lambda () (browser-protocol:eval-js b "1")))))
        (ok (eq :exited (browser-protocol:browser-disconnected-process-status c)))
        (ok (integerp (browser-protocol:browser-disconnected-exit-code c)))
        (ok (search "the browser has exited (code " (princ-to-string c)))
        (ok (search "DevTools listening" (browser-protocol:browser-error-log-tail c))
            "the end of chrome.log")))))

(deftest disconnected-while-the-browser-runs
  (with-real-browser (b)
    (ws:close (browser-protocol::%chrome-connection b))
    (let ((c (%disconnection (lambda () (browser-protocol:eval-js b "1")))))
      (ok (eq :running (browser-protocol:browser-disconnected-process-status c)))
      (ok (null (browser-protocol:browser-disconnected-exit-code c)))
      (ok (search "the browser is still running" (princ-to-string c))))))
