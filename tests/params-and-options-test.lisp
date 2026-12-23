(in-package #:browser-protocol/tests)

;;; #6 plist params, #8 promises, #5 print-pdf options, #9 screenshot options
;;; and set-input-files, #11 consuming handlers and PUMP-CDP-EVENTS.
;;; No browser: %SCRIPTED-BACKEND (cdp-events-test.lisp). Real Chrome:
;;; WITH-REAL-BROWSER (launch-test.lisp), skipped without one.

(defun %params-of (sent method)
  (let ((cmd (find method sent :key #'browser-protocol:cdp-message-method :test #'equal)))
    (and cmd (gethash "params" cmd))))

;;; --- #6 -----------------------------------------------------------------

(deftest plist-keys-reach-cdp-in-camel-case
  (let ((params (gethash "params"
                         (browser-protocol:encode-cdp-command
                          1 "Fetch.continueRequest"
                          (list :request-id "R1" :|interceptResponse| t :url "u")))))
    (ok (equal "R1" (gethash "requestId" params)) ":request-id → requestId")
    (ok (eq t (gethash "interceptResponse" params)) ":|interceptResponse| keeps its case")
    (ok (equal "u" (gethash "url" params)))
    (ok (= 3 (hash-table-count params)) (format nil "keys ~s" (%keys params)))))

(defun %keys (h)
  (loop for k being the hash-keys of h collect k))

(deftest vectors-of-plists-become-json-objects
  (let* ((params (gethash "params"
                          (browser-protocol:encode-cdp-command
                           1 "Fetch.enable"
                           (list :patterns (vector (list :url-pattern "*" :request-stage "Request"))))))
         (patterns (gethash "patterns" params)))
    (ok (vectorp patterns))
    (ok (hash-table-p (aref patterns 0)) "the vector's plist is an object")
    (ok (equal "*" (gethash "urlPattern" (aref patterns 0))))
    (ok (equal "Request" (gethash "requestStage" (aref patterns 0))))
    (let ((json (json-protocol:encode patterns)))
      (ok (and (search "[{" json) (search "\"urlPattern\":\"*\"" json)) json))))

(deftest alist-params-are-converted-too
  (let ((params (gethash "params"
                         (browser-protocol:encode-cdp-command
                          1 "X.y" (list (cons :return-by-value t)
                                        (cons "nested" (list :max-width 3)))))))
    (ok (eq t (gethash "returnByValue" params)))
    (ok (eql 3 (gethash "maxWidth" (gethash "nested" params))))))

;;; --- #8 -----------------------------------------------------------------

(deftest eval-js-awaits-promises
  (multiple-value-bind (b sent)
      (%scripted-backend (list (%reply (%h "result" (%h "type" "number" "value" 42)))))
    (ok (eql 42 (browser-protocol:eval-js b "Promise.resolve(42)")))
    (ok (eq t (gethash "awaitPromise" (%params-of (funcall sent) "Runtime.evaluate")))
        "Runtime.evaluate carries awaitPromise")))

(deftest eval-js-rejected-promise-signals
  (let ((b (%scripted-backend
            (list (%reply (%h "result" (%h "type" "object")
                              "exceptionDetails"
                              (%h "text" "Uncaught (in promise)"
                                  "exception" (%h "description" "Error: nope"))))))))
    (handler-case (progn (browser-protocol:eval-js b "Promise.reject(new Error('nope'))")
                         (ok nil "no error for a rejected promise"))
      (browser-protocol:browser-error (c)
        (ok (search "nope" (princ-to-string c)) (princ-to-string c))))))

;;; --- #5 -----------------------------------------------------------------

(deftest print-pdf-sends-only-given-options
  (multiple-value-bind (b sent)
      (%scripted-backend (list (%reply (%h "data" "JVBERi0=")) (%reply (%h "data" "JVBERi0="))))
    (browser-protocol:print-pdf b)
    (browser-protocol:print-pdf b :page-size :a4 :margins '(0 0.5 0 0.5)
                                  :prefer-css-page-size t :print-background t
                                  :landscape t :scale 0.9 :page-ranges "1-2")
    (let* ((all (funcall sent))
           (first-params (gethash "params" (first all)))
           (p (gethash "params" (second all))))
      (ok (zerop (hash-table-count first-params)) "no options: empty params (Chrome's defaults)")
      (ok (eql 8.27 (gethash "paperWidth" p)))
      (ok (eql 11.69 (gethash "paperHeight" p)))
      (ok (eql 0.5 (gethash "marginRight" p)))
      (ok (eql 0 (gethash "marginTop" p)))
      (ok (eq t (gethash "preferCSSPageSize" p)))
      (ok (eq t (gethash "printBackground" p)))
      (ok (eq t (gethash "landscape" p)))
      (ok (eql 0.9 (gethash "scale" p)))
      (ok (equal "1-2" (gethash "pageRanges" p))))))

(deftest print-pdf-bad-page-size-signals
  (let ((b (%scripted-backend '())))
    (ok (signals (browser-protocol:print-pdf b :page-size :b17) 'browser-protocol:browser-error))
    (ok (signals (browser-protocol:print-pdf b :margins '(1 2)) 'browser-protocol:browser-error))))

(deftest mock-records-print-and-screenshot-options
  (let ((m (browser-protocol:make-mock-browser-backend)))
    (browser-protocol:print-pdf m :page-size :a4)
    (browser-protocol:screenshot m :full-page t)
    (browser-protocol:set-input-files m "#f" '("/tmp/a.txt"))
    (ok (equal '((:page-size :a4)) (browser-protocol:mock-browser-pdf-options m)))
    (ok (equal '((:full-page t)) (browser-protocol:mock-browser-screenshot-options m)))
    (ok (equal '(("#f" "/tmp/a.txt")) (browser-protocol:mock-browser-input-files m)))
    (let ((browser-protocol:*browser-backend* m))
      (browser-protocol:print-pdf nil :landscape t)
      (ok (equal '(:landscape t) (second (browser-protocol:mock-browser-pdf-options m)))
          "the NIL backend passes the options on"))))

;;; --- #9 -----------------------------------------------------------------

(defun %layout-reply (content-width content-height &key client-width client-height)
  (let ((client-width (or client-width content-width))
        (client-height (or client-height 600)))
    (%reply (%h "layoutViewport" (%h "clientWidth" client-width "clientHeight" client-height)
                "cssContentSize" (%h "x" 0 "y" 0 "width" content-width "height" content-height)))))

(deftest screenshot-full-page-and-clip
  (multiple-value-bind (b sent)
      (%scripted-backend
       (list (%layout-reply 800 3000)
             (%reply (%h "data" "AQID"))
             (%layout-reply 800 3000)
             (%layout-reply 800 600)
             (%reply (%h "data" "AQID"))
             (%layout-reply 800 600)))
    (ok (equalp #(1 2 3) (browser-protocol:screenshot b :full-page t :format :jpeg :quality 70)))
    (browser-protocol:screenshot b :clip '(:x 10 :y 20 :width 30 :height 40))
    (let* ((shots (remove "Page.captureScreenshot" (funcall sent)
                          :key #'browser-protocol:cdp-message-method :test-not #'equal))
           (full (gethash "params" (first shots)))
           (clip (gethash "params" (second shots))))
      (ok (equal "jpeg" (gethash "format" full)))
      (ok (eql 70 (gethash "quality" full)))
      (ok (eq t (gethash "captureBeyondViewport" full)))
      (ok (eql 3000 (gethash "height" (gethash "clip" full))))
      (ok (eql 40 (gethash "height" (gethash "clip" clip))))
      (ok (eql 1 (gethash "scale" (gethash "clip" clip)))))))

(deftest screenshot-restores-scrollbar-lost-to-beyond-viewport
  "#23: a layout viewport that grew (the scrollbar vanished) is laid out again."
  (multiple-value-bind (b sent)
      (%scripted-backend
       (list (%layout-reply 800 600 :client-width 785)
             (%reply (%h "data" "AQID"))
             (%layout-reply 800 600)
             (%reply (%h))
             (%reply (%h))))
    (ok (equalp #(1 2 3)
                (browser-protocol:screenshot b :clip '(:x 0 :y 0 :width 100 :height 100))))
    (let* ((calls (funcall sent))
           (override (find "Emulation.setDeviceMetricsOverride" calls
                           :key #'browser-protocol:cdp-message-method :test #'equal))
           (clear (find "Emulation.clearDeviceMetricsOverride" calls
                        :key #'browser-protocol:cdp-message-method :test #'equal))
           (params (and override (gethash "params" override))))
      (ok override "a device-metrics change follows the capture")
      (ok (eql 800 (gethash "width" params)))
      (ok (eql 599 (gethash "height" params)) "one pixel shorter, then cleared")
      (ok (eq t (gethash "dontSetVisibleSize" params)))
      (ok clear "the override is cleared"))))

(deftest screenshot-preserves-device-metrics
  "A scrollbar relayout restores the caller's CDP settings, including optional fields."
  (multiple-value-bind (b sent)
      (%scripted-backend
       (list (%reply (%h))
             (%layout-reply 800 600 :client-width 785)
             (%reply (%h "data" "AQID"))
             (%layout-reply 800 600)
             (%reply (%h))
             (%reply (%h))))
    (let ((metrics (%h "width" 800 "height" 600 "deviceScaleFactor" 2
                       "mobile" t "screenWidth" 1024)))
      (browser-protocol:cdp-call b "Emulation.setDeviceMetricsOverride" metrics)
      ;; The request object belongs to the caller and can be reused.
      (setf (gethash "width" metrics) 320))
    (browser-protocol:screenshot b :clip '(:x 0 :y 0 :width 100 :height 100))
    (let ((last (car (last (funcall sent)))))
      (ok (equal "Emulation.setDeviceMetricsOverride" (browser-protocol:cdp-message-method last)))
      (ok (equalp (%h "width" 800 "height" 600 "deviceScaleFactor" 2
                      "mobile" t "screenWidth" 1024)
                  (gethash "params" last))))))

(deftest screenshot-honors-cleared-device-metrics
  (multiple-value-bind (b sent)
      (%scripted-backend
       (list (%reply (%h)) (%reply (%h))
             (%layout-reply 800 600 :client-width 785)
             (%reply (%h "data" "AQID"))
             (%layout-reply 800 600)
             (%reply (%h)) (%reply (%h))))
    (browser-protocol:cdp-call b "Emulation.setDeviceMetricsOverride"
                               '(:width 800 :height 600 :device-scale-factor 2 :mobile nil))
    (browser-protocol:cdp-call b "Emulation.clearDeviceMetricsOverride")
    (browser-protocol:screenshot b :full-page t)
    (ok (equal "Emulation.clearDeviceMetricsOverride"
               (browser-protocol:cdp-message-method (car (last (funcall sent))))))))

(deftest set-input-files-builds-dom-commands
  (multiple-value-bind (b sent)
      (%scripted-backend
       (list (%reply (%h "root" (%h "nodeId" 1)))
             (%reply (%h "nodeId" 7))
             (%reply (%h))
             (%reply (%h "root" (%h "nodeId" 1)))
             (%reply (%h "nodeId" 0))))
    (browser-protocol:set-input-files b "input[type=file]" "/tmp/x.txt")
    (let ((p (%params-of (funcall sent) "DOM.setFileInputFiles")))
      (ok (eql 7 (gethash "nodeId" p)))
      ;; Absolute native names (a drive letter on Windows).
      (ok (equalp (vector (uiop:native-namestring (merge-pathnames "/tmp/x.txt" (uiop:getcwd))))
                  (gethash "files" p))))
    (ok (signals (browser-protocol:set-input-files b "#missing" '())
                 'browser-protocol:browser-error)
        "no element: BROWSER-ERROR")))

;;; --- #11 ----------------------------------------------------------------

(deftest consuming-handler-keeps-events-out-of-the-buffer
  (let* ((b (%scripted-backend
             (list (%event "Page.screencastFrame" "sessionId" 1)
                   (%event "Runtime.bindingCalled" "name" "mine")
                   (%event "Runtime.bindingCalled" "name" "other")
                   (%event "Page.screencastFrame" "sessionId" 2)
                   (%reply (%h "ok" t)))))
         (frames '()))
    (browser-protocol:on-cdp-event b "Page.screencastFrame"
                                   (lambda (p) (push (gethash "sessionId" p) frames))
                                   :consume t)
    (browser-protocol:on-cdp-event b "Runtime.bindingCalled" (lambda (p) (declare (ignore p)))
                                   :consume (lambda (p) (equal "mine" (gethash "name" p))))
    (browser-protocol:cdp-call b "Runtime.evaluate")
    (ok (equal '(1 2) (reverse frames)) "the handler saw both frames")
    (let ((buffered (mapcar (lambda (m)
                              (list (browser-protocol:cdp-message-method m)
                                    (browser-protocol:cdp-message-param m "name")))
                            (browser-protocol::%cdp-events b))))
      (ok (equal '(("Runtime.bindingCalled" "other")) buffered)
          (format nil "buffer: ~s" buffered)))))

(deftest off-cdp-event-ends-consuming
  (let ((b (%scripted-backend
            (list (%event "Page.screencastFrame" "sessionId" 1)
                  (%reply (%h "ok" t)))))
        (handler (lambda (p) (declare (ignore p)))))
    (browser-protocol:on-cdp-event b "Page.screencastFrame" handler :consume t)
    (browser-protocol:off-cdp-event b "Page.screencastFrame" handler)
    (browser-protocol:cdp-call b "Runtime.evaluate")
    (ok (= 1 (length (browser-protocol::%cdp-events b))))))

(defun %slow-backend (messages)
  "RECV-FN pops MESSAGES; once they run out it waits *CDP-RECEIVE-TIMEOUT*
   and signals BROWSER-TIMEOUT, like the websocket transport."
  (let ((queue (copy-list messages)))
    (browser-protocol:make-cdp-browser-backend
     :send-fn (lambda (cmd) (declare (ignore cmd)))
     :recv-fn (lambda ()
                (if queue
                    (pop queue)
                    (progn (sleep (or browser-protocol:*cdp-receive-timeout* 0.05))
                           (error 'browser-protocol:browser-timeout :message "idle")))))))

(deftest pump-cdp-events-dispatches-while-idle
  (let ((b (%slow-backend (list (%event "Page.screencastFrame" "sessionId" 1)
                                (%event "Page.screencastFrame" "sessionId" 2))))
        (seen '()))
    (browser-protocol:on-cdp-event b "Page.screencastFrame"
                                   (lambda (p) (push (gethash "sessionId" p) seen)))
    (let ((start (get-internal-real-time)))
      (ok (null (browser-protocol:pump-cdp-events b :timeout 0.3)))
      (ok (>= (/ (- (get-internal-real-time) start) internal-time-units-per-second) 0.25)
          "it reads until the timeout"))
    (ok (equal '(1 2) (reverse seen)))))

(deftest pump-cdp-events-keeps-handler-errors
  (let ((b (%slow-backend (list (%event "Page.screencastFrame" "sessionId" 1)))))
    (browser-protocol:on-cdp-event b "Page.screencastFrame"
                                   (lambda (p) (declare (ignore p))
                                     (error 'browser-protocol:browser-timeout :message "handler's own")))
    (ok (signals (browser-protocol:pump-cdp-events b :timeout 2)
                 'browser-protocol:browser-timeout)
        "a handler's timeout before the deadline propagates")))

;;; --- real Chrome ----------------------------------------------------------

(deftest real-chrome-promises-plists-and-options
  (with-real-browser (b)
    ;; #8
    (ok (eql 42 (browser-protocol:eval-js b "Promise.resolve(42)")))
    (ok (eql 7 (browser-protocol:eval-js b "(async () => 7)()")))
    (ok (null (browser-protocol:eval-js b "Promise.resolve(false)")))
    (ok (signals (browser-protocol:eval-js b "Promise.reject(new Error('nope'))")
                 'browser-protocol:browser-error))
    ;; #6
    (let ((reply (browser-protocol:cdp-call b "Runtime.evaluate"
                                            '(:expression "({a:1})" :return-by-value t))))
      (ok (hash-table-p (gethash "value" (gethash "result" reply)))
          "returnByValue reached Chrome"))
    (browser-protocol:cdp-call b "Fetch.enable" (list :patterns (vector (list :url-pattern "*.nothing"))))
    (browser-protocol:cdp-call b "Fetch.disable")
    ;; #5: an A4 @page document prints on A4 only when asked to.
    (browser-protocol:navigate
     b "data:text/html,<style>@page{size:A4;margin:0}</style><p>a4</p>")
    (flet ((media-box (pdf)
             (let* ((text (map 'string #'code-char pdf))
                    (at (search "/MediaBox" text)))
               (and at (subseq text at (position #\] text :start at))))))
      (let ((letter (media-box (browser-protocol:print-pdf b)))
            (a4 (media-box (browser-protocol:print-pdf b :prefer-css-page-size t))))
        ;; Points: Letter 612 x 792, A4 595 x 842.
        (ok (search " 792" letter) (format nil "default: ~a (Letter)" letter))
        (ok (search " 841." a4) (format nil ":prefer-css-page-size: ~a (A4)" a4))))
    ;; #9
    (browser-protocol:navigate
     b "data:text/html,<body style='margin:0'><div id=d style='width:120px;height:50px;background:red'></div><div style='height:3000px'></div><input id=f type=file multiple></body>")
    (flet ((png-size (png)
             (flet ((u32 (at) (reduce (lambda (a x) (+ (* a 256) x)) (subseq png at (+ at 4)))))
               (list (u32 16) (u32 20)))))
      (let ((viewport (png-size (browser-protocol:screenshot b)))
            (full (png-size (browser-protocol:screenshot b :full-page t)))
            (element (png-size (browser-protocol:screenshot b :selector "#d"))))
        (ok (> (second full) (second viewport) 0)
            (format nil "full page ~a taller than the viewport ~a" full viewport))
        (ok (>= (second full) 3000) (format nil "full page ~a" full))
        (ok (equal '(120 50) element) (format nil "element ~a" element))))
    (let ((jpeg (browser-protocol:screenshot b :format :jpeg :quality 50)))
      (ok (equalp #(255 216) (subseq jpeg 0 2)) "a JPEG"))
    (let ((file (merge-pathnames "upload-test.txt" (uiop:temporary-directory))))
      (with-open-file (s file :direction :output :if-exists :supersede)
        (write-string "hello" s))
      (unwind-protect
           (progn
             (browser-protocol:set-input-files b "#f" (list file))
             (ok (equal "upload-test.txt"
                        (browser-protocol:eval-js b "document.getElementById('f').files[0].name")))
             (ok (eql 5 (browser-protocol:eval-js b "document.getElementById('f').files[0].size")))
             (browser-protocol:set-input-files b "#f" '())
             (ok (eql 0 (browser-protocol:eval-js b "document.getElementById('f').files.length"))))
        (delete-file file)))))

(deftest pump-cdp-events-ends-on-an-early-transport-timeout
  ;; A transport may give up a little before the deadline (timer rounding):
  ;; that is still the pump's own read running out, not an error.
  (let ((b (browser-protocol:make-cdp-browser-backend
            :send-fn (lambda (cmd) (declare (ignore cmd)))
            :recv-fn (lambda () (error 'browser-protocol:browser-timeout :message "early")))))
    (ok (null (browser-protocol:pump-cdp-events b :timeout 5)))))
