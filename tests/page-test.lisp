(in-package #:browser-protocol/tests)

;;; #33: wait for a condition, page logs, browsers by name, real clicks.

(defun %html (html)
  "HTML as a data: URL."
  (concatenate 'string "data:text/html;charset=utf-8,"
               (encoding-protocol:percent-encode html)))

;;; --- wait-for --------------------------------------------------------------

(deftest wait-for-a-javascript-condition
  (with-real-browser (b)
    (browser-protocol:navigate
     b (%html "<p id=p></p><script>setTimeout(() => p.textContent = 'ready', 200)</script>"))
    (ok (equal "ready" (browser-protocol:wait-for b "p.textContent")) "→ the true value")
    (testing "an error counts as not yet"
      (browser-protocol:eval-js b "setTimeout(() => window.later = {n: 7}, 200)")
      (ok (eql 7 (browser-protocol:wait-for b "later.n"))))
    (testing "a timeout is typed and names the last error"
      (let ((c (handler-case (browser-protocol:wait-for b "never.n" :timeout 0.3)
                 (browser-protocol:browser-timeout (c) c))))
        (ok (typep c 'browser-protocol:browser-timeout))
        (ok (eql 0.3 (browser-protocol:browser-timeout-limit c)))
        (ok (search "never" (browser-protocol:browser-error-message
                             (browser-protocol:browser-error-cause c))))))))

(deftest wait-for-javascript-truth
  (let* ((values (list nil :null 0 -0d0 "" :nan "yes"))
         (b (browser-protocol:make-mock-browser-backend
             :eval-fn (lambda (b expression) (declare (ignore b expression)) (pop values)))))
    (ok (equal "yes" (browser-protocol:wait-for b "x" :interval 0.001))
        "false, null, 0, -0, the empty string and NaN are not true")))

(deftest wait-for-a-function
  (let ((b (browser-protocol:make-mock-browser-backend))
        (n 0))
    (ok (eql 3 (browser-protocol:wait-for b (lambda () (and (= 3 (incf n)) n)) :interval 0.001)))
    (ok (signals (browser-protocol:wait-for b (constantly nil) :timeout 0.05)
                 'browser-protocol:browser-timeout))
    (ok (signals (browser-protocol:wait-for
                  b (lambda () (error 'browser-protocol:browser-disconnected)) :timeout 5)
                 'browser-protocol:browser-disconnected)
        "a lost browser is not waited for")))

;;; --- page logs -------------------------------------------------------------

(deftest page-log-of-a-real-page
  (with-real-browser (b)
    (browser-protocol:with-page-log (log b)
      (browser-protocol:navigate
       b (%html "<script>
console.log('one', 2, true, null, undefined);
console.error('logged on purpose');
fetch('http://127.0.0.1:1/elsewhere').catch(() => {});
setTimeout(() => { throw new Error('thrown on purpose') }, 0);
</script>"))
      (browser-protocol:wait-for b (lambda () (browser-protocol:page-log-errors log)) :timeout 5)
      (let ((console (browser-protocol:page-log-console log)))
        (ok (equal '("log" "one 2 true null undefined")
                   (list (browser-protocol:console-message-level (first console))
                         (browser-protocol:console-message-text (first console)))))
        (ok (eql 2 (browser-protocol:console-message-line (first console))))
        (ok (find "logged on purpose" console
                  :key #'browser-protocol:console-message-text :test #'equal)))
      (let ((errors (browser-protocol:page-log-errors log)))
        (ok (eql 1 (length errors)))
        (ok (search "Error: thrown on purpose" (browser-protocol:page-error-text (first errors))))
        (ok (eql 5 (browser-protocol:page-error-line (first errors)))))
      (let* ((requests (browser-protocol:page-log-requests log))
             (elsewhere (find "http://127.0.0.1:1/elsewhere" requests
                              :key #'browser-protocol:network-request-url :test #'string=)))
        (ok (equal '("Document" "GET" 200)
                   (list (browser-protocol:network-request-type (first requests))
                         (browser-protocol:network-request-method (first requests))
                         (browser-protocol:network-request-status (first requests)))))
        (ok (browser-protocol:wait-for
             b (lambda () (browser-protocol:network-request-error elsewhere)) :timeout 5)
            "a request that failed says why")
        (ok (null (browser-protocol:network-request-status elsewhere))))
      (let ((before (length (browser-protocol:page-log-console log))))
        (browser-protocol:stop-page-log log)
        (browser-protocol:eval-js b "console.log('after')")
        (ok (eql before (length (browser-protocol:page-log-console log)))
            "nothing is added after STOP-PAGE-LOG; what is there stays")))))

(deftest page-log-requests-redirects-and-websockets
  (let* ((ws (make-instance 'fake-ws-backend))
         (b (connect-fake ws)))
    (flet ((event (method params)
             (%fake-ws-emit (fake-ws-connection ws) :message
                            (format nil "{\"method\":\"Network.~a\",\"params\":{~a}}"
                                    method (substitute #\" #\' params))))
           (request (r) (list (browser-protocol:network-request-url r)
                              (browser-protocol:network-request-type r)
                              (browser-protocol:network-request-status r)
                              (browser-protocol:network-request-error r))))
      (browser-protocol:with-page-log (log b)
        (event "requestWillBeSent" "'requestId':'1','type':'Fetch','request':{'url':'http://a.test/','method':'GET'}")
        (event "requestWillBeSent" "'requestId':'1','type':'Fetch','redirectResponse':{'status':302},'request':{'url':'http://b.test/','method':'GET'}")
        (event "responseReceived" "'requestId':'1','response':{'status':404}")
        (event "webSocketCreated" "'requestId':'2','url':'ws://c.test/'")
        (event "requestWillBeSent" "'requestId':'3','type':'Image','request':{'url':'http://d.test/','method':'GET'}")
        (event "loadingFailed" "'requestId':'3','errorText':'net::ERR_BLOCKED_BY_CSP','blockedReason':'csp'")
        (ok (equal '(("http://a.test/" "Fetch" 302 nil)
                     ("http://b.test/" "Fetch" 404 nil)
                     ("ws://c.test/" "WebSocket" nil nil)
                     ("http://d.test/" "Image" nil "csp"))
                   (mapcar #'request (browser-protocol:page-log-requests log))))
        (fake-ws-drop ws)
        (ok (eql 4 (length (browser-protocol:page-log-requests log)))
            "readable after the browser is gone")))))

;;; --- which browser ---------------------------------------------------------

(deftest installed-browsers-by-name
  (if (uiop:os-windows-p)
      (skip "stand-in executables are shell scripts")
      (uiop:with-temporary-file (:pathname marker :prefix "browsers")
        (let* ((dir (uiop:ensure-directory-pathname
                     (format nil "~a.d" (uiop:native-namestring marker))))
               (edge (merge-pathnames "Microsoft Edge" dir))
               (chrome (merge-pathnames "Google Chrome" dir))
               (env (uiop:getenv "CHROME_PATH")))
          (unwind-protect
               (let ((browser-protocol:*browser-executable-candidates*
                       (list (uiop:native-namestring edge) (uiop:native-namestring chrome)))
                     (browser-protocol:*browser-executable-names* '()))
                 (ensure-directories-exist dir)
                 (dolist (file (list edge chrome))
                   (with-open-file (s file :direction :output)
                     (write-line "#!/bin/sh" s)))
                 (setf (stack-process:environment-variable "CHROME_PATH") nil)
                 (ok (equal '(:edge :chrome)
                            (mapcar #'car (browser-protocol:installed-browsers))))
                 (ok (search "Edge" (browser-protocol:find-browser-executable)))
                 (ok (search "Google Chrome" (browser-protocol:find-browser-executable :chrome)))
                 (ok (null (browser-protocol:find-browser-executable :chromium)))
                 (ok (search "no chromium found (installed: edge, chrome)"
                             (handler-case (browser-protocol:launch-browser :browser :chromium)
                               (browser-protocol:browser-error (c) (princ-to-string c))))))
            (setf (stack-process:environment-variable "CHROME_PATH") env)
            (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))))

;;; --- real clicks -----------------------------------------------------------

(deftest click-element-is-a-real-click
  (with-real-browser (b)
    (browser-protocol:navigate
     b (%html "<body style='height:5000px'><script>
seen = [];
for (const t of ['mousedown', 'mouseup', 'click', 'dblclick', 'auxclick'])
  document.addEventListener(t, e => seen.push([t, e.target.id, e.isTrusted, e.button].join()));
</script>
<button id=a>A</button><button id=b style='position:absolute;top:4000px'> B </button>
<button id=hidden style='display:none'>H</button>
<div style='position:relative'><button id=under>U</button>
<div id=over style='position:absolute;inset:0;background:red'></div></div>"))
    (flet ((seen () (prog1 (coerce (browser-protocol:eval-js b "seen") 'list)
                      (browser-protocol:eval-js b "seen = []")))
           (message (selector)
             (handler-case (progn (browser-protocol:click-element b selector) nil)
               (browser-protocol:browser-error (c) (princ-to-string c)))))
      (ok (browser-protocol:click-element b "#a"))
      (ok (equal '("mousedown,a,true,0" "mouseup,a,true,0" "click,a,true,0") (seen)))
      (browser-protocol:click-element b "button" :text "B")
      (ok (equal "click,b,true,0" (car (last (seen)))) "by its text, scrolled into view")
      (browser-protocol:click-element b "#a" :count 2)
      (ok (member "dblclick,a,true,0" (seen) :test #'equal))
      (ok (search "no element" (message "#none")))
      (ok (search "not shown" (message "#hidden")))
      (ok (search "covered by <div id=\"over\"" (message "#under")))
      (ok (null (seen)) "nothing was clicked")
      (browser-protocol:click-element b "#under" :force t)
      (ok (equal "click,over,true,0" (car (last (seen)))) "FORCE clicks what is there")))
  (testing "a backend without a mouse gets CLICK"
    (let ((b (browser-protocol:make-mock-browser-backend)))
      (browser-protocol:click-element b "#go")
      (ok (eql 1 (length (browser-protocol:mock-browser-clicks b)))))))

(deftest click-element-with-the-middle-button
  ;; A page that fits: on Windows a middle click on one that scrolls starts
  ;; Chrome's autoscroll instead, which also eats the next click.
  (with-real-browser (b)
    (browser-protocol:navigate
     b (%html "<button id=a>A</button><script>
seen = []; document.addEventListener('auxclick', e => seen.push([e.target.id, e.isTrusted, e.button].join()));
</script>"))
    (browser-protocol:click-element b "#a" :button :middle)
    (ok (equal '("a,true,1") (coerce (browser-protocol:eval-js b "seen") 'list)))))

;;; --- typing (#39) ----------------------------------------------------------

(deftest type-text-fires-input-events
  (with-real-browser (b)
    (browser-protocol:navigate
     b (%html "<input id=i value=ab><textarea id=t>ab
cd</textarea><div id=d contenteditable>a<b>b</b></div><input id=n type=number value=4>
<input id=date type=date><input id=ro readonly><button id=button>B</button><script>
seen = [];
for (const t of ['input', 'change'])
  document.addEventListener(t, e => seen.push([t, e.target.id, e.isTrusted].join()));
</script>"))
    (flet ((typed (selector text value)
             (browser-protocol:eval-js b "document.activeElement.blur(), seen = []")
             (browser-protocol:type-text b text :selector selector)
             (list (browser-protocol:eval-js b value)
                   (coerce (browser-protocol:eval-js b "seen") 'list))))
      (ok (equal '("abhello" ("input,i,true")) (typed "#i" "hello" "i.value"))
          "behind the text that is there")
      (ok (equal (list (format nil "ab~%cdx") '("input,t,true")) (typed "#t" "x" "t.value")))
      (ok (equal '("abc" ("input,d,true")) (typed "#d" "c" "d.textContent")) "contenteditable")
      (ok (equal '("42" ("input,n,true")) (typed "#n" "2" "n.value")))
      (ok (equal '("2026-12-27" ("input,date,false" "change,date,false"))
                 (typed "#date" "2026-12-27" "date.value")))
      (dolist (selector '("#ro" "#button" "#none"))
        (ok (signals (browser-protocol:type-text b "x" :selector selector)
                     'browser-protocol:browser-error)
            selector)))))
