(in-package #:browser-protocol/tests)

;;; browser-protocol#2, first half: Playwright's chromium.launch() / new_page().
;;; LAUNCH-BROWSER starts Chrome or Chromium headless (its own temporary
;;; profile, --remote-debugging-port), finds a page target, opens the
;;; websocket and returns a connected CDP backend. CLOSE-BROWSER stops the
;;; process. WITH-BROWSER does both around a body.
;;;
;;; The real-browser test is skipped unless Chrome or Chromium is installed:
;;; macOS /Applications/Google Chrome.app, or google-chrome / chromium /
;;; chromium-browser on PATH, or CHROME_PATH. Linux CI:
;;;   apt-get install -y chromium   (or: docker run ... zenika/alpine-chrome)

(defun %chrome-executable ()
  "The browser LAUNCH-BROWSER with no arguments is expected to find too:
   CHROME_PATH first, then the usual install locations. Defender: also ask
   FIND-BROWSER-EXECUTABLE, which knows the Windows install paths."
  (let ((env (uiop:getenv "CHROME_PATH")))
    (or (and env (plusp (length env)) (probe-file env) env)
        (find-if #'probe-file
                 '("/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
                   "/Applications/Chromium.app/Contents/MacOS/Chromium"))
        (loop for name in '("google-chrome" "google-chrome-stable" "chromium"
                            "chromium-browser")
              for path = (ignore-errors
                           (string-trim '(#\Newline #\Space)
                                        (uiop:run-program (list "sh" "-c" (format nil "command -v ~a" name))
                                                          :output :string)))
              when (and path (plusp (length path)))
                return path)
        (let ((find (%browser-fn "FIND-BROWSER-EXECUTABLE")))
          (and find (funcall find))))))

(defun %browser-fn (name)
  (let ((s (find-symbol name :browser-protocol)))
    (and s (fboundp s) s)))

(deftest launch-browser-api-exists
  (ok (%browser-fn "LAUNCH-BROWSER") "browser-protocol:launch-browser is a function")
  (ok (let ((s (find-symbol "WITH-BROWSER" :browser-protocol)))
        (and s (macro-function s)))
      "browser-protocol:with-browser is a macro"))

(deftest launch-browser-drives-real-chrome
  (let ((chrome (%chrome-executable))
        (launch (%browser-fn "LAUNCH-BROWSER")))
    (cond
      ((null chrome)
       (skip "no Chrome/Chromium (set CHROME_PATH)"))
      ((null launch)
       (ok nil "browser-protocol:launch-browser is not defined"))
      (t
       (let ((b (funcall launch)))
         (unwind-protect
              (progn
                (browser-protocol:navigate b "data:text/html,<title>launched</title><p id=p>hi</p>")
                (ok (equal "launched" (browser-protocol:eval-js b "document.title")))
                (ok (equal "complete" (browser-protocol:eval-js b "document.readyState")))
                (ok (equal 2 (browser-protocol:eval-js b "1+1"))))
           (browser-protocol:close-browser b)))))))

;;; Defender edge cases (real browser; skipped without one).

(defmacro with-real-browser ((var &rest options) &body body)
  `(if (null (%chrome-executable))
       (skip "no Chrome/Chromium (set CHROME_PATH)")
       (browser-protocol:with-browser (,var ,@options)
         ,@body)))

(deftest with-browser-binds-and-cleans-up
  (let ((seen nil) (process nil) (profile nil))
    (with-real-browser (b)
      (setf seen (eq b browser-protocol:*browser-backend*)
            process (browser-protocol:chrome-browser-process b)
            profile (browser-protocol:chrome-browser-profile b))
      ;; *BROWSER-BACKEND* serves the NIL-backend methods.
      (ok (equal 7 (browser-protocol:eval-js nil "3+4"))))
    (when process
      (ok seen "*browser-backend* is the launched backend inside WITH-BROWSER")
      (ok (not (stack-process:alive-p process)) "browser process stopped")
      (ok (not (probe-file profile)) "temporary profile removed"))))

(deftest real-browser-screenshot-dom-and-errors
  (with-real-browser (b)
    (browser-protocol:navigate b "data:text/html,<title>shot</title><p id=p>hello</p>")
    (let ((png (browser-protocol:screenshot b)))
      (ok (equalp #(137 80 78 71) (subseq png 0 4)) "screenshot is a PNG"))
    (ok (search "<p id=\"p\">hello</p>" (browser-protocol:dom-snapshot b)))
    (let ((pdf (browser-protocol:print-pdf b)))
      (ok (equalp (map 'vector #'char-code "%PDF") (subseq pdf 0 4)) "print-pdf is a PDF"))
    (handler-case (progn (browser-protocol:navigate b "http://no-such-host.invalid/")
                         (ok nil "no error for an unresolvable host"))
      (browser-protocol:browser-error (c)
        (ok (search "ERR_NAME_NOT_RESOLVED" (princ-to-string c)) (princ-to-string c))))
    ;; Same-document navigation: no load event, NAVIGATE still returns.
    (browser-protocol:navigate b "data:text/html,<title>frag</title><p id=x>x</p>")
    (ok (equal "about:blank#x"
               (progn (browser-protocol:navigate b "about:blank")
                      (browser-protocol:navigate b "about:blank#x")
                      (browser-protocol:eval-js b "location.href"))))))

(deftest real-browser-screenshot-keeps-layout
  "#23: a clip / full-page / selector shot leaves the root scrollbar as it was."
  (with-real-browser (b)
    (browser-protocol:navigate
     b "data:text/html,<body style='margin:0'><div id=d style='width:120px;height:50px;background:red'></div><div style='height:1600px'>x</div></body>")
    (flet ((client-width ()
             (browser-protocol:eval-js b "document.documentElement.clientWidth"))
           (scroll-width ()
             (browser-protocol:eval-js b "document.documentElement.scrollWidth")))
      (let ((before (client-width))
            (scroll-before (scroll-width)))
        (ok (plusp (length (browser-protocol:screenshot b :full-page t)))
            "full-page screenshot returns octets")
        (ok (eql before (client-width))
            (format nil "full-page screenshot keeps clientWidth ~a (was ~a)" (client-width) before))
        (ok (eql scroll-before (scroll-width))
            (format nil "full-page screenshot keeps scrollWidth ~a (was ~a)"
                    (scroll-width) scroll-before)))
      (let ((before (client-width)))
        (browser-protocol:screenshot b :clip '(:x 0 :y 0 :width 100 :height 100))
        (ok (eql before (client-width))
            (format nil "clip screenshot keeps clientWidth ~a (was ~a)" (client-width) before)))
      (let ((before (client-width)))
        (browser-protocol:screenshot b :selector "#d")
        (ok (eql before (client-width))
            (format nil "selector screenshot keeps clientWidth ~a (was ~a)" (client-width) before))))))

(defun %start-stand-in (script &rest options)
  "LAUNCH-BROWSER with an sh SCRIPT in place of the browser. → the
   BROWSER-ERROR it signals, or NIL."
  (uiop:with-temporary-file (:stream s :pathname exe :prefix "fake-chrome")
    (format s "#!/bin/sh~%~a~%" script)
    :close-stream
    (uiop:run-program (list "chmod" "+x" (uiop:native-namestring exe)))
    (handler-case (progn (apply #'browser-protocol:launch-browser
                                :executable (uiop:native-namestring exe) options)
                    nil)
      (browser-protocol:browser-error (c) c))))

(deftest failed-start-says-what-the-browser-wrote
  ;; #38: the log itself goes with the temporary directory.
  (if (uiop:os-windows-p)
      (skip "stand-in executable is a shell script")
      (let ((exited (%start-stand-in "echo 'libnss3.so missing' >&2; exit 127"))
            (silent (%start-stand-in "echo 'still thinking'; sleep 30" :timeout 1)))
        (ok (equal "libnss3.so missing" (browser-protocol:browser-error-log-tail exited)))
        (ok (search "exited (code 127)" (princ-to-string exited)))
        (ok (search "libnss3.so missing" (princ-to-string exited)))
        (ok (not (search "chrome.log" (princ-to-string exited))) "names no deleted file")
        (ok (typep silent 'browser-protocol:browser-timeout))
        (ok (search "still thinking" (princ-to-string silent))))))

(deftest root-has-no-sandbox
  ;; #41: on every Lisp. The stand-in prints its arguments.
  (if (uiop:os-windows-p)
      (skip "no uid here")
      (let ((root (string= "0" (uiop:run-program '("id" "-u") :output '(:string :stripped t))))
            (argv (browser-protocol:browser-error-log-tail (%start-stand-in "echo \"$@\""))))
        (ok (eq root (browser-protocol::%root-p)))
        (ok (eq root (and (search "--no-sandbox" argv) t))))))

(deftest run-directory-is-private
  ;; #42: the log and the profile; the system's temporary directory may be shared.
  (if (uiop:os-windows-p)
      (skip "no POSIX modes here")
      (let ((mode (browser-protocol:browser-error-log-tail
                   (%start-stand-in "for a; do case $a in --user-data-dir=*) ls -ld \"${a#*=}/..\";; esac; done"))))
        (ok (uiop:string-prefix-p "drwx------" mode) mode))))

(deftest a-directory-is-no-browser
  ;; #43: PATH with a directory chromium/ before the program.
  (let* ((root (uiop:ensure-directory-pathname
                (merge-pathnames (format nil "browser-path-~36r/" (random (expt 36 10) (make-random-state t)))
                                 (uiop:temporary-directory))))
         (exe (if (uiop:os-windows-p) ".exe" ""))
         (program (merge-pathnames (uiop:parse-native-namestring (format nil "b/chromium~a" exe)) root))
         (path (uiop:getenv "PATH"))
         (chrome (uiop:getenv "CHROME_PATH"))
         (browser-protocol:*browser-executable-candidates* '())
         (browser-protocol:*browser-executable-names* '("chromium")))
    (unwind-protect
         (progn
           (ensure-directories-exist (merge-pathnames (format nil "a/chromium~a/" exe) root))
           (ensure-directories-exist program)
           (setf (stack-process:environment-variable "CHROME_PATH") ""
                 (stack-process:environment-variable "PATH")
                 (format nil "~a~a~a"
                         (uiop:native-namestring (merge-pathnames "a/" root))
                         (uiop:inter-directory-separator)
                         (uiop:native-namestring (merge-pathnames "b/" root))))
           (ok (null (browser-protocol:find-browser-executable)))
           (with-open-file (s program :direction :output) (terpri s))
           (ok (uiop:pathname-equal program (uiop:parse-native-namestring
                                             (browser-protocol:find-browser-executable))))
           (ok (equal '(:chromium) (mapcar #'car (browser-protocol:installed-browsers)))))
      (setf (stack-process:environment-variable "PATH") path
            (stack-process:environment-variable "CHROME_PATH") (or chrome ""))
      (uiop:delete-directory-tree root :validate t))))

;;; The command line itself, with no real browser: a stand-in executable
;;; writes its arguments to a file and exits, so LAUNCH-BROWSER fails, and
;;; the file shows what Chrome would have been given.
(deftest launch-browser-passes-use-mock-keychain
  (if (uiop:os-windows-p)
      (skip "stand-in executable is a shell script")
      (let* ((dir (uiop:ensure-directory-pathname
                   (format nil "~abrowser-protocol-argv-~36r/"
                           (uiop:native-namestring (uiop:temporary-directory))
                           (random (expt 36 8)))))
             (exe (merge-pathnames "fake-chrome" dir))
             (out (merge-pathnames "argv.txt" dir)))
        (ensure-directories-exist dir)
        (unwind-protect
             (progn
               (with-open-file (s exe :direction :output :if-exists :supersede)
                 (format s "#!/bin/sh~%for a in \"$@\"; do printf '%s\\n' \"$a\"; done > '~a'~%"
                         (uiop:native-namestring out)))
               (uiop:run-program (list "chmod" "+x" (uiop:native-namestring exe)))
               (handler-case (progn (browser-protocol:launch-browser
                                     :executable (uiop:native-namestring exe) :timeout 3)
                               (ok nil "the stand-in browser cannot connect"))
                 (browser-protocol:browser-error () (ok t "stand-in browser: browser-error")))
               (let ((argv (and (probe-file out) (uiop:read-file-lines out))))
                 (ok (member "--headless=new" argv :test #'string=) (format nil "argv: ~s" argv))
                 (ok (member "--use-mock-keychain" argv :test #'string=)
                     "--use-mock-keychain: no login keychain needed (#22)")))
          (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))))

;;; browser-protocol#22: under a HOME with no login keychain (a CI slot's
;;; fresh HOME), Chrome on macOS blocks on the keychain item "Chrome Safe
;;; Storage" (a SecurityAgent dialog nobody answers) and every network
;;; request hangs. LAUNCH-BROWSER passes --use-mock-keychain, as Puppeteer
;;; and Playwright do, so the network works under any HOME.
(deftest network-works-under-an-empty-home
  (if (null (%chrome-executable))
      (skip "no Chrome/Chromium (set CHROME_PATH)")
      (let* ((old (stack-process:environment-variable "HOME"))
             (home (uiop:ensure-directory-pathname
                    (format nil "~abrowser-protocol-home-~36r/"
                            (uiop:native-namestring (uiop:temporary-directory))
                            (random (expt 36 8))))))
        (ensure-directories-exist home)
        (unwind-protect
             (progn
               (setf (stack-process:environment-variable "HOME")
                     (string-right-trim "/" (uiop:native-namestring home)))
               (browser-protocol:with-browser (b :timeout 15)
                 (handler-case
                     (progn (browser-protocol:navigate b "http://no-such-host.invalid/")
                       (ok nil "no error for an unresolvable host"))
                   (browser-protocol:browser-error (c)
                     (ok (search "ERR_NAME_NOT_RESOLVED" (princ-to-string c))
                         (princ-to-string c))))))
          (if old
              (setf (stack-process:environment-variable "HOME") old)
              (stack-process:unset-environment-variable "HOME"))
          (uiop:delete-directory-tree home :validate t :if-does-not-exist :ignore)))))

(deftest connect-cdp-detaches-and-leaves-the-browser-running
  (with-real-browser (b)
    (let ((other (browser-protocol:connect-cdp (browser-protocol:cdp-ws-url b))))
      (ok (equal 2 (browser-protocol:eval-js other "1+1")))
      (browser-protocol:close-browser other)
      (ok (stack-process:alive-p (browser-protocol:chrome-browser-process b)))
      (ok (equal 4 (browser-protocol:eval-js b "2+2")) "the launched backend still works"))))

(deftest launch-browser-missing-executable
  ;; No browser needed: a missing program is a BROWSER-ERROR, not a hang.
  (ok (signals (browser-protocol:launch-browser :executable "/nonexistent/chrome" :timeout 5)
               'browser-protocol:browser-error)))

;;; #7: a launched browser does not outlive the image.

(deftest image-exit-stops-launched-browsers
  (progn
    (ok (stack-process:exit-hooks-supported-p)
        (format nil "exit hooks are supported on ~a" (lisp-implementation-type)))
    (ok (member 'browser-protocol::%close-launched-browsers (stack-process:exit-hooks))
        "the exit hook is in process-protocol's exit hooks"))
  (if (null (%chrome-executable))
      (skip "no Chrome/Chromium (set CHROME_PATH)")
      (let* ((b (browser-protocol:launch-browser))
             (process (browser-protocol:chrome-browser-process b))
             (run-dir (browser-protocol::%chrome-run-directory b)))
        (ok (member b browser-protocol::*launched-browsers*) "registered while open")
        ;; What the exit hook does when the image exits without CLOSE-BROWSER.
        (browser-protocol::%close-launched-browsers)
        (ok (not (stack-process:alive-p process)) "browser process stopped")
        (ok (not (probe-file run-dir)) "temporary directory removed")
        (ok (not (member b browser-protocol::*launched-browsers*)))
        ;; A later CLOSE-BROWSER is harmless.
        (ok (browser-protocol:close-browser b)))))

(deftest close-browser-unregisters
  (with-real-browser (b)
    (ok (member b browser-protocol::*launched-browsers*)))
  (ok (null browser-protocol::*launched-browsers*) "nothing left after WITH-BROWSER"))
