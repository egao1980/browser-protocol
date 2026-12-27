(in-package #:browser-protocol/tests)

;;; #21: a Lisp killed with SIGKILL runs no exit hook. The watchdog next to
;;; the browser stops it and deletes its temporary files.

(defun %child-image-argv (&rest forms)
  "argv of a fresh Lisp that finds this image's systems and evaluates FORMS
   (strings, each read once the ones before it are evaluated)."
  (let ((files (loop for name in (asdf:registered-systems)
                     for file = (asdf:system-source-file (asdf:registered-system name))
                     when (and file (string= name (asdf:primary-system-name name)))
                       collect (cons name (uiop:native-namestring file))))
        ;; This image's compiled files, so the child compiles nothing.
        (cache (unless (uiop:os-windows-p)
                 (uiop:native-namestring (asdf:apply-output-translations "/")))))
    (append (stack-process:fresh-image-command)
            (loop for text in (list* "(require :asdf)"
                                     (format nil "(push (lambda (name)
                                                    (let ((file (cdr (assoc (asdf:primary-system-name name)
                                                                            '~s :test 'equal))))
                                                      (and file (uiop:parse-native-namestring file))))
                                                  asdf:*system-definition-search-functions*)"
                                             files)
                                     (format nil "(progn ~@[(asdf:initialize-output-translations
                                                   '(:output-translations (\"/\" (~s :**/ :*.*.*))
                                                     :ignore-inherited-configuration))~])"
                                             cache)
                                     forms)
                  append (list "--eval" text)))))

(defun %wait-until (seconds predicate)
  "PREDICATE's first true value within SECONDS, or NIL."
  (loop repeat (ceiling seconds 0.1)
        do (let ((value (funcall predicate)))
             (when value
               (return value)))
           (sleep 0.1)))

(deftest killed-lisp-leaves-no-browser
  (cond
    ((null (%chrome-executable)) (skip "no Chrome/Chromium (set CHROME_PATH)"))
    ((not (string= "SBCL" (lisp-implementation-type)))
     (skip "starts a child image with SBCL's --eval"))
    (t
     (uiop:with-temporary-file (:pathname out :prefix "browser-protocol-child")
       (let ((child (stack-process:launch
                     (%child-image-argv
                      "(asdf:load-system \"browser-protocol/launch\")"
                      "(let ((b (browser-protocol:launch-browser)))
    (format t \"~&(:BROWSER ~d ~s)~%\"
            (process-protocol:pid (browser-protocol:chrome-browser-process b))
            (uiop:native-namestring (browser-protocol:chrome-browser-profile b)))
    (finish-output)
    (sleep 60))")
                     :output out :error-output :output)))
         (unwind-protect
              (let ((line (%wait-until
                           300 (lambda ()
                                 (or (find-if (lambda (line) (uiop:string-prefix-p "(:BROWSER " line))
                                              (uiop:read-file-lines out))
                                     (and (not (stack-process:alive-p child)) :dead))))))
                (ok (stringp line) "the child launched a browser")
                (if (stringp line)
                    (destructuring-bind (pid profile) (rest (read-from-string line))
                      (ok (stack-process:pid-alive-p pid) "it runs")
                      (stack-process:kill child :force t)
                      (ok (%wait-until 15 (lambda () (not (stack-process:pid-alive-p pid))))
                          "the browser is gone")
                      (ok (%wait-until 15 (lambda () (not (uiop:directory-exists-p
                                                           (uiop:pathname-parent-directory-pathname
                                                            (uiop:parse-native-namestring
                                                             profile :ensure-directory t))))))
                          "so are its temporary files"))
                    (diag (uiop:read-file-string out))))
           (stack-process:kill child :force t)))))))

(deftest closed-browser-leaves-no-watchdog
  (let ((watchdog nil))
    (with-real-browser (b)
      (setf watchdog (browser-protocol::%chrome-watchdog b))
      (ok (stack-process:alive-p watchdog)))
    (when watchdog
      (ok (not (stack-process:alive-p watchdog))))))
