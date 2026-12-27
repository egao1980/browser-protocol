(in-package #:browser-protocol)

(defun %report-log-tail (condition stream)
  (format stream "~@[~%The browser's last output:~%~a~]" (browser-error-log-tail condition)))

(define-condition browser-error (error)
  ((message :initarg :message :reader browser-error-message :initform nil)
   (url :initarg :url :reader browser-error-url :initform nil)
   (method :initarg :method :reader browser-error-method :initform nil)
   (cause :initarg :cause :reader browser-error-cause :initform nil
          :documentation "The wrapped condition (JSON, websocket, process), if any.")
   (log-tail :initarg :log-tail :reader browser-error-log-tail :initform nil
             :documentation "The last lines the browser wrote (a string), when
              LAUNCH-BROWSER started it and it wrote any."))
  (:report (lambda (c s)
             (format s "browser error~@[ (~a)~]~@[: ~a~]"
                     (browser-error-method c)
                     (browser-error-message c))
             (%report-log-tail c s))))

(define-condition browser-timeout (browser-error)
  ((limit :initarg :limit :reader browser-timeout-limit :initform nil))
  (:report (lambda (c s)
             (format s "browser timeout~@[ (~as)~]~@[: ~a~]"
                     (browser-timeout-limit c)
                     (browser-error-message c))
             (%report-log-tail c s))))

(define-condition browser-disconnected (browser-error)
  ((close-code :initarg :close-code :reader browser-disconnected-close-code :initform nil
               :documentation "The websocket close code, or NIL: closed with no Close frame.")
   (close-reason :initarg :close-reason :reader browser-disconnected-close-reason
                 :initform nil)
   (process-status :initarg :process-status :reader browser-disconnected-process-status
                   :initform nil
                   :documentation ":EXITED, :RUNNING (only the connection ended), or
                    NIL: not a browser LAUNCH-BROWSER started.")
   (exit-code :initarg :exit-code :reader browser-disconnected-exit-code :initform nil
              :documentation "The browser's exit code once :EXITED."))
  (:report (lambda (c s)
             (format s "browser disconnected~@[: ~a~]~@[; close code ~a~]~@[ (~a)~]"
                     (browser-error-message c)
                     (browser-disconnected-close-code c)
                     (browser-disconnected-close-reason c))
             (case (browser-disconnected-process-status c)
               (:exited (format s "; the browser has exited~@[ (code ~a)~]"
                                (browser-disconnected-exit-code c)))
               (:running (format s "; the browser is still running")))
             (%report-log-tail c s))))

(defun call-with-browser-restarts (thunk)
  "Establish RETRY / USE-VALUE around THUNK."
  (tagbody
   :retry
     (return-from call-with-browser-restarts
       (restart-case (funcall thunk)
         (retry ()
           :report "Retry the browser operation"
           (go :retry))
         (use-value (value)
           :report "Use a supplied value instead"
           :interactive (lambda ()
                          (format *query-io* "Value to use: ")
                          (force-output *query-io*)
                          (list (read *query-io*)))
           value)))))

(defmacro with-browser-restarts (&body body)
  `(call-with-browser-restarts (lambda () ,@body)))

(defun invoke-retry (&optional condition)
  (let ((r (find-restart 'retry condition)))
    (when r (invoke-restart r))))
