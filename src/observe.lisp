(in-package #:browser-protocol)

;;; Log lines and spans (#45). Neither has command params, typed text, scripts
;;; or page data, and a URL is without its query: %LOG-URL.

(defun %log-url (url)
  "URL for a log line or a span: no user, query or fragment; only the scheme of
   one that holds its content (data:, blob:, javascript:)."
  (let* ((colon (position #\: url))
         (authority (and colon (eql (mismatch "//" url :start2 (1+ colon)) 2)
                         (+ colon 3))))
    (cond ((null colon) "")
          ((null authority) (subseq url 0 (1+ colon)))
          (t (let* ((end (or (position-if (lambda (c) (find c "?#")) url) (length url)))
                    (path (or (position #\/ url :start authority :end end) end))
                    (user (position #\@ url :start authority :end path :from-end t)))
               (concatenate 'string (subseq url 0 authority)
                            (subseq url (if user (1+ user) authority) end)))))))

(defmacro %with-span ((name &rest attributes) &body body)
  "BODY in a telemetry-protocol span. Of an error it keeps the type: the message
   may quote the page."
  `(let ((telemetry-protocol:*record-exception-messages* nil))
     (telemetry-protocol:with-span (,name :kind :client :attributes (list ,@attributes))
       ,@body)))
