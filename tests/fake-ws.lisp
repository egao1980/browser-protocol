(in-package #:browser-protocol/tests)

;;; A ws-protocol backend with no network: CONNECT-CDP talks to a function.
;;; ANSWER gets (method params) of each command and returns its result, a
;;; hash-table or NIL for an empty one. FAKE-WS-DROP closes the connection
;;; from the browser's side.

(defclass fake-ws-backend (ws-protocol:ws-backend)
  ((answer :initarg :answer :initform (constantly nil) :reader fake-ws-answer)
   (connection :initform nil :accessor fake-ws-connection)))

(defmethod ws-protocol:backend-ws-transports ((backend fake-ws-backend))
  '(:http/1.1))

(defclass fake-ws (ws-protocol:ws-connection)
  ((backend :initarg :backend :reader fake-ws-backend)
   (handlers :initform '() :accessor fake-ws-handlers)))

(defmethod ws-protocol:connect ((backend fake-ws-backend) client url &key &allow-other-keys)
  (declare (ignore client))
  (setf (fake-ws-connection backend)
        (make-instance 'fake-ws :backend backend :url url :ready-state :open)))

(defmethod ws-protocol:on-event ((connection fake-ws) event handler)
  (push (cons event handler) (fake-ws-handlers connection)))

(defun %fake-ws-emit (connection event &rest args)
  (loop for (name . handler) in (reverse (fake-ws-handlers connection))
        when (eq name event)
          do (apply handler args)))

(defmethod ws-protocol:send-text ((connection fake-ws) text &key)
  (ws-protocol:ensure-connection-open connection :send-text)
  (let ((command (json-protocol:decode text))
        (reply (make-hash-table :test 'equal)))
    (setf (gethash "id" reply) (gethash "id" command)
          (gethash "result" reply)
          (or (funcall (fake-ws-answer (fake-ws-backend connection))
                       (gethash "method" command) (gethash "params" command))
              (make-hash-table :test 'equal)))
    (%fake-ws-emit connection :message (json-protocol:encode reply))))

(defmethod ws-protocol:close-connection ((connection fake-ws) &key code reason)
  (declare (ignore code reason))
  (setf (ws-protocol:ready-state connection) :closed))

(defun fake-ws-drop (backend &key code reason)
  "The browser's side closes BACKEND's connection."
  (let ((connection (fake-ws-connection backend)))
    (setf (ws-protocol:ready-state connection) :closed)
    (%fake-ws-emit connection :close :code code :reason reason)))

(defun connect-fake (backend)
  "A CHROME-BROWSER-BACKEND on BACKEND, a FAKE-WS-BACKEND."
  (browser-protocol:connect-cdp "ws://fake.test/devtools/page/1" :ws-backend backend))
