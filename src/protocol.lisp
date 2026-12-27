(in-package #:browser-protocol)

;;; Headless browser GFs. Chromium conceptually runs inside an A9 sandbox
;;; (compute-protocol). A compute backend is optional — not required.

(defclass browser-backend ()
  ((compute-backend :initarg :compute-backend :accessor browser-compute-backend
                    :initform nil)
   (sandbox-spec :initarg :sandbox-spec :accessor browser-sandbox-spec
                 :initform nil))
  (:documentation
   "Headless browser. COMPUTE-BACKEND / SANDBOX-SPEC are optional A9 handles;
    this protocol does not launch podman."))

(defun browser-backend-p (object)
  (typep object 'browser-backend))

(defvar *browser-backend* nil
  "Current BROWSER-BACKEND, or NIL.")

(defun %ensure-backend (&optional backend)
  "BACKEND, else *BROWSER-BACKEND* (the NIL-backend methods pass NIL), else
   BROWSER-ERROR with a USE-VALUE restart."
  (or backend
      *browser-backend*
      (restart-case
          (error 'browser-error
                 :message "*browser-backend* is nil — bind a backend")
        (use-value (supplied)
          :report "Use a supplied browser backend"
          :interactive (lambda ()
                         (format *query-io* "Browser backend: ")
                         (force-output *query-io*)
                         (list (read *query-io*)))
          supplied))))

(defclass browser-target ()
  ((id :initarg :id :accessor browser-target-id :initform nil)
   (type :initarg :type :accessor browser-target-type :initform "page")
   (url :initarg :url :accessor browser-target-url :initform nil)
   (title :initarg :title :accessor browser-target-title :initform nil)))

(defun browser-target-p (object)
  (typep object 'browser-target))

(defun make-browser-target (&key id (type "page") url title)
  (make-instance 'browser-target :id id :type type :url url :title title))

(defgeneric navigate (backend url &key wait-until timeout)
  (:documentation "Navigate BACKEND to URL. → URL.
   WAIT-UNTIL (Playwright's wait_until): :load (default) returns once the
   new document's load event fired, :domcontentloaded at DOMContentLoaded,
   :commit (or NIL) as soon as the navigation is committed. TIMEOUT is in
   seconds (default: the backend's). A failed navigation (DNS, refused)
   signals BROWSER-ERROR with the URL."))

(defgeneric dom-snapshot (backend)
  (:documentation "Current DOM as a string or node plist."))

(defgeneric screenshot (backend &key full-page clip selector format quality)
  (:documentation "Image octets (vector of unsigned-byte 8), PNG unless FORMAT
   says otherwise (Playwright's page.screenshot). With no options, the
   viewport. FULL-PAGE true: the whole scrollable page. CLIP: a region in CSS
   pixels of the page, a plist (:x :y :width :height) or a hash-table.
   SELECTOR: the bounding box of the first element it matches (no element:
   BROWSER-ERROR). FORMAT :png (default), :jpeg or :webp; QUALITY 0..100 for
   :jpeg and :webp. The mock backend records the options it got."))

(defgeneric click (backend &key selector x y)
  (:documentation "Click SELECTOR or coordinates X/Y."))

(defgeneric type-text (backend text &key selector x y)
  (:documentation "Type TEXT behind the text of the element SELECTOR matches, at
   X/Y, or into the focused element; the page gets an input event. → TEXT."))

(defgeneric scroll (backend &key selector x y dx dy)
  (:documentation "Scroll SELECTOR or the viewport by DX/DY."))

(defgeneric eval-js (backend expression)
  (:documentation "Evaluate JS EXPRESSION. → result. A Promise is awaited
   (Playwright's evaluate): its value is the result, a rejection signals
   BROWSER-ERROR like a thrown exception. For the Promise RemoteObject
   itself, send Runtime.evaluate with CDP-CALL."))

(defgeneric print-pdf (backend &key landscape display-header-footer print-background
                                    scale paper-width paper-height page-size margins
                                    prefer-css-page-size page-ranges
                                    header-template footer-template)
  (:documentation "Print the current page to PDF octets. Options left out keep
   the browser's defaults (Chrome: Letter, 0.4 in margins, no backgrounds,
   CSS @page size ignored). PAPER-WIDTH / PAPER-HEIGHT are inches; PAGE-SIZE
   (:a3 :a4 :a5 :letter :legal :tabloid) sets both. MARGINS: inches, one
   number for all four or a list (top right bottom left).
   PREFER-CSS-PAGE-SIZE true lets the document's @page size win.
   PAGE-RANGES is a string (\"1-3, 5\"). The rest map to Page.printToPDF's
   options of the same name. The mock backend records the options it got."))

(defgeneric set-input-files (backend selector paths)
  (:documentation "Set the files of the <input type=file> SELECTOR matches
   (Playwright's setInputFiles). PATHS: a pathname designator or a list of
   them; NIL clears the input. No element: BROWSER-ERROR. → PATHS."))

(defgeneric connect-browser (backend &key url ws-url)
  (:documentation "Attach to a browser. URL / WS-URL are optional CDP endpoints."))

(defgeneric close-browser (backend)
  (:documentation "Detach / close the browser session."))

(defgeneric list-targets (backend)
  (:documentation "→ list of BROWSER-TARGET."))

(defmacro %define-browser-around (name extra-keys)
  (let ((ignored (loop for k in extra-keys
                       unless (member k '(&key &allow-other-keys))
                         collect (if (consp k) (car k) k))))
    `(defmethod ,name :around (backend ,@extra-keys)
       ,@(when ignored `((declare (ignore ,@ignored))))
       (call-with-browser-restarts (lambda () (call-next-method))))))

(%define-browser-around navigate (url &key wait-until timeout))
(%define-browser-around dom-snapshot ())
(%define-browser-around screenshot (&key &allow-other-keys))
(%define-browser-around click (&key selector x y))
(%define-browser-around type-text (text &key selector x y))
(%define-browser-around scroll (&key selector x y dx dy))
(%define-browser-around eval-js (expression))
(%define-browser-around print-pdf (&key &allow-other-keys))
(%define-browser-around set-input-files (selector paths))
(%define-browser-around connect-browser (&key url ws-url))
(%define-browser-around close-browser ())
(%define-browser-around list-targets ())

(defmethod navigate ((backend null) url &key (wait-until :load) timeout)
  (navigate (%ensure-backend backend) url :wait-until wait-until :timeout timeout))

(defmethod dom-snapshot ((backend null))
  (dom-snapshot (%ensure-backend backend)))

(defmethod screenshot ((backend null) &rest options &key &allow-other-keys)
  (apply #'screenshot (%ensure-backend backend) options))

(defmethod click ((backend null) &key selector x y)
  (click (%ensure-backend backend) :selector selector :x x :y y))

(defmethod type-text ((backend null) text &key selector x y)
  (type-text (%ensure-backend backend) text :selector selector :x x :y y))

(defmethod scroll ((backend null) &key selector x y dx dy)
  (scroll (%ensure-backend backend) :selector selector :x x :y y :dx dx :dy dy))

(defmethod eval-js ((backend null) expression)
  (eval-js (%ensure-backend backend) expression))

(defmethod print-pdf ((backend null) &rest options &key &allow-other-keys)
  (apply #'print-pdf (%ensure-backend backend) options))

(defmethod set-input-files ((backend null) selector paths)
  (set-input-files (%ensure-backend backend) selector paths))

(defmethod connect-browser ((backend null) &key url ws-url)
  (connect-browser (%ensure-backend backend) :url url :ws-url ws-url))

(defmethod close-browser ((backend null))
  (close-browser (%ensure-backend backend)))

(defmethod list-targets ((backend null))
  (list-targets (%ensure-backend backend)))

;;; --- shared helpers --------------------------------------------------------

(defun %ht (&rest kvs)
  (let ((h (make-hash-table :test 'equal)))
    (loop for (k v) on kvs by #'cddr
          unless (or (null k) (eq v :omit) (null v))
            do (setf (gethash k h) v))
    h))

(defun %camel-name (name)
  "A symbol name as Lisp code spells it → CDP's camelCase: request-id →
   requestId, url-pattern → urlPattern."
  (let ((parts (uiop:split-string (string-downcase name) :separator "-")))
    (format nil "~a~{~:(~a~)~}" (first parts) (rest parts))))

(defun %keyword-name (key)
  "The JSON name of a plist / alist key. A string stays as it is. A symbol
   whose name has a lowercase letter (:|requestId|) keeps it; any other is
   camelCased (:request-id → \"requestId\"). :returnByValue reads as
   RETURNBYVALUE and becomes \"returnbyvalue\": write :return-by-value."
  (cond
    ((stringp key) key)
    ((symbolp key)
     (let ((name (symbol-name key)))
       (if (some #'lower-case-p name)
           name
           (%camel-name name))))
    (t (princ-to-string key))))

(defun %jget (object key)
  "Lookup KEY on a JSON object (hash-table string keys, or plist/alist)."
  (let ((keys (etypecase key
                (string (list key
                              (intern (string-upcase key) :keyword)))
                (symbol (remove-duplicates
                         (list (%keyword-name key)
                               (string-downcase (symbol-name key))
                               (symbol-name key)
                               key)
                         :test #'equal :from-end t)))))
    (cond
      ((hash-table-p object)
       (dolist (k keys)
         (multiple-value-bind (val present) (gethash k object)
           (when present (return-from %jget val))))
       nil)
      ((and (consp object) (keywordp (car object)))
       (getf object (if (keywordp key)
                        key
                        (intern (string-upcase (string key)) :keyword))))
      ((listp object)
       (dolist (k keys)
         (let ((cell (assoc k object :test #'equal)))
           (when cell (return-from %jget (cdr cell)))))
       nil)
      (t nil))))

(defun %plist-p (value)
  (and (consp value) (keywordp (car value))))

(defun %json-param-value (value)
  "VALUE with the plists inside it made string-key hash-tables: a plist, a
   list of plists, and the plists in a vector (json-protocol's arrays)."
  (cond
    ((%plist-p value) (%plist-to-ht value))
    ((and (listp value) (%plist-p (car value)))
     (mapcar #'%json-param-value value))
    ((and (vectorp value) (not (stringp value)) (some #'%plist-p value))
     (map 'vector #'%json-param-value value))
    (t value)))

(defun %plist-to-ht (plist)
  (let ((h (make-hash-table :test 'equal)))
    (loop for (k v) on plist by #'cddr
          do (setf (gethash (%keyword-name k) h) (%json-param-value v)))
    h))

(defun %as-json-object (params)
  (cond
    ((null params) (%ht))
    ((hash-table-p params) params)
    ((and (consp params) (keywordp (car params))) (%plist-to-ht params))
    ((and (consp params) (consp (car params)))
     (let ((h (make-hash-table :test 'equal)))
       (dolist (pair params h)
         (setf (gethash (%keyword-name (car pair)) h) (%json-param-value (cdr pair))))))
    (t params)))

(defun %encode-json-string (value)
  "Lisp value → compact JSON text through json-protocol."
  (json-protocol:encode value))

(defun %decode-json-string (source)
  "JSON text → Lisp value through json-protocol (objects are string-key
   hash-tables, false is NIL, null is :NULL). Malformed text signals
   BROWSER-ERROR with the json-protocol condition as its cause."
  (handler-case (json-protocol:decode source)
    (json-protocol:json-error (c)
      (error 'browser-error
             :message (format nil "malformed JSON from the browser: ~a" c)
             :cause c))))
