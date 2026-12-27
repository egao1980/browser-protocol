(in-package #:browser-protocol)

;;; screenshot → llm-image-part → generate with action tools → execute.

(defun %tool-schema (&rest properties)
  "PROPERTIES is a plist of name → (type description)."
  (let ((props (%ht))
        (required '()))
    (loop for (name type description required-p) on properties by #'cddddr
          do (setf (gethash name props)
                   (%ht "type" type "description" description))
             (when required-p
               (push name required)))
    (%ht "type" "object"
         "properties" props
         "required" (map 'vector #'identity (nreverse required)))))

(defun computer-use-tools ()
  "LLM-TOOL descriptors for click / type / scroll / navigate / done."
  (list
   (llm-protocol:make-llm-tool
    :name "click"
    :description "Click a CSS selector or page coordinates."
    :parameters (%tool-schema
                 "selector" "string" "CSS selector" nil
                 "x" "number" "X coordinate" nil
                 "y" "number" "Y coordinate" nil))
   (llm-protocol:make-llm-tool
    :name "type"
    :description "Type text into a selector or at coordinates."
    :parameters (%tool-schema
                 "text" "string" "Text to type" t
                 "selector" "string" "CSS selector" nil
                 "x" "number" "X coordinate" nil
                 "y" "number" "Y coordinate" nil))
   (llm-protocol:make-llm-tool
    :name "scroll"
    :description "Scroll a selector or the viewport."
    :parameters (%tool-schema
                 "selector" "string" "CSS selector" nil
                 "x" "number" "X coordinate" nil
                 "y" "number" "Y coordinate" nil
                 "dx" "number" "Horizontal delta" nil
                 "dy" "number" "Vertical delta" nil))
   (llm-protocol:make-llm-tool
    :name "navigate"
    :description "Navigate the browser to a URL."
    :parameters (%tool-schema
                 "url" "string" "Absolute URL" t))
   (llm-protocol:make-llm-tool
    :name "done"
    :description "Goal is complete. Stop the computer-use loop."
    :parameters (%tool-schema
                 "reason" "string" "Why the goal is done" nil))))

(defun %parse-tool-args (arguments)
  "→ a hash table; a BROWSER-ERROR for anything but a JSON object."
  (let ((args (cond
                ((null arguments) (%ht))
                ((and (consp arguments) (keywordp (car arguments)))
                 (%plist-to-ht arguments))
                ((stringp arguments)
                 (if (plusp (length (string-trim '(#\Space #\Tab #\Newline) arguments)))
                     (handler-case (%decode-json-string arguments)
                       (browser-error (c)
                         (error 'browser-error
                                :cause c :message "the arguments are not valid JSON")))
                     (%ht)))
                (t arguments))))
    (unless (hash-table-p args)
      (error 'browser-error :message "the arguments are not a JSON object"))
    args))

(defun %arg (args key type &optional required)
  "ARGS' value of KEY, NIL when absent; a BROWSER-ERROR when it is not a TYPE
   (STRING or REAL) or a REQUIRED one is missing."
  (let ((value (%jget args key)))
    (cond ((typep value type) value)
          ((or value required)
           (error 'browser-error
                  :message (format nil "argument ~a must be a ~:[string~;number~]"
                                   key (eq type 'real)))))))

(defun %action-name (call)
  (let ((name (llm-protocol:llm-tool-call-part-name call)))
    (when name (string-downcase (string name)))))

(defun execute-computer-action (backend call)
  "Run one LLM-TOOL-CALL-PART against BACKEND. → a plist :NAME, :ARGUMENTS (as
   the model wrote them), :RESULT, :DONE-P and :ERROR: the BROWSER-ERROR of a
   bad call or a failed action, for the model to read. BROWSER-DISCONNECTED is
   signalled."
  (let ((name (%action-name call))
        (arguments (llm-protocol:llm-tool-call-part-arguments call)))
    (handler-case
        (let* ((args (%parse-tool-args arguments))
               (selector (%arg args "selector" 'string))
               (x (%arg args "x" 'real))
               (y (%arg args "y" 'real)))
          (flet ((is (&rest names) (member name names :test #'equal)))
            (list :name name :arguments args
                  :result (cond
                            ((is "click")
                             (click backend :selector selector :x x :y y))
                            ((is "type" "type-text" "type_text")
                             (type-text backend (%arg args "text" 'string t)
                                        :selector selector :x x :y y))
                            ((is "scroll")
                             (scroll backend :selector selector :x x :y y
                                             :dx (%arg args "dx" 'real)
                                             :dy (%arg args "dy" 'real)))
                            ((is "navigate")
                             (navigate backend (%arg args "url" 'string t)))
                            ((is "done") :done)
                            (t (error 'browser-error
                                      :message (format nil "unknown action ~s" name))))
                  :done-p (is "done"))))
      (browser-disconnected (c) (error c))
      (browser-error (c)
        (list :name name :arguments arguments :error c)))))

(defclass computer-use-step-result ()
  ((response :initarg :response :reader computer-use-step-response :initform nil)
   (actions :initarg :actions :reader computer-use-step-actions :initform nil)
   (turns :initarg :turns :reader computer-use-step-turns :initform nil
          :documentation "The conversation after the step: the LLM-TURNs sent, the
   model's answer and a :tool turn per call. The next step's TURNS.")
   (done-p :initarg :done-p :reader computer-use-step-done-p :initform nil)
   (goal :initarg :goal :reader computer-use-step-goal :initform nil)))

(defun computer-use-step-result-p (object)
  (typep object 'computer-use-step-result))

(defun %image-part (octets)
  (llm-protocol:make-llm-image-part
   :data octets
   :media-type "image/png"))

(defun %without-images (turns)
  "TURNS without their images, and without the turns that had nothing else."
  (loop for turn in turns
        for parts = (llm-protocol:llm-turn-parts turn)
        for kept = (remove-if #'llm-protocol:llm-image-part-p parts)
        when (or kept (null parts))
          collect (if (= (length kept) (length parts))
                      turn
                      (llm-protocol:make-llm-turn
                       :role (llm-protocol:llm-turn-role turn) :parts kept))))

(defun %action-turn (call action)
  "The :tool turn that tells the model what came of CALL."
  (let ((problem (getf action :error)))
    (llm-protocol:tool-turn (llm-protocol:llm-tool-call-part-id call)
                            (if problem (princ-to-string problem) "ok")
                            :name (llm-protocol:llm-tool-call-part-name call)
                            :error-p (and problem t))))

(defun computer-use-step (backend llm-backend &key goal (screenshot t) turns)
  "One computer-use turn: optional screenshot → GENERATE with action tools → execute.
   GOAL is the user instruction. TURNS are the LLM-TURNs before it, e.g. the last
   step's COMPUTER-USE-STEP-TURNS (then without GOAL). A bad call or a failed
   action is an error result for the model; BROWSER-DISCONNECTED is signalled."
  (let* ((backend (%ensure-backend backend))
         (turns (llm-protocol:coerce-turns turns))
         (parts (append (and goal (list (llm-protocol:make-llm-text-part :text goal)))
                        (and screenshot (list (%image-part (screenshot backend))))))
         (sent (if (or parts (null turns))
                   (append turns (list (llm-protocol:make-llm-turn :role :user :parts parts)))
                   turns))
         (response (llm-protocol:generate llm-backend sent :tools (computer-use-tools)))
         (calls (llm-protocol:llm-response-tool-calls response))
         (actions (mapcar (lambda (call) (execute-computer-action backend call)) calls)))
    (make-instance 'computer-use-step-result
                   :response response
                   :actions actions
                   :turns (append sent
                                  (list (llm-protocol:make-llm-turn
                                         :role :assistant
                                         :parts (llm-protocol:llm-response-parts response)))
                                  (mapcar #'%action-turn calls actions))
                   :done-p (or (null calls)
                               (some (lambda (action) (and (getf action :done-p) t)) actions))
                   :goal goal)))

(defun computer-use-loop (backend llm-backend &key goal (max-steps 8)
                                                (screenshot t))
  "Repeat COMPUTER-USE-STEP until done or MAX-STEPS. → list of step results.
   Each step sees the calls and results before it, and only the newest screenshot."
  (check-type max-steps (integer 1 *))
  (loop repeat max-steps
        for step = (computer-use-step backend llm-backend :goal goal :screenshot screenshot)
          then (computer-use-step backend llm-backend
                                  :screenshot screenshot
                                  :turns (if screenshot
                                             (%without-images (computer-use-step-turns step))
                                             (computer-use-step-turns step)))
        collect step
        until (computer-use-step-done-p step)))

(defgeneric computer-use (backend goal &key llm-backend max-steps screenshot)
  (:documentation "Run COMPUTER-USE-LOOP on BACKEND for GOAL."))

(defmethod computer-use ((backend browser-backend) goal &key llm-backend
                         max-steps (screenshot t))
  (computer-use-loop backend llm-backend
                     :goal goal
                     :max-steps (or max-steps 8)
                     :screenshot screenshot))
