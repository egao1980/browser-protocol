(in-package #:browser-protocol/tests)

(deftest computer-use-step-click
  (let* ((browser (browser-protocol:make-mock-browser-backend))
         (llm (llm-protocol:make-mock-llm-backend
               :tool-calls (list (llm-protocol:make-llm-tool-call-part
                                  :id "c1"
                                  :name "click"
                                  :arguments "{\"selector\":\"#go\"}"))))
         (step (browser-protocol:computer-use-step
                browser llm :goal "click the go button")))
    (ok (browser-protocol:computer-use-step-result-p step))
    (ok (not (browser-protocol:computer-use-step-done-p step)))
    (ok (equal "click"
               (getf (first (browser-protocol:computer-use-step-actions step))
                     :name)))
    (ok (equal "#go"
               (getf (first (browser-protocol:mock-browser-clicks browser))
                     :selector)))))

(deftest computer-use-loop-stops-on-done
  (let* ((n 0)
         (browser (browser-protocol:make-mock-browser-backend))
         (llm (llm-protocol:make-mock-llm-backend
               :handler (lambda (backend turns &key &allow-other-keys)
                          (declare (ignore backend turns))
                          (incf n)
                          (llm-protocol:make-llm-response
                           :parts (list (if (>= n 2)
                                            (llm-protocol:make-llm-tool-call-part
                                             :name "done"
                                             :arguments "{}")
                                            (llm-protocol:make-llm-tool-call-part
                                             :name "click"
                                             :arguments "{\"selector\":\"#a\"}")))
                           :finish-reason :tool-use))))
         (steps (browser-protocol:computer-use-loop
                 browser llm :goal "finish" :max-steps 5)))
    (ok (= 2 (length steps)))
    (ok (not (browser-protocol:computer-use-step-done-p (first steps))))
    (ok (browser-protocol:computer-use-step-done-p (second steps)))
    (ok (= 1 (length (browser-protocol:mock-browser-clicks browser))))))

;;; --- history (#40) ---------------------------------------------------------

(defun %scripted-llm (script)
  "→ a mock LLM that answers step N with the Nth (name arguments) call of SCRIPT,
   and a function → the turns it was given, a list per step."
  (let ((seen '()))
    (values (llm-protocol:make-mock-llm-backend
             :handler (lambda (backend turns &key &allow-other-keys)
                        (declare (ignore backend))
                        (push turns seen)
                        (destructuring-bind (name arguments) (nth (1- (length seen)) script)
                          (llm-protocol:make-llm-response
                           :parts (list (llm-protocol:make-llm-tool-call-part
                                         :id (format nil "c~d" (length seen))
                                         :name name :arguments arguments))
                           :finish-reason :tool-use))))
            (lambda () (reverse seen)))))

(defun %tool-results (turns)
  "→ ((id error-p content) …) of the tool results in TURNS."
  (loop for turn in turns
        append (loop for part in (llm-protocol:llm-turn-parts turn)
                     when (llm-protocol:llm-tool-result-part-p part)
                       collect (list (llm-protocol:llm-tool-result-part-id part)
                                     (llm-protocol:llm-tool-result-part-error-p part)
                                     (llm-protocol:llm-tool-result-part-content part)))))

(deftest computer-use-loop-keeps-the-history
  (multiple-value-bind (llm seen)
      (%scripted-llm '(("click" "{\"selector\":\"#a\"}")
                       ("navigate" "{\"url\":\"https://ex.test/\"}")
                       ("done" "{}")))
    (browser-protocol:computer-use-loop (browser-protocol:make-mock-browser-backend) llm
                                        :goal "finish")
    (destructuring-bind (one two three) (funcall seen)
      (ok (equal '(:user) (mapcar #'llm-protocol:llm-turn-role one)))
      (ok (equal '(:user :assistant :tool :user) (mapcar #'llm-protocol:llm-turn-role two)))
      (ok (equal '("c1") (loop for turn in two
                               append (loop for part in (llm-protocol:llm-turn-parts turn)
                                            when (llm-protocol:llm-tool-call-part-p part)
                                              collect (llm-protocol:llm-tool-call-part-id part)))))
      (ok (equal '(("c1" nil "ok")) (%tool-results two)))
      (ok (equal '(("c1" nil "ok") ("c2" nil "ok")) (%tool-results three)))
      (ok (equal "finish" (llm-protocol:turn-text (first three))) "the goal stays")
      (dolist (turns (list one two three))
        (ok (= 1 (loop for turn in turns
                       sum (count-if #'llm-protocol:llm-image-part-p
                                     (llm-protocol:llm-turn-parts turn))))
            "one screenshot, the newest")))))

(deftest computer-use-loop-without-screenshots
  (multiple-value-bind (llm seen)
      (%scripted-llm '(("click" "{\"selector\":\"#a\"}") ("done" "{}")))
    (browser-protocol:computer-use-loop (browser-protocol:make-mock-browser-backend) llm
                                        :goal "finish" :screenshot nil)
    (ok (equal '(:user :assistant :tool)
               (mapcar #'llm-protocol:llm-turn-role (second (funcall seen)))))))

(defclass missing-element-browser (browser-protocol:mock-browser-backend) ())

(defmethod browser-protocol:click ((backend missing-element-browser) &key selector x y)
  (declare (ignore x y))
  (cond ((equal selector "#none") (error 'browser-protocol:browser-error :message "no element #none"))
        ((equal selector "#gone") (error 'browser-protocol:browser-disconnected))
        (t (call-next-method))))

(deftest computer-use-loop-answers-a-bad-call-with-an-error-result
  (multiple-value-bind (llm seen)
      (%scripted-llm '(("type" "{\"text\": \"hel")
                       ("type" "{}")
                       ("navigate" "[1]")
                       ("click" "{\"x\":\"12\",\"y\":3}")
                       ("fly" "{}")
                       ("click" "{\"selector\":\"#none\"}")
                       ("click" "{\"selector\":\"#a\"}")
                       ("done" "{}")))
    (let* ((browser (make-instance 'missing-element-browser))
           (steps (browser-protocol:computer-use-loop browser llm :goal "finish"))
           (results (%tool-results (first (last (funcall seen))))))
      (ok (= 8 (length steps)))
      (ok (equal '(t t t t t t nil) (mapcar #'second results)))
      (ok (search "JSON" (third (first results))))
      (ok (search "text" (third (second results))))
      (ok (search "fly" (third (fifth results))))
      (ok (search "no element #none" (third (sixth results))))
      (ok (typep (getf (first (browser-protocol:computer-use-step-actions (first steps))) :error)
                 'browser-protocol:browser-error))
      (ok (= 1 (length (browser-protocol:mock-browser-clicks browser)))))))

(deftest computer-use-loop-ends-with-the-connection
  (ok (signals (browser-protocol:computer-use-loop
                (make-instance 'missing-element-browser)
                (%scripted-llm '(("click" "{\"selector\":\"#gone\"}")))
                :goal "finish")
               'browser-protocol:browser-disconnected)))

(deftest computer-use-tools-include-actions
  (let ((names (mapcar #'llm-protocol:llm-tool-name
                       (browser-protocol:computer-use-tools))))
    (ok (equal '("click" "type" "scroll" "navigate" "done") names))))
