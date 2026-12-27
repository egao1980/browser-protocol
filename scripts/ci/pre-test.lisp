;;;; CI hook (cl-repository ci action, phase test), loaded in the process that
;;;; runs the tests, before them (#12). With BROWSER_CI_FFMPEG=1 on a
;;;; GitHub-hosted runner: install ffmpeg and ffprobe, so that the live tests of
;;;; browser-protocol/record run. Anywhere else, the self-hosted Mac included,
;;;; nothing is installed.

(in-package #:cl-user)

(defun browser-protocol-ci-run (command)
  "Run COMMAND, a list, up to three times: package servers fail now and then."
  (loop for attempt from 1 to 3
        do (format t "~&; ci: ~{~a~^ ~}~%" command)
           (when (eql 0 (nth-value 2 (uiop:run-program command :output *standard-output*
                                                               :error-output :output
                                                               :ignore-error-status t)))
             (return))
           (when (= attempt 3)
             (error "browser-protocol ci: ~{~a~^ ~} failed" command))
           (sleep 10)))

(when (and (equal "1" (uiop:getenv "BROWSER_CI_FFMPEG"))
           (equal "github-hosted" (uiop:getenv "RUNNER_ENVIRONMENT")))
  (cond ((uiop:os-windows-p)
         (browser-protocol-ci-run '("choco" "install" "ffmpeg" "--yes" "--no-progress")))
        ((uiop:os-macosx-p)
         (browser-protocol-ci-run '("brew" "install" "--quiet" "ffmpeg")))
        (t                              ; root in the ci-base container
         (browser-protocol-ci-run '("apt-get" "update" "-q"))
         (browser-protocol-ci-run '("apt-get" "install" "-y" "-q" "--no-install-recommends"
                                    "ffmpeg"))))
  (browser-protocol-ci-run '("ffprobe" "-hide_banner" "-version")))
