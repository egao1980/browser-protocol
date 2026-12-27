(in-package #:browser-protocol/tests)

;;; #34: the secondary systems ship in browser-protocol's package.

(deftest one-version
  (let ((version (asdf:component-version (asdf:find-system "browser-protocol")))
        (names (remove "browser-protocol" (asdf:registered-systems)
                       :key #'asdf:primary-system-name :test-not #'string=)))
    (ok (<= 6 (length names)))
    (dolist (name (sort names #'string<))
      (ok (equal version (asdf:component-version (asdf:find-system name)))
          (format nil "~a is ~a" name version)))))
