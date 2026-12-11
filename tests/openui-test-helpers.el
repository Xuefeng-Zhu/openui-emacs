;;; openui-test-helpers.el --- Helpers for OpenUI tests -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Shared helpers for asynchronous chat and completion tests.

;;; Code:

(require 'ert)

(defun openui-test--wait (predicate)
  "Process events until PREDICATE succeeds or fail the test."
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (should (funcall predicate))))

(provide 'openui-test-helpers)
;;; openui-test-helpers.el ends here
