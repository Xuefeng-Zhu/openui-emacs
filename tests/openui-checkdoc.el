;;; openui-checkdoc.el --- Run Checkdoc in batch mode -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Read filenames after the command-line separator and fail on diagnostics.

;;; Code:

(require 'checkdoc)
(require 'cl-lib)

(let* ((files (cdr (member "--" command-line-args-left)))
       (report checkdoc-create-error-function)
       (issues 0)
       (checkdoc-create-error-function
        (lambda (&rest args)
          (cl-incf issues)
          (apply report args))))
  (setq command-line-args-left nil)
  (unless files (error "No files supplied for Checkdoc"))
  (mapc #'checkdoc-file files)
  (if (zerop issues)
      (princ (format "Checkdoc passed for %d files\n" (length files)))
    (kill-emacs 1)))

(provide 'openui-checkdoc)
;;; openui-checkdoc.el ends here
