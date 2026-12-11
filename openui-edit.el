;;; openui-edit.el --- Merge completed OpenUI edit patches -*- lexical-binding: t; -*-

;;; Commentary:
;; Merge named statements while sharing the stream's source preparation,
;; statement boundaries, and reachability rules.

;;; Code:

(require 'openui-parser)

(defun openui--edit-statements (source library &optional patch)
  "Read edit SOURCE using LIBRARY, ignoring a truncated PATCH tail."
  (let* ((scan (openui--scan-source (openui--prepare-source source t) library))
         (tail (openui--scan-tail scan)))
    (if (and tail (not (and patch (openui--scan-incomplete scan))))
        (append (openui--scan-completed scan) (list tail))
      (openui--scan-completed scan))))

;;;###autoload
(cl-defun openui-merge (current patch &optional library)
  "Apply the completed PATCH to CURRENT using LIBRARY and return source text."
  (let* ((library (or library (openui-library-default)))
         (patch-statements (openui--edit-statements patch library t))
         (merged (openui-object))
         (replacements (openui-object)) order patch-order)
    (unless patch-statements (cl-return-from openui-merge current))
    (dolist (statement (openui--edit-statements current library))
      (let ((name (openui-statement-name statement)))
        (unless (gethash name merged) (push name order))
        (puthash name statement merged)))
    (dolist (statement patch-statements)
      (let ((name (openui-statement-name statement)))
        (unless (gethash name replacements) (push name patch-order))
        (puthash name statement replacements)))
    (dolist (name (nreverse patch-order))
      (let ((statement (gethash name replacements)))
        (if (equal (openui-statement-value statement) '(literal :null))
            (remhash name merged)
          (unless (gethash name merged) (push name order))
          (puthash name statement merged))))
    (setq order (cl-remove-if-not (lambda (name) (gethash name merged)) (nreverse order)))
    (let ((keep (if (gethash "root" merged)
                    (car (openui--reachable merged order "root" nil))
                  merged)))
      (string-join
       (cl-loop for name in order when (gethash name keep)
                collect (openui-statement-source (gethash name merged)))
       "\n"))))

(provide 'openui-edit)
;;; openui-edit.el ends here
