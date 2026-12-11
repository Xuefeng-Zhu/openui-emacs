;;; smoke-install.el --- Test OpenUI installation in a clean profile -*- lexical-binding: t; -*-

;;; Commentary:
;; Install from a local checkout and invoke both demos through their autoloads.

;;; Code:

(require 'ert)

(defconst openui-smoke--checkout
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "Path to the OpenUI checkout.")

(defun openui-smoke--run (program &rest args)
  "Run PROGRAM with ARGS and return its output, asserting success."
  (with-temp-buffer
    (let ((status (apply #'call-process program nil t nil args)))
      (should (equal (cons status (and (not (equal status 0)) (buffer-string))) '(0))))
    (buffer-string)))

(defun openui-smoke--copy-checkout (destination)
  "Copy the package working tree into a local checkout at DESTINATION."
  (openui-smoke--run "git" "clone" "--shared" "--no-checkout"
                     openui-smoke--checkout destination)
  (dolist (file (split-string
                 (openui-smoke--run "git" "-C" openui-smoke--checkout "ls-files"
                                    "-z" "--cached" "--others" "--exclude-standard")
                 "\0" t))
    (let ((source (expand-file-name file openui-smoke--checkout))
          (target (expand-file-name file destination)))
      (when (file-exists-p source)
        (make-directory (file-name-directory target) t)
        (copy-file source target t)))))

(defun openui-smoke--clean-output (output)
  "Assert that package activation reports no problems in OUTPUT."
  (should-not (string-match-p "\\_<\\(?:redefined\\|error\\|warning\\)\\_>" output)))

(ert-deftest openui-smoke-install-from-checkout ()
  (let* ((default-directory (file-name-as-directory (make-temp-file "openui-install-" t)))
         (checkout (expand-file-name "checkout/"))
         (packages (expand-file-name "elpa"))
         (emacs (expand-file-name invocation-name invocation-directory))
         (process-environment (copy-sequence process-environment)))
    (unwind-protect
        (progn
          (setenv "HOME" default-directory)
          (setenv "EMACSLOADPATH" nil)
          (setenv "XDG_CONFIG_HOME" (expand-file-name "config"))
          ;; package-vc writes generated files into the linked checkout.
          (openui-smoke--copy-checkout checkout)
          (make-directory packages)
          (openui-smoke--clean-output
           (openui-smoke--run
            emacs "-Q" "--batch" "--eval"
            (prin1-to-string
             `(progn
                (require 'package-vc)
                (setq package-user-dir ,packages package-archives nil)
                (package-vc-install-from-checkout ,checkout "openui")))))
          (dolist (directory '("tests" "scripts"))
            (should-not (directory-files-recursively (expand-file-name directory checkout)
                                                     "\\.elc\\'")))
          (should-not (file-exists-p (expand-file-name "examples/stream.elc" checkout)))
          (let ((output
                 (openui-smoke--run
                  emacs "-Q" "--batch" "--eval"
                  (prin1-to-string
                   `(progn
                      (require 'package)
                      (setq package-user-dir ,packages)
                      (package-initialize)
                      (dolist (command '(openui-demo openui-chat-offline))
                        (unless (and (commandp command) (autoloadp (symbol-function command)))
                          (error "Missing demo autoload for %s" command))
                        (call-interactively command)))))))
            (openui-smoke--clean-output output)
            (should (string-match-p "Trail planning" output))
            (should (string-match-p "Your name" output))
            (should (string-match-p "Offline replay +Done" output))
            (should (string-match-p "Wed" output))))
      (delete-directory default-directory t))))

(provide 'openui-smoke-install)
;;; smoke-install.el ends here
