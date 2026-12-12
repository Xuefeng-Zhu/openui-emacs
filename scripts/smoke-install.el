;;; smoke-install.el --- Test OpenUI installation in a clean profile -*- lexical-binding: t; no-byte-compile: t; -*-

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
  (let ((case-fold-search t)
        ;; Ignore installation notices from relocated Emacs builds.
        (output (replace-regexp-in-string
                 "^Warning: \\(?:arch-dependent data dir\\|Lisp directory\\) .*\n" "" output)))
    (should-not (string-match-p "\\_<\\(?:redefined\\|error\\|warning\\)\\_>" output))))

(ert-deftest openui-smoke-readme-checkout-starts-in-an-empty-directory ()
  (with-temp-buffer
    (insert-file-contents (expand-file-name "README.md" openui-smoke--checkout))
    (should (search-forward "### Try the demos from a checkout" nil t))
    (should (search-forward "```sh\n" nil t))
    (should (looking-at-p
             (regexp-quote
              (concat "git clone https://github.com/Xuefeng-Zhu/openui-emacs\n"
                      "cd openui-emacs\n"
                      "emacs -Q -L . -l openui -f openui-demo\n"
                      "emacs -Q -L . -l openui -f openui-chat-offline\n"))))))

(ert-deftest openui-smoke-renderer-only-hello ()
  (let* ((default-directory (file-name-as-directory (make-temp-file "openui-consumer-" t)))
         (renderer (expand-file-name "openui"))
         (emacs (expand-file-name invocation-name invocation-directory))
         (process-environment (copy-sequence process-environment)))
    (unwind-protect
        (progn
          (setenv "HOME" default-directory)
          (setenv "EMACSLOADPATH" nil)
          (make-directory renderer)
          (dolist (source (file-expand-wildcards
                           (expand-file-name "openui*.el" openui-smoke--checkout) t))
            (copy-file source (expand-file-name (file-name-nondirectory source) renderer)))
          (copy-directory (expand-file-name "spec" openui-smoke--checkout)
                          (expand-file-name "spec" renderer))
          (let ((output
                 (openui-smoke--run
                  emacs "-Q" "--batch" "-L" renderer "-l" "openui" "--eval"
                  (prin1-to-string
                   '(let ((runtime (openui-runtime-create)))
                      (openui-runtime-load runtime "root = TextContent(\"Hello\")")
                      (with-current-buffer (openui-view-mount runtime)
                        (unless (and (derived-mode-p 'openui-view-mode)
                                     (null openui-view--diagnostics))
                          (error "Failed to render Hello: %S" openui-view--diagnostics))
                        (princ (buffer-string))))))))
            (openui-smoke--clean-output output)
            (should (string-match-p "Hello" output))))
      (delete-directory default-directory t))))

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
          (dolist (file '("tests/openui-llm-test.el" "tests/openui-chat-test.el"
                          "tests/openui-test-helpers.el"
                          "scripts/bench-stream.el" "scripts/smoke-install.el" "examples/stream.el"))
            (should (file-regular-p (expand-file-name file checkout))))
          (make-directory packages)
          (openui-smoke--clean-output
           (openui-smoke--run
            emacs "-Q" "--batch" "--eval"
            (prin1-to-string
             `(progn
                (require 'package-vc)
                (setq package-user-dir ,packages package-archives nil)
                (package-vc-install-from-checkout ,checkout "openui")
                (let ((tests (expand-file-name "tests" ,checkout)))
                  (dolist (entry load-history)
                    (when (and (car entry) (file-in-directory-p (car entry) tests))
                      (error "OpenUI installation loaded test code: %s" (car entry)))))))))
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
                      (let ((library (locate-library "openui")))
                        (unless (and (package-installed-p 'openui) library
                                     (file-in-directory-p library ,checkout))
                          (error "OpenUI did not activate from the installed checkout")))
                      (dolist (command '(openui-demo openui-chat-offline))
                        (unless (and (commandp command) (autoloadp (symbol-function command)))
                          (error "Missing demo autoload for %s" command))
                        (call-interactively command)))))))
            (openui-smoke--clean-output output)
            (should (string-match-p "Trail planning" output))
            (should (string-match-p "Your name" output))
            (should (string-match-p "Last request: none" output))
            (should (string-match-p "Offline replay +Done" output))
            (should (string-match-p "Wed" output))))
      (delete-directory default-directory t))))

(provide 'openui-smoke-install)
;;; smoke-install.el ends here
