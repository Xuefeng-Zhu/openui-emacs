;;; openui-conformance.el --- Official OpenUI fixture adapter -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Compare canonical program and interaction results to the upstream fixtures.

;;; Code:

(require 'cl-lib)
(require 'openui)

(defconst openui-conformance-directory
  (expand-file-name "fixtures/1.0" (file-name-directory load-file-name))
  "Path to the bundled fixtures.")

(defun openui-conformance-library ()
  "Load the fixture library."
  (openui-library-load (expand-file-name "library.json" openui-conformance-directory)))

(defun openui-conformance-options ()
  "Return the host functions used by the fixture library."
  (list :functions (openui-object "Upper" (lambda (args) (upcase (gethash "text" args))))))

(defun openui-conformance-equal (actual expected label)
  "Compare ACTUAL with EXPECTED and report differences under LABEL."
  (unless (openui-json-equal actual expected)
    (error "%s\n  expected %S\n  actual   %S" label expected actual)))

(defun openui-conformance-fields-p (expected actual)
  "Return non-nil when EXPECTED is a subset of the fields of ACTUAL."
  (and (hash-table-p actual)
       (cl-loop for key being the hash-keys of expected using (hash-value value)
                always (openui-json-equal (gethash key actual :openui-missing) value))))

(defun openui-conformance-claims (expected actual)
  "Match each claim in EXPECTED to a distinct diagnostic in ACTUAL."
  (let ((remaining (append actual nil)))
    (dolist (claim (sort (append expected nil)
                         (lambda (a b) (> (hash-table-count a) (hash-table-count b)))))
      (let ((match (cl-find-if (lambda (item) (openui-conformance-fields-p claim item))
                               remaining)))
        (unless match (error "Expected diagnostic %S in %S" claim actual))
        (setq remaining (delq match remaining))))))

(defun openui-conformance-summary (program library expected)
  "Check PROGRAM with LIBRARY against EXPECTED and return the frame."
  (let* ((runtime (apply #'openui-runtime-create library (openui-conformance-options)))
         (frame (openui-runtime-load runtime program))
         (actual (openui-frame-summary frame)))
    (dolist (key '("root" "incomplete" "state" "statements"))
      (when (gethash key expected)
        (openui-conformance-equal (gethash key actual) (gethash key expected) key)))
    (dolist (key '("orphans" "unresolved"))
      (openui-conformance-equal (sort (append (gethash key actual) nil) #'string<)
                               (sort (append (gethash key expected) nil) #'string<) key))
    (let ((errors (gethash "errors" actual)))
      (openui-conformance-equal (length errors) (length (gethash "errors" expected))
                                (format "Error count in %S" errors))
      (openui-conformance-claims (gethash "errors" expected) errors)
      (openui-conformance-claims (gethash "errorObjects" expected) errors))
    frame))

(defun openui-conformance-program (path library)
  "Run the level 1 fixture at PATH with LIBRARY."
  (let* ((dir (file-name-directory path))
         (fixture (openui-read-json path))
         (chunks (expand-file-name "chunks.json" dir))
         (patch (expand-file-name "patch.oui" dir)))
    (cond
     ((string= (file-name-nondirectory path) "validation.json")
      (seq-doseq (case (gethash "cases" fixture))
        (openui-conformance-equal
         (if (openui-validate-field (gethash "value" case) (gethash "rules" case)) :false t)
         (gethash "valid" case) (format "Validation of %S" case))))
     ((file-exists-p chunks)
      (let* ((chunks (openui-read-json chunks))
             (parser (openui-parser-create library))
             (batch (openui-parse (string-join chunks) library)))
        (seq-doseq (chunk chunks) (openui-parser-push parser chunk))
        (let ((streamed (openui-parser-finish parser)))
          (unless (openui-program-equal-p streamed batch)
            (error "Streamed program differs from batch"))
          (openui-conformance-summary streamed library fixture)
          (openui-conformance-summary batch library fixture))))
     (t
      (let* ((input (openui-read-file (expand-file-name "input.oui" dir)))
             (source (if (file-exists-p patch)
                         (openui-merge input (openui-read-file patch) library)
                       input))
             (frame (openui-conformance-summary (openui-parse source library) library fixture)))
        (when (string-match-p "-roundtrip-" dir)
          (let* ((source (openui-serialize (openui-frame-root frame) library))
                 (runtime (openui-runtime-create library))
                 (again (openui-runtime-load runtime (openui-parse source library))))
            (openui-conformance-equal (gethash "root" (openui-frame-summary again))
                                     (gethash "root" fixture) "Round trip"))))))))

(defun openui-conformance-interactions (path library)
  "Run the level 2 fixture at PATH with LIBRARY."
  (let* ((fixture (openui-read-json path))
         (source (openui-read-file (expand-file-name "input.oui" (file-name-directory path))))
         (actual (apply #'openui-replay source library (gethash "interactions" fixture)
                        (openui-conformance-options)))
         (expected (gethash "expected" fixture))
         (events (gethash "events" actual)))
    (openui-conformance-equal (length events) (length (gethash "events" expected))
                              (format "Event count in %S" events))
    (cl-loop for event across (gethash "events" expected) for got across events
             do (let ((wire (copy-hash-table got)))
                  ;; The fixtures encode the absent page-level form name as null.
                  (puthash "formName" (gethash "formName" got :null) wire)
                  (unless (openui-conformance-fields-p event wire)
                    (error "Expected event fields %S in %S" event got))))
    (when-let* ((state (gethash "state" expected)))
      (unless (openui-conformance-fields-p state (gethash "state" actual))
        (error "Expected state %S in %S" state (gethash "state" actual))))
    (openui-conformance-equal (gethash "toolCalls" actual)
                              (gethash "toolCalls" expected []) "Tool calls")))

(defun openui-conformance-integrity ()
  "Compare fixture paths and bytes with the sibling upstream checkout.
When the CI environment variable is set, a missing checkout fails the check."
  (let ((upstream (expand-file-name "../../../../openui/spec/fixtures/1.0"
                                     openui-conformance-directory))
        (required (not (member (getenv "CI") '(nil "" "0" "false")))))
    (if (not (file-directory-p upstream))
        (if required
            (progn (princ (format "Official fixture integrity failed: %s is missing\n" upstream)) nil)
          (princ "Official fixture integrity skipped (upstream absent)\n")
          t)
      (let ((local-files (directory-files-recursively openui-conformance-directory "." nil))
            (upstream-files (directory-files-recursively upstream "." nil)))
        (openui-conformance-equal
         (mapcar (lambda (file) (file-relative-name file openui-conformance-directory)) local-files)
         (mapcar (lambda (file) (file-relative-name file upstream)) upstream-files) "Fixture paths")
        (cl-loop for local in local-files for remote in upstream-files
                 unless (string= (openui-read-file local t) (openui-read-file remote t))
                 do (error "Fixture bytes differ in %s" local))
        (princ (format "Official fixture integrity %d/%d\n" (length local-files)
                       (length upstream-files)))
        t))))

(defun openui-conformance-run ()
  "Run all official conformance fixtures and print the pass counts."
  (let ((library (openui-conformance-library)) (ok t))
    (dolist (suite '(("Level 1 programs" "\\(?:expected\\|validation\\)\\.json\\'" 59
                     openui-conformance-program)
                    ("Level 2 interactions" "interactions\\.json\\'" 12
                     openui-conformance-interactions)))
      (pcase-let* ((`(,label ,pattern ,count ,check) suite)
                   (files (directory-files-recursively openui-conformance-directory pattern))
                   (passed 0))
        (dolist (file files)
          (condition-case err
              (progn (funcall check file library) (cl-incf passed))
            (error (princ (format "%s\n  %s\n"
                                  (file-relative-name file openui-conformance-directory)
                                  (error-message-string err))))))
        (princ (format "%s %d/%d\n" label passed (length files)))
        (unless (= passed (length files) count) (setq ok nil))))
    (unless (openui-conformance-integrity) (setq ok nil))
    (unless ok (kill-emacs 1))))

(provide 'openui-conformance)
;;; openui-conformance.el ends here
