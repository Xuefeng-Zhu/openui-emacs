;;; openui-prompt-test.el --- Prompt generation tests -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Check the default component listing against lang-core and exercise extensions.

;;; Code:

(require 'ert)
(require 'openui-prompt)
(require 'openui-render)

(ert-deftest openui-prompt-default-signatures-match-lang-core ()
  ;; Hash of the 84 component lines from lang-core generateSystemPrompt
  ;; at 1d57534, with spec/library.json and bindings: true.
  (let* ((prompt (openui-prompt-generate))
         (listing (substring prompt (string-search "## Component Signatures" prompt)
                             (string-search "## Built-in Functions" prompt)))
         (lines (seq-filter (lambda (line) (string-match-p (rx string-start upper (+ alnum) "(") line))
                            (split-string listing "\n"))))
    (should (= 84 (length lines)))
    (should (string-match-p "Series(category: string, values: (number | null)\\[\\])" listing))
    ;; The LibrarySpec schema was extended to accept null in Series values.
    (should (equal (secure-hash 'sha256
                               (string-join
                                (mapcar (lambda (line)
                                          (if (string-prefix-p "Series(" line)
                                              (string-replace "(number | null)[]" "number[]" line)
                                            line))
                                        lines) "\n"))
                   "59099b68cc6d13893f3bb40205f388f63b355974f95157c0534c46d4005a0875"))))

(ert-deftest openui-prompt-active-library-and-tools ()
  (let* ((library (openui-library-load (expand-file-name "spec/library.json" openui--package-directory)))
         (tool (openui-object "name" "read_note" "description" "Read a saved note"
                              "outputSchema" (openui-object
                                              "type" "object" "properties" (openui-object
                                                                           "text" (openui-object "type" "string"))))))
    (openui-define-component "StatusBox"
                            (openui-object "description" "Show a status"
                                           "properties" (openui-object
                                                         "label" (openui-object "type" "string")
                                                         "count" (openui-object "type" "integer"))
                                           "required" ["label"])
                            #'ignore library)
    (let ((prompt (openui-prompt-generate library))
          (tool-prompt (openui-prompt-generate library :tools (list tool) :edit-mode t)))
      (should (string-search "StatusBox(label: string, count?: number) — Show a status" prompt))
      (should (string-search "## Examples" prompt))
      (should-not (string-search "Query(" prompt))
      (should-not (string-search "@Run(" prompt))
      (should (string-search "## Query" tool-prompt))
      (should (string-search "read_note() → {text?: string}\n  Read a saved note" tool-prompt))
      (should (string-search "{\"text\":\"\"}" tool-prompt))
      (should (string-search "## Edit Mode" tool-prompt)))))

(provide 'openui-prompt-test)
;;; openui-prompt-test.el ends here
