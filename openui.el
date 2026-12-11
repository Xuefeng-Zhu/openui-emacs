;;; openui.el --- Native OpenUI language client -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Xuefeng Zhu
;; Author: Xuefeng Zhu <frankzhu94@gmail.com>
;; URL: https://github.com/Xuefeng-Zhu/openui-emacs
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: languages, hypermedia

;;; Commentary:
;; Parse and evaluate model-generated OpenUI Lang in Emacs.  The core is
;; independent of the display and supports incremental input, reactive state,
;; form actions, tool providers, and source patches.

;;; Code:

(require 'openui-library)
(require 'openui-parser)
(require 'openui-edit)
(require 'openui-runtime)
(require 'openui-serialize)
(require 'openui-render)

;;;###autoload
(autoload 'openui-chat "openui-chat" "Open a native OpenUI conversation." t)

;;;###autoload
(autoload 'openui-chat-offline "examples/chat-offline"
  "Replay a recorded completion in an OpenUI chat." t)

;;;###autoload
(autoload 'openui-demo "examples/demo"
  "Replay a bundled OpenUI response into an interactive view." t)

(provide 'openui)
;;; openui.el ends here
