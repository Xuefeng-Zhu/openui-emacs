;;; bench-stream.el --- Benchmark a mounted forward-reference stream -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; After make compile, run Emacs with -Q --batch -L . -l scripts/bench-stream.el.
;; Set OPENUI_BENCH_SIZES to a space-delimited list of sizes (default: 100 300).

;;; Code:

(require 'openui)

(defun openui-bench--percentile (times fraction)
  "Return the nearest-rank percentile FRACTION of a list of TIMES."
  (nth (1- (ceiling (* fraction (length times)))) (sort (copy-sequence times) #'<)))

(defun openui-bench--stream (count)
  "Measure COUNT forward references resolving one per mounted update."
  (let* ((parser (openui-parser-create))
         (runtime (openui-runtime-create))
         (buffer (openui-view-mount runtime))
         (names (cl-loop for index below count collect (format "child%d" index)))
         times)
    (unwind-protect
        (progn
          (openui-runtime-load runtime (openui-parser-push
                                        parser (concat "root = Stack([" (string-join names ",") "])\n")))
          (garbage-collect)
          (dolist (name names)
            (let* ((chunk (format "%s = TextContent(\"%s\")\n" name name))
                   (start (float-time)))
              (openui-runtime-load runtime (openui-parser-push parser chunk))
              (push (* 1000 (- (float-time) start)) times)))
          (princ (format "%4d %9.1f %9.2f %9.2f %9.2f\n"
                         count (apply #'+ times) (openui-bench--percentile times 0.5)
                         (openui-bench--percentile times 0.95)
                         (openui-bench--percentile (seq-take times (max 1 (/ count 4))) 0.95)))
          (when (fboundp 'openui-parser-prepared-bytes)
            (princ (format "     Decoded %d bytes, prepared %d bytes\n"
                           (openui-parser-decoded-bytes parser) (openui-parser-prepared-bytes parser)))))
      (kill-buffer buffer)
      (openui-runtime-close runtime))))

(when noninteractive
  (princ "   N  Total ms Median ms    P95 ms Late p95\n")
  (dolist (size (split-string (or (getenv "OPENUI_BENCH_SIZES") "100 300")))
    (openui-bench--stream (string-to-number size))))

(provide 'openui-bench-stream)
;;; bench-stream.el ends here
