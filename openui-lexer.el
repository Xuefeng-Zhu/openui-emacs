;;; openui-lexer.el --- OpenUI source preparation and tokens -*- lexical-binding: t; -*-

;;; Commentary:
;; Normalize model output and scan tokens without evaluating Emacs Lisp.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(cl-defstruct openui--token
  "An OpenUI token with its character offsets."
  kind value start end)

(defconst openui--statement-header
  "\\`[ \t\r]*\\$?[A-Za-z_][A-Za-z_0-9]*[ \t\r]*=\\(?:[^=]\\|\\'\\)"
  "Pattern recognizing statement starts when extracting code fences.")

(defun openui--lines (text)
  "Split TEXT into lines retaining their newlines."
  (let ((start 0) lines)
    (while (string-match "\n" text start)
      (let ((end (match-end 0)))
        (push (substring text start end) lines)
        (setq start end)))
    (unless (= start (length text)) (push (substring text start) lines))
    (nreverse lines)))

(defun openui--marker-content (source final)
  "Extract program content from SOURCE, honoring partial markers until FINAL."
  (let ((prefix "]]>openui:") (content "]]>openui:content") (include t) boundary parts)
    (dolist (line (openui--lines source))
      (let* ((text (string-trim-right line "[\r\n]+"))
             (partial (and (not final) (not (string-suffix-p "\n" line))))
             (inline (or (string-match (concat (regexp-quote content) "\\(?:[?]\\|\\'\\)") text)
                         (and partial (string-match "\\]\\]>[^[:space:]]*\\'" text)
                              (string-prefix-p (match-string 0 text) content)
                              (match-beginning 0))))
             (marker (if (and inline (string-prefix-p content (substring text inline))) "content"
                       (when (string-match "\\`\\]\\]>openui:\\([a-z]+\\)\\(?:[?]\\|\\'\\)" text)
                         (match-string 1 text)))))
        (cond
         ((and marker (not partial))
          (cond ((equal marker "content") (setq parts nil include t boundary nil))
                ((equal marker "end") (setq boundary t))
                (t (setq include nil boundary t))))
         (include
          (let ((part (cond ((not partial) line)
                            ((or (string-prefix-p prefix text) (string-prefix-p text prefix)) "")
                            (inline (substring line 0 inline))
                            (t line))))
            (unless (string-empty-p part)
              (setq boundary nil)
              (push part parts)))))))
    (when (and boundary parts)
      (setcar parts (replace-regexp-in-string "\r?\n\\'" "" (car parts))))
    (apply #'concat (nreverse parts))))

(defun openui--fence-quote (line quote allow &optional keep-single)
  "Read string state after LINE given QUOTE, allowing entry when ALLOW.
Report an open single quote too when KEEP-SINGLE is non-nil."
  (when (or quote allow)
    (let ((at 0))
      (while (< at (length line))
        (let ((char (aref line at)))
          (cond
           (quote (cond ((eq char ?\\) (cl-incf at))
                        ((eq char quote) (setq quote nil))))
           ((memq char '(?\" ?')) (setq quote char))
           ((or (eq char ?#)
                (and (eq char ?/) (< (1+ at) (length line)) (eq (aref line (1+ at)) ?/)))
            (setq at (length line)))))
        (cl-incf at))
      (and (or keep-single (eq quote ?\")) quote))))

(defun openui--strip-comments (source)
  "Remove comments outside strings in SOURCE."
  (let ((at 0) (start 0) quote parts)
    (while (and (< at (length source))
                (string-match (if quote (if (= quote ?\") "[\\\\\"]" "[\\\\']")
                                "[\"'/#]") source at))
      (let* ((pos (match-beginning 0)) (char (aref source pos)))
        (setq at (1+ pos))
        (cond
         (quote (if (= char ?\\) (cl-incf at) (setq quote nil)))
         ((memq char '(?\" ?')) (setq quote char))
         ((or (= char ?#) (and (< at (length source)) (= (aref source at) ?/)))
          (push (substring source start pos) parts)
          (setq at (or (string-match "\n" source at) (length source)) start at)))))
    (apply #'concat (nreverse (cons (substring source start) parts)))))

(defun openui--prepare-source (source final)
  "Prepare SOURCE for scanning, using FINAL to disambiguate marker lines."
  (let ((case-fold-search nil) blocks outside inside current skip quote)
    (dolist (line (openui--lines (openui--marker-content source final)))
      (let ((trimmed (string-trim-left line "[ \t]+")))
        (cond
         ((and (not quote) (string-prefix-p "```" trimmed)
               (not (string-search "```" trimmed 3)))
          (if inside
              (progn (unless skip (push (nreverse current) blocks))
                     (setq inside nil current nil skip nil))
            (let ((rest (string-trim-left (substring trimmed 3) "[ \t]+")))
              (setq inside t)
              (when (and (not (string-match-p openui--statement-header rest))
                         (string-match "\\`\\([A-Za-z_0-9+-]+\\)\\(?:[ \t\r\n]\\|\\'\\)" rest))
                (setq skip (equal (match-string 1 rest) "openui-js")
                      rest (string-trim-left (substring rest (match-end 1)) "[ \t]+")))
              (when (and (not skip) (not (string-blank-p rest)))
                (push rest current)
                (setq quote (openui--fence-quote rest nil t))))))
         ((not inside)
          (push line outside)
          (setq quote (openui--fence-quote line quote (string-match-p openui--statement-header line))))
         ((not skip)
          (push line current)
          (setq quote (openui--fence-quote line quote t))))))
    (when (and inside (not skip)) (push (nreverse current) blocks))
    (setq blocks (nreverse blocks) outside (nreverse outside))
    (let* ((has-fenced
            (cl-some (lambda (block)
                       (let ((first (cl-find-if-not
                                     (lambda (line)
                                       (string-match-p "\\`[ \t\r\n]*\\(?:#\\|//\\|\\'\\)" line))
                                     block)))
                         (and first (string-match-p openui--statement-header first))))
                     blocks))
           (has-raw (cl-some (lambda (line) (string-match-p openui--statement-header line)) outside))
           (fenced (and (or has-fenced (and blocks (not has-raw)))
                        (mapconcat (lambda (block) (apply #'concat block)) blocks "\n"))))
      ;; Trailing whitespace is trimmed only at the end of the stream, since
      ;; until then a final newline marks the last statement as complete.
      (funcall (if final (lambda (text) (string-trim-right text "[ \t\r\n]+")) #'identity)
               (string-trim-left (openui--strip-comments
                                  (if (and fenced (not (string-empty-p fenced))) fenced
                                    (apply #'concat outside)))
                                 "[ \t\r\n]+")))))

(defun openui--lex-json-string (source index)
  "Read a possibly truncated double-quoted string in SOURCE at INDEX."
  (let ((at (1+ index)) (size (length source)) (start index) parts closed dangling)
    (while (and (not closed) (string-match "[\\\\\"\0-\37]" source at))
      (let ((position (match-beginning 0)))
        (setq at (1+ position))
        (pcase (aref source position)
          (?\" (setq closed t))
          (?\\ (if (= at size) (setq dangling t) (cl-incf at)))
          (char
           ;; OpenUI allows literal control characters, including newlines.
           (push (substring source start position) parts)
           (push (substring (json-serialize (char-to-string char)) 1 -1) parts)
           (setq start at)))))
    (unless closed (setq at size))
    (let* ((json (if parts (apply #'concat (nreverse (cons (substring source start at) parts)))
                   (substring source index at)))
           (value (condition-case nil
                      (json-parse-string (if closed json (concat json (and dangling "\\") "\"")))
                    (json-error (substring source (1+ index) (if closed (1- at) at))))))
      (list value at (not closed)))))

(defun openui--lex-string (source index)
  "Read a possibly truncated single-quoted string in SOURCE at INDEX."
  (let ((at (1+ index)) (start (1+ index))
        (size (length source)) parts closed)
    (while (and (< at size) (not closed))
      (let ((char (aref source at)))
        (cond
         ((= char ?') (setq closed t))
         ((= char ?\\)
          (push (substring source start at) parts)
          (cl-incf at)
          (if (= at size)
              (push "\\" parts)
            (push (pcase (aref source at)
                    (?n "\n")
                    (?t "\t")
                    (escaped (char-to-string escaped)))
                  parts))
          (setq start (min size (1+ at))))))
      (unless closed (cl-incf at)))
    (push (substring source start (min size at)) parts)
    (list (apply #'concat (nreverse parts)) (min size (+ at (if closed 1 0))) (not closed))))

(defun openui--digit-p (char)
  "Return non-nil if CHAR is an ASCII digit."
  (and char (<= ?0 char ?9)))

(defun openui--name-start-p (char)
  "Return non-nil if CHAR can start an identifier."
  (and char (or (<= ?A char ?Z) (<= ?a char ?z) (= char ?_))))

(defun openui--value-token-p (kind)
  "Return non-nil if token KIND can end an operand before a minus."
  (member kind '(name state function literal number ")" "]")))

(defun openui--lex (source)
  "Return the token vector and open string flag for SOURCE."
  (let ((at 0) (size (length source)) tokens open-string previous)
    (while (< at size)
      (let* ((start at) (char (aref source at)) (next (and (< (1+ at) size) (aref source (1+ at))))
             kind value)
        (cl-incf at)
        (cond
         ((or (= char ?\n) (and (= char ?\r) (eq next ?\n)))
          (when (= char ?\r) (cl-incf at))
          (setq kind 'newline))
         ((memq char '(?\" ?'))
          (let ((result (if (= char ?\") (openui--lex-json-string source start)
                          (openui--lex-string source start))))
            (setq kind 'literal value (nth 0 result) at (nth 1 result)
                  open-string (nth 2 result))))
         ((or (openui--digit-p char)
              (and (= char ?-) (openui--digit-p next) (not (openui--value-token-p previous))))
          (string-match "-?[0-9]+\\(?:\\.[0-9]+\\)?\\(?:[eE][+-]?[0-9]*\\)?" source start)
          (setq at (match-end 0) kind 'number)
          (let ((text (match-string 0 source)))
            (setq value (if (string-match-p "[eE][+-]?\\'" text) :null (string-to-number text)))))
         ((or (openui--name-start-p char)
              (and (memq char '(?$ ?@)) (openui--name-start-p next)))
          (when (memq char '(?$ ?@)) (cl-incf at))
          (while (and (< at size) (or (openui--digit-p (aref source at))
                                     (openui--name-start-p (aref source at))))
            (cl-incf at))
          (setq value (substring source start at)
                kind (cond ((= char ?$) 'state) ((= char ?@) 'function) (t 'name)))
          (when (= char ?@) (setq value (substring value 1)))
          (when-let* ((literal (and (eq kind 'name)
                                    (assoc value '(("true" . t) ("false" . :false) ("null" . :null))))))
            (setq kind 'literal value (cdr literal))))
         ((memq char '(?= ?! ?> ?< ?& ?|))
          (setq kind
                (cond ((memq char '(?& ?|))
                       (when (eq next char) (cl-incf at))
                       (make-string 2 char))
                      ((eq next ?=) (cl-incf at) (substring source start at))
                      (t (char-to-string char)))))
         ((memq char '(?+ ?- ?* ?/ ?% ?? ?: ?. ?, ?\( ?\) ?\[ ?\] ?{ ?}))
          (setq kind (char-to-string char))))
        (when kind
          (push (make-openui--token :kind kind :value value :start start :end at) tokens)
          (setq previous kind))))
    (cons (vconcat (nreverse tokens)) open-string)))

(provide 'openui-lexer)
;;; openui-lexer.el ends here
