;;; herdrel-org.el --- Streaming Markdown to Org conversion -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Convert agent Markdown text to Org one complete line at a time, so a
;; streaming chat buffer never rewrites text that is already present.
;; Adapted from emagent's `emagent-org.el' (GPL-3.0-or-later).
;;
;; Converted:
;;   ```lang ... ```      -> #+begin_src lang ... #+end_src
;;   ~~~ ... ~~~          -> the same
;;   # Heading            -> an Org heading below the message level
;;   Org structure lines  -> escaped with a comma
;;   inline markup        -> *bold*, ~code~, [[url][text]]
;; Inside a source block, lines starting with "*" or "#+" are escaped
;; the Org way with a leading comma.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(cl-defstruct (herdrel-org-converter
               (:constructor herdrel-org-converter-make)
               (:copier nil))
  "State of a streaming Markdown to Org conversion."
  (level 2 :documentation "Org level of a Markdown level-1 heading.")
  (fence nil :documentation "The open fence string, or nil.")
  (fence-indent 0 :documentation "Indent of the open fence."))

(defconst herdrel-org--fence-regexp
  "\\`\\([ \t]*\\)\\(`\\{3,\\}\\|~\\{3,\\}\\)[ \t]*\\([^`[:space:]]*\\)[^`]*\\'"
  "Regexp for a Markdown fence line: indent, fence, language.")

(defconst herdrel-org--link-regexp
  (concat "\\[\\([^]\n]+\\)\\]("
          "\\(\\(?:\\(/[^/:) \t\n][^:) \t\n]*\\):\\([1-9][0-9]*\\)"
          "\\|[^) \n]+\\)\\))")
  "Regexp for a Markdown link: label, target, and optional local path and line.")

(defun herdrel-org-escape-block-line (line)
  "Return LINE escaped for the inside of an Org block."
  (if (and (not (string-empty-p line))
           (memq (aref line 0) '(?* ?# ?, ?\s ?\t))
           (string-match-p "\\`[ \t]*\\(\\*\\|#\\+\\|,\\*\\|,#\\+\\)" line))
      (concat "," line)
    line))

(defun herdrel-org--code (code)
  "Return the Org markup of the Markdown code span CODE."
  (if (string-search "~" code)
      (concat "=" code "=")
    (concat "~" code "~")))

(defun herdrel-org--inline-pieces (line open)
  "Return the converted pieces of LINE, newest first, or nil.
OPEN is the first backquote in LINE.  Nonempty code spans are
converted with `herdrel-org--code', the text between them with
`herdrel-org--inline-text'.  Return nil when LINE has no code span."
  (let ((pieces nil) (start 0) close)
    (while (and open (setq close (string-search "`" line (1+ open))))
      (if (= close (1+ open))
          (setq open close)
        (when (< start open)
          (push (herdrel-org--inline-text (substring line start open)) pieces))
        (push (herdrel-org--code (substring line (1+ open) close)) pieces)
        (setq start (1+ close)
              open (string-search "`" line start))))
    (when (and pieces (< start (length line)))
      (push (herdrel-org--inline-text (substring line start)) pieces))
    pieces))

(defun herdrel-org--inline (line)
  "Convert the Markdown inline markup of LINE to Org.
Code spans are converted first and protected, so their contents
are not touched by the other rules."
  (let* ((open (string-search "`" line))
         (pieces (and open (herdrel-org--inline-pieces line open))))
    (if pieces
        (apply #'concat (nreverse pieces))
      (herdrel-org--inline-text line))))

(defun herdrel-org--link (match)
  "Convert the matched Markdown link MATCH to Org."
  (let ((path (match-string 3 match))
        (label (match-string 1 match)))
    (if path
        (concat "[[file:" path "::" (match-string 4 match) "][" label "]]")
      (concat "[[" (match-string 2 match) "][" label "]]"))))

(defun herdrel-org--replace-inline (regexp replacement text)
  "Replace matches of REGEXP in TEXT with the template REPLACEMENT.
REGEXP must match nonempty text."
  (save-match-data
    (cond
     ((not (string-match regexp text)) text)
     ((string-match-p regexp text (match-end 0))
      (replace-regexp-in-string regexp replacement text t))
     (t (replace-match replacement t nil text)))))

(defun herdrel-org--inline-text (text)
  "Convert bold and links in TEXT, which has no code spans."
  (when (string-search "**" text)
    (setq text (herdrel-org--replace-inline
                "\\*\\*\\([^*\n]+?\\)\\*\\*" "*\\1*" text)))
  (if (not (string-search "](" text))
      text
    (if (string-search "](/" text)
        (replace-regexp-in-string herdrel-org--link-regexp
                                  #'herdrel-org--link text t t)
      (herdrel-org--replace-inline herdrel-org--link-regexp
                                   "[[\\2][\\1]]" text))))

(defun herdrel-org-convert-line (converter line)
  "Convert one complete Markdown LINE (without newline) with CONVERTER.
Return the Org text for LINE, without a newline."
  (let ((fence (herdrel-org-converter-fence converter)))
    (cond
     ;; Inside a fence: a matching close ends it.
     (fence
      (if (and (string-match herdrel-org--fence-regexp line)
               (string-prefix-p fence (match-string 2 line))
               (string-empty-p (match-string 3 line)))
          (herdrel-org-converter-close converter)
        (herdrel-org-escape-block-line line)))
     ;; Fast path: plain prose cannot be a fence, heading, or Org structure.
     ((or (string-empty-p line)
          (not (memq (aref line 0) '(?` ?~ ?# ?* ?: ?\s ?\t))))
      (if (string-empty-p line) line (herdrel-org--inline line)))
     ;; A fence opens a source block.
     ((string-match herdrel-org--fence-regexp line)
      (let ((indent (length (match-string 1 line)))
            (lang (match-string 3 line)))
        (setf (herdrel-org-converter-fence converter) (match-string 2 line)
              (herdrel-org-converter-fence-indent converter) indent)
        (concat (make-string indent ?\s) "#+begin_src"
                (if (string-empty-p lang) "" (concat " " lang)))))
     ;; A Markdown heading becomes an Org heading below the message.
     ((string-match "\\`\\(#\\{1,6\\}\\)[ \t]+\\(.*?\\)[ \t#]*\\'" line)
      (concat (make-string (+ (herdrel-org-converter-level converter)
                              (1- (length (match-string 1 line))))
                           ?*)
              " " (herdrel-org--inline (match-string 2 line))))
     ;; Lines that Org would read as structure are escaped.
     ((string-match-p "\\`\\(\\*+ \\|[ \t]*#\\+\\|[ \t]*:[A-Za-z_]+:[ \t]*\\'\\)" line)
      (concat "," (herdrel-org--inline line)))
     (t (herdrel-org--inline line)))))

(defun herdrel-org-convert-string (converter text)
  "Convert the complete lines of the Markdown TEXT with CONVERTER.
TEXT must end at a line boundary, or its last line is converted as
if it were complete.  Return the Org text."
  (mapconcat (lambda (line) (herdrel-org-convert-line converter line))
             (split-string text "\n") "\n"))

(defun herdrel-org-converter-close (converter)
  "Return the text that closes an open block of CONVERTER, or nil.
Call it when a message ends inside a fence."
  (when (herdrel-org-converter-fence converter)
    (setf (herdrel-org-converter-fence converter) nil)
    (concat (make-string (herdrel-org-converter-fence-indent converter) ?\s)
            "#+end_src")))

(defun herdrel-org-convert (text &optional level)
  "Convert the whole Markdown TEXT to Org, with headings at LEVEL.
A convenience for one-shot conversion, for example of a transcript."
  (let* ((converter (herdrel-org-converter-make :level (or level 2)))
         (body (herdrel-org-convert-string converter (string-trim-right text "\n+")))
         (close (herdrel-org-converter-close converter)))
    (if close (concat body "\n" close) body)))

(provide 'herdrel-org)
;;; herdrel-org.el ends here
