;;; sw-claude-copy.el --- Clean copies of Claude sessions -*- lexical-binding: t -*-

;;; Commentary:
;; What Claude's interface adds to the text of a session, taken off
;; what is copied from it: the gutter line mode starts each row of the
;; session's word with, the native TUI's padding and left margin, and
;; the line breaks both put in prose to wrap it to the terminal.  The
;; filters at the end go around `filter-buffer-substring-function', in
;; the buffers of the sessions and of the launcher's output.
;; Pure functions of the text, with no state of a session.

;;; Code:

(defconst sw-claude--gutter-regexp "|\\(?: \\|$\\)"
  "What line mode starts each row of the session's word with.
A reply of Claude's, a line the session wrote, a call it asks about:
\"| \", or a lone \"|\" on an empty row, GUTTER of the launcher's
report/layout.py.  No line of the launcher's own starts with it.")

(defun sw-claude--gutter-left (pos)
  "Return how much of line mode's gutter is left on the line of POS.
The characters of it from POS on, 0 when POS is past it, nil when the
line has none."
  (save-excursion
    (goto-char pos)
    (forward-line 0)
    (when (looking-at sw-claude--gutter-regexp)
      (max 0 (- (match-end 0) pos)))))

(defun sw-claude--strip-gutter (text gutter)
  "Return TEXT, copied from line mode, without the gutter of its rows.
GUTTER is what `sw-claude--gutter-left' says of where the copy
starts: the first line of TEXT loses what is left of the gutter from
there, the others lose all of theirs."
  (let* ((break (or (string-search "\n" text) (length text)))
         (first (substring text (min (or gutter 0) break) break)))
    (concat first
            (replace-regexp-in-string (concat "^" sw-claude--gutter-regexp) ""
                                      (substring text break)))))

(defun sw-claude--prose-line-p (line)
  "Non-nil when LINE looks like flowing prose safe to reflow.
Indented lines (code blocks, diff gutters, wrapped list items) and
lines starting with TUI chrome glyphs keep their line breaks."
  (not (string-match-p "\\`[ \t●⏺⎿│❯✻>+|-]" line)))

(defun sw-claude--clean-copy (text gutter)
  "Clean what Claude's interface adds of copied TEXT.
GUTTER is what `sw-claude--gutter-left' says of where the copy
starts.  Strip the trailing padding, then line mode's gutter from
its rows, or the native TUI's two-space left margin when the copy
holds no row of line mode, then join the prose lines either of them
wrapped, see `sw-claude--reflow'."
  (let ((text (replace-regexp-in-string "[ \t]+$" "" text)))
    (sw-claude--reflow
     (if (or gutter
             (string-match-p (concat "\n" sw-claude--gutter-regexp) text))
         (sw-claude--strip-gutter text gutter)
       (replace-regexp-in-string "^  " "" text)))))

(defun sw-claude--reflow (text)
  "Join the prose lines of copied TEXT that were hard-wrapped.
Line mode and the native TUI both wrap prose to the width of the
terminal with real newlines, so wraps are detected by length: a
prose line ending near the longest line in the copy continues on
the next prose line."
  (let* ((lines (split-string text "\n"))
         (maxlen (apply #'max 0 (mapcar #'length lines))))
    ;; Width heuristic, a long final paragraph line followed by
    ;; text joins wrongly; good enough for prose copies.
    (if (< maxlen 60)
        text
      (let (out)
        (while lines
          (let* ((line (pop lines))
                 (seg line))
            (while (and lines
                        (>= (length seg) (- maxlen 15))
                        (sw-claude--prose-line-p seg)
                        (not (string-empty-p (car lines)))
                        (sw-claude--prose-line-p (car lines)))
              (setq seg (pop lines))
              (setq line (concat line " " seg)))
            (push line out)))
        (mapconcat #'identity (nreverse out) "\n")))))

(defun sw-claude--filter-copy (clean filter beg end delete)
  "Return the copy of BEG to END by FILTER, passed through CLEAN.
FILTER is the `filter-buffer-substring-function' it is around, called
with BEG, END and DELETE, CLEAN is called with the copy and what
`sw-claude--gutter-left' says of its start, taken before DELETE
changes the buffer."
  (let ((gutter (sw-claude--gutter-left (min beg end)))
        (text (funcall filter beg end delete)))
    (if (stringp text)
        (funcall clean text gutter)
      text)))

(defun sw-claude--filter-session-copy (filter beg end &optional delete)
  "Around FILTER, eat's `filter-buffer-substring-function', clean a copy.
Line mode starts each row of the session's word with a gutter, the
native TUI pads each line to the terminal width and indents
everything by two spaces, and both hard-wrap prose, see
`sw-claude--clean-copy'.  eat's own filter, which joins the rows it
wrapped itself and drops the invisible spaces it lays out wide
characters with, runs first, on BEG to END, DELETE told as it is."
  (sw-claude--filter-copy #'sw-claude--clean-copy filter beg end delete))

(defun sw-claude--filter-output-copy (filter beg end &optional delete)
  "Around FILTER, copy BEG to END of the launcher's output without the gutter.
That of line mode, see `sw-claude--strip-gutter', DELETE told as it
is.  The launcher writes to a pipe there, not to a terminal: a line
is as long as it is, none is wrapped."
  (sw-claude--filter-copy #'sw-claude--strip-gutter filter beg end delete))

(provide 'sw-claude-copy)
;;; sw-claude-copy.el ends here
