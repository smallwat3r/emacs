;;; sw-claude-eat.el --- The eat terminals of Claude sessions -*- lexical-binding: t -*-

;;; Commentary:
;; How the eat buffer of a Claude session behaves: the keys sent to
;; its terminal, its bell, its size and its scrolling, and noticing
;; that a session in tmux is over.  Every use the Claude modules make
;; of eat's internals, its functions and variables with a double dash,
;; is in this file, so that an update of eat has one place to check.

;;; Code:

(require 'seq)
(require 'sw-lib)
(require 'sw-eat)
(require 'sw-claude-core)
(require 'sw-claude-copy)
(require 'sw-claude-tmux)

(defvar eat-terminal)
(defvar eat-enable-mouse)
(defvar eat-enable-alternative-display)
(defvar eat-enable-directory-tracking)
(defvar eat-enable-shell-command-history)
(defvar eat--semi-char-mode)
(defvar eat--synchronize-scroll-function)
(declare-function eat--adjust-process-window-size "eat" (process windows))
(declare-function eat-term-display-cursor "eat" (terminal))
(declare-function eat-term-set-parameter "eat" (terminal parameter value))
(declare-function eat-term-end "eat" (terminal))

;;; The terminal of a session

(defun sw-claude--bell (_terminal)
  "Say that a Claude session waits for its user.
For the `ring-bell-function' of its terminal, Claude Code rings it."
  (sw-notify "Claude ready" "Waiting for your response"))

(defun sw-claude--synchronize-scroll (windows)
  "Keep the cursor of a Claude session in view in WINDOWS.
For `eat--synchronize-scroll-function'.  The prompt stays at the bottom
of the window, and a cursor out of view is centred, instead of eat's
jump to the start of the terminal.  WINDOWS may hold `buffer', for the
point of the current buffer.  Nothing moves while the terminal is not
in semi-char mode, read as it is in evil's normal state."
  (dolist (window windows)
    (if (eq window 'buffer)
        (goto-char (eat-term-display-cursor eat-terminal))
      (when eat--semi-char-mode
        (let ((cursor (eat-term-display-cursor eat-terminal)))
          (set-window-point window cursor)
          (cond ((>= cursor (- (point-max) 2))
                 (with-selected-window window
                   (goto-char cursor)
                   (recenter -1)))
                ((not (pos-visible-in-window-p cursor window))
                 (with-selected-window window
                   (goto-char cursor)
                   (recenter)))))))))

(defun sw-claude--adjust-window-size (process windows)
  "Resize the terminal of PROCESS, a Claude session, when its width changes.
For the `adjust-window-size-function' of PROCESS, in place of eat's,
which WINDOWS, those that show its buffer, are passed on to.  A change
of height alone, a minibuffer that grows over the window or a window
split off below it, is left out: the TUI, or tmux, would redraw for
it, and leave copies of the screen in the scrollback.  The terminal
keeps its height then, its window shows its last rows, or more of
what scrolled off."
  (when-let* ((size (funcall window-adjust-process-window-size-function
                             process windows))
              ((not (eql (car size) (process-get process 'sw-claude-width)))))
    (process-put process 'sw-claude-width (car size))
    (eat--adjust-process-window-size process windows)))

(defun sw-claude-send-escape ()
  "Send Escape to the Claude session of this buffer."
  (interactive)
  (sw-eat--send "\e"))

(defun sw-claude-send-newline ()
  "Go on to a new line of the prompt of the Claude session of this buffer."
  (interactive)
  (sw-eat--send "\e\C-m"))

(defun sw-claude-send-return ()
  "Send the prompt of the Claude session of this buffer."
  (interactive)
  (sw-eat--send "\r"))

(defvar sw-claude-session-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-g") #'sw-claude-send-escape)
    (define-key map (kbd "<S-return>") #'sw-claude-send-newline)
    (define-key map (kbd "<return>") #'sw-claude-send-return)
    map)
  "Keys of a Claude session buffer, over those of eat.")

(defun sw-claude--setup-terminal ()
  "Set up the terminal of the current buffer, a Claude session just started.
Its copies come without line mode's gutter or the TUI's padding, see
`sw-claude--filter-session-copy', the mouse wheel scrolls the window,
which eat would otherwise forward to the TUI once Claude tracks the
mouse, and what scrolls off is kept when the session runs in tmux,
which draws on the alternate screen where eat keeps no scrollback.
Its terminal is resized for a change of width alone, and its bell
notifies."
  (add-function :around (local 'filter-buffer-substring-function)
                #'sw-claude--filter-session-copy)
  (setq-local eat-enable-mouse nil
              ;; Paths in the sandbox are no directory of the host's
              eat-enable-directory-tracking nil
              eat-enable-shell-command-history nil
              eat--synchronize-scroll-function #'sw-claude--synchronize-scroll)
  ;; Obsolete since eat 0.9, without a replacement, and still read
  ;; each time a program asks for the alternate screen
  (with-suppressed-warnings ((obsolete eat-enable-alternative-display))
    (setq-local eat-enable-alternative-display nil))
  (when-let* ((process (get-buffer-process (current-buffer))))
    (process-put process 'adjust-window-size-function
                 #'sw-claude--adjust-window-size))
  (when (bound-and-true-p eat-terminal)
    (eat-term-set-parameter eat-terminal 'ring-bell-function
                            #'sw-claude--bell))
  (face-remap-add-relative 'nobreak-space :underline nil)
  (unless (eq (current-local-map) sw-claude-session-map)
    (set-keymap-parent sw-claude-session-map (current-local-map))
    (use-local-map sw-claude-session-map)))

;;; A session over in tmux

(defun sw-claude--watch-output (buffer)
  "Notice when the session of BUFFER is over in its tmux window.
For `eat--process-output-queue', after it wrote to BUFFER."
  (when (and (buffer-live-p buffer)
             (buffer-local-value 'sw-claude--tmux-expected buffer)
             (not (buffer-local-value 'sw-claude--window-held buffer)))
    (with-current-buffer buffer
      (when (sw-claude--held-p)
        (sw-claude--window-held buffer)))))

(with-eval-after-load 'eat
  (advice-add 'eat--process-output-queue :after #'sw-claude--watch-output))

;;; Scrolling a session

;; Same trick as claude-airlock: keep Claude's TUI off the
;; alternate screen so eat scrollback works when running `claude'
;; from a plain eat shell.  Inherited by every Emacs subprocess,
;; harmless outside Claude.
(setenv "CLAUDE_CODE_DISABLE_ALTERNATE_SCREEN" "1")

(defun sw-claude--scrolled-back-p (win)
  "Non-nil if WIN is scrolled away from the end of its terminal."
  (and (window-live-p win)
       (bound-and-true-p eat-terminal)
       (not (pos-visible-in-window-p
             (eat-term-end eat-terminal) win t))))

(defun sw-claude--keep-scroll (orig-fn buffer)
  "Around advice for `eat--process-output-queue' on BUFFER.
ORIG-FN is the original function.  Claude repaints its TUI
constantly, and eat writes output at point then recenters the
window on the terminal cursor, so a scrolled-back window is
dragged to the bottom within milliseconds.  While the window is
scrolled back, put point and the window start back where the user
left them.  Typing resumes following, eat forces a scroll sync
when it sends input."
  (if (not (and (buffer-live-p buffer)
                (sw-claude--buffer-p buffer)))
      (funcall orig-fn buffer)
    (with-current-buffer buffer
      (let* ((win (get-buffer-window buffer))
             (frozen (sw-claude--scrolled-back-p win))
             (pt (and frozen (point-marker)))
             (start (and frozen (copy-marker (window-start win)))))
        (unwind-protect
            (funcall orig-fn buffer)
          (when frozen
            (when (window-live-p win)
              (set-window-start win start t)
              (set-window-point win pt))
            (goto-char pt)
            (set-marker pt nil)
            (set-marker start nil)))))))

(with-eval-after-load 'eat
  (advice-add 'eat--process-output-queue
              :around #'sw-claude--keep-scroll))

(defun sw-claude--follow-at-bottom (windows)
  "Add to WINDOWS, those eat follows, the Claude windows at the bottom.
Filter return advice for `eat--synchronize-scroll-windows'.  eat only
follows a window while its point is on the terminal cursor, and a
wheel scroll, a click or isearch moves it off, so the window stays
put, even once back at the bottom, until a key is typed.  A window
of a Claude buffer that shows the cursor follows again, one scrolled
up past the prompt stays where it is, as does one with an active
region, so that text can be selected."
  (if (not (and (derived-mode-p 'eat-mode)
                (bound-and-true-p eat-terminal)
                (sw-claude--buffer-p (current-buffer))
                (not (region-active-p))))
      windows
    (let ((cursor (eat-term-display-cursor eat-terminal)))
      (append windows
              (seq-filter (lambda (window)
                            (and (not (memq window windows))
                                 (pos-visible-in-window-p cursor window)))
                          (get-buffer-window-list))))))

(with-eval-after-load 'eat
  (advice-add 'eat--synchronize-scroll-windows
              :filter-return #'sw-claude--follow-at-bottom))

(provide 'sw-claude-eat)
;;; sw-claude-eat.el ends here
