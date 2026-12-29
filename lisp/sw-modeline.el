;;; sw-modeline.el --- Echo area info -*- lexical-binding: t -*-

;;; Commentary:
;; Display buffer info in echo area, minimal modeline as window border.

;;; Code:

;; Echo area info display
(defun sw--echo-area-line (message info width)
  "Return MESSAGE then INFO, INFO at the right of a line of WIDTH columns.
Characters can be wider than a column, or narrower."
  (concat message
          (make-string (max 1 (- width (string-width message)
                                 (string-width info) 1))
                       ?\s)
          info))

(defvar sw--echo-area-last-info nil
  "Cached (INFO . CUR-MSG) from the last echo area update.")

(defvar sw--echo-area-last-message nil
  "The last message string written by `sw--update-echo-area'.")

(defun sw--update-echo-area ()
  "Update echo area with buffer info.
Skips redisplay when neither the info string nor the current
message have changed since the last call.  A single-line foreign
message is shown alongside the info; a multi-line foreign message
(eldoc, errors, async process output) is left untouched so the
single-line layout below does not mangle or clobber it."
  (unless (active-minibuffer-window)
    (let* ((info (format "%s%s  %s %s,%d"
                         (if (buffer-modified-p) "** " "")
                         (buffer-name)
                         (format-mode-line "%p")
                         (format-mode-line "%l")
                         (current-column)))
           (raw (current-message))
           ;; A foreign message is one we did not write ourselves.
           (foreign (and raw
                         (not (equal raw sw--echo-area-last-message))
                         raw)))
      (unless (and foreign (string-search "\n" foreign))
        (let ((cur (or foreign "")))
          (unless (and sw--echo-area-last-info
                       (equal info (car sw--echo-area-last-info))
                       (equal cur (cdr sw--echo-area-last-info)))
            (setq sw--echo-area-last-info (cons info cur))
            (let ((msg (sw--echo-area-line cur info (frame-width)))
                  (message-log-max nil))
              (setq sw--echo-area-last-message msg)
              (message "%s" msg))))))))

;; A repeating idle timer fires once each time Emacs goes idle, which
;; debounces the update for free, no per-command hook or timer churn
(run-with-idle-timer 0.1 t #'sw--update-echo-area)

;; Modeline is only used to distinguish active window via color.
(defun sw--mode-line-separator ()
  "Return the text of the mode line of the selected window.
A graphical frame shows a thin row of its background.  The rows of a
terminal are all as high as the text, a line is drawn in it instead."
  (if (display-graphic-p)
      " "
    (make-string (window-total-width) ?─)))

(defconst sw--mode-line-format '(:eval (sw--mode-line-separator))
  "The `mode-line-format' of every window, evaluated for the frame it is in.")

;; Hide it when there's only one window since there's nothing to distinguish.
(defun sw--update-mode-line-visibility ()
  "Show mode-line only when frame has multiple windows."
  (let ((fmt (if (> (count-windows) 1) sw--mode-line-format nil)))
    (dolist (win (window-list))
      (with-current-buffer (window-buffer win)
        (unless (eq mode-line-format fmt)
          (setq mode-line-format fmt))))))

(add-hook 'window-configuration-change-hook #'sw--update-mode-line-visibility)

;; Hardcode the mode-line faces, the same across all themes but for the line of
;; the inactive windows, which follows the background: these specs come after
;; those of a theme.  In a terminal the colour is that of the line drawn,
;; `vertical-border' inherits it from `mode-line-inactive'.
(face-spec-set 'mode-line
               '((((type tty))
                  :foreground "#e63946" :background unspecified
                  :inverse-video nil :box nil)
                 (t :background "#e63946" :box nil :height 0.1)))
;; No height of its own, this inherits from `mode-line' and relative
;; heights multiply. At 0.01 the font size rounds to 0, which macOS
;; takes as its default of 12, making the line thick.
(face-spec-set 'mode-line-inactive
               '((((type tty) (background dark))
                  :foreground "#6b5a49" :background unspecified
                  :inverse-video nil :box nil)
                 (((type tty))
                  :foreground "#333333" :background unspecified
                  :inverse-video nil :box nil)
                 (((background dark))
                  :background "#6b5a49" :box nil :height unspecified)
                 (t :background "#333333" :box nil :height unspecified)))

(provide 'sw-modeline)
;;; sw-modeline.el ends here
