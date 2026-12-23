;;; sw-center.el --- Center buffer content -*- lexical-binding: t -*-

;;; Commentary:
;; Global minor mode that centers buffer content using window margins.
;; Automatically removes margins when side-by-side windows exist.

;;; Code:

(require 'cl-lib)

(defvar sw-center-width 100
  "Text width for centering. When nil, uses `fill-column'.")

(defun sw-center--has-hsplit-p (node)
  "Return non-nil if window tree NODE contains a horizontal split."
  (when (listp node)
    (or (not (car node))
        (cl-some #'sw-center--has-hsplit-p (cddr node)))))

(defun sw-center--set-margins (window margin)
  "Give WINDOW margins of MARGIN columns, or those of its buffer if wider.
diff-hl shows its markers in the margin of the buffer."
  (with-current-buffer (window-buffer window)
    (set-window-margins window
                        (max margin (or left-margin-width 0))
                        (max margin (or right-margin-width 0)))))

(defun sw-center--update (&rest _)
  "Update centering margins on all windows."
  (let ((squash (sw-center--has-hsplit-p (car (window-tree)))))
    (walk-windows
     (lambda (w)
       (set-window-margins w 0 0)
       (let* ((target (or sw-center-width fill-column 100))
              (available (window-body-width w))
              (margin (if squash 0 (max 0 (/ (- available target) 2)))))
         (sw-center--set-margins w margin)
         ;; Splitting a window counts its margins as width it cannot give
         ;; up, unless told that they can go
         (set-window-parameter w 'min-margins '(0 . 0))))
     'no-mini)))

(defun sw-center--clear ()
  "Remove centering margins from all windows."
  (walk-windows
   (lambda (w)
     (sw-center--set-margins w 0)
     (set-window-parameter w 'min-margins nil))
   'no-mini))

(define-minor-mode sw-center-mode
  "Center buffer text with left and right window margins.
Margins are removed when the frame has side-by-side windows."
  :global t :lighter nil :group 'convenience
  (if sw-center-mode
      (progn
        (add-hook 'window-configuration-change-hook #'sw-center--update)
        (sw-center--update))
    (remove-hook 'window-configuration-change-hook #'sw-center--update)
    (sw-center--clear)))

(provide 'sw-center)
;;; sw-center.el ends here
