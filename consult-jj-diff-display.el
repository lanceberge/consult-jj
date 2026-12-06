;;; consult-jj-diff-display.el --- Shared patch buffers -*- lexical-binding: t; -*-

;;; Code:

(require 'consult)
(require 'diff-mode)

(defun consult-jj--diff-preview-state (render buffer-name &optional mode)
  "Return a transient diff preview state using RENDER and BUFFER-NAME.
RENDER receives the typed candidate and returns Git-format diff text.
MODE defaults to `diff-mode'."
  (let ((preview (consult--buffer-preview))
        (root default-directory)
        buffer)
    (lambda (action candidate)
      (when (and (eq action 'preview) candidate)
        (unless (buffer-live-p buffer)
          (setq buffer (generate-new-buffer buffer-name)))
        (consult-jj--render-diff (funcall render candidate) buffer root mode))
      (funcall preview action
               (and (eq action 'preview) candidate buffer))
      (when (and (memq action '(exit return)) (buffer-live-p buffer))
        (kill-buffer buffer)))))

(defun consult-jj--display-diff (diff buffer-name root &optional mode)
  "Display DIFF persistently in BUFFER-NAME with directory ROOT in MODE."
  (let ((buffer (get-buffer-create buffer-name)))
    (consult-jj--render-diff diff buffer root mode)
    (display-buffer buffer)
    buffer))

(defun consult-jj--render-diff (diff buffer root mode)
  "Render DIFF in BUFFER under ROOT, using MODE or `diff-mode'."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert diff))
    (setq default-directory root)
    (funcall (or mode #'diff-mode))
    (goto-char (point-min)))
  buffer)

(provide 'consult-jj-diff-display)
;;; consult-jj-diff-display.el ends here
