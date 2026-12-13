;;; consult-jj-diff-display.el --- Shared patch buffers -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Format comparison patches for Consult previews and persistent buffers.

;;; Code:

(require 'consult)
(require 'diff-mode)

(defvar-keymap consult-jj-diff-mode-map
  "e" #'consult-jj-diff-ediff-at-point)

(define-derived-mode consult-jj-diff-mode diff-mode "Consult-JJ-Diff"
  "Browse a Jujutsu patch."
  (setq buffer-read-only t)
  (set-buffer-modified-p nil))

(defun consult-jj-diff-ediff-at-point ()
  "Compare the complete file containing point in Ediff."
  (interactive)
  (let ((open (or (get-text-property (point) 'consult-jj-ediff)
                  (and (eobp) (not (bobp))
                       (get-text-property (1- (point)) 'consult-jj-ediff)))))
    (unless open (user-error "Point is outside a file diff"))
    (funcall open)))

(defun consult-jj--snapshot-diff (path before after &optional old-mode new-mode)
  "Return a unified diff between BEFORE and AFTER at PATH.
Use OLD-MODE and NEW-MODE for Git file mode headers.
Both default to regular file modes when their side is present."
  (let* ((default-directory temporary-file-directory)
         (coding-system-for-write 'utf-8-unix)
         (file (make-temp-file "consult-jj-diff-" nil nil before))
         (old-mode (and before (or old-mode "100644")))
         (new-mode (and after (or new-mode "100644")))
         (left (if before (concat "a/" path) "/dev/null"))
         (right (if after (concat "b/" path) "/dev/null")))
    (unwind-protect
        (with-temp-buffer
          (insert (or after ""))
          (let ((status (call-process-region (point-min) (point-max) diff-command t t nil
                                             "-U0" "--label" left "--label" right file "-")))
            (unless (memq status '(0 1))
              (user-error "Cannot compare %s: %s" path (buffer-string))))
          (concat "diff --git a/" path " b/" path "\n"
                  (cond ((null before) (format "new file mode %s\n" new-mode))
                        ((null after) (format "deleted file mode %s\n" old-mode))
                        ((not (equal old-mode new-mode))
                         (format "old mode %s\nnew mode %s\n" old-mode new-mode)))
                  (buffer-string)))
      (delete-file file))))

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
