;;; consult-jj-diff-hl.el --- Diff-HL integration for consult-jj -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Assisted-By: Codex:GPT Sol
;; URL: https://github.com/lanceberge/consult-jj
;; Keywords: vc, tools, convenience
;; Package-Requires: ((emacs "29.1") (consult-jj "0.1.0") (diff-hl "1.10.0"))
;; Version: 0.1.0

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; `consult-jj-diff-hl-mode' refreshes diff-hl buffers after consult-jj
;; modifies repository contents.

;;; Code:

(require 'diff-hl)
(require 'project)
(require 'subr-x)
(require 'consult-jj-core)

(defvar consult-jj-diff-hl--installed-hook nil
  "Non-nil when the mode installed its repository-modified hook.")

(defvar consult-jj-diff-hl--installed-advice nil
  "Non-nil when the mode installed its reference revision advice.")

;;;###autoload
(define-minor-mode consult-jj-diff-hl-mode
  "Refresh Diff-HL in unmodified file buffers after consult-jj changes.
For JJ projects, the default comparison starts at the first parent of `@'."
  :global t
  :group 'consult-jj
  (if consult-jj-diff-hl-mode
      (consult-jj-diff-hl--enable)
    (consult-jj-diff-hl--disable)))

(defun consult-jj-diff-hl--enable ()
  "Refresh Diff-HL buffers after consult-jj mutations."
  (unless (memq #'consult-jj-diff-hl--refresh
                consult-jj-commit-modified-hook)
    (add-hook 'consult-jj-commit-modified-hook
              #'consult-jj-diff-hl--refresh)
    (setq consult-jj-diff-hl--installed-hook t))
  (unless (advice-member-p #'consult-jj-diff-hl--diff-against-reference
                           'diff-hl-diff-against-reference)
    (advice-add 'diff-hl-diff-against-reference :around
                #'consult-jj-diff-hl--diff-against-reference)
    (setq consult-jj-diff-hl--installed-advice t)))

(defun consult-jj-diff-hl--disable ()
  "Remove the mutation hook installed by the mode."
  (when consult-jj-diff-hl--installed-hook
    (remove-hook 'consult-jj-commit-modified-hook
                 #'consult-jj-diff-hl--refresh))
  (setq consult-jj-diff-hl--installed-hook nil)
  (when consult-jj-diff-hl--installed-advice
    (advice-remove 'diff-hl-diff-against-reference
                   #'consult-jj-diff-hl--diff-against-reference))
  (setq consult-jj-diff-hl--installed-advice nil))

(defun consult-jj-diff-hl--diff-against-reference
    (original file backend buffer &optional new-rev)
  "Call ORIGINAL with FILE, BACKEND, BUFFER, and NEW-REV.
For JJ, use the working copy's first parent as the reference when
NEW-REV and `diff-hl-reference-revision' are both nil."
  (if-let* (((eq backend 'JJ))
            ((null diff-hl-reference-revision))
            ((null new-rev))
            (dir (file-name-directory (expand-file-name file)))
            (project (project-current nil dir)))
      (let ((diff-hl-reference-revision
             (string-trim
              (consult-jj-jj-stdout
               (project-root project)
               '("--ignore-working-copy" "log" "--no-graph"
                 "-r" "first_parent(@)" "-T" "commit_id")))))
        (funcall original file backend buffer new-rev))
    (funcall original file backend buffer new-rev)))

(defun consult-jj-diff-hl--refresh ()
  "Refresh Diff-HL buffers in the repository just modified by consult-jj."
  (when consult-jj-commit-modified-root
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (let ((file buffer-file-name))
          (when (and diff-hl-mode
                     file
                     (not (buffer-modified-p))
                     (file-exists-p file)
                     (file-in-directory-p
                      file consult-jj-commit-modified-root))
            (when-let* ((backend (vc-backend file)))
              (vc-state-refresh file backend)
              (diff-hl-update))))))))

(provide 'consult-jj-diff-hl)
;;; consult-jj-diff-hl.el ends here
