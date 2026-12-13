;;; consult-jj-reader.el --- Shared commit and revision reader commands -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Share minibuffer state and revset selection across revision readers.

;;; Code:

(autoload 'consult-jj-read-revset-commit "consult-jj-revset")

(defvar-local consult-jj--revset-selection-tag nil
  "Catch tag of the commit or revision reader owning this minibuffer.")

(defun consult-jj-choose-by-revset ()
  "Type a revset and choose a commit to finish the original prompt.
In a commit or revision minibuffer, use
\\<consult-jj-commit-or-revision-minibuffer-mode-map>\\[consult-jj-choose-by-revset]."
  (interactive)
  (unless (and (minibufferp) consult-jj--revset-selection-tag)
    (user-error "Choose by revset from a commit or revision minibuffer"))
  (let ((enable-recursive-minibuffers t))
    (when-let* ((commit (condition-case nil
                            (consult-jj-read-revset-commit default-directory)
                          (quit nil))))
      (throw consult-jj--revset-selection-tag commit))))

(defvar consult-jj-commit-or-revision-minibuffer-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-r") #'consult-jj-choose-by-revset)
    map)
  "Keymap shared by commit and revision minibuffers.")

(define-minor-mode consult-jj-commit-or-revision-minibuffer-mode
  "Enable shared selection commands in the current commit or revision minibuffer."
  :lighter nil)

(defun consult-jj--read-with-revset (reader &rest args)
  "Call READER with ARGS or return a commit selected by revset."
  (let ((tag (make-symbol "consult-jj-revset-selection")))
    (catch tag
      (minibuffer-with-setup-hook
          (lambda ()
            (setq consult-jj--revset-selection-tag tag)
            (consult-jj-commit-or-revision-minibuffer-mode 1))
        (apply reader args)))))

(provide 'consult-jj-reader)
;;; consult-jj-reader.el ends here
