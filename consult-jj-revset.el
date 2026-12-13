;;; consult-jj-revset.el --- Browse commits matching a revset -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Query jj as a revset is edited and present matching commit candidates.

;;; Code:

(require 'consult-jj-annotations)
(require 'consult-jj-log)

(defcustom consult-jj-revset-narrow-key "C-c C-n"
  "Prefix for Consult narrowing while typing a revset.
Use the prefix followed by SPC to widen the list of commits."
  :type 'key
  :group 'consult-jj)

(defun consult-jj-revset--keymap ()
  "Keep spaces literal in expressions and widen with prefix followed by SPC."
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "SPC") #'self-insert-command)
    (define-key map (kbd (concat consult-jj-revset-narrow-key " SPC"))
                (lambda () (interactive) (consult-narrow nil)))
    map))

(define-minor-mode consult-jj-revset-minibuffer-mode
  "Local mode for the revset expression minibuffer."
  :lighter nil)

(defun consult-jj-revset--diagnose (&optional message errorp)
  "Replace the inline diagnostic with MESSAGE, marking jj's location for ERRORP."
  (remove-overlays (point-min) (point-max) 'category 'consult-jj-revset-diagnostic)
  (when message
    (let ((note (make-overlay (point-max) (point-max))))
      (overlay-put note 'category 'consult-jj-revset-diagnostic)
      (overlay-put note 'after-string
                   (propertize (concat "  " (car (split-string message "\n")))
                               'face (if errorp 'error 'shadow) 'help-echo message)))
    (when (and errorp (string-match "--> \\([0-9]+\\):\\([0-9]+\\)" message))
      (let ((line (string-to-number (match-string 1 message)))
            (column (string-to-number (match-string 2 message))))
        (save-excursion
          (goto-char (minibuffer-prompt-end))
          (when (> line 1) (forward-line (1- line)))
          (goto-char (min (line-end-position) (+ (point) column -1)))
          ;; An error at EOF points just beyond the last input character.
          (when (and (eobp) (> (point) (minibuffer-prompt-end))) (backward-char))
          (let ((mark (make-overlay (point) (min (point-max) (1+ (point))))))
            (overlay-put mark 'category 'consult-jj-revset-diagnostic)
            (overlay-put mark 'face 'error)))))))

(defun consult-jj-revset--start (input finish)
  "Query INPUT and call FINISH with the process, parser and relevant output.
A successful log produces structured records on stdout.  A failed log
reports its diagnostic on stderr."
  (pcase-let* ((`(,parse . ,args) (consult-jj-jj--log-query input))
               (stderr (generate-new-buffer " *consult-jj-revset-stderr*"))
               (chunks nil)
               (process nil))
    (unwind-protect
        (setq process
              (make-process
               :name "consult-jj-revset" :connection-type 'pipe :noquery t :file-handler t
               :command (cons consult-jj-jj-executable (append consult-jj-jj--global-flags args))
               :filter (lambda (_ text) (push text chunks))
               :stderr stderr
               :sentinel
               (lambda (proc _event)
                 (when (memq (process-status proc) '(exit signal))
                   (unwind-protect
                       (funcall finish proc parse
                                (if (zerop (process-exit-status proc))
                                    (apply #'concat (nreverse chunks))
                                  (when-let* ((pipe (get-buffer-process stderr)))
                                    (while (accept-process-output pipe 0 nil t)))
                                  (with-current-buffer stderr (buffer-string))))
                     (kill-buffer stderr))))))
      (unless process (kill-buffer stderr)))))

(defun consult-jj-revset--publish (sink process parse output)
  "Publish the completed PROCESS response to SINK using PARSE for its OUTPUT."
  (condition-case err
      (if (zerop (process-exit-status process))
          (if-let* ((commits (funcall parse output)))
              (funcall sink (consult-jj--commit-candidates commits))
            (consult-jj-revset--diagnose "No matching commits."))
        (consult-jj-revset--diagnose (string-trim output) t))
    (error (consult-jj-revset--diagnose (error-message-string err) t)))
  (funcall sink 'refresh))

(defun consult-jj-revset--setup-completion ()
  "Use the whole input as a query only when completing commit rows.
Completion at point within an operand uses the ordinary completion styles."
  (let ((styles completion-styles)
        (defaults completion-category-defaults)
        (overrides completion-category-overrides))
    (consult--split-setup #'consult--split-none)
    (setq-local completion-styles styles
                completion-category-defaults defaults
                completion-category-overrides
                (cons '(consult-jj-commit (styles consult--split)) overrides))))

(defun consult-jj-revset--collection (sink)
  "Send commits from the current revset query to Consult's SINK."
  (let (minibuffer active)
    (cl-labels
        ((cancel ()
           (when active
             (let ((process active))
               (setq active nil)
               (delete-process process))))
         (finish (input process parse output)
           (when (eq process active)
             (setq active nil)
             (with-current-buffer minibuffer
               (when (equal input (minibuffer-contents-no-properties))
                 (consult-jj-revset--publish sink process parse output))))))
      (lambda (action)
        (pcase action
          ('setup
           (setq minibuffer (current-buffer))
           (consult-jj-revset--setup-completion)
           (consult-jj-revset-minibuffer-mode 1)
           (funcall sink action))
          ('cancel (cancel) (funcall sink action))
          ('destroy
           (cancel)
           (when minibuffer (with-current-buffer minibuffer (consult-jj-revset--diagnose)))
           (setq minibuffer nil)
           (funcall sink action))
          ((pred stringp)
           (when minibuffer
             (with-current-buffer minibuffer
               (consult-jj-revset--diagnose)
               (funcall sink 'flush)
               (funcall sink 'refresh)
               (unless (string-empty-p action)
                 (condition-case err
                     (setq active (consult-jj-revset--start
                                   action (apply-partially #'finish action)))
                   (file-error (consult-jj-revset--diagnose (error-message-string err) t)))))))
          (_ (funcall sink action)))))))

(defvar consult-jj-revset--history nil
  "History of revset expressions entered in the revset picker.")

(defun consult-jj-read-revset-commit (&optional root)
  "Read a revset in ROOT and return the selected matching commit."
  (let ((default-directory
         (file-name-as-directory (expand-file-name (or root (consult-jj--root)))))
        (consult-narrow-key consult-jj-revset-narrow-key)
        (consult-widen-key (concat consult-jj-revset-narrow-key " SPC")))
    (consult--read
     (consult--async-pipeline (consult--async-throttle) #'consult-jj-revset--collection)
     :async-wrap #'consult-jj--async-wrap
     :prompt "Revset: " :category 'consult-jj-commit
     :annotate (consult-jj--annotator 'consult-jj-commit
                                      consult-jj-commit-annotations)
     :sort nil :require-match t :lookup #'consult-jj--lookup-commit
     :keymap (consult-jj-revset--keymap)
     :state (consult-jj--log-preview-state)
     :narrow consult-jj-log--narrow
     :history '(:input consult-jj-revset--history))))

;;;###autoload
(defun consult-jj-revset ()
  "Type a Jujutsu revset and select a matching commit to visit.
The candidates update as you type.  Preview and visit behavior follow
`consult-jj-log-preview-style' and `consult-jj-log-visit-function'."
  (interactive)
  (let ((default-directory (consult-jj--root)))
    (when-let* ((commit (consult-jj-read-revset-commit default-directory)))
      (funcall consult-jj-log-visit-function (consult-jj--commit-id commit)))))

(provide 'consult-jj-revset)
;;; consult-jj-revset.el ends here
