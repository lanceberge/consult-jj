;;; consult-jj-git-remote.el --- Select Git remotes with Consult -*- lexical-binding: t; -*-


;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Browse, preview, and manage the Git remotes of a Jujutsu repository.

;;; Code:

(require 'cl-lib)
(require 'consult)
(require 'seq)
(require 'url-parse)
(require 'url-util)
(require 'consult-jj-annotations)
(require 'consult-jj-jj)
(require 'consult-jj-log)
(require 'consult-jj-session)

(autoload 'consult-jj-bookmark "consult-jj" nil t)
(autoload 'consult-jj-git-fetch "consult-jj-git" nil t)

(cl-defstruct (consult-jj-git-remote
               (:constructor consult-jj-git-remote-create)
               (:copier nil))
  name fetch-url push-url bookmarks)

(defcustom consult-jj-git-remote-function #'consult-jj-collect-git-remotes
  "Function that collects Git remote candidates for a repository root." :type 'function :group 'consult-jj)

(defcustom consult-jj-git-remote-select-command #'consult-jj-git-fetch
  "Command to run on the selected Git remote candidate." :type 'function :group 'consult-jj)

(defcustom consult-jj-git-remote-preview-style 'bookmarks
  "Whether to preview known bookmarks for each Git remote." :type '(choice (const bookmarks) (const none)) :group 'consult-jj)

(defcustom consult-jj-git-remote-modified-hook nil
  "Hook run after Git remote state has been refreshed." :type 'hook :group 'consult-jj)

(defvar consult-jj-git-remote-minibuffer-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-a") #'consult-jj-git-remote-add)
    map))

;;;###autoload
(defun consult-jj-git-remote ()
  "Choose a Git remote and run `consult-jj-git-remote-select-command'.
Interactively, prompt for a configured remote.  The default action fetches it."
  (interactive)
  (consult-jj-git-remote-select (consult-jj-read-git-remote)))

;;;###autoload
(defun consult-jj-git-remote-select (remote)
  "Run `consult-jj-git-remote-select-command' on a Git REMOTE candidate.
Interactively, prompt for a remote."
  (interactive (list (consult-jj-read-git-remote)))
  (when remote
    (let ((enable-recursive-minibuffers t))
      (funcall consult-jj-git-remote-select-command remote))))

;;;###autoload
(defun consult-jj-git-remote-add (name url &optional push-url)
  "Add Git remote NAME with fetch URL or path URL and optional PUSH-URL.
Interactively, prompt for the name and fetch location.
With a prefix argument, also prompt for the push location."
  (interactive
   (let ((enable-recursive-minibuffers t))
     (list (read-string "New remote name: ")
           (read-string "Fetch URL or path: ")
           (when current-prefix-arg (read-string "Push URL or path: ")))))
  (apply #'consult-jj-git-remote--modify "add"
         (append (when push-url (list (concat "--push-url=" push-url)))
                 (list "--" name url))))

;;;###autoload
(defun consult-jj-git-remote-rename (remote &optional new-name)
  "Rename a Git REMOTE candidate to NEW-NAME.
Interactively, choose the remote and enter its new name.
When NEW-NAME is nil, read it with the old name as the initial input."
  (interactive (list (consult-jj-read-git-remote "Rename remote: ")))
  (let ((name (consult-jj-git-remote-name remote))
        (enable-recursive-minibuffers t))
    (consult-jj-git-remote--modify
     "rename" "--" name
     (or new-name (read-string (format "Rename %s to: " name) name)))))

;;;###autoload
(defun consult-jj-git-remote-set-url (remote &optional endpoint url)
  "Set URL for the fetch or push ENDPOINT of a Git REMOTE candidate.
Interactively, choose the remote, then choose an endpoint and edit its URL."
  (interactive (list (consult-jj-read-git-remote "Set URL for remote: ")))
  (let* ((enable-recursive-minibuffers t)
         (name (consult-jj-git-remote-name remote))
         (endpoint (or endpoint
                       (intern (completing-read
                                (format "Endpoint for %s: " name)
                                '("fetch" "push") nil t nil nil "fetch"))))
         (current (pcase-exhaustive endpoint
                    ('fetch (consult-jj-git-remote-fetch-url remote))
                    ('push (consult-jj-git-remote--effective-push-url remote)))))
    (consult-jj-git-remote--modify
     "set-url" (concat "--" (symbol-name endpoint) "="
                       (or url (read-string (format "%s %s URL: " name endpoint) current)))
     "--" name)))

;;;###autoload
(defun consult-jj-git-remote-remove (remote &optional confirmed)
  "Remove a Git REMOTE candidate and forget its remote bookmarks.
Interactively, prompt for the remote and ask for confirmation.
A non-nil CONFIRMED skips confirmation."
  (interactive (list (consult-jj-read-git-remote "Remove remote: ")))
  (let ((name (consult-jj-git-remote-name remote))
        (enable-recursive-minibuffers t))
    (when (or confirmed
              (yes-or-no-p
               (format "Remove %s and forget its remote bookmarks? " name)))
      (consult-jj-git-remote--modify "remove" "--" name))))

;;;###autoload
(defun consult-jj-git-remote-copy-url (remote &optional push)
  "Copy the fetch URL of a Git REMOTE candidate to the kill ring.
Interactively, prompt for the remote.  With a prefix argument, or when
PUSH is non-nil, copy the effective push URL instead."
  (interactive (list (consult-jj-read-git-remote "Copy URL of remote: ")
                     current-prefix-arg))
  (kill-new (if push (consult-jj-git-remote--effective-push-url remote)
              (consult-jj-git-remote-fetch-url remote)))
  (message "Copied %s URL for %s" (if push "push" "fetch")
           (consult-jj-git-remote-name remote)))

;;;###autoload
(defun consult-jj-git-remote-open (remote)
  "Open the location of a Git REMOTE candidate.
Interactively, prompt for the remote.  Open a local directory in Dired
or visit Jujutsu's web URL for the remote."
  (interactive (list (consult-jj-read-git-remote "Open remote: ")))
  (let* ((root (consult-jj--root))
         (url (consult-jj-git-remote-fetch-url remote))
         (path (consult-jj-git-remote--local-path url root)))
    (if path
        (if (file-directory-p path) (dired path)
          (user-error "Remote directory is unavailable: %s" path))
      (let* ((name (consult-jj-git-remote-name remote))
             (web-url (string-trim
                       (consult-jj-jj--run
                        root "--ignore-working-copy" "log" "--no-graph"
                        "-r" "root()" "-T"
                        (format "git_web_url(%s)" (json-encode-string name))))))
        (if (string-match-p "\\`https?://" web-url) (browse-url web-url)
          (user-error "No web URL available for %s" name))))))

(defun consult-jj-read-git-remote (&optional prompt)
  "Read a Git remote candidate in the current repository using PROMPT."
  (let* ((default-directory (consult-jj--root))
         (remotes (funcall consult-jj-git-remote-function default-directory)))
    (consult--read
     (consult-jj--live-candidate-collection
      (consult-jj-git-remote--candidates remotes default-directory)
      default-directory 'git-remote nil
      #'consult-jj-git-remote--collect-session
      #'consult-jj-git-remote--candidates)
     :prompt (or prompt (if remotes "Git remote: "
                          (substitute-command-keys
                           "Git remote (\\<consult-jj-git-remote-minibuffer-map>\\[consult-jj-git-remote-add] to add): ")))
     :category 'consult-jj-git-remote
     :annotate (consult-jj--annotator 'consult-jj-git-remote
                                      consult-jj-remote-annotations)
     :require-match t :sort nil
     :keymap consult-jj-git-remote-minibuffer-map
     :lookup (apply-partially #'consult--lookup-prop 'consult-jj-git-remote)
     :state (pcase-exhaustive consult-jj-git-remote-preview-style
              ('bookmarks (consult-jj-git-remote--preview-state))
              ('none nil))
     :async-wrap #'consult-jj--async-wrap
     :history '(:input consult--line-history))))

(defun consult-jj-collect-git-remotes (root)
  "Collect Git remote candidates and their known bookmarks in ROOT."
  (let* ((consult-jj-jj--global-flags
          (cons "--ignore-working-copy" consult-jj-jj--global-flags))
         (lines (split-string
                 (consult-jj-jj--run root "git" "remote" "list" "--quiet")
                 "\n" t))
         (bookmarks (when lines
                      (seq-group-by #'consult-jj-bookmark-remote
                                    (funcall consult-jj-bookmark-function root)))))
    (mapcar
     (lambda (line)
       (unless (string-match
                "\\`\\([^[:space:]]+\\) \\(.*?\\)\\(?: (push: \\(.*\\))\\)?\\'" line)
         (user-error "Unrecognized jj git remote list entry: %s" line))
       (let ((name (match-string 1 line)))
         (consult-jj-git-remote-create
          :name name :fetch-url (match-string 2 line) :push-url (match-string 3 line)
          :bookmarks (alist-get name bookmarks nil nil #'equal))))
     lines)))

(defun consult-jj-git-remote--collect-session (root _tier _source-rev)
  "Collect Git remotes for a live candidate session in ROOT."
  (funcall consult-jj-git-remote-function root))

(defun consult-jj-git-remote--candidates (remotes _root)
  "Make completion candidates for REMOTES."
  (mapcar (lambda (remote)
            (propertize (consult-jj-git-remote-name remote)
                        'consult-jj-git-remote remote))
          remotes))

(defun consult-jj-git-remote--modify (&rest args)
  "Run a jj git remote mutation with ARGS in the current repository."
  (let ((root (consult-jj--root)))
    (apply #'consult-jj-jj--run root "git" "remote" args)
    (consult-jj-git-remote--changed root)))

(defun consult-jj-git-remote--changed (root)
  "Refresh remote candidate sessions in ROOT and run the change hook."
  (let ((default-directory (file-name-as-directory (expand-file-name root))))
    (consult-jj--refresh-candidate-sessions-once default-directory)
    (run-hooks 'consult-jj-git-remote-modified-hook)))

(defun consult-jj-git-remote--local-path (url root)
  "Return a local path for URL relative to ROOT, or nil."
  (cond
   ((string-prefix-p "file://" url)
    (let ((parsed (url-generic-parse-url url)))
      (when (member (url-host parsed) '(nil "" "localhost"))
        (url-unhex-string (url-filename parsed)))))
   ((or (file-name-absolute-p url) (not (string-match-p "\\`[^/]+:" url)))
    (expand-file-name url root))))

(defun consult-jj-git-remote--effective-push-url (remote)
  "Return REMOTE's push URL, falling back to its fetch URL."
  (or (consult-jj-git-remote-push-url remote)
      (consult-jj-git-remote-fetch-url remote)))

(defun consult-jj-git-remote--preview-state ()
  "Return a Consult state function that previews a Git remote."
  (let ((preview (consult--buffer-preview))
        buffer)
    (lambda (action remote)
      (when (and (eq action 'preview) remote)
        (unless (buffer-live-p buffer)
          (setq buffer (generate-new-buffer "*consult-jj-git-remote-preview*"))
          (with-current-buffer buffer (special-mode)))
        (with-current-buffer buffer
          (consult-jj-git-remote--render-preview remote)))
      (funcall preview action (and (eq action 'preview) remote buffer))
      (when (and (memq action '(exit return)) (buffer-live-p buffer))
        (kill-buffer buffer)))))

(defun consult-jj-git-remote--render-preview (remote)
  "Render REMOTE and its known bookmarks in the current preview buffer."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (consult-jj-git-remote-name remote)
            "\n\nFetch: " (consult-jj-git-remote-fetch-url remote)
            "\nPush:  " (consult-jj-git-remote--effective-push-url remote) "\n\n")
    (if-let* ((bookmarks (consult-jj-git-remote-bookmarks remote)))
        (dolist (bookmark bookmarks)
          (let ((commit (consult-jj-bookmark-target-commit bookmark)))
            (insert (consult-jj-bookmark-revision bookmark) "  "
                    (if (consult-jj-bookmark-tracked-p bookmark) "tracked" "untracked")
                    "  " (cond ((consult-jj-bookmark-conflicted-p bookmark) "(conflicted)")
                               (commit (consult-jj--commit-subject commit))
                               (t "(no target)"))
                    "\n")))
      (insert "No bookmarks known locally\n"))
    (goto-char (point-min))))

(defun consult-jj-annotate-remote-fetch-url (remote _candidate)
  "Return the fetch URL of REMOTE."
  (propertize (consult-jj-git-remote-fetch-url remote) 'face 'consult-jj-annotation-file-name))

(defun consult-jj-annotate-remote-push-url (remote _candidate)
  "Return the push URL of REMOTE if it differs from the fetch URL."
  (when-let* ((url (consult-jj-git-remote-push-url remote))
              ((not (equal url (consult-jj-git-remote-fetch-url remote)))))
    (propertize (concat "push → " url) 'face 'consult-jj-annotation-file-name)))

(provide 'consult-jj-git-remote)
;;; consult-jj-git-remote.el ends here
