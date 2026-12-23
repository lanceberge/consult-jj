;;; consult-jj-git.el --- Git remote commands for consult-jj -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Provide commands for cloning, fetching, and pushing Git remotes through
;; Jujutsu.

;;; Code:

(require 'cl-lib)
(require 'consult)
(require 'json)
(require 'project)
(require 'seq)
(require 'subr-x)
(require 'url-parse)
(require 'url-util)
(require 'consult-jj-bookmark)
(require 'consult-jj-commit)
(require 'consult-jj-core)
(require 'consult-jj-jj)
(require 'consult-jj-queries)
(require 'consult-jj-revision)
(require 'consult-jj-ui)

;;; Manage remotes

(defcustom consult-jj-remote-annotations
  '(consult-jj-annotate-remote-fetch-url consult-jj-annotate-remote-push-url)
  "Ordered annotation fields for Git remote candidates.
Each function receives the remote object and completion candidate.
Return a string to display, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-git-remote-function #'consult-jj-collect-git-remotes
  "Function that collects Git remote candidates for a repository root." :type 'function :group 'consult-jj)

(defcustom consult-jj-git-remote-select-command #'consult-jj-git-fetch
  "Command to run on the selected Git remote candidate." :type 'function :group 'consult-jj)

(defcustom consult-jj-git-remote-preview-style 'bookmarks
  "Whether to preview known bookmarks for each Git remote." :type '(choice (const bookmarks) (const none)) :group 'consult-jj)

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
  (let* ((root (consult-jj-project-root))
         (url (consult-jj-git-remote-fetch-url remote))
         (path (consult-jj-git-remote--local-path url root)))
    (if path
        (if (file-directory-p path) (dired path)
          (user-error "Remote directory is unavailable: %s" path))
      (let* ((name (consult-jj-git-remote-name remote))
             (web-url (consult-jj-git-remote-web-url root name)))
        (if web-url (browse-url web-url)
          (user-error "No web URL available for %s" name))))))

(defun consult-jj-git-remote-web-url (root name)
  "Return the web URL for remote NAME in ROOT, or nil if unavailable."
  (let ((url (string-trim
              (consult-jj-jj-run root "--ignore-working-copy" "log" "--no-graph"
                                 "-r" "root()" "-T"
                                 (format "git_web_url(%s)" (json-encode-string name))))))
    (and (string-match-p "\\`https?://" url) url)))

(defun consult-jj-read-git-remote (&optional prompt)
  "Read a Git remote candidate in the current repository using PROMPT."
  (let* ((default-directory (consult-jj-project-root))
         (remotes (funcall consult-jj-git-remote-function default-directory)))
    (consult--read
     (consult-jj-session-collection
      (consult-jj-git-remote--candidates remotes default-directory)
      default-directory 'git-remote nil
      #'consult-jj-git-remote--collect-session
      #'consult-jj-git-remote--candidates)
     :prompt (or prompt (if remotes "Git remote: "
                          (substitute-command-keys
                           "Git remote (\\<consult-jj-git-remote-minibuffer-map>\\[consult-jj-git-remote-add] to add): ")))
     :category 'consult-jj-git-remote
     :annotate (consult-jj-annotator 'consult-jj-git-remote
                                     consult-jj-remote-annotations)
     :require-match t :sort nil
     :keymap consult-jj-git-remote-minibuffer-map
     :lookup (apply-partially #'consult--lookup-prop 'consult-jj-git-remote)
     :state (pcase-exhaustive consult-jj-git-remote-preview-style
              ('bookmarks (consult-jj-git-remote--preview-state))
              ('none nil))
     :async-wrap #'consult-jj-session-async-wrap
     :history '(:input consult--line-history))))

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
  (let ((root (consult-jj-project-root)))
    (apply #'consult-jj-jj-run root "git" "remote" args)
    (consult-jj-git-remote-notify-change root)))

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
                               (commit (consult-jj-commit-subject commit))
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

;;;###autoload
(defun consult-jj-git-fetch (&optional remotes)
  "Fetch one Git remote candidate or a list of REMOTES.
Interactively, run jj git fetch with Jujutsu's default remote selection."
  (interactive)
  (let ((root (consult-jj-project-root)))
    (apply #'consult-jj-jj-run root "git" "fetch"
           (cl-loop for remote in (ensure-list remotes)
                    for name = (consult-jj-git-remote-name remote)
                    append (list "--remote" (concat "exact:" (json-encode-string name)))))
    (consult-jj-git-remote-notify-change root))
  (message "Fetched from remote"))

;;; Initialize, clone and push

(defcustom consult-jj-git-init-prompt-directory t
  "Whether to prompt for a directory in `consult-jj-git-init'.
When nil, initialize the current buffer's `default-directory'."
  :type 'boolean
  :group 'consult-jj)

(defcustom consult-jj-git-init-hook nil
  "Hook run after `consult-jj-git-init' succeeds, in the initialized directory."
  :type 'hook
  :group 'consult-jj)

(defcustom consult-jj-git-clone-dir "~/"
  "Initial parent directory offered by `consult-jj-git-clone'."
  :type 'directory
  :group 'consult-jj)

(defcustom consult-jj-git-clone-command #'project-find-file
  "Command called interactively after `consult-jj-git-clone' succeeds.
The command runs with `default-directory' set to the cloned repository.
When nil, do not run a command after cloning."
  :type '(choice (const :tag "None" nil) function)
  :group 'consult-jj)

(defcustom consult-jj-git-push-multiple-bookmarks-policy 'prompt
  "How `consult-jj-git-push' handles a commit with several local bookmarks."
  :type '(choice (const :tag "Prompt for one bookmark" prompt)
                 (const :tag "Push all bookmarks on the commit" all))
  :group 'consult-jj)

;;;###autoload
(defun consult-jj-git-init ()
  "Initialize a Git-backed Jujutsu repository in the current directory.
If `consult-jj-git-init-prompt-directory' is enabled, choose a directory."
  (interactive)
  (let* ((directory (if consult-jj-git-init-prompt-directory
                        (read-directory-name "Initialize repository in: " nil nil t)
                      default-directory))
         (default-directory (file-name-as-directory (expand-file-name directory))))
    (consult-jj-jj-run default-directory "git" "init")
    (run-hooks 'consult-jj-git-init-hook)))

;;;###autoload
(defun consult-jj-git-clone (&optional url parent-directory)
  "Clone Git repository URL under PARENT-DIRECTORY using Jujutsu.
Interactively, offer to use a recognized Git URL from the system clipboard,
then prompt for an existing parent directory.  Run
`consult-jj-git-clone-command' in the clone when configured."
  (interactive
   (list (consult-jj-git--read-clone-url)
         (read-directory-name
          "Clone into directory: "
          (expand-file-name consult-jj-git-clone-dir)
          nil t)))
  (unless (file-directory-p parent-directory)
    (user-error "consult-jj: Clone parent is not a directory: %s"
                parent-directory))
  (setq parent-directory
        (file-name-as-directory (expand-file-name parent-directory)))
  (consult-jj-jj-run parent-directory "git" "clone" url)
  (when consult-jj-git-clone-command
    (let ((default-directory
           (file-name-as-directory
            (expand-file-name
             (consult-jj-git--clone-directory-name url)
             parent-directory))))
      (call-interactively consult-jj-git-clone-command))))

;;;###autoload
(defun consult-jj-git-push (&optional target)
  "Push to a Git remote TARGET or push local bookmarks on a commit TARGET.
Interactively, run jj git push with Jujutsu's default selection.
For a commit, prompt for a description or bookmark when needed.
With several local bookmarks, follow
`consult-jj-git-push-multiple-bookmarks-policy'.
Return the first pushed bookmark name for a commit, or nil if skipped.
Create an empty child of each newly pushed commit that has no children.
Edit the new child when pushing a selected commit or the working copy."
  (interactive)
  (let* ((root (consult-jj-project-root))
         (remote (and (consult-jj-git-remote-p target) target))
         (bookmarks (and target (not remote)
                         (consult-jj-git--push-bookmarks target root))))
    (when (or remote bookmarks (null target))
      ;; Compare ref targets because Jujutsu can push several refs, or none.
      (let ((before (consult-jj-git--remote-leaf-refs root))
            (working-copy (consult-jj-jj-resolve-single-revision "@" root)))
        (apply #'consult-jj-jj-run root "git" "push"
               (cond (remote (list (concat "--remote=" (consult-jj-git-remote-name remote))))
                     (bookmarks (cl-loop for name in bookmarks
                                         append (list "-b" (consult-jj-jj-exact-pattern name))))))
        (unwind-protect
            (let* ((updated (seq-difference (consult-jj-git--remote-leaf-refs root) before))
                   (commits (delete-dups (mapcar #'car updated)))
                   (edit (when commits
                           (if bookmarks
                               (car commits)
                             (consult-jj-jj-resolve-single-revision "@" root)))))
              ;; When the push makes @ immutable, jj creates its own child
              ;; and the pushed commit is no longer a leaf.  Otherwise
              ;; `consult-jj-new-onto' handles commit notifications.
              (if commits
                  (dolist (commit commits)
                    (consult-jj-new-onto (list commit) nil (not (equal commit edit)) root))
                (unless (equal working-copy (consult-jj-jj-resolve-single-revision "@" root))
                  (let ((consult-jj-commit-modified-root root))
                    (run-hooks 'consult-jj-commit-modified-hook)))))
          (consult-jj-git-remote-notify-change root)))
      (let ((result (message "Pushed to remote")))
        (or (car bookmarks) result)))))

(defun consult-jj-git--remote-leaf-refs (root)
  "Return the commit IDs and remote ref identities on leaf commits in ROOT."
  (mapcar
   (lambda (line)
     (let ((separator (string-search " " line)))
       (cons (substring line 0 separator) (substring line (1+ separator)))))
   (split-string
    (consult-jj-jj-stdout
     root (list "log" "--no-graph" "--quiet"
                "--revision" "heads(all()) & (remote_bookmarks() | remote_tags())"
                "--template"
                (concat
                 "remote_bookmarks.map(|ref| if(!ref.conflict() && stringify(ref.remote()) != \"git\", "
                 "commit_id ++ \" bookmark \" ++ json(ref.remote()) ++ \" \" ++ json(ref.name())"
                 " ++ \"\\n\")).join(\"\") ++ "
                 "remote_tags.map(|ref| if(!ref.conflict() && stringify(ref.remote()) != \"git\", "
                 "commit_id ++ \" tag \" ++ json(ref.remote()) ++ \" \" ++ json(ref.name())"
                 " ++ \"\\n\")).join(\"\")")))
    "\n" t)))

(defun consult-jj-git--push-bookmarks (commit root)
  "Return the local bookmark names to push for COMMIT in ROOT, or nil."
  (let* ((enable-recursive-minibuffers t)
         (attached (consult-jj-commit-bookmarks commit))
         (names (if (and (cdr attached)
                         (eq consult-jj-git-push-multiple-bookmarks-policy 'prompt))
                    (consult-jj-bookmark-local-target-names commit root "Push bookmark: ")
                  attached))
         (needs-description (string-blank-p (or (consult-jj-commit-description commit) ""))))
    (when (or (not needs-description)
              (not (string-blank-p (or (consult-jj-commit-describe commit) ""))))
      (or names
          (ensure-list
           (consult-jj-bookmark-set
            (if needs-description
                (let* ((id (consult-jj-commit-id commit))
                       (change-id (or (consult-jj-commit-change-id commit)
                                      (consult-jj-jj-revision-change-id id root))))
                  (consult-jj-jj-rewritten-commit-id id change-id root))
              commit)))))))

(defun consult-jj-git--read-clone-url ()
  "Read the Git repository URL for `consult-jj-git-clone'."
  (let ((clipboard-url (consult-jj-git--clipboard-url)))
    (if (and clipboard-url
             (y-or-n-p (format "Use clipboard URL %s? " clipboard-url)))
        clipboard-url
      (read-string "Git repository URL: "))))

(defun consult-jj-git--clipboard-url ()
  "Return a recognized Git repository URL from the clipboard, or nil."
  (when-let* ((clipboard
               (condition-case nil
                   (gui-get-selection 'CLIPBOARD 'STRING)
                 (error nil)))
              ((stringp clipboard))
              (url (string-trim clipboard))
              ((string-match-p
                (concat
                 "\\`\\(?:https?://\\|ssh://\\|git://\\|"
                 "[^[:space:]@]+@[^[:space:]:]+:\\)"
                 "[^[:space:]]+\\'")
                url)))
    url))

(defun consult-jj-git--clone-directory-name (url)
  "Return the directory name that `jj git clone' derives from URL."
  (string-remove-suffix
   ".git"
   (replace-regexp-in-string
    "\\`.*[/:]" ""
    (directory-file-name url))))

(provide 'consult-jj-git)
;;; consult-jj-git.el ends here
