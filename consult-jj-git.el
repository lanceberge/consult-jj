;;; consult-jj-git.el --- Git remote commands for consult-jj -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Provide commands for cloning, fetching, and pushing Git remotes through
;; Jujutsu.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'consult-jj-core)
(require 'consult-jj-jj)
(require 'consult-jj-git-remote)

(autoload 'consult-jj-bookmark-set "consult-jj" nil t)
(autoload 'consult-jj-commit-describe "consult-jj" nil t)
(autoload 'consult-jj-new-onto "consult-jj" nil t)

(defvar consult-jj--commit-modified-root)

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

;;;###autoload
(defun consult-jj-git-init ()
  "Initialize a Git-backed Jujutsu repository in the current directory.
If `consult-jj-git-init-prompt-directory' is enabled, choose a directory."
  (interactive)
  (let* ((directory (if consult-jj-git-init-prompt-directory
                        (read-directory-name "Initialize repository in: " nil nil t)
                      default-directory))
         (default-directory (file-name-as-directory (expand-file-name directory))))
    (consult-jj-jj--run default-directory "git" "init")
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
  (consult-jj-jj--run parent-directory "git" "clone" url)
  (when consult-jj-git-clone-command
    (let ((default-directory
           (file-name-as-directory
            (expand-file-name
             (consult-jj-git--clone-directory-name url)
             parent-directory))))
      (call-interactively consult-jj-git-clone-command))))

;;;###autoload
(defun consult-jj-git-fetch (&optional remotes)
  "Fetch one Git remote candidate or a list of REMOTES.
Interactively, run jj git fetch with Jujutsu's default remote selection."
  (interactive)
  (let ((root (consult-jj--root)))
    (apply #'consult-jj-jj--run root "git" "fetch"
           (cl-loop for remote in (ensure-list remotes)
                    for name = (consult-jj-git-remote-name remote)
                    append (list "--remote" (concat "exact:" (json-encode-string name)))))
    (consult-jj-git-remote--changed root))
  (message "Fetched from remote"))

;;;###autoload
(defun consult-jj-git-push (&optional target)
  "Push to a Git remote TARGET or push the local bookmark on a commit TARGET.
Interactively, run jj git push with Jujutsu's default selection.
For a commit, prompt for a description or bookmark when needed and
return the pushed bookmark name, or nil if the push was skipped.
Create an empty child of each newly pushed commit that has no children.
Edit the new child when pushing a selected commit or the working copy."
  (interactive)
  (let* ((root (consult-jj--root))
         (remote (and (consult-jj-git-remote-p target) target))
         (bookmark (and target (not remote)
                        (consult-jj-git--push-bookmark target root))))
    (when (or remote bookmark (null target))
      ;; Compare ref targets because Jujutsu can push several refs, or none.
      (let ((before (consult-jj-git--remote-leaf-refs root))
            (working-copy (consult-jj-jj--resolve-single-revision "@" root)))
        (apply #'consult-jj-jj--run root "git" "push"
               (cond (remote (list (concat "--remote=" (consult-jj-git-remote-name remote))))
                     (bookmark (list "-b" (consult-jj-jj--exact-pattern bookmark)))))
        (unwind-protect
            (let* ((updated (seq-difference (consult-jj-git--remote-leaf-refs root) before))
                   (commits (delete-dups (mapcar #'car updated)))
                   (edit (when commits
                           (if bookmark
                               (car commits)
                             (consult-jj-jj--resolve-single-revision "@" root)))))
              ;; When the push makes @ immutable, jj creates its own child
              ;; and the pushed commit is no longer a leaf.  Otherwise
              ;; `consult-jj-new-onto' handles commit notifications.
              (if commits
                  (dolist (commit commits)
                    (consult-jj-new-onto (list commit) nil (not (equal commit edit)) root))
                (unless (equal working-copy (consult-jj-jj--resolve-single-revision "@" root))
                  (let ((consult-jj--commit-modified-root root))
                    (run-hooks 'consult-jj-commit-modified-hook)))))
          (consult-jj-git-remote--changed root)))
      (let ((result (message "Pushed to remote")))
        (or bookmark result)))))

(defun consult-jj-git--remote-leaf-refs (root)
  "Return the commit IDs and remote ref identities on leaf commits in ROOT."
  (mapcar
   (lambda (line)
     (let ((separator (string-search " " line)))
       (cons (substring line 0 separator) (substring line (1+ separator)))))
   (split-string
    (consult-jj-jj--stdout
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

(defun consult-jj-git--push-bookmark (commit root)
  "Choose or set a local bookmark on COMMIT in ROOT before pushing."
  (let ((enable-recursive-minibuffers t)
        (bookmark (car (consult-jj-commit-bookmarks commit))))
    (if (string-blank-p (or (consult-jj-commit-description commit) ""))
        (when-let* ((description (consult-jj-commit-describe commit))
                    ((not (string-blank-p description))))
          (or bookmark
              (let* ((id (consult-jj--commit-id commit))
                     (change-id (or (consult-jj-commit-change-id commit)
                                    (consult-jj-jj--revision-change-id id root))))
                (consult-jj-bookmark-set
                 (consult-jj-jj--rewritten-commit-id id change-id root)))))
      (or bookmark (consult-jj-bookmark-set commit)))))

(defun consult-jj-git--delete-remote-bookmark (bookmark root)
  "Delete the observed remote BOOKMARK under ROOT and refresh its tracking ref."
  (let* ((remote (consult-jj-bookmark-remote bookmark))
         (name (consult-jj-bookmark-name bookmark))
         (ref (concat "refs/heads/" name))
         (oid (pcase (consult-jj-bookmark-target bookmark)
                (`(,(and (pred stringp) id)) id)
                (_ (user-error "No single remote commit for %s"
                               (consult-jj-bookmark-revision bookmark)))))
         (default-directory root)
         (git-dir (string-trim-right (consult-jj-jj--run root "git" "root")))
         (url (string-trim-right
               (consult-jj-git--run git-dir "remote" "get-url" "--push" "--" remote)))
         (consult-jj--commit-modified-root root))
    ;; Pushing by URL leaves the tracking ref intact until jj can untrack
    ;; it.  A rejected lease leaves both the local bookmark and tracking intact.
    (consult-jj-git--run git-dir "push" "--no-follow-tags"
                         (concat "--force-with-lease=" ref ":" oid) "--" url (concat ":" ref))
    (unwind-protect
        (let ((branch-pattern (consult-jj-jj--exact-pattern name))
              (remote-pattern (consult-jj-jj--exact-pattern remote)))
          (when (consult-jj-bookmark-tracked-p bookmark)
            (consult-jj-jj--run root "bookmark" "untrack" branch-pattern "--remote" remote-pattern))
          (consult-jj-jj--run root "--config" "git.abandon-unreachable-commits=false"
                              "git" "fetch" "--remote" remote-pattern "--branch" branch-pattern))
      (run-hooks 'consult-jj-commit-modified-hook 'consult-jj-git-remote-modified-hook))))

(defun consult-jj-git--run (git-dir &rest args)
  "Run Git with ARGS against GIT-DIR and return its output."
  (with-temp-buffer
    (unless (equal 0 (apply #'process-file "git" nil t nil "--git-dir" git-dir args))
      (user-error "Consult-jj: git failed: %s" (string-trim (buffer-string))))
    (buffer-string)))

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
