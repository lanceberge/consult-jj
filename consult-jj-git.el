;;; consult-jj-git.el --- Git remote commands for consult-jj -*- lexical-binding: t; -*-

;; Author: Lance Bergeron
;; Keywords: vc, tools, convenience
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:

;; Provide commands for cloning, fetching, and pushing Git remotes through
;; Jujutsu.

;;; Code:

(require 'subr-x)
(require 'consult-jj-core)
(require 'consult-jj-jj)
(require 'consult-jj-git-remote)

(autoload 'consult-jj-bookmark-set "consult-jj" nil t)
(autoload 'consult-jj-commit-describe "consult-jj" nil t)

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
(defun consult-jj-git-clone (&optional url parent-directory)
  "Clone Git repository URL under PARENT-DIRECTORY using Jujutsu.
Interactively, offer to use a recognized Git URL from the system clipboard,
then prompt for an existing parent directory."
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
  "Fetch Git remotes for the current Jujutsu repository."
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
  "Push a local bookmark on COMMIT, or push defaults when COMMIT is nil.
When COMMIT has no local bookmark, offer to set one before pushing."
  (interactive)
  (let* ((root (consult-jj--root))
         (remote (and (consult-jj-git-remote-p target) target))
         (bookmark (and target (not remote)
                        (consult-jj-git--push-bookmark target root))))
    (when (or remote bookmark (null target))
      (apply #'consult-jj-jj--run root "git" "push"
             (cond (remote (list (concat "--remote=" (consult-jj-git-remote-name remote))))
                   (bookmark (list "-b" bookmark))))
      (consult-jj-git-remote--changed root)
      (message "Pushed to remote"))))

(defun consult-jj-git--push-bookmark (commit root)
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
