;;; consult-jj.el --- Browse Jujutsu changes with Consult -*- lexical-binding: t; -*-

;; Author: Lance Bergeron
;; URL: https://github.com/lanceberge/consult-jj
;; Keywords: vc, tools, convenience
;; Package-Requires: ((emacs "28.1") (consult "2.0") (transient "0.3.0"))
;; Version: 0.1.0

;;; Commentary:

;; Browse Jujutsu revisions, history, diffs, conflicts, bookmarks, and
;; workspaces with Consult.  Edit commits and resolve conflicts from Emacs.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'diff-mode)
(require 'consult)
(require 'transient)

(defgroup consult-jj nil
  "Browse Jujutsu changes with Consult."
  :group 'tools
  :prefix "consult-jj-")

(defcustom consult-jj-modified-files-preview-style 'diff
  "Preview style used by `consult-jj-modified-files'.
The `diff' style shows all modified hunks in the selected file.  The `file'
style visits the selected worktree file temporarily.  The `none' style
disables preview."
  :type '(choice (const :tag "Diff" diff)
                 (const :tag "Visit" visit)
                 (const :tag "None" none))
  :group 'consult-jj)

(defcustom consult-jj-modified-hunks-preview-style 'diff
  "Preview style used by `consult-jj-modified-hunks'.
The `diff' style shows the selected modified hunk.  The `file' style visits
the hunk's worktree location temporarily.  The `none' style disables preview."
  :type '(choice (const :tag "Diff" diff)
                 (const :tag "Visit" visit)
                 (const :tag "None" none))
  :group 'consult-jj)

(defcustom consult-jj-find-file-command #'project-find-file
  "Command that visits a file or returns its name or buffer."
  :type 'function
  :group 'consult-jj)

(defcustom consult-jj-view-file-buffer-name "*consult-jj-revision-file*"
  "Name of the reusable buffer used for revision file views."
  :type 'string
  :group 'consult-jj)

(defcustom consult-jj-commit-abandon-confirm t
  "Whether to ask for confirmation before abandoning a commit."
  :type 'boolean
  :group 'consult-jj)

(defcustom consult-jj-commit-revert-confirm t
  "Whether to confirm the selected commits and destination before reverting."
  :type 'boolean
  :group 'consult-jj)

(defcustom consult-jj-commit-squash-description-style 'prompt
  "How `consult-jj-commit-squash' chooses the destination description."
  :type '(choice (const :tag "Prompt for ambiguous descriptions" prompt)
                 (const :tag "Combine descriptions" combined)
                 (const :tag "Use destination description" use-destination-description)
                 (const :tag "Edit combined description" edit))
  :group 'consult-jj)

(defcustom consult-jj-squash-immutable-policy 'prompt
  "How `consult-jj-squash' handles an immutable commit.
The value `prompt' requests confirmation, `ignore' allows the rewrite without
confirmation, and `refuse' cancels the squash without confirmation."
  :type '(choice (const :tag "Prompt" prompt)
                 (const :tag "Ignore" ignore)
                 (const :tag "Refuse" refuse))
  :group 'consult-jj)

(defcustom consult-jj-restore-immutable-policy 'prompt
  "How `consult-jj-restore' handles an immutable source commit.
The value `prompt' requests confirmation, `ignore' allows the rewrite without
confirmation, and `refuse' cancels the Restore without confirmation."
  :type '(choice (const :tag "Prompt" prompt)
                 (const :tag "Ignore" ignore)
                 (const :tag "Refuse" refuse))
  :group 'consult-jj)

(defcustom consult-jj-split-immutable-policy 'prompt
  "How `consult-jj-split' handles an immutable source commit.
The value `prompt' requests confirmation, `ignore' allows the rewrite without
confirmation, and `refuse' cancels the Split without confirmation."
  :type '(choice (const :tag "Prompt" prompt)
                 (const :tag "Ignore" ignore)
                 (const :tag "Refuse" refuse))
  :group 'consult-jj)

(defcustom consult-jj-edit-immutable-policy 'prompt
  "How `consult-jj-edit' handles an immutable revision.
The value `prompt' requests confirmation, `ignore' allows the edit without
confirmation, and `refuse' cancels it without confirmation."
  :type '(choice (const :tag "Prompt" prompt)
                 (const :tag "Ignore" ignore)
                 (const :tag "Refuse" refuse))
  :group 'consult-jj)

(defcustom consult-jj-description-function nil
  "Function used to transform a commit description before a mutation.
The function receives the entered or supplied description.  When this option
is nil, or when the function returns nil, the description is unchanged."
  :type '(choice (const :tag "Unchanged" nil) function)
  :group 'consult-jj)

(defcustom consult-jj-description-style 'prompt
  "Interaction used to edit a commit description.
The `prompt' style edits in the minibuffer.  The `commit' style uses a
dedicated consult-jj editing buffer."
  :type '(choice (const :tag "Minibuffer prompt" prompt)
                 (const :tag "Commit editing buffer" commit))
  :group 'consult-jj)

(defcustom consult-jj-description-buffer-name "*consult-jj-description*"
  "Name of the buffer used by the `commit' description style."
  :type 'string
  :group 'consult-jj)

(defcustom consult-jj-commit-modified-hook nil
  "Hook run after consult-jj successfully modifies commit history."
  :type 'hook
  :group 'consult-jj)

(defcustom consult-jj-candidate-session-refreshed-hook nil
  "Hook run after a live consult-jj session replaces its candidates.
The hook runs with no arguments in the session's minibuffer buffer.  Optional
integration extensions can use it to clear package-specific selection state."
  :type 'hook
  :group 'consult-jj)

(defconst consult-jj--diff-preview-buffer-name "*consult-jj-diff-preview*"
  "Base name of the temporary modified-change preview buffer.")

(defvar consult-jj--commit-modified-root nil
  "Repository root for the current commit-modification notification.")

(require 'consult-jj-core)
(require 'consult-jj-diff-display)
(require 'consult-jj-bookmark)
(require 'consult-jj-commit)
(require 'consult-jj-hunk)
(require 'consult-jj-modified-file)
(require 'consult-jj-jj)
(require 'consult-jj-rebase)
(require 'consult-jj-git)
(require 'consult-jj-session)
(require 'consult-jj-log)
(require 'consult-jj-conflict)
(require 'consult-jj-revset)
(require 'consult-jj-tag)
(require 'consult-jj-revision)
(autoload 'consult-jj-ediff "consult-jj-ediff" nil t)
(autoload 'consult-jj-ediff-file "consult-jj-ediff" nil t)
(require 'consult-jj-op-log)
(require 'consult-jj-evolog)
(require 'consult-jj-workspace)

;;;###autoload
(defun consult-jj-bookmark (&optional target)
  "Choose a bookmark and create a child commit at its target.
Interactively, browse all bookmarks.  A commit TARGET offers its attached
bookmarks first.  A Git remote TARGET limits the picker to that remote."
  (interactive)
  (let* ((root (consult-jj--root))
         (default-directory root)
         (selected (if (consult-jj-commit-p target)
                       (or (consult-jj-bookmark--choose-attached target "Jujutsu bookmarks: ")
                           (consult-jj--browse-bookmarks root nil))
                     (consult-jj--browse-bookmarks root target))))
    (when selected (consult-jj-new-onto (list selected) nil nil root)))
  nil)

(defun consult-jj--browse-bookmarks (root remote)
  "Read a refreshable bookmark under ROOT, optionally restricted to REMOTE."
  (let ((name (and remote (consult-jj-git-remote-name remote)))
        (bookmarks (if remote (consult-jj-git-remote-bookmarks remote)
                     (consult-jj-bookmark--collect root))))
    (if bookmarks
        (consult-jj--read-bookmark bookmarks (and name (format "Bookmarks on %s: " name))
                                   root nil name)
      (if name (message "No bookmarks known locally for %s" name)
        (message "No Jujutsu bookmarks found."))
      nil)))

;;;###autoload
(defun consult-jj-bookmark-move (&optional source destination)
  "Move the local bookmark named by SOURCE to commit DESTINATION.
Interactively, choose the bookmark, then choose its destination commit.
SOURCE can be a local bookmark, a remote bookmark, or a commit with
bookmarks.  If a remote bookmark has no local counterpart, ask to track it."
  (interactive)
  (let* ((root (file-name-as-directory (expand-file-name (consult-jj--root))))
         (default-directory root)
         (prompt "Bookmark to move: ")
         (given (if (consult-jj-commit-p source)
                    (consult-jj-bookmark--choose-attached source prompt)
                  source))
         (bookmarks
          (unless given
            (consult-jj-bookmark--collect root)))
         (source (or given (consult-jj-read-bookmark bookmarks prompt))))
    (when source
      (setq destination
            (or destination
                (consult-jj-read-commit
                 (funcall consult-jj-log-function root 'default)
                 "Move bookmark to: ")))
      (when destination
        (let ((track-p
               (and
                (consult-jj-bookmark-remote source)
                (not
                 (consult-jj--local-bookmark-named-p
                  (consult-jj-bookmark-name source)
                  (or bookmarks
                      (consult-jj-bookmark--collect root)))))))
          (when (or
                 (not track-p)
                 (y-or-n-p
                  (format "Track remote bookmark `%s'? "
                          (consult-jj-bookmark-revision source))))
            (consult-jj--move-bookmark
             source destination root track-p))))))
  nil)

;;;###autoload
(defun consult-jj-bookmark-set (&optional target name)
  "Set local bookmark NAME at TARGET.
TARGET is a structured bookmark, structured commit, or Jujutsu revision
string.  Interactively, choose a target and a bookmark name.  A universal
prefix uses the working-copy commit.  A nonnegative numeric prefix N uses
`@' followed by N minus signs.  That revset must identify one commit.
Return the bookmark name when it is set."
  (interactive
   (list
    (cond
     ((consp current-prefix-arg) "@")
     ((integerp current-prefix-arg)
      (concat "@" (make-string current-prefix-arg ?-))))))
  (let* ((root (file-name-as-directory (expand-file-name (consult-jj--root))))
         (default-directory root)
         (target (or target (consult-jj--read-bookmark-set-target root))))
    (when target
      (setq name (or name (consult-jj--read-bookmark-set-name target root)))
      (let ((consult-jj--commit-modified-root root))
        (consult-jj-jj--bookmark-set
         name (consult-jj--bookmark-set-revision target) root)
        (run-hooks 'consult-jj-commit-modified-hook)
        name))))

;;;###autoload
(defun consult-jj-bookmark-advance (&optional targets)
  "Advance eligible local bookmarks using Jujutsu configuration.
TARGETS may be commits, local bookmarks, or a list of them.  A list of
local bookmark names is also accepted.  When nil, leave eligibility and
destination to Jujutsu configuration."
  (interactive)
  (let* ((root (consult-jj--root))
         (names (if (and (listp targets) (cl-every #'stringp targets)) targets
                  (consult-jj-bookmark--local-target-names targets root "Advance bookmark: "))))
    (when (consult-jj-jj--bookmark-advance names root)
      (let ((consult-jj--commit-modified-root root))
        (run-hooks 'consult-jj-commit-modified-hook))))
  nil)

;;;###autoload
(defun consult-jj-bookmark-fetch (&optional targets)
  "Fetch the selected bookmarks from their remotes.
TARGETS may be a bookmark, a list of bookmarks, or one commit.  Choose
among the commit's bookmarks when it has several.  With no attached
bookmark or no target, prompt for a repository bookmark.
Local bookmarks use Jujutsu's configured fetch remotes.
Uses `consult-jj-bookmark-function' and `consult-jj-git-remote-modified-hook'."
  (interactive)
  (let* ((root (consult-jj--root))
         (default-directory root)
         (enable-recursive-minibuffers t)
         (prompt "Fetch bookmark: ")
         (selected (if (consult-jj-commit-p targets)
                       (consult-jj-bookmark--choose-attached targets prompt)
                     targets))
         (bookmarks (ensure-list
                     (or selected
                         (consult-jj-read-bookmark
                          (or (consult-jj-bookmark--collect root)
                              (user-error "No Jujutsu bookmarks found"))
                          prompt))))
         fetched)
    (dolist (bookmark bookmarks)
      (unless (consult-jj-bookmark-p bookmark)
        (user-error "Select one commit or a set of bookmarks"))
      (when (equal (consult-jj-bookmark-remote bookmark) "git")
        (user-error "%s is a local Git ref" (consult-jj-bookmark-revision bookmark))))
    (unwind-protect
        (pcase-dolist (`(,remote . ,refs) (seq-group-by #'consult-jj-bookmark-remote bookmarks))
          (let ((names (delete-dups (mapcar #'consult-jj-bookmark-name refs))))
            (apply #'consult-jj-jj--run root "git" "fetch"
                   (append (when remote (list "--remote" (consult-jj-jj--exact-pattern remote)))
                           (cl-loop for name in names
                                    append (list "--branch" (consult-jj-jj--exact-pattern name)))))
            (setq fetched t)))
      (when fetched (consult-jj-git-remote--changed root)))
    (when fetched (message "Fetched selected bookmarks"))))

;;;###autoload
(defun consult-jj-bookmark-push (&optional targets)
  "Push local bookmarks from TARGETS to Jujutsu's default push remote.
Accept commits, local bookmarks, or a list of them.  With no TARGETS,
prompt for one local bookmark."
  (interactive)
  (let* ((root (consult-jj--root))
         (names (consult-jj-bookmark--local-target-names
                 (or targets (consult-jj-read-bookmark (consult-jj-bookmark--collect-local root)
                                                       "Push bookmark: "))
                 root "Push bookmark: ")))
    (when (and names (cl-every (lambda (target) (consult-jj--bookmark-push-ready-p target root))
                               (ensure-list targets)))
      (apply #'consult-jj-jj--run root "git" "push"
             (cl-loop for name in names append (list "-b" (consult-jj-jj--exact-pattern name))))
      (consult-jj-git-remote--changed root)
      (message "Pushed to remote"))))

(defun consult-jj--bookmark-push-ready-p (target root)
  "Offer to describe TARGET in ROOT before pushing an attached local bookmark."
  (or (not (consult-jj-commit-p target))
      (not (string-blank-p (or (consult-jj-commit-description target) "")))
      (null (consult-jj-bookmark--local-refs-on-commit target))
      ;; Describing an earlier commit in the batch may have rewritten this one.
      (let* ((id (consult-jj-jj--resolve-single-revision (consult-jj--commit-id target) root t))
             (current (car (consult-jj-collect-commits root id))))
        (or (not (string-blank-p (consult-jj-commit-description current)))
            (not (string-blank-p (or (consult-jj-commit-describe current) "")))))))

;;;###autoload
(defun consult-jj-bookmark-delete (&optional target)
  "Delete a bookmark selected interactively or carried by TARGET.
TARGET can be a bookmark, its exact revision name, or a commit.  If several
bookmarks point to a commit, prompt for one.  Offer to delete the remote
copies carried by the selection.  A remote-qualified bookmark selects only
that remote copy."
  (interactive)
  (let* ((root (consult-jj--root))
         (default-directory root)
         (enable-recursive-minibuffers t)
         (attached (and (consult-jj-commit-p target)
                        (consult-jj-bookmark--choose-attached target "Delete bookmark: ")))
         (bookmark
          (cond
           ((consult-jj-bookmark-p target) target)
           ((consult-jj-commit-p target)
            (or attached (consult-jj--read-bookmark-to-delete root nil)))
           ((or (null target) (stringp target))
            (consult-jj--read-bookmark-to-delete root target))
           (t (user-error "Select a bookmark or commit")))))
    (when bookmark
      (if (consult-jj-bookmark-remote bookmark)
          (consult-jj--delete-remote-bookmark bookmark root)
        (let ((refs (consult-jj-bookmark-remote-refs bookmark)))
          (consult-jj--delete-bookmark
           bookmark (and refs
                         (y-or-n-p
                          (format "Also delete bookmark %s on %s? "
                                  (consult-jj-bookmark-name bookmark)
                                  (mapconcat #'consult-jj-bookmark-remote refs ", ")))
                         refs)
           attached root))))))

(defun consult-jj--read-bookmark-to-delete (root name)
  "Find bookmark NAME in ROOT, prompting when NAME is nil."
  (let ((bookmarks (or (consult-jj-bookmark--collect root)
                       (user-error "No Jujutsu bookmarks found"))))
    (if name
        (or (cl-find name bookmarks :key #'consult-jj-bookmark-revision :test #'equal)
            (user-error "Unknown bookmark %s" name))
      (consult-jj-read-bookmark bookmarks "Delete bookmark: "))))

(defun consult-jj--delete-bookmark (bookmark push-refs scoped root)
  "Delete BOOKMARK in ROOT and push its deletion to PUSH-REFS.
When SCOPED, other tracked copies can exist outside the selection.
Untrack those copies to preserve them through future pushes."
  (let ((name (consult-jj-jj--exact-pattern (consult-jj-bookmark-name bookmark)))
        (consult-jj--commit-modified-root root)
        changed pushed)
    (unwind-protect
        (progn
          (when (and scoped push-refs)
            (let ((keep (cons "git" (mapcar #'consult-jj-bookmark-remote push-refs))))
              (consult-jj-jj--run
               root "bookmark" "untrack" name "--remote"
               (concat "~(" (mapconcat #'consult-jj-jj--exact-pattern keep " | ") ")"))
              (setq changed t)))
          (dolist (ref push-refs)
            (unless (consult-jj-bookmark-tracked-p ref)
              (consult-jj-jj--run
               root "bookmark" "track" name "--remote"
               (consult-jj-jj--exact-pattern (consult-jj-bookmark-remote ref)))
              (setq changed t)))
          (consult-jj-jj--run root "bookmark" (if push-refs "delete" "forget") name)
          (setq changed t)
          (dolist (ref push-refs)
            (consult-jj-jj--run root "git" "push" "--bookmark" name
                                (concat "--remote=" (consult-jj-bookmark-remote ref)))
            (setq pushed t)))
      (when changed (run-hooks 'consult-jj-commit-modified-hook))
      (when pushed (run-hooks 'consult-jj-git-remote-modified-hook)))))

(defun consult-jj--delete-remote-bookmark (bookmark root)
  "Delete only the remote BOOKMARK in ROOT."
  (let ((remote (consult-jj-bookmark-remote bookmark))
        (revision (consult-jj-bookmark-revision bookmark)))
    (when (equal remote "git")
      (user-error "%s is a local Git ref" revision))
    (when (consult-jj-bookmark-absent-p bookmark)
      (user-error "%s is already absent from the remote" revision))
    (when (y-or-n-p (format "Delete remote bookmark %s? " revision))
      (consult-jj-git--delete-remote-bookmark bookmark root))))

(defun consult-jj-read-bookmark (bookmarks &optional prompt default)
  "Read and return one structured bookmark from BOOKMARKS, or nil.
PROMPT defaults to `Jujutsu bookmarks: '.  DEFAULT, when non-nil, is the
bookmark offered as the default candidate."
  (consult-jj--read-bookmark bookmarks prompt nil default))

(defun consult-jj--read-bookmark
    (bookmarks prompt &optional live-root default remote)
  "Read one of BOOKMARKS using PROMPT, or return nil.
With LIVE-ROOT, refresh the list there.  With REMOTE, only include bookmarks
from that remote when refreshing.
DEFAULT, when non-nil, is the bookmark offered as the default candidate."
  (let* ((candidates (consult-jj--bookmark-candidates bookmarks))
         (default-candidate
          (and default
               (cl-find-if
                (lambda (candidate)
                  (equal
                   (consult-jj-bookmark-revision
                    (get-text-property 0 'consult-jj-bookmark candidate))
                   (consult-jj-bookmark-revision default)))
                candidates))))
    (when candidates
      (consult-jj-bookmark--prompt
       (if live-root
           (consult-jj--live-candidate-collection
            candidates live-root 'bookmark nil
            #'consult-jj--collect-session-bookmarks
            (if remote
                (lambda (fresh root)
                  (consult-jj--present-session-bookmarks
                   (seq-filter (lambda (bookmark)
                                 (equal remote (consult-jj-bookmark-remote bookmark)))
                               fresh)
                   root))
              #'consult-jj--present-session-bookmarks))
         candidates)
       prompt
       :require-match t
       :lookup #'consult-jj--lookup-bookmark
       :default default-candidate))))

;;;###autoload
(defun consult-jj-commit-duplicate
    (&optional source destination placement root)
  "Duplicate SOURCE, preserving its existing parents by default.
SOURCE and DESTINATION may be structured commit candidates or revision
strings.  When DESTINATION is non-nil and PLACEMENT is nil, duplicate onto
DESTINATION.  PLACEMENT may instead be `onto', `after', or `before'.

Interactively, read SOURCE and duplicate it without a placement override.  With
a prefix argument, read SOURCE and display the shared placement transient; the
selected placement command then reads DESTINATION.  ROOT is the repository
root."
  (interactive
   (list nil nil (and current-prefix-arg 'choose)))
  (setq root (or root (consult-jj--root)))
  (let ((default-directory root))
    (setq source
          (or source
              (consult-jj-read-commit
               (funcall consult-jj-log-function root 'default)
               "Commit to duplicate: "))))
  (when source
    (cond
     ((eq placement 'choose)
      (consult-jj--placement
       #'consult-jj--duplicate-at-placement
       (list source destination root)))
     ((or destination placement)
      (consult-jj--duplicate-at-placement
       (or placement 'onto) source destination root))
     (t
      (consult-jj--perform-duplicate source nil nil root))))
  nil)

;;;###autoload
(defun consult-jj-commit-duplicate-onto
    (&optional source destination root)
  "Duplicate SOURCE onto DESTINATION under ROOT.
Read either omitted commit from the structured Jujutsu log."
  (interactive)
  (consult-jj--duplicate-with-placement
   source destination 'onto root))

;;;###autoload
(defun consult-jj-commit-duplicate-after
    (&optional source destination root)
  "Duplicate SOURCE after DESTINATION under ROOT.
Read either omitted commit from the structured Jujutsu log."
  (interactive)
  (consult-jj--duplicate-with-placement
   source destination 'after root))

;;;###autoload
(defun consult-jj-commit-duplicate-before
    (&optional source destination root)
  "Duplicate SOURCE before DESTINATION under ROOT.
Read either omitted commit from the structured Jujutsu log."
  (interactive)
  (consult-jj--duplicate-with-placement
   source destination 'before root))

;;;###autoload
(defun consult-jj-commit-abandon (&optional commit confirmed root)
  "Abandon one COMMIT and rebase its descendants.
Interactively, select a commit and confirm if
`consult-jj-commit-abandon-confirm' is enabled.
COMMIT can be a commit candidate or a revset that resolves to one commit.
With CONFIRMED, skip confirmation.  ROOT defaults to the current repository."
  (interactive)
  (setq root (or root (consult-jj--root)))
  (let ((default-directory root))
    (setq commit
          (or commit
              (consult-jj-read-commit
               (funcall consult-jj-log-function root 'default)
               "Commit to abandon: "))))
  (when commit
    (let ((commit-id
           (consult-jj-jj--resolve-single-revision
            (consult-jj--commit-id commit) root)))
      (when (or confirmed
                (null consult-jj-commit-abandon-confirm)
                (y-or-n-p (format "Abandon commit %s? " commit-id)))
        (setq root (file-name-as-directory (expand-file-name root)))
        (let ((consult-jj--commit-modified-root root))
          (consult-jj--complete-abandon commit-id root)))))
  nil)

;;;###autoload
(defun consult-jj-commit-revert (&optional sources destination root)
  "Create new commits reversing SOURCES on top of DESTINATION in ROOT.
SOURCES accepts one commit or revision string, or a list of them.
Interactively, read one source.  DESTINATION defaults to `@'; a prefix
argument reads another revision.  Supplying both arguments skips prompts.
See `consult-jj-commit-revert-confirm' and `consult-jj-commit-modified-hook'."
  (interactive)
  (let* ((root (file-name-as-directory (expand-file-name (or root (consult-jj--root)))))
         (default-directory root)
         (enable-recursive-minibuffers t)
         (confirm (and consult-jj-commit-revert-confirm
                       (not (and sources destination)))))
    (when-let* ((sources (or sources
                             (consult-jj-read-commit
                              (funcall consult-jj-log-function root 'default)
                              "Commit to revert: ")))
                (revisions (mapcar #'consult-jj--commit-id (ensure-list sources)))
                (destination (or destination
                                 (if current-prefix-arg
                                     (consult-jj-read-revision "Revert onto: " root)
                                   "@")))
                (onto (consult-jj--revision-id destination)))
      (when (or (not confirm)
                (y-or-n-p
                 (if (cdr revisions)
                     (format "Revert %d commits? " (length revisions))
                   (format "Revert commit %s? " (car revisions)))))
        (let ((output (apply #'consult-jj-jj--run root "revert" "--onto" onto
                             (cl-loop for rev in revisions
                                      append (list "--revision" rev)))))
          (unless (string-match-p "^No revisions to revert\\.$" output)
            (let ((consult-jj--commit-modified-root root))
              (run-hooks 'consult-jj-commit-modified-hook)))
          (message "%s" (string-trim output))))))
  nil)

;;;###autoload
(defun consult-jj-edit (&optional revision)
  "Make REVISION the working-copy commit.
REVISION may be a commit, bookmark, tag, or revset string.
Interactively, prompt for a revision.  The option
`consult-jj-edit-immutable-policy' controls editing immutable commits."
  (interactive)
  (let* ((root (file-name-as-directory (expand-file-name (consult-jj--root))))
         (default-directory root)
         (revision (or revision
                       (consult-jj-read-revision
                        "Revision to edit: " root))))
    (when revision
      (let* ((revision-id (consult-jj--revision-id revision))
             (immutable
              (consult-jj-jj--revision-immutable-p revision-id root))
             (ignore-immutable
              (and immutable
                   (or (eq consult-jj-edit-immutable-policy 'ignore)
                       (and (eq consult-jj-edit-immutable-policy 'prompt)
                            (consult-jj--confirm-ignore-immutable))))))
        (when (or (not immutable) ignore-immutable)
          (let ((consult-jj--commit-modified-root root))
            (apply #'consult-jj-jj--run root
                   (append (when ignore-immutable '("--ignore-immutable"))
                           (list "edit" revision-id)))
            (run-hooks 'consult-jj-commit-modified-hook)))))
    nil))

;;;###autoload
(defun consult-jj-commit-describe (&optional commit description)
  "Replace COMMIT's description with DESCRIPTION.
Interactively, choose a commit and edit its existing description.
COMMIT can be a commit candidate or revision string.  A supplied DESCRIPTION
skips the editor.  An immutable commit requires confirmation before editing."
  (interactive)
  (let* ((root (consult-jj--root))
         (default-directory root)
         (commit (or commit
                     (consult-jj-read-commit
                      (funcall consult-jj-log-function root 'default)
                      "Commit to describe: ")))
         (immutable (and commit
                         (if (consult-jj-commit-p commit)
                             (consult-jj-commit-immutable-p commit)
                           (consult-jj-jj--revision-immutable-p commit root)))))
    (when (and commit (or (not immutable) (consult-jj--confirm-ignore-immutable)))
      (let* ((current-description
              (consult-jj--commit-description commit root))
             (entered-description
              (or description
                  (consult-jj--read-description current-description)))
             (final-description
              (and
               (stringp entered-description)
               (or (and consult-jj-description-function
                        (funcall consult-jj-description-function
                                 entered-description))
                   entered-description))))
        (when (and (stringp final-description)
                   (not (equal final-description current-description)))
          (let ((consult-jj--commit-modified-root
                 (file-name-as-directory (expand-file-name root))))
            (consult-jj-jj--describe
             (consult-jj--commit-id commit) final-description root immutable)
            (run-hooks 'consult-jj-commit-modified-hook)
            final-description))))))

(defun consult-jj--read-description (initial)
  "Read a commit description initialized with INITIAL, or return nil."
  (pcase consult-jj-description-style
    ('prompt (read-from-minibuffer "Description: " initial))
    ('commit (consult-jj--edit-description initial))
    (style
     (user-error "consult-jj: Invalid description style `%s'" style))))

(defun consult-jj--complete-abandon (commit-id root)
  "Abandon COMMIT-ID under ROOT, asking before an immutable rewrite."
  (let ((result (consult-jj-jj--abandon commit-id root)))
    (when (and (eq result 'immutable)
               (consult-jj--confirm-ignore-immutable))
      (setq result (consult-jj-jj--abandon commit-id root t)))
    (unless (eq result 'immutable)
      (run-hooks 'consult-jj-commit-modified-hook))))

(defvar consult-jj-description-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'consult-jj-description-finish)
    (define-key map (kbd "C-c C-k") #'consult-jj-description-cancel)
    map)
  "Keymap for `consult-jj-description-mode'.")

(define-derived-mode consult-jj-description-mode text-mode
  "Consult-JJ-Description"
  "Major mode for editing a Jujutsu commit description."
  (setq-local header-line-format
              (substitute-command-keys
               "Finish with \\[consult-jj-description-finish]; \
cancel with \\[consult-jj-description-cancel]")))

(defvar-local consult-jj--description-finished-p nil
  "Non-nil after finishing the current description edit.")

(defun consult-jj-description-finish ()
  "Finish the current consult-jj commit-description edit."
  (interactive)
  (unless (derived-mode-p 'consult-jj-description-mode)
    (user-error "Not editing a consult-jj commit description"))
  (setq consult-jj--description-finished-p t)
  (exit-recursive-edit))

(defun consult-jj-description-cancel ()
  "Cancel the current consult-jj commit-description edit."
  (interactive)
  (unless (derived-mode-p 'consult-jj-description-mode)
    (user-error "Not editing a consult-jj commit description"))
  (abort-recursive-edit))

(defun consult-jj--edit-description (initial)
  "Edit a commit description initialized with INITIAL, or return nil."
  (let ((buffer (generate-new-buffer consult-jj-description-buffer-name))
        (configuration (current-window-configuration))
        result)
    (unwind-protect
        (condition-case nil
            (progn
              (with-current-buffer buffer
                (let ((inhibit-read-only t))
                  (erase-buffer)
                  (insert initial))
                (consult-jj-description-mode)
                (goto-char (point-min)))
              (pop-to-buffer buffer)
              (recursive-edit)
              (with-current-buffer buffer
                (when consult-jj--description-finished-p
                  (setq result (buffer-substring-no-properties
                                (point-min) (point-max))))))
          (quit nil))
      (set-window-configuration configuration)
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (set-buffer-modified-p nil))
        (kill-buffer buffer)))
    result))

;;;###autoload
(defun consult-jj-new-dwim (&optional targets description no-edit root)
  "Create a new commit on `@' or choose placement relative to TARGETS.
Interactively, create a child of `@'.  With a prefix, read DESCRIPTION first.
Pass revision TARGETS to `consult-jj-new' to choose placement.
With NO-EDIT, leave the working-copy commit in place.
ROOT defaults to the current repository."
  (interactive
   (list nil (when current-prefix-arg
               (read-string "Description: " ""))))
  (if targets
      (consult-jj-new targets description no-edit root)
    (consult-jj-new-onto (list "@") description no-edit root)))

;;;###autoload
(defun consult-jj-new (&optional targets description no-edit root)
  "Create an empty commit before, after, or on top of TARGETS.
Interactively, choose one revision, then choose where to put the new commit.
With a prefix, read DESCRIPTION first.  TARGETS can be a list of commits,
bookmarks, tags, or revision strings.  With NO-EDIT, keep the current
working-copy commit.  ROOT defaults to the current repository."
  (interactive
   (list nil (when current-prefix-arg
               (read-string "Description: " ""))))
  (when (and targets (not (proper-list-p targets)))
    (user-error "consult-jj: New targets must be a non-empty list"))
  (setq root (or root (consult-jj--root)))
  (let ((default-directory root))
    (unless targets
      (when-let* ((target
                   (consult-jj-read-revision "New commit target: " root)))
        (setq targets (list target)))))
  (when targets
    (consult-jj--placement
     #'consult-jj--new-at-placement
     (list targets description no-edit root)))
  nil)

;;;###autoload
(defun consult-jj-new-after (&optional targets description no-edit root)
  "Insert a new empty commit after TARGETS.
Interactively, choose a revision.  With a prefix, read DESCRIPTION first.
With NO-EDIT, keep the current working-copy commit.
See `consult-jj-new' for accepted TARGETS and the default ROOT."
  (interactive
   (list nil (when current-prefix-arg
               (read-string "Description: " ""))))
  (consult-jj--new-with-placement
   targets 'after description no-edit root))

;;;###autoload
(defun consult-jj-new-before (&optional targets description no-edit root)
  "Insert a new empty commit before TARGETS.
Interactively, choose a revision.  With a prefix, read DESCRIPTION first.
With NO-EDIT, keep the current working-copy commit.
See `consult-jj-new' for accepted TARGETS and the default ROOT."
  (interactive
   (list nil (when current-prefix-arg
               (read-string "Description: " ""))))
  (consult-jj--new-with-placement
   targets 'before description no-edit root))

;;;###autoload
(defun consult-jj-new-onto (&optional targets description no-edit root)
  "Create an empty commit with TARGETS as its parents.
Interactively, choose a revision.  With a prefix, read DESCRIPTION first.
With NO-EDIT, keep the current working-copy commit.
See `consult-jj-new' for accepted TARGETS and the default ROOT."
  (interactive
   (list nil (when current-prefix-arg
               (read-string "Description: " ""))))
  (consult-jj--new-with-placement
   targets 'onto description no-edit root))

(defvar consult-jj-merge-minibuffer-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "M-RET") #'consult-jj-merge-finish)
    map))

(define-minor-mode consult-jj-merge-minibuffer-mode
  "Enable the finish binding while selecting additional merge parents."
  :keymap consult-jj-merge-minibuffer-mode-map)

;;;###autoload
(defun consult-jj-merge (&optional targets multiple root)
  "Create a merge by running jj new on TARGETS in ROOT.
Interactively, prompt for two revisions.  When MULTIPLE is non-nil,
keep prompting for parents until you invoke
`consult-jj-merge-finish' (bound to M-RET in the minibuffer).

From `embark-act', prompt for a second revision.  From `embark-act-all'
with two or more revisions, create a new commit on top of all of them."
  (interactive (list nil current-prefix-arg))
  (unless (proper-list-p targets)
    (user-error "consult-jj: Merge targets must be a list of revisions"))
  (setq root (or root (consult-jj--root)))
  (unless (cdr targets)
    (let ((enable-recursive-minibuffers t))
      (setq targets (consult-jj--read-merge-parents (car targets) multiple root))))
  (when targets
    (consult-jj-new-onto targets nil nil root)))

(defun consult-jj-merge-finish ()
  "Accept the current merge parent and finish selecting parents."
  (interactive)
  (unless consult-jj-merge-minibuffer-mode
    (user-error "No merge parent selection in progress"))
  (call-interactively
   (let ((consult-jj-merge-minibuffer-mode nil))
     (key-binding (kbd "RET")))))

(defun consult-jj--read-merge-parents (first multiple root)
  "Read merge parents in ROOT, starting with FIRST when provided.
When MULTIPLE is non-nil, keep reading until the user finishes."
  (when-let* ((first (or first
                         (consult-jj-read-revision "First merge parent: " root))))
    (if (not multiple)
        (when-let* ((second
                     (consult-jj-read-revision "Second merge parent: " root)))
          (list first second))
      (let ((parents (list first))
            (prompt (substitute-command-keys
                     (concat "\\<consult-jj-merge-minibuffer-mode-map>"
                             "Next merge parent (\\[consult-jj-merge-finish] to finish): ")))
            finished)
        (cl-loop
         for parent = (minibuffer-with-setup-hook
                          (lambda ()
                            (consult-jj-merge-minibuffer-mode 1)
                            (add-hook
                             'minibuffer-exit-hook
                             (lambda ()
                               (setq finished (eq this-command #'consult-jj-merge-finish)))
                             nil t))
                        (consult-jj-read-revision prompt root))
         while parent do (push parent parents)
         when finished return (nreverse parents))))))

;;;###autoload
(defun consult-jj-rebase (&optional source destination root selection arrangement)
  "Rebase SOURCE before, after, or onto DESTINATION.
Interactively, choose both revisions, choose whether to include the source's
descendants, then choose placement.  A universal prefix includes descendants.
Either revision may be a commit, bookmark, tag, or revision string.  SOURCE
may also be a list of commit candidates.  For one source, SELECTION is
`source' to include descendants or `revision' for just the commit.  For
several source commits, ARRANGEMENT is `stack' to chain them or
`each' to move each separately.  With nil, choose an arrangement in the menu.
ROOT defaults to the current repository."
  (interactive
   (list nil nil nil
         (and (equal current-prefix-arg '(4)) 'source)))
  (consult-jj--validate-rebase-selection selection)
  (when-let* ((targets
               (consult-jj--read-rebase-targets
                source destination root "Rebase destination: ")))
    (if (consult-jj--multiple-rebase-sources-p (car targets))
        (apply #'consult-jj--choose-rebase-arrangement
               (append targets (list nil arrangement)))
      (apply (if selection
                 #'consult-jj--open-rebase-placement
               #'consult-jj--rebase-selection)
             (append targets (list selection)))))
  nil)

;;;###autoload
(defun consult-jj-rebase-onto (&optional source destination root selection arrangement)
  "Rebase SOURCE onto DESTINATION.
Interactively, choose both revisions and whether to include descendants.
A universal prefix includes descendants.  See `consult-jj-rebase' for
target types and the ROOT, SELECTION, and ARRANGEMENT arguments."
  (interactive
   (or (consult-jj--transient-scope)
       (list nil nil nil
             (and (equal current-prefix-arg '(4)) 'source))))
  (consult-jj--rebase-with-placement
   source destination 'onto root selection arrangement))

;;;###autoload
(defun consult-jj-rebase-after (&optional source destination root selection arrangement)
  "Insert SOURCE after DESTINATION by rebasing.
Interactively, choose both revisions and whether to include descendants.
A universal prefix includes descendants.  See `consult-jj-rebase' for
target types and the ROOT, SELECTION, and ARRANGEMENT arguments."
  (interactive
   (or (consult-jj--transient-scope)
       (list nil nil nil
             (and (equal current-prefix-arg '(4)) 'source))))
  (consult-jj--rebase-with-placement
   source destination 'after root selection arrangement))

;;;###autoload
(defun consult-jj-rebase-before (&optional source destination root selection arrangement)
  "Insert SOURCE before DESTINATION by rebasing.
Interactively, choose both revisions and whether to include descendants.
A universal prefix includes descendants.  See `consult-jj-rebase' for
target types and the ROOT, SELECTION, and ARRANGEMENT arguments."
  (interactive
   (or (consult-jj--transient-scope)
       (list nil nil nil
             (and (equal current-prefix-arg '(4)) 'source))))
  (consult-jj--rebase-with-placement
   source destination 'before root selection arrangement))

(transient-define-prefix consult-jj--rebase-arrangement
  (source destination root placement)
  "Choose the relationship between selected commits."
  ["Selected commits"
   ("s" "Stack selected commits" consult-jj--rebase-stack)
   ("e" "Rebase each onto destination" consult-jj--rebase-each)]
  (declare (interactive-only nil))
  (interactive (list nil nil nil nil))
  (transient-setup 'consult-jj--rebase-arrangement nil nil
                   :scope (list source destination root placement)))

(defun consult-jj--rebase-stack (source destination root placement)
  "Rebase SOURCE commits as a stack relative to DESTINATION in ROOT.
Use PLACEMENT to position the stack.
Interactively, take the arguments from the active rebase menu."
  (interactive (consult-jj--transient-scope))
  (consult-jj--continue-rebase
   source destination root placement 'revision 'stack))

(defun consult-jj--rebase-each (source destination root placement)
  "Rebase each SOURCE commit separately relative to DESTINATION in ROOT.
Use PLACEMENT to position each commit.
Interactively, take the arguments from the active rebase menu."
  (interactive (consult-jj--transient-scope))
  (consult-jj--continue-rebase
   source destination root placement 'revision 'each))

(transient-define-prefix consult-jj--rebase-selection
  (source destination root placement)
  "Choose which commits to rebase."
  ["Selection"
   ("s" "Commit and descendants" consult-jj--rebase-select-source)
   ("r" "Commit only" consult-jj--rebase-select-revision)]
  (declare (interactive-only nil))
  (interactive (list nil nil nil nil))
  (transient-setup 'consult-jj--rebase-selection nil nil
                   :scope (list source destination root placement)))

(defun consult-jj--rebase-select-source
    (source destination root placement)
  "Rebase SOURCE and its descendants relative to DESTINATION in ROOT.
Use PLACEMENT and the active rebase menu state when interactive."
  (interactive (consult-jj--transient-scope))
  (consult-jj--continue-rebase
   source destination root placement 'source))

(defun consult-jj--rebase-select-revision
    (source destination root placement)
  "Rebase only SOURCE relative to DESTINATION in ROOT.
Use PLACEMENT and the active rebase menu state when interactive."
  (interactive (consult-jj--transient-scope))
  (consult-jj--continue-rebase
   source destination root placement 'revision))

(transient-define-prefix consult-jj--placement (operation arguments)
  "Choose a placement and invoke OPERATION with ARGUMENTS."
  ["Placement"
   ("a" "After" consult-jj--place-after)
   ("b" "Before" consult-jj--place-before)
   ("o" "Onto" consult-jj--place-onto)]
  (declare (interactive-only nil))
  (interactive (list nil nil))
  (transient-setup 'consult-jj--placement nil nil
                   :scope (list operation arguments)))

(defun consult-jj--place-after (operation arguments)
  "Invoke OPERATION with `after' placement and ARGUMENTS."
  (interactive (consult-jj--transient-scope))
  (apply operation 'after arguments))

(defun consult-jj--place-before (operation arguments)
  "Invoke OPERATION with `before' placement and ARGUMENTS."
  (interactive (consult-jj--transient-scope))
  (apply operation 'before arguments))

(defun consult-jj--place-onto (operation arguments)
  "Invoke OPERATION with `onto' placement and ARGUMENTS."
  (interactive (consult-jj--transient-scope))
  (apply operation 'onto arguments))

;;;###autoload
(defun consult-jj-modified-files-in-commit (&optional commit initial-narrow)
  "Pick a modified file introduced by structured source COMMIT.
When COMMIT is nil, read one through the shared structured commit reader.
INITIAL-NARROW is the Consult narrow key to activate when the picker opens."
  (interactive)
  (let ((root (consult-jj--root)))
    (let ((default-directory root))
      (setq commit
            (or commit
                (consult-jj-read-commit
                 (funcall consult-jj-log-function root 'default)
                 "Source commit: "))))
    (when commit
      (consult-jj--browse-modified-files
       root (consult-jj--commit-id commit) initial-narrow))))

;;;###autoload
(defun consult-jj-modified-files (&optional initial-narrow)
  "Pick a modified file in the current project with Consult preview.
Type c SPC to show only conflicted files.  INITIAL-NARROW specifies a
Consult narrow key to activate when the picker opens.
Files come from the Jujutsu working-copy commit `@'.  With a universal prefix,
prompt for a source commit and browse the files introduced by that commit."
  (interactive)
  (if (equal current-prefix-arg '(4))
      (consult-jj-modified-files-in-commit nil initial-narrow)
    (consult-jj--browse-modified-files (consult-jj--root) "@" initial-narrow)))

(defun consult-jj--browse-modified-files (root source-rev &optional initial-narrow)
  "Visit a file modified by SOURCE-REV under ROOT with INITIAL-NARROW active."
  (when-let* ((selected (consult-jj--read-modified-file root source-rev initial-narrow))
              (path (consult-jj--modified-file-path selected))
              (revision (consult-jj-modified-file-source-rev selected)))
    (let ((default-directory root))
      (if (equal revision "@")
          (find-file (expand-file-name path root))
        (consult-jj-show-file-in-revision revision path)))))

(defun consult-jj--read-modified-file (root source-rev &optional initial-narrow)
  "Read a structured file modified by SOURCE-REV under ROOT."
  (let* ((root (file-name-as-directory root))
         (default-directory root)
         (files
          (if (equal source-rev "@")
              (consult-jj-collect-modified-files root)
            (consult-jj-collect-modified-files root source-rev))))
    (if (null files)
        (progn (message "No modified files found.") nil)
      (let* ((groups
              (mapcar
               (lambda (file)
                 (cons
                  (expand-file-name
                   (or (consult-jj-modified-file-after-path file)
                       (consult-jj-modified-file-before-path file))
                   root)
                  (consult-jj-modified-file-hunks file)))
               files))
             (candidates
              (mapcar
               (lambda (file)
                 (consult-jj--modified-file-candidate file root))
               files)))
        (consult--read
         (consult-jj--live-candidate-collection
          candidates root 'modified-file nil
          #'consult-jj--collect-session-modified-files
          #'consult-jj--present-session-files
          source-rev
          (unless (equal source-rev "@") #'consult-jj--live-file-source))
         :prompt "Modified files: "
         :async-wrap #'consult-jj--async-wrap
         :category 'consult-jj-modified-file
         :require-match t
         :sort nil
         :narrow '(:keys ((?c . "Conflicted"))
                         :predicate consult-jj--conflicted-file-candidate-p)
         :initial-narrow initial-narrow
         :lookup #'consult-jj--lookup-modified-file
         :state
         (consult-jj--modified-file-preview-state
          groups root source-rev)
         :history 'file-name-history)))))

;;;###autoload
(defun consult-jj-modified-hunks-in-commit (&optional commit)
  "Pick a modified hunk introduced by structured source COMMIT.
When COMMIT is nil, read one through the shared structured commit reader."
  (interactive)
  (let ((root (consult-jj--root)))
    (let ((default-directory root))
      (setq commit
            (or commit
                (consult-jj-read-commit
                 (funcall consult-jj-log-function root 'default)
                 "Source commit: "))))
    (when commit
      (consult-jj--browse-modified-hunks
       root (consult-jj--commit-id commit)))))

;;;###autoload
(defun consult-jj-modified-hunks (&optional hunks)
  "Browse modified hunks with Consult preview.
Interactively, list hunks in the working-copy commit `@'.
With a universal prefix, choose a commit and list the hunks it introduced.
When HUNKS is supplied, browse those hunk candidates from one revision."
  (interactive)
  (when hunks
    (unless (and (cl-every #'consult-jj-hunk-p hunks)
                 (cl-every
                  (lambda (hunk)
                    (equal (consult-jj-hunk-source-rev hunk)
                           (consult-jj-hunk-source-rev (car hunks))))
                  hunks))
      (user-error "consult-jj: Hunk targets must share one source revision")))
  (if (and (null hunks) (equal current-prefix-arg '(4)))
      (consult-jj-modified-hunks-in-commit)
    (consult-jj--browse-modified-hunks
     (consult-jj--root)
     (if hunks (consult-jj-hunk-source-rev (car hunks)) "@")
     hunks)))

(defun consult-jj--browse-modified-hunks (root source-rev &optional selected-hunks)
  "Browse hunks modified by SOURCE-REV under ROOT."
  (let* ((root (file-name-as-directory root))
         (default-directory root)
         (hunks
          (or selected-hunks
              (if (equal source-rev "@")
                  (consult-jj-collect-hunks root)
                (consult-jj-collect-hunks root source-rev))))
         (paths (when selected-hunks
                  (mapcar #'consult-jj-hunk-preview-path selected-hunks)))
         (candidates (mapcar (lambda (hunk) (consult-jj--hunk-candidate hunk root))
                             hunks)))
    (cond
     ((null candidates)
      (message "No modified hunks found."))
     ((not (cl-some #'consult-jj-hunk-supported hunks))
      (message "No supported modified hunks found."))
     (t
      (when-let* ((selected
                   (consult--read
                    (consult-jj--live-candidate-collection
                     candidates root 'modified-hunk nil
                     #'consult-jj--collect-session-modified-files
                     (lambda (files root)
                       (setq candidates
                             (consult-jj--present-session-hunks
                              (if paths
                                  (cl-remove-if-not
                                   (lambda (file)
                                     (member (consult-jj--modified-file-path file)
                                             paths))
                                   files)
                                files)
                              root)))
                     source-rev
                     (unless (equal source-rev "@") #'consult-jj--live-file-source))
                    :prompt "Modified hunks: "
                    :async-wrap #'consult-jj--async-wrap
                    :category 'consult-jj-modified-hunk
                    :require-match t
                    :sort nil
                    :lookup #'consult-jj--lookup-hunk
                    :history '(:input consult--line-history)
                    :state
                    (consult-jj--modified-hunk-preview-state
                     (lambda () candidates) root source-rev))))
        (consult-jj-visit-hunk selected root))))))

;;;###autoload
(defun consult-jj-view-diff-in-revision (&optional revision file)
  "Display the patch for FILE introduced by REVISION.
Interactively, choose a revision, then choose among the files it modified.
REVISION can be a commit, bookmark, tag, or revision string.  FILE is a path."
  (interactive)
  (let* ((root (consult-jj--root))
         (default-directory root))
    (setq revision
          (or revision (consult-jj-read-revision "Revision: " root)))
    (when revision
      (setq revision (consult-jj--revision-id revision))
      (let ((hunks (if file
                       (consult-jj-diff--read-hunks
                        root nil revision (consult-jj-jj--exact-filesets (list file) root))
                     (when-let* ((selected (consult-jj--read-modified-file root revision)))
                       (consult-jj-modified-file-hunks selected)))))
        (cond (hunks (consult-jj-diff--display-hunks hunks root))
              (file (message "No change found for `%s' at revision `%s'." file revision)
                    nil))))))

;;;###autoload
(defun consult-jj-view-file-in-revision (&optional revision file root)
  "Display FILE's complete contents at REVISION in a read-only buffer.
Interactively, choose a revision, then a path from that revision's tree.
REVISION can be a commit, bookmark, tag, or revision string.
ROOT defaults to the current repository."
  (interactive)
  (let* ((root (or root (consult-jj--root)))
         (default-directory root))
    (when-let* ((revision (or revision (consult-jj-read-revision "Revision: " root)))
                (source (consult-jj--revision-id revision))
                (file (or file (consult-jj--read-file-at-revision source root))))
      (let ((buffer (consult-jj--revision-file-buffer
                     source file root consult-jj-view-file-buffer-name)))
        (display-buffer buffer)
        buffer))))

;;;###autoload
(defalias 'consult-jj-show-file-in-revision #'consult-jj-view-file-in-revision)

;;;###autoload
(defun consult-jj-restore-file-from-revision (&optional revision files root)
  "Restore FILES in the working copy from REVISION.
Interactively, choose a revision and then one file from its tree.
FILES can be a path or a list of paths in the project at ROOT.
ROOT defaults to the current project.  See `consult-jj-commit-modified-hook'."
  (interactive)
  (let* ((root (or root (consult-jj--root)))
         (default-directory root))
    (when-let* ((revision (or revision (consult-jj-read-revision "Restore from: " root)))
                (source (consult-jj--revision-id revision))
                (files (or files (consult-jj--read-file-at-revision source root))))
      (apply #'consult-jj-jj--run root "restore" "--from" source "--into" "@" "--"
             (mapcar #'consult-jj-jj--file-pattern (ensure-list files)))
      (let ((consult-jj--commit-modified-root root))
        (run-hooks 'consult-jj-commit-modified-hook)))))

;;;###autoload
(cl-defun consult-jj-restore (targets &key source-rev root)
  "Restore modified-file or modified-hunk TARGETS in Jujutsu.
TARGETS must be a homogeneous target set of structured modified files or
hunks.  Remove their introduced changes from SOURCE-REV, which defaults to
the working-copy commit `@'.  ROOT defaults through `consult-jj--root'.
`consult-jj-restore-immutable-policy' controls immutable source rewrites.
Interactively, restore all modified hunks in the current project."
  (interactive
   (let ((root (consult-jj--root)))
     (list (consult-jj-collect-hunks root) :source-rev "@" :root root)))
  (when (null targets)
    (user-error "consult-jj: Restore requires at least one target"))
  (unless (memq consult-jj-restore-immutable-policy '(prompt ignore refuse))
    (user-error "consult-jj: Invalid immutable policy `%s'"
                consult-jj-restore-immutable-policy))
  (let ((kind (consult-jj--modified-target-kind targets "Restore")))
    (setq source-rev (or source-rev "@"))
    (setq root
          (file-name-as-directory
           (expand-file-name (or root (consult-jj--root)))))
    (let ((default-directory root)
          (consult-jj--commit-modified-root root))
      (consult-jj--complete-restore
       (lambda ()
         (consult-jj--restore-targets targets kind source-rev root))
       (lambda ()
         (consult-jj--restore-targets targets kind source-rev root t)))))
  nil)

(defun consult-jj--read-squash-destination (root suggested)
  "Read a destination commit in ROOT, offering SUGGESTED as the default."
  (let* ((default-directory root)
         (commits (funcall consult-jj-log-function root 'default))
         (id (when suggested
               (consult-jj-jj--resolve-single-revision (consult-jj--commit-id suggested) root t)))
         (default (and id (cl-find id commits :key #'consult-jj-commit-commit-id :test #'equal))))
    (when (and id (null default))
      (setq default (car (consult-jj-collect-commits root id)))
      (when default (push default commits)))
    (consult-jj-read-commit commits "Squash destination: " default)))

;;;###autoload
(cl-defun consult-jj-squash
    (targets &key destination source-rev root)
  "Squash modified-file or modified-hunk TARGETS into a destination commit.
Interactively, squash all modified hunks in the working copy into its parent,
`@-'.  With a prefix argument, prompt for the destination commit.
From Lisp, always prompt.  An optional DESTINATION revset supplies the
default commit for the prompt.
SOURCE-REV names the commit that owns the selected changes and defaults to
`@'.  ROOT defaults through `consult-jj--root'.
If the destination has been rewritten, follow its unique visible successor.
`consult-jj-squash-immutable-policy' controls rewrites when either commit is
immutable."
  (interactive
   (let ((root (consult-jj--root)))
     (list (consult-jj-collect-hunks root) :root root)))
  (when (null targets)
    (user-error "consult-jj: Squash requires at least one target"))
  (unless (memq consult-jj-squash-immutable-policy '(prompt ignore refuse))
    (user-error "consult-jj: Invalid immutable policy `%s'"
                consult-jj-squash-immutable-policy))
  (let ((kind (consult-jj--modified-target-kind targets "Squash")))
    (setq source-rev (or source-rev "@"))
    (setq root
          (file-name-as-directory
           (expand-file-name (or root (consult-jj--root)))))
    (setq destination
          (if (and (called-interactively-p 'any) (null current-prefix-arg))
              "@-"
            (consult-jj--read-squash-destination root destination)))
    (when destination
      (let ((consult-jj--commit-modified-root root)
            (destination-id (consult-jj-jj--resolve-single-revision
                             (consult-jj--commit-id destination) root t)))
        (consult-jj--complete-squash
         destination
         (lambda ()
           (if (eq kind 'hunk)
               (consult-jj-jj--squash-hunks
                targets destination-id root nil source-rev)
             (consult-jj-jj--squash-files
              (mapcar #'consult-jj--modified-file-path targets)
              destination-id root nil source-rev)))
         (lambda ()
           (if (eq kind 'hunk)
               (consult-jj-jj--squash-hunks
                targets destination-id root t source-rev)
             (consult-jj-jj--squash-files
              (mapcar #'consult-jj--modified-file-path targets)
              destination-id root t source-rev))))))
    nil))

;;;###autoload
(defun consult-jj-commit-squash
    (&optional source destination description-policy root)
  "Squash the full diff from SOURCE into DESTINATION.
SOURCE may be one structured commit candidate or revision string, or a list of
them.  DESTINATION may be a structured commit candidate or revision string.
Interactively, prompt for the source and destination commits.
If DESTINATION has been rewritten, follow its unique visible successor.
DESCRIPTION-POLICY may be `combine', `destination', or the exact description
string to use.  When nil, use `consult-jj-commit-squash-description-style'.
ROOT is the repository root."
  (interactive)
  (unless (memq consult-jj-squash-immutable-policy '(prompt ignore refuse))
    (user-error "consult-jj: Invalid immutable policy `%s'"
                consult-jj-squash-immutable-policy))
  (setq root (or root (consult-jj--root)))
  (let ((default-directory root))
    (setq source
          (or source
              (consult-jj-read-commit
               (funcall consult-jj-log-function root 'default) "Commit to squash: ")))
    (when source
      (setq source (if (listp source) source (list source)))
      (let ((source-revset
             (if (cdr source)
                 (string-join
                  (mapcar
                   (lambda (commit)
                     (format "(%s)" (consult-jj--commit-id commit)))
                   source)
                  "|")
               (consult-jj--commit-id (car source)))))
        (setq destination
              (or destination
                  (consult-jj-read-commit
                   (funcall consult-jj-log-function root 'default) "Squash destination: ")))
        (when destination
          (setq destination
                (consult-jj-jj--resolve-single-revision
                 (consult-jj--commit-id destination) root t))
          (setq description-policy
                (consult-jj--resolve-squash-description
                 source destination description-policy root))
          (let ((consult-jj--commit-modified-root
                 (file-name-as-directory (expand-file-name root))))
            (consult-jj--complete-squash
             destination
             (lambda ()
               (consult-jj-jj--commit-squash
                source-revset destination description-policy root))
             (lambda ()
               (consult-jj-jj--commit-squash
                source-revset destination description-policy root t))))))))
  nil)

(defun consult-jj--complete-squash (destination operation ignore-operation)
  "Complete a squash into DESTINATION using the supplied operations.
OPERATION performs the ordinary mutation.  IGNORE-OPERATION performs it while
allowing immutable rewrites."
  (let ((consult-jj-jj--squash-short-change-id nil))
    (let ((result
           (funcall
            (if (eq consult-jj-squash-immutable-policy 'ignore)
                ignore-operation
              operation))))
      (when (and (eq consult-jj-squash-immutable-policy 'prompt)
                 (eq result 'immutable)
                 (consult-jj--confirm-ignore-immutable))
        (setq result (funcall ignore-operation)))
      (unless (eq result 'immutable)
        (let ((short-change-id
               (or consult-jj-jj--squash-short-change-id
                   (and (consult-jj-commit-p destination)
                        (consult-jj-commit-short-change-id destination))
                   (consult-jj--commit-id destination))))
          (if (and (integerp result) (> result 0))
              (message "squashed changes into %s with %d conflicts"
                       short-change-id result)
            (message "squashed changes into %s" short-change-id)))
        (run-hooks 'consult-jj-commit-modified-hook)))))

(defun consult-jj--complete-restore (operation ignore-operation)
  "Complete Restore using OPERATION or immutable IGNORE-OPERATION."
  (let ((result
         (funcall
          (if (eq consult-jj-restore-immutable-policy 'ignore)
              ignore-operation
            operation))))
    (when (and (eq consult-jj-restore-immutable-policy 'prompt)
               (eq result 'immutable)
               (consult-jj--confirm-ignore-immutable))
      (setq result (funcall ignore-operation)))
    (unless (eq result 'immutable)
      (run-hooks 'consult-jj-commit-modified-hook))))

(defun consult-jj--restore-targets
    (targets kind source-rev root &optional ignore-immutable)
  "Restore TARGETS of KIND from SOURCE-REV under ROOT.
When IGNORE-IMMUTABLE is non-nil, permit rewriting an immutable source."
  (let ((operation
         (if (eq kind 'hunk)
             #'consult-jj-jj--restore-hunks
           #'consult-jj-jj--restore-files))
        (operation-targets
         (if (eq kind 'hunk)
             targets
           (mapcar #'consult-jj--modified-file-path targets))))
    (cond
     (ignore-immutable
      (funcall operation operation-targets root source-rev t))
     ((equal source-rev "@")
      (funcall operation operation-targets root))
     (t
      (funcall operation operation-targets root source-rev)))))

(defun consult-jj--resolve-squash-description (sources destination policy root)
  "Resolve POLICY for squashing SOURCES into DESTINATION under ROOT."
  (let ((style (pcase policy
                 ('nil consult-jj-commit-squash-description-style)
                 ('combine 'combined)
                 ('destination 'use-destination-description)
                 ((pred stringp) nil)
                 (_ (user-error "consult-jj: Invalid squash description policy `%s'"
                                policy)))))
    (cond
     ((stringp policy) policy)
     ((or (eq style 'use-destination-description)
          (and (eq style 'prompt) (cdr sources)))
      'destination)
     ((memq style '(prompt combined edit))
      (let* ((destination-description
              (consult-jj--commit-description destination root))
             (source-descriptions
              (mapcar (lambda (commit) (consult-jj--commit-description commit root))
                      sources))
             (combined
              (string-join (cl-remove-if #'string-empty-p
                                         (cons destination-description source-descriptions))
                           "\n\n")))
        (when (eq style 'prompt)
          (setq style (consult-jj--prompt-squash-description-style
                       (car source-descriptions) destination-description)))
        (pcase style
          ('combined combined)
          ('use-destination-description 'destination)
          ('edit (read-string "Combined description: " combined)))))
     (t (user-error "consult-jj: Invalid squash description style `%s'" style)))))

(defun consult-jj--prompt-squash-description-style
    (source-description destination-description)
  "Choose how to combine SOURCE-DESCRIPTION and DESTINATION-DESCRIPTION."
  (cond
   ((string-empty-p source-description) 'use-destination-description)
   ((string-empty-p destination-description) 'combined)
   (t
    (pcase (completing-read "Squash description: "
                            '("Combine descriptions" "Use destination description"
                              "Edit combined description")
                            nil t nil nil "Combine descriptions")
      ("Combine descriptions" 'combined)
      ("Use destination description" 'use-destination-description)
      ("Edit combined description" 'edit)))))

(defun consult-jj--commit-description (commit root)
  "Return COMMIT's complete description under ROOT."
  (or
   (and (consult-jj-commit-p commit)
        (or (consult-jj-commit-description commit) ""))
   (consult-jj-jj--commit-description (consult-jj--commit-id commit) root)
   ""))

;;;###autoload
(cl-defun consult-jj-split
    (targets &key description source-rev root)
  "Keep TARGETS in the original commit and move the rest into a new child.
TARGETS is a list of modified files or a list of modified hunks.
Interactively, use all working-copy hunks and prompt for DESCRIPTION,
which is the description of the original commit.
SOURCE-REV defaults to `@' and ROOT to the current repository.
See `consult-jj-split-immutable-policy' for immutable sources."
  (interactive
   (let ((root (consult-jj--root)))
     (list (consult-jj-collect-hunks root)
           :description nil :source-rev "@" :root root)))
  (when (null targets)
    (user-error "consult-jj: Split requires at least one target"))
  (unless (memq consult-jj-split-immutable-policy '(prompt ignore refuse))
    (user-error "consult-jj: Invalid Split immutable policy `%s'"
                consult-jj-split-immutable-policy))
  (let* ((source-rev (or source-rev "@"))
         (kind (consult-jj--modified-target-kind targets "Split"))
         (root (file-name-as-directory
                (expand-file-name (or root (consult-jj--root)))))
         (description (or description (read-string "Description: " "")))
         (final-description
          (or (and consult-jj-description-function
                   (funcall consult-jj-description-function description))
              description))
         (consult-jj--commit-modified-root root))
    (cl-labels
        ((split
           (ignore-immutable)
           (if (eq kind 'hunk)
               (consult-jj-jj--split-hunks
                targets final-description root source-rev ignore-immutable)
             (consult-jj-jj--split-files
              (mapcar #'consult-jj--modified-file-path targets)
              final-description root source-rev ignore-immutable))))
      (let ((result
             (split (eq consult-jj-split-immutable-policy 'ignore))))
        (when (and (eq consult-jj-split-immutable-policy 'prompt)
                   (eq result 'immutable)
                   (consult-jj--confirm-ignore-immutable))
          (setq result (split t)))
        (unless (eq result 'immutable)
          (run-hooks 'consult-jj-commit-modified-hook)))))
  nil)

(defun consult-jj--new-at-placement
    (placement targets description no-edit root)
  "Create a new commit relative to TARGETS using PLACEMENT."
  (pcase placement
    ('after
     (consult-jj-new-after targets description no-edit root))
    ('before
     (consult-jj-new-before targets description no-edit root))
    ('onto
     (consult-jj-new-onto targets description no-edit root))
    (_
     (error "Consult-jj: invalid new placement `%s'" placement))))

(defun consult-jj--new-with-placement
    (targets placement description no-edit root)
  "Create a new commit relative to TARGETS using PLACEMENT under ROOT.
DESCRIPTION is the new commit message; NO-EDIT leaves the working copy in place."
  (when (and targets (not (proper-list-p targets)))
    (user-error "consult-jj: New targets must be a non-empty list"))
  (setq root (or root (consult-jj--root)))
  (let ((default-directory root))
    (unless targets
      (when-let* ((target
                   (consult-jj-read-revision
                    (format "New commit %s: " placement) root)))
        (setq targets (list target)))))
  (when targets
    (setq root (file-name-as-directory (expand-file-name root)))
    (let ((consult-jj--commit-modified-root root)
          (final-description
           (and description
                (or (and consult-jj-description-function
                         (funcall consult-jj-description-function description))
                    description))))
      (consult-jj-jj--new
       (mapcar #'consult-jj--revision-id targets)
       root placement final-description no-edit)
      (run-hooks 'consult-jj-commit-modified-hook)))
  nil)

(defun consult-jj--duplicate-at-placement
    (placement source destination root)
  "Duplicate SOURCE relative to DESTINATION using PLACEMENT under ROOT."
  (pcase placement
    ('onto
     (consult-jj-commit-duplicate-onto source destination root))
    ('after
     (consult-jj-commit-duplicate-after source destination root))
    ('before
     (consult-jj-commit-duplicate-before source destination root))
    (_
     (error "Consult-jj: invalid duplicate placement `%s'" placement))))

(defun consult-jj--duplicate-with-placement
    (source destination placement root)
  "Duplicate SOURCE relative to DESTINATION using PLACEMENT under ROOT."
  (when-let* ((targets
               (consult-jj--read-duplicate-targets
                source destination root
                (format "Duplicate %s: " placement))))
    (pcase-let ((`(,source ,destination ,root) targets))
      (consult-jj--perform-duplicate
       source destination placement root)))
  nil)

(defun consult-jj--read-duplicate-targets
    (source destination root destination-prompt)
  "Return SOURCE, DESTINATION, and ROOT, reading omitted duplicate targets.
DESTINATION-PROMPT labels the structured-log destination selection."
  (setq root (or root (consult-jj--root)))
  (let* ((default-directory root)
         (commits
          (and (or (null source) (null destination))
               (funcall consult-jj-log-function root 'default))))
    (setq source
          (or source
              (consult-jj-read-commit commits "Commit to duplicate: ")))
    (when source
      (setq destination
            (or destination
                (consult-jj-read-commit commits destination-prompt)))
      (when destination
        (list source destination root)))))

(defun consult-jj--perform-duplicate
    (source destination placement root)
  "Duplicate SOURCE relative to DESTINATION using PLACEMENT under ROOT.
Run `consult-jj-commit-modified-hook' after Jujutsu succeeds."
  (setq root (file-name-as-directory (expand-file-name root)))
  (let ((consult-jj--commit-modified-root root))
    (consult-jj-jj--duplicate
     (consult-jj--commit-id source) root
     (and destination (consult-jj--commit-id destination))
     placement)
    (run-hooks 'consult-jj-commit-modified-hook)))

(defun consult-jj--continue-rebase
    (source destination root placement selection &optional arrangement)
  "Resume the rebase of SOURCE relative to DESTINATION in ROOT.
Use PLACEMENT, SELECTION, and ARRANGEMENT from the rebase menu."
  (if placement
      (consult-jj--rebase-at-placement
       placement source destination root selection arrangement)
    (consult-jj--open-rebase-placement
     source destination root selection arrangement)))

(defun consult-jj--choose-rebase-arrangement
    (source destination root placement arrangement)
  "Choose ARRANGEMENT for rebasing SOURCE relative to DESTINATION in ROOT.
Use PLACEMENT to position the result."
  (unless (memq arrangement '(nil stack each))
    (user-error "consult-jj: Invalid rebase arrangement `%s'" arrangement))
  (if arrangement
      (consult-jj--continue-rebase
       source destination root placement 'revision arrangement)
    (consult-jj--rebase-arrangement source destination root placement)))

(defun consult-jj--open-rebase-placement
    (source destination root selection &optional arrangement)
  "Choose placement for rebasing SOURCE relative to DESTINATION in ROOT.
Pass SELECTION and ARRANGEMENT to the chosen rebase action."
  (consult-jj--placement
   #'consult-jj--rebase-at-placement
   (list source destination root selection arrangement)))

(defun consult-jj--rebase-at-placement
    (placement source destination root selection &optional arrangement)
  "Rebase SOURCE relative to DESTINATION using PLACEMENT."
  (pcase placement
    ('onto
     (consult-jj-rebase-onto
      source destination root selection arrangement))
    ('after
     (consult-jj-rebase-after
      source destination root selection arrangement))
    ('before
     (consult-jj-rebase-before
      source destination root selection arrangement))
    (_
     (error "Consult-jj: invalid rebase placement `%s'" placement))))

(defun consult-jj--rebase-with-placement
    (source destination placement root selection &optional arrangement)
  "Rebase SOURCE at DESTINATION using PLACEMENT and SELECTION under ROOT."
  (consult-jj--validate-rebase-selection selection)
  (when-let* ((targets
               (consult-jj--read-rebase-targets
                source destination root (format "Rebase %s: " placement))))
    (pcase-let ((`(,source ,destination ,root) targets))
      (cond
       ((consult-jj--multiple-rebase-sources-p source)
        (if arrangement
            (consult-jj--perform-multiple-rebase
             source destination placement root arrangement)
          (consult-jj--choose-rebase-arrangement
           source destination root placement nil)))
       (selection
        (let ((consult-jj--commit-modified-root
               (file-name-as-directory (expand-file-name root))))
          (consult-jj-jj--rebase
           (consult-jj--revision-id source)
           (consult-jj--revision-id destination)
           placement root selection)
          (run-hooks 'consult-jj-commit-modified-hook)))
       (t
        (consult-jj--rebase-selection
         source destination root placement)))))
  nil)

(defun consult-jj--read-rebase-targets
    (source destination root destination-prompt)
  "Return SOURCE, DESTINATION, and ROOT for a rebase, reading omitted values.
DESTINATION-PROMPT labels the revision destination selection."
  (setq root (or root (consult-jj--root)))
  (when (and (listp source) (null (cdr source)))
    (setq source (car source)))
  (let ((default-directory root))
    (setq source (or source
                     (consult-jj-read-revision "Revision to rebase: " root)))
    (when source
      (setq destination
            (or destination
                (consult-jj-read-revision destination-prompt root)))
      (when destination
        (list source destination root)))))

(defun consult-jj--multiple-rebase-sources-p (source)
  "Return non-nil when SOURCE represents multiple rebase targets."
  (and (listp source) (cdr source)))

(defun consult-jj--read-bookmark-set-target (root)
  "Read and return a bookmark destination commit under ROOT."
  (let ((tier (car consult-jj-log-revsets)))
    (consult-jj-read-commit (funcall consult-jj-log-function root tier)
                            "Set bookmark at commit: " nil tier)))

(defun consult-jj--local-bookmark-named-p (name bookmarks)
  "Return non-nil if any entry in BOOKMARKS is a local bookmark named NAME."
  (cl-find-if
   (lambda (bookmark)
     (and (null (consult-jj-bookmark-remote bookmark))
          (equal (consult-jj-bookmark-name bookmark) name)))
   bookmarks))

(defun consult-jj--move-bookmark (source destination root track-p)
  "Move bookmark SOURCE to DESTINATION under ROOT.
When TRACK-P is non-nil, first track SOURCE's remote bookmark.  Notify after
the move, or after tracking when the subsequent move fails."
  (let ((consult-jj--commit-modified-root root))
    (when track-p
      (consult-jj-jj--bookmark-track source root))
    (condition-case error-data
        (consult-jj-jj--bookmark-move
         (consult-jj-bookmark-name source)
         (consult-jj--commit-id destination)
         root)
      (error
       (when track-p
         (run-hooks 'consult-jj-commit-modified-hook))
       (signal (car error-data) (cdr error-data))))
    (run-hooks 'consult-jj-commit-modified-hook)))

(defun consult-jj--read-bookmark-set-name (target root)
  "Read a local bookmark name for TARGET under ROOT."
  (consult-jj-bookmark--choose-name
   (when (consult-jj-commit-p target)
     (cl-remove-duplicates (consult-jj-bookmark--on-commit target)
                           :key #'consult-jj-bookmark-name :test #'equal :from-end t))
   root "Bookmark name: " t
   (and (consult-jj-bookmark-p target) (consult-jj-bookmark-remote target)
        (consult-jj-bookmark-name target))))

(defun consult-jj--bookmark-set-revision (target)
  "Return the Jujutsu revision represented by bookmark TARGET."
  (cond
   ((consult-jj-bookmark-p target)
    (consult-jj--revision-id target))
   ((or (consult-jj-commit-p target) (stringp target))
    (consult-jj--commit-id target))
   (t
    (user-error "consult-jj: Invalid bookmark destination"))))

(defun consult-jj--validate-rebase-selection (selection)
  "Signal an error unless SELECTION is nil, `source', or `revision'."
  (unless (memq selection '(nil source revision))
    (error "Consult-jj: invalid rebase selection `%s'" selection)))

(defun consult-jj--transient-scope ()
  "Return the active Transient scope, or nil outside a transient."
  (when (bound-and-true-p transient-current-prefix)
    (transient-scope)))

(defun consult-jj--confirm-ignore-immutable ()
  "Ask whether to ignore commit immutability for the operation."
  (y-or-n-p "Commit is immutable, ignore? "))

(defun consult-jj--root ()
  "Return the current project root, or signal a `user-error'."
  (let ((project (project-current nil)))
    (unless project
      (user-error "consult-jj: No project found for %s" default-directory))
    (expand-file-name (project-root project))))

(defun consult-jj--modified-target-kind (targets operation)
  "Return the homogeneous kind of TARGETS for OPERATION.
The result is either `file' or `hunk'."
  (cond
   ((cl-every #'consult-jj-modified-file-p targets) 'file)
   ((cl-every #'consult-jj-hunk-p targets) 'hunk)
   (t
    (user-error
     "consult-jj: %s targets must be homogeneous structured modified files or hunks"
     operation))))

(defun consult-jj--modified-file-path (file)
  "Return FILE's current operation path."
  (or (consult-jj-modified-file-after-path file)
      (consult-jj-modified-file-before-path file)
      (user-error "consult-jj: Modified-file target has no path")))

(defun consult-jj--refresh-live-candidate-sessions ()
  "Refresh live sessions for `consult-jj--commit-modified-root'."
  (when consult-jj--commit-modified-root
    (consult-jj--refresh-candidate-sessions-once
     consult-jj--commit-modified-root)))

(defun consult-jj--collect-session-modified-files (root _tier source-rev)
  "Collect structured modified files from SOURCE-REV under ROOT."
  (consult-jj-collect-modified-files root source-rev))

(defun consult-jj--live-file-source (revision root)
  "Find the current version of a live file or hunk picker's REVISION in ROOT."
  (consult-jj-jj--resolve-single-revision revision root 'if-unique))

(defun consult-jj--modified-file-candidate (file root)
  "Present structured FILE relative to ROOT while retaining its model and path."
  (let ((absolute
         (expand-file-name
          (or (consult-jj-modified-file-after-path file)
              (consult-jj-modified-file-before-path file))
          root)))
    (propertize
     (file-relative-name absolute root)
     'consult-jj-file absolute
     'consult-jj-modified-file file)))

(defun consult-jj--lookup-modified-file (selected candidates &rest _)
  "Return the structured modified file for SELECTED in CANDIDATES."
  (when-let* ((candidate (car (member selected candidates))))
    (get-text-property 0 'consult-jj-modified-file candidate)))

(defun consult-jj--conflicted-file-candidate-p (candidate)
  "Return non-nil when CANDIDATE represents a conflicted file."
  (consult-jj-modified-file-conflicted-p
   (get-text-property 0 'consult-jj-modified-file candidate)))

(defun consult-jj--present-session-files (files root)
  "Present structured FILES under ROOT as modified-file candidates."
  (mapcar
   (lambda (file)
     (consult-jj--modified-file-candidate file root))
   files))

(defun consult-jj--present-session-hunks (files root)
  "Present the ordered hunks retained by structured FILES under ROOT."
  (mapcar
   (lambda (hunk)
     (consult-jj--hunk-candidate hunk root))
   (mapcan
    (lambda (file)
      (copy-sequence (consult-jj-modified-file-hunks file)))
    files)))

(defun consult-jj--collect-session-bookmarks (root _tier _source-rev)
  "Collect structured bookmarks under ROOT for a live session."
  (consult-jj-bookmark--collect root))

(defun consult-jj--present-session-bookmarks (bookmarks _root)
  "Present structured BOOKMARKS as completion candidates."
  (consult-jj--bookmark-candidates bookmarks))

(consult-jj--register-candidate-session-adapter
 'modified-file
 #'consult-jj--collect-session-modified-files
 #'consult-jj--present-session-files)

(consult-jj--register-candidate-session-adapter
 'modified-hunk
 #'consult-jj--collect-session-modified-files
 #'consult-jj--present-session-hunks)

(consult-jj--register-candidate-session-adapter
 'bookmark
 #'consult-jj--collect-session-bookmarks
 #'consult-jj--present-session-bookmarks)

(defun consult-jj--lookup-bookmark (selected candidates &rest _)
  "Return the bookmark object for SELECTED from CANDIDATES."
  (when-let* ((candidate (car (member selected candidates))))
    (get-text-property 0 'consult-jj-bookmark candidate)))

(defun consult-jj--modified-file-preview-state (groups root source-rev)
  "Return the configured modified-file preview state for GROUPS.
GROUPS is an alist of absolute file names to captured hunks.  ROOT and
SOURCE-REV identify the source used by content previews."
  (pcase consult-jj-modified-files-preview-style
    ('diff
     (consult-jj--diff-preview-state
      (lambda (file)
        (consult-jj-hunk->diff
         (if (consult-jj-modified-file-p file)
             (consult-jj-modified-file-hunks file)
           (cdr
            (assoc-string
             (or (get-text-property 0 'consult-jj-file file) file)
             groups)))))
      consult-jj--diff-preview-buffer-name))
    ('visit
     (if (equal source-rev "@")
         (let ((preview (consult--file-preview)))
           (lambda (action file)
             (funcall
              preview action
              (if (consult-jj-modified-file-p file)
                  (or (consult-jj-modified-file-after-path file)
                      (consult-jj-modified-file-before-path file))
                file))))
       (consult-jj--revision-file-preview-state root source-rev)))
    ('none nil)
    (style
     (user-error "consult-jj: Invalid modified-file preview style `%s'" style))))

(defun consult-jj--modified-hunk-preview-state (candidates root source-rev)
  "Return the configured modified-hunk preview state for CANDIDATES.
ROOT and SOURCE-REV identify the source used by content previews."
  (pcase consult-jj-modified-hunks-preview-style
    ('diff
     (consult-jj--diff-preview-state
      (lambda (hunk) (consult-jj-hunk->diff (list hunk)))
      consult-jj--diff-preview-buffer-name))
    ('visit
     (if (equal source-rev "@")
         (consult-jj--hunk-state candidates)
       (consult-jj--revision-file-preview-state root source-rev)))
    ('none nil)
    (style
     (user-error "consult-jj: Invalid modified-hunk preview style `%s'" style))))

(defun consult-jj--read-file-at-revision (revision root)
  "Read one file from REVISION's tree under ROOT."
  (let ((files
         (split-string
          (consult-jj-jj--run
           root "--ignore-working-copy"
           "file" "list" "--revision" revision "-T" "path ++ \"\\0\"")
          "\0" t)))
    (if files
        (consult--read (mapcar (lambda (path)
                                 (propertize path 'consult-jj-revision-file
                                             (cons revision root)))
                               files)
                       :prompt "File at revision: "
                       :require-match t
                       :category 'consult-jj-revision-file
                       :state (consult-jj--revision-file-preview-state
                               root revision))
      (message "No files found at revision `%s'." revision)
      nil)))

(defun consult-jj--revision-file-preview-state (root source-rev)
  "Preview each file or hunk at its own revision under ROOT.
For plain file paths use SOURCE-REV."
  (let ((preview (consult--buffer-preview))
        buffer)
    (lambda (action candidate)
      (when (and (eq action 'preview) candidate)
        (unless (buffer-live-p buffer)
          (setq buffer (generate-new-buffer " *consult-jj-revision-preview*")))
        (pcase candidate
          ((pred consult-jj-modified-file-p)
           (consult-jj--revision-file-buffer
            (consult-jj-modified-file-source-rev candidate)
            (consult-jj--modified-file-path candidate) root buffer))
          ((pred consult-jj-hunk-p)
           (consult-jj--revision-file-buffer
            (consult-jj-hunk-source-rev candidate)
            (consult-jj-hunk-preview-path candidate) root buffer))
          (path (consult-jj--revision-file-buffer source-rev path root buffer)))
        (when (consult-jj-hunk-p candidate)
          (let ((line (consult-jj-hunk-first-changed-line candidate)))
            (with-current-buffer buffer
              (forward-line (max 0 (1- line)))))))
      (funcall preview action
               (and (eq action 'preview) candidate buffer))
      (when (and (memq action '(exit return)) (buffer-live-p buffer))
        (kill-buffer buffer)))))

(defun consult-jj--revision-file-buffer (revision file root buffer)
  "Show FILE at REVISION in ROOT in the reusable BUFFER."
  (consult-jj--file-content-buffer
   (consult-jj-jj--file-contents root revision file) file root buffer))

(defun consult-jj--file-content-buffer (contents file root buffer)
  "Fill BUFFER with CONTENTS and display it in the major mode for FILE in ROOT."
  (with-current-buffer (get-buffer-create buffer)
    (fundamental-mode)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert contents))
    (setq default-directory (file-name-as-directory root))
    (set-buffer-modified-p nil)
    (let ((buffer-file-name (expand-file-name file root)))
      (set-auto-mode))
    (font-lock-mode 1)
    (font-lock-ensure)
    (view-mode 1)
    (goto-char (point-min))
    (current-buffer)))

(defun consult-jj--group-hunks-by-file (hunks root)
  "Group HUNKS by absolute preview path under ROOT, preserving order."
  (let (groups)
    (dolist (hunk hunks)
      (let* ((path (consult-jj-hunk-preview-path hunk))
             (absolute (and path (expand-file-name path root)))
             (group (and absolute (assoc-string absolute groups))))
        (when absolute
          (if group
              (setcdr group (append (cdr group) (list hunk)))
            (setq groups (append groups (list (list absolute hunk))))))))
    groups))

(defun consult-jj--hunk-candidate (hunk root)
  "Build a `consult-location' candidate for HUNK under ROOT.
The candidate carries HUNK in a text property so lookup returns the
object rather than its display string.  Historical candidates use their
captured source hunk rather than unrelated working-copy content.  When a
working-copy file is unavailable, return a display-only candidate which says
that preview is unavailable."
  (let* ((path (consult-jj-hunk-preview-path hunk))
         (line (max 1 (or (consult-jj-hunk-first-changed-line hunk) 1)))
         (context (consult-jj-hunk-context hunk))
         (abs (and path (expand-file-name path root)))
         (rel (if abs (file-relative-name abs root) "<unknown path>")))
    (if (not (equal (consult-jj-hunk-source-rev hunk) "@"))
        (let* ((snippet (consult-jj--historical-hunk-snippet hunk line))
               (suffix
                (if (string-empty-p context)
                    snippet
                  (concat
                   (propertize context 'face 'shadow)
                   (if (string-empty-p snippet) "" "  ")
                   snippet)))
               (display (consult--format-file-line-match rel line suffix)))
          (add-text-properties 0 1 (list 'consult-jj-hunk hunk) display)
          display)
      (let* ((buf
              (and abs
                   (or (get-file-buffer abs)
                       (and
                        (file-readable-p abs)
                        (find-file-noselect abs t)))))
             (snippet
              (if buf
                  (with-current-buffer buf
                    (save-excursion
                      (save-restriction
                        (widen)
                        (goto-char (point-min))
                        (forward-line (1- line))
                        (let ((inhibit-field-text-motion t))
                          (buffer-substring (line-beginning-position)
                                            (line-end-position))))))
                (propertize "preview unavailable" 'face 'shadow)))
             (suffix
              (if (string-empty-p context)
                  snippet
                (concat
                 (propertize context 'face 'shadow)
                 (if (string-empty-p snippet) "" "  ")
                 snippet)))
             (display (consult--format-file-line-match rel line suffix)))
        (if buf
            (let ((pos
                   (with-current-buffer buf
                     (save-excursion
                       (save-restriction
                         (widen)
                         (goto-char (point-min))
                         (forward-line (1- line))
                         (let ((inhibit-field-text-motion t))
                           (line-beginning-position)))))))
              (consult--location-candidate
               display (cons buf pos) line line 'consult-jj-hunk hunk))
          (add-text-properties 0 1 (list 'consult-jj-hunk hunk) display)
          display)))))

(defun consult-jj--historical-hunk-snippet (hunk line)
  "Return source-side display text for HUNK at changed LINE."
  (or
   (cl-loop for hunk-line in (consult-jj-hunk-lines hunk)
            when (and
                  (memq
                   (consult-jj-hunk-line-type hunk-line)
                   '(added context))
                  (>= (or (consult-jj-hunk-line-new-lineno hunk-line) 0)
                      line))
            return (consult-jj-hunk-line-text hunk-line))
   (propertize "source line unavailable" 'face 'shadow)))

(defun consult-jj--lookup-hunk (selected candidates &rest _)
  "Return the hunk object for SELECTED from CANDIDATES."
  (when-let* ((candidate (car (member selected candidates))))
    (get-text-property 0 'consult-jj-hunk candidate)))

(defun consult-jj--hunk-state (candidates)
  "Return preview state for hunk CANDIDATES."
  (let ((location-state (consult--location-state candidates)))
    (lambda (action candidate)
      (cond
       ((and (eq action 'return) (consult-jj-hunk-p candidate)))
       ((consult-jj-hunk-p candidate)
        (funcall location-state action
                 (consult-jj--hunk-location candidate (funcall candidates))))
       (t (funcall location-state action candidate))))))

(defun consult-jj--hunk-location (hunk candidates)
  "Return HUNK's preview marker from CANDIDATES, or nil."
  (when-let* ((candidate
               (cl-find-if
                (lambda (item)
                  (eq (get-text-property 0 'consult-jj-hunk item) hunk))
                candidates)))
    (car (consult--get-location candidate))))

(defun consult-jj-visit-hunk (hunk &optional root)
  "Visit HUNK's changed line under ROOT when it is available.
Historical hunks visit their read-only revision file view.  Hunks from the
working-copy commit `@' visit the worktree file.
When ROOT is nil, resolve it through `consult-jj--root'."
  (setq root (or root (consult-jj--root)))
  (let* ((source-rev (consult-jj-hunk-source-rev hunk))
         (path (consult-jj-hunk-preview-path hunk))
         (line (max 1 (consult-jj-hunk-first-changed-line hunk)))
         (absolute (and path (expand-file-name path root))))
    (cond
     ((and path (not (equal source-rev "@")))
      (when-let* ((buffer
                   (consult-jj-show-file-in-revision source-rev path)))
        (with-current-buffer buffer
          (widen)
          (goto-char (point-min))
          (forward-line (1- line)))))
     ((and absolute (file-readable-p absolute))
      (progn
        (find-file absolute)
        (widen)
        (goto-char (point-min))
        (forward-line (1- line))))
     (t
      (message "consult-jj: `%s' is not available in the worktree"
               (or path "unknown path"))))))

(add-hook 'consult-jj-commit-modified-hook
          #'consult-jj--refresh-live-candidate-sessions)

(provide 'consult-jj)
;;; consult-jj.el ends here
