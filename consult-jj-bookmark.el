;;; consult-jj-bookmark.el --- Manage bookmarks -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Create, advance and synchronize local and remote bookmarks.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'consult-jj-commit)
(require 'consult-jj-core)
(require 'consult-jj-jj)
(require 'consult-jj-log)
(require 'consult-jj-queries)
(require 'consult-jj-revision)
(require 'consult-jj-ui)

;;;###autoload
(defun consult-jj-bookmark (&optional target)
  "Choose a bookmark and create a child commit at its target.
Interactively, browse all bookmarks.  Type l, r, t or c followed by SPC
to narrow to local, remote, trunk or conflicted bookmarks, respectively.
Type m followed by SPC to show bookmarks on commits you authored.
A commit TARGET offers its attached bookmarks first.  A Git remote
TARGET limits the picker to that remote."
  (interactive)
  (let* ((root (consult-jj-project-root))
         (default-directory root)
         (selected (if (consult-jj-commit-p target)
                       (or (consult-jj-bookmark-choose-attached target "Jujutsu bookmarks: ")
                           (consult-jj--browse-bookmarks root nil))
                     (consult-jj--browse-bookmarks root target))))
    (when selected (consult-jj-new-onto (list selected) nil nil root)))
  nil)

(defun consult-jj--browse-bookmarks (root remote)
  "Read a refreshable bookmark under ROOT, optionally restricted to REMOTE."
  (let ((name (and remote (consult-jj-git-remote-name remote)))
        (bookmarks (if remote (consult-jj-git-remote-bookmarks remote)
                     (consult-jj-bookmark-collect root))))
    (if bookmarks
        (consult-jj-read-bookmark-live bookmarks (and name (format "Bookmarks on %s: " name))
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
  (let* ((root (file-name-as-directory (expand-file-name (consult-jj-project-root))))
         (default-directory root)
         (prompt "Bookmark to move: ")
         (given (if (consult-jj-commit-p source)
                    (consult-jj-bookmark-choose-attached source prompt)
                  source))
         (bookmarks
          (unless given
            (consult-jj-bookmark-collect root)))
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
                      (consult-jj-bookmark-collect root)))))))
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
  (let* ((root (file-name-as-directory (expand-file-name (consult-jj-project-root))))
         (default-directory root)
         (target (or target (consult-jj--read-bookmark-set-target root))))
    (when target
      (setq name (or name (consult-jj--read-bookmark-set-name target root)))
      (let ((consult-jj-commit-modified-root root))
        (consult-jj-jj-bookmark-set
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
  (let* ((root (consult-jj-project-root))
         (names (if (and (listp targets) (cl-every #'stringp targets)) targets
                  (consult-jj-bookmark-local-target-names targets root "Advance bookmark: "))))
    (when (consult-jj-jj-bookmark-advance names root)
      (let ((consult-jj-commit-modified-root root))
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
  (let* ((root (consult-jj-project-root))
         (default-directory root)
         (enable-recursive-minibuffers t)
         (prompt "Fetch bookmark: ")
         (selected (if (consult-jj-commit-p targets)
                       (consult-jj-bookmark-choose-attached targets prompt)
                     targets))
         (bookmarks (ensure-list
                     (or selected
                         (consult-jj-read-bookmark
                          (or (consult-jj-bookmark-collect root)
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
            (apply #'consult-jj-jj-run root "git" "fetch"
                   (append (when remote (list "--remote" (consult-jj-jj-exact-pattern remote)))
                           (cl-loop for name in names
                                    append (list "--branch" (consult-jj-jj-exact-pattern name)))))
            (setq fetched t)))
      (when fetched (consult-jj-git-remote-notify-change root)))
    (when fetched (message "Fetched selected bookmarks"))))

;;;###autoload
(defun consult-jj-bookmark-push (&optional targets)
  "Push local bookmarks from TARGETS to Jujutsu's default push remote.
Accept commits, local bookmarks, or a list of them.  With no TARGETS,
prompt for one local bookmark."
  (interactive)
  (let* ((root (consult-jj-project-root))
         (default-directory root)
         (names (consult-jj-bookmark-local-target-names
                 (or targets (consult-jj-read-bookmark (consult-jj-bookmark-collect-local root)
                                                       "Push bookmark: "))
                 root "Push bookmark: ")))
    (when (and names (cl-every (lambda (target) (consult-jj--bookmark-push-ready-p target root))
                               (ensure-list targets)))
      (apply #'consult-jj-jj-run root "git" "push"
             (cl-loop for name in names append (list "-b" (consult-jj-jj-exact-pattern name))))
      (consult-jj-git-remote-notify-change root)
      (message "Pushed to remote"))))

(defun consult-jj--bookmark-push-ready-p (target root)
  "Offer to describe TARGET in ROOT before pushing an attached local bookmark."
  (or (not (consult-jj-commit-p target))
      (not (string-blank-p (or (consult-jj-commit-description target) "")))
      (null (consult-jj-bookmark-local-refs-on-commit target))
      ;; Describing an earlier commit in the batch may have rewritten this one.
      (let* ((id (consult-jj-jj-resolve-single-revision (consult-jj-commit-id target) root t))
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
  (let* ((root (consult-jj-project-root))
         (default-directory root)
         (enable-recursive-minibuffers t)
         (attached (and (consult-jj-commit-p target)
                        (consult-jj-bookmark-choose-attached target "Delete bookmark: ")))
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
  (let ((bookmarks (or (consult-jj-bookmark-collect root)
                       (user-error "No Jujutsu bookmarks found"))))
    (if name
        (or (cl-find name bookmarks :key #'consult-jj-bookmark-revision :test #'equal)
            (user-error "Unknown bookmark %s" name))
      (consult-jj-read-bookmark bookmarks "Delete bookmark: "))))

(defun consult-jj--delete-bookmark (bookmark push-refs scoped root)
  "Delete BOOKMARK in ROOT and push its deletion to PUSH-REFS.
When SCOPED, other tracked copies can exist outside the selection.
Untrack those copies to preserve them through future pushes."
  (let ((name (consult-jj-jj-exact-pattern (consult-jj-bookmark-name bookmark)))
        (consult-jj-commit-modified-root root)
        changed pushed)
    (unwind-protect
        (progn
          (when (and scoped push-refs)
            (let ((keep (cons "git" (mapcar #'consult-jj-bookmark-remote push-refs))))
              (consult-jj-jj-run
               root "bookmark" "untrack" name "--remote"
               (concat "~(" (mapconcat #'consult-jj-jj-exact-pattern keep " | ") ")"))
              (setq changed t)))
          (dolist (ref push-refs)
            (unless (consult-jj-bookmark-tracked-p ref)
              (consult-jj-jj-run
               root "bookmark" "track" name "--remote"
               (consult-jj-jj-exact-pattern (consult-jj-bookmark-remote ref)))
              (setq changed t)))
          (consult-jj-jj-run root "bookmark" (if push-refs "delete" "forget") name)
          (setq changed t)
          (dolist (ref push-refs)
            (consult-jj-jj-run root "git" "push" "--bookmark" name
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
      (consult-jj-git-remote-delete-bookmark bookmark root))))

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
  (let ((consult-jj-commit-modified-root root))
    (when track-p
      (consult-jj-jj-bookmark-track source root))
    (condition-case error-data
        (consult-jj-jj-bookmark-move
         (consult-jj-bookmark-name source)
         (consult-jj-commit-id destination)
         root)
      (error
       (when track-p
         (run-hooks 'consult-jj-commit-modified-hook))
       (signal (car error-data) (cdr error-data))))
    (run-hooks 'consult-jj-commit-modified-hook)))

(defun consult-jj--read-bookmark-set-name (target root)
  "Read a local bookmark name for TARGET under ROOT."
  (consult-jj-bookmark-choose-name
   nil root "Bookmark name: " t
   (and (consult-jj-bookmark-p target) (consult-jj-bookmark-remote target)
        (consult-jj-bookmark-name target))))

(defun consult-jj--bookmark-set-revision (target)
  "Return the Jujutsu revision represented by bookmark TARGET."
  (cond
   ((consult-jj-bookmark-p target)
    (consult-jj-revision-id target))
   ((or (consult-jj-commit-p target) (stringp target))
    (consult-jj-commit-id target))
   (t
    (user-error "consult-jj: Invalid bookmark destination"))))

;;; Remote bookmark deletion

(defun consult-jj-git-remote-delete-bookmark (bookmark root)
  "Delete the observed remote BOOKMARK under ROOT and refresh its tracking ref."
  (let* ((remote (consult-jj-bookmark-remote bookmark))
         (name (consult-jj-bookmark-name bookmark))
         (ref (concat "refs/heads/" name))
         (oid (pcase (consult-jj-bookmark-target bookmark)
                (`(,(and (pred stringp) id)) id)
                (_ (user-error "No single remote commit for %s"
                               (consult-jj-bookmark-revision bookmark)))))
         (default-directory root)
         (git-dir (string-trim-right (consult-jj-jj-run root "git" "root")))
         (url (string-trim-right
               (consult-jj-bookmark--run-git git-dir "remote" "get-url" "--push" "--" remote)))
         (consult-jj-commit-modified-root root))
    ;; Pushing by URL leaves the tracking ref intact until jj can untrack
    ;; it.  A rejected lease leaves both the local bookmark and tracking intact.
    (consult-jj-bookmark--run-git git-dir "push" "--no-follow-tags"
                                  (concat "--force-with-lease=" ref ":" oid) "--" url (concat ":" ref))
    (unwind-protect
        (let ((branch-pattern (consult-jj-jj-exact-pattern name))
              (remote-pattern (consult-jj-jj-exact-pattern remote)))
          (when (consult-jj-bookmark-tracked-p bookmark)
            (consult-jj-jj-run root "bookmark" "untrack" branch-pattern "--remote" remote-pattern))
          (consult-jj-jj-run root "--config" "git.abandon-unreachable-commits=false"
                             "git" "fetch" "--remote" remote-pattern "--branch" branch-pattern))
      (run-hooks 'consult-jj-commit-modified-hook 'consult-jj-git-remote-modified-hook))))

(defun consult-jj-bookmark--run-git (git-dir &rest args)
  "Run Git with ARGS against GIT-DIR and return its output."
  (with-temp-buffer
    (unless (equal 0 (apply #'process-file "git" nil t nil "--git-dir" git-dir args))
      (user-error "Consult-jj: git failed: %s" (string-trim (buffer-string))))
    (buffer-string)))

(provide 'consult-jj-bookmark)
;;; consult-jj-bookmark.el ends here
