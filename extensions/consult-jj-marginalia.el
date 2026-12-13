;;; consult-jj-marginalia.el --- Marginalia integration for consult-jj -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience
;; Package-Requires: ((emacs "29.1") (marginalia "1.0"))
;; Version: 0.1.0

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Add optional Marginalia annotations for consult-jj completion candidates.

;;; Code:

(require 'subr-x)
(require 'marginalia)
(require 'consult-jj)

(defcustom consult-jj-marginalia-file-annotations
  '(consult-jj-marginalia-file-conflict
    consult-jj-marginalia-file-line-counts
    consult-jj-marginalia-file-rename-source)
  "Ordered field functions used to annotate modified-file candidates.
Each function receives a `consult-jj-modified-file' object and the original
completion candidate.  It returns one styled string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-marginalia-hunk-annotations
  '(consult-jj-marginalia-hunk-conflict
    consult-jj-marginalia-hunk-line-counts)
  "Ordered field functions used to annotate modified-hunk candidates.
Each function receives a `consult-jj-hunk' object and the original completion
candidate.  It returns one styled string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-marginalia-conflicted-file-annotations
  '(consult-jj-conflict-file-state consult-jj-conflict-file-count
                                   consult-jj-conflict-file-sides consult-jj-conflict-file-details)
  "Ordered field functions used to annotate conflicted-file candidates.
Each function receives a `consult-jj-conflicted-file' object and the
original candidate.  Return a string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-marginalia-conflicted-hunk-annotations
  '(consult-jj-conflict-hunk-state consult-jj-conflict-hunk-ordinal)
  "Ordered field functions used to annotate conflicted-hunk candidates.
Each function receives a `consult-jj-conflicted-hunk' object and the
original candidate.  Return a string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-marginalia-commit-annotations
  '(consult-jj-marginalia-commit-change-identity
    consult-jj-marginalia-commit-bookmarks
    consult-jj-marginalia-commit-tags
    consult-jj-marginalia-commit-workspaces
    consult-jj-marginalia-commit-state
    consult-jj-marginalia-commit-author
    consult-jj-marginalia-commit-timestamp)
  "Ordered field functions used to annotate commit candidates.
Each function receives a `consult-jj-commit' object and the original
completion candidate.  It returns one styled string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-marginalia-bookmark-annotations
  '(consult-jj-marginalia-bookmark-change-identity
    consult-jj-marginalia-bookmark-target-state
    consult-jj-marginalia-bookmark-tracking
    consult-jj-marginalia-bookmark-target-description)
  "Ordered annotation fields for bookmark candidates.
Each function receives the bookmark object and completion candidate.
Return a string to display, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-marginalia-tag-annotations
  '(consult-jj-marginalia-tag-change-identity
    consult-jj-marginalia-tag-target-state
    consult-jj-marginalia-tag-target-description)
  "Ordered field functions used to annotate tag candidates.
Each function receives a `consult-jj-tag' object and the original completion
candidate.  It returns one styled string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-marginalia-workspace-annotations
  '(consult-jj-marginalia-workspace-root-state)
  "Ordered field functions used to annotate workspace candidates.
Each function receives a `consult-jj-workspace' object and the original
completion candidate.  It returns one styled string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-marginalia-remote-annotations
  '(consult-jj-marginalia-remote-fetch-url consult-jj-marginalia-remote-push-url)
  "Ordered annotation fields for Git remote candidates.
Each function receives the remote object and completion candidate.
Return a string to display, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defvar consult-jj-marginalia--remote-annotations nil)
(defvar consult-jj-marginalia--bookmark-annotations nil)

(defvar consult-jj-marginalia--saved-entries nil
  "Marginalia annotator registry saved before enabling the integration.")

(defvar consult-jj-marginalia--installed-p nil
  "Non-nil while the mode owns its Marginalia registry entries.")

(defvar consult-jj-marginalia--file-annotations nil
  "Modified-file field functions captured when the mode was enabled.")

(defvar consult-jj-marginalia--hunk-annotations nil
  "Modified-hunk field functions captured when the mode was enabled.")

(defvar consult-jj-marginalia--commit-annotations nil
  "Commit field functions captured when the mode was enabled.")

(defvar consult-jj-marginalia--tag-annotations nil
  "Tag field functions captured when the mode was enabled.")

(defvar consult-jj-marginalia--workspace-annotations nil
  "Workspace field functions captured when the mode was enabled.")

;;;###autoload
(define-minor-mode consult-jj-marginalia-mode
  "Toggle Marginalia annotations for consult-jj candidates.
Toggle the mode again after changing field options.  Conflict field
options take effect the next time those annotations are drawn."
  :global t
  :group 'consult-jj
  (if consult-jj-marginalia-mode
      (consult-jj-marginalia--enable)
    (consult-jj-marginalia--disable)))

(defun consult-jj-marginalia-file-conflict (file _candidate)
  "Return FILE's conflict field, or nil."
  (consult-jj-marginalia--conflict
   (consult-jj-modified-file-conflicted-p file)))

(defun consult-jj-marginalia-file-line-counts (file _candidate)
  "Return FILE's added and removed line-count field, or nil."
  (consult-jj-marginalia--line-counts
   (consult-jj-modified-file-added file)
   (consult-jj-modified-file-removed file)))

(defun consult-jj-marginalia-file-rename-source (file _candidate)
  "Return FILE's source-path field when it is a rename, or nil."
  (let ((before (consult-jj-modified-file-before-path file))
        (after (consult-jj-modified-file-after-path file)))
    (when (and (eq (consult-jj-modified-file-status file) 'renamed)
               before
               (not (equal before after)))
      (propertize
       (format "from %s" before)
       'face 'marginalia-file-name))))

(defun consult-jj-marginalia-file-status (file _candidate)
  "Return FILE's Jujutsu status field, or nil."
  (when-let* ((status (consult-jj-modified-file-status file)))
    (propertize (symbol-name status) 'face 'marginalia-type)))

(defun consult-jj-marginalia-file-hunk-count (file _candidate)
  "Return FILE's modified-hunk count field, or nil."
  (when-let* ((hunks (consult-jj-modified-file-hunks file)))
    (let ((count (length hunks)))
      (propertize
       (format "%d %s" count (if (= count 1) "hunk" "hunks"))
       'face 'marginalia-number))))

(defun consult-jj-marginalia-hunk-conflict (hunk _candidate)
  "Return HUNK's containing-file conflict field, or nil."
  (consult-jj-marginalia--conflict
   (consult-jj-hunk-conflicted-p hunk)))

(defun consult-jj-marginalia-hunk-line-counts (hunk _candidate)
  "Return HUNK's added and removed line-count field, or nil."
  (consult-jj-marginalia--line-counts
   (consult-jj-hunk-added hunk)
   (consult-jj-hunk-removed hunk)))

(defun consult-jj-marginalia-hunk-status (hunk _candidate)
  "Return HUNK's Jujutsu status field, or nil."
  (when-let* ((status (consult-jj-hunk-status hunk)))
    (propertize (symbol-name status) 'face 'marginalia-type)))

(defun consult-jj-marginalia-hunk-unsupported-shape (hunk _candidate)
  "Return an unsupported-shape field for HUNK, or nil."
  (when (and (consult-jj-hunk-status hunk)
             (not (consult-jj-hunk-supported hunk)))
    (propertize "unsupported" 'face 'marginalia-modified)))

(defun consult-jj-marginalia-commit-change-identity (commit _candidate)
  "Return COMMIT's shortest change identity and working-copy context."
  (when (or (consult-jj-commit-change-id-unique commit)
            (consult-jj-commit-short-change-id commit))
    (concat
     (cond
      ((consult-jj-commit-current-p commit) "@ ")
      ((consult-jj-commit-parent-p commit) "@- ")
      (t ""))
     (consult-jj--commit-change-id commit))))

(defun consult-jj-marginalia-commit-bookmarks (commit _candidate)
  "Return COMMIT's captured local and non-redundant remote bookmarks."
  (when-let* ((bookmarks
               (append
                (consult-jj-commit-bookmarks commit)
                (consult-jj-commit-remote-bookmarks commit))))
    (propertize
     (string-join bookmarks " ")
     'face 'marginalia-value)))

(defun consult-jj-marginalia-commit-tags (commit _candidate)
  "Return COMMIT's captured non-redundant tag names, or nil."
  (when-let* ((tags (consult-jj-commit-tags commit)))
    (propertize
     (string-join tags " ")
     'face 'marginalia-value)))

(defun consult-jj-marginalia-commit-workspaces (commit _candidate)
  "Return every workspace whose working-copy commit is COMMIT."
  (when-let* ((workspaces
               (consult-jj-commit-working-copy-workspaces commit)))
    (propertize
     (string-join
      (mapcar (lambda (workspace) (concat workspace "@")) workspaces)
      " ")
     'face 'marginalia-value)))

(defun consult-jj-marginalia-commit-state (commit _candidate)
  "Return COMMIT's captured divergent, empty, and conflicted state."
  (when-let* ((states
               (delq
                nil
                (list
                 (and (consult-jj-commit-divergent-p commit) "divergent")
                 (and (consult-jj-commit-empty-p commit) "empty")
                 (and (consult-jj-commit-conflicted-p commit) "conflicted")))))
    (propertize
     (string-join states " ")
     'face 'marginalia-modified)))

(defun consult-jj-marginalia-commit-author (commit _candidate)
  "Return COMMIT's captured author with full identity in help text."
  (let ((name (consult-jj-commit-author-name commit))
        (email (consult-jj-commit-author-email commit)))
    (when-let* ((display
                 (cond
                  ((and name (not (string-empty-p name))) name)
                  ((and email (not (string-empty-p email))) email))))
      (propertize
       display
       'face 'marginalia-documentation
       'help-echo
       (if (and name (not (string-empty-p name))
                email (not (string-empty-p email)))
           (format "%s <%s>" name email)
         display)))))

(defun consult-jj-marginalia-commit-timestamp (commit _candidate)
  "Return COMMIT's timestamp using Marginalia's age convention."
  (when-let* ((timestamp (consult-jj-commit-timestamp commit)))
    (marginalia--time (date-to-time timestamp))))

(defun consult-jj-marginalia-commit-id (commit _candidate)
  "Return COMMIT's shortest captured commit ID, or nil."
  (when-let* ((commit-id (consult-jj-commit-short-commit-id commit)))
    (propertize commit-id 'face 'marginalia-value)))

(defun consult-jj-marginalia-bookmark-change-identity (bookmark _candidate)
  (when-let* ((commit (consult-jj-bookmark-target-commit bookmark)))
    (let ((identity (consult-jj--commit-revision-identity commit)))
      (unless (string-empty-p identity) identity))))

(defun consult-jj-marginalia-bookmark-target-state (bookmark _candidate)
  (when-let* ((state (cond ((consult-jj-bookmark-conflicted-p bookmark)
                            "bookmark conflict")
                           ((consult-jj-bookmark-absent-p bookmark)
                            (if (consult-jj-bookmark-remote bookmark)
                                "unpushed"
                              "deleted locally")))))
    (propertize state 'face 'marginalia-modified)))

(defun consult-jj-marginalia-bookmark-tracking (bookmark _candidate)
  (unless (or (consult-jj-bookmark-conflicted-p bookmark)
              (consult-jj-bookmark-absent-p bookmark))
    (when-let* ((status
                 (cond
                  ((consult-jj-bookmark-remote bookmark)
                   (if (consult-jj-bookmark-tracked-p bookmark)
                       (consult-jj-marginalia--tracking-status bookmark nil)
                     "untracked"))
                  ((consult-jj-bookmark-tracking-refs bookmark)
                   (mapconcat (lambda (ref)
                                (consult-jj-marginalia--tracking-status ref t))
                              (consult-jj-bookmark-tracking-refs bookmark) " · ")))))
      (propertize status 'face 'marginalia-value))))

(defun consult-jj-marginalia--tracking-status (ref local-row)
  (let* ((remote-ahead (consult-jj-bookmark-tracking-ahead-count ref))
         (remote-behind (consult-jj-bookmark-tracking-behind-count ref))
         (ahead (consult-jj-marginalia--tracking-count
                 (if local-row remote-behind remote-ahead)))
         (behind (consult-jj-marginalia--tracking-count
                  (if local-row remote-ahead remote-behind)))
         (peer (if local-row (consult-jj-bookmark-remote ref)
                 (consult-jj-bookmark-name ref))))
    (cond ((and ahead behind) (format "%s ahead, %s behind %s" ahead behind peer))
          (ahead (format "%s ahead of %s" ahead peer))
          (behind (format "%s behind %s" behind peer))
          (local-row (concat "tracks " peer))
          (t "tracked"))))

(defun consult-jj-marginalia--tracking-count (bounds)
  (pcase bounds
    (`(,lower ,upper)
     (cond ((not (equal lower upper)) (format "%d+" lower))
           ((> lower 0) (number-to-string lower))))))

(defun consult-jj-marginalia-bookmark-working-copy-distance (bookmark _candidate)
  (when-let* ((count (consult-jj-bookmark-working-copy-behind-count bookmark))
              ((> count 0)))
    (propertize (format "%d behind @" count) 'face 'marginalia-number)))

(defun consult-jj-marginalia-bookmark-target-description (bookmark _candidate)
  (consult-jj-marginalia--target-description (consult-jj-bookmark-target-commit bookmark)))

(defun consult-jj-marginalia-bookmark-commit-id (bookmark candidate)
  (when-let* ((commit (consult-jj-bookmark-target-commit bookmark)))
    (consult-jj-marginalia-commit-id commit candidate)))

(defun consult-jj-marginalia-bookmark-author (bookmark candidate)
  (when-let* ((commit (consult-jj-bookmark-target-commit bookmark)))
    (consult-jj-marginalia-commit-author commit candidate)))

(defun consult-jj-marginalia-bookmark-timestamp (bookmark candidate)
  (when-let* ((commit (consult-jj-bookmark-target-commit bookmark)))
    (consult-jj-marginalia-commit-timestamp commit candidate)))

(defun consult-jj-marginalia-tag-change-identity (tag _candidate)
  "Return TAG's target change identity, or nil."
  (when-let* ((commit (consult-jj-tag-target-commit tag)))
    (when (or (consult-jj-commit-change-id-unique commit)
              (consult-jj-commit-short-change-id commit))
      (consult-jj--commit-change-id commit))))

(defun consult-jj-marginalia-tag-target-state (tag _candidate)
  "Return TAG's exceptional target state, or nil."
  (cond
   ((consult-jj-tag-conflicted-p tag)
    (propertize "conflicted" 'face 'marginalia-modified))
   ((consult-jj-tag-targetless-p tag)
    (propertize "targetless or deleted" 'face 'marginalia-modified))))

(defun consult-jj-marginalia-tag-target-description (tag _candidate)
  "Return the first line of TAG's captured target description, or nil."
  (consult-jj-marginalia--target-description (consult-jj-tag-target-commit tag)))

(defun consult-jj-marginalia--target-description (commit)
  (when (and commit (consult-jj-commit-description commit))
    (propertize (consult-jj-log--description commit) 'face 'marginalia-documentation)))

(defun consult-jj-marginalia-tag-commit-id (tag candidate)
  "Return TAG's captured target commit ID, or nil.
CANDIDATE is the original completion display string."
  (when-let* ((commit (consult-jj-tag-target-commit tag)))
    (consult-jj-marginalia-commit-id commit candidate)))

(defun consult-jj-marginalia-workspace-root-state (workspace _candidate)
  "Return WORKSPACE's unavailable-root field, or nil."
  (when-let* ((label
               (pcase (consult-jj-workspace-error-state workspace)
                 (:unrecorded "root unrecorded")
                 (:unresolvable "root unavailable"))))
    (propertize label 'face 'marginalia-modified)))

(defun consult-jj-marginalia-remote-fetch-url (remote _candidate)
  (propertize (consult-jj-git-remote-fetch-url remote) 'face 'marginalia-file-name))

(defun consult-jj-marginalia-remote-push-url (remote _candidate)
  (when-let* ((url (consult-jj-git-remote-push-url remote))
              ((not (equal url (consult-jj-git-remote-fetch-url remote)))))
    (propertize (concat "push → " url) 'face 'marginalia-file-name)))

(defun consult-jj-conflict-hunk-state (hunk _candidate)
  (pcase (consult-jj-conflicted-hunk-state hunk)
    ('unresolved "Unresolved") ('upper "Resolved upper")
    ('lower "Resolved lower") ('manual "Resolved manually")))

(defun consult-jj-conflict-hunk-ordinal (hunk _candidate)
  (format "%d of %d" (consult-jj-conflicted-hunk-ordinal hunk)
          (length (consult-jj-conflicted-file-blocks (consult-jj-conflicted-hunk-file hunk)))))

(defun consult-jj-conflict-file-state (file _candidate)
  (if (consult-jj-conflict--unresolved-p file) "Unresolved" "Resolved"))

(defun consult-jj-conflict-file-count (file _candidate)
  (unless (consult-jj-conflicted-file-unsupported file)
    (let ((count (length (consult-jj-conflicted-file-blocks file)))
          (receipt (consult-jj-conflicted-file-receipt file)))
      (format "%d of %d unresolved" (if receipt (cl-count 'unresolved (consult-jj-conflict--receipt-states receipt))
                                      count) count))))

(defun consult-jj-conflict-file-sides (file _candidate)
  (format "%d-sided" (consult-jj-conflicted-file-sides file)))

(defun consult-jj-conflict-file-details (file _candidate)
  (when-let* ((details (delq nil (list (consult-jj-conflicted-file-unsupported file)
                                       (consult-jj-conflicted-file-description file)))))
    (string-join details " · ")))

(defun consult-jj-marginalia--enable ()
  "Install Marginalia annotators for consult-jj candidate categories."
  (unless consult-jj-marginalia--installed-p
    (setq consult-jj-marginalia--saved-entries marginalia-annotators))
  (setq consult-jj-marginalia--installed-p t
        consult-jj-marginalia--remote-annotations
        (copy-sequence consult-jj-marginalia-remote-annotations)
        consult-jj-marginalia--file-annotations
        (copy-sequence consult-jj-marginalia-file-annotations)
        consult-jj-marginalia--hunk-annotations
        (copy-sequence consult-jj-marginalia-hunk-annotations)
        consult-jj-marginalia--commit-annotations
        (copy-sequence consult-jj-marginalia-commit-annotations)
        consult-jj-marginalia--bookmark-annotations
        (copy-sequence consult-jj-marginalia-bookmark-annotations)
        consult-jj-marginalia--tag-annotations
        (copy-sequence consult-jj-marginalia-tag-annotations)
        consult-jj-marginalia--workspace-annotations
        (copy-sequence consult-jj-marginalia-workspace-annotations))
  (add-hook 'consult-jj-bookmark-collected-hook
            #'consult-jj-marginalia--collect-bookmark-distances)
  (add-hook 'consult-jj-commit-two-line-candidate-hook
            #'consult-jj-marginalia--enrich-two-line-commit)
  (setq marginalia-annotators
        (consult-jj-marginalia--replace-annotator
         'consult-jj-conflicted-file
         #'consult-jj-marginalia--annotate-conflicted-file))
  (setq marginalia-annotators
        (consult-jj-marginalia--replace-annotator
         'consult-jj-conflicted-hunk
         #'consult-jj-marginalia--annotate-conflicted-hunk))
  (setq marginalia-annotators
        (consult-jj-marginalia--replace-annotator
         'consult-jj-modified-file
         #'consult-jj-marginalia--annotate-file))
  (setq marginalia-annotators
        (consult-jj-marginalia--replace-annotator
         'consult-jj-modified-hunk
         #'consult-jj-marginalia--annotate-hunk))
  (setq marginalia-annotators
        (consult-jj-marginalia--replace-annotator
         'consult-jj-commit
         #'consult-jj-marginalia--annotate-commit))
  (setq marginalia-annotators
        (consult-jj-marginalia--replace-annotator
         'consult-jj-file-history-entry
         #'consult-jj-marginalia--annotate-file-history-entry))
  (setq marginalia-annotators
        (consult-jj-marginalia--replace-annotator
         'consult-jj-bookmark
         #'consult-jj-marginalia--annotate-bookmark))
  (setq marginalia-annotators
        (consult-jj-marginalia--replace-annotator
         'consult-jj-tag
         #'consult-jj-marginalia--annotate-tag))
  (setq marginalia-annotators
        (consult-jj-marginalia--replace-annotator
         'consult-jj-git-remote
         #'consult-jj-marginalia--annotate-remote))
  (setq marginalia-annotators
        (consult-jj-marginalia--replace-annotator
         'consult-jj-workspace
         #'consult-jj-marginalia--annotate-workspace)))

(defun consult-jj-marginalia--disable ()
  "Restore the Marginalia registry saved before the mode was enabled."
  (when consult-jj-marginalia--installed-p
    (setq marginalia-annotators
          consult-jj-marginalia--saved-entries))
  (remove-hook 'consult-jj-bookmark-collected-hook
               #'consult-jj-marginalia--collect-bookmark-distances)
  (remove-hook 'consult-jj-commit-two-line-candidate-hook
               #'consult-jj-marginalia--enrich-two-line-commit)
  (setq consult-jj-marginalia--saved-entries nil
        consult-jj-marginalia--installed-p nil
        consult-jj-marginalia--remote-annotations nil
        consult-jj-marginalia--file-annotations nil
        consult-jj-marginalia--hunk-annotations nil
        consult-jj-marginalia--commit-annotations nil
        consult-jj-marginalia--bookmark-annotations nil
        consult-jj-marginalia--tag-annotations nil
        consult-jj-marginalia--workspace-annotations nil))

(defun consult-jj-marginalia--annotate-conflicted-file (candidate)
  "Annotate conflicted-file CANDIDATE."
  (consult-jj-marginalia--annotation
   (get-text-property 0 'consult-jj-conflicted-file candidate)
   candidate consult-jj-marginalia-conflicted-file-annotations))

(defun consult-jj-marginalia--annotate-conflicted-hunk (candidate)
  "Annotate conflicted-hunk CANDIDATE."
  (consult-jj-marginalia--annotation
   (get-text-property 0 'consult-jj-conflicted-hunk candidate)
   candidate consult-jj-marginalia-conflicted-hunk-annotations))

(defun consult-jj-marginalia--annotate-file (candidate)
  "Annotate modified-file CANDIDATE using the captured field functions."
  (consult-jj-marginalia--annotation
   (get-text-property 0 'consult-jj-modified-file candidate)
   candidate
   consult-jj-marginalia--file-annotations))

(defun consult-jj-marginalia--annotate-hunk (candidate)
  "Annotate modified-hunk CANDIDATE using the captured field functions."
  (consult-jj-marginalia--annotation
   (get-text-property 0 'consult-jj-hunk candidate)
   candidate
   consult-jj-marginalia--hunk-annotations))

(defun consult-jj-marginalia--annotate-commit (candidate)
  "Annotate commit CANDIDATE using the captured field functions."
  (unless (get-text-property 0 'consult-jj-two-line-display candidate)
    (consult-jj-marginalia--annotation
     (get-text-property 0 'consult-jj-commit candidate)
     candidate consult-jj-marginalia--commit-annotations)))

(defun consult-jj-marginalia--annotate-file-history-entry (candidate)
  "Annotate CANDIDATE using its entry's Commit fields on one line."
  (when-let* ((entry
               (get-text-property 0 'consult-jj-file-history-entry candidate)))
    (consult-jj-marginalia--annotation
     (consult-jj-file-history-entry-commit entry)
     candidate consult-jj-marginalia--commit-annotations)))

(defun consult-jj-marginalia--annotate-bookmark (candidate)
  (consult-jj-marginalia--annotation
   (get-text-property 0 'consult-jj-bookmark candidate)
   candidate consult-jj-marginalia--bookmark-annotations))

(defun consult-jj-marginalia--collect-bookmark-distances (bookmarks root)
  (when (memq #'consult-jj-marginalia-bookmark-working-copy-distance
              consult-jj-marginalia--bookmark-annotations)
    (consult-jj-jj--collect-bookmark-working-copy-distances bookmarks root)))

(defun consult-jj-marginalia--annotate-tag (candidate)
  "Annotate tag CANDIDATE using the captured field functions."
  (when-let* ((tag (get-text-property 0 'consult-jj-tag candidate)))
    (consult-jj-marginalia--annotation-fields
     (delq
      nil
      (mapcar
       (lambda (function)
         (consult-jj-marginalia--tag-field
          tag candidate function))
       consult-jj-marginalia--tag-annotations)))))

(defun consult-jj-marginalia--annotate-remote (candidate)
  (consult-jj-marginalia--annotation
   (get-text-property 0 'consult-jj-git-remote candidate)
   candidate consult-jj-marginalia--remote-annotations))

(defun consult-jj-marginalia--annotate-workspace (candidate)
  "Annotate workspace CANDIDATE using the captured field functions."
  (consult-jj-marginalia--annotation
   (get-text-property 0 'consult-jj-workspace candidate)
   candidate
   consult-jj-marginalia--workspace-annotations))

(defun consult-jj-marginalia--enrich-two-line-commit (commit candidate)
  "Flow COMMIT fields into CANDIDATE's core-owned two-line presentation."
  (when-let* (marginalia-mode
              ((eq (marginalia--annotator 'consult-jj-commit)
                   #'consult-jj-marginalia--annotate-commit))
              (display (get-text-property 0 'display candidate))
              (newline (string-match "\n" display))
              (fields
               (delq
                nil
                (mapcar
                 (lambda (function)
                   (unless
                       (eq function
                           #'consult-jj-marginalia-commit-change-identity)
                     (funcall function commit candidate)))
                 consult-jj-marginalia--commit-annotations))))
    (put-text-property
     0 (1- (length candidate)) 'display
     (concat
      (substring display 0 newline)
      marginalia-separator
      (string-join fields marginalia-separator)
      (substring display newline))
     candidate)))

(defun consult-jj-marginalia--annotation (object candidate functions)
  "Compose FUNCTIONS for OBJECT and original CANDIDATE as one annotation."
  (when object
    (consult-jj-marginalia--annotation-fields
     (delq
      nil
      (mapcar
       (lambda (function)
         (funcall function object candidate))
       functions)))))

(defun consult-jj-marginalia--tag-field (tag candidate function)
  "Return FUNCTION's field for TAG and CANDIDATE, padded when needed."
  (let ((field (funcall function tag candidate)))
    (if (and field
             (eq function
                 #'consult-jj-marginalia-tag-change-identity)
             (eq consult-jj-change-id-style 'unique))
        (let* ((commit (consult-jj-tag-target-commit tag))
               (remainder
                (and commit
                     (consult-jj-commit-change-id-remainder commit))))
          (concat field
                  (make-string (string-width (or remainder "")) ?\s)))
      field)))

(defun consult-jj-marginalia--annotation-fields (fields)
  "Compose non-nil annotation FIELDS with Marginalia separators."
  (when fields
    (concat
     (propertize " " 'marginalia--align t)
     marginalia-separator
     (string-join fields marginalia-separator))))

(defun consult-jj-marginalia--replace-annotator (category annotator)
  "Return the registry with CATEGORY replaced by ANNOTATOR.
Entries for every other category retain their identity."
  (if (assq category marginalia-annotators)
      (mapcar
       (lambda (entry)
         (if (eq (car entry) category)
             (list category annotator)
           entry))
       marginalia-annotators)
    (cons (list category annotator) marginalia-annotators)))

(defun consult-jj-marginalia--conflict (conflicted-p)
  "Return a conflict field when CONFLICTED-P is non-nil."
  (when conflicted-p
    (propertize "conflicted" 'face 'marginalia-modified)))

(defun consult-jj-marginalia--line-counts (added removed)
  "Return a styled line-count field for ADDED and REMOVED, or nil."
  (when (and (numberp added) (numberp removed))
    (propertize
     (format "+%d -%d" added removed)
     'face 'marginalia-number)))

(provide 'consult-jj-marginalia)
;;; consult-jj-marginalia.el ends here
