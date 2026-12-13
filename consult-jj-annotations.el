;;; consult-jj-annotations.el --- Completion annotations for consult-jj -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Compose fields from the objects attached to Consult candidates.
;; Ordinary readers align their own annotations.  Multi-source readers
;; leave alignment to Consult so all sources share one column.

;;; Code:

(require 'consult)
(require 'subr-x)
(require 'consult-jj-commit)
(require 'consult-jj-hunk)
(require 'consult-jj-modified-file)

(defcustom consult-jj-annotations t
  "Whether to show annotations in consult-jj readers."
  :type 'boolean
  :group 'consult-jj)

(defcustom consult-jj-annotation-separator "  "
  "String between annotation fields."
  :type 'string
  :group 'consult-jj)

(defface consult-jj-annotation-file-name
  '((t :inherit font-lock-string-face))
  "Face for paths and URLs in annotations."
  :group 'consult-jj)

(defface consult-jj-annotation-type
  '((t :inherit font-lock-type-face))
  "Face for change types in annotations."
  :group 'consult-jj)

(defface consult-jj-annotation-number
  '((t :inherit font-lock-number-face))
  "Face for counts in annotations."
  :group 'consult-jj)

(defface consult-jj-annotation-modified
  '((t :inherit warning))
  "Face for exceptional states in annotations."
  :group 'consult-jj)

(defface consult-jj-annotation-value
  '((t :inherit font-lock-constant-face))
  "Face for references and identifiers in annotations."
  :group 'consult-jj)

(defface consult-jj-annotation-documentation
  '((t :inherit shadow))
  "Face for descriptions and authors in annotations."
  :group 'consult-jj)

(defface consult-jj-annotation-time
  '((t :inherit shadow))
  "Face for relative timestamps in annotations."
  :group 'consult-jj)

(defcustom consult-jj-change-id-style 'unique
  "Change ID style used only in commit candidate presentation.
The `unique' style shows Jujutsu's unique change ID prefix.  The `full' style
also shows the remainder of Jujutsu's normal abbreviated display."
  :type '(choice (const :tag "Unique prefix" unique)
                 (const :tag "Full abbreviated display" full))
  :group 'consult-jj)

(defface consult-jj-change-id-unique
  '((t :inherit font-lock-keyword-face))
  "Face for Jujutsu's unique change ID prefix."
  :group 'consult-jj)

(defface consult-jj-change-id-remainder
  '((t :inherit shadow))
  "Face for the remainder of Jujutsu's abbreviated change ID."
  :group 'consult-jj)

(defcustom consult-jj-file-annotations
  '(consult-jj-annotate-file-conflict
    consult-jj-annotate-file-line-counts
    consult-jj-annotate-file-rename-source)
  "Ordered field functions used to annotate modified-file candidates.
Each function receives a `consult-jj-modified-file' object and the original
completion candidate.  It returns one styled string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-hunk-annotations
  '(consult-jj-annotate-hunk-conflict
    consult-jj-annotate-hunk-line-counts)
  "Ordered field functions used to annotate modified-hunk candidates.
Each function receives a `consult-jj-hunk' object and the original completion
candidate.  It returns one styled string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-conflicted-file-annotations
  '(consult-jj-conflict-file-state
    consult-jj-conflict-file-count
    consult-jj-conflict-file-sides
    consult-jj-conflict-file-details)
  "Ordered field functions used to annotate conflicted-file candidates.
Each function receives a `consult-jj-conflicted-file' object and the
original candidate.  Return a string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-conflicted-hunk-annotations
  '(consult-jj-conflict-hunk-state consult-jj-conflict-hunk-ordinal)
  "Ordered field functions used to annotate conflicted-hunk candidates.
Each function receives a `consult-jj-conflicted-hunk' object and the
original candidate.  Return a string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-commit-annotations
  '(consult-jj-annotate-commit-change-identity
    consult-jj-annotate-commit-bookmarks
    consult-jj-annotate-commit-tags
    consult-jj-annotate-commit-workspaces
    consult-jj-annotate-commit-state
    consult-jj-annotate-commit-author
    consult-jj-annotate-commit-timestamp)
  "Ordered field functions used to annotate commit candidates.
Each function receives a `consult-jj-commit' object and the original
completion candidate.  It returns one styled string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-bookmark-annotations
  '(consult-jj-annotate-bookmark-change-identity
    consult-jj-annotate-bookmark-target-state
    consult-jj-annotate-bookmark-tracking
    consult-jj-annotate-bookmark-target-description)
  "Ordered annotation fields for bookmark candidates.
Each function receives the bookmark object and completion candidate.
Return a string to display, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-tag-annotations
  '(consult-jj-annotate-tag-change-identity
    consult-jj-annotate-tag-target-state
    consult-jj-annotate-tag-target-description)
  "Ordered field functions used to annotate tag candidates.
Each function receives a `consult-jj-tag' object and the original completion
candidate.  It returns one styled string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-workspace-annotations
  '(consult-jj-annotate-workspace-root-state)
  "Ordered field functions used to annotate workspace candidates.
Each function receives a `consult-jj-workspace' object and the original
completion candidate.  It returns one styled string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-remote-annotations
  '(consult-jj-annotate-remote-fetch-url consult-jj-annotate-remote-push-url)
  "Ordered annotation fields for Git remote candidates.
Each function receives the remote object and completion candidate.
Return a string to display, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defun consult-jj--annotation-fields (object candidate fields)
  "Join non-nil FIELDS for OBJECT and its original CANDIDATE."
  (when (and consult-jj-annotations object fields)
    (let ((parts (delq nil (mapcar (lambda (field)
                                     (funcall field object candidate))
                                   fields))))
      (when parts (string-join parts consult-jj-annotation-separator)))))

(defun consult-jj--annotation (candidate property fields)
  "Render FIELDS for CANDIDATE's PROPERTY, skipping two-line displays."
  (unless (or (string-empty-p candidate)
              (get-text-property 0 'consult-jj-two-line-display candidate))
    (consult-jj--annotation-fields
     (get-text-property 0 property candidate) candidate fields)))

(defun consult-jj--annotator (property fields)
  "Return an aligned Consult annotator for PROPERTY and FIELDS."
  (when (and consult-jj-annotations fields)
    (lambda (candidate)
      (consult--annotate-align
       candidate (consult-jj--annotation candidate property fields)))))

(defun consult-jj--commit-subject (commit)
  "Return COMMIT's first description line for a completion candidate."
  (let ((first-line
         (car (split-string (consult-jj-commit-description commit) "\n"))))
    (if (string-empty-p (or first-line ""))
        "(no description set)"
      first-line)))

(defun consult-jj--commit-revision-identity (commit)
  "Return COMMIT's styled contextual identity for candidate presentation."
  (cond
   ((consult-jj-commit-current-p commit) "@")
   ((consult-jj-commit-parent-p commit) "@-")
   (t (consult-jj--commit-change-id commit))))

(defun consult-jj--commit-change-id (commit)
  "Return COMMIT's styled candidate-only change ID."
  (let* ((unique
          (or (consult-jj-commit-change-id-unique commit)
              (consult-jj-commit-short-change-id commit)
              ""))
         (remainder
          (or (consult-jj-commit-change-id-remainder commit) ""))
         (offset
          (if (and (consult-jj-commit-divergent-p commit)
                   (numberp (consult-jj-commit-change-offset commit)))
              (format "/%d" (consult-jj-commit-change-offset commit))
            "")))
    (concat
     (propertize unique 'face 'consult-jj-change-id-unique)
     (if (eq consult-jj-change-id-style 'full)
         (propertize remainder 'face 'consult-jj-change-id-remainder)
       "")
     (propertize offset 'face 'consult-jj-change-id-unique))))

(defun consult-jj-annotate-file-conflict (file _candidate)
  "Return FILE's conflict field, or nil."
  (consult-jj-annotations--conflict
   (consult-jj-modified-file-conflicted-p file)))

(defun consult-jj-annotate-file-line-counts (file _candidate)
  "Return FILE's added and removed line-count field, or nil."
  (consult-jj-annotations--line-counts
   (consult-jj-modified-file-added file)
   (consult-jj-modified-file-removed file)))

(defun consult-jj-annotate-file-rename-source (file _candidate)
  "Return FILE's source-path field when it is a rename, or nil."
  (let ((before (consult-jj-modified-file-before-path file))
        (after (consult-jj-modified-file-after-path file)))
    (when (and (eq (consult-jj-modified-file-status file) 'renamed)
               before
               (not (equal before after)))
      (propertize
       (format "from %s" before)
       'face 'consult-jj-annotation-file-name))))

(defun consult-jj-annotate-file-status (file _candidate)
  "Return FILE's Jujutsu status field, or nil."
  (when-let* ((status (consult-jj-modified-file-status file)))
    (propertize (symbol-name status) 'face 'consult-jj-annotation-type)))

(defun consult-jj-annotate-file-hunk-count (file _candidate)
  "Return FILE's modified-hunk count field, or nil."
  (when-let* ((hunks (consult-jj-modified-file-hunks file)))
    (let ((count (length hunks)))
      (propertize
       (format "%d %s" count (if (= count 1) "hunk" "hunks"))
       'face 'consult-jj-annotation-number))))

(defun consult-jj-annotate-hunk-conflict (hunk _candidate)
  "Return HUNK's containing-file conflict field, or nil."
  (consult-jj-annotations--conflict
   (consult-jj-hunk-conflicted-p hunk)))

(defun consult-jj-annotate-hunk-line-counts (hunk _candidate)
  "Return HUNK's added and removed line-count field, or nil."
  (consult-jj-annotations--line-counts
   (consult-jj-hunk-added hunk)
   (consult-jj-hunk-removed hunk)))

(defun consult-jj-annotate-hunk-status (hunk _candidate)
  "Return HUNK's Jujutsu status field, or nil."
  (when-let* ((status (consult-jj-hunk-status hunk)))
    (propertize (symbol-name status) 'face 'consult-jj-annotation-type)))

(defun consult-jj-annotate-hunk-unsupported-shape (hunk _candidate)
  "Return an unsupported-shape field for HUNK, or nil."
  (when (and (consult-jj-hunk-status hunk)
             (not (consult-jj-hunk-supported hunk)))
    (propertize "unsupported" 'face 'consult-jj-annotation-modified)))

(defun consult-jj-annotate-commit-change-identity (commit _candidate)
  "Return COMMIT's shortest change identity and working-copy context."
  (when (or (consult-jj-commit-change-id-unique commit)
            (consult-jj-commit-short-change-id commit))
    (concat
     (cond
      ((consult-jj-commit-current-p commit) "@ ")
      ((consult-jj-commit-parent-p commit) "@- ")
      (t ""))
     (consult-jj--commit-change-id commit))))

(defun consult-jj-annotate-commit-bookmarks (commit _candidate)
  "Return COMMIT's captured local and non-redundant remote bookmarks."
  (when-let* ((bookmarks
               (append
                (consult-jj-commit-bookmarks commit)
                (consult-jj-commit-remote-bookmarks commit))))
    (propertize
     (string-join bookmarks " ")
     'face 'consult-jj-annotation-value)))

(defun consult-jj-annotate-commit-tags (commit _candidate)
  "Return COMMIT's captured non-redundant tag names, or nil."
  (when-let* ((tags (consult-jj-commit-tags commit)))
    (propertize
     (string-join tags " ")
     'face 'consult-jj-annotation-value)))

(defun consult-jj-annotate-commit-workspaces (commit _candidate)
  "Return every workspace whose working-copy commit is COMMIT."
  (when-let* ((workspaces
               (consult-jj-commit-working-copy-workspaces commit)))
    (propertize
     (string-join
      (mapcar (lambda (workspace) (concat workspace "@")) workspaces)
      " ")
     'face 'consult-jj-annotation-value)))

(defun consult-jj-annotate-commit-state (commit _candidate)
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
     'face 'consult-jj-annotation-modified)))

(defun consult-jj-annotate-commit-author (commit _candidate)
  "Return COMMIT's captured author with full identity in help text."
  (let ((name (consult-jj-commit-author-name commit))
        (email (consult-jj-commit-author-email commit)))
    (when-let* ((display
                 (cond
                  ((and name (not (string-empty-p name))) name)
                  ((and email (not (string-empty-p email))) email))))
      (propertize
       display
       'face 'consult-jj-annotation-documentation
       'help-echo
       (if (and name (not (string-empty-p name))
                email (not (string-empty-p email)))
           (format "%s <%s>" name email)
         display)))))

(defun consult-jj-annotate-commit-timestamp (commit _candidate)
  "Return COMMIT's timestamp as a relative age."
  (when-let* ((timestamp (consult-jj-commit-timestamp commit)))
    (let* ((seconds (float-time (time-since (date-to-time timestamp))))
           (age (abs seconds))
           (unit (cond ((>= age 31536000) '(31536000 . "y"))
                       ((>= age 86400) '(86400 . "d"))
                       ((>= age 3600) '(3600 . "h"))
                       ((>= age 60) '(60 . "m"))
                       (t '(1 . "s")))))
      (propertize (format (if (< seconds 0) "in %d%s" "%d%s ago")
                          (floor age (car unit)) (cdr unit))
                  'face 'consult-jj-annotation-time 'help-echo timestamp))))

(defun consult-jj-annotate-commit-id (commit _candidate)
  "Return COMMIT's shortest captured commit ID, or nil."
  (when-let* ((commit-id (consult-jj-commit-short-commit-id commit)))
    (propertize commit-id 'face 'consult-jj-annotation-value)))

(defun consult-jj-annotations--target-description (commit)
  "Return the styled subject of target COMMIT, if available."
  (when (and commit (consult-jj-commit-description commit))
    (propertize (consult-jj--commit-subject commit) 'face 'consult-jj-annotation-documentation)))

(defun consult-jj-annotations--conflict (conflicted-p)
  "Return a conflict field when CONFLICTED-P is non-nil."
  (when conflicted-p
    (propertize "conflicted" 'face 'consult-jj-annotation-modified)))

(defun consult-jj-annotations--line-counts (added removed)
  "Return a styled line-count field for ADDED and REMOVED, or nil."
  (when (and (numberp added) (numberp removed))
    (propertize
     (format "+%d -%d" added removed)
     'face 'consult-jj-annotation-number)))

(provide 'consult-jj-annotations)
;;; consult-jj-annotations.el ends here
