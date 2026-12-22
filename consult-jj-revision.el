;;; consult-jj-revision.el --- Select and describe revisions -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Compose bookmark, tag and commit readers and handle revision actions.

;;; Code:

(require 'cl-lib)
(require 'consult)
(require 'seq)
(require 'subr-x)
(require 'consult-jj-core)
(require 'consult-jj-jj)
(require 'consult-jj-log)
(require 'consult-jj-queries)
(require 'consult-jj-ui)

;;; Commit descriptions and creation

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

(defun consult-jj-transform-description (description)
  "Apply the configured transformation to DESCRIPTION, preserving nil."
  (and description
       (or (and consult-jj-description-function
                (funcall consult-jj-description-function description))
           description)))

;;;###autoload
(defun consult-jj-commit-describe (&optional commit description)
  "Replace COMMIT's description with DESCRIPTION.
Interactively, choose a commit and edit its existing description.
COMMIT can be a commit candidate or revision string.  A supplied DESCRIPTION
skips the editor.  An immutable commit requires confirmation before editing."
  (interactive)
  (let* ((root (consult-jj-project-root))
         (default-directory root)
         (commit (or commit
                     (consult-jj-read-commit
                      (funcall consult-jj-log-function root 'default)
                      "Commit to describe: ")))
         (immutable (and commit
                         (if (consult-jj-commit-p commit)
                             (consult-jj-commit-immutable-p commit)
                           (consult-jj-jj-revision-immutable-p commit root)))))
    (when (and commit (or (not immutable) (consult-jj-confirm-ignore-immutable)))
      (let* ((current-description
              (consult-jj-read-commit-description commit root))
             (entered-description
              (or description
                  (consult-jj--read-description current-description)))
             (final-description
              (and (stringp entered-description)
                   (consult-jj-transform-description entered-description))))
        (when (and (stringp final-description)
                   (not (equal final-description current-description)))
          (let ((consult-jj-commit-modified-root
                 (file-name-as-directory (expand-file-name root))))
            (consult-jj-jj-describe
             (consult-jj-commit-id commit) final-description root immutable)
            (run-hooks 'consult-jj-commit-modified-hook)
            final-description))))))

(defun consult-jj--read-description (initial)
  "Read a commit description initialized with INITIAL, or return nil."
  (pcase consult-jj-description-style
    ('prompt
     (read-from-minibuffer "Description: "
                           (if (string-suffix-p "\n" initial)
                               (cons initial (length initial))
                             initial)))
    ('commit (consult-jj--edit-description initial))
    (style
     (user-error "consult-jj: Invalid description style `%s'" style))))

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

(defun consult-jj-read-commit-description (commit root)
  "Return COMMIT's complete description under ROOT."
  (or
   (and (consult-jj-commit-p commit)
        (or (consult-jj-commit-description commit) ""))
   (consult-jj-jj-commit-description (consult-jj-commit-id commit) root)
   ""))

(defun consult-jj-create-commit (root placement targets &optional description no-edit)
  "Create a commit in ROOT relative to TARGETS according to PLACEMENT.
Apply the configured transformation to DESCRIPTION.  With NO-EDIT, leave
the working copy where it is."
  (setq root (file-name-as-directory (expand-file-name root)))
  (let ((consult-jj-commit-modified-root root)
        (final-description (consult-jj-transform-description description)))
    (consult-jj-jj-new
     (mapcar #'consult-jj-revision-id targets)
     root placement final-description no-edit)
    (run-hooks 'consult-jj-commit-modified-hook))
  nil)

;;; Bookmark selection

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

(defcustom consult-jj-bookmark-mine-predicate nil
  "Function deciding whether a bookmark matches the Mine filter.
When nil, use Jujutsu's check for a target you authored.  Otherwise,
call the function once per `consult-jj-bookmark' when building candidates,
including on live refresh.  Return non-nil to include the bookmark."
  :type '(choice (const :tag "Use Jujutsu's author check" nil) function)
  :group 'consult-jj)

(defun consult-jj-bookmark--collect-distances (bookmarks root)
  "Collect distances for BOOKMARKS in ROOT when that field is enabled."
  (when (and consult-jj-annotations
             (memq #'consult-jj-annotate-bookmark-working-copy-distance
                   consult-jj-bookmark-annotations))
    (consult-jj-jj-collect-bookmark-working-copy-distances bookmarks root)))

(defun consult-jj-bookmark-collect (root)
  "Collect bookmarks in ROOT with their known remote copies."
  (let ((bookmarks (funcall consult-jj-bookmark-function root)))
    (unless (eq consult-jj-bookmark-function #'consult-jj-collect-bookmarks)
      (consult-jj-bookmark-associate-remotes bookmarks))
    (consult-jj-bookmark--collect-distances bookmarks root)
    bookmarks))

(defun consult-jj-bookmark-collect-local (root)
  "Return local bookmarks in ROOT with their associated remote refs."
  (seq-remove #'consult-jj-bookmark-remote (consult-jj-bookmark-collect root)))

(defun consult-jj-bookmark-choose-attached (commit prompt)
  "Return the only bookmark on COMMIT, or choose among its bookmarks with PROMPT.
Return nil when there are no attached bookmarks."
  (pcase (consult-jj-bookmark-on-commit commit)
    ('nil nil)
    (`(,only) only)
    (choices (or (consult-jj-read-bookmark choices prompt)
                 (user-error "No bookmark selected")))))

(defun consult-jj--bookmark-candidate (bookmark &optional label)
  "Attach BOOKMARK to its editable name or to the supplied LABEL."
  (propertize (or label (consult-jj-bookmark-name bookmark))
              'consult-jj-bookmark bookmark))

(defun consult-jj-bookmark-candidates (bookmarks)
  "Build candidates for BOOKMARKS, disambiguating only repeated revision labels."
  (let ((counts (make-hash-table :test #'equal)))
    (dolist (bookmark bookmarks)
      (cl-incf (gethash (consult-jj-bookmark-revision bookmark) counts 0)))
    (cl-loop for bookmark in bookmarks
             for revision = (consult-jj-bookmark-revision bookmark)
             for index from 0
             collect (consult-jj--bookmark-candidate
                      (consult-jj-bookmark--classify bookmark)
                      (if (= 1 (gethash revision counts)) revision
                        (concat revision (consult--tofu-encode index)))))))

(defun consult-jj-bookmark--classify (bookmark)
  "Return BOOKMARK or a copy with the custom Mine result."
  (if (null consult-jj-bookmark-mine-predicate)
      bookmark
    (let ((copy (copy-consult-jj-bookmark bookmark)))
      (setf (consult-jj-bookmark-mine-p copy)
            (funcall consult-jj-bookmark-mine-predicate bookmark))
      copy)))

(defun consult-jj-bookmark--stack-first (candidates root)
  "Order labeled bookmark CANDIDATES by their target on the stack in ROOT.
Preserve input order for bookmarks on the same commit and outside the stack."
  (if-let* (((cdr candidates))
            (ids (condition-case nil
                     (consult-jj-jj-bookmark-stack-commit-ids root)
                   ((user-error file-missing) nil))))
      (let ((ranks (make-hash-table :test #'equal)))
        (cl-loop for id in ids for rank from 0 do (puthash id rank ranks))
        (seq-sort-by
         (lambda (candidate)
           (let ((bookmark (get-text-property 0 'consult-jj-bookmark candidate)))
             (gethash (consult-jj-bookmark-target-id bookmark) ranks most-positive-fixnum)))
         #'< candidates))
    candidates))

(defun consult-jj-bookmark--default-candidate (default candidates)
  "Find the candidate for DEFAULT in CANDIDATES, or nil."
  (when default
    (let ((name (consult-jj-bookmark-name default))
          (remote (consult-jj-bookmark-remote default))
          (revision (consult-jj-bookmark-revision default)))
      (seq-find
       (lambda (candidate)
         (let ((bookmark (get-text-property 0 'consult-jj-bookmark candidate)))
           (and (equal revision (consult-jj-bookmark-revision bookmark))
                (or (null name)
                    (and (equal name (consult-jj-bookmark-name bookmark))
                         (equal remote (consult-jj-bookmark-remote bookmark)))))))
       candidates))))

(defun consult-jj-bookmark--prompt (candidates prompt &rest options)
  "Read from bookmark CANDIDATES with PROMPT and Consult OPTIONS."
  (apply #'consult--read candidates
         :prompt (or prompt "Jujutsu bookmarks: ")
         :category 'consult-jj-bookmark
         :annotate (consult-jj-annotator 'consult-jj-bookmark
                                         consult-jj-bookmark-annotations)
         :sort nil
         :history '(:input consult--line-history)
         options))

(defun consult-jj--collect-session-bookmarks (root _tier _source-rev)
  "Collect structured bookmarks under ROOT for a live session."
  (consult-jj-bookmark-collect root))

(defun consult-jj--present-session-bookmarks (bookmarks root)
  "Present structured BOOKMARKS as completion candidates in stack order in ROOT."
  ;; Give duplicate labels their suffixes before a change of stack can reorder them.
  (consult-jj-bookmark--stack-first (consult-jj-bookmark-candidates bookmarks) root))

(consult-jj-session-register-adapter
 'bookmark
 #'consult-jj--collect-session-bookmarks
 #'consult-jj--present-session-bookmarks)

;; TODO: Enable interactive usage
(defun consult-jj--read-remote-bookmark (root &optional prompt)
  "Read a remote bookmark known in ROOT using PROMPT."
  (let ((default-directory root)
        (refs (seq-filter (lambda (ref)
                            (and (consult-jj-bookmark-remote ref)
                                 (not (equal (consult-jj-bookmark-remote ref) "git"))
                                 (not (consult-jj-bookmark-absent-p ref))))
                          (consult-jj-bookmark-collect root))))
    (unless refs (user-error "No remote bookmarks found.  Fetch bookmarks with jj git fetch"))
    (consult-jj-read-bookmark refs (or prompt "Remote bookmark: "))))

(defun consult-jj-read-bookmark (bookmarks &optional prompt default)
  "Read and return one structured bookmark from BOOKMARKS, or nil.
PROMPT defaults to `Jujutsu bookmarks: '.  DEFAULT, when non-nil, is the
bookmark offered as the default candidate."
  (consult-jj-read-bookmark-live bookmarks prompt nil default))

(defconst consult-jj-bookmark-narrow
  '(:keys ((?l . "Local") (?r . "Remote")
           (?t . "Trunk") (?c . "Conflicted") (?m . "Mine"))
          :predicate consult-jj-bookmark--narrow-p)
  "Consult narrowing for bookmark candidates.")

(defun consult-jj-bookmark--narrow-p (candidate)
  "Match a bookmark or its display string CANDIDATE against the active key."
  (when-let* ((bookmark (if (stringp candidate)
                            (get-text-property 0 'consult-jj-bookmark candidate)
                          candidate))
              ((consult-jj-bookmark-p bookmark)))
    (pcase consult--narrow
      (?l (null (consult-jj-bookmark-remote bookmark)))
      (?r (consult-jj-bookmark-remote bookmark))
      (?t (consult-jj-bookmark-trunk-p bookmark))
      (?c (consult-jj-bookmark-conflicted-p bookmark))
      (?m (consult-jj-bookmark-mine-p bookmark)))))

(defun consult-jj-read-bookmark-live
    (bookmarks prompt &optional live-root default remote)
  "Read one of BOOKMARKS using PROMPT, or return nil.
With LIVE-ROOT, refresh the list there.  With REMOTE, only include bookmarks
from that remote when refreshing.
DEFAULT, when non-nil, is the bookmark offered as the default candidate."
  (when-let* ((candidates (consult-jj--present-session-bookmarks
                           bookmarks (or live-root default-directory))))
    (consult-jj-bookmark--prompt
     (if live-root
         (consult-jj-session-collection
          candidates live-root 'bookmark nil nil
          (when remote
            (lambda (fresh root)
              (consult-jj--present-session-bookmarks
               (seq-filter (lambda (bookmark)
                             (equal remote (consult-jj-bookmark-remote bookmark)))
                           fresh)
               root))))
       candidates)
     prompt
     :async-wrap #'consult-jj-session-async-wrap
     :narrow (and live-root consult-jj-bookmark-narrow)
     :require-match t
     :lookup (apply-partially #'consult--lookup-prop 'consult-jj-bookmark)
     :default (consult-jj-bookmark--default-candidate default candidates))))

(defun consult-jj-read-bookmark-name (bookmarks prompt require-match &optional initial)
  "Read a local bookmark name from BOOKMARKS with PROMPT and editable INITIAL.
When REQUIRE-MATCH is nil, also accept a new name.  Return plain text."
  (substring-no-properties
   (consult-jj-bookmark--prompt
    (consult-jj-bookmark--stack-first
     (mapcar #'consult-jj--bookmark-candidate bookmarks) default-directory)
    prompt
    :require-match require-match :initial initial)))

(defun consult-jj-bookmark-choose-name (attached root prompt &optional allow-new initial)
  "Choose among ATTACHED names with PROMPT, or browse local bookmarks in ROOT.
ALLOW-NEW permits a new name with INITIAL input in the fallback prompt."
  (let ((default-directory root))
    (pcase attached
      ('nil (let ((locals (consult-jj-bookmark-collect-local root)))
              (unless (or locals allow-new) (user-error "No local bookmarks found"))
              (consult-jj-read-bookmark-name locals prompt (not allow-new) initial)))
      (`(,only) (consult-jj-bookmark-name only))
      (_ (consult-jj-read-bookmark-name attached prompt t)))))

(defun consult-jj-bookmark-local-target-names (targets root prompt)
  "Resolve bookmark or commit TARGETS to distinct local names in ROOT.
Use PROMPT when a commit's bookmark must be selected."
  (delete-dups
   (mapcar (lambda (target)
             (cond ((consult-jj-commit-p target)
                    (consult-jj-bookmark-choose-name
                     (seq-remove #'consult-jj-bookmark-remote (consult-jj-bookmark-on-commit target))
                     root prompt))
                   ((and (consult-jj-bookmark-p target) (not (consult-jj-bookmark-remote target)))
                    (consult-jj-bookmark-name target))
                   (t (user-error "Select a local bookmark or commit"))))
           (ensure-list targets))))

(defun consult-jj-annotate-bookmark-change-identity (bookmark _candidate)
  "Return the change identity of BOOKMARK's target."
  (when-let* ((commit (consult-jj-bookmark-target-commit bookmark)))
    (let ((identity (consult-jj-format-revision-identity commit)))
      (unless (string-empty-p identity) identity))))

(defun consult-jj-annotate-bookmark-target-state (bookmark _candidate)
  "Describe a conflicted or absent target for BOOKMARK."
  (when-let* ((state (cond ((consult-jj-bookmark-conflicted-p bookmark)
                            "bookmark conflict")
                           ((consult-jj-bookmark-absent-p bookmark)
                            (if (consult-jj-bookmark-remote bookmark)
                                "unpushed"
                              "deleted locally")))))
    (propertize state 'face 'consult-jj-annotation-modified)))

(defun consult-jj-annotate-bookmark-tracking (bookmark _candidate)
  "Describe BOOKMARK's relationship to its tracking peers."
  (unless (or (consult-jj-bookmark-conflicted-p bookmark)
              (consult-jj-bookmark-absent-p bookmark))
    (when-let* ((status
                 (cond
                  ((consult-jj-bookmark-remote bookmark)
                   (if (consult-jj-bookmark-tracked-p bookmark)
                       (consult-jj-bookmark--tracking-status bookmark nil)
                     "untracked"))
                  ((consult-jj-bookmark-tracking-refs bookmark)
                   (mapconcat (lambda (ref)
                                (consult-jj-bookmark--tracking-status ref t))
                              (consult-jj-bookmark-tracking-refs bookmark) " · ")))))
      (propertize status 'face 'consult-jj-annotation-value))))

(defun consult-jj-bookmark--tracking-status (ref local-row)
  "Format tracking counts for REF from the local perspective if LOCAL-ROW."
  (let* ((remote-ahead (consult-jj-bookmark-tracking-ahead-count ref))
         (remote-behind (consult-jj-bookmark-tracking-behind-count ref))
         (ahead (consult-jj-bookmark--tracking-count
                 (if local-row remote-behind remote-ahead)))
         (behind (consult-jj-bookmark--tracking-count
                  (if local-row remote-ahead remote-behind)))
         (peer (if local-row (consult-jj-bookmark-remote ref)
                 (consult-jj-bookmark-name ref))))
    (cond ((and ahead behind) (format "%s ahead, %s behind %s" ahead behind peer))
          (ahead (format "%s ahead of %s" ahead peer))
          (behind (format "%s behind %s" behind peer))
          (local-row (concat "tracks " peer))
          (t "tracked"))))

(defun consult-jj-bookmark--tracking-count (bounds)
  "Return nonzero tracking BOUNDS as a count or lower bound."
  (pcase bounds
    (`(,lower ,upper)
     (cond ((not (equal lower upper)) (format "%d+" lower))
           ((> lower 0) (number-to-string lower))))))

(defun consult-jj-annotate-bookmark-working-copy-distance (bookmark _candidate)
  "Return the number of commits BOOKMARK is behind the working copy."
  (when-let* ((count (consult-jj-bookmark-working-copy-behind-count bookmark))
              ((> count 0)))
    (propertize (format "%d behind @" count) 'face 'consult-jj-annotation-number)))

(defun consult-jj-annotate-bookmark-target-description (bookmark _candidate)
  "Return the subject of BOOKMARK's target."
  (consult-jj-annotations-target-description (consult-jj-bookmark-target-commit bookmark)))

(defun consult-jj-annotate-bookmark-commit-id (bookmark candidate)
  "Return the commit ID of BOOKMARK's target for CANDIDATE."
  (when-let* ((commit (consult-jj-bookmark-target-commit bookmark)))
    (consult-jj-annotate-commit-id commit candidate)))

(defun consult-jj-annotate-bookmark-author (bookmark candidate)
  "Return the author of BOOKMARK's target for CANDIDATE."
  (when-let* ((commit (consult-jj-bookmark-target-commit bookmark)))
    (consult-jj-annotate-commit-author commit candidate)))

(defun consult-jj-annotate-bookmark-timestamp (bookmark candidate)
  "Return the age of BOOKMARK's target for CANDIDATE."
  (when-let* ((commit (consult-jj-bookmark-target-commit bookmark)))
    (consult-jj-annotate-commit-timestamp commit candidate)))

;;; Tag selection

(defcustom consult-jj-tag-annotations
  '(consult-jj-annotate-tag-change-identity
    consult-jj-annotate-tag-target-state
    consult-jj-annotate-tag-target-description)
  "Ordered field functions used to annotate tag candidates.
Each function receives a `consult-jj-tag' object and the original completion
candidate.  It returns one styled string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-tag-preview-style 'diff
  "Preview style used by `consult-jj-read-tag'.
The `diff' style uses the commit-log preview for a normal target.  The `none'
style disables preview."
  :type '(choice (const :tag "Diff" diff)
                 (const :tag "None" none))
  :group 'consult-jj)

(defcustom consult-jj-tag-function #'consult-jj-collect-tags
  "Function used by `consult-jj-tag' to collect tag candidates.
The function receives the repository root and must return a list of
`consult-jj-tag' objects."
  :type 'function
  :group 'consult-jj)

;;;###autoload
(defun consult-jj-tag ()
  "Select a Jujutsu tag and create a new child commit at its target."
  (interactive)
  (let* ((root (consult-jj-project-root))
         (default-directory root)
         (tags (funcall consult-jj-tag-function root)))
    (if (null tags)
        (message "No Jujutsu tags found.")
      (when-let* ((selected (consult-jj-tag--read tags nil root)))
        (consult-jj-create-commit root 'onto (list selected)))))
  nil)

(defun consult-jj-read-tag (tags &optional prompt)
  "Read and return one structured tag from TAGS, or nil.
PROMPT defaults to `Jujutsu tags: '."
  (consult-jj-tag--read tags prompt nil))

(defconst consult-jj-tag-narrow
  '(:keys ((?x . "Major") (?y . "Minor") (?z . "Patch"))
          :predicate consult-jj-tag--narrow-p)
  "Consult narrowing for tag candidates.")

(defun consult-jj-tag--narrow-p (candidate)
  "Match a tag or its display string CANDIDATE against the active key."
  (when-let* ((tag (if (stringp candidate)
                       (get-text-property 0 'consult-jj-tag candidate)
                     candidate))
              ((consult-jj-tag-p tag)))
    (memq (pcase consult--narrow
            (?x 'major)
            (?y 'minor)
            (?z 'patch))
          (consult-jj-tag-narrow-kinds tag))))

(defun consult-jj-tag--read (tags prompt live-root)
  "Read one of TAGS using PROMPT, or return nil.
When LIVE-ROOT is non-nil, register a refreshable tag session there."
  (let ((candidates (consult-jj-tag-candidates tags))
        (consult-async-split-styles-alist (copy-tree consult-async-split-styles-alist))
        (state (consult-jj-tag-preview-state)))
    (when candidates
      (cl-remf (alist-get (or consult-async-split-style 'none)
                          consult-async-split-styles-alist)
               :initial)
      (consult--read
       (if live-root
           (consult-jj-session-collection
            candidates live-root 'tag nil
            #'consult-jj-tag--collect-session-tags
            #'consult-jj-tag--present-session-tags)
         candidates)
       :prompt (or prompt "Jujutsu tags: ")
       :category 'consult-jj-tag
       :narrow consult-jj-tag-narrow
       :annotate (consult-jj-annotator 'consult-jj-tag
                                       consult-jj-tag-annotations)
       :require-match t
       :sort nil
       :lookup #'consult-jj-tag--lookup
       :state state
       :history '(:input consult--line-history)))))

(defun consult-jj-tag-candidates (tags)
  "Build completion candidates for structured TAGS in source order."
  (cl-loop for tag in tags
           for index from 0
           collect
           (let ((candidate
                  (consult--tofu-append
                   (consult-jj-tag-revision tag) index)))
             (add-text-properties 0 1 (list 'consult-jj-tag tag) candidate)
             candidate)))

(defun consult-jj-tag--lookup (selected candidates &rest _)
  "Return the tag object for SELECTED from CANDIDATES."
  (when-let* ((candidate (car (member selected candidates))))
    (get-text-property 0 'consult-jj-tag candidate)))

(defun consult-jj-tag--collect-session-tags (root _tier _source-rev)
  "Collect structured tags under ROOT for a live session."
  (funcall consult-jj-tag-function root))

(defun consult-jj-tag--present-session-tags (tags _root)
  "Present structured TAGS as completion candidates."
  (consult-jj-tag-candidates tags))

(consult-jj-session-register-adapter
 'tag
 #'consult-jj-tag--collect-session-tags
 #'consult-jj-tag--present-session-tags)

(defun consult-jj-tag-preview-state ()
  "Return the preview state selected by `consult-jj-tag-preview-style'."
  (pcase consult-jj-tag-preview-style
    ('diff
     (let ((preview (consult-jj-commit-diff-preview-state)))
       (lambda (action tag)
         (funcall preview action
                  (and tag (consult-jj-tag-target-commit tag))))))
    ('none nil)
    (style
     (user-error "consult-jj: Invalid tag preview style `%s'" style))))

(defun consult-jj-annotate-tag-change-identity (tag _candidate)
  "Return TAG's target change identity, or nil."
  (when-let* ((commit (consult-jj-tag-target-commit tag)))
    (when (or (consult-jj-commit-change-id-unique commit)
              (consult-jj-commit-short-change-id commit))
      (concat (consult-jj-format-change-id commit)
              (when (eq consult-jj-change-id-style 'unique)
                (make-string (string-width (or (consult-jj-commit-change-id-remainder commit) ""))
                             ?\s))))))

(defun consult-jj-annotate-tag-target-state (tag _candidate)
  "Return TAG's exceptional target state, or nil."
  (cond
   ((consult-jj-tag-conflicted-p tag)
    (propertize "conflicted" 'face 'consult-jj-annotation-modified))
   ((consult-jj-tag-targetless-p tag)
    (propertize "targetless or deleted" 'face 'consult-jj-annotation-modified))))

(defun consult-jj-annotate-tag-target-description (tag _candidate)
  "Return the first line of TAG's captured target description, or nil."
  (consult-jj-annotations-target-description (consult-jj-tag-target-commit tag)))

(defun consult-jj-annotate-tag-commit-id (tag candidate)
  "Return TAG's captured target commit ID, or nil.
CANDIDATE is the original completion display string."
  (when-let* ((commit (consult-jj-tag-target-commit tag)))
    (consult-jj-annotate-commit-id commit candidate)))

;;; Multi-source revision selection

(defvar consult-jj-revision-source-bookmark
  `(:name "Bookmark"
          :narrow ?b
          :consult-jj-narrow ,consult-jj-bookmark-narrow
          :category consult-jj-bookmark
          :annotate (lambda (candidate)
                      (consult-jj-annotation candidate 'consult-jj-bookmark
                                             consult-jj-bookmark-annotations))
          :items consult-jj-revision--bookmark-items
          :action consult-jj-revision--new-child)
  "Bookmark source used for revision selection.")

(defvar consult-jj-revision-source-tag
  `(:name "Tag"
          :narrow ?t
          :consult-jj-narrow ,consult-jj-tag-narrow
          :category consult-jj-tag
          :annotate (lambda (candidate)
                      (consult-jj-annotation candidate 'consult-jj-tag
                                             consult-jj-tag-annotations))
          :items consult-jj-revision--tag-items
          :state consult-jj-revision--tag-preview-state
          :action consult-jj-revision--new-child)
  "Tag source used for revision selection.")

(defvar consult-jj-revision-source-commit
  `(:name "Commit"
          :narrow ?c
          :consult-jj-narrow ,consult-jj-commit-narrow
          :category consult-jj-commit
          :annotate (lambda (candidate)
                      (consult-jj-annotation candidate 'consult-jj-commit
                                             consult-jj-commit-annotations))
          :async consult-jj-revision--commit-collection
          :state consult-jj-revision--commit-preview-state
          :action consult-jj-revision--new-child)
  "Commit source used for revision selection.")

(defcustom consult-jj-revision-sources
  '(consult-jj-revision-source-bookmark
    consult-jj-revision-source-tag
    consult-jj-revision-source-commit)
  "Ordered Consult sources used for revision selection.
Each symbol names a Consult source plist.  Sources run with
`default-directory' bound to the selected repository root.
Sources may be omitted, reordered, or extended without advice."
  :type '(repeat symbol)
  :group 'consult-jj)

;;;###autoload
(defun consult-jj-revision ()
  "Choose a Jujutsu revision and run its source's action.
With the default commit, bookmark, and tag sources, create a child
of the selected revision.  See `consult-jj-revision-sources'.
Type bm followed by SPC to show bookmarks on commits you authored."
  (interactive)
  (let ((root (file-name-as-directory (expand-file-name (consult-jj-project-root)))))
    (consult-jj-revision--select
     consult-jj-revision-sources "Jujutsu revisions: " root t))
  nil)

(defun consult-jj-read-revision (&optional prompt root)
  "Read and return one structured Jujutsu revision, or nil.
PROMPT defaults to `Jujutsu revisions: '.  ROOT defaults to the current
project root."
  (setq root
        (file-name-as-directory
         (expand-file-name (or root (consult-jj-project-root)))))
  (consult-jj-revision--select
   consult-jj-revision-sources
   (or prompt "Jujutsu revisions: ") root nil))

(defun consult-jj-revision--select (configured-sources prompt root live-p)
  "Read a revision from CONFIGURED-SOURCES under ROOT using PROMPT.
When LIVE-P is non-nil, register refreshable sessions for the sources."
  (let* ((default-directory root)
         (consult-async-split-style nil)
         (sources (cl-loop for source across (consult--multi-enabled-sources configured-sources)
                           for copy = (if live-p
                                          (consult-jj-revision--live-source source root)
                                        (plist-put (copy-sequence source) :action nil))
                           do (cl-remf copy :enabled)
                           collect copy))
         (selected
          (minibuffer-with-setup-hook #'consult-jj-revision--keep-source-predicate
            (consult-jj-read-with-revset
             #'consult--multi sources
             :keymap (consult-jj-revision--keymap sources)
             :narrow (when-let* ((keys (consult--multi-narrow sources)))
                       (list :keys keys :predicate #'always))
             :prompt prompt
             :require-match t
             :sort nil
             :history '(:input consult--line-history)))))
    (if (consult-jj-commit-p selected)
        (progn
          (when live-p (consult-jj-revision--act-on-revset-commit sources selected))
          selected)
      (consult-jj-revision--candidate-value (car selected)))))

(defun consult-jj-revision--keymap (sources)
  "Extend Consult narrowing with the filters of enabled SOURCES."
  (let ((map (make-sparse-keymap))
        filters)
    (dolist (source sources)
      (when-let* ((config (plist-get source :consult-jj-narrow)))
        (pcase-dolist (`(,key . ,name) (consult--multi-narrow (list source)))
          (pcase-dolist (`(,suffix . ,label) (plist-get config :keys))
            (push (list (string key suffix) (concat name " / " label)
                        (plist-get config :predicate))
                  filters)))))
    (keymap-set map "SPC"
                `(menu-item "" nil :filter
                            ,(apply-partially #'consult-jj-revision--narrow-space filters)))
    map))

(defun consult-jj-revision--narrow-space (filters _)
  "Return a narrowing command when the full input names one of FILTERS."
  (when-let* ((entry (assoc (minibuffer-contents-no-properties) filters)))
    (lambda ()
      (interactive)
      (apply #'consult-jj-revision--narrow entry))))

(defun consult-jj-revision--narrow (keys label predicate)
  "Narrow to KEYS using PREDICATE and display LABEL."
  (delete-minibuffer-contents)
  (let* ((source-key (aref keys 0))
         (filter-key (aref keys 1))
         (consult--narrow-config
          (list :keys (list (cons source-key label))
                :predicate
                (lambda (candidate)
                  (let ((consult--narrow filter-key)
                        (value (cdr (get-text-property 0 'multi-category candidate))))
                    (funcall predicate (consult-jj-revision--candidate-value value)))))))
    (consult-narrow source-key)))

(defun consult-jj-revision--keep-source-predicate ()
  "Keep Consult's source visibility check when narrowing has replaced the predicate."
  (when minibuffer-completion-predicate
    (setq-local minibuffer-completion-table
                (apply-partially #'completion-table-with-predicate
                                 minibuffer-completion-table minibuffer-completion-predicate t))
    (setq-local minibuffer-completion-predicate nil)))

(defun consult-jj-revision--act-on-revset-commit (sources commit)
  "Apply the enabled commit source's action to COMMIT after leaving the picker.
Use the standard commit source when SOURCES contains only other categories."
  (let ((source (cl-find 'consult-jj-commit sources
                         :key (lambda (src) (plist-get src :category)))))
    (when-let* ((action (plist-get (or source consult-jj-revision-source-commit) :action)))
      (funcall action commit))))

(defun consult-jj-revision--live-source (source root)
  "Return a refreshable copy of SOURCE for revisions under ROOT."
  (let* ((source (copy-sequence source))
         (items (plist-get source :items))
         (action (plist-get source :action))
         (collect (lambda (refresh-root _tier _source-rev)
                    (let ((default-directory refresh-root))
                      (consult-jj-revision--live-items
                       (if (functionp items) (funcall items) items))))))
    (when (plist-member source :items)
      (cl-remf source :items)
      (setq source
            (plist-put source :async
                       (consult-jj-session-collection
                        (funcall collect root nil nil) root 'revision nil collect
                        (lambda (candidates _root) candidates)))))
    (when action
      (setq source
            (plist-put source :action
                       (lambda (candidate)
                         (funcall action
                                  (consult-jj-revision--candidate-value
                                   candidate))))))
    source))

(defun consult-jj-revision--live-items (items)
  "Turn ITEMS into strings while retaining paired candidate values."
  (mapcar (lambda (item)
            (if (consp item)
                (let ((candidate (copy-sequence (car item))))
                  (put-text-property 0 (length candidate)
                                     'consult-jj-revision-value (cdr item)
                                     candidate)
                  candidate)
              item))
          items))

(defun consult-jj-revision--new-child (revision)
  "Create one new child commit at structured REVISION."
  (consult-jj-create-commit default-directory 'onto (list revision)))

(defun consult-jj-revision--tag-preview-state ()
  "Return a revision-source adapter for the configured tag preview state."
  (consult-jj-revision--preview-state #'consult-jj-tag-preview-state))

(defun consult-jj-revision--commit-preview-state ()
  "Return a revision-source adapter for the configured commit preview state."
  (consult-jj-revision--preview-state #'consult-jj-log-preview-state))

(defun consult-jj-revision--preview-state (constructor)
  "Adapt the preview state from CONSTRUCTOR to revision display candidates."
  (if-let* ((state (funcall constructor)))
      (lambda (action candidate)
        (funcall state action
                 (consult-jj-revision--candidate-value candidate)))
    #'ignore))

(defun consult-jj-revision--candidate-value (candidate)
  "Return the structured revision represented by CANDIDATE."
  (if (stringp candidate)
      (or (get-text-property 0 'consult-jj-revision-value candidate)
          (get-text-property 0 'consult-jj-bookmark candidate)
          (get-text-property 0 'consult-jj-tag candidate)
          (get-text-property 0 'consult-jj-commit candidate)
          candidate)
    candidate))

(defun consult-jj-revision--bookmark-items ()
  "Return structured bookmark revision items for `default-directory'."
  (consult-jj-bookmark-candidates
   (consult-jj-bookmark-collect default-directory)))

(defun consult-jj-revision--tag-items ()
  "Return tag revision candidates for `default-directory'."
  (let ((tags (funcall consult-jj-tag-function default-directory)))
    (consult-jj-tag-candidates tags)))

(defun consult-jj-revision--commit-collection (sink)
  "Send the expandable commit source for `default-directory' to SINK."
  (let* ((tier (car consult-jj-log-revsets))
         (commits (funcall consult-jj-log-function default-directory tier)))
    (funcall (consult-jj-session-collection
              (consult-jj-commit-candidates commits) default-directory 'log tier)
             sink)))

(provide 'consult-jj-revision)
;;; consult-jj-revision.el ends here
