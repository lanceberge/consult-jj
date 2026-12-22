;;; consult-jj-core.el --- Shared records and process execution -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Define the records shared across features and run Jujutsu commands.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'project)
(require 'seq)
(require 'subr-x)

;;; Project and change notifications

(defgroup consult-jj nil
  "Browse Jujutsu changes with Consult."
  :group 'tools
  :prefix "consult-jj-")

(defcustom consult-jj-commit-modified-hook nil
  "Hook run after consult-jj successfully modifies commit history."
  :type 'hook
  :group 'consult-jj)

(defvar consult-jj-commit-modified-root nil
  "Repository root for the current commit-modification notification.")

(defun consult-jj-project-root ()
  "Return the current project root, or signal a `user-error'."
  (let ((project (project-current nil)))
    (unless project
      (user-error "consult-jj: No project found for %s" default-directory))
    (expand-file-name (project-root project))))

(defun consult-jj-confirm-ignore-immutable ()
  "Ask whether to ignore commit immutability for the operation."
  (y-or-n-p "Commit is immutable, ignore? "))

(defvar consult-jj-commit-actions nil
  "Alist of suggested keys and commands accepting one commit.
Extensions should use `consult-jj-register-commit-action' to add commands.")

(defvar consult-jj-commit-action-added-hook nil
  "Functions called with KEY and COMMAND when a commit action is registered.")

(defun consult-jj-register-commit-action (key command)
  "Offer COMMAND to integrations as a single-commit action on KEY.
KEY is a string in the format accepted by `kbd'."
  (unless (member (cons key command) consult-jj-commit-actions)
    (push (cons key command) consult-jj-commit-actions)
    (run-hook-with-args 'consult-jj-commit-action-added-hook key command)))

;;; Commit records

(cl-defstruct (consult-jj-commit
               (:constructor consult-jj-commit-create)
               (:copier nil))
  "One Jujutsu commit candidate.

CHANGE-ID and COMMIT-ID are full identifiers.  DESCRIPTION is retained
verbatim, including multiple lines.  AUTHOR-NAME, AUTHOR-EMAIL, and TIMESTAMP
describe authorship.  MINE-P indicates that the configured user is the author.
BOOKMARKS is a list of local bookmark names.  CURRENT-P
is non-nil for `@', and PARENT-P is non-nil for commits in `@-'.

SHORT-CHANGE-ID, CHANGE-ID-UNIQUE, CHANGE-ID-REMAINDER, SHORT-COMMIT-ID, and
CHANGE-OFFSET retain Jujutsu-formatted identity.  REMOTE-BOOKMARKS and TAGS
contain Jujutsu's non-redundant formatted reference names.  REMOTE-REFS
contains the structured remote bookmarks pointing to this commit, including
synchronized bookmarks.  LOCAL-REFS holds their local counterparts when
the collector supplies structured local bookmark targets.
WORKING-COPY-WORKSPACES names every workspace at this commit.  DIVERGENT-P,
IMMUTABLE-P, EMPTY-P, and CONFLICTED-P retain commit state.
GRAPH-PREFIX is ready-to-display compact Jujutsu topology, or nil.
TWO-LINE-GRAPH-PREFIX and TWO-LINE-GRAPH-CONTINUATION retain the opaque graph
rows used by the optional two-line commit presentation."
  change-id
  commit-id
  description
  author-name
  author-email
  timestamp
  bookmarks
  current-p
  parent-p
  short-change-id
  change-id-unique
  change-id-remainder
  short-commit-id
  change-offset
  remote-bookmarks
  tags
  working-copy-workspaces
  divergent-p
  immutable-p
  empty-p
  conflicted-p
  graph-prefix
  two-line-graph-prefix
  two-line-graph-continuation
  remote-refs
  local-refs
  mine-p)

(defun consult-jj-commit-id (commit)
  "Return COMMIT's full ID, or pass a revision string through unchanged."
  (cond
   ((stringp commit) commit)
   ((consult-jj-commit-p commit)
    (let ((commit-id (consult-jj-commit-commit-id commit)))
      (if (stringp commit-id)
          commit-id
        (user-error "Commit does not carry a full commit ID: %S" commit))))
   (t (user-error "Unsupported commit: %S" commit))))

;;; Hunk records

(cl-defstruct (consult-jj-hunk
               (:constructor consult-jj-hunk--create)
               (:copier nil))
  "One Jujutsu diff hunk.

SOURCE-REV identifies the revision the hunk came from and defaults to `@'.
OLD-PATH and NEW-PATH are the file's before/after paths.
STATUS is one of `modified', `added', `deleted', `renamed', `binary', or `mode'.

FILE-HEADER is the verbatim `diff --git' preamble; HUNK-HEADER the
verbatim `@@' line (nil for unsupported shapes).  LINES is a list of
`consult-jj-hunk-line'.  OLD-START/OLD-COUNT and NEW-START/NEW-COUNT are
the hunk ranges.  ADDED and REMOVED count changed lines.  SUPPORTED is
non-nil when the hunk carries textual changes that can be turned into a
patch.  CONFLICTED-P is non-nil when Jujutsu reports the containing file as
conflicted in the selected revision."
  (source-rev "@")
  old-path new-path status
  file-header hunk-header
  lines
  old-start old-count new-start new-count
  (added 0) (removed 0) supported conflicted-p)

(defun consult-jj-hunk-create (&rest arguments)
  "Create a modified hunk from keyword ARGUMENTS.
`:source-rev' defaults to `@'.  The obsolete `:root' keyword is ignored."
  (setq arguments (copy-sequence arguments))
  (cl-remf arguments :root)
  (unless (plist-get arguments :source-rev)
    (setq arguments (plist-put arguments :source-rev "@")))
  (apply #'consult-jj-hunk--create arguments))

(cl-defstruct (consult-jj-hunk-line
               (:constructor consult-jj-hunk-line-create)
               (:copier nil))
  "One line inside a hunk.
TYPE is `added', `removed', `context', or `no-newline'.  For content lines,
TEXT excludes the leading marker character; for `no-newline', it retains the
complete Git-format marker.  OLD-LINENO and NEW-LINENO are the line's number
on each side, nil where the line does not exist on that side."
  type text old-lineno new-lineno)

;;; Modified files

(cl-defstruct (consult-jj-modified-file
               (:constructor consult-jj-modified-file--create)
               (:copier nil))
  "One structured Jujutsu modified-file candidate.

SOURCE-REV identifies the revision the file came from and defaults to `@'.
BEFORE-PATH and AFTER-PATH are the file paths on each side of the change.
STATUS is the Jujutsu change status.  HUNKS retains the file's ordered
`consult-jj-hunk' objects.  ADDED and REMOVED are aggregate changed-line
counts.  CONFLICTED-P is non-nil when Jujutsu reports the file as conflicted
in the selected revision."
  (source-rev "@") before-path after-path status hunks
  (added 0) (removed 0) conflicted-p)

(defun consult-jj-modified-file-create (&rest arguments)
  "Create a modified file from keyword ARGUMENTS.
`:source-rev' defaults to `@'.  The obsolete `:root' keyword is ignored."
  (setq arguments (copy-sequence arguments))
  (cl-remf arguments :root)
  (unless (plist-get arguments :source-rev)
    (setq arguments (plist-put arguments :source-rev "@")))
  (apply #'consult-jj-modified-file--create arguments))

;;; Revisions and references

(cl-defstruct (consult-jj-bookmark
               (:constructor consult-jj-bookmark-create))
  "One Jujutsu bookmark candidate.

NAME is the local name portion.  REMOTE is nil for a local bookmark and the
exact remote name otherwise.  REVISION is the exact revision accepted by
Jujutsu.  TARGET preserves Jujutsu's serialized target data, including
conflicted targets.  TARGET-COMMIT is the fully populated normal target commit
when one exists.  CONFLICTED-P is non-nil when TARGET is conflicted.
TRUNK-P is non-nil when the normal target matches `trunk()'.
MINE-P is non-nil when the bookmark matches the Mine filter.
ABSENT-P marks a deletion or a bookmark awaiting its first push.
REMOTE-REFS lists the present remote copies of a local bookmark."
  name
  remote
  revision
  target
  target-commit
  conflicted-p
  tracked-p
  absent-p
  remote-refs
  tracking-refs
  tracking-ahead-count
  tracking-behind-count
  working-copy-behind-count
  trunk-p
  mine-p)

(cl-defstruct (consult-jj-tag
               (:constructor consult-jj-tag--create
                             (&key name remote revision target target-commit
                                   conflicted-p targetless-p
                              &aux (version-kind
                                    (consult-jj-tag--version-kind
                                     (or name (unless remote revision))))))
               (:copier nil))
  "One Jujutsu tag candidate.

NAME is the local name portion.  REMOTE is nil for a local tag and the exact
remote name otherwise.  REVISION is the exact revision accepted by Jujutsu.
TARGET preserves Jujutsu's serialized target data.  TARGET-COMMIT is the fully
populated normal target commit when one exists.  CONFLICTED-P is non-nil when
TARGET is conflicted.  TARGETLESS-P is non-nil when the tag has no target.
VERSION-KIND is `major', `minor', or `patch' for SemVer tags, nil otherwise.
NARROW-KINDS lists the categories whose predicates matched at creation."
  name
  remote
  revision
  target
  target-commit
  conflicted-p
  targetless-p
  version-kind
  narrow-kinds)

(defconst consult-jj-tag--semver-regexp
  (rx-let ((numeric-id (or "0" (seq (in "1-9") (* (in "0-9")))))
           (id-char (in "0-9A-Za-z-"))
           (prerelease-id (or numeric-id
                              (seq (* (in "0-9")) (in "A-Za-z-") (* id-char))))
           (dotted (id) (seq id (* "." id))))
    (rx string-start (optional "v")
        numeric-id "." (group numeric-id) "." (group numeric-id)
        (optional "-" (dotted prerelease-id))
        (optional "+" (dotted (+ id-char)))
        string-end))
  "Match a SemVer tag, capturing the minor and patch components.")

(defun consult-jj-tag--version-kind (name)
  "Return the SemVer classification of NAME, or nil for other tags."
  (let ((case-fold-search nil))
    (save-match-data
      (when (and (stringp name) (string-match consult-jj-tag--semver-regexp name))
        (cond
         ((not (equal (match-string 2 name) "0")) 'patch)
         ((not (equal (match-string 1 name) "0")) 'minor)
         (t 'major))))))

(defun consult-jj-tag-semver-major-p (tag)
  "Return non-nil if TAG has a SemVer with zero minor and patch."
  (eq (consult-jj-tag-version-kind tag) 'major))

(defun consult-jj-tag-semver-minor-p (tag)
  "Return non-nil if TAG has a SemVer with nonzero minor and zero patch."
  (eq (consult-jj-tag-version-kind tag) 'minor))

(defun consult-jj-tag-semver-patch-p (tag)
  "Return non-nil if TAG has a SemVer with nonzero patch."
  (eq (consult-jj-tag-version-kind tag) 'patch))

(defcustom consult-jj-tag-major-predicate #'consult-jj-tag-semver-major-p
  "Function deciding whether a tag matches the Major filter.
Called once per `consult-jj-tag' at creation.  Return non-nil to include it."
  :type 'function
  :group 'consult-jj)

(defcustom consult-jj-tag-minor-predicate #'consult-jj-tag-semver-minor-p
  "Function deciding whether a tag matches the Minor filter.
Called once per `consult-jj-tag' at creation.  Return non-nil to include it."
  :type 'function
  :group 'consult-jj)

(defcustom consult-jj-tag-patch-predicate #'consult-jj-tag-semver-patch-p
  "Function deciding whether a tag matches the Patch filter.
Called once per `consult-jj-tag' at creation.  Return non-nil to include it."
  :type 'function
  :group 'consult-jj)

(defun consult-jj-tag-create (&rest arguments)
  "Create a tag from keyword ARGUMENTS and cache its narrowing categories."
  (let ((tag (apply #'consult-jj-tag--create arguments)))
    (setf (consult-jj-tag-narrow-kinds tag)
          (delq nil (list (and (funcall consult-jj-tag-major-predicate tag) 'major)
                          (and (funcall consult-jj-tag-minor-predicate tag) 'minor)
                          (and (funcall consult-jj-tag-patch-predicate tag) 'patch))))
    tag))

(cl-defstruct (consult-jj-git-remote
               (:constructor consult-jj-git-remote-create)
               (:copier nil))
  "A Git remote and its associated bookmarks."
  name fetch-url push-url bookmarks)

(cl-defstruct (consult-jj-workspace
               (:constructor consult-jj-workspace-create)
               (:copier nil))
  "One attached Jujutsu workspace candidate.
NAME is its logical workspace name, ROOT is its absolute directory, and
WORKING-COPY is its structured working-copy commit.  ERROR-STATE is nil for a
healthy workspace, `:unrecorded' when Jujutsu has no recorded root, or
`:unresolvable' when Jujutsu cannot resolve the recorded root."
  name
  root
  working-copy
  error-state)

(defun consult-jj-revision-id (revision)
  "Return the Jujutsu argument for REVISION.
Commits use the selected version's full ID.  Bookmarks and tags keep
their symbolic names.  Revision strings pass through unchanged."
  (cond
   ((stringp revision) revision)
   ((consult-jj-bookmark-p revision)
    (let ((label (consult-jj-bookmark-revision revision))
          (name (consult-jj-bookmark-name revision))
          (remote (consult-jj-bookmark-remote revision)))
      (unless (stringp label)
        (user-error "Bookmark does not carry a revision: %S" revision))
      ;; A custom collector can supply its own revset instead of a display name.
      (if (equal label (if remote (concat name "@" remote) name))
          (concat (json-encode-string name) (and remote (concat "@" (json-encode-string remote))))
        label)))
   ((consult-jj-tag-p revision)
    (let ((name (consult-jj-tag-revision revision)))
      (if (stringp name)
          name
        (user-error "Tag does not carry a revision: %S" revision))))
   ((consult-jj-commit-p revision)
    (consult-jj-commit-id revision))
   (t (user-error "Unsupported revision: %S" revision))))

(defun consult-jj-bookmark-associate-remotes (bookmarks)
  "Attach same-name remote refs to local BOOKMARKS and return BOOKMARKS."
  (let ((by-name (make-hash-table :test #'equal)))
    (dolist (ref bookmarks)
      (when (consult-jj-bookmark-remote ref)
        (push ref (gethash (consult-jj-bookmark-name ref) by-name))))
    (dolist (ref bookmarks bookmarks)
      (unless (consult-jj-bookmark-remote ref)
        (let ((remotes (reverse (gethash (consult-jj-bookmark-name ref) by-name))))
          (setf (consult-jj-bookmark-tracking-refs ref)
                (cl-remove-if-not #'consult-jj-bookmark-tracked-p remotes)
                (consult-jj-bookmark-remote-refs ref)
                (cl-remove-if (lambda (remote)
                                (or (equal (consult-jj-bookmark-remote remote) "git")
                                    (consult-jj-bookmark-absent-p remote)))
                              remotes)))))))

(defun consult-jj-bookmark-local-refs-on-commit (commit)
  "Return the local refs captured on COMMIT."
  (or (and (> (length commit) (cl-struct-slot-offset 'consult-jj-commit 'local-refs))
           (consult-jj-commit-local-refs commit))
      (mapcar (lambda (name) (consult-jj-bookmark-create :name name :revision name))
              (consult-jj-commit-bookmarks commit))))

(defun consult-jj-bookmark-on-commit (commit)
  "Return local and distinct remote bookmarks captured on COMMIT.
Local bookmarks carry only remote copies pointing to this commit."
  (let* ((locals (consult-jj-bookmark-local-refs-on-commit commit))
         (names (mapcar #'consult-jj-bookmark-name locals))
         (refs (mapcar #'copy-sequence (append locals (consult-jj-commit-remote-refs commit)))))
    (dolist (ref refs)
      (when (and (consult-jj-commit-commit-id commit)
                 (equal (consult-jj-bookmark-target ref) (list (consult-jj-commit-commit-id commit))))
        (setf (consult-jj-bookmark-target-commit ref) commit)))
    (consult-jj-bookmark-associate-remotes refs)
    (seq-remove (lambda (ref)
                  (and (consult-jj-bookmark-remote ref)
                       (member (consult-jj-bookmark-name ref) names)))
                refs)))

(defun consult-jj-bookmark-target-id (bookmark)
  "Return BOOKMARK's single target commit ID when known."
  (or (when-let* ((commit (consult-jj-bookmark-target-commit bookmark)))
        (consult-jj-commit-commit-id commit))
      (pcase (consult-jj-bookmark-target bookmark)
        (`(,id) id))))

;;; History

(cl-defstruct (consult-jj-file-history-entry
               (:constructor consult-jj-file-history-entry-create)
               (:copier nil))
  "A structured commit and repository-relative file in its history."
  commit file)

(cl-defstruct (consult-jj-operation
               (:constructor consult-jj-operation-create)
               (:copier nil))
  "One structured Jujutsu operation-log entry."
  id short-id parent-ids description time-start time-end duration
  user workspace attributes
  snapshot-p current-p root-p)

(cl-defstruct (consult-jj-operation-file (:constructor consult-jj-operation-file-create))
  "A changed path staged by Jujutsu for an operation comparison."
  path left right from to)

(cl-defstruct consult-jj-evolution-entry
  "A historical commit version and the operation that created it."
  commit-id operation-id description time snapshot-p)

;;; File and hunk targets

(cl-defstruct (consult-jj-conflicted-file (:constructor consult-jj-conflicted-file-create))
  "A conflicted path and its resolution state at a particular revision."
  source-rev path sides contents blocks unsupported description
  commit-id change-id workspace receipt block-ids)

(cl-defstruct (consult-jj-conflicted-hunk (:constructor consult-jj-conflicted-hunk-create))
  "One conflict block within a conflicted file."
  file ordinal range line excerpt working-snapshot (state 'unresolved))

(defun consult-jj-modified-target-kind (targets operation)
  "Return the homogeneous kind of TARGETS for OPERATION.
The result is either `file' or `hunk'."
  (cond
   ((cl-every #'consult-jj-modified-file-p targets) 'file)
   ((cl-every #'consult-jj-hunk-p targets) 'hunk)
   (t
    (user-error
     "consult-jj: %s targets must be homogeneous structured modified files or hunks"
     operation))))

(defun consult-jj-modified-file-path (file)
  "Return FILE's current operation path."
  (or (consult-jj-modified-file-after-path file)
      (consult-jj-modified-file-before-path file)
      (user-error "consult-jj: Modified-file target has no path")))

;;; Jujutsu processes

(defcustom consult-jj-jj-executable "jj"
  "Name of, or path to, the Jujutsu executable."
  :type 'string
  :group 'consult-jj)

(defconst consult-jj-jj-global-flags '("--no-pager" "--color" "never")
  "Switches passed to every jj invocation so output is plain and parseable.")

(defun consult-jj-jj-file-pattern (path)
  "Return a literal single-file fileset for PATH in jj's working directory."
  (concat "file:" (json-encode-string path)))

(defun consult-jj-jj-stdout (root args &optional reject-diagnostics)
  "Return stdout from running jj ARGS in ROOT, reporting stderr on failure.
With REJECT-DIAGNOSTICS, also fail if jj writes to stderr on success."
  (let* ((default-directory root)
         (stderr (make-nearby-temp-file "consult-jj-stderr-")))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'process-file consult-jj-jj-executable nil (list t stderr) nil
                               (append consult-jj-jj-global-flags args))))
            (unless (and (equal status 0)
                         (or (not reject-diagnostics)
                             (zerop (file-attribute-size (file-attributes stderr)))))
              (erase-buffer)
              (insert-file-contents stderr)
              (let ((diagnostic (string-trim (buffer-string))))
                (if (equal status 0)
                    (user-error "consult-jj: %s" diagnostic)
                  (user-error "Consult-jj: jj failed (%s): %s" status diagnostic))))
            (buffer-string)))
      (delete-file stderr))))

(defun consult-jj-jj-file-contents (root revision file)
  "Read FILE at REVISION in ROOT without user-configured file headers."
  (consult-jj-jj-stdout
   root (list "--ignore-working-copy" "--config" "templates.file_show=''"
              "file" "show" "--revision" revision "--" (consult-jj-jj-file-pattern file))))

(defun consult-jj-jj-run (root &rest args)
  "Run jj with ARGS in ROOT and return combined stdout and stderr.
Use `consult-jj-jj-stdout' when the output will be parsed."
  (let ((default-directory root))
    (with-temp-buffer
      (let ((status (apply #'process-file consult-jj-jj-executable nil t nil
                           (append consult-jj-jj-global-flags args))))
        (unless (and (integerp status) (zerop status))
          (user-error "Consult-jj: jj failed: %s"
                      (string-trim (buffer-string))))
        (buffer-string)))))

(provide 'consult-jj-core)
;;; consult-jj-core.el ends here
