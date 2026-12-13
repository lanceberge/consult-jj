;;; consult-jj-commit.el --- Create and rewrite commits -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Create, duplicate, edit, abandon, revert, squash, restore and split commits.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'consult-jj-core)
(require 'consult-jj-diff)
(require 'consult-jj-jj)
(require 'consult-jj-log)
(require 'consult-jj-queries)
(require 'consult-jj-revision)
(require 'consult-jj-ui)

;;; New commits and merges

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
  (setq root (or root (consult-jj-project-root)))
  (let ((default-directory root))
    (unless targets
      (when-let* ((target
                   (consult-jj-read-revision "New commit target: " root)))
        (setq targets (list target)))))
  (when targets
    (consult-jj-choose-placement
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
  (setq root (or root (consult-jj-project-root)))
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
  (setq root (or root (consult-jj-project-root)))
  (let ((default-directory root))
    (unless targets
      (when-let* ((target
                   (consult-jj-read-revision
                    (format "New commit %s: " placement) root)))
        (setq targets (list target)))))
  (when targets
    (consult-jj-create-commit root placement targets description no-edit))
  nil)

;;; Duplicate, abandon, revert and edit

(defcustom consult-jj-commit-abandon-confirm t
  "Whether to ask for confirmation before abandoning a commit."
  :type 'boolean
  :group 'consult-jj)

(defcustom consult-jj-commit-revert-confirm t
  "Whether to confirm the selected commits and destination before reverting."
  :type 'boolean
  :group 'consult-jj)

(defcustom consult-jj-edit-immutable-policy 'prompt
  "How `consult-jj-edit' handles an immutable revision.
The value `prompt' requests confirmation, `ignore' allows the edit without
confirmation, and `refuse' cancels it without confirmation."
  :type '(choice (const :tag "Prompt" prompt)
                 (const :tag "Ignore" ignore)
                 (const :tag "Refuse" refuse))
  :group 'consult-jj)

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
  (setq root (or root (consult-jj-project-root)))
  (let ((default-directory root))
    (setq source
          (or source
              (consult-jj-read-commit
               (funcall consult-jj-log-function root 'default)
               "Commit to duplicate: "))))
  (when source
    (cond
     ((eq placement 'choose)
      (consult-jj-choose-placement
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
  (setq root (or root (consult-jj-project-root)))
  (let ((default-directory root))
    (setq commit
          (or commit
              (consult-jj-read-commit
               (funcall consult-jj-log-function root 'default)
               "Commit to abandon: "))))
  (when commit
    (let ((commit-id
           (consult-jj-jj-resolve-single-revision
            (consult-jj-commit-id commit) root)))
      (when (or confirmed
                (null consult-jj-commit-abandon-confirm)
                (y-or-n-p (format "Abandon commit %s? " commit-id)))
        (setq root (file-name-as-directory (expand-file-name root)))
        (let ((consult-jj-commit-modified-root root))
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
  (let* ((root (file-name-as-directory (expand-file-name (or root (consult-jj-project-root)))))
         (default-directory root)
         (enable-recursive-minibuffers t)
         (confirm (and consult-jj-commit-revert-confirm
                       (not (and sources destination)))))
    (when-let* ((sources (or sources
                             (consult-jj-read-commit
                              (funcall consult-jj-log-function root 'default)
                              "Commit to revert: ")))
                (revisions (mapcar #'consult-jj-commit-id (ensure-list sources)))
                (destination (or destination
                                 (if current-prefix-arg
                                     (consult-jj-read-revision "Revert onto: " root)
                                   "@")))
                (onto (consult-jj-revision-id destination)))
      (when (or (not confirm)
                (y-or-n-p
                 (if (cdr revisions)
                     (format "Revert %d commits? " (length revisions))
                   (format "Revert commit %s? " (car revisions)))))
        (let ((output (apply #'consult-jj-jj-run root "revert" "--onto" onto
                             (cl-loop for rev in revisions
                                      append (list "--revision" rev)))))
          (unless (string-match-p "^No revisions to revert\\.$" output)
            (let ((consult-jj-commit-modified-root root))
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
  (let* ((root (file-name-as-directory (expand-file-name (consult-jj-project-root))))
         (default-directory root)
         (revision (or revision
                       (consult-jj-read-revision
                        "Revision to edit: " root))))
    (when revision
      (let* ((revision-id (consult-jj-revision-id revision))
             (immutable
              (consult-jj-jj-revision-immutable-p revision-id root))
             (ignore-immutable
              (and immutable
                   (or (eq consult-jj-edit-immutable-policy 'ignore)
                       (and (eq consult-jj-edit-immutable-policy 'prompt)
                            (consult-jj-confirm-ignore-immutable))))))
        (when (or (not immutable) ignore-immutable)
          (let ((consult-jj-commit-modified-root root))
            (apply #'consult-jj-jj-run root
                   (append (when ignore-immutable '("--ignore-immutable"))
                           (list "edit" revision-id)))
            (run-hooks 'consult-jj-commit-modified-hook)))))
    nil))

(defun consult-jj--complete-abandon (commit-id root)
  "Abandon COMMIT-ID under ROOT, asking before an immutable rewrite."
  (let ((result (consult-jj-jj-abandon commit-id root)))
    (when (and (eq result 'immutable)
               (consult-jj-confirm-ignore-immutable))
      (setq result (consult-jj-jj-abandon commit-id root t)))
    (unless (eq result 'immutable)
      (run-hooks 'consult-jj-commit-modified-hook))))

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
  (setq root (or root (consult-jj-project-root)))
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
  (let ((consult-jj-commit-modified-root root))
    (consult-jj-jj-duplicate
     (consult-jj-commit-id source) root
     (and destination (consult-jj-commit-id destination))
     placement)
    (run-hooks 'consult-jj-commit-modified-hook)))

;;; Restore, squash and split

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

;;;###autoload
(cl-defun consult-jj-restore (targets &key source-rev root)
  "Restore modified-file or modified-hunk TARGETS in Jujutsu.
TARGETS must be a homogeneous target set of structured modified files or
hunks.  Remove their introduced changes from SOURCE-REV, which defaults to
the working-copy commit `@'.  ROOT defaults through `consult-jj-project-root'.
`consult-jj-restore-immutable-policy' controls immutable source rewrites.
Interactively, restore all modified hunks in the current project."
  (interactive
   (let ((root (consult-jj-project-root)))
     (list (consult-jj-collect-hunks root) :source-rev "@" :root root)))
  (when (null targets)
    (user-error "consult-jj: Restore requires at least one target"))
  (unless (memq consult-jj-restore-immutable-policy '(prompt ignore refuse))
    (user-error "consult-jj: Invalid immutable policy `%s'"
                consult-jj-restore-immutable-policy))
  (let ((kind (consult-jj-modified-target-kind targets "Restore")))
    (setq source-rev (or source-rev "@"))
    (setq root
          (file-name-as-directory
           (expand-file-name (or root (consult-jj-project-root)))))
    (let ((default-directory root)
          (consult-jj-commit-modified-root root))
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
               (consult-jj-jj-resolve-single-revision (consult-jj-commit-id suggested) root t)))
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
`@'.  ROOT defaults through `consult-jj-project-root'.
If the destination has been rewritten, follow its unique visible successor.
`consult-jj-squash-immutable-policy' controls rewrites when either commit is
immutable."
  (interactive
   (let ((root (consult-jj-project-root)))
     (list (consult-jj-collect-hunks root) :root root)))
  (when (null targets)
    (user-error "consult-jj: Squash requires at least one target"))
  (unless (memq consult-jj-squash-immutable-policy '(prompt ignore refuse))
    (user-error "consult-jj: Invalid immutable policy `%s'"
                consult-jj-squash-immutable-policy))
  (let ((kind (consult-jj-modified-target-kind targets "Squash")))
    (setq source-rev (or source-rev "@"))
    (setq root
          (file-name-as-directory
           (expand-file-name (or root (consult-jj-project-root)))))
    (setq destination
          (if (and (called-interactively-p 'any) (null current-prefix-arg))
              "@-"
            (consult-jj--read-squash-destination root destination)))
    (when destination
      (let ((consult-jj-commit-modified-root root)
            (destination-id (consult-jj-jj-resolve-single-revision
                             (consult-jj-commit-id destination) root t)))
        (consult-jj--complete-squash
         destination
         (lambda ()
           (if (eq kind 'hunk)
               (consult-jj-jj-squash-hunks
                targets destination-id root nil source-rev)
             (consult-jj-jj-squash-files
              (mapcar #'consult-jj-modified-file-path targets)
              destination-id root nil source-rev)))
         (lambda ()
           (if (eq kind 'hunk)
               (consult-jj-jj-squash-hunks
                targets destination-id root t source-rev)
             (consult-jj-jj-squash-files
              (mapcar #'consult-jj-modified-file-path targets)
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
  (setq root (or root (consult-jj-project-root)))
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
                     (format "(%s)" (consult-jj-commit-id commit)))
                   source)
                  "|")
               (consult-jj-commit-id (car source)))))
        (setq destination
              (or destination
                  (consult-jj-read-commit
                   (funcall consult-jj-log-function root 'default) "Squash destination: ")))
        (when destination
          (setq destination
                (consult-jj-jj-resolve-single-revision
                 (consult-jj-commit-id destination) root t))
          (setq description-policy
                (consult-jj--resolve-squash-description
                 source destination description-policy root))
          (let ((consult-jj-commit-modified-root
                 (file-name-as-directory (expand-file-name root))))
            (consult-jj--complete-squash
             destination
             (lambda ()
               (consult-jj-jj-commit-squash
                source-revset destination description-policy root))
             (lambda ()
               (consult-jj-jj-commit-squash
                source-revset destination description-policy root t))))))))
  nil)

(defun consult-jj--complete-squash (destination operation ignore-operation)
  "Complete a squash into DESTINATION using the supplied operations.
OPERATION performs the ordinary mutation.  IGNORE-OPERATION performs it while
allowing immutable rewrites."
  (let ((result (funcall (if (eq consult-jj-squash-immutable-policy 'ignore)
                             ignore-operation
                           operation))))
    (when (and (eq consult-jj-squash-immutable-policy 'prompt)
               (eq result 'immutable)
               (consult-jj-confirm-ignore-immutable))
      (setq result (funcall ignore-operation)))
    (unless (eq result 'immutable)
      (pcase-let ((`(,short-change-id . ,conflicts) result))
        (let ((id (or short-change-id (consult-jj-commit-id destination))))
          (if (> conflicts 0)
              (message "squashed changes into %s with %d conflicts" id conflicts)
            (message "squashed changes into %s" id))))
      (run-hooks 'consult-jj-commit-modified-hook))))

(defun consult-jj--complete-restore (operation ignore-operation)
  "Complete Restore using OPERATION or immutable IGNORE-OPERATION."
  (let ((result
         (funcall
          (if (eq consult-jj-restore-immutable-policy 'ignore)
              ignore-operation
            operation))))
    (when (and (eq consult-jj-restore-immutable-policy 'prompt)
               (eq result 'immutable)
               (consult-jj-confirm-ignore-immutable))
      (setq result (funcall ignore-operation)))
    (unless (eq result 'immutable)
      (run-hooks 'consult-jj-commit-modified-hook))))

(defun consult-jj--restore-targets
    (targets kind source-rev root &optional ignore-immutable)
  "Restore TARGETS of KIND from SOURCE-REV under ROOT.
When IGNORE-IMMUTABLE is non-nil, permit rewriting an immutable source."
  (let ((operation
         (if (eq kind 'hunk)
             #'consult-jj-jj-restore-hunks
           #'consult-jj-jj-restore-files))
        (operation-targets
         (if (eq kind 'hunk)
             targets
           (mapcar #'consult-jj-modified-file-path targets))))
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
              (consult-jj-read-commit-description destination root))
             (source-descriptions
              (mapcar (lambda (commit) (consult-jj-read-commit-description commit root))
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
   (let ((root (consult-jj-project-root)))
     (list (consult-jj-collect-hunks root)
           :description nil :source-rev "@" :root root)))
  (when (null targets)
    (user-error "consult-jj: Split requires at least one target"))
  (unless (memq consult-jj-split-immutable-policy '(prompt ignore refuse))
    (user-error "consult-jj: Invalid Split immutable policy `%s'"
                consult-jj-split-immutable-policy))
  (let* ((source-rev (or source-rev "@"))
         (kind (consult-jj-modified-target-kind targets "Split"))
         (root (file-name-as-directory
                (expand-file-name (or root (consult-jj-project-root)))))
         (description (or description (read-string "Description: " "")))
         (final-description (consult-jj-transform-description description))
         (consult-jj-commit-modified-root root))
    (cl-labels
        ((split
           (ignore-immutable)
           (if (eq kind 'hunk)
               (consult-jj-jj-split-hunks
                targets final-description root source-rev ignore-immutable)
             (consult-jj-jj-split-files
              (mapcar #'consult-jj-modified-file-path targets)
              final-description root source-rev ignore-immutable))))
      (let ((result
             (split (eq consult-jj-split-immutable-policy 'ignore))))
        (when (and (eq consult-jj-split-immutable-policy 'prompt)
                   (eq result 'immutable)
                   (consult-jj-confirm-ignore-immutable))
          (setq result (split t)))
        (unless (eq result 'immutable)
          (run-hooks 'consult-jj-commit-modified-hook)))))
  nil)

(provide 'consult-jj-commit)
;;; consult-jj-commit.el ends here
