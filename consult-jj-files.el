;;; consult-jj-files.el --- Files and their history -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Visit revisions of files and browse their modified files and hunks.

;;; Code:

(require 'cl-lib)
(require 'consult)
(require 'project)
(require 'subr-x)
(require 'consult-jj-core)
(require 'consult-jj-diff)
(require 'consult-jj-jj)
(require 'consult-jj-log)
(require 'consult-jj-revision)
(require 'consult-jj-ui)

;;; Files at a revision

(defcustom consult-jj-view-file-buffer-name "*consult-jj-revision-file*"
  "Name of the reusable buffer used for revision file views."
  :type 'string
  :group 'consult-jj)

;;;###autoload
(defun consult-jj-view-file-in-revision (&optional revision file root)
  "Display FILE's complete contents at REVISION in a read-only buffer.
Interactively, choose a revision, then a path from that revision's tree.
REVISION can be a commit, bookmark, tag, or revision string.
ROOT defaults to the current repository."
  (interactive)
  (let* ((root (or root (consult-jj-project-root)))
         (default-directory root))
    (when-let* ((revision (or revision (consult-jj-read-revision "Revision: " root)))
                (source (consult-jj-revision-id revision))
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
  (let* ((root (or root (consult-jj-project-root)))
         (default-directory root))
    (when-let* ((revision (or revision (consult-jj-read-revision "Restore from: " root)))
                (source (consult-jj-revision-id revision))
                (files (or files (consult-jj--read-file-at-revision source root))))
      (apply #'consult-jj-jj-run root "restore" "--from" source "--into" "@" "--"
             (mapcar #'consult-jj-jj-file-pattern (ensure-list files)))
      (let ((consult-jj-commit-modified-root root))
        (run-hooks 'consult-jj-commit-modified-hook)))))

(defcustom consult-jj-file-untrack-confirm t
  "Whether to confirm untracking."
  :type 'boolean
  :group 'consult-jj)

(defcustom consult-jj-file-untrack-ignore 'never
  "When to add missing ignore rules before untracking.
`prompt' asks once per selection even if `consult-jj-file-untrack-confirm'
is nil."
  :type '(choice (const never) (const prompt) (const always))
  :group 'consult-jj)

(defcustom consult-jj-file-untrack-ignore-file ".gitignore"
  "Ignore file to update.  Only colocated workspaces support .git/info/exclude."
  :type '(choice (const ".gitignore") (const ".git/info/exclude"))
  :group 'consult-jj)

;;;###autoload
(defun consult-jj-file-untrack (&optional files root)
  "Stop tracking FILES at ROOT and keep them on disk.
FILES accepts paths, modified files or conflicted files, singly or as a list.
Use the visited file.  With a prefix or no visited file, call
`consult-jj-find-file-command'.
See `consult-jj-file-untrack-confirm', `consult-jj-file-untrack-ignore',
`consult-jj-file-untrack-ignore-file' and `consult-jj-commit-modified-hook'."
  (interactive)
  (let* ((paths (mapcar #'consult-jj--untrack-path (consult-jj-file-targets files)))
         (default-directory (if (and (not root) (file-name-absolute-p (car paths)))
                                (file-name-directory (car paths))
                              default-directory))
         (root (file-name-as-directory (expand-file-name (or root (consult-jj-project-root)))))
         (filesets (delete-dups (consult-jj-jj-exact-filesets paths root)))
         (missing (when (memq consult-jj-file-untrack-ignore '(prompt always))
                    (consult-jj--unignored-paths root paths)))
         (selection (if (cdr filesets) (format "%d files" (length filesets)) (car paths)))
         (prompt (cond
                  ((and missing (eq consult-jj-file-untrack-ignore 'prompt))
                   (format "Add missing rules to %s and untrack %s? "
                           consult-jj-file-untrack-ignore-file selection))
                  (consult-jj-file-untrack-confirm (format "Untrack %s? " selection)))))
    (when (or (not prompt) (y-or-n-p prompt))
      (let ((output (consult-jj--untrack-files root filesets missing))
            (consult-jj-commit-modified-root root))
        (unless (string-blank-p output)
          (message "%s" (string-trim output)))
        (run-hooks 'consult-jj-commit-modified-hook)))))

(defun consult-jj--untrack-path (file)
  "Return FILE's working-copy path, rejecting historical and deleted files."
  (if (stringp file) file
    (let ((path (pcase file
                  ((cl-struct consult-jj-modified-file (source-rev "@") after-path) after-path)
                  ((cl-struct consult-jj-conflicted-file (source-rev "@") path) path))))
      (unless path
        (user-error "consult-jj: Only files in the working copy can be untracked"))
      (concat "./" path))))

(defun consult-jj--unignored-paths (root paths)
  "Return unique PATHS under ROOT without a matching ignore rule."
  (let* ((default-directory root)
         (paths (delete-dups
                 (cl-loop for path in paths
                          for file = (expand-file-name path root)
                          unless (or (file-symlink-p file) (file-regular-p file))
                          do (user-error "Expected a file: %s" path)
                          collect (concat "./" (file-relative-name file root)))))
         (git-dir (string-trim-right
                   (consult-jj-jj-stdout root '("--ignore-working-copy" "git" "root"))))
         (coding-system-for-write 'utf-8-unix)
         (coding-system-for-read 'utf-8-unix)
         (input (make-nearby-temp-file "consult-jj-paths-")))
    (unwind-protect
        (with-temp-buffer
          (write-region (concat (string-join paths "\0") "\0") nil input nil 'silent)
          (unless (memq (process-file "git" input '(t nil) nil "--git-dir" git-dir "--work-tree=."
                                      "check-ignore" "--no-index" "-z" "--stdin")
                        '(0 1))
            (user-error "Cannot check ignore rules in %s" root))
          (let ((ignored (split-string (buffer-string) "\0" t)))
            (cl-loop for path in paths unless (member path ignored)
                     collect (substring path 2))))
      (delete-file input))))

(defun consult-jj--untrack-files (root filesets missing)
  "Untrack FILESETS at ROOT and roll back MISSING rules on failure."
  (let* ((file (and missing (consult-jj--untrack-ignore-file root)))
         (original (and file (consult-jj--ignore-file-contents file)))
         (addition (and file (consult-jj--ignore-rules missing original)))
         output)
    (when file
      (let ((coding-system-for-write 'no-conversion))
        (write-region addition nil file t 'silent nil (unless original 'excl))))
    (unwind-protect
        (setq output (apply #'consult-jj-jj-run root "file" "untrack" "--" filesets))
      (when (and file (not output)
                 (equal (consult-jj--ignore-file-contents file) (concat original addition)))
        (if original
            (let ((coding-system-for-write 'no-conversion))
              (write-region original nil file nil 'silent))
          (delete-file file))
        (when (equal consult-jj-file-untrack-ignore-file ".gitignore")
          (consult-jj-jj-run root "util" "snapshot"))))
    (when-let* ((file)
                (buffer (find-buffer-visiting file))
                ((not (buffer-modified-p buffer))))
      (with-current-buffer buffer (revert-buffer t t t)))
    output))

(defun consult-jj--untrack-ignore-file (root)
  "Return the ignore file under ROOT if it is safe to edit."
  (let* ((name consult-jj-file-untrack-ignore-file)
         (file (expand-file-name name root)))
    (when (and (equal name ".git/info/exclude")
               (not (file-directory-p (expand-file-name ".git" root))))
      (user-error "Local exclusions require a colocated workspace"))
    (when (or (not (member name '(".gitignore" ".git/info/exclude")))
              (file-symlink-p file)
              (not (file-in-directory-p file root))
              (and (file-exists-p file) (not (file-regular-p file))))
      (user-error "Cannot safely update %s" file))
    (when (find-buffer-visiting file #'buffer-modified-p)
      (user-error "Save unsaved changes to %s before untracking" file))
    file))

(defun consult-jj--ignore-file-contents (file)
  "Read FILE as bytes, returning nil if it does not exist."
  (when (file-exists-p file)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (buffer-string))))

(defun consult-jj--ignore-rules (paths original)
  "Encode literal PATHS as rules to append to ORIGINAL ignore file bytes."
  (let* ((newline (if (and original (string-search "\r\n" original)) "\r\n" "\n"))
         (prefix (when (and original (not (string-empty-p original))
                            (not (string-suffix-p "\n" original)))
                   newline)))
    (encode-coding-string
     (concat prefix (mapconcat #'consult-jj--ignore-pattern paths newline) newline)
     'utf-8-unix)))

(defun consult-jj--ignore-pattern (path)
  "Return a root-anchored ignore rule matching literal PATH."
  (when (string-match-p "[\r\n]" path)
    (user-error "Cannot write an ignore rule for a path containing a line break"))
  (concat "/" (replace-regexp-in-string "[][\\*? ]" (lambda (char) (concat "\\" char))
                                        path t t)))

(defun consult-jj--read-file-at-revision (revision root)
  "Read one file from REVISION's tree under ROOT."
  (let ((files (consult-jj-revision-paths root revision)))
    (if files
        (consult--read (mapcar (lambda (path)
                                 (propertize path 'consult-jj-revision-file
                                             (cons revision root)))
                               files)
                       :prompt "File at revision: "
                       :require-match t
                       :category 'consult-jj-revision-file
                       :state (consult-jj-revision-file-preview-state
                               root revision))
      (message "No files found at revision `%s'." revision)
      nil)))

(defun consult-jj-revision-file-preview-state (root source-rev)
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
            (consult-jj-modified-file-path candidate) root buffer))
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
  (consult-jj-file-content-buffer
   (consult-jj-jj-file-contents root revision file) file root buffer))

;;; Modified files and hunks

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

;;;###autoload
(defun consult-jj-modified-files-in-commit (&optional commit initial-narrow)
  "Pick a modified file introduced by structured source COMMIT.
When COMMIT is nil, read one through the shared structured commit reader.
INITIAL-NARROW is the Consult narrow key to activate when the picker opens."
  (interactive)
  (let ((root (consult-jj-project-root)))
    (let ((default-directory root))
      (setq commit
            (or commit
                (consult-jj-read-commit
                 (funcall consult-jj-log-function root 'default)
                 "Source commit: "))))
    (when commit
      (consult-jj--browse-modified-files
       root (consult-jj-commit-id commit) initial-narrow))))

;;;###autoload
(defun consult-jj-modified-files (&optional initial-narrow)
  "Pick a modified file in the current project with Consult preview.
Type c SPC for conflicted files, n SPC for new files, r SPC for renamed
files, or d SPC for deleted files.  INITIAL-NARROW specifies a Consult
narrow key to activate when the picker opens.
Files come from the Jujutsu working-copy commit `@'.  With a universal prefix,
prompt for a source commit and browse the files introduced by that commit."
  (interactive)
  (if (equal current-prefix-arg '(4))
      (consult-jj-modified-files-in-commit nil initial-narrow)
    (consult-jj--browse-modified-files (consult-jj-project-root) "@" initial-narrow)))

(defun consult-jj--browse-modified-files (root source-rev &optional initial-narrow)
  "Visit a file modified by SOURCE-REV under ROOT with INITIAL-NARROW active."
  (when-let* ((selected (consult-jj-read-modified-file root source-rev initial-narrow))
              (path (consult-jj-modified-file-path selected))
              (revision (consult-jj-modified-file-source-rev selected)))
    (let ((default-directory root))
      (if (equal revision "@")
          (find-file (expand-file-name path root))
        (consult-jj-show-file-in-revision revision path)))))

(defun consult-jj-read-modified-file (root source-rev &optional initial-narrow)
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
         (consult-jj-session-collection
          candidates root 'modified-file nil
          #'consult-jj--collect-session-modified-files
          #'consult-jj--present-session-files
          source-rev
          (unless (equal source-rev "@") #'consult-jj--live-file-source))
         :prompt "Modified files: "
         :async-wrap #'consult-jj-session-async-wrap
         :category 'consult-jj-modified-file
         :annotate (consult-jj-annotator 'consult-jj-modified-file
                                         consult-jj-file-annotations)
         :require-match t
         :sort nil
         :narrow '(:keys ((?c . "Conflicted") (?n . "New")
                          (?r . "Renamed") (?d . "Deleted"))
                         :predicate consult-jj--modified-file-narrow-p)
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
  (let ((root (consult-jj-project-root)))
    (let ((default-directory root))
      (setq commit
            (or commit
                (consult-jj-read-commit
                 (funcall consult-jj-log-function root 'default)
                 "Source commit: "))))
    (when commit
      (consult-jj--browse-modified-hunks
       root (consult-jj-commit-id commit)))))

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
     (consult-jj-project-root)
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
                    (consult-jj-session-collection
                     candidates root 'modified-hunk nil
                     #'consult-jj--collect-session-modified-files
                     (lambda (files root)
                       (setq candidates
                             (consult-jj--present-session-hunks
                              (if paths
                                  (cl-remove-if-not
                                   (lambda (file)
                                     (member (consult-jj-modified-file-path file)
                                             paths))
                                   files)
                                files)
                              root)))
                     source-rev
                     (unless (equal source-rev "@") #'consult-jj--live-file-source))
                    :prompt "Modified hunks: "
                    :async-wrap #'consult-jj-session-async-wrap
                    :category 'consult-jj-modified-hunk
                    :annotate (consult-jj-annotator 'consult-jj-hunk
                                                    consult-jj-hunk-annotations)
                    :require-match t
                    :sort nil
                    :lookup #'consult-jj--lookup-hunk
                    :history '(:input consult--line-history)
                    :state
                    (consult-jj--modified-hunk-preview-state
                     (lambda () candidates) root source-rev))))
        (consult-jj-visit-hunk selected root))))))

(defun consult-jj--collect-session-modified-files (root _tier source-rev)
  "Collect structured modified files from SOURCE-REV under ROOT."
  (consult-jj-collect-modified-files root source-rev))

(defun consult-jj--live-file-source (revision root)
  "Find the current version of a live file or hunk picker's REVISION in ROOT."
  (consult-jj-jj-resolve-single-revision revision root 'if-unique))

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

(defun consult-jj--modified-file-narrow-p (candidate)
  "Return non-nil if CANDIDATE matches the active narrowing key."
  (let ((file (get-text-property 0 'consult-jj-modified-file candidate)))
    (pcase consult--narrow
      (?c (consult-jj-modified-file-conflicted-p file))
      (?n (eq (consult-jj-modified-file-status file) 'added))
      (?r (eq (consult-jj-modified-file-status file) 'renamed))
      (?d (memq (consult-jj-modified-file-status file) '(removed deleted))))))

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

(consult-jj-session-register-adapter
 'modified-file
 #'consult-jj--collect-session-modified-files
 #'consult-jj--present-session-files)

(consult-jj-session-register-adapter
 'modified-hunk
 #'consult-jj--collect-session-modified-files
 #'consult-jj--present-session-hunks)

(defun consult-jj--modified-file-preview-state (groups root source-rev)
  "Return the configured modified-file preview state for GROUPS.
GROUPS is an alist of absolute file names to captured hunks.  ROOT and
SOURCE-REV identify the source used by content previews."
  (pcase consult-jj-modified-files-preview-style
    ('diff
     (consult-jj-diff-preview-state
      (lambda (file)
        (consult-jj-hunk->diff
         (if (consult-jj-modified-file-p file)
             (consult-jj-modified-file-hunks file)
           (cdr
            (assoc-string
             (or (get-text-property 0 'consult-jj-file file) file)
             groups)))))
      consult-jj-diff-preview-buffer-name))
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
       (consult-jj-revision-file-preview-state root source-rev)))
    ('none nil)
    (style
     (user-error "consult-jj: Invalid modified-file preview style `%s'" style))))

(defun consult-jj--modified-hunk-preview-state (candidates root source-rev)
  "Return the configured modified-hunk preview state for CANDIDATES.
ROOT and SOURCE-REV identify the source used by content previews."
  (pcase consult-jj-modified-hunks-preview-style
    ('diff
     (consult-jj-diff-preview-state
      (lambda (hunk) (consult-jj-hunk->diff (list hunk)))
      consult-jj-diff-preview-buffer-name))
    ('visit
     (if (equal source-rev "@")
         (consult-jj--hunk-state candidates)
       (consult-jj-revision-file-preview-state root source-rev)))
    ('none nil)
    (style
     (user-error "consult-jj: Invalid modified-hunk preview style `%s'" style))))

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
When ROOT is nil, resolve it through `consult-jj-project-root'."
  (setq root (or root (consult-jj-project-root)))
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

;;; File history

;;;###autoload
(defun consult-jj-view-diff-in-revision (&optional revision file)
  "Display the patch for FILE introduced by REVISION.
Interactively, choose a revision, then choose among the files it modified.
REVISION can be a commit, bookmark, tag, or revision string.  FILE is a path."
  (interactive)
  (let* ((root (consult-jj-project-root))
         (default-directory root))
    (setq revision
          (or revision (consult-jj-read-revision "Revision: " root)))
    (when revision
      (setq revision (consult-jj-revision-id revision))
      (let ((hunks (if file
                       (consult-jj-diff-read-hunks
                        root nil revision (consult-jj-jj-exact-filesets (list file) root))
                     (when-let* ((selected (consult-jj-read-modified-file root revision)))
                       (consult-jj-modified-file-hunks selected)))))
        (cond (hunks (consult-jj-diff-display-hunks hunks root))
              (file (message "No change found for `%s' at revision `%s'." file revision)
                    nil))))))

(defcustom consult-jj-timemachine-preview-style 'contents
  "Preview style for a file across its modifying commits."
  :type '(choice (const :tag "File contents" contents)
                 (const :tag "None" none))
  :group 'consult-jj)

;;;###autoload
(defun consult-jj-timemachine (&optional file prefix)
  "Browse commits modifying FILE in the invoking Jujutsu repository.
Select a commit to display the patch it introduced for FILE.
The narrowing keys are the same as in `consult-jj-log'.
Interactively, use the visited file.  With a universal PREFIX, choose a
project file.  File previews start at the current line when possible."
  (interactive (list nil current-prefix-arg))
  (when (integerp prefix)
    (user-error "consult-jj: Numeric prefixes are not valid for file history"))
  (let* ((root (file-name-as-directory (expand-file-name (consult-jj-project-root))))
         (default-directory root)
         (chosen
          (or file
              (if prefix
                  (let ((project (project-current t root)))
                    (expand-file-name
                     (completing-read "File: " (project-files project) nil t)
                     (project-root project)))
                (or buffer-file-name
                    (user-error "consult-jj: Current buffer does not visit a file")))))
         (absolute (expand-file-name chosen))
         (_inside
          (unless (file-in-directory-p absolute root)
            (user-error "consult-jj: File is outside the invoking repository: %s"
                        chosen)))
         (relative (file-relative-name absolute root))
         (commits (consult-jj-file-history--collect root nil relative)))
    (if (null commits)
        (message "No commits modified %s" relative)
      (when-let* ((selected (consult-jj--read-file-history
                             commits relative root)))
        (let ((default-directory root))
          (consult-jj-view-diff-in-revision
           (consult-jj-commit-id
            (consult-jj-file-history-entry-commit selected))
           (consult-jj-file-history-entry-file selected))))))
  nil)

(defun consult-jj--read-file-history (commits file root)
  "Read a file-history entry for FILE from COMMITS under ROOT."
  (let ((candidates (consult-jj-file-history--candidates commits file))
        (default-directory root))
    (consult--read
     (consult-jj-session-collection
      candidates root 'file-history nil
      #'consult-jj-file-history--collect
      (lambda (refreshed _root)
        (consult-jj-file-history--candidates refreshed file))
      file)
     :prompt (format "Commits for %s: " file)
     :async-wrap #'consult-jj-session-async-wrap
     :category 'consult-jj-file-history-entry
     :annotate (consult-jj-annotator 'consult-jj-commit
                                     consult-jj-commit-annotations)
     :require-match t
     :sort nil
     :narrow consult-jj-commit-narrow
     :lookup #'consult-jj-file-history--lookup
     :history '(:input consult--line-history)
     :state (consult-jj-file-history--preview-state root))))

(defun consult-jj-file-history--collect (root _tier file)
  "Collect COMMITS under ROOT whose introduced change modifies FILE."
  (let* ((fileset (car (consult-jj-jj-exact-filesets (list file) root)))
         (revset (format "all() & files(%s)" fileset)))
    (funcall consult-jj-log-function root revset)))

(defun consult-jj-file-history--candidates (commits file)
  "Build file-history candidates from COMMITS and FILE in source order."
  (cl-loop for commit in commits
           for index from 0
           for entry = (consult-jj-file-history-entry-create
                        :commit commit :file file)
           for candidate = (consult--tofu-append
                            (consult-jj-commit-subject commit) index)
           do (add-text-properties
               0 1 (list 'consult-jj-file-history-entry entry
                         'consult-jj-commit commit) candidate)
           collect candidate))

(defun consult-jj-file-history--lookup (selected candidates &rest _)
  "Return SELECTED's file-history entry from CANDIDATES."
  (when-let* ((candidate (car (member selected candidates))))
    (get-text-property 0 'consult-jj-file-history-entry candidate)))

(defun consult-jj-file-history--preview-state (root)
  "Return a transient preview state for file-history entries in ROOT."
  (pcase consult-jj-timemachine-preview-style
    ('none nil)
    ('contents
     (let ((preview (consult--buffer-preview))
           (line (line-number-at-pos nil t))
           (column (current-column))
           buffer)
       (lambda (action entry)
         (when (and (eq action 'preview) entry)
           (unless (buffer-live-p buffer)
             (setq buffer
                   (generate-new-buffer consult-jj-log-preview-buffer-name)))
           (with-current-buffer buffer
             (let ((inhibit-read-only t))
               (erase-buffer)
               (insert
                (consult-jj-jj-run
                 root "--ignore-working-copy" "file" "show" "--revision"
                 (consult-jj-commit-id
                  (consult-jj-file-history-entry-commit entry))
                 "--" (consult-jj-file-history-entry-file entry))))
             (setq default-directory root)
             (fundamental-mode)
             (let ((buffer-file-name
                    (expand-file-name
                     (consult-jj-file-history-entry-file entry) root)))
               (set-auto-mode))
             (font-lock-mode 1)
             (font-lock-ensure)
             (view-mode 1)
             (goto-char (point-min))
             (forward-line (1- line))
             (move-to-column column)))
         (funcall preview action
                  (and (eq action 'preview) entry buffer))
         (when (and (memq action '(exit return)) (buffer-live-p buffer))
           (kill-buffer buffer)))))
    (style
     (user-error "consult-jj: Invalid file-history preview style `%s'" style))))

(provide 'consult-jj-files)
;;; consult-jj-files.el ends here
