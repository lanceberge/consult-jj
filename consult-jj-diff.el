;;; consult-jj-diff.el --- Revision comparisons and Ediff -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Parse and browse comparisons, act on hunks and start Ediff sessions.

;;; Code:

(require 'cl-lib)
(require 'consult)
(require 'diff-mode)
(require 'ediff)
(require 'ediff-util)
(require 'json)
(require 'project)
(require 'seq)
(require 'subr-x)
(require 'consult-jj-core)
(require 'consult-jj-jj)
(require 'consult-jj-revision)
(require 'consult-jj-ui)

;;; Hunk formatting and patch validation

(defcustom consult-jj-jj-patch-executable "patch"
  "Name of, or path to, the patch executable used for hunk selection."
  :type 'string
  :group 'consult-jj)

(defun consult-jj-hunk->diff (hunks)
  "Assemble HUNKS into a unified diff string for display.
Consecutive hunks sharing a file header emit that header once.  Unsupported
hunks contribute their file-level metadata without signaling an error."
  (let ((out '())
        (last-header nil))
    (dolist (hunk hunks)
      (let ((file-header (consult-jj-hunk-file-header hunk)))
        (unless (equal file-header last-header)
          (push file-header out)
          (setq last-header file-header)))
      (when (consult-jj-hunk-supported hunk)
        (push (consult-jj-hunk-hunk-header hunk) out)
        (dolist (line (consult-jj-hunk-lines hunk))
          (push (consult-jj-hunk-line->string line) out))))
    (concat (string-join (nreverse out) "\n") "\n")))

(defun consult-jj-hunk->patch (hunks)
  "Assemble HUNKS into a unified diff patch string.
Consecutive hunks sharing a file header emit that header once.  Signal an
error if any hunk is not `supported'."
  (consult-jj-diff--check-patchable hunks)
  (consult-jj-hunk->diff hunks))

(defun consult-jj-diff--check-patchable (hunks)
  "Signal an error if any of HUNKS cannot be applied as a patch."
  (dolist (hunk hunks)
    (unless (consult-jj-hunk-supported hunk)
      (error "Consult-jj: hunk for `%s' is not patchable (%s)"
             (consult-jj-hunk-preview-path hunk)
             (consult-jj-hunk-status hunk)))))

(defun consult-jj-hunk-preview-path (hunk)
  "Return the path to preview for HUNK: its new path, else its old path."
  (or (consult-jj-hunk-new-path hunk) (consult-jj-hunk-old-path hunk)))

(defun consult-jj-hunk-first-changed-line (hunk)
  "Return the new-side line number of HUNK's first change.
Uses the first added line; for a pure deletion falls back to the hunk's
new-side start, and to 1 when unknown."
  (or (cl-loop for line in (consult-jj-hunk-lines hunk)
               when (eq (consult-jj-hunk-line-type line) 'added)
               return (consult-jj-hunk-line-new-lineno line))
      (consult-jj-hunk-new-start hunk)
      1))

(defun consult-jj-hunk-context (hunk)
  "Return the trailing context text of HUNK's `@@' header.
For an unsupported hunk with no header, return its status name."
  (let ((header (consult-jj-hunk-hunk-header hunk)))
    (if (and header (string-match "\\`@@.*@@\\(.*\\)\\'" header))
        (string-trim (match-string 1 header))
      (symbol-name (consult-jj-hunk-status hunk)))))

(defun consult-jj-hunk-line->string (line)
  "Return the unified-diff text for LINE, including its marker character."
  (pcase (consult-jj-hunk-line-type line)
    ('no-newline (consult-jj-hunk-line-text line))
    (type
     (concat (pcase type
               ('added "+")
               ('removed "-")
               (_ " "))
             (consult-jj-hunk-line-text line)))))

;;; Parse Git-format patches

(defun consult-jj-diff-parse-diff (diff &optional _root source-rev)
  "Parse Git DIFF text into a list of `consult-jj-hunk'.
SOURCE-REV is stamped onto every returned hunk and defaults to `@'.
The optional _ROOT argument is retained for existing callers."
  (mapcan (lambda (block)
            (consult-jj-diff-parser--parse-file-block block source-rev))
          (consult-jj-diff-parser--split-files (split-string (string-remove-suffix "\n" diff) "\n"))))

(defun consult-jj-diff-parser--split-files (lines)
  "Split diff LINES into per-file blocks, each starting at a `diff --git' line."
  (let ((blocks '())
        (current nil))
    (dolist (line lines)
      (if (string-prefix-p "diff --git " line)
          (progn
            (when current (push (nreverse current) blocks))
            (setq current (list line)))
        (when current (push line current))))
    (when current (push (nreverse current) blocks))
    (nreverse blocks)))

(defun consult-jj-diff-parser--parse-file-block (block source-rev)
  "Parse a file BLOCK into hunks stamped with SOURCE-REV."
  (let ((old-path nil) (new-path nil) (status nil)
        (binary nil) (mode-change nil)
        (header '()) (body '()) (in-hunks nil))
    ;; Separate header lines (before the first @@) from hunk lines.
    (dolist (line block)
      (cond
       (in-hunks (push line body))
       ((string-prefix-p "@@" line) (setq in-hunks t) (push line body))
       (t (push line header))))
    (setq header (nreverse header)
          body (nreverse body))
    ;; Interpret the header to determine paths and status.
    (dolist (line header)
      (cond
       ((string-match "\\`diff --git \\([a-z]/.*\\) \\([a-z]/.*\\)\\'" line)
        (let ((a (match-string 1 line))
              (b (match-string 2 line)))
          (setq old-path (consult-jj-diff-parser--strip-prefix a)
                new-path (consult-jj-diff-parser--strip-prefix b))))
       ((string-prefix-p "new file mode" line) (setq status 'added))
       ((string-prefix-p "deleted file mode" line) (setq status 'deleted))
       ((string-prefix-p "rename from " line)
        (setq status 'renamed
              old-path (substring line (length "rename from "))))
       ((string-prefix-p "rename to " line)
        (setq status 'renamed
              new-path (substring line (length "rename to "))))
       ((or (string-prefix-p "old mode " line)
            (string-prefix-p "new mode " line))
        (setq mode-change t))
       ((string-prefix-p "Binary files " line) (setq binary t))
       ((string-match "\\`--- \\(.*\\)\\'" line)
        (let ((p (match-string 1 line)))
          (setq old-path (unless (string= p "/dev/null")
                           (consult-jj-diff-parser--strip-prefix p)))))
       ((string-match "\\`\\+\\+\\+ \\(.*\\)\\'" line)
        (let ((p (match-string 1 line)))
          (setq new-path (unless (string= p "/dev/null")
                           (consult-jj-diff-parser--strip-prefix p)))))))
    (setq status (cond (binary 'binary)
                       (status status)
                       ((and mode-change (null body)) 'mode)
                       (t 'modified)))
    (let ((file-header (string-join header "\n")))
      (if (null body)
          ;; No textual hunks: a single display-only, unsupported hunk.
          (list (consult-jj-hunk-create
                 :source-rev source-rev
                 :old-path old-path :new-path new-path :status status
                 :file-header file-header :supported nil))
        (mapcar
         (lambda (h)
           (consult-jj-hunk-create
            :source-rev source-rev
            :old-path old-path :new-path new-path :status status
            :file-header file-header :supported t
            :hunk-header (plist-get h :hunk-header)
            :old-start (plist-get h :old-start) :old-count (plist-get h :old-count)
            :new-start (plist-get h :new-start) :new-count (plist-get h :new-count)
            :lines (plist-get h :lines)
            :added (plist-get h :added) :removed (plist-get h :removed)))
         (consult-jj-diff-parser--parse-hunk-blocks body))))))

(defconst consult-jj-diff-parser--hunk-header-re
  "\\`@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
  "Regexp matching a unified-diff hunk header, capturing the four range numbers.")

(defun consult-jj-diff-parser--parse-hunk-blocks (lines)
  "Parse hunk LINES (starting at an `@@' line) into a list of plists."
  (let ((hunks '())
        (cur nil)
        (old 0) (new 0))
    (cl-flet ((flush ()
                (when cur
                  (setf (plist-get cur :lines) (nreverse (plist-get cur :lines)))
                  (push cur hunks)
                  (setq cur nil))))
      (dolist (line lines)
        (cond
         ((string-match consult-jj-diff-parser--hunk-header-re line)
          (flush)
          (setq old (string-to-number (match-string 1 line))
                new (string-to-number (match-string 3 line)))
          (setq cur (list :hunk-header line
                          :old-start old
                          :old-count (if (match-string 2 line)
                                         (string-to-number (match-string 2 line)) 1)
                          :new-start new
                          :new-count (if (match-string 4 line)
                                         (string-to-number (match-string 4 line)) 1)
                          :lines nil :added 0 :removed 0)))
         ((null cur) nil)
         ((string-prefix-p "\\" line)
          (push (consult-jj-hunk-line-create
                 :type 'no-newline :text line)
                (plist-get cur :lines)))
         ((string-prefix-p "+" line)
          (push (consult-jj-hunk-line-create
                 :type 'added :text (substring line 1) :new-lineno new)
                (plist-get cur :lines))
          (cl-incf new)
          (cl-incf (plist-get cur :added)))
         ((string-prefix-p "-" line)
          (push (consult-jj-hunk-line-create
                 :type 'removed :text (substring line 1) :old-lineno old)
                (plist-get cur :lines))
          (cl-incf old)
          (cl-incf (plist-get cur :removed)))
         ((string-prefix-p " " line)
          (push (consult-jj-hunk-line-create
                 :type 'context :text (substring line 1)
                 :old-lineno old :new-lineno new)
                (plist-get cur :lines))
          (cl-incf old)
          (cl-incf new))))
      (flush))
    (nreverse hunks)))

(defun consult-jj-diff-parser--strip-prefix (path)
  "Remove the Git a/ or b/ path prefix from PATH."
  (if (save-match-data (string-match "\\`[a-z]/" path)) (substring path 2) path))

;;; Collect comparison snapshots

(cl-defstruct (consult-jj-diff-data--batch
               (:constructor consult-jj-diff-data--batch-create)
               (:copier nil))
  "One captured modified-change snapshot."
  conflicted-paths file-statuses hunks)

(defvar consult-jj-diff-data--hunk-snapshots (make-hash-table :test #'eq :weakness 'key))

(defconst consult-jj-diff-data--batch-template
  (concat
   "concat("
   "\"{\\\"commit_id\\\":\", json(self.commit_id()),"
   "\",\\\"change_id\\\":\", json(self.change_id()),"
   "\",\\\"conflicts\\\":\","
   "json(self.conflicted_files().map(|entry| entry.path())),"
   "\",\\\"files\\\":[\","
   "self.diff().files().map(|entry| concat("
   "\"{\\\"path\\\":\", stringify(entry.path()).escape_json(),"
   "\",\\\"status\\\":\", entry.status().escape_json(), \"}\"))"
   ".join(\",\"), \"]}\","
   "\"\\0\", self.diff().git())")
  "Template returning Jujutsu file metadata and the Git-format diff.")

(defun consult-jj-collect-files (root &optional source-rev)
  "Return files modified by SOURCE-REV in ROOT, relative to ROOT.
SOURCE-REV defaults to the working-copy commit `@'."
  (split-string
   (apply
    #'consult-jj-jj-run root
    (append
     (when source-rev '("--ignore-working-copy"))
     (list "diff" "--name-only" "-r" (or source-rev "@"))))
   "\n" t))

(defun consult-jj-collect-modified-files (root &optional source-rev)
  "Return structured modified files for SOURCE-REV in ROOT.
SOURCE-REV defaults to the working-copy commit `@'.
Each object retains the authoritative conflict state and Git-format diff
snapshot obtained together in one Jujutsu invocation."
  (let ((changes
         (consult-jj-diff-data--collect-modified-changes root source-rev)))
    (consult-jj-diff-data--modified-files-from-hunks
     (consult-jj-diff-data--batch-hunks changes)
     (consult-jj-diff-data--batch-conflicted-paths changes)
     (consult-jj-diff-data--batch-file-statuses changes))))

(defun consult-jj-collect-hunks (root &optional source-rev)
  "Return the modified hunks for SOURCE-REV in ROOT.
SOURCE-REV defaults to the working-copy commit `@'.
Conflict paths and the Git-format diff are captured by one Jujutsu invocation."
  (consult-jj-diff-data--batch-hunks
   (consult-jj-diff-data--collect-modified-changes root source-rev)))

(defun consult-jj-diff-data--collect-modified-changes (root &optional source-rev)
  "Return one modified-change snapshot for SOURCE-REV under ROOT.
SOURCE-REV defaults to the working-copy commit `@'."
  (setq root (file-name-as-directory (expand-file-name root)))
  (let* ((source-rev (or source-rev "@"))
         (output
          (apply
           #'consult-jj-jj-run root
           (append
            (unless (equal source-rev "@")
              '("--ignore-working-copy"))
            (list
             "log" "--no-graph" "--revision" source-rev
             "--template" consult-jj-diff-data--batch-template))))
         (separator (string-match "\0" output)))
    (unless separator
      (error "Consult-jj: malformed modified-change snapshot"))
    (let* ((metadata
            (json-parse-string
             (substring output 0 separator)
             :object-type 'alist :array-type 'list
             :null-object nil :false-object nil))
           (snapshot (list (file-truename root) (alist-get 'commit_id metadata) (alist-get 'change_id metadata)))
           (conflicted-paths (alist-get 'conflicts metadata))
           (file-statuses (alist-get 'files metadata))
           (diff (substring output (1+ separator)))
           (hunks (consult-jj-diff-parse-diff diff root source-rev)))
      (dolist (hunk hunks)
        (puthash hunk snapshot consult-jj-diff-data--hunk-snapshots)
        (setf
         (consult-jj-hunk-conflicted-p hunk)
         (and
          (member
           (or (consult-jj-hunk-new-path hunk)
               (consult-jj-hunk-old-path hunk))
           conflicted-paths)
          t)))
      (consult-jj-diff-data--batch-create
       :conflicted-paths conflicted-paths
       :file-statuses file-statuses
       :hunks hunks))))

(defun consult-jj-diff-data--modified-files-from-hunks
    (hunks conflicted-paths file-statuses)
  "Build modified files from HUNKS, CONFLICTED-PATHS, and FILE-STATUSES."
  (let (groups)
    (dolist (hunk hunks)
      (let ((group (car (last groups))))
        (if (and group
                 (equal (consult-jj-hunk-file-header (car group))
                        (consult-jj-hunk-file-header hunk)))
            (setcdr group (append (cdr group) (list hunk)))
          (setq groups (append groups (list (list hunk)))))))
    (mapcar
     (lambda (group)
       (let* ((first (car group))
              (after-path (consult-jj-hunk-new-path first))
              (conflict-path (or after-path
                                 (consult-jj-hunk-old-path first)))
              (status-record
               (cl-find
                conflict-path file-statuses
                :key (lambda (record) (alist-get 'path record))
                :test #'equal))
              (status (alist-get 'status status-record)))
         (consult-jj-modified-file-create
          :source-rev (consult-jj-hunk-source-rev first)
          :before-path (consult-jj-hunk-old-path first)
          :after-path after-path
          :status (if status (intern status)
                    (consult-jj-hunk-status first))
          :hunks group
          :added (cl-loop for hunk in group
                          sum (consult-jj-hunk-added hunk))
          :removed (cl-loop for hunk in group
                            sum (consult-jj-hunk-removed hunk))
          :conflicted-p (and conflict-path
                             (member conflict-path conflicted-paths)))))
     groups)))

(defun consult-jj-hunk-snapshot (hunk)
  "Return the captured (ROOT COMMIT-ID CHANGE-ID) for HUNK, or nil."
  (gethash hunk consult-jj-diff-data--hunk-snapshots))

(defvar consult-jj-diff-data--hunk-comparisons (make-hash-table :test #'eq :weakness 'key)
  "Map collected comparison hunks to their (OPERATION FROM TO).")

(defun consult-jj-diff-collect-files (root from to)
  "Collect files changed between FROM and TO under ROOT."
  (consult-jj-diff-data--modified-files-from-hunks
   (consult-jj-diff-read-hunks root from to) nil nil))

(defun consult-jj-diff-read-hunks (root from to &optional filesets)
  "Read hunks between FROM and TO under ROOT, restricted to FILESETS.
With nil FROM, read the change introduced by TO relative to its parents."
  (let* ((operation (consult-jj-jj-run root "--ignore-working-copy" "op" "log"
                                       "--no-graph" "-n1" "-T" "id"))
         (comparison (list operation from to))
         (diff (consult-jj-jj-stdout
                root (append (list "--at-operation" operation "diff" "--git")
                             (consult-jj-diff-revision-args from to) '("--") filesets)))
         (hunks (consult-jj-diff-parse-diff diff root (unless from to))))
    (dolist (hunk hunks)
      (puthash hunk comparison consult-jj-diff-data--hunk-comparisons))
    hunks))

(defun consult-jj-diff-revision-args (from to)
  "Return jj diff arguments for a comparison from FROM to TO, or for TO alone."
  (if from (list "--from" from "--to" to) (list "-r" to)))

(defun consult-jj-diff-hunk-comparison (hunk)
  "Return the recorded (OPERATION FROM TO) for HUNK, or nil."
  (gethash hunk consult-jj-diff-data--hunk-comparisons))

(defun consult-jj-revision-paths (root revision &optional filesets)
  "List paths in REVISION under ROOT, optionally restricted to FILESETS."
  (split-string
   (consult-jj-jj-stdout
    root
    (append (list "--ignore-working-copy" "file" "list" "-r" revision
                  "-T" "path ++ \"\\0\"" "--") filesets))
   "\0" t))

;;; Apply selected hunks

(defun consult-jj-jj-restore-hunks
    (hunks &optional root source ignore-immutable)
  "Restore HUNKS from SOURCE under ROOT with one Jujutsu operation.
SOURCE defaults to the working-copy commit `@'.  When IGNORE-IMMUTABLE is
non-nil, allow rewriting an immutable source."
  (setq source (or source "@"))
  (consult-jj-jj-run-restore
   source root ignore-immutable
   (lambda ()
     (consult-jj-diff--run-with-hunks
      hunks
      (append (when ignore-immutable '("--ignore-immutable"))
              (list "restore" "--changes-in" source))
      'forward root source))))

(defun consult-jj-jj-squash-hunks
    (hunks destination &optional root ignore-immutable source)
  "Squash HUNKS from SOURCE into DESTINATION under ROOT.
SOURCE defaults to the working-copy commit `@'.
When IGNORE-IMMUTABLE is non-nil, allow rewriting immutable commits.
Return `immutable' when confirmation is required, otherwise return
a pair (SHORT-CHANGE-ID . NEW-CONFLICT-COUNT)."
  (setq source (or source "@"))
  (consult-jj-jj-run-squash
   destination root ignore-immutable
   (lambda ()
     (consult-jj-diff--run-with-hunks
      hunks
      (append (when ignore-immutable '("--ignore-immutable"))
              (list "squash" "--from" source "--into" destination))
      'reverse root source))
   source))

(defun consult-jj-jj-split-hunks
    (hunks description root &optional source ignore-immutable)
  "Split HUNKS from SOURCE with DESCRIPTION under ROOT.
SOURCE defaults to the working-copy commit `@'.  When IGNORE-IMMUTABLE is
non-nil, allow rewriting an immutable source."
  (setq source (or source "@"))
  (consult-jj-jj-run-split
   source root ignore-immutable
   (lambda ()
     (consult-jj-diff--run-with-hunks
      hunks
      (append
       (when ignore-immutable '("--ignore-immutable"))
       (list "split" "--revision" source "--message" description))
      'reverse root source))))

(defun consult-jj-diff--run-with-hunks
    (hunks command-args patch-direction &optional root source)
  "Run Jujutsu COMMAND-ARGS with HUNKS selected under ROOT.
PATCH-DIRECTION is `forward' when the command's editor starts at the parent
tree and `reverse' when it starts at the complete changed tree.  SOURCE
defaults to the working-copy commit `@'."
  (unless root
    (error "Consult-jj: hunk operation requires repository context"))
  (unless (memq patch-direction '(forward reverse))
    (error "Consult-jj: invalid patch direction `%s'" patch-direction))
  (let ((current-hunks (consult-jj-collect-hunks root source)))
    (unless (cl-every (lambda (hunk) (member hunk current-hunks)) hunks)
      (user-error "Consult-jj: one or more selected hunks are stale"))
    (consult-jj-diff--check-patchable hunks)
    (let* ((paths (delete-dups
                   (mapcar #'consult-jj-hunk-preview-path hunks)))
           (path-hunks
            (cl-remove-if-not
             (lambda (hunk)
               (member (consult-jj-hunk-preview-path hunk) paths))
             current-hunks))
           (unselected
            (cl-remove-if (lambda (hunk) (member hunk hunks)) path-hunks))
           (filesets (consult-jj-jj-exact-filesets paths root)))
      (if (null unselected)
          (apply #'consult-jj-jj-run root
                 (append command-args '("--") filesets))
        (let* ((patch (consult-jj-hunk->patch unselected))
               (patch-file
                (make-temp-file "consult-jj-selection-" nil ".patch"))
               (edit-args
                (append
                 '("--force")
                 (when (eq patch-direction 'reverse) '("--reverse"))
                 (list "--strip=1" "--directory=$right"
                       (concat "--input=" patch-file)))))
          (unwind-protect
              (progn
                (with-temp-file patch-file
                  (insert patch))
                (apply
                 #'consult-jj-jj-run root
                 (append
                  (list
                   "--config"
                   (format "merge-tools.consult-jj-selection.program=%s"
                           (json-encode-string consult-jj-jj-patch-executable))
                   "--config"
                   (format "merge-tools.consult-jj-selection.edit-args=%s"
                           (json-encode edit-args)))
                  command-args
                  '("--interactive" "--tool" "consult-jj-selection" "--")
                  filesets)))
            (delete-file patch-file)))))))

;;; Patch buffers

(defun consult-jj-diff-preview-state (render buffer-name &optional mode)
  "Preview patches from RENDER in BUFFER-NAME, using MODE or `diff-mode'."
  (consult-jj-buffer-preview-state render buffer-name (or mode #'diff-mode)))

(defun consult-jj-display-diff (diff buffer-name root &optional mode)
  "Display DIFF in BUFFER-NAME under ROOT, using MODE or `diff-mode'."
  (consult-jj-display-buffer diff buffer-name root (or mode #'diff-mode)))

(defun consult-jj-render-diff (diff buffer root mode)
  "Render DIFF in BUFFER under ROOT, using MODE or `diff-mode'."
  (consult-jj-render-buffer diff buffer root (or mode #'diff-mode)))

(defconst consult-jj-diff-preview-buffer-name "*consult-jj-diff-preview*"
  "Base name of the temporary modified-change preview buffer.")

(defcustom consult-jj-hunk-diff-buffer-name "*consult-jj-diff*"
  "Name of the persistent buffer used to display modified-target diffs."
  :type 'string
  :group 'consult-jj)

;;;###autoload
(defun consult-jj-hunk-export-diff (hunks)
  "Export HUNKS into a `diff-mode' buffer and return that buffer.
The patch is assembled with `consult-jj-hunk->patch', so an unsupported
hunk in HUNKS signals an error before any buffer is created or shown."
  (let ((patch (consult-jj-hunk->patch hunks))
        (buffer (get-buffer-create consult-jj-hunk-diff-buffer-name)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert patch))
      (diff-mode)
      (goto-char (point-min)))
    (display-buffer buffer)
    buffer))

(defvar-keymap consult-jj-diff-mode-map
  "e" #'consult-jj-diff-ediff-at-point)

(define-derived-mode consult-jj-diff-mode diff-mode "Consult-JJ-Diff"
  "Browse a Jujutsu patch."
  (setq buffer-read-only t)
  (set-buffer-modified-p nil))

(defun consult-jj-diff-ediff-at-point ()
  "Compare the complete file containing point in Ediff."
  (interactive)
  (let ((open (or (get-text-property (point) 'consult-jj-ediff)
                  (and (eobp) (not (bobp))
                       (get-text-property (1- (point)) 'consult-jj-ediff)))))
    (unless open (user-error "Point is outside a file diff"))
    (funcall open)))

(defun consult-jj-file-content-buffer (contents file root buffer)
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

(defun consult-jj-snapshot-diff (path before after &optional old-mode new-mode)
  "Return a unified diff between BEFORE and AFTER at PATH.
Use OLD-MODE and NEW-MODE for Git file mode headers.
Both default to regular file modes when their side is present."
  (let* ((default-directory temporary-file-directory)
         (coding-system-for-write 'utf-8-unix)
         (file (make-temp-file "consult-jj-diff-" nil nil before))
         (old-mode (and before (or old-mode "100644")))
         (new-mode (and after (or new-mode "100644")))
         (left (if before (concat "a/" path) "/dev/null"))
         (right (if after (concat "b/" path) "/dev/null")))
    (unwind-protect
        (with-temp-buffer
          (insert (or after ""))
          (let ((status (call-process-region (point-min) (point-max) diff-command t t nil
                                             "-U0" "--label" left "--label" right file "-")))
            (unless (memq status '(0 1))
              (user-error "Cannot compare %s: %s" path (buffer-string))))
          (concat "diff --git a/" path " b/" path "\n"
                  (cond ((null before) (format "new file mode %s\n" new-mode))
                        ((null after) (format "deleted file mode %s\n" old-mode))
                        ((not (equal old-mode new-mode))
                         (format "old mode %s\nnew mode %s\n" old-mode new-mode)))
                  (buffer-string)))
      (delete-file file))))

;;; Ediff sessions and staging

(defvar consult-jj-ediff-previous-winconf nil
  "Saved window configuration, bound during `consult-jj-ediff-quit-hook'.")

(defun consult-jj-ediff-restore-previous-winconf ()
  "Restore the window configuration saved for this consult-jj comparison."
  (set-window-configuration consult-jj-ediff-previous-winconf))

(defcustom consult-jj-ediff-quit-hook '(consult-jj-ediff-restore-previous-winconf)
  "Hook run after quitting a consult-jj Ediff session and cleaning its buffers.
Consult-jj uses this hook in place of the user's `ediff-quit-hook'."
  :type 'hook
  :options '(consult-jj-ediff-restore-previous-winconf)
  :group 'consult-jj)

(defun consult-jj-ediff-start-session (from to left right &optional origin)
  "Compare snapshots LEFT and RIGHT labeled FROM and TO.
Each snapshot is (PATH . CONTENTS), or nil for an absent file.
ORIGIN defaults to the current window configuration."
  (let ((configuration (or origin (current-window-configuration)))
        buffers started)
    (unwind-protect
        (progn
          (cl-mapc
           (lambda (label snapshot)
             (let* ((path (car snapshot))
                    (buffer (generate-new-buffer
                             (format "*jj %s:%s*" label (or path "(absent)")))))
               (push buffer buffers)
               (if path
                   (consult-jj-file-content-buffer (cdr snapshot) path default-directory buffer)
                 (with-current-buffer buffer (setq buffer-read-only t)))))
           (list from to) (list left right))
          (ediff-buffers
           (cadr buffers) (car buffers)
           (list (lambda ()
                   (setq-local ediff-quit-hook '(ediff-cleanup-mess))
                   (add-hook 'ediff-after-quit-hook-internal
                             (lambda ()
                               (mapc #'kill-buffer buffers)
                               (let ((consult-jj-ediff-previous-winconf configuration))
                                 (run-hooks 'consult-jj-ediff-quit-hook)))
                             nil t))))
          (setq started t))
      (unless started (mapc #'kill-buffer buffers)))))

;; jj can rebase the old tree for an operation interdiff.  Retain the
;; directories supplied by its formatter until the user selects a file.
(defconst consult-jj-ediff-session--retain-trees
  '(let* ((destination (pop command-line-args-left))
          (pair (make-temp-file (expand-file-name "pair-" destination) t)))
     (rename-file (pop command-line-args-left) (expand-file-name "left" pair))
     (rename-file (pop command-line-args-left) (expand-file-name "right" pair))
     (princ (concat (string 0) (file-name-nondirectory pair) (string 0))))
  "Batch Emacs form run once per change by jj's directory diff formatter.")

(defun consult-jj-ediff-session--diff-trees (root command directory)
  "Run jj COMMAND under ROOT, staging its pairs of trees in DIRECTORY."
  (let* ((local-dir (file-local-name directory))
         (program (if (file-remote-p root) "emacs"
                    (expand-file-name invocation-name invocation-directory)))
         (args (vector "-Q" "--batch" "--eval" (prin1-to-string consult-jj-ediff-session--retain-trees)
                       local-dir "$left" "$right"))
         ;; jj can return success after a formatter failure and report the
         ;; missing diff only on stderr.  Require a clean export here.
         (output
          (consult-jj-jj-stdout
           root (append
                 command
                 (list "--tool" "consult-ediff"
                       "--config" "templates.commit_summary='\"\\0commit:\" ++ commit_id ++ \"\\0\"'"
                       "--config" "merge-tools.consult-ediff.diff-invocation-mode='dir'"
                       "--config" "merge-tools.consult-ediff.diff-expected-exit-codes=[0]"
                       "--config" (concat "merge-tools.consult-ediff.program=" (json-serialize program))
                       "--config" (concat "merge-tools.consult-ediff.diff-args=" (json-serialize args))))
           t))
         commit trees)
    ;; Only framed records come from our template and formatter.  In a
    ;; rewritten change either commit header identifies the comparison.
    (cl-loop for (_ record) on (split-string output "\0") by #'cddr
             while record do
             (cond ((string-prefix-p "commit:" record) (setq commit (substring record 7)))
                   ((string-match-p (rx string-start "pair-" (+ alnum) string-end) record)
                    (push (cons commit (expand-file-name record directory)) trees))))
    (nreverse trees)))

(defun consult-jj-ediff-session--tree-files (directory)
  "Return a table of relative paths and their files in DIRECTORY.
A symlink is a leaf even if its target is a directory."
  (let ((files (make-hash-table :test #'equal)))
    (dolist (file (directory-files-recursively directory "" t))
      (when (or (file-symlink-p file) (not (file-directory-p file)))
        (puthash (file-relative-name file directory) file files)))
    files))

(defun consult-jj-ediff-session--operation-files (trees from to)
  "Build candidates from the staged TREES for comparing FROM and TO."
  (let ((index 0) candidates)
    (pcase-dolist (`(,commit . ,directory) trees)
      (let ((left (consult-jj-ediff-session--tree-files (expand-file-name "left" directory)))
            (right (consult-jj-ediff-session--tree-files (expand-file-name "right" directory))))
        (dolist (path (sort (delete-dups (append (hash-table-keys left) (hash-table-keys right)))
                            #'string<))
          (let ((label (format "%s  %.12s" path commit)))
            (push (propertize (consult--tofu-append label (cl-incf index))
                              'consult-jj-operation-file
                              (consult-jj-operation-file-create
                               :path path :left (gethash path left) :right (gethash path right)
                               :from from :to to))
                  candidates)))))
    (nreverse candidates)))

(defun consult-jj-ediff-session--staged-file (path file)
  "Read FILE as a snapshot named PATH, or return nil for an absent side."
  (when file
    (cons path (or (file-symlink-p file)
                   (with-temp-buffer
                     (set-buffer-multibyte nil)
                     (insert-file-contents-literally file)
                     (decode-coding-string (buffer-string) 'undecided))))))

(defun consult-jj-ediff-session--git-file-modes (file)
  "Return the Git file mode string for staged FILE, or nil for an absent side."
  (when file
    (cond ((file-symlink-p file) "120000")
          ((zerop (logand (file-modes file) #o100)) "100644")
          (t "100755"))))

(defun consult-jj-ediff-operation-section (file)
  "Capture FILE before its staged trees are cleaned up, for export and Ediff."
  (let* ((path (consult-jj-operation-file-path file))
         (left-file (consult-jj-operation-file-left file))
         (right-file (consult-jj-operation-file-right file))
         (left (consult-jj-ediff-session--staged-file path left-file))
         (right (consult-jj-ediff-session--staged-file path right-file))
         (from (consult-jj-operation-file-from file))
         (to (consult-jj-operation-file-to file)))
    (propertize (consult-jj-snapshot-diff path (cdr left) (cdr right)
                                          (consult-jj-ediff-session--git-file-modes left-file)
                                          (consult-jj-ediff-session--git-file-modes right-file))
                'consult-jj-ediff (lambda () (consult-jj-ediff-start-session from to left right)))))

(defun consult-jj-ediff-staged-comparison (root command commit old new from to)
  "Ediff OLD and NEW for COMMIT from jj COMMAND in ROOT.
Label the two sides FROM and TO."
  (let* ((default-directory root)
         (directory (make-nearby-temp-file "consult-jj-ediff-" t)))
    (unwind-protect
        (let* ((trees (consult-jj-ediff-session--diff-trees root command directory))
               (pair (if commit (cdr (assoc commit trees)) (cdar trees))))
          (unless pair (user-error "No comparison for %s" (or new old)))
          (cl-flet ((snapshot (side path)
                      (when path
                        (let ((file (expand-file-name (concat side "/" path) pair)))
                          (when (or (file-exists-p file) (file-symlink-p file))
                            (consult-jj-ediff-session--staged-file path file))))))
            (consult-jj-ediff-start-session from to (snapshot "left" old) (snapshot "right" new))))
      (delete-directory directory t))))

(defun consult-jj-ediff-operations (root from to)
  "Compare a changed file between operations FROM and TO under ROOT."
  (let* ((default-directory root)
         (directory (make-nearby-temp-file "consult-jj-ediff-" t)))
    (unwind-protect
        (let* ((trees (consult-jj-ediff-session--diff-trees
                       root (list "--ignore-working-copy" "op" "diff" "--no-graph"
                                  "--from" from "--to" to) directory))
               (candidates (consult-jj-ediff-session--operation-files trees from to)))
          (if (null candidates)
              (message "No changed files between these operations.")
            (when-let* ((choice (consult--read candidates
                                               :prompt "Operation diff file: "
                                               :category 'consult-jj-operation-file
                                               :require-match t :sort nil))
                        (row (car (member choice candidates)))
                        (file (get-text-property 0 'consult-jj-operation-file row))
                        (path (consult-jj-operation-file-path file)))
              (consult-jj-ediff-start-session
               from to (consult-jj-ediff-session--staged-file path (consult-jj-operation-file-left file))
               (consult-jj-ediff-session--staged-file path (consult-jj-operation-file-right file))))))
      (delete-directory directory t))))

;;; Comparison browser

(defcustom consult-jj-find-file-command #'project-find-file
  "Command that visits a file or returns its name or buffer."
  :type 'function
  :group 'consult-jj)

(defvar consult-jj-diff--from nil "FROM revision of the active Diff browser.")
(defvar consult-jj-diff--to nil "TO revision of the active Diff browser.")
(defvar consult-jj-diff--root nil "Root of the active Diff browser.")

(defun consult-jj-diff-context ()
  "Return (FROM TO ROOT) for the current comparison."
  (list consult-jj-diff--from consult-jj-diff--to consult-jj-diff--root))

(defun consult-jj-diff-call-with-context (context action targets)
  "Call ACTION on TARGETS with the comparison CONTEXT active."
  (let ((consult-jj-diff--from (nth 0 context))
        (consult-jj-diff--to (nth 1 context))
        (consult-jj-diff--root (nth 2 context)))
    (funcall action targets)))

;;;###autoload
(defun consult-jj-diff (&optional from to)
  "Choose a changed file in the diff from FROM to TO and display its patch.
Interactively, read the two revisions in order.  Each may be a commit,
bookmark, tag, or revset string.  Read either missing revision."
  (interactive)
  (consult-jj-diff-with-revisions from to #'consult-jj-diff-browse-files))

;;;###autoload
(defun consult-jj-diff-file (&optional files from to)
  "Display one patch for FILES between FROM and TO, reading missing revisions.
Use the visited file by default.  With a prefix or no visited file, pick
one with `consult-jj-find-file-command'.  FILES accepts paths, modified
files, and conflicted files, individually or as a list."
  (interactive)
  (consult-jj-diff-with-files files from to #'consult-jj-diff--show-files))

(defun consult-jj-diff--target-names (file)
  "Return FILE's possible names in before-to-after order."
  (pcase file
    ((pred consult-jj-modified-file-p)
     (delete-dups (delq nil (list (consult-jj-modified-file-before-path file)
                                  (consult-jj-modified-file-after-path file)))))
    ((pred consult-jj-conflicted-file-p) (list (consult-jj-conflicted-file-path file)))
    ((pred stringp)
     (list (file-relative-name (expand-file-name file consult-jj-diff--root)
                               consult-jj-diff--root)))
    (_ (user-error "Expected a file target"))))

(defun consult-jj-diff-resolve-files (files)
  "Resolve FILES to (BEFORE-PATH . AFTER-PATH) pairs in the active comparison.
Either side can be nil for an addition or deletion."
  (let* ((names-by-file (mapcar #'consult-jj-diff--target-names files))
         (paths (seq-uniq (apply #'append names-by-file)))
         (filesets (mapcar #'consult-jj-jj-file-pattern paths))
         (before (consult-jj-revision-paths consult-jj-diff--root consult-jj-diff--from filesets))
         (after (consult-jj-revision-paths consult-jj-diff--root consult-jj-diff--to filesets)))
    (cl-loop for names in names-by-file
             for left = (seq-find (lambda (path) (member path before)) names)
             for right = (seq-find (lambda (path) (member path after)) (reverse names))
             unless (or left right) do (user-error "%s is absent from both revisions" (car names))
             collect (cons left right))))

(defun consult-jj-diff--show-files (files)
  "Show one Git-format patch for FILES in the active comparison."
  (let* ((pairs (consult-jj-diff-resolve-files files))
         (paths (delete-dups (delq nil (cl-loop for (left . right) in pairs
                                                append (list left right))))))
    (consult-jj-diff-display-hunks
     (consult-jj-diff-read-hunks consult-jj-diff--root consult-jj-diff--from consult-jj-diff--to
                                 (mapcar #'consult-jj-jj-file-pattern paths))
     consult-jj-diff--root)))

(defun consult-jj-diff-with-files (files from to action)
  "Select missing FILES, FROM and TO, then run ACTION in that comparison."
  (let* ((files (consult-jj-file-targets files))
         (first (car files))
         (default-directory
          (if (and (stringp first) (file-name-absolute-p first))
              (file-name-directory first)
            default-directory)))
    (consult-jj-diff-with-revisions
     from to (lambda () (funcall action files)))))

(defun consult-jj-file-targets (files)
  "Return FILES as a list, defaulting to the visited file or a selection."
  (ensure-list
   (or files
       (and (not current-prefix-arg) buffer-file-name)
       (save-window-excursion
         (save-current-buffer
           (let* ((original buffer-file-name)
                  (current-prefix-arg nil)
                  (result (call-interactively consult-jj-find-file-command)))
             (or (cond ((stringp result) result)
                       ((bufferp result) (buffer-file-name result))
                       ((not (equal original buffer-file-name)) buffer-file-name))
                 (user-error "The file command did not select a file"))))))))

(defun consult-jj-diff-with-revisions (from to action)
  "Read missing FROM and TO revisions, then call ACTION in that comparison."
  (let* ((root (file-name-as-directory (expand-file-name (consult-jj-project-root))))
         (default-directory root))
    (setq from (or from (consult-jj-read-revision "Diff from: " root)))
    (when from
      (setq to (or to (consult-jj-read-revision "Diff to: " root)))
      (when to
        (let ((consult-jj-diff--from (consult-jj-revision-id from))
              (consult-jj-diff--to (consult-jj-revision-id to))
              (consult-jj-diff--root root))
          (funcall action))))))

(defun consult-jj-diff--session-files (root _tier revisions)
  "Refresh the comparison for REVISIONS in ROOT."
  (consult-jj-diff-collect-files root (car revisions) (cdr revisions)))

(defun consult-jj-diff-browse-files (&optional action)
  "Browse changed files and pass the selected file list to ACTION."
  (let* ((files (consult-jj-diff-collect-files
                 consult-jj-diff--root consult-jj-diff--from consult-jj-diff--to))
         (context (consult-jj-diff-context))
         (candidates (consult-jj-diff--file-candidates files context)))
    (when-let* ((file
                 (consult--read
                  (consult-jj-session-collection
                   candidates consult-jj-diff--root 'diff-file nil
                   #'consult-jj-diff--session-files
                   (lambda (refreshed _root)
                     (consult-jj-diff--file-candidates refreshed context))
                   (cons consult-jj-diff--from consult-jj-diff--to))
                  :prompt "Diff files: "
                  :category 'consult-jj-diff-file
                  :require-match t :sort nil
                  :lookup #'consult-jj-diff--lookup-file
                  :state (consult-jj-diff-preview-state
                          (lambda (target)
                            (consult-jj-hunk->diff
                             (consult-jj-modified-file-hunks target)))
                          consult-jj-diff-preview-buffer-name))))
      (funcall (or action #'consult-jj-diff-show) (list file)))))

(defun consult-jj-diff-hunk-section (hunks root &optional context)
  "Render selected HUNKS of one file, using ROOT for the Ediff comparison.
Use CONTEXT as the revision pair when the hunks have no saved comparison."
  (let* ((hunk (car hunks))
         (old (consult-jj-hunk-old-path hunk))
         (new (consult-jj-hunk-new-path hunk))
         (comparison (consult-jj-diff-hunk-comparison hunk))
         (revisions (or (cdr comparison) context))
         (operation (car comparison))
         (from (car revisions))
         (to (or (cadr revisions)
                 (cadr (consult-jj-hunk-snapshot hunk))
                 (consult-jj-hunk-source-rev hunk)))
         (command (append (if operation (list "--at-operation" operation) '("--ignore-working-copy"))
                          '("diff")
                          (consult-jj-diff-revision-args from to)
                          (mapcar #'consult-jj-jj-file-pattern
                                  (delete-dups (delq nil (list old new)))))))
    (propertize
     (consult-jj-hunk->diff
      (cl-stable-sort (copy-sequence hunks) #'<
                      :key (lambda (item) (or (consult-jj-hunk-new-start item) 0))))
     'consult-jj-ediff
     (lambda ()
       (consult-jj-ediff-staged-comparison root command nil old new (or from "parents") to)))))

(defun consult-jj-diff--file-candidates (files &optional context)
  "Present comparison FILES in source order with CONTEXT."
  (cl-loop for file in files
           for index from 0
           collect (propertize
                    (or (consult-jj-modified-file-after-path file)
                        (consult-jj-modified-file-before-path file))
                    'consult-jj-diff-file file
                    'consult-jj-diff-context context
                    'consult-jj-diff-order index)))

(defun consult-jj-diff--lookup-file (selected candidates &rest _)
  "Return SELECTED's file from CANDIDATES."
  (when-let* ((candidate (car (member selected candidates))))
    (get-text-property 0 'consult-jj-diff-file candidate)))

;;;###autoload
(defun consult-jj-diff-hunks (files)
  "Browse the hunks from one or more comparison FILES.
Use as an Embark action on files in the `consult-jj-diff' picker."
  (interactive)
  (unless (and (proper-list-p files) files
               (cl-every #'consult-jj-modified-file-p files))
    (user-error "consult-jj: Diff hunks require a file target set"))
  (let* ((paths (mapcar (lambda (file)
                          (or (consult-jj-modified-file-after-path file)
                              (consult-jj-modified-file-before-path file)))
                        files))
         (hunks (cl-mapcan (lambda (file)
                             (copy-sequence
                              (consult-jj-modified-file-hunks file)))
                           files))
         (context (consult-jj-diff-context))
         (candidates (consult-jj-diff--hunk-candidates hunks context)))
    (when-let* ((hunk
                 (consult--read
                  (if (and consult-jj-diff--root
                           consult-jj-diff--from consult-jj-diff--to)
                      (consult-jj-session-collection
                       candidates consult-jj-diff--root 'diff-hunk nil
                       #'consult-jj-diff--session-files
                       (lambda (refreshed _root)
                         (consult-jj-diff--hunk-candidates
                          (cl-mapcan
                           (lambda (file)
                             (when (member
                                    (or (consult-jj-modified-file-after-path file)
                                        (consult-jj-modified-file-before-path file))
                                    paths)
                               (copy-sequence
                                (consult-jj-modified-file-hunks file))))
                           refreshed)
                          context))
                       (cons consult-jj-diff--from consult-jj-diff--to))
                    candidates)
                  :prompt "Diff hunks: "
                  :category 'consult-jj-diff-hunk
                  :require-match t :sort nil
                  :lookup #'consult-jj-diff--lookup-hunk
                  :state (consult-jj-diff-preview-state
                          (lambda (target)
                            (consult-jj-hunk->diff (list target)))
                          consult-jj-diff-preview-buffer-name))))
      (consult-jj-diff-show (list hunk)))))

(defun consult-jj-diff--hunk-candidates (hunks &optional context)
  "Present HUNKS in source order with Diff action identity and CONTEXT."
  (cl-loop for hunk in hunks
           for index from 0
           collect (propertize
                    (consult--tofu-append
                     (format "%s:%s %s"
                             (consult-jj-hunk-preview-path hunk)
                             (or (consult-jj-hunk-new-start hunk) 1)
                             (consult-jj-hunk-context hunk))
                     index)
                    'consult-jj-diff-hunk hunk
                    'consult-jj-diff-context context
                    'consult-jj-diff-order index)))

(defun consult-jj-diff--lookup-hunk (selected candidates &rest _)
  "Return SELECTED's hunk from CANDIDATES."
  (when-let* ((candidate (car (member selected candidates))))
    (get-text-property 0 'consult-jj-diff-hunk candidate)))

;;;###autoload
(defun consult-jj-diff-show (targets &optional root)
  "Display selected comparison TARGETS in a reusable diff buffer.
Use as an Embark action on comparison files or comparison hunks.
Pass a list of one target type.  ROOT defaults to the active comparison's
repository, then to the current repository."
  (interactive)
  (unless (and (proper-list-p targets) targets)
    (user-error "consult-jj: Diff display needs a target set"))
  (let* ((kind (consult-jj-modified-target-kind targets "Diff display"))
         (hunks (if (eq kind 'file)
                    (cl-mapcan (lambda (file)
                                 (copy-sequence
                                  (consult-jj-modified-file-hunks file)))
                               targets)
                  targets)))
    (consult-jj-diff-display-hunks hunks (or root consult-jj-diff--root (consult-jj-project-root))
                                   (list consult-jj-diff--from consult-jj-diff--to))))

(defun consult-jj-diff-display-hunks (hunks root &optional context)
  "Show HUNKS in the persistent diff buffer and use ROOT for Ediff.
CONTEXT supplies fallback revisions for hunks without a recorded comparison."
  (consult-jj-display-diff
   (mapconcat (lambda (group) (consult-jj-diff-hunk-section (cdr group) root context))
              (seq-group-by #'consult-jj-hunk-file-header hunks) "")
   consult-jj-hunk-diff-buffer-name root #'consult-jj-diff-mode))

;;;###autoload
(defun consult-jj-diff-revert (targets &optional from to root)
  "Reverse the patch for TARGETS from FROM to TO in ROOT's working copy.
Use as an Embark action on comparison files or comparison hunks.
Pass a list of one target type.  Missing FROM, TO, and ROOT come from
the active comparison.  ROOT can also default to the current repository."
  (interactive)
  (unless (and (proper-list-p targets) targets)
    (user-error "consult-jj: Diff revert needs a target set"))
  (let* ((kind (consult-jj-modified-target-kind targets "Diff revert"))
         (hunks (if (eq kind 'file)
                    (cl-mapcan (lambda (file)
                                 (copy-sequence
                                  (consult-jj-modified-file-hunks file)))
                               targets)
                  targets))
         (patch (consult-jj-hunk->patch hunks))
         (root (file-name-as-directory
                (expand-file-name
                 (or root consult-jj-diff--root (consult-jj-project-root)))))
         (from (or from consult-jj-diff--from))
         (to (or to consult-jj-diff--to)))
    (unless (and from to)
      (user-error "consult-jj: Diff revert needs FROM and TO revisions"))
    (let ((patch-file (make-temp-file "consult-jj-diff-revert-" nil ".patch"))
          (consult-jj-commit-modified-root root))
      (unwind-protect
          (progn
            (with-temp-file patch-file (insert patch))
            (consult-jj-jj-run
             root
             "--config"
             (format "merge-tools.consult-jj-diff-revert.program=%s"
                     (json-encode-string consult-jj-jj-patch-executable))
             "--config"
             (format "merge-tools.consult-jj-diff-revert.edit-args=%s"
                     (json-encode
                      (list "--batch" "--fuzz=0" "--reverse"
                            "--strip=1" "--directory=$right"
                            (concat "--input=" patch-file))))
             "diffedit" "--revision" "@"
             "--tool" "consult-jj-diff-revert")
            (run-hooks 'consult-jj-commit-modified-hook))
        (delete-file patch-file)))))

;;; Ediff commands

;;;###autoload
(defun consult-jj-ediff (&optional from to)
  "Browse the directional diff from FROM to TO and open a file in Ediff.
Prompt for either missing revision as in `consult-jj-diff'."
  (interactive)
  (consult-jj-diff-with-revisions
   from to (lambda () (consult-jj-diff-browse-files #'consult-jj-ediff--open-files))))

;;;###autoload
(defun consult-jj-ediff-file (&optional files from to)
  "Open an Ediff session for each of FILES between FROM and TO.
Interactively, use the visited file and prompt for both revisions.
With a prefix or without a visited file, call `consult-jj-find-file-command'
first.  FILES accepts one path, modified file, or conflicted file, or a
list of those targets."
  (interactive)
  (consult-jj-diff-with-files files from to #'consult-jj-ediff--open-files))

(defun consult-jj-ediff--open-files (files)
  "Open one independent Ediff session per member of FILES."
  (pcase-let ((`(,from ,to ,root) (consult-jj-diff-context))
              (origin (current-window-configuration)))
    (pcase-dolist (`(,left . ,right) (consult-jj-diff-resolve-files files))
      (consult-jj-ediff-start-session
       from to
       (when left (cons left (consult-jj-jj-file-contents root from left)))
       (when right (cons right (consult-jj-jj-file-contents root to right)))
       origin))))

(provide 'consult-jj-diff)
;;; consult-jj-diff.el ends here
