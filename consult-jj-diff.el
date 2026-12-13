;;; consult-jj-diff.el --- Revision comparison browser and Git diff parser -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; A parser for Git-format diffs.  This turns diff text into
;; `consult-jj-hunk' objects.

;;; Code:

;; TODO use rx for regexes

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'consult-jj-diff-display)
(require 'consult-jj-hunk)
(require 'consult-jj-modified-file)

(defvar consult-jj--commit-modified-root)
(defvar consult-jj--diff-preview-buffer-name)
(defvar consult-jj-jj-patch-executable)
(defvar consult-jj-find-file-command)
(declare-function consult-jj--root "consult-jj")
(declare-function consult-jj-read-revision "consult-jj-revision")
(declare-function consult-jj--revision-id "consult-jj-revision")
(declare-function consult-jj--live-candidate-collection "consult-jj-session")
(declare-function consult-jj--modified-target-kind "consult-jj")
(declare-function consult-jj-jj--run "consult-jj-jj")
(declare-function consult-jj-jj--stdout "consult-jj-jj")
(declare-function consult-jj-jj--file-pattern "consult-jj-jj")
(declare-function consult-jj-conflicted-file-p "consult-jj-conflict" (object) t)
(declare-function consult-jj-conflicted-file-path "consult-jj-conflict" (object) t)
(declare-function consult-jj-jj--modified-files-from-hunks "consult-jj-jj")

(defvar consult-jj-diff--hunk-comparisons (make-hash-table :test #'eq :weakness 'key)
  "Map collected comparison hunks to their (OPERATION FROM TO).")

(defvar consult-jj-diff--from nil "FROM revision of the active Diff browser.")
(defvar consult-jj-diff--to nil "TO revision of the active Diff browser.")
(defvar consult-jj-diff--root nil "Root of the active Diff browser.")

;;;###autoload
(defun consult-jj-diff (&optional from to)
  "Choose a changed file in the diff from FROM to TO and display its patch.
Interactively, read the two revisions in order.  Each may be a commit,
bookmark, tag, or revset string.  Read either missing revision."
  (interactive)
  (consult-jj-diff--with-revisions from to #'consult-jj-diff--browse-files))

;;;###autoload
(defun consult-jj-diff-file (&optional files from to)
  "Display one patch for FILES between FROM and TO, reading missing revisions.
Use the visited file by default.  With a prefix or no visited file, pick
one with `consult-jj-find-file-command'.  FILES accepts paths, modified
files, and conflicted files, individually or as a list."
  (interactive)
  (consult-jj-diff--with-files files from to #'consult-jj-diff--show-files))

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

(defun consult-jj-diff--listed-paths (revision filesets)
  "Return paths matching the literal FILESETS in REVISION."
  (split-string
   (consult-jj-jj--stdout
    consult-jj-diff--root
    (append (list "--ignore-working-copy" "file" "list" "-r" revision
                  "-T" "path ++ \"\\0\"" "--") filesets))
   "\0" t))

(defun consult-jj-diff--resolve-files (files)
  "Resolve FILES to (BEFORE-PATH . AFTER-PATH) pairs in the active comparison.
Either side can be nil for an addition or deletion."
  (let* ((names-by-file (mapcar #'consult-jj-diff--target-names files))
         (paths (seq-uniq (apply #'append names-by-file)))
         (filesets (mapcar #'consult-jj-jj--file-pattern paths))
         (before (consult-jj-diff--listed-paths consult-jj-diff--from filesets))
         (after (consult-jj-diff--listed-paths consult-jj-diff--to filesets)))
    (cl-loop for names in names-by-file
             for left = (seq-find (lambda (path) (member path before)) names)
             for right = (seq-find (lambda (path) (member path after)) (reverse names))
             unless (or left right) do (user-error "%s is absent from both revisions" (car names))
             collect (cons left right))))

(defun consult-jj-diff--show-files (files)
  "Show one Git-format patch for FILES in the active comparison."
  (let* ((pairs (consult-jj-diff--resolve-files files))
         (paths (delete-dups (delq nil (cl-loop for (left . right) in pairs
                                                append (list left right))))))
    (consult-jj-diff--display-hunks
     (consult-jj-diff--read-hunks consult-jj-diff--root consult-jj-diff--from consult-jj-diff--to
                                  (mapcar #'consult-jj-jj--file-pattern paths))
     consult-jj-diff--root)))

(defun consult-jj-diff--pick-file ()
  "Return the path selected by `consult-jj-find-file-command'."
  (save-window-excursion
    (save-current-buffer
      (let* ((current-prefix-arg nil)
             (result (call-interactively consult-jj-find-file-command)))
        (or (cond ((stringp result) result)
                  ((bufferp result) (buffer-file-name result))
                  (t buffer-file-name))
            (user-error "The file command did not select a file"))))))

(defun consult-jj-diff--with-files (files from to action)
  "Select missing FILES, FROM and TO, then run ACTION in that comparison."
  (require 'consult-jj)
  (let* ((files (ensure-list
                 (or files (and (not current-prefix-arg) buffer-file-name)
                     (consult-jj-diff--pick-file))))
         (first (car files))
         (default-directory
          (if (and (stringp first) (file-name-absolute-p first))
              (file-name-directory first)
            default-directory)))
    (consult-jj-diff--with-revisions
     from to (lambda () (funcall action files)))))

(defun consult-jj-diff--with-revisions (from to action)
  "Read missing FROM and TO revisions, then call ACTION in that comparison."
  (let* ((root (file-name-as-directory (expand-file-name (consult-jj--root))))
         (default-directory root))
    (setq from (or from (consult-jj-read-revision "Diff from: " root)))
    (when from
      (setq to (or to (consult-jj-read-revision "Diff to: " root)))
      (when to
        (let ((consult-jj-diff--from (consult-jj--revision-id from))
              (consult-jj-diff--to (consult-jj--revision-id to))
              (consult-jj-diff--root root))
          (funcall action))))))

(defun consult-jj-diff--browse-files (&optional action)
  "Browse changed files and pass the selected file list to ACTION."
  (let* ((files (consult-jj-diff--collect-files
                 consult-jj-diff--root nil
                 (cons consult-jj-diff--from consult-jj-diff--to)))
         (context (list consult-jj-diff--from consult-jj-diff--to
                        consult-jj-diff--root))
         (candidates (consult-jj-diff--file-candidates files context)))
    (when-let* ((file
                 (consult--read
                  (consult-jj--live-candidate-collection
                   candidates consult-jj-diff--root 'diff-file nil
                   #'consult-jj-diff--collect-files
                   (lambda (refreshed _root)
                     (consult-jj-diff--file-candidates refreshed context))
                   (cons consult-jj-diff--from consult-jj-diff--to))
                  :prompt "Diff files: "
                  :category 'consult-jj-diff-file
                  :require-match t :sort nil
                  :lookup #'consult-jj-diff--lookup-file
                  :state (consult-jj--diff-preview-state
                          (lambda (target)
                            (consult-jj-hunk->diff
                             (consult-jj-modified-file-hunks target)))
                          consult-jj--diff-preview-buffer-name))))
      (funcall (or action #'consult-jj-diff-show) (list file)))))

(defun consult-jj-diff--collect-files (root _tier revisions)
  "Collect changed files under ROOT for ordered REVISIONS."
  (consult-jj-jj--modified-files-from-hunks
   (consult-jj-diff--read-hunks root (car revisions) (cdr revisions)) nil nil))

(defun consult-jj-diff--read-hunks (root from to &optional filesets)
  "Read hunks between FROM and TO under ROOT, restricted to FILESETS.
With nil FROM, read the change introduced by TO relative to its parents."
  (let* ((operation (consult-jj-jj--run root "--ignore-working-copy" "op" "log"
                                        "--no-graph" "-n1" "-T" "id"))
         (comparison (list operation from to))
         (diff (consult-jj-jj--stdout
                root (append (list "--at-operation" operation "diff" "--git")
                             (consult-jj-diff--revision-args from to) '("--") filesets)))
         (hunks (consult-jj-diff-parse-diff diff root (unless from to))))
    (dolist (hunk hunks)
      (puthash hunk comparison consult-jj-diff--hunk-comparisons))
    hunks))

(defun consult-jj-diff--revision-args (from to)
  "Return jj diff arguments for a comparison from FROM to TO, or for TO alone."
  (if from (list "--from" from "--to" to) (list "-r" to)))

(declare-function consult-jj-ediff--staged-comparison "consult-jj-ediff")
(defvar consult-jj-jj--hunk-snapshots)

(defun consult-jj-diff--hunk-section (hunks root &optional context)
  "Render selected HUNKS of one file, using ROOT for the Ediff comparison.
Use CONTEXT as the revision pair when the hunks have no saved comparison."
  (let* ((hunk (car hunks))
         (old (consult-jj-hunk-old-path hunk))
         (new (consult-jj-hunk-new-path hunk))
         (comparison (gethash hunk consult-jj-diff--hunk-comparisons))
         (revisions (or (cdr comparison) context))
         (operation (car comparison))
         (from (car revisions))
         (to (or (cadr revisions)
                 (cadr (gethash hunk consult-jj-jj--hunk-snapshots))
                 (consult-jj-hunk-source-rev hunk)))
         (command (append (if operation (list "--at-operation" operation) '("--ignore-working-copy"))
                          '("diff")
                          (consult-jj-diff--revision-args from to)
                          (mapcar #'consult-jj-jj--file-pattern
                                  (delete-dups (delq nil (list old new)))))))
    (propertize
     (consult-jj-hunk->diff
      (cl-stable-sort (copy-sequence hunks) #'<
                      :key (lambda (item) (or (consult-jj-hunk-new-start item) 0))))
     'consult-jj-ediff
     (lambda ()
       (require 'consult-jj-ediff)
       (consult-jj-ediff--staged-comparison root command nil old new (or from "parents") to)))))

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
         (context (list consult-jj-diff--from consult-jj-diff--to
                        consult-jj-diff--root))
         (candidates (consult-jj-diff--hunk-candidates hunks context)))
    (when-let* ((hunk
                 (consult--read
                  (if (and consult-jj-diff--root
                           consult-jj-diff--from consult-jj-diff--to)
                      (consult-jj--live-candidate-collection
                       candidates consult-jj-diff--root 'diff-hunk nil
                       #'consult-jj-diff--collect-files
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
                  :state (consult-jj--diff-preview-state
                          (lambda (target)
                            (consult-jj-hunk->diff (list target)))
                          consult-jj--diff-preview-buffer-name))))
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
  (let* ((kind (consult-jj--modified-target-kind targets "Diff display"))
         (hunks (if (eq kind 'file)
                    (cl-mapcan (lambda (file)
                                 (copy-sequence
                                  (consult-jj-modified-file-hunks file)))
                               targets)
                  targets)))
    (consult-jj-diff--display-hunks hunks (or root consult-jj-diff--root (consult-jj--root))
                                    (list consult-jj-diff--from consult-jj-diff--to))))

(defun consult-jj-diff--display-hunks (hunks root &optional context)
  "Show HUNKS in the persistent diff buffer and use ROOT for Ediff.
CONTEXT supplies fallback revisions for hunks without a recorded comparison."
  (consult-jj--display-diff
   (mapconcat (lambda (group) (consult-jj-diff--hunk-section (cdr group) root context))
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
  (let* ((kind (consult-jj--modified-target-kind targets "Diff revert"))
         (hunks (if (eq kind 'file)
                    (cl-mapcan (lambda (file)
                                 (copy-sequence
                                  (consult-jj-modified-file-hunks file)))
                               targets)
                  targets))
         (patch (consult-jj-hunk->patch hunks))
         (root (file-name-as-directory
                (expand-file-name
                 (or root consult-jj-diff--root (consult-jj--root)))))
         (from (or from consult-jj-diff--from))
         (to (or to consult-jj-diff--to)))
    (unless (and from to)
      (user-error "consult-jj: Diff revert needs FROM and TO revisions"))
    (let ((patch-file (make-temp-file "consult-jj-diff-revert-" nil ".patch"))
          (consult-jj--commit-modified-root root))
      (unwind-protect
          (progn
            (with-temp-file patch-file (insert patch))
            (consult-jj-jj--run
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

(defun consult-jj-diff-parse-diff (diff &optional _root source-rev)
  "Parse git DIFF text into a list of `consult-jj-hunk'.
SOURCE-REV is stamped onto every returned hunk and defaults to `@'.
The optional _ROOT argument is retained for existing callers."
  (mapcan (lambda (block)
            (consult-jj-diff--parse-file-block block source-rev))
          (consult-jj-diff--split-files (split-string (string-remove-suffix "\n" diff) "\n"))))

(defun consult-jj-diff--split-files (lines)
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

(defun consult-jj-diff--parse-file-block (block source-rev)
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
          (setq old-path (consult-jj-diff--strip-prefix a)
                new-path (consult-jj-diff--strip-prefix b))))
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
                           (consult-jj-diff--strip-prefix p)))))
       ((string-match "\\`\\+\\+\\+ \\(.*\\)\\'" line)
        (let ((p (match-string 1 line)))
          (setq new-path (unless (string= p "/dev/null")
                           (consult-jj-diff--strip-prefix p)))))))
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
         (consult-jj-diff--parse-hunk-blocks body))))))

(defconst consult-jj-diff--hunk-header-re
  "\\`@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
  "Regexp matching a unified-diff hunk header, capturing the four range numbers.")

(defun consult-jj-diff--parse-hunk-blocks (lines)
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
         ((string-match consult-jj-diff--hunk-header-re line)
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

;; TODO do I even need this?
(defun consult-jj-diff--strip-prefix (path)
  "Remove the Git a/ or b/ path prefix from PATH."
  (if (save-match-data (string-match "\\`[a-z]/" path)) (substring path 2) path))

(provide 'consult-jj-diff)
;;; consult-jj-diff.el ends here
