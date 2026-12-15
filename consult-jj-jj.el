;;; consult-jj-jj.el --- Jujutsu command execution for consult-jj -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Execute bookmark and revision changes with the Jujutsu command line.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'consult-jj-core)
(require 'consult-jj-queries)

(defun consult-jj-jj-bookmark-set (name revision root)
  "Set local bookmark NAME at REVISION under ROOT."
  (consult-jj-jj-run root "bookmark" "set" (json-encode-string name)
                     "--revision" revision "--allow-backwards"))

(defun consult-jj-jj-bookmark-move (name revision root)
  "Move local bookmark NAME to REVISION under ROOT."
  (consult-jj-jj-run root "bookmark" "move" (consult-jj-jj-exact-pattern name)
                     "--to" revision "--allow-backwards"))

(defun consult-jj-jj-bookmark-track (bookmark root)
  "Track the exact remote BOOKMARK under ROOT."
  (consult-jj-jj-run root "bookmark" "track"
                     (consult-jj-jj-exact-pattern (consult-jj-bookmark-name bookmark))
                     "--remote" (consult-jj-jj-exact-pattern (consult-jj-bookmark-remote bookmark))))

(defun consult-jj-jj-exact-pattern (name)
  "Return a Jujutsu string pattern matching only NAME."
  (concat "exact:" (json-encode-string name)))

(defun consult-jj-jj-bookmark-advance (names root)
  "Advance exact local bookmark NAMES under ROOT.
Return non-nil when Jujutsu reports an actual bookmark update."
  (let ((output
         (apply #'consult-jj-jj-run
                root "bookmark" "advance"
                (mapcar #'consult-jj-jj-exact-pattern names))))
    (not (equal (string-trim output) "No bookmarks to update."))))

(defun consult-jj-jj-commit-description (revision root)
  "Return the complete description of REVISION under ROOT."
  (consult-jj-jj-run
   root "log" "--no-graph" "--revision" revision "--template" "description"))

(defun consult-jj-jj-resolve-single-revision (revision root &optional follow-rewrites)
  "Resolve REVISION to exactly one full commit ID under ROOT.
With FOLLOW-REWRITES, resolve a hidden commit to its unique visible successor.
If FOLLOW-REWRITES is `if-unique', return nil for a hidden commit without
exactly one visible successor."
  (let ((rows
         (split-string
          (consult-jj-jj-run
           root "log" "--no-graph" "--revision" revision
           "--template" (if follow-rewrites
                            "commit_id ++ if(hidden, \" \" ++ change_id) ++ \"\\n\""
                          "commit_id ++ \"\\n\""))
          "\n" t)))
    (unless (= (length rows) 1)
      (user-error "consult-jj: Expected one commit, revision `%s' resolved to %d"
                  revision (length rows)))
    (pcase (split-string (car rows))
      (`(,id ,change)
       (consult-jj-jj-rewritten-commit-id id change root (eq follow-rewrites 'if-unique)))
      (`(,id) id))))

(defun consult-jj-jj-abandon (revision root &optional ignore-immutable)
  "Abandon REVISION under ROOT.
When IGNORE-IMMUTABLE is non-nil, allow rewriting an immutable commit.
Return `immutable' when confirmation is required."
  (if (and (not ignore-immutable)
           (consult-jj-jj-revision-immutable-p revision root))
      'immutable
    (apply #'consult-jj-jj-run root
           (append
            (when ignore-immutable '("--ignore-immutable"))
            (list "abandon" revision)))))

(defun consult-jj-jj-describe (revision description root &optional ignore-immutable)
  "Replace REVISION's description with DESCRIPTION under ROOT.
When IGNORE-IMMUTABLE is non-nil, allow rewriting an immutable commit."
  (apply #'consult-jj-jj-run root
         (append (when ignore-immutable '("--ignore-immutable"))
                 (list "describe" "--message" description revision))))

(defun consult-jj-jj-duplicate
    (source root &optional destination placement)
  "Duplicate SOURCE relative to DESTINATION using PLACEMENT under ROOT."
  (let ((placement-flag
         (alist-get placement
                    '((onto . "--onto")
                      (after . "--insert-after")
                      (before . "--insert-before")))))
    (unless (memq placement '(nil onto after before))
      (error "Consult-jj: invalid duplicate placement `%s'" placement))
    (when (and placement (null destination))
      (error "Consult-jj: duplicate placement requires a destination"))
    (apply #'consult-jj-jj-run root
           (append
            (list "duplicate" source)
            (when placement-flag
              (list placement-flag destination))))))

(defun consult-jj-jj-new
    (targets root &optional placement description no-edit)
  "Create a new empty commit relative to TARGETS under ROOT.
PLACEMENT is `onto', `after', or `before'.  DESCRIPTION, when non-nil, is the
new commit description.  When NO-EDIT is non-nil, do not edit the new commit."
  (let ((placement-flag
         (alist-get placement
                    '((after . "--insert-after")
                      (before . "--insert-before")))))
    (unless (memq placement '(nil onto after before))
      (error "Consult-jj: invalid new placement `%s'" placement))
    (apply #'consult-jj-jj-run root
           (append
            (list "new")
            (if placement-flag
                (cl-mapcan (lambda (target)
                             (list placement-flag target))
                           targets)
              targets)
            (when description (list "--message" description))
            (when no-edit (list "--no-edit"))))))

(defun consult-jj-jj-rebase (source destination placement root selection)
  "Rebase SOURCE at DESTINATION using PLACEMENT and SELECTION under ROOT."
  (let ((placement-flag
         (alist-get placement
                    '((onto . "--onto")
                      (after . "--insert-after")
                      (before . "--insert-before"))))
        (selection-flag
         (alist-get selection
                    '((source . "--source")
                      (revision . "--revision")))))
    (unless placement-flag
      (error "Consult-jj: invalid rebase placement `%s'" placement))
    (unless selection-flag
      (error "Consult-jj: invalid rebase selection `%s'" selection))
    (apply #'consult-jj-jj-run root "rebase"
           (append (cl-mapcan (lambda (revision)
                                (list selection-flag revision))
                              (if (listp source) source (list source)))
                   (list placement-flag destination)))))

(defun consult-jj-jj-rebase-revisions
    (sources destination placement root)
  "Rebase SOURCES relative to DESTINATION using PLACEMENT in ROOT."
  (consult-jj-jj-rebase sources destination placement root 'revision))

(defun consult-jj-jj-squash-files
    (files destination root &optional ignore-immutable source)
  "Squash FILES from SOURCE into DESTINATION under ROOT.
SOURCE defaults to the working-copy commit `@'.
When IGNORE-IMMUTABLE is non-nil, allow rewriting immutable commits.
Return `immutable' when confirmation is required, otherwise return
a pair (SHORT-CHANGE-ID . NEW-CONFLICT-COUNT)."
  (setq source (or source "@"))
  (consult-jj-jj-run-squash
   destination root ignore-immutable
   (lambda ()
     (let ((filesets (consult-jj-jj-exact-filesets files root)))
       (apply #'consult-jj-jj-run root
              (append (when ignore-immutable '("--ignore-immutable"))
                      (list "squash" "--from" source "--into" destination "--")
                      filesets))))
   source))

(defun consult-jj-jj-commit-squash
    (source destination description-policy root &optional ignore-immutable)
  "Squash the whole SOURCE commit into DESTINATION under ROOT.
DESCRIPTION-POLICY is `destination' or the exact description string to use.
When IGNORE-IMMUTABLE is non-nil, allow rewriting immutable commits.  Return
`immutable' when confirmation is required, otherwise return
a pair (SHORT-CHANGE-ID . NEW-CONFLICT-COUNT)."
  (consult-jj-jj-run-squash
   destination root ignore-immutable
   (lambda ()
     (apply
      #'consult-jj-jj-run root
      (append
       (when ignore-immutable '("--ignore-immutable"))
       (list "squash" "--from" source "--into" destination)
       (pcase description-policy
         ('destination '("--use-destination-message"))
         ((pred stringp) (list "--message" description-policy))
         (_ (error "Consult-jj: invalid squash description policy `%s'"
                   description-policy))))))
   source))

(defun consult-jj-jj-run-squash
    (destination root ignore-immutable operation &optional source)
  "Run SOURCE squash OPERATION into DESTINATION under ROOT and report its result.
SOURCE defaults to the working-copy commit `@'.
IGNORE-IMMUTABLE permits immutable rewrites.  Return `immutable' instead of
running OPERATION when such permission is required.  Otherwise return
a pair (SHORT-CHANGE-ID . NEW-CONFLICT-COUNT) for the destination and its
descendants."
  (setq source (or source "@"))
  (if (and (not ignore-immutable)
           (or (consult-jj-jj-revision-immutable-p source root)
               (consult-jj-jj-revision-immutable-p destination root)))
      'immutable
    (let ((destination-commit-id
           (consult-jj-jj-resolve-single-revision destination root))
          (destination-change-id
           (consult-jj-jj-revision-change-id destination root))
          (destination-short-change-id
           (consult-jj-jj--revision-short-change-id destination root))
          (conflicts-before
           (consult-jj-jj--revision-conflicts destination root)))
      (funcall operation)
      (let ((rewritten-destination
             (consult-jj-jj-rewritten-commit-id
              destination-commit-id destination-change-id root)))
        (cons destination-short-change-id
              (length
               (cl-set-difference
                (consult-jj-jj--revision-conflicts rewritten-destination root)
                conflicts-before
                :test #'equal)))))))

(defun consult-jj-jj-rewritten-commit-id (commit-id change-id root
                                                    &optional allow-unresolved)
  "Return the visible successor of COMMIT-ID in CHANGE-ID under ROOT.
Inspect each currently visible version's evolution so divergent versions are
not confused and change offsets need not remain stable across a rewrite.
When ALLOW-UNRESOLVED is non-nil, return nil if there is no unique successor."
  (let* ((current-ids
          (split-string
           (consult-jj-jj-run
            root "log" "--no-graph"
            "--revision" (format "change_id(%s)" change-id)
            "--template" "commit_id ++ \"\\n\"")
           "\n" t))
         (successors
          (cl-remove-if-not
           (lambda (current-id)
             (member
              commit-id
              (split-string
               (consult-jj-jj-run
                root "evolog" "--no-graph"
                "--revisions" (format "commit_id(%s)" current-id)
                "--template" "commit.commit_id() ++ \"\\n\"")
               "\n" t)))
           current-ids)))
    (cond
     ((and successors (null (cdr successors))) (car successors))
     (allow-unresolved nil)
     (successors
      (user-error "Commit %s has multiple visible successors.  Select a revision again" commit-id))
     (t (user-error "Commit %s has no visible successor" commit-id)))))

(defun consult-jj-jj-revision-change-id (revision root)
  "Return the full change ID for REVISION under ROOT."
  (string-trim
   (consult-jj-jj-run
    root "log" "--no-graph" "--revision" revision "--template"
    "change_id ++ \"\\n\"")))

(defun consult-jj-jj--revision-short-change-id (revision root)
  "Return Jujutsu's shortest unique change ID for REVISION under ROOT."
  (string-trim
   (consult-jj-jj-run
    root "log" "--no-graph" "--revision" revision "--template"
    "change_id.shortest() ++ \"\\n\"")))

(defun consult-jj-jj-revision-immutable-p (revision root)
  "Return non-nil if REVISION includes an immutable commit in ROOT."
  (string-match-p
   "^true$"
   (consult-jj-jj-run
    root "log" "--no-graph" "--revision" revision "--template"
    "if(self.immutable(), \"true\", \"false\") ++ \"\\n\"")))

(defun consult-jj-jj--revision-conflicts (revision root)
  "Return conflict identifiers in REVISION and its descendants under ROOT.
Each identifier combines a stable change ID and a conflicted path."
  (split-string
   (consult-jj-jj-run
    root "log" "--no-graph"
    "--revision" (format "(%s):: & conflicts()" revision)
    "--template"
    (concat
     "self.conflicted_files().map(|entry| "
     "change_id ++ \"\\0\" ++ entry.path() ++ \"\\n\").join(\"\")"))
   "\n" t))

(defun consult-jj-jj-split-files
    (files description root &optional source ignore-immutable)
  "Split FILES from SOURCE with DESCRIPTION under ROOT.
SOURCE defaults to the working-copy commit `@'.  When IGNORE-IMMUTABLE is
non-nil, allow rewriting an immutable source."
  (setq source (or source "@"))
  (consult-jj-jj-run-split
   source root ignore-immutable
   (lambda ()
     (let ((filesets (consult-jj-jj-exact-filesets files root)))
       (apply #'consult-jj-jj-run root
              (append
               (when ignore-immutable '("--ignore-immutable"))
               (list "split" "--revision" source "--message" description
                     "--")
               filesets))))))

(defun consult-jj-jj-run-split (source root ignore-immutable operation)
  "Run Split OPERATION for SOURCE under ROOT.
When IGNORE-IMMUTABLE is nil, return `immutable' instead of rewriting an
immutable source."
  (if (and (not ignore-immutable)
           (consult-jj-jj-revision-immutable-p source root))
      'immutable
    (funcall operation)))

(defun consult-jj-jj-restore-files
    (files &optional root source ignore-immutable)
  "Restore FILES in ROOT by undoing the patch introduced by SOURCE.
SOURCE defaults to the working-copy commit `@'.  When IGNORE-IMMUTABLE is
non-nil, allow rewriting an immutable source."
  (setq root (or root (locate-dominating-file (car files) ".jj")))
  (unless root
    (user-error "Consult-jj: no Jujutsu repository found for `%s'" (car files)))
  (setq root (file-name-as-directory (expand-file-name root)))
  (setq source (or source "@"))
  (consult-jj-jj-run-restore
   source root ignore-immutable
   (lambda ()
     (let ((filesets (consult-jj-jj-exact-filesets files root)))
       (apply #'consult-jj-jj-run root
              (append
               (when ignore-immutable '("--ignore-immutable"))
               (list "restore" "--changes-in" source "--")
               filesets))))))

(defun consult-jj-jj-run-restore (source root ignore-immutable operation)
  "Run Restore OPERATION for SOURCE under ROOT.
When IGNORE-IMMUTABLE is nil, return `immutable' instead of rewriting an
immutable source."
  (if (and (not ignore-immutable)
           (consult-jj-jj-revision-immutable-p source root))
      'immutable
    (funcall operation)))

(defun consult-jj-jj-exact-filesets (files root)
  "Return exact Jujutsu filesets for FILES under ROOT."
  (mapcar
   (lambda (file)
     (let ((absolute (expand-file-name file root)))
       (unless (file-in-directory-p (file-name-directory absolute) root)
         (user-error "consult-jj: `%s' is outside `%s'" file root))
       (let* ((relative (file-relative-name absolute root))
              (escaped (string-replace "\\" "\\\\" relative)))
         (concat "root-file:\"" (string-replace "\"" "\\\"" escaped) "\""))))
   files))

(provide 'consult-jj-jj)
;;; consult-jj-jj.el ends here
