;;; consult-jj-evolog.el --- Browse the evolution of a revision -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Select historical commit versions and inspect the patch introduced by a rewrite.

;;; Code:

(require 'consult-jj-revision)
(require 'consult-jj-op-log)
(require 'consult-jj-diff-display)
(require 'json)

(cl-defstruct consult-jj-evolution-entry
  "A historical commit version and the operation that created it."
  commit-id operation-id description time snapshot-p)

(defcustom consult-jj-evolog-preview-style 'diff
  "Preview the selected rewrite's patch, or disable preview with nil."
  :type '(choice (const :tag "Diff" diff) (const :tag "None" nil))
  :group 'consult-jj)

(defcustom consult-jj-evolog-buffer-name "*consult-jj-evolog*"
  "Buffer for viewing a historical version's patch."
  :type 'string
  :group 'consult-jj)

(defun consult-jj-evolog--entries (root revision)
  "Return the evolution of REVISION under ROOT in Jujutsu's display order."
  (cl-loop for line in (split-string
                        (consult-jj-jj--run root "--ignore-working-copy" "evolog"
                                            "--no-graph" "-r" revision
                                            "-T" "json(self) ++ \"\\n\"") "\n" t)
           for record = (json-parse-string line :object-type 'alist
                                           :null-object nil :false-object nil)
           for operation = (alist-get 'operation record)
           for id = (alist-get 'commit_id (alist-get 'commit record))
           collect (make-consult-jj-evolution-entry
                    :commit-id id
                    :operation-id (alist-get 'id operation)
                    :description (or (alist-get 'description operation) "No recorded operation")
                    :time (alist-get 'end (alist-get 'time operation))
                    :snapshot-p (alist-get 'is_snapshot operation))))

(defun consult-jj-evolog--revision (revision)
  "Return the revset for REVISION, pinning structured targets to their commit."
  (if (stringp revision) revision
    (let ((commit (pcase revision
                    ((pred consult-jj-bookmark-p) (consult-jj-bookmark-target-commit revision))
                    ((pred consult-jj-tag-p) (consult-jj-tag-target-commit revision))
                    ((pred consult-jj-commit-p) revision))))
      (unless commit (user-error "Select a revision with one commit target"))
      (format "commit_id(%s)" (consult-jj--commit-id commit)))))

(defun consult-jj-evolog--entry-revset (entry)
  "Return an exact revset for ENTRY even if a bookmark shadows its hex ID."
  (format "commit_id(%s)" (consult-jj-evolution-entry-commit-id entry)))

(defun consult-jj-evolog--patch (root entry)
  "Show what changed in ENTRY, relative to its predecessors, under ROOT."
  (concat (consult-jj-evolution-entry-description entry) "\n\n"
          (consult-jj-jj--run root "--ignore-working-copy" "evolog" "--no-graph"
                              "-n" "1" "-r" (consult-jj-evolog--entry-revset entry)
                              "--patch" "--git" "-T" "\"\"")))

(defun consult-jj-evolog--read (root entries prompt &optional exclude)
  "Read one of ENTRIES under ROOT using PROMPT, omitting EXCLUDE from the rows."
  (let ((rows
         (cl-loop for entry in (remq exclude entries) for index from 0
                  for fields = (list (substring (consult-jj-evolution-entry-commit-id entry) 0 12)
                                     (consult-jj-evolution-entry-time entry)
                                     (consult-jj-evolution-entry-description entry))
                  collect (propertize (consult--tofu-append (string-join (delq nil fields) "  ") index)
                                      'consult-jj-evolution-entry entry
                                      'consult-jj-evolog-history entries
                                      'consult-jj-history-index index
                                      'consult--type (if (consult-jj-evolution-entry-snapshot-p entry)
                                                         ?s ?o)))))
    (unless rows (user-error "No other version to compare"))
    (consult--read rows :prompt prompt :category 'consult-jj-evolution-entry
                   :sort nil :require-match t
                   :narrow (consult--type-narrow '((?s . "Snapshot") (?o . "Other")))
                   :lookup (apply-partially #'consult--lookup-prop 'consult-jj-evolution-entry)
                   :state (when consult-jj-evolog-preview-style
                            (consult-jj--diff-preview-state
                             (apply-partially #'consult-jj-evolog--patch root)
                             "*consult-jj-evolog-preview*")))))

(defun consult-jj-evolog-show (entry)
  "Visit the rewrite patch of the historical version ENTRY."
  (let ((root (consult-jj--root)))
    (consult-jj--display-diff (consult-jj-evolog--patch root entry)
                              consult-jj-evolog-buffer-name root)))

(defun consult-jj-evolog-show-operation (entry)
  "Visit the repository operation that recorded ENTRY."
  (consult-jj-op-show (or (consult-jj-evolution-entry-operation-id entry)
                          (user-error "This version has no recorded operation"))))

(defun consult-jj-evolog-interdiff (from to history)
  "Compare the patches of evolution entries FROM and TO.
Choose TO from HISTORY when it is omitted."
  (let* ((root (consult-jj--root))
         (default-directory root))
    (when-let* ((to (or to (consult-jj-evolog--read root history "Compare to version: " from))))
      (consult-jj--display-diff
       (consult-jj-jj--run root "--ignore-working-copy" "interdiff" "--git"
                           "--from" (consult-jj-evolog--entry-revset from)
                           "--to" (consult-jj-evolog--entry-revset to))
       consult-jj-evolog-buffer-name root))))

;;;###autoload
(defun consult-jj-evolog (&optional revision)
  "Browse versions of REVISION and display the selected version's patch.
Interactively, use `@'.  With a prefix, choose a revision.
REVISION can be a commit, bookmark, tag, or revset string.  Bookmark and
tag candidates must carry a single commit target."
  (interactive (list (when current-prefix-arg (consult-jj-read-revision))))
  (let* ((root (consult-jj--root))
         (default-directory root)
         (entries (consult-jj-evolog--entries root (consult-jj-evolog--revision (or revision "@")))))
    (when-let* ((entry (and entries (consult-jj-evolog--read root entries "Evolution: "))))
      (consult-jj-evolog-show entry))))

(provide 'consult-jj-evolog)
;;; consult-jj-evolog.el ends here
