;;; consult-jj-rebase.el --- Multi-commit rebase execution -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Plan and execute ordered rebases for several selected commits.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'consult-jj-core)
(require 'consult-jj-jj)
(require 'consult-jj-queries)
(require 'consult-jj-revision)
(require 'consult-jj-ui)

(cl-defstruct consult-jj--rebase-plan
  identities destination placement arrangement root)

(cl-defstruct consult-jj--rebase-result
  attempted failure changed operation-error hook-error)

(defun consult-jj--perform-multiple-rebase
    (sources destination placement root arrangement)
  "Rebase SOURCES relative to DESTINATION in ROOT.
Use PLACEMENT to position the results and ARRANGEMENT to stack them or
move each source individually."
  (let* ((plan (consult-jj--prepare-rebase-plan
                sources destination placement root arrangement))
         (consult-jj-commit-modified-root
          (file-name-as-directory (expand-file-name root)))
         (operation-before (consult-jj--rebase-operation-id root))
         (result (consult-jj--execute-rebase-plan plan)))
    (consult-jj--notify-rebase-result result operation-before root)
    (consult-jj--report-rebase-result result)))

(defun consult-jj--prepare-rebase-plan
    (sources destination placement root arrangement)
  "Prepare a plan for rebasing SOURCES relative to DESTINATION in ROOT.
Use PLACEMENT and ARRANGEMENT to determine where the sources go."
  (unless (memq arrangement '(stack each))
    (user-error "consult-jj: Invalid rebase arrangement `%s'" arrangement))
  (unless (cl-every #'consult-jj-commit-p sources)
    (user-error "consult-jj: Multiple rebase sources must be Commit objects"))
  (let* ((source-ids (mapcar #'consult-jj-commit-id sources))
         (seen (make-hash-table :test 'equal)))
    (dolist (id source-ids)
      (when (gethash id seen)
        (user-error "consult-jj: Duplicate rebase source"))
      (puthash id t seen))
    (let* ((identities
            (mapcar (lambda (commit)
                      (cons (consult-jj-commit-id commit)
                            (consult-jj-jj-revision-change-id
                             (consult-jj-commit-id commit) root)))
                    (consult-jj--order-rebase-sources sources root)))
           (destination-id
            (consult-jj-jj-resolve-single-revision
             (consult-jj-revision-id destination) root)))
      (make-consult-jj--rebase-plan
       :identities identities
       :destination (cons destination-id
                          (consult-jj-jj-revision-change-id destination-id root))
       :placement placement :arrangement arrangement :root root))))

(defun consult-jj--execute-rebase-plan (plan)
  "Execute rebase PLAN and return a result with progress and any failure."
  (let ((root (consult-jj--rebase-plan-root plan))
        (placement (consult-jj--rebase-plan-placement plan))
        (identities (consult-jj--rebase-plan-identities plan))
        (destination (consult-jj--rebase-plan-destination plan))
        (result (make-consult-jj--rebase-result))
        previous)
    (condition-case err
        (progn
          (dolist (identity identities)
            (let* ((current (consult-jj--live-rebase-identity identity root))
                   (live-destination
                    (consult-jj--live-rebase-identity destination root))
                   (anchor
                    (if (and (eq (consult-jj--rebase-plan-arrangement plan) 'stack)
                             previous)
                        (consult-jj--live-rebase-identity previous root)
                      (if (eq placement 'before)
                          (format "parents(commit_id(%s))" live-destination)
                        live-destination))))
              (setf (consult-jj--rebase-result-attempted result) t)
              (consult-jj-jj-rebase-revisions (list current) anchor 'onto root)
              (setq previous identity)))
          (when (memq placement '(after before))
            (setf (consult-jj--rebase-result-attempted result) t)
            (consult-jj-jj-rebase-revisions
             (mapcar (lambda (identity)
                       (consult-jj--live-rebase-identity identity root))
                     identities)
             (consult-jj--live-rebase-identity destination root)
             placement root)))
      ((error quit) (setf (consult-jj--rebase-result-failure result) err)))
    result))

(defun consult-jj--live-rebase-identity (identity root)
  "Resolve the current commit ID for saved IDENTITY in ROOT."
  (consult-jj-jj-rewritten-commit-id (car identity) (cdr identity) root))

(defun consult-jj--notify-rebase-result (result operation-before root)
  "Notify listeners in ROOT of rebase RESULT relative to OPERATION-BEFORE."
  (let ((inhibit-quit t))
    (condition-case err
        (let ((operation-after (consult-jj--rebase-operation-id root)))
          (setf (consult-jj--rebase-result-changed result)
                (or (null (consult-jj--rebase-result-failure result))
                    (not (equal operation-before operation-after)))))
      ((error quit)
       (setf (consult-jj--rebase-result-operation-error result) err
             (consult-jj--rebase-result-changed result)
             (consult-jj--rebase-result-attempted result))))
    (when (consult-jj--rebase-result-changed result)
      (condition-case err
          (run-hooks 'consult-jj-commit-modified-hook)
        ((error quit)
         (setf (consult-jj--rebase-result-hook-error result) err))))))

(defun consult-jj--report-rebase-result (result)
  "Report the successes and any failure recorded in rebase RESULT."
  (let ((failure (consult-jj--rebase-result-failure result))
        (operation-error (consult-jj--rebase-result-operation-error result))
        (hook-error (consult-jj--rebase-result-hook-error result)))
    (cond
     ((and failure (eq (car failure) 'quit))
      (when (consult-jj--rebase-result-changed result)
        (message "consult-jj: Rebase interrupted after partially changing the repository"))
      (signal (car failure) (cdr failure)))
     (failure
      (if (consult-jj--rebase-result-changed result)
          (error "consult-jj: Rebase partially changed the repository: %s"
                 (error-message-string failure))
        (signal (car failure) (cdr failure))))
     (operation-error
      (signal (car operation-error) (cdr operation-error)))
     (hook-error
      (signal (car hook-error) (cdr hook-error))))))

(defun consult-jj--rebase-operation-id (root)
  "Return the current Jujutsu operation ID in ROOT."
  (string-trim
   (consult-jj-jj-run
    root "--at-operation" "@" "op" "log" "--no-graph"
    "--limit" "1" "--template" "self.id()")))

(defun consult-jj--order-rebase-sources (sources root)
  "Order SOURCES in ROOT by ancestry, breaking ties by commit time."
  (let ((timestamps (make-hash-table :test 'eq))
        (ancestors (consult-jj--rebase-selected-ancestors sources root))
        (remaining (copy-sequence sources))
        ordered)
    (while remaining
      (let* ((eligible
              (cl-remove-if
               (lambda (candidate)
                 (cl-some
                  (lambda (other)
                    (and (not (eq candidate other))
                         (member (consult-jj-commit-id other)
                                 (gethash (consult-jj-commit-id candidate)
                                          ancestors))))
                  remaining))
               remaining))
             (next
              (progn
                (when (cdr eligible)
                  (dolist (source eligible)
                    (unless (gethash source timestamps)
                      (puthash source
                               (consult-jj--rebase-source-time source root)
                               timestamps))))
                (car (sort eligible
                           (lambda (a b)
                             (let ((a-time (gethash a timestamps))
                                   (b-time (gethash b timestamps)))
                               (if (equal a-time b-time)
                                   (string-lessp (consult-jj-commit-id a)
                                                 (consult-jj-commit-id b))
                                 (time-less-p a-time b-time)))))))))
        (unless next
          (user-error "consult-jj: Cannot order rebase sources"))
        (push next ordered)
        (setq remaining (delq next remaining))))
    (nreverse ordered)))

(defun consult-jj--rebase-source-time (source root)
  "Read SOURCE's commit time from its metadata or from Jujutsu in ROOT."
  (let ((timestamp (consult-jj-commit-timestamp source)))
    (unless (and (stringp timestamp) (not (string-empty-p timestamp)))
      (setq timestamp
            (string-trim
             (consult-jj-jj-run
              root "log" "--no-graph" "--revision"
              (format "commit_id(%s)" (consult-jj-commit-id source))
              "--template" (consult-jj-jj-author-timestamp-template "self")))))
    (condition-case nil
        (date-to-time timestamp)
      (error
       (user-error "consult-jj: Invalid rebase source timestamp: %s"
                   timestamp)))))

(defun consult-jj--rebase-selected-ancestors (sources root)
  "Collect the ancestry relationships among selected SOURCES in ROOT."
  (let* ((selected
          (mapconcat (lambda (source)
                       (format "commit_id(%s)" (consult-jj-commit-id source)))
                     sources " | "))
         (ancestors (make-hash-table :test 'equal)))
    (dolist (source sources)
      (puthash
       (consult-jj-commit-id source)
       (split-string
        (consult-jj-jj-run
         root "log" "--no-graph" "--revision"
         (format "ancestors(commit_id(%s)) & (%s)"
                 (consult-jj-commit-id source) selected)
         "--template" "commit_id ++ \"\\n\"")
        "\n" t)
       ancestors))
    ancestors))

;;;###autoload
(defun consult-jj-rebase (&optional source destination root selection arrangement)
  "Rebase SOURCE before, after, or onto DESTINATION.
Interactively, choose both revisions, choose whether to include the source's
descendants, then choose placement.  A universal prefix includes descendants.
Either revision may be a commit, bookmark, tag, or revision string.  SOURCE
may also be a list of commit candidates.  For one source, SELECTION is
`source' to include descendants or `revision' for just the commit.  For
several source commits, ARRANGEMENT is `stack' to chain them or
`each' to move each separately.  With nil, choose an arrangement in the menu.
ROOT defaults to the current repository."
  (interactive
   (list nil nil nil
         (and (equal current-prefix-arg '(4)) 'source)))
  (consult-jj--validate-rebase-selection selection)
  (when-let* ((targets
               (consult-jj--read-rebase-targets
                source destination root "Rebase destination: ")))
    (if (consult-jj--multiple-rebase-sources-p (car targets))
        (apply #'consult-jj--choose-rebase-arrangement
               (append targets (list nil arrangement)))
      (apply (if selection
                 #'consult-jj--open-rebase-placement
               #'consult-jj--rebase-selection)
             (append targets (list selection)))))
  nil)

;;;###autoload
(defun consult-jj-rebase-onto (&optional source destination root selection arrangement)
  "Rebase SOURCE onto DESTINATION.
Interactively, choose both revisions and whether to include descendants.
A universal prefix includes descendants.  See `consult-jj-rebase' for
target types and the ROOT, SELECTION, and ARRANGEMENT arguments."
  (interactive
   (or (consult-jj-transient-scope)
       (list nil nil nil
             (and (equal current-prefix-arg '(4)) 'source))))
  (consult-jj--rebase-with-placement
   source destination 'onto root selection arrangement))

;;;###autoload
(defun consult-jj-rebase-after (&optional source destination root selection arrangement)
  "Insert SOURCE after DESTINATION by rebasing.
Interactively, choose both revisions and whether to include descendants.
A universal prefix includes descendants.  See `consult-jj-rebase' for
target types and the ROOT, SELECTION, and ARRANGEMENT arguments."
  (interactive
   (or (consult-jj-transient-scope)
       (list nil nil nil
             (and (equal current-prefix-arg '(4)) 'source))))
  (consult-jj--rebase-with-placement
   source destination 'after root selection arrangement))

;;;###autoload
(defun consult-jj-rebase-before (&optional source destination root selection arrangement)
  "Insert SOURCE before DESTINATION by rebasing.
Interactively, choose both revisions and whether to include descendants.
A universal prefix includes descendants.  See `consult-jj-rebase' for
target types and the ROOT, SELECTION, and ARRANGEMENT arguments."
  (interactive
   (or (consult-jj-transient-scope)
       (list nil nil nil
             (and (equal current-prefix-arg '(4)) 'source))))
  (consult-jj--rebase-with-placement
   source destination 'before root selection arrangement))

(transient-define-prefix consult-jj--rebase-arrangement-menu ()
  "Choose the relationship between selected commits."
  ["Selected commits"
   ("s" "Stack selected commits" consult-jj--rebase-stack)
   ("e" "Rebase each onto destination" consult-jj--rebase-each)])

(defun consult-jj--rebase-arrangement (source destination root placement)
  "Choose how to rebase SOURCE relative to DESTINATION in ROOT using PLACEMENT."
  (transient-setup 'consult-jj--rebase-arrangement-menu nil nil
                   :scope (list source destination root placement)))

(defun consult-jj--rebase-stack (source destination root placement)
  "Rebase SOURCE commits as a stack relative to DESTINATION in ROOT.
Use PLACEMENT to position the stack.
Interactively, take the arguments from the active rebase menu."
  (interactive (consult-jj-transient-scope))
  (consult-jj--continue-rebase
   source destination root placement 'revision 'stack))

(defun consult-jj--rebase-each (source destination root placement)
  "Rebase each SOURCE commit separately relative to DESTINATION in ROOT.
Use PLACEMENT to position each commit.
Interactively, take the arguments from the active rebase menu."
  (interactive (consult-jj-transient-scope))
  (consult-jj--continue-rebase
   source destination root placement 'revision 'each))

(transient-define-prefix consult-jj--rebase-selection-menu ()
  "Choose which commits to rebase."
  ["Selection"
   ("s" "Commit and descendants" consult-jj--rebase-select-source)
   ("r" "Commit only" consult-jj--rebase-select-revision)])

(defun consult-jj--rebase-selection (source destination root placement)
  "Choose the scope of SOURCE for rebasing onto DESTINATION in ROOT.
Retain PLACEMENT for the chosen operation."
  (transient-setup 'consult-jj--rebase-selection-menu nil nil
                   :scope (list source destination root placement)))

(defun consult-jj--rebase-select-source
    (source destination root placement)
  "Rebase SOURCE and its descendants relative to DESTINATION in ROOT.
Use PLACEMENT and the active rebase menu state when interactive."
  (interactive (consult-jj-transient-scope))
  (consult-jj--continue-rebase
   source destination root placement 'source))

(defun consult-jj--rebase-select-revision
    (source destination root placement)
  "Rebase only SOURCE relative to DESTINATION in ROOT.
Use PLACEMENT and the active rebase menu state when interactive."
  (interactive (consult-jj-transient-scope))
  (consult-jj--continue-rebase
   source destination root placement 'revision))

(defun consult-jj--continue-rebase
    (source destination root placement selection &optional arrangement)
  "Resume the rebase of SOURCE relative to DESTINATION in ROOT.
Use PLACEMENT, SELECTION, and ARRANGEMENT from the rebase menu."
  (if placement
      (consult-jj--rebase-at-placement
       placement source destination root selection arrangement)
    (consult-jj--open-rebase-placement
     source destination root selection arrangement)))

(defun consult-jj--choose-rebase-arrangement
    (source destination root placement arrangement)
  "Choose ARRANGEMENT for rebasing SOURCE relative to DESTINATION in ROOT.
Use PLACEMENT to position the result."
  (unless (memq arrangement '(nil stack each))
    (user-error "consult-jj: Invalid rebase arrangement `%s'" arrangement))
  (if arrangement
      (consult-jj--continue-rebase
       source destination root placement 'revision arrangement)
    (consult-jj--rebase-arrangement source destination root placement)))

(defun consult-jj--open-rebase-placement
    (source destination root selection &optional arrangement)
  "Choose placement for rebasing SOURCE relative to DESTINATION in ROOT.
Pass SELECTION and ARRANGEMENT to the chosen rebase action."
  (consult-jj-choose-placement
   #'consult-jj--rebase-at-placement
   (list source destination root selection arrangement)))

(defun consult-jj--rebase-at-placement
    (placement source destination root selection &optional arrangement)
  "Rebase SOURCE relative to DESTINATION using PLACEMENT."
  (pcase placement
    ('onto
     (consult-jj-rebase-onto
      source destination root selection arrangement))
    ('after
     (consult-jj-rebase-after
      source destination root selection arrangement))
    ('before
     (consult-jj-rebase-before
      source destination root selection arrangement))
    (_
     (error "Consult-jj: invalid rebase placement `%s'" placement))))

(defun consult-jj--rebase-with-placement
    (source destination placement root selection &optional arrangement)
  "Rebase SOURCE at DESTINATION using PLACEMENT and SELECTION under ROOT."
  (consult-jj--validate-rebase-selection selection)
  (when-let* ((targets
               (consult-jj--read-rebase-targets
                source destination root (format "Rebase %s: " placement))))
    (pcase-let ((`(,source ,destination ,root) targets))
      (cond
       ((consult-jj--multiple-rebase-sources-p source)
        (if arrangement
            (consult-jj--perform-multiple-rebase
             source destination placement root arrangement)
          (consult-jj--choose-rebase-arrangement
           source destination root placement nil)))
       (selection
        (let ((consult-jj-commit-modified-root
               (file-name-as-directory (expand-file-name root))))
          (consult-jj-jj-rebase
           (consult-jj-revision-id source)
           (consult-jj-revision-id destination)
           placement root selection)
          (run-hooks 'consult-jj-commit-modified-hook)))
       (t
        (consult-jj--rebase-selection
         source destination root placement)))))
  nil)

(defun consult-jj--read-rebase-targets
    (source destination root destination-prompt)
  "Return SOURCE, DESTINATION, and ROOT for a rebase, reading omitted values.
DESTINATION-PROMPT labels the revision destination selection."
  (setq root (or root (consult-jj-project-root)))
  (when (and (listp source) (null (cdr source)))
    (setq source (car source)))
  (let ((default-directory root))
    (setq source (or source
                     (consult-jj-read-revision "Revision to rebase: " root)))
    (when source
      (setq destination
            (or destination
                (consult-jj-read-revision destination-prompt root)))
      (when destination
        (list source destination root)))))

(defun consult-jj--multiple-rebase-sources-p (source)
  "Return non-nil when SOURCE represents multiple rebase targets."
  (and (listp source) (cdr source)))

(defun consult-jj--validate-rebase-selection (selection)
  "Signal an error unless SELECTION is nil, `source', or `revision'."
  (unless (memq selection '(nil source revision))
    (error "Consult-jj: invalid rebase selection `%s'" selection)))

(provide 'consult-jj-rebase)
;;; consult-jj-rebase.el ends here
