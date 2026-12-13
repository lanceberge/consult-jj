;;; consult-jj-op-log.el --- Operation and evolution logs -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Browse repository operations and the evolution of individual revisions.

;;; Code:

(require 'cl-lib)
(require 'consult)
(require 'diff-mode)
(require 'subr-x)
(require 'consult-jj-core)
(require 'consult-jj-diff)
(require 'consult-jj-queries)
(require 'consult-jj-revision)
(require 'consult-jj-ui)

;;; Operation log

(defcustom consult-jj-op-log-counts '(50 100 200 all)
  "Ordered count tiers used by `consult-jj-op-log'.
Use M-+ to show more operations in the picker and M-- to show fewer.
Numeric entries must be positive and strictly increasing.  The final entry
must be `all'."
  :type '(repeat
          (choice (integer :tag "Operation count")
                  (const :tag "All operations" all)))
  :set
  (lambda (symbol value)
    (unless
        (and
         (consp value)
         (eq (car (last value)) 'all)
         (= (cl-count 'all value) 1)
         (let ((numbers (butlast value)))
           (and numbers
                (cl-every (lambda (number)
                            (and (integerp number) (> number 0)))
                          numbers)
                (cl-loop for (left right) on numbers
                         while right
                         always (< left right)))))
      (error "consult-jj: Operation-log counts must increase and end with `all'"))
    (set-default symbol value))
  :group 'consult-jj)

(defcustom consult-jj-op-log-function #'consult-jj-collect-operations
  "Function used by `consult-jj-op-log' to collect operation-log entries.
The function receives the repository root and a positive count or `all', then
returns a list of `consult-jj-operation' objects."
  :type 'function
  :group 'consult-jj)

(defcustom consult-jj-op-show-buffer-name "*consult-jj-op-show*"
  "Name of the reusable buffer used for showing operations."
  :type 'string
  :group 'consult-jj)

(defcustom consult-jj-op-diff-buffer-name "*consult-jj-op-diff*"
  "Name of the reusable buffer used for comparing operations."
  :type 'string
  :group 'consult-jj)

(defcustom consult-jj-op-log-preview-style 'diff
  "Preview style used by `consult-jj-read-operation'.
The `diff' style includes file patches, `show' shows the operation
summary, and nil disables preview."
  :type '(choice (const :tag "Operation and patch" diff)
                 (const :tag "Show operation summary" show)
                 (const :tag "No preview" nil))
  :group 'consult-jj)

(defcustom consult-jj-op-revert-confirm t
  "Whether to ask for confirmation before reverting an operation."
  :type 'boolean
  :group 'consult-jj)

(defcustom consult-jj-op-restore-confirm t
  "Whether to ask for confirmation before restoring the entire repository state."
  :type 'boolean
  :group 'consult-jj)

(defcustom consult-jj-undo-prefix-arg-confirm t
  "Whether `consult-jj-undo' confirms for a nonnegative prefix argument.
A negative prefix delegates to `consult-jj-redo' and therefore uses
`consult-jj-redo-prefix-arg-confirm'."
  :type 'boolean
  :group 'consult-jj)

(defcustom consult-jj-redo-prefix-arg-confirm t
  "Whether `consult-jj-redo' confirms for a nonnegative prefix argument.
A negative prefix delegates to `consult-jj-undo' and therefore uses
`consult-jj-undo-prefix-arg-confirm'."
  :type 'boolean
  :group 'consult-jj)

(defvar consult-jj-op-log--last-count nil
  "Most recent count tier used by an operation-log session.")

(defvar consult-jj-op-log-minibuffer-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "M-+") #'consult-jj-op-log-expand)
    (define-key map (kbd "M--") #'consult-jj-op-log-shrink)
    map)
  "Keymap active in `consult-jj-op-log' minibuffers.")

(define-minor-mode consult-jj-op-log-minibuffer-mode
  "Enable operation-log tier commands in the current minibuffer."
  :init-value nil
  :lighter nil
  :keymap consult-jj-op-log-minibuffer-mode-map)

(defvar-keymap consult-jj-op-mode-map
  "q" #'quit-window)

(define-derived-mode consult-jj-op-mode consult-jj-diff-mode "Consult-JJ-Operation"
  "Major mode for read-only Jujutsu operation output."
  (setq buffer-read-only t))

;;;###autoload
(defun consult-jj-undo (&optional prefix)
  "Undo the last Jujutsu operation.
With positive numeric PREFIX, undo that many.  Zero and a universal prefix
also mean one.  An undo with an explicit prefix asks for confirmation if
`consult-jj-undo-prefix-arg-confirm' is enabled.
A negative prefix uses `consult-jj-redo' and its confirmation setting."
  (interactive "P")
  (let ((count (consult-jj-op-log--prefix-count prefix)))
    (if (< count 0)
        (consult-jj-redo (- count))
      (consult-jj-op-log--run-repeated
       "undo" "Undo" prefix consult-jj-undo-prefix-arg-confirm))))

;;;###autoload
(defun consult-jj-redo (&optional prefix)
  "Redo the most recently undone Jujutsu operation.
With positive numeric PREFIX, redo that many.  Zero and a universal prefix
also mean one.  A redo with an explicit prefix asks for confirmation if
`consult-jj-redo-prefix-arg-confirm' is enabled.
A negative prefix uses `consult-jj-undo' and its confirmation setting."
  (interactive "P")
  (let ((count (consult-jj-op-log--prefix-count prefix)))
    (if (< count 0)
        (consult-jj-undo (- count))
      (consult-jj-op-log--run-repeated
       "redo" "Redo" prefix consult-jj-redo-prefix-arg-confirm))))

(defun consult-jj-op-log--prefix-count (prefix)
  "Return the undo or redo count represented by raw PREFIX."
  (cond
   ((eq prefix '-) -1)
   ((and (integerp prefix) (/= prefix 0)) prefix)
   (t 1)))

(defun consult-jj-op-log--run-repeated (command verb prefix confirm)
  "Run Jujutsu COMMAND for the count represented by PREFIX.
VERB names the operation in the confirmation prompt.  When CONFIRM is
non-nil, an explicit PREFIX requires confirmation."
  (let ((count (consult-jj-op-log--prefix-count prefix)))
    (when (or (null prefix)
              (not confirm)
              (y-or-n-p (format "%s %d entries? " verb count)))
      (let ((root (consult-jj-project-root))
            modified-p)
        (unwind-protect
            (dotimes (_ count)
              (consult-jj-jj-run root command)
              (setq modified-p t))
          (when modified-p
            (let ((consult-jj-commit-modified-root root))
              (run-hooks 'consult-jj-commit-modified-hook))))))))

;;;###autoload
(defun consult-jj-op-log (&optional prefix)
  "Select and inspect an entry from the current project's operation log.
Without PREFIX, start at the first configured count tier.  A positive numeric
PREFIX uses that exact count.  A universal PREFIX starts with all operations."
  (interactive "P")
  (let* ((root (consult-jj-project-root))
         (default-directory root)
         (count
          (cond
           ((eq prefix 'all) 'all)
           ((integerp prefix)
            (if (> prefix 0)
                prefix
              (user-error "consult-jj: Operation-log count must be positive")))
           ((consp prefix) 'all)
           (t (car consult-jj-op-log-counts))))
         (operations (funcall consult-jj-op-log-function root count)))
    (setq consult-jj-op-log--last-count count)
    (if (null operations)
        (message "No Jujutsu operations found.")
      (when-let* ((selected
                   (consult-jj-op-log--read operations nil root count)))
        (consult-jj-op-show selected))))
  nil)

;;;###autoload
(defun consult-jj-op-log-expand ()
  "Show the next larger count in `consult-jj-op-log-counts'.
Outside the operation picker, reopen it one tier above the last used count."
  (interactive)
  (consult-jj-op-log--move-count 1))

;;;###autoload
(defun consult-jj-op-log-shrink ()
  "Show the next smaller count in `consult-jj-op-log-counts'.
Outside the operation picker, reopen it one tier below the last used count."
  (interactive)
  (consult-jj-op-log--move-count -1))

;;;###autoload
(defun consult-jj-op-show (&optional operation)
  "Inspect OPERATION in a reusable read-only buffer.
OPERATION may be an operation candidate or an operation string accepted by jj.
Interactively, prompt for an operation when OPERATION is omitted."
  (interactive)
  (let* ((root (consult-jj-project-root))
         (default-directory root)
         (operation
          (or operation
              (consult-jj-read-operation
               (funcall consult-jj-op-log-function
                        root (car consult-jj-op-log-counts)))))
         (id (consult-jj-op-log--operation-id operation)))
    (when id
      (setq id (consult-jj-resolve-operation-id root id))
      (consult-jj-op-log--display-comparison
       root (list "op" "show" "--ignore-working-copy" "--no-graph" "--patch" id
                  "-T" "description ++ \"\\n\"")
       "before operation" id consult-jj-op-show-buffer-name))))

;;;###autoload
(defun consult-jj-op-diff (&optional from to)
  "Compare operation FROM with operation TO in a reusable read-only buffer.
FROM and TO can be operation candidates or operation strings accepted by jj.
Interactively, choose the two operations in order."
  (interactive)
  (consult-jj-op-log--compare
   from to
   (lambda (root left right)
     (setq left (consult-jj-resolve-operation-id root left)
           right (consult-jj-resolve-operation-id root right))
     (consult-jj-op-log--display-comparison
      root (list "op" "diff" "--ignore-working-copy" "--no-graph" "--patch" "--from" left "--to" right)
      left right consult-jj-op-diff-buffer-name))))

(defun consult-jj-op-log--mark-file (start commit root command from to)
  "Attach an Ediff comparison for COMMIT to the patch at START."
  (forward-line)
  (let* ((end (if (re-search-forward
                   (rx bol (or "diff --git " eol (seq (in "+-") " " "\0"))) nil t)
                  (match-beginning 0) (point-max)))
         (header (save-excursion
                   (goto-char start)
                   (buffer-substring start (if (re-search-forward "^@@" end t)
                                               (match-beginning 0) end))))
         (hunk (car (consult-jj-diff-parse-diff header))))
    (put-text-property
     start end 'consult-jj-ediff
     (lambda ()
       (consult-jj-ediff-staged-comparison
        root command commit (consult-jj-hunk-old-path hunk) (consult-jj-hunk-new-path hunk)
        from to)))
    (goto-char end)))

(defun consult-jj-op-log--display-comparison (root command from to name)
  "Display jj COMMAND from ROOT in buffer NAME with file-level Ediff."
  (let* ((summary (consult-jj-jj-run root "config" "get" "templates.commit_summary"))
         ;; An operation can change the same path in several commits. Frame the
         ;; full ID independently of the user's visible commit summary.
         (template (format "concat(\"\\0\", commit_id, \"\\0\", %s)" summary))
         (args (append command (list "--git" "--config"
                                     (concat "templates.commit_summary=" (json-serialize template))))))
    (with-temp-buffer
      (insert (consult-jj-jj-stdout root args))
      (goto-char (point-min))
      (let (commit)
        (while (re-search-forward
                (rx (or (seq "\0" (group (+ hex-digit)) "\0") (seq bol "diff --git "))) nil t)
          (cond ((match-beginning 1)
                 (setq commit (match-string 1))
                 (replace-match "" t t))
                (commit
                 (consult-jj-op-log--mark-file (line-beginning-position) commit root command from to)))))
      (consult-jj-display-diff (buffer-string) name root #'consult-jj-op-mode))))

(defun consult-jj-op-log--compare (from to action)
  "Read missing FROM and TO operations and call ACTION with ROOT and their IDs."
  (let* ((root (consult-jj-project-root))
         (default-directory root)
         (operations
          (when (or (null from) (null to))
            (funcall consult-jj-op-log-function
                     root (car consult-jj-op-log-counts)))))
    (when-let* ((from
                 (or from
                     (consult-jj-read-operation
                      operations "From operation: ")))
                (to
                 (or to
                     (consult-jj-read-operation
                      (consult-jj-op-log--exclude-operation operations from)
                      "To operation: "))))
      (funcall action root (consult-jj-op-log--operation-id from)
               (consult-jj-op-log--operation-id to)))))

;;;###autoload
(defun consult-jj-op-ediff (&optional from to)
  "Select a changed file between operations FROM and TO and open Ediff.
Prompt for missing operations as in `consult-jj-op-diff'.  Compare the
file versions provided by `jj op diff', including changes outside @."
  (interactive)
  (consult-jj-op-log--compare from to #'consult-jj-ediff-operations))

;;;###autoload
(defun consult-jj-op-revert (&optional operation confirmed)
  "Revert OPERATION while retaining later work.
OPERATION may be an operation candidate or an operation string accepted by jj.
Interactively, prompt for an operation and ask for confirmation if
`consult-jj-op-revert-confirm' is non-nil.
With CONFIRMED non-nil, skip confirmation."
  (interactive)
  (let* ((root (consult-jj-project-root))
         (default-directory root)
         (operation
          (or operation
              (consult-jj-read-operation
               (funcall consult-jj-op-log-function
                        root (car consult-jj-op-log-counts))))))
    (when (and operation
               (or confirmed
                   (null consult-jj-op-revert-confirm)
                   (y-or-n-p
                    (format
                     "Revert operation %s (%s)? "
                     (consult-jj-op-log--operation-description operation)
                     (consult-jj-op-log--short-id operation)))))
      (consult-jj-jj-run
       root "op" "revert" (consult-jj-op-log--operation-id operation))
      (let ((consult-jj-commit-modified-root root))
        (run-hooks 'consult-jj-commit-modified-hook)))))

;;;###autoload
(defun consult-jj-op-restore (&optional operation confirmed)
  "Restore the entire repository state recorded by OPERATION.
OPERATION may be an operation candidate or an operation string accepted by jj.
Interactively, choose an operation.  Confirmation follows
`consult-jj-op-restore-confirm' unless CONFIRMED is non-nil.
The restore uses the default scope of `jj op restore', including
remote-tracking state.  The command runs
`consult-jj-commit-modified-hook' after a successful restore."
  (interactive)
  (let* ((root (consult-jj-project-root))
         (default-directory root)
         (operation
          (or operation
              (consult-jj-read-operation
               (funcall consult-jj-op-log-function
                        root (car consult-jj-op-log-counts))))))
    (when (and operation
               (or confirmed
                   (null consult-jj-op-restore-confirm)
                   (y-or-n-p
                    (format
                     "Restore entire repository state to operation %s (%s)? "
                     (consult-jj-op-log--operation-description operation)
                     (consult-jj-op-log--short-id operation)))))
      (consult-jj-jj-run
       root "op" "restore" (consult-jj-op-log--operation-id operation))
      (let ((consult-jj-commit-modified-root root))
        (run-hooks 'consult-jj-commit-modified-hook)))))

(defun consult-jj-read-operation (operations &optional prompt)
  "Read and return one structured operation from OPERATIONS, or nil.
Completion candidates show only operation descriptions.  PROMPT defaults to
`Jujutsu operations: '."
  (consult-jj-op-log--read operations prompt nil nil))

(defun consult-jj-op-log--read (operations prompt live-root count)
  "Read one of OPERATIONS using PROMPT, or return nil.
When LIVE-ROOT is non-nil, register a refreshable operation-log session there.
COUNT is the active tier retained by that live session."
  (let ((candidates (consult-jj-op-log--candidates operations)))
    (when candidates
      (let ((read
             (lambda ()
               (consult--read
                (if live-root
                    (consult-jj-session-collection
                     candidates live-root 'op-log count
                     #'consult-jj-op-log--collect-session-operations
                     #'consult-jj-op-log--present-session-operations)
                  candidates)
                :prompt (or prompt "Jujutsu operations: ")
                :category 'consult-jj-operation
                :require-match t
                :sort nil
                :lookup #'consult-jj-op-log--lookup-operation
                :predicate #'consult-jj-op-log--narrow-p
                :narrow '((?s . "Snapshot") (?o . "Other"))
                :history '(:input consult--line-history)
                :state (consult-jj-op-log--preview-state)))))
        (if live-root
            (minibuffer-with-setup-hook
                #'consult-jj-op-log-minibuffer-mode
              (funcall read))
          (funcall read))))))

(defun consult-jj-op-log--move-count (step)
  "Move the current operation-log count by STEP, which must be 1 or -1."
  (let* ((session (consult-jj-session-current 'op-log))
         (current
          (if session
              (consult-jj-session-tier session)
            consult-jj-op-log--last-count))
         (next (and current
                    (consult-jj-op-log--adjacent-count current step))))
    (unless current
      (user-error "consult-jj: No operation-log tier to %s"
                  (if (= step 1) "expand" "shrink")))
    (if (null next)
        (message "consult-jj: Operation log is already at the %s tier"
                 (if (= step 1) "broadest" "narrowest"))
      (setq consult-jj-op-log--last-count next)
      (if session
          (consult-jj-session-set-tier session next)
        (consult-jj-op-log next))))
  nil)

(defun consult-jj-op-log--adjacent-count (current step)
  "Return the configured count adjacent to CURRENT in direction STEP."
  (let ((numbers (cl-remove-if-not #'integerp consult-jj-op-log-counts)))
    (if (= step 1)
        (or (cl-find-if (lambda (count)
                          (and (integerp current) (> count current)))
                        numbers)
            (and (not (eq current 'all))
                 (memq 'all consult-jj-op-log-counts)
                 'all))
      (car
       (last
        (cl-remove-if-not
         (lambda (count)
           (or (eq current 'all)
               (and (integerp current) (< count current))))
         numbers))))))

(defun consult-jj-op-log--operation-id (operation)
  "Return the full ID represented by OPERATION."
  (cond
   ((consult-jj-operation-p operation)
    (consult-jj-operation-id operation))
   ((stringp operation) operation)
   ((null operation) nil)
   (t (user-error "consult-jj: Invalid Jujutsu operation `%S'" operation))))

(defun consult-jj-op-log--operation-description (operation)
  "Return a confirmation description for OPERATION."
  (let ((description
         (and (consult-jj-operation-p operation)
              (consult-jj-operation-description operation))))
    (if (string-empty-p (or description ""))
        "(no operation description)"
      description)))

(defun consult-jj-op-log--short-id (operation)
  "Return the short ID represented by OPERATION."
  (let ((id (consult-jj-op-log--operation-id operation)))
    (substring id 0 (min 12 (length id)))))

(defun consult-jj-op-log--exclude-operation (operations excluded)
  "Return OPERATIONS without the entry represented by EXCLUDED."
  (let ((excluded-id (consult-jj-op-log--operation-id excluded)))
    (cl-remove-if
     (lambda (operation)
       (equal (consult-jj-op-log--operation-id operation) excluded-id))
     operations)))

(defun consult-jj-op-log--preview-state ()
  "Return the preview state selected by `consult-jj-op-log-preview-style'."
  (pcase consult-jj-op-log-preview-style
    ((or 'diff 'show)
     (let ((root default-directory)
           (patch (eq consult-jj-op-log-preview-style 'diff)))
       (consult-jj-diff-preview-state
        (lambda (operation)
          (consult-jj-operation-summary root (consult-jj-operation-id operation) patch))
        "*consult-jj-op-log-preview*" #'consult-jj-op-mode)))
    ('nil nil)
    (style
     (user-error "consult-jj: Invalid operation-log preview style `%s'" style))))

(defun consult-jj-op-log--collect-session-operations (root count _source-rev)
  "Collect operation-log entries under ROOT for COUNT."
  (funcall consult-jj-op-log-function
           root (or count (car consult-jj-op-log-counts))))

(defun consult-jj-op-log--present-session-operations (operations _root)
  "Present OPERATIONS as completion candidates."
  (consult-jj-op-log--candidates operations))

(consult-jj-session-register-adapter
 'op-log
 #'consult-jj-op-log--collect-session-operations
 #'consult-jj-op-log--present-session-operations)

(defun consult-jj-op-log--candidates (operations)
  "Build completion candidates for OPERATIONS in source order."
  (cl-loop for operation in operations
           for index from 0
           collect (consult-jj-op-log--candidate operation index)))

(defun consult-jj-op-log--candidate (operation index)
  "Build a completion candidate for OPERATION disambiguated by INDEX."
  (let* ((description (consult-jj-operation-description operation))
         (display (if (string-empty-p (or description ""))
                      "(no operation description)"
                    description))
         (candidate (consult--tofu-append display index)))
    (add-text-properties
     0 1
     (list 'consult-jj-operation operation
           'consult-jj-history-index index
           'consult-jj-op-log-kind
           (if (consult-jj-operation-snapshot-p operation) ?s ?o))
     candidate)
    candidate))

(defun consult-jj-op-log--lookup-operation (selected candidates &rest _)
  "Return the structured operation for SELECTED from CANDIDATES."
  (when-let* ((candidate (car (member selected candidates))))
    (get-text-property 0 'consult-jj-operation candidate)))

(defun consult-jj-op-log--narrow-p (candidate)
  "Return non-nil when CANDIDATE is visible under the active narrow."
  (or (null consult--narrow)
      (eq (get-text-property 0 'consult-jj-op-log-kind candidate)
          consult--narrow)))

;;; Revision evolution

(defcustom consult-jj-evolog-preview-style 'diff
  "Preview the selected rewrite's patch, or disable preview with nil."
  :type '(choice (const :tag "Diff" diff) (const :tag "None" nil))
  :group 'consult-jj)

(defcustom consult-jj-evolog-buffer-name "*consult-jj-evolog*"
  "Buffer for viewing a historical version's patch."
  :type 'string
  :group 'consult-jj)

(defun consult-jj-evolog--revision (revision)
  "Return the revset for REVISION, pinning structured targets to their commit."
  (if (stringp revision) revision
    (let ((commit (pcase revision
                    ((pred consult-jj-bookmark-p) (consult-jj-bookmark-target-commit revision))
                    ((pred consult-jj-tag-p) (consult-jj-tag-target-commit revision))
                    ((pred consult-jj-commit-p) revision))))
      (unless commit (user-error "Select a revision with one commit target"))
      (format "commit_id(%s)" (consult-jj-commit-id commit)))))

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
                            (consult-jj-diff-preview-state
                             (apply-partially #'consult-jj-evolution-patch root)
                             "*consult-jj-evolog-preview*")))))

(defun consult-jj-evolog-show (entry)
  "Visit the rewrite patch of the historical version ENTRY."
  (let ((root (consult-jj-project-root)))
    (consult-jj-display-diff (consult-jj-evolution-patch root entry)
                             consult-jj-evolog-buffer-name root)))

(defun consult-jj-evolog-show-operation (entry)
  "Visit the repository operation that recorded ENTRY."
  (consult-jj-op-show (or (consult-jj-evolution-entry-operation-id entry)
                          (user-error "This version has no recorded operation"))))

(defun consult-jj-evolog-interdiff (from to history)
  "Compare the patches of evolution entries FROM and TO.
Choose TO from HISTORY when it is omitted."
  (let* ((root (consult-jj-project-root))
         (default-directory root))
    (when-let* ((to (or to (consult-jj-evolog--read root history "Compare to version: " from))))
      (consult-jj-display-diff
       (consult-jj-evolution-interdiff root from to)
       consult-jj-evolog-buffer-name root))))

;;;###autoload
(defun consult-jj-evolog (&optional revision)
  "Browse versions of REVISION and display the selected version's patch.
Interactively, use `@'.  With a prefix, choose a revision.
REVISION can be a commit, bookmark, tag, or revset string.  Bookmark and
tag candidates must carry a single commit target."
  (interactive (list (when current-prefix-arg (consult-jj-read-revision))))
  (let* ((root (consult-jj-project-root))
         (default-directory root)
         (entries (consult-jj-collect-evolution-entries root (consult-jj-evolog--revision (or revision "@")))))
    (when-let* ((entry (and entries (consult-jj-evolog--read root entries "Evolution: "))))
      (consult-jj-evolog-show entry))))

(provide 'consult-jj-op-log)
;;; consult-jj-op-log.el ends here
