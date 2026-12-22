;;; consult-jj-log.el --- Commit log and revset readers -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Format, preview and select commits by log tier or revset.

;;; Code:

(require 'cl-lib)
(require 'consult)
(require 'diff-mode)
(require 'subr-x)
(require 'consult-jj-core)
(require 'consult-jj-queries)
(require 'consult-jj-ui)

;;; Commit presentation

(defcustom consult-jj-log-preview-style 'diff
  "Preview style used by `consult-jj-read-commit'.
The `diff' style shows the selected commit and its patch.  The `none' style
disables preview."
  :type '(choice (const :tag "Diff" diff)
                 (const :tag "None" none))
  :group 'consult-jj)

(make-obsolete-variable 'consult-jj-log-preview
                        'consult-jj-log-preview-style "0.2.0")

(defcustom consult-jj-log-visit-function #'consult-jj-default-log-visit
  "Function used by `consult-jj-log' to visit a selected commit.
The function receives the selected full commit ID.  `default-directory' is
dynamically bound to the repository root while the function runs."
  :type 'function
  :group 'consult-jj)

(defcustom consult-jj-log-buffer-name "*consult-jj-show*"
  "Name of the persistent buffer used to show a selected commit."
  :type 'string
  :group 'consult-jj)

(defconst consult-jj-log-preview-buffer-name "*consult-jj-log-preview*"
  "Base name of the temporary commit preview buffer.")

(defconst consult-jj-commit-display--filters
  '((?b "Bookmarked" consult-jj-commit-display--bookmarked-p)
    (?c "Conflicted" consult-jj-commit-conflicted-p)
    (?d "Divergent" consult-jj-commit-divergent-p)
    (?m "Mine" consult-jj-commit-mine-p)
    (?t "Tagged" consult-jj-commit-tags))
  "Commit filters as (KEY LABEL PREDICATE) entries.")

(defconst consult-jj-commit-narrow
  `(:keys ,(mapcar (pcase-lambda (`(,key ,label ,_)) (cons key label))
                   consult-jj-commit-display--filters)
          :predicate consult-jj-commit-display--narrow-p)
  "Consult narrowing for commit candidates.")

(defvar consult-jj-commit-two-line-candidate-hook nil)

;;;###autoload
(define-minor-mode consult-jj-commit-two-line-mode
  "Present commit selector candidates on two physical rows.
Toggling the global mode does not refresh an already open commit selector.
The new presentation takes effect on the next commit read or ordinary
candidate refresh."
  :global t
  :init-value nil
  :group 'consult-jj)

(defun consult-jj-default-log-visit (commit-id)
  "Display COMMIT-ID and its diff in a persistent consult-jj buffer."
  (consult-jj-commit-display--display-commit commit-id))

(defun consult-jj-commit-display--narrow-p (candidate)
  "Match a commit or its display string CANDIDATE against the active key."
  (when-let* ((commit (if (stringp candidate)
                          (get-text-property 0 'consult-jj-commit candidate)
                        candidate))
              ((consult-jj-commit-p commit))
              (filter (assq consult--narrow consult-jj-commit-display--filters)))
    (funcall (caddr filter) commit)))

(defun consult-jj-commit-display--bookmarked-p (commit)
  "Return non-nil when COMMIT has a local or remote bookmark."
  (or (consult-jj-commit-bookmarks commit)
      (consult-jj-commit-remote-bookmarks commit)))

(defun consult-jj--commit-candidate (commit index)
  "Build a completion candidate for COMMIT disambiguated by INDEX."
  (let* ((subject (consult-jj-commit-subject commit))
         (candidate (consult--tofu-append
                     (if consult-jj-commit-two-line-mode
                         subject
                       (concat (consult-jj-commit-graph-prefix commit) subject))
                     index)))
    (put-text-property 0 1 'consult-jj-commit commit candidate)
    (when consult-jj-commit-two-line-mode
      ;; The graph header already includes the change identity.
      (let* ((fields (consult-jj-annotation-fields
                      commit candidate
                      (remq #'consult-jj-annotate-commit-change-identity
                            consult-jj-commit-annotations)))
             (display (concat (consult-jj-commit-two-line-graph-prefix commit)
                              (consult-jj-format-revision-identity commit)
                              (when fields (concat consult-jj-annotation-separator fields))
                              "\n"
                              (consult-jj-commit-two-line-graph-continuation commit)
                              subject)))
        (add-text-properties 0 (1- (length candidate))
                             (list 'display display 'consult-jj-two-line-display display)
                             candidate))
      (run-hook-with-args 'consult-jj-commit-two-line-candidate-hook
                          commit candidate))
    candidate))

(defun consult-jj-commit-candidates (commits)
  "Build completion candidates for structured COMMITS in source order."
  (cl-loop for commit in commits
           for index from 0
           collect (consult-jj--commit-candidate commit index)))

(defun consult-jj-lookup-commit (selected candidates &rest _)
  "Return the commit object for SELECTED from CANDIDATES."
  (when-let* ((candidate (car (member selected candidates))))
    (get-text-property 0 'consult-jj-commit candidate)))

(defun consult-jj-log-preview-state ()
  "Return the preview state selected by `consult-jj-log-preview-style'."
  (pcase consult-jj-log-preview-style
    ('diff
     (consult-jj-commit-diff-preview-state))
    ('none nil)
    (style (user-error "consult-jj: Invalid log preview style `%s'" style))))

(defun consult-jj-commit-diff-preview-state ()
  "Return the commit patch preview used by log and tag readers."
  (let ((root default-directory))
    (consult-jj-buffer-preview-state
     (lambda (commit) (consult-jj-commit-diff root (consult-jj-commit-id commit)))
     consult-jj-log-preview-buffer-name #'diff-mode)))

(defun consult-jj-commit-display--display-commit (commit-id)
  "Render COMMIT-ID into the persistent log display buffer."
  (consult-jj-display-buffer (consult-jj-commit-diff default-directory commit-id)
                             consult-jj-log-buffer-name default-directory #'diff-mode))

;;; Live revset queries

(defcustom consult-jj-revset-narrow-key "C-c C-n"
  "Prefix for Consult narrowing while typing a revset.
Use the prefix followed by SPC to widen the list of commits."
  :type 'key
  :group 'consult-jj)

(defun consult-jj-revset--keymap ()
  "Keep spaces literal in expressions and widen with prefix followed by SPC."
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "SPC") #'self-insert-command)
    (define-key map (kbd (concat consult-jj-revset-narrow-key " SPC"))
                (lambda () (interactive) (consult-narrow nil)))
    map))

(define-minor-mode consult-jj-revset-minibuffer-mode
  "Local mode for the revset expression minibuffer."
  :lighter nil)

(defun consult-jj-revset--diagnose (&optional message errorp)
  "Replace the inline diagnostic with MESSAGE, marking jj's location for ERRORP."
  (remove-overlays (point-min) (point-max) 'category 'consult-jj-revset-diagnostic)
  (when message
    (let ((note (make-overlay (point-max) (point-max))))
      (overlay-put note 'category 'consult-jj-revset-diagnostic)
      (overlay-put note 'after-string
                   (propertize (concat "  " (car (split-string message "\n")))
                               'face (if errorp 'error 'shadow) 'help-echo message)))
    (when (and errorp (string-match "--> \\([0-9]+\\):\\([0-9]+\\)" message))
      (let ((line (string-to-number (match-string 1 message)))
            (column (string-to-number (match-string 2 message))))
        (save-excursion
          (goto-char (minibuffer-prompt-end))
          (when (> line 1) (forward-line (1- line)))
          (goto-char (min (line-end-position) (+ (point) column -1)))
          ;; An error at EOF points just beyond the last input character.
          (when (and (eobp) (> (point) (minibuffer-prompt-end))) (backward-char))
          (let ((mark (make-overlay (point) (min (point-max) (1+ (point))))))
            (overlay-put mark 'category 'consult-jj-revset-diagnostic)
            (overlay-put mark 'face 'error)))))))

(defun consult-jj-revset--publish (sink process parse output)
  "Publish the completed PROCESS response to SINK using PARSE for its OUTPUT."
  (condition-case err
      (if (zerop (process-exit-status process))
          (if-let* ((commits (funcall parse output)))
              (funcall sink (consult-jj-commit-candidates commits))
            (consult-jj-revset--diagnose "No matching commits."))
        (consult-jj-revset--diagnose (string-trim output) t))
    (error (consult-jj-revset--diagnose (error-message-string err) t)))
  (funcall sink 'refresh))

(defun consult-jj-revset--setup-completion ()
  "Use the whole input as a query only when completing commit rows.
Completion at point within an operand uses the ordinary completion styles."
  (let ((styles completion-styles)
        (defaults completion-category-defaults)
        (overrides completion-category-overrides))
    (consult--split-setup #'consult--split-none)
    (setq-local completion-styles styles
                completion-category-defaults defaults
                completion-category-overrides
                (cons '(consult-jj-commit (styles consult--split)) overrides))))

(defun consult-jj-revset--collection (sink)
  "Send commits from the current revset query to Consult's SINK."
  (let (minibuffer active)
    (cl-labels
        ((cancel ()
           (when active
             (let ((process active))
               (setq active nil)
               (delete-process process))))
         (finish (input process parse output)
           (when (eq process active)
             (setq active nil)
             (with-current-buffer minibuffer
               (when (equal input (minibuffer-contents-no-properties))
                 (consult-jj-revset--publish sink process parse output))))))
      (lambda (action)
        (pcase action
          ('setup
           (setq minibuffer (current-buffer))
           (consult-jj-revset--setup-completion)
           (consult-jj-revset-minibuffer-mode 1)
           (funcall sink action))
          ('cancel (cancel) (funcall sink action))
          ('destroy
           (cancel)
           (when minibuffer (with-current-buffer minibuffer (consult-jj-revset--diagnose)))
           (setq minibuffer nil)
           (funcall sink action))
          ((pred stringp)
           (when minibuffer
             (with-current-buffer minibuffer
               (consult-jj-revset--diagnose)
               (funcall sink 'flush)
               (funcall sink 'refresh)
               (unless (string-empty-p action)
                 (condition-case err
                     (setq active (consult-jj-query-commits-async
                                   action consult-jj-commit-two-line-mode
                                   (apply-partially #'finish action)))
                   (file-error (consult-jj-revset--diagnose (error-message-string err) t)))))))
          (_ (funcall sink action)))))))

(defvar consult-jj-revset--history nil
  "History of revset expressions entered in the revset picker.")

(defun consult-jj-read-revset-commit (&optional root)
  "Read a revset in ROOT and return the selected matching commit."
  (let ((default-directory
         (file-name-as-directory (expand-file-name (or root (consult-jj-project-root)))))
        (consult-narrow-key consult-jj-revset-narrow-key)
        (consult-widen-key (concat consult-jj-revset-narrow-key " SPC")))
    (consult--read
     (consult--async-pipeline (consult--async-throttle) #'consult-jj-revset--collection)
     :async-wrap #'consult-jj-session-async-wrap
     :prompt "Revset: " :category 'consult-jj-commit
     :annotate (consult-jj-annotator 'consult-jj-commit
                                     consult-jj-commit-annotations)
     :sort nil :require-match t :lookup #'consult-jj-lookup-commit
     :keymap (consult-jj-revset--keymap)
     :state (consult-jj-log-preview-state)
     :narrow consult-jj-commit-narrow
     :history '(:input consult-jj-revset--history))))

;;;###autoload
(defun consult-jj-revset ()
  "Type a Jujutsu revset and select a matching commit to visit.
The candidates update as you type.  Preview and visit behavior follow
`consult-jj-log-preview-style' and `consult-jj-log-visit-function'."
  (interactive)
  (let ((default-directory (consult-jj-project-root)))
    (when-let* ((commit (consult-jj-read-revset-commit default-directory)))
      (funcall consult-jj-log-visit-function (consult-jj-commit-id commit)))))

;;; Shared selection commands

(defvar-local consult-jj--revset-selection-tag nil
  "Catch tag of the commit or revision reader owning this minibuffer.")

(defun consult-jj-choose-by-revset ()
  "Type a revset and choose a commit to finish the original prompt.
In a commit or revision minibuffer, use
\\<consult-jj-commit-or-revision-minibuffer-mode-map>\\[consult-jj-choose-by-revset]."
  (interactive)
  (unless (and (minibufferp) consult-jj--revset-selection-tag)
    (user-error "Choose by revset from a commit or revision minibuffer"))
  (let ((enable-recursive-minibuffers t))
    (when-let* ((commit (condition-case nil
                            (consult-jj-read-revset-commit default-directory)
                          (quit nil))))
      (throw consult-jj--revset-selection-tag commit))))

(defvar consult-jj-commit-or-revision-minibuffer-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-r") #'consult-jj-choose-by-revset)
    map)
  "Keymap shared by commit and revision minibuffers.")

(define-minor-mode consult-jj-commit-or-revision-minibuffer-mode
  "Enable shared selection commands in the current commit or revision minibuffer."
  :lighter nil)

(defun consult-jj-read-with-revset (reader &rest args)
  "Call READER with ARGS or return a commit selected by revset."
  (let ((tag (make-symbol "consult-jj-revset-selection")))
    (catch tag
      (minibuffer-with-setup-hook
          (lambda ()
            (setq consult-jj--revset-selection-tag tag)
            (consult-jj-commit-or-revision-minibuffer-mode 1))
        (apply reader args)))))

;;; Log tiers and commit selection

(defun consult-jj-log-collect (root revset)
  "Collect commits in ROOT for REVSET using the current graph layout."
  (consult-jj-collect-commits root revset consult-jj-commit-two-line-mode))

(defcustom consult-jj-log-function #'consult-jj-log-collect
  "Function used to collect structured Commit candidates.
The function receives the repository root and selected revset, then
returns a list of `consult-jj-commit' objects."
  :type 'function
  :group 'consult-jj)

(defcustom consult-jj-log-revsets
  '("present(@) | latest(ancestors(immutable_heads().., 2), 50) | trunk()"
    "present(@) | latest(ancestors(immutable_heads().., 10), 100) | trunk()"
    "present(@) | latest(ancestors(immutable_heads().., 50), 200) | trunk()"
    "present(@) | latest(ancestors(immutable_heads().., 100), 500) | trunk()"
    "all()")
  "Ordered revset tiers used when selecting commits.
Expand to the next tier in a `consult-jj-log' minibuffer using M-+,
retract using M--.
The `default' entry uses Jujutsu's configured `revsets.log'.
String entries are passed as explicit revsets.  Entries
should be ordered from narrowest to broadest."
  :type '(repeat
          (choice (const :tag "Configured default" default)
                  (string :tag "Explicit revset")))
  :group 'consult-jj)

(defvar consult-jj--last-log-tier nil
  "Most recent revset tier used by a commit-log session.")

(defvar consult-jj-log-minibuffer-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "M-+") #'consult-jj-log-expand)
    (define-key map (kbd "M--") #'consult-jj-log-shrink)
    map)
  "Keymap active when selecting commits.")

(define-minor-mode consult-jj-log-minibuffer-mode
  "Enable commit-log tier commands in the current minibuffer."
  :init-value nil
  :lighter nil
  :keymap consult-jj-log-minibuffer-mode-map)

;;;###autoload
(defun consult-jj-log (&optional prefix)
  "Select and visit a Jujutsu commit from the current project's log.
Type b SPC for bookmarked commits or m SPC for commits you authored.
With a universal PREFIX, start at the broadest configured revset tier.
Numeric prefixes have no meaning and signal a `user-error'."
  (interactive "P")
  (when (integerp prefix)
    (user-error "consult-jj: Numeric prefixes are not valid log tiers"))
  (let* ((root (consult-jj-project-root))
         (default-directory root)
         (revset
          (cond
           ((or (eq prefix 'default) (stringp prefix)) prefix)
           ((consp prefix) (car (last consult-jj-log-revsets)))
           (t (car consult-jj-log-revsets))))
         (commits
          (funcall consult-jj-log-function root revset)))
    (setq consult-jj--last-log-tier revset)
    (when-let* ((selected (consult-jj-read-commit commits nil nil revset)))
      (funcall consult-jj-log-visit-function (consult-jj-commit-id selected))))
  nil)

;;;###autoload
(defun consult-jj-log-expand ()
  "Show the next broader revset in `consult-jj-log-revsets'.
Outside the log picker, reopen it one tier above the last used tier."
  (interactive)
  (consult-jj-log--move-tier 1))

;;;###autoload
(defun consult-jj-log-shrink ()
  "Show the next narrower revset in `consult-jj-log-revsets'.
Outside the log picker, reopen it one tier below the last used tier."
  (interactive)
  (consult-jj-log--move-tier -1))

(defun consult-jj-log--move-tier (step)
  "Move the current commit-log tier by STEP, which must be 1 or -1."
  (let* ((session (consult-jj-session-current 'log))
         (current
          (if session
              (consult-jj-session-tier session)
            consult-jj--last-log-tier))
         (tiers (if (= step 1)
                    consult-jj-log-revsets
                  (reverse consult-jj-log-revsets)))
         (remaining (and current (member current tiers)))
         (next (cadr remaining)))
    (unless current
      (user-error "consult-jj: No commit-log tier to %s"
                  (if (= step 1) "expand" "shrink")))
    (if (null next)
        (message "consult-jj: Commit log is already at the %s tier"
                 (if (= step 1) "broadest" "narrowest"))
      (setq consult-jj--last-log-tier next)
      (if session
          (consult-jj-session-set-tier session next)
        (consult-jj-log next))))
  nil)

(defun consult-jj-read-commit (commits &optional prompt default revset)
  "Read a structured commit using COMMITS as the initial candidates.
A fresh revset can select any matching commit in the repository, even
when COMMITS is empty.  Invoke `consult-jj-choose-by-revset' to switch.
PROMPT defaults to `Jujutsu commits: '.  DEFAULT is the commit offered
as the default candidate.  REVSET is the initial tier represented by
COMMITS and defaults to `default'.  Tier changes read from the Jujutsu
repository in `default-directory'."
  (let* ((tier (or revset 'default))
         (consult-jj-log-revsets
          (if (member tier consult-jj-log-revsets) consult-jj-log-revsets
            (cons tier consult-jj-log-revsets)))
         (candidates (consult-jj-commit-candidates commits))
         (default-candidate
          (and
           default
           (cl-find-if
            (lambda (candidate)
              (equal
               (consult-jj-commit-commit-id
                (get-text-property 0 'consult-jj-commit candidate))
               (consult-jj-commit-commit-id default)))
            candidates))))
    (consult-jj-read-with-revset
     #'consult--read
     (consult-jj-session-collection
      candidates default-directory 'log tier)
     :prompt (or prompt "Jujutsu commits: ")
     :async-wrap #'consult-jj-session-async-wrap
     :category 'consult-jj-commit
     :annotate (consult-jj-annotator 'consult-jj-commit
                                     consult-jj-commit-annotations)
     :require-match t
     :sort nil
     :narrow consult-jj-commit-narrow
     :lookup #'consult-jj-lookup-commit
     :default default-candidate
     :history '(:input consult--line-history)
     :state (consult-jj-log-preview-state))))

(defun consult-jj-log--collect-session-commits (root revset _source-rev)
  "Collect commit objects under ROOT for REVSET."
  (funcall consult-jj-log-function root (or revset 'default)))

(defun consult-jj-log--present-session-commits (commits _root)
  "Present COMMITS as completion candidates."
  (consult-jj-commit-candidates commits))

(consult-jj-session-register-adapter
 'log
 #'consult-jj-log--collect-session-commits
 #'consult-jj-log--present-session-commits
 #'consult-jj-log-minibuffer-mode)

(provide 'consult-jj-log)
;;; consult-jj-log.el ends here
