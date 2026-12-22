;;; consult-jj-ui.el --- Shared Consult interface -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Manage live sessions, previews, annotation fields and placement menus.

;;; Code:

(require 'cl-lib)
(require 'consult)
(require 'eieio)
(require 'subr-x)
(require 'transient)
(require 'consult-jj-core)

;;; Live candidate sessions

(defcustom consult-jj-candidate-session-refreshed-hook nil
  "Hook run after a live consult-jj session replaces its candidates.
The hook runs with no arguments in the session's minibuffer buffer.  Optional
integration extensions can use it to clear package-specific selection state."
  :type 'hook
  :group 'consult-jj)

(cl-defstruct (consult-jj--candidate-session
               (:constructor consult-jj--candidate-session-create)
               (:copier nil))
  "One active consult-jj candidate session."
  root view tier source-rev resolve-source buffer replace collect present)

(defvar consult-jj--candidate-sessions nil
  "Currently active consult-jj candidate sessions.")

(defvar consult-jj--candidate-session-adapters nil
  "Refresh adapters keyed by candidate-session view.")

(defvar consult-jj--candidate-refresh-context nil
  "Shared mutable state for coalescing one semantic mutation's refresh.")

(defvar-local consult-jj--pending-display-refresh nil
  "Consult sink to refresh when this minibuffer resumes.")

(defun consult-jj-session-register-adapter
    (view collect present &optional minibuffer-mode)
  "Register COLLECT, PRESENT and optional MINIBUFFER-MODE for VIEW."
  (setf (alist-get view consult-jj--candidate-session-adapters)
        (list collect present minibuffer-mode)))

(defun consult-jj--prune-candidate-sessions (&optional closed)
  "Drop CLOSED and sessions with dead buffers, stopping refresh when idle."
  (setq consult-jj--candidate-sessions
        (cl-delete-if
         (lambda (session)
           (or (eq session closed)
               (not (buffer-live-p (consult-jj--candidate-session-buffer session)))))
         consult-jj--candidate-sessions))
  (unless consult-jj--candidate-sessions
    (remove-hook 'consult-jj-commit-modified-hook
                 #'consult-jj--refresh-live-candidate-sessions)))

(defun consult-jj-session-collection
    (initial root view &optional tier collect present source-rev resolve-source)
  "Return a live Consult collection for INITIAL candidates under ROOT.
VIEW identifies the candidate presentation to refresh.  TIER, when
non-nil, identifies the retained discovery tier.  SOURCE-REV retains modified
target provenance and is nil for unrelated views.  COLLECT receives ROOT,
TIER, and SOURCE-REV to refresh source objects.  PRESENT receives those
objects and ROOT and returns completion candidates.  When RESOLVE-SOURCE is
set, it takes SOURCE-REV and ROOT and returns the revision to retain for the
next refresh.  A nil result clears the rows until the source can be resolved."
  (lambda (sink)
    (let ((candidates initial)
          (input "")
          session)
      (lambda (action)
        (pcase action
          ('setup
           (funcall sink action)
           (setq session
                 (consult-jj--candidate-session-create
                  :root (file-name-as-directory (expand-file-name root))
                  :view view
                  :tier tier
                  :source-rev source-rev
                  :resolve-source resolve-source
                  :buffer (current-buffer)
                  :collect collect
                  :present present
                  :replace
                  (lambda (replacement)
                    (setq candidates replacement)
                    (consult-jj--replace-live-candidates
                     sink candidates input))))
           (when-let* ((adapter (alist-get view consult-jj--candidate-session-adapters))
                       (mode (nth 2 adapter)))
             (funcall mode 1))
           (unless consult-jj--candidate-sessions
             (add-hook 'consult-jj-commit-modified-hook
                       #'consult-jj--refresh-live-candidate-sessions))
           (push session consult-jj--candidate-sessions)
           nil)
          ('destroy
           (consult-jj--prune-candidate-sessions session)
           (funcall sink action))
          ((pred stringp)
           (setq input action)
           (consult-jj--replace-live-candidates sink candidates input))
          (_ (funcall sink action)))))))

(defun consult-jj--session-adapter (session)
  "Return the (COLLECT PRESENT) functions for SESSION."
  (let ((defaults (alist-get (consult-jj--candidate-session-view session)
                             consult-jj--candidate-session-adapters)))
    (list (or (consult-jj--candidate-session-collect session) (car defaults))
          (or (consult-jj--candidate-session-present session) (cadr defaults)))))

(defun consult-jj--refresh-candidate-sessions (root)
  "Refresh every registered candidate session under ROOT.
Source collection is shared by sessions with equal collector, tier, and source
interfaces."
  (consult-jj--prune-candidate-sessions)
  (let ((sessions
         (cl-remove-if-not
          (lambda (session)
            (and (equal (consult-jj--candidate-session-root session) root)
                 (or
                  (consult-jj--candidate-session-collect session)
                  (assq
                   (consult-jj--candidate-session-view session)
                   consult-jj--candidate-session-adapters))))
          consult-jj--candidate-sessions))
        collected)
    (dolist (session sessions)
      (let* ((adapter (consult-jj--session-adapter session))
             (collect (car adapter))
             (present (cadr adapter))
             (resolve (consult-jj--candidate-session-resolve-source session))
             (source (consult-jj--candidate-session-source-rev session))
             (tier (consult-jj--candidate-session-tier session))
             (key (list collect resolve tier source))
             (batch
              (or (cdr (assoc key collected))
                  (let* ((revision (if resolve (funcall resolve source root) source))
                         (objects (when (or revision (null resolve))
                                    (funcall collect root tier revision)))
                         (result (cons revision objects)))
                    (push (cons key result) collected)
                    result)))
             (candidates (funcall present (cdr batch) root)))
        (when (and resolve (car batch))
          (setf (consult-jj--candidate-session-source-rev session) (car batch)))
        (with-current-buffer
            (consult-jj--candidate-session-buffer session)
          (funcall
           (consult-jj--candidate-session-replace session)
           candidates)
          (run-hooks 'consult-jj-candidate-session-refreshed-hook))))))

(defun consult-jj-session-refresh-once (root)
  "Refresh candidate sessions under ROOT once in the current context."
  (if consult-jj--candidate-refresh-context
      (unless (car consult-jj--candidate-refresh-context)
        (setcar consult-jj--candidate-refresh-context t)
        (consult-jj--refresh-candidate-sessions root))
    (consult-jj--refresh-candidate-sessions root)))

(defun consult-jj--replace-live-candidates (sink candidates input)
  "Replace SINK contents with CANDIDATES matching INPUT."
  (funcall sink 'flush)
  (when-let* ((matching
               (consult-jj--filter-live-candidates candidates input)))
    (funcall sink matching))
  (funcall sink 'refresh)
  ;; Consult only refreshes the active minibuffer's completion UI.  A nested
  ;; action may have replaced the parent's rows while its UI was suspended.
  (when-let* ((window (active-minibuffer-window))
              ((minibufferp))
              ((not (eq (current-buffer) (window-buffer window)))))
    (setq-local consult-jj--pending-display-refresh sink)
    (add-hook 'post-command-hook #'consult-jj--refresh-resumed-minibuffer nil t)))

(defun consult-jj--refresh-resumed-minibuffer ()
  "Display the latest candidates when this minibuffer resumes."
  (when-let* ((window (active-minibuffer-window))
              ((eq (current-buffer) (window-buffer window))))
    (remove-hook 'post-command-hook #'consult-jj--refresh-resumed-minibuffer t)
    (let ((sink consult-jj--pending-display-refresh))
      (setq consult-jj--pending-display-refresh nil)
      (funcall sink 'refresh))))

(defun consult-jj--filter-live-candidates (candidates input)
  "Return CANDIDATES matching Consult INPUT."
  (pcase-let ((`(,regexps . ,highlight)
               (consult--compile-regexp
                input 'emacs completion-ignore-case)))
    (if regexps
        (let* ((completion-regexp-list regexps)
               (matching (all-completions "" candidates)))
          (cl-loop for candidate in-ref matching
                   do (funcall highlight
                               (setf candidate (copy-sequence candidate))))
          matching)
      (copy-sequence candidates))))

(defun consult-jj-session-async-wrap (async)
  "Wrap ASYNC with Consult's dynamic completion and refresh stages."
  (consult--async-pipeline
   async
   (consult--async-indicator)
   (consult--async-refresh)))

(defun consult-jj--refresh-live-candidate-sessions ()
  "Refresh live sessions for `consult-jj-commit-modified-root'."
  (when consult-jj-commit-modified-root
    (consult-jj-session-refresh-once
     consult-jj-commit-modified-root)))

(defun consult-jj-session-current (view)
  "Return the active session for VIEW in this buffer, or nil."
  (cl-find-if (lambda (session)
                (and (eq (consult-jj--candidate-session-view session) view)
                     (eq (consult-jj--candidate-session-buffer session)
                         (current-buffer))))
              consult-jj--candidate-sessions))

(defun consult-jj-session-tier (session)
  "Return the current tier of SESSION."
  (consult-jj--candidate-session-tier session))

(defun consult-jj-session-set-tier (session tier)
  "Recollect and display SESSION at TIER using its registered adapter."
  (let* ((root (consult-jj--candidate-session-root session))
         (adapter (consult-jj--session-adapter session))
         (source (consult-jj--candidate-session-source-rev session))
         (objects (funcall (car adapter) root tier source))
         (candidates (funcall (cadr adapter) objects root)))
    (setf (consult-jj--candidate-session-tier session) tier)
    (funcall (consult-jj--candidate-session-replace session) candidates)))

(defun consult-jj-session-run-hooks (&rest hooks)
  "Run HOOKS, refreshing live sessions at most once for the same change."
  (let ((consult-jj--candidate-refresh-context (list nil)))
    (apply #'run-hooks hooks)))

;;; Remote change notifications

(defcustom consult-jj-git-remote-modified-hook nil
  "Hook run after Git remote state has been refreshed." :type 'hook :group 'consult-jj)

(defun consult-jj-git-remote-notify-change (root)
  "Refresh remote candidate sessions in ROOT and run the change hook."
  (let ((default-directory (file-name-as-directory (expand-file-name root))))
    (consult-jj-session-refresh-once default-directory)
    (run-hooks 'consult-jj-git-remote-modified-hook)))

;;; Buffer previews

(defun consult-jj-buffer-preview-state (render buffer-name mode)
  "Return a transient buffer preview state using RENDER and BUFFER-NAME.
RENDER receives the typed candidate and returns the preview text.
MODE sets up the preview buffer."
  (let ((preview (consult--buffer-preview))
        (root default-directory)
        buffer)
    (lambda (action candidate)
      (when (and (eq action 'preview) candidate)
        (unless (buffer-live-p buffer)
          (setq buffer (generate-new-buffer buffer-name)))
        (consult-jj-render-buffer (funcall render candidate) buffer root mode))
      (funcall preview action
               (and (eq action 'preview) candidate buffer))
      (when (and (memq action '(exit return)) (buffer-live-p buffer))
        (kill-buffer buffer)))))

(defun consult-jj-display-buffer (text buffer-name root mode)
  "Display TEXT persistently in BUFFER-NAME with directory ROOT in MODE."
  (let ((buffer (get-buffer-create buffer-name)))
    (consult-jj-render-buffer text buffer root mode)
    (display-buffer buffer)
    buffer))

(defun consult-jj-render-buffer (text buffer root mode)
  "Render TEXT in BUFFER under ROOT, using MODE."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert text))
    (setq default-directory root)
    (funcall mode)
    (goto-char (point-min)))
  buffer)

;;; Annotation fields

(defcustom consult-jj-annotations t
  "Whether to show annotations in consult-jj readers."
  :type 'boolean
  :group 'consult-jj)

(defcustom consult-jj-annotation-separator "  "
  "String between annotation fields."
  :type 'string
  :group 'consult-jj)

(defface consult-jj-annotation-file-name
  '((t :inherit font-lock-string-face))
  "Face for paths and URLs in annotations."
  :group 'consult-jj)

(defface consult-jj-annotation-type
  '((t :inherit font-lock-type-face))
  "Face for change types in annotations."
  :group 'consult-jj)

(defface consult-jj-annotation-number
  '((t :inherit font-lock-number-face))
  "Face for counts in annotations."
  :group 'consult-jj)

(defface consult-jj-annotation-modified
  '((t :inherit warning))
  "Face for exceptional states in annotations."
  :group 'consult-jj)

(defface consult-jj-annotation-value
  '((t :inherit font-lock-constant-face))
  "Face for references and identifiers in annotations."
  :group 'consult-jj)

(defface consult-jj-annotation-documentation
  '((t :inherit shadow))
  "Face for descriptions and authors in annotations."
  :group 'consult-jj)

(defface consult-jj-annotation-time
  '((t :inherit shadow))
  "Face for relative timestamps in annotations."
  :group 'consult-jj)

(defcustom consult-jj-change-id-style 'unique
  "Change ID style used only in commit candidate presentation.
The `unique' style shows Jujutsu's unique change ID prefix.  The `full' style
also shows the remainder of Jujutsu's normal abbreviated display."
  :type '(choice (const :tag "Unique prefix" unique)
                 (const :tag "Full abbreviated display" full))
  :group 'consult-jj)

(defface consult-jj-change-id-unique
  '((t :inherit font-lock-keyword-face))
  "Face for Jujutsu's unique change ID prefix."
  :group 'consult-jj)

(defface consult-jj-change-id-remainder
  '((t :inherit shadow))
  "Face for the remainder of Jujutsu's abbreviated change ID."
  :group 'consult-jj)

(defcustom consult-jj-file-annotations
  '(consult-jj-annotate-file-conflict
    consult-jj-annotate-file-addition-or-removal
    consult-jj-annotate-file-line-counts
    consult-jj-annotate-file-rename-source)
  "Ordered field functions used to annotate modified-file candidates.
Each function receives a `consult-jj-modified-file' object and the original
completion candidate.  It returns one styled string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-hunk-annotations
  '(consult-jj-annotate-hunk-conflict
    consult-jj-annotate-hunk-line-counts)
  "Ordered field functions used to annotate modified-hunk candidates.
Each function receives a `consult-jj-hunk' object and the original completion
candidate.  It returns one styled string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-commit-annotations
  '(consult-jj-annotate-commit-change-identity
    consult-jj-annotate-commit-bookmarks
    consult-jj-annotate-commit-tags
    consult-jj-annotate-commit-workspaces
    consult-jj-annotate-commit-state
    consult-jj-annotate-commit-author
    consult-jj-annotate-commit-timestamp)
  "Ordered field functions used to annotate commit candidates.
Each function receives a `consult-jj-commit' object and the original
completion candidate.  It returns one styled string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defun consult-jj-annotation-fields (object candidate fields)
  "Join non-nil FIELDS for OBJECT and its original CANDIDATE."
  (when (and consult-jj-annotations object fields)
    (let ((parts (delq nil (mapcar (lambda (field)
                                     (funcall field object candidate))
                                   fields))))
      (when parts (string-join parts consult-jj-annotation-separator)))))

(defun consult-jj-annotation (candidate property fields)
  "Render FIELDS for CANDIDATE's PROPERTY, skipping two-line displays."
  (unless (or (string-empty-p candidate)
              (get-text-property 0 'consult-jj-two-line-display candidate))
    (consult-jj-annotation-fields
     (get-text-property 0 property candidate) candidate fields)))

(defun consult-jj-annotator (property fields)
  "Return an aligned Consult annotator for PROPERTY and FIELDS."
  (when (and consult-jj-annotations fields)
    (lambda (candidate)
      (consult--annotate-align
       candidate (consult-jj-annotation candidate property fields)))))

(defun consult-jj-commit-subject (commit)
  "Return COMMIT's first description line for a completion candidate."
  (let ((first-line
         (car (split-string (consult-jj-commit-description commit) "\n"))))
    (if (string-empty-p (or first-line ""))
        "(no description set)"
      first-line)))

(defun consult-jj-format-revision-identity (commit)
  "Return COMMIT's styled contextual identity for candidate presentation."
  (cond
   ((consult-jj-commit-current-p commit) "@")
   ((consult-jj-commit-parent-p commit) "@-")
   (t (consult-jj-format-change-id commit))))

(defun consult-jj-format-change-id (commit)
  "Return COMMIT's styled candidate-only change ID."
  (let* ((unique
          (or (consult-jj-commit-change-id-unique commit)
              (consult-jj-commit-short-change-id commit)
              ""))
         (remainder
          (or (consult-jj-commit-change-id-remainder commit) ""))
         (offset
          (if (and (consult-jj-commit-divergent-p commit)
                   (numberp (consult-jj-commit-change-offset commit)))
              (format "/%d" (consult-jj-commit-change-offset commit))
            "")))
    (concat
     (propertize unique 'face 'consult-jj-change-id-unique)
     (if (eq consult-jj-change-id-style 'full)
         (propertize remainder 'face 'consult-jj-change-id-remainder)
       "")
     (propertize offset 'face 'consult-jj-change-id-unique))))

(defun consult-jj-annotate-file-conflict (file _candidate)
  "Return FILE's conflict field, or nil."
  (consult-jj-annotations--conflict
   (consult-jj-modified-file-conflicted-p file)))

(defun consult-jj-annotate-file-addition-or-removal (file _candidate)
  "Return a label when FILE was added or removed."
  (pcase (consult-jj-modified-file-status file)
    ('added (consult-jj-annotations--foreground "New File" 'success))
    ((or 'removed 'deleted)
     (consult-jj-annotations--foreground "Removed File" 'error))))

(defun consult-jj-annotations--foreground (label face)
  "Color LABEL with the foreground of FACE."
  (if-let* ((color (face-foreground face nil t)))
      (propertize label 'face (list :foreground color))
    label))

(defun consult-jj-annotate-file-line-counts (file _candidate)
  "Return FILE's added and removed line-count field, or nil."
  (consult-jj-annotations--line-counts
   (consult-jj-modified-file-added file)
   (consult-jj-modified-file-removed file)))

(defun consult-jj-annotate-file-rename-source (file _candidate)
  "Return FILE's source-path field when it is a rename, or nil."
  (let ((before (consult-jj-modified-file-before-path file))
        (after (consult-jj-modified-file-after-path file)))
    (when (and (eq (consult-jj-modified-file-status file) 'renamed)
               before
               (not (equal before after)))
      (propertize
       (format "from %s" before)
       'face 'consult-jj-annotation-file-name))))

(defun consult-jj-annotate-file-status (file _candidate)
  "Return FILE's Jujutsu status field, or nil."
  (when-let* ((status (consult-jj-modified-file-status file)))
    (propertize (symbol-name status) 'face 'consult-jj-annotation-type)))

(defun consult-jj-annotate-file-hunk-count (file _candidate)
  "Return FILE's modified-hunk count field, or nil."
  (when-let* ((hunks (consult-jj-modified-file-hunks file)))
    (let ((count (length hunks)))
      (propertize
       (format "%d %s" count (if (= count 1) "hunk" "hunks"))
       'face 'consult-jj-annotation-number))))

(defun consult-jj-annotate-hunk-conflict (hunk _candidate)
  "Return HUNK's containing-file conflict field, or nil."
  (consult-jj-annotations--conflict
   (consult-jj-hunk-conflicted-p hunk)))

(defun consult-jj-annotate-hunk-line-counts (hunk _candidate)
  "Return HUNK's added and removed line-count field, or nil."
  (consult-jj-annotations--line-counts
   (consult-jj-hunk-added hunk)
   (consult-jj-hunk-removed hunk)))

(defun consult-jj-annotate-hunk-status (hunk _candidate)
  "Return HUNK's Jujutsu status field, or nil."
  (when-let* ((status (consult-jj-hunk-status hunk)))
    (propertize (symbol-name status) 'face 'consult-jj-annotation-type)))

(defun consult-jj-annotate-hunk-unsupported-shape (hunk _candidate)
  "Return an unsupported-shape field for HUNK, or nil."
  (when (and (consult-jj-hunk-status hunk)
             (not (consult-jj-hunk-supported hunk)))
    (propertize "unsupported" 'face 'consult-jj-annotation-modified)))

(defun consult-jj-annotate-commit-change-identity (commit _candidate)
  "Return COMMIT's shortest change identity and working-copy context."
  (when (or (consult-jj-commit-change-id-unique commit)
            (consult-jj-commit-short-change-id commit))
    (concat
     (cond
      ((consult-jj-commit-current-p commit) "@ ")
      ((consult-jj-commit-parent-p commit) "@- ")
      (t ""))
     (consult-jj-format-change-id commit))))

(defun consult-jj-annotate-commit-bookmarks (commit _candidate)
  "Return COMMIT's captured local and non-redundant remote bookmarks."
  (when-let* ((bookmarks
               (append
                (consult-jj-commit-bookmarks commit)
                (consult-jj-commit-remote-bookmarks commit))))
    (propertize
     (string-join bookmarks " ")
     'face 'consult-jj-annotation-value)))

(defun consult-jj-annotate-commit-tags (commit _candidate)
  "Return COMMIT's captured non-redundant tag names, or nil."
  (when-let* ((tags (consult-jj-commit-tags commit)))
    (propertize
     (string-join tags " ")
     'face 'consult-jj-annotation-value)))

(defun consult-jj-annotate-commit-workspaces (commit _candidate)
  "Return every workspace whose working-copy commit is COMMIT."
  (when-let* ((workspaces
               (consult-jj-commit-working-copy-workspaces commit)))
    (propertize
     (string-join
      (mapcar (lambda (workspace) (concat workspace "@")) workspaces)
      " ")
     'face 'consult-jj-annotation-value)))

(defun consult-jj-annotate-commit-state (commit _candidate)
  "Return COMMIT's captured divergent, empty, and conflicted state."
  (when-let* ((states
               (delq
                nil
                (list
                 (and (consult-jj-commit-divergent-p commit) "divergent")
                 (and (consult-jj-commit-empty-p commit) "empty")
                 (and (consult-jj-commit-conflicted-p commit) "conflicted")))))
    (propertize
     (string-join states " ")
     'face 'consult-jj-annotation-modified)))

(defun consult-jj-annotate-commit-author (commit _candidate)
  "Return COMMIT's captured author with full identity in help text."
  (let ((name (consult-jj-commit-author-name commit))
        (email (consult-jj-commit-author-email commit)))
    (when-let* ((display
                 (cond
                  ((and name (not (string-empty-p name))) name)
                  ((and email (not (string-empty-p email))) email))))
      (propertize
       display
       'face 'consult-jj-annotation-documentation
       'help-echo
       (if (and name (not (string-empty-p name))
                email (not (string-empty-p email)))
           (format "%s <%s>" name email)
         display)))))

(defun consult-jj-annotate-commit-timestamp (commit _candidate)
  "Return COMMIT's timestamp as a relative age."
  (when-let* ((timestamp (consult-jj-commit-timestamp commit)))
    (let* ((seconds (float-time (time-since (date-to-time timestamp))))
           (age (abs seconds))
           (unit (cond ((>= age 31536000) '(31536000 . "y"))
                       ((>= age 86400) '(86400 . "d"))
                       ((>= age 3600) '(3600 . "h"))
                       ((>= age 60) '(60 . "m"))
                       (t '(1 . "s")))))
      (propertize (format (if (< seconds 0) "in %d%s" "%d%s ago")
                          (floor age (car unit)) (cdr unit))
                  'face 'consult-jj-annotation-time 'help-echo timestamp))))

(defun consult-jj-annotate-commit-id (commit _candidate)
  "Return COMMIT's shortest captured commit ID, or nil."
  (when-let* ((commit-id (consult-jj-commit-short-commit-id commit)))
    (propertize commit-id 'face 'consult-jj-annotation-value)))

(defun consult-jj-annotations-target-description (commit)
  "Return the styled subject of target COMMIT, if available."
  (when (and commit (consult-jj-commit-description commit))
    (propertize (consult-jj-commit-subject commit) 'face 'consult-jj-annotation-documentation)))

(defun consult-jj-annotations--conflict (conflicted-p)
  "Return a conflict field when CONFLICTED-P is non-nil."
  (when conflicted-p
    (propertize "conflicted" 'face 'consult-jj-annotation-modified)))

(defun consult-jj-annotations--line-counts (added removed)
  "Return a styled line-count field for ADDED and REMOVED, or nil."
  (when (and (numberp added) (numberp removed))
    (propertize
     (format "+%d -%d" added removed)
     'face 'consult-jj-annotation-number)))

;;; Placement menu

(transient-define-prefix consult-jj--placement-menu ()
  "Choose where to place commits relative to the selected revisions."
  ["Placement"
   ("a" "After" consult-jj--place-after)
   ("b" "Before" consult-jj--place-before)
   ("o" "Onto" consult-jj--place-onto)])

(defun consult-jj-choose-placement (operation arguments)
  "Choose a placement and invoke OPERATION with ARGUMENTS."
  (transient-setup 'consult-jj--placement-menu nil nil
                   :scope (list operation arguments)))

(defun consult-jj--place-after (operation arguments)
  "Invoke OPERATION with `after' placement and ARGUMENTS."
  (interactive (consult-jj-transient-scope))
  (apply operation 'after arguments))

(defun consult-jj--place-before (operation arguments)
  "Invoke OPERATION with `before' placement and ARGUMENTS."
  (interactive (consult-jj-transient-scope))
  (apply operation 'before arguments))

(defun consult-jj--place-onto (operation arguments)
  "Invoke OPERATION with `onto' placement and ARGUMENTS."
  (interactive (consult-jj-transient-scope))
  (apply operation 'onto arguments))

(defun consult-jj-transient-scope ()
  "Return the active Transient scope, or nil outside a transient."
  (when transient-current-prefix
    (oref transient-current-prefix scope)))

(provide 'consult-jj-ui)
;;; consult-jj-ui.el ends here
