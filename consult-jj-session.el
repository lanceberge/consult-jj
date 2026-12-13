;;; consult-jj-session.el --- Live candidate sessions for consult-jj -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Internal machinery for replacing candidates in active consult-jj sessions.

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'consult)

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

(defun consult-jj--register-candidate-session-adapter
    (view collect present &optional minibuffer-mode)
  "Register COLLECT, PRESENT and optional MINIBUFFER-MODE for VIEW."
  (setf (alist-get view consult-jj--candidate-session-adapters)
        (list collect present minibuffer-mode)))

(defun consult-jj--root ()
  "Return the current project root, or signal a `user-error'."
  (let ((project (project-current nil)))
    (unless project
      (user-error "consult-jj: No project found for %s" default-directory))
    (expand-file-name (project-root project))))

(defun consult-jj--live-candidate-collection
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
           (push session consult-jj--candidate-sessions)
           (when-let* ((adapter (alist-get view consult-jj--candidate-session-adapters))
                       (mode (nth 2 adapter)))
             (funcall mode 1))
           nil)
          ('destroy
           (setq consult-jj--candidate-sessions
                 (delq session consult-jj--candidate-sessions))
           (funcall sink action))
          ((pred stringp)
           (setq input action)
           (consult-jj--replace-live-candidates sink candidates input))
          (_ (funcall sink action)))))))

(defun consult-jj--refresh-candidate-sessions (root)
  "Refresh every registered candidate session under ROOT.
Source collection is shared by sessions with equal collector, tier, and source
interfaces."
  (setq consult-jj--candidate-sessions
        (cl-delete-if-not
         (lambda (session)
           (buffer-live-p
            (consult-jj--candidate-session-buffer session)))
         consult-jj--candidate-sessions))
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
      (let* ((adapter
              (alist-get
               (consult-jj--candidate-session-view session)
               consult-jj--candidate-session-adapters))
             (collect
              (or (consult-jj--candidate-session-collect session)
                  (car adapter)))
             (present
              (or (consult-jj--candidate-session-present session)
                  (cadr adapter)))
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

(defun consult-jj--refresh-candidate-sessions-once (root)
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

(defun consult-jj--async-wrap (async)
  "Wrap ASYNC with Consult's dynamic completion and refresh stages."
  (consult--async-pipeline
   async
   (consult--async-indicator)
   (consult--async-refresh)))

(provide 'consult-jj-session)
;;; consult-jj-session.el ends here
