;;; consult-jj-revision.el --- Multi-source revision selection -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Compose bookmark, tag, and commit candidates as Jujutsu revisions.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'consult)
(require 'consult-jj-annotations)
(require 'consult-jj-bookmark)
(require 'consult-jj-log)
(require 'consult-jj-session)
(require 'consult-jj-tag)

(declare-function consult-jj-new-onto "consult-jj")

(defvar consult-jj-revision-source-bookmark
  '(:name "Bookmark"
          :narrow ?b
          :category consult-jj-bookmark
          :annotate (lambda (candidate)
                      (consult-jj--annotation candidate 'consult-jj-bookmark
                                              consult-jj-bookmark-annotations))
          :items consult-jj-revision--bookmark-items
          :action consult-jj-revision--new-child)
  "Bookmark source used for revision selection.")

(defvar consult-jj-revision-source-tag
  '(:name "Tag"
          :narrow ?t
          :category consult-jj-tag
          :annotate (lambda (candidate)
                      (consult-jj--annotation candidate 'consult-jj-tag
                                              consult-jj-tag-annotations))
          :items consult-jj-revision--tag-items
          :state consult-jj-revision--tag-preview-state
          :action consult-jj-revision--new-child)
  "Tag source used for revision selection.")

(defvar consult-jj-revision-source-commit
  '(:name "Commit"
          :narrow ?c
          :category consult-jj-commit
          :annotate (lambda (candidate)
                      (consult-jj--annotation candidate 'consult-jj-commit
                                              consult-jj-commit-annotations))
          :async consult-jj-revision--commit-collection
          :state consult-jj-revision--commit-preview-state
          :action consult-jj-revision--new-child)
  "Commit source used for revision selection.")

(defcustom consult-jj-revision-sources
  '(consult-jj-revision-source-bookmark
    consult-jj-revision-source-tag
    consult-jj-revision-source-commit)
  "Ordered Consult sources used for revision selection.
Each symbol names a Consult source plist.  Sources run with
`default-directory' bound to the selected repository root.
Sources may be omitted, reordered, or extended without advice."
  :type '(repeat symbol)
  :group 'consult-jj)

;;;###autoload
(defun consult-jj-revision ()
  "Choose a Jujutsu revision and run its source's action.
With the default commit, bookmark, and tag sources, create a child
of the selected revision.  See `consult-jj-revision-sources'."
  (interactive)
  (let ((root (file-name-as-directory (expand-file-name (consult-jj--root)))))
    (consult-jj-revision--select
     consult-jj-revision-sources "Jujutsu revisions: " root t))
  nil)

(defun consult-jj-read-revision (&optional prompt root)
  "Read and return one structured Jujutsu revision, or nil.
PROMPT defaults to `Jujutsu revisions: '.  ROOT defaults to the current
project root."
  (setq root
        (file-name-as-directory
         (expand-file-name (or root (consult-jj--root)))))
  (consult-jj-revision--select
   (consult-jj-revision--sources-without-actions)
   (or prompt "Jujutsu revisions: ") root nil))

(defun consult-jj-revision--select (configured-sources prompt root live-p)
  "Read a revision from CONFIGURED-SOURCES under ROOT using PROMPT.
When LIVE-P is non-nil, register refreshable sessions for the sources."
  (let* ((default-directory root)
         (consult-async-split-style nil)
         (sources (if live-p
                      (mapcar (lambda (source)
                                (consult-jj-revision--live-source source root))
                              (consult--multi-enabled-sources configured-sources))
                    configured-sources))
         (selected
          (consult-jj--read-with-revset
           #'consult--multi sources
           :prompt prompt
           :require-match t
           :sort nil
           :history '(:input consult--line-history))))
    (if (consult-jj-commit-p selected)
        (progn
          (when live-p (consult-jj-revision--act-on-revset-commit sources selected))
          selected)
      (consult-jj-revision--candidate-value (car selected)))))

(defun consult-jj-revision--act-on-revset-commit (sources commit)
  "Apply the enabled commit source's action to COMMIT after leaving the picker.
Use the standard commit source when SOURCES contains only other categories."
  (let ((source (cl-find 'consult-jj-commit sources
                         :key (lambda (src) (plist-get src :category)))))
    (when-let* ((action (plist-get (or source consult-jj-revision-source-commit) :action)))
      (funcall action commit))))

(defun consult-jj-revision--live-source (source root)
  "Return a refreshable copy of SOURCE for revisions under ROOT."
  (let* ((source (copy-sequence source))
         (items (plist-get source :items))
         (action (plist-get source :action))
         (collect (lambda (refresh-root _tier _source-rev)
                    (let ((default-directory refresh-root))
                      (consult-jj-revision--live-items
                       (if (functionp items) (funcall items) items))))))
    (when (plist-member source :items)
      (cl-remf source :items)
      (setq source
            (plist-put source :async
                       (consult-jj--live-candidate-collection
                        (funcall collect root nil nil) root 'revision nil collect
                        (lambda (candidates _root) candidates)))))
    (when action
      (setq source
            (plist-put source :action
                       (lambda (candidate)
                         (funcall action
                                  (consult-jj-revision--candidate-value
                                   candidate))))))
    source))

(defun consult-jj-revision--live-items (items)
  "Turn ITEMS into strings while retaining paired candidate values."
  (mapcar (lambda (item)
            (if (consp item)
                (let ((candidate (copy-sequence (car item))))
                  (put-text-property 0 (length candidate)
                                     'consult-jj-revision-value (cdr item)
                                     candidate)
                  candidate)
              item))
          items))

(defun consult-jj-revision--new-child (revision)
  "Create one new child commit at structured REVISION."
  (consult-jj-new-onto (list revision) nil nil default-directory))

(defun consult-jj-revision--tag-preview-state ()
  "Return a revision-source adapter for the configured tag preview state."
  (consult-jj-revision--preview-state #'consult-jj-tag--preview-state))

(defun consult-jj-revision--commit-preview-state ()
  "Return a revision-source adapter for the configured commit preview state."
  (consult-jj-revision--preview-state #'consult-jj--log-preview-state))

(defun consult-jj-revision--preview-state (constructor)
  "Adapt the preview state from CONSTRUCTOR to revision display candidates."
  (when-let* ((state (funcall constructor)))
    (lambda (action candidate)
      (funcall state action
               (consult-jj-revision--candidate-value candidate)))))

(defun consult-jj-revision--candidate-value (candidate)
  "Return the structured revision represented by CANDIDATE."
  (if (stringp candidate)
      (or (get-text-property 0 'consult-jj-revision-value candidate)
          (get-text-property 0 'consult-jj-bookmark candidate)
          (get-text-property 0 'consult-jj-tag candidate)
          (get-text-property 0 'consult-jj-commit candidate)
          candidate)
    candidate))

(defun consult-jj-revision--sources-without-actions ()
  "Return configured revision sources with their default actions removed."
  (mapcar
   (lambda (source)
     (let ((copy
            (copy-sequence
             (if (symbolp source) (symbol-value source) source))))
       (plist-put copy :action nil)))
   consult-jj-revision-sources))

(defun consult-jj-revision--bookmark-items ()
  "Return structured bookmark revision items for `default-directory'."
  (consult-jj--bookmark-candidates
   (consult-jj-bookmark--collect default-directory)))

(defun consult-jj-revision--tag-items ()
  "Return tag revision candidates for `default-directory'."
  (let ((tags (funcall consult-jj-tag-function default-directory)))
    (consult-jj-tag--candidates tags)))

(defun consult-jj-revision--commit-collection (sink)
  "Send the expandable commit source for `default-directory' to SINK."
  (let* ((tier (car consult-jj-log-revsets))
         (commits (funcall consult-jj-log-function default-directory tier)))
    (funcall (consult-jj--live-candidate-collection
              (consult-jj--commit-candidates commits) default-directory 'log tier)
             sink)))

(defun consult-jj--revision-id (revision)
  "Return the Jujutsu argument for REVISION.
Commits use the selected version's full ID.  Bookmarks and tags keep
their symbolic names.  Revision strings pass through unchanged."
  (cond
   ((stringp revision) revision)
   ((consult-jj-bookmark-p revision)
    (let ((label (consult-jj-bookmark-revision revision))
          (name (consult-jj-bookmark-name revision))
          (remote (consult-jj-bookmark-remote revision)))
      (unless (stringp label)
        (user-error "Bookmark does not carry a revision: %S" revision))
      ;; A custom collector can supply its own revset instead of a display name.
      (if (equal label (if remote (concat name "@" remote) name))
          (concat (json-encode-string name) (and remote (concat "@" (json-encode-string remote))))
        label)))
   ((consult-jj-tag-p revision)
    (let ((name (consult-jj-tag-revision revision)))
      (if (stringp name)
          name
        (user-error "Tag does not carry a revision: %S" revision))))
   ((consult-jj-commit-p revision)
    (consult-jj--commit-id revision))
   (t (user-error "Unsupported revision: %S" revision))))

(provide 'consult-jj-revision)
;;; consult-jj-revision.el ends here
