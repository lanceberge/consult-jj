;;; consult-jj-embark.el --- Embark actions for consult-jj -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Assisted-By: Codex:GPT Sol
;; URL: https://github.com/lanceberge/consult-jj
;; Keywords: vc, tools, convenience
;; Package-Requires: ((emacs "29.1") (consult-jj "0.1.0") (embark "1.0"))
;; Version: 0.1.0

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Optional Embark action maps which are enabled by `consult-jj-embark-mode'.

;;; Code:

(require 'cl-lib)
(require 'ediff-util)
(require 'embark)
(require 'seq)
(require 'subr-x)
(require 'consult-jj)

(defun consult-jj-embark--timemachine (file)
  "Browse the history of the Embark file target FILE."
  (consult-jj-timemachine file))

(defvar consult-jj-embark-file-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "J d") #'consult-jj-diff-file)
    (define-key map (kbd "J =") #'consult-jj-ediff-file)
    (define-key map (kbd "J f") #'consult-jj-view-file-in-revision)
    (define-key map (kbd "J t") #'consult-jj-embark--timemachine)
    (define-key map (kbd "J u") #'consult-jj-file-untrack)
    map)
  "Embark actions added to ordinary file targets by consult-jj.")

(define-obsolete-variable-alias 'consult-jj-revision-file-map
  'consult-jj-embark-revision-file-map "2026-12-20")

(defvar consult-jj-embark-revision-file-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'consult-jj-view-file-in-revision)
    (define-key map (kbd "r") #'consult-jj-restore-file-from-revision)
    map)
  "Embark actions for files in a revision's tree.")

(define-obsolete-variable-alias 'consult-jj-modified-file-map
  'consult-jj-embark-modified-file-map "2026-12-20")

(defvar consult-jj-embark-modified-file-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "d") #'consult-jj-diff-file)
    (define-key map (kbd "=") #'consult-jj-ediff-file)
    (define-key map (kbd "h") #'consult-jj-modified-hunks)
    (define-key map (kbd "s") #'consult-jj-split)
    (define-key map (kbd "S") #'consult-jj-squash)
    (define-key map (kbd "r") #'consult-jj-restore)
    (define-key map (kbd "U") #'consult-jj-file-untrack)
    (define-key map (kbd "cf") #'consult-jj-conflicted-files)
    (define-key map (kbd "ch") #'consult-jj-conflicted-hunks)
    (define-key map (kbd "cu") #'consult-jj-conflict-accept-upper)
    (define-key map (kbd "cl") #'consult-jj-conflict-accept-lower)
    (define-key map (kbd "ca") #'consult-jj-conflict-accept-all)
    (define-key map (kbd "cr") #'consult-jj-conflict-restore)
    map)
  "Embark action map for consult-jj modified-file candidates.")

(define-obsolete-variable-alias 'consult-jj-modified-hunk-map
  'consult-jj-embark-modified-hunk-map "2026-12-20")

(defvar consult-jj-embark-modified-hunk-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "s") #'consult-jj-split)
    (define-key map (kbd "S") #'consult-jj-squash)
    (define-key map (kbd "r") #'consult-jj-restore)
    (define-key map (kbd "cu") #'consult-jj-conflict-accept-upper)
    (define-key map (kbd "cl") #'consult-jj-conflict-accept-lower)
    (define-key map (kbd "ca") #'consult-jj-conflict-accept-all)
    (define-key map (kbd "cr") #'consult-jj-conflict-restore)
    map)
  "Embark action map for consult-jj modified-hunk candidates.")

(define-obsolete-variable-alias 'consult-jj-commit-map
  'consult-jj-embark-commit-map "2026-12-20")

(defvar consult-jj-embark-commit-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "e") #'consult-jj-edit)
    (define-key map (kbd "f") #'consult-jj-modified-files-in-commit)
    (define-key map (kbd "E") #'consult-jj-evolog)
    (define-key map (kbd "F") #'consult-jj-view-file-in-revision)
    (define-key map (kbd "h") #'consult-jj-modified-hunks-in-commit)
    (define-key map (kbd "r") #'consult-jj-rebase)
    (define-key map (kbd "v") #'consult-jj-commit-revert)
    (define-key map (kbd "a") #'consult-jj-commit-abandon)
    (define-key map (kbd "D") #'consult-jj-commit-describe)
    (define-key map (kbd "u") #'consult-jj-commit-duplicate)
    (define-key map (kbd "ba") #'consult-jj-bookmark-advance)
    (define-key map (kbd "bb") #'consult-jj-bookmark-set)
    (define-key map (kbd "bf") #'consult-jj-bookmark-fetch)
    (define-key map (kbd "bk") #'consult-jj-bookmark-delete)
    (define-key map (kbd "bm") #'consult-jj-bookmark-move)
    (define-key map (kbd "bp") #'consult-jj-bookmark-push)
    (define-key map (kbd "p") #'consult-jj-git-push)
    (define-key map (kbd "N") #'consult-jj-new-dwim)
    (define-key map (kbd "n") #'consult-jj-new)
    (define-key map (kbd "M") #'consult-jj-merge)
    (define-key map (kbd "s") #'consult-jj-commit-squash)
    (define-key map (kbd "=") #'consult-jj-ediff)
    (define-key map (kbd "d") #'consult-jj-diff)
    (define-key map (kbd "cf") #'consult-jj-conflicted-files)
    (define-key map (kbd "ch") #'consult-jj-conflicted-hunks)
    (define-key map (kbd "cu") #'consult-jj-conflict-accept-upper)
    (define-key map (kbd "cl") #'consult-jj-conflict-accept-lower)
    (define-key map (kbd "ca") #'consult-jj-conflict-accept-all)
    (define-key map (kbd "cr") #'consult-jj-conflict-restore)
    map)
  "Embark action map for consult-jj commit candidates.")

(define-obsolete-variable-alias 'consult-jj-conflicted-file-map
  'consult-jj-embark-conflicted-file-map "2026-12-20")

(defvar consult-jj-embark-conflicted-file-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "d") #'consult-jj-diff-file)
    (define-key map (kbd "=") #'consult-jj-ediff-file)
    (define-key map "h" #'consult-jj-conflicted-hunks)
    (define-key map "U" #'consult-jj-file-untrack)
    (define-key map "u" #'consult-jj-conflict-accept-upper)
    (define-key map "l" #'consult-jj-conflict-accept-lower)
    (define-key map "a" #'consult-jj-conflict-accept-all)
    (define-key map "r" #'consult-jj-conflict-restore)
    map))

(define-obsolete-variable-alias 'consult-jj-conflicted-hunk-map
  'consult-jj-embark-conflicted-hunk-map "2026-12-20")

(defvar consult-jj-embark-conflicted-hunk-map
  (let ((map (make-sparse-keymap)))
    (define-key map "u" #'consult-jj-conflict-accept-upper)
    (define-key map "l" #'consult-jj-conflict-accept-lower)
    (define-key map "a" #'consult-jj-conflict-accept-all)
    (define-key map "r" #'consult-jj-conflict-restore)
    map))

(define-obsolete-variable-alias 'consult-jj-file-history-entry-map
  'consult-jj-embark-file-history-entry-map "2026-12-20")

(defvar consult-jj-embark-file-history-entry-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map consult-jj-embark-commit-map)
    map)
  "Embark Commit actions for file-history entries.")

(define-obsolete-variable-alias 'consult-jj-bookmark-map
  'consult-jj-embark-bookmark-map "2026-12-20")

(defvar consult-jj-embark-bookmark-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "e") #'consult-jj-edit)
    (define-key map (kbd "E") #'consult-jj-evolog)
    (define-key map (kbd "F") #'consult-jj-view-file-in-revision)
    (define-key map (kbd "a") #'consult-jj-bookmark-advance)
    (define-key map (kbd "b") #'consult-jj-bookmark-set)
    (define-key map (kbd "f") #'consult-jj-bookmark-fetch)
    (define-key map (kbd "k") #'consult-jj-bookmark-delete)
    (define-key map (kbd "m") #'consult-jj-bookmark-move)
    (define-key map (kbd "p") #'consult-jj-bookmark-push)
    (define-key map (kbd "r") #'consult-jj-rebase)
    (define-key map (kbd "n") #'consult-jj-new-onto)
    (define-key map (kbd "M") #'consult-jj-merge)
    (define-key map (kbd "=") #'consult-jj-ediff)
    (define-key map (kbd "d") #'consult-jj-diff)
    map)
  "Embark action map for consult-jj bookmark candidates.")

(define-obsolete-variable-alias 'consult-jj-tag-map
  'consult-jj-embark-tag-map "2026-12-20")

(defvar consult-jj-embark-tag-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "e") #'consult-jj-edit)
    (define-key map (kbd "E") #'consult-jj-evolog)
    (define-key map (kbd "F") #'consult-jj-view-file-in-revision)
    (define-key map (kbd "M") #'consult-jj-merge)
    (define-key map (kbd "=") #'consult-jj-ediff)
    (define-key map (kbd "d") #'consult-jj-diff)
    map)
  "Embark action map for consult-jj tag candidates.")

(define-obsolete-variable-alias 'consult-jj-git-remote-map
  'consult-jj-embark-git-remote-map "2026-12-20")

(defvar consult-jj-embark-git-remote-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'consult-jj-git-remote-select)
    (define-key map (kbd "f") #'consult-jj-git-fetch)
    (define-key map (kbd "p") #'consult-jj-git-push)
    (define-key map (kbd "o") #'consult-jj-git-remote-open)
    (define-key map (kbd "w") #'consult-jj-git-remote-copy-url)
    (define-key map (kbd "u") #'consult-jj-git-remote-set-url)
    (define-key map (kbd "r") #'consult-jj-git-remote-rename)
    (define-key map (kbd "D") #'consult-jj-git-remote-remove)
    map))

(define-obsolete-variable-alias 'consult-jj-diff-file-map
  'consult-jj-embark-diff-file-map "2026-12-20")

(defvar consult-jj-embark-diff-file-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "D") #'consult-jj-diff-file)
    (define-key map (kbd "=") #'consult-jj-ediff-file)
    (define-key map (kbd "RET") #'consult-jj-diff-show)
    (define-key map (kbd "d") #'consult-jj-diff-show)
    (define-key map (kbd "h") #'consult-jj-diff-hunks)
    (define-key map (kbd "r") #'consult-jj-diff-revert)
    map)
  "Embark action map for directional Diff file candidates.")

(define-obsolete-variable-alias 'consult-jj-diff-hunk-map
  'consult-jj-embark-diff-hunk-map "2026-12-20")

(defvar consult-jj-embark-diff-hunk-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'consult-jj-diff-show)
    (define-key map (kbd "d") #'consult-jj-diff-show)
    (define-key map (kbd "r") #'consult-jj-diff-revert)
    map)
  "Embark action map for directional Diff hunk candidates.")

(define-obsolete-variable-alias 'consult-jj-evolution-entry-map
  'consult-jj-embark-evolution-entry-map "2026-12-20")

(defvar consult-jj-embark-evolution-entry-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'consult-jj-evolog-show)
    (define-key map (kbd "o") #'consult-jj-evolog-show-operation)
    (define-key map (kbd "d") #'consult-jj-evolog-interdiff)
    map)
  "Embark actions on a historical version of a change.")

(define-obsolete-variable-alias 'consult-jj-operation-map
  'consult-jj-embark-operation-map "2026-12-20")

(defvar consult-jj-embark-operation-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'consult-jj-op-show)
    (define-key map (kbd "=") #'consult-jj-op-ediff)
    (define-key map (kbd "d") #'consult-jj-op-diff)
    (define-key map (kbd "r") #'consult-jj-op-revert)
    (define-key map (kbd "R") #'consult-jj-op-restore)
    map)
  "Embark action map for consult-jj operation-log candidates.")

(define-obsolete-variable-alias 'consult-jj-workspace-map
  'consult-jj-embark-workspace-map "2026-12-20")

(defvar consult-jj-embark-workspace-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'consult-jj-workspace-select)
    (define-key map (kbd "f") #'consult-jj-workspace-forget)
    (define-key map (kbd "u") #'consult-jj-workspace-update-stale)
    map)
  "Embark action map for consult-jj workspace candidates.")

(defvar consult-jj-embark-become-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "f") #'consult-jj-modified-files)
    (define-key map (kbd "h") #'consult-jj-modified-hunks)
    (define-key map (kbd "r") #'consult-jj-revision)
    (define-key map (kbd "R") #'consult-jj-revset)
    (define-key map (kbd "l") #'consult-jj-log)
    (define-key map (kbd "b") #'consult-jj-bookmark)
    (define-key map (kbd "g") #'consult-jj-git-remote)
    (define-key map (kbd "o") #'consult-jj-op-log)
    (define-key map (kbd "w") #'consult-jj-workspace-list)
    map)
  "Embark become map for consult-jj discovery commands.")

(define-obsolete-variable-alias 'consult-jj-conflict-become-map
  'consult-jj-embark-conflict-become-map "2026-12-20")

(defvar consult-jj-embark-conflict-become-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map consult-jj-embark-become-map)
    (define-key map (kbd "c c") #'consult-jj-conflicted-commits)
    (define-key map (kbd "c f") #'consult-jj-conflicted-files)
    (define-key map (kbd "c h") #'consult-jj-conflicted-hunks)
    map)
  "Embark Become map for conflict discovery commands.")

(defvar consult-jj-embark-log-become-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "l") #'consult-jj-log)
    (define-key map (kbd "+") #'consult-jj-log-expand)
    (define-key map (kbd "-") #'consult-jj-log-shrink)
    map)
  "Embark Become map for commit-log tier transitions.")

(defvar consult-jj-embark-op-log-become-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "o") #'consult-jj-op-log)
    (define-key map (kbd "+") #'consult-jj-op-log-expand)
    (define-key map (kbd "-") #'consult-jj-op-log-shrink)
    map)
  "Embark Become map for operation-log tier transitions.")

(defconst consult-jj-embark--keymap-entries
  '((consult-jj-modified-file consult-jj-embark-modified-file-map embark-file-map)
    (consult-jj-revision-file consult-jj-embark-revision-file-map embark-general-map)
    (consult-jj-modified-hunk consult-jj-embark-modified-hunk-map embark-general-map)
    (consult-jj-commit consult-jj-embark-commit-map embark-general-map)
    (consult-jj-conflicted-file consult-jj-embark-conflicted-file-map embark-general-map)
    (consult-jj-conflicted-hunk consult-jj-embark-conflicted-hunk-map embark-general-map)
    (consult-jj-file-history-entry
     consult-jj-embark-file-history-entry-map embark-general-map)
    (consult-jj-bookmark consult-jj-embark-bookmark-map embark-general-map)
    (consult-jj-tag consult-jj-embark-tag-map embark-general-map)
    (consult-jj-git-remote consult-jj-embark-git-remote-map embark-general-map)
    (consult-jj-diff-file consult-jj-embark-diff-file-map embark-general-map)
    (consult-jj-diff-hunk consult-jj-embark-diff-hunk-map embark-general-map)
    (consult-jj-evolution-entry consult-jj-embark-evolution-entry-map embark-general-map)
    (consult-jj-operation consult-jj-embark-operation-map embark-general-map)
    (consult-jj-workspace consult-jj-embark-workspace-map embark-general-map))
  "Embark target map entries supplied by consult-jj.")

(defconst consult-jj-embark--multitarget-actions
  '(consult-jj-rebase
    consult-jj-modified-hunks
    consult-jj-conflicted-files
    consult-jj-conflicted-hunks
    consult-jj-conflict-accept-upper
    consult-jj-conflict-accept-lower
    consult-jj-conflict-accept-all
    consult-jj-conflict-restore
    consult-jj-split
    consult-jj-squash
    consult-jj-restore
    consult-jj-restore-file-from-revision
    consult-jj-file-untrack
    consult-jj-view-file-in-revision
    consult-jj-evolog
    consult-jj-diff
    consult-jj-ediff
    consult-jj-ediff-file
    consult-jj-diff-file
    consult-jj-diff-show
    consult-jj-diff-hunks
    consult-jj-diff-revert
    consult-jj-modified-files-in-commit
    consult-jj-modified-hunks-in-commit
    consult-jj-commit-revert
    consult-jj-commit-squash
    consult-jj-bookmark-move
    consult-jj-bookmark-advance
    consult-jj-bookmark-fetch
    consult-jj-bookmark-push
    consult-jj-bookmark-set
    consult-jj-bookmark-delete
    consult-jj-git-fetch
    consult-jj-git-remote-select
    consult-jj-git-remote-open
    consult-jj-git-remote-copy-url
    consult-jj-git-remote-set-url
    consult-jj-git-remote-rename
    consult-jj-git-remote-remove
    consult-jj-git-push
    consult-jj-new-dwim
    consult-jj-new
    consult-jj-merge
    consult-jj-op-diff
    consult-jj-op-ediff
    consult-jj-evolog-interdiff
    consult-jj-workspace-forget
    consult-jj-workspace-update-stale)
  "Actions needing list dispatch in addition to the per-commit actions.")

(defconst consult-jj-embark--default-actions
  '((consult-jj-modified-file . find-file)
    (consult-jj-revision-file . consult-jj-view-file-in-revision)
    (consult-jj-modified-hunk . consult-jj-visit-hunk)
    (consult-jj-commit . consult-jj-default-log-visit)
    (consult-jj-file-history-entry . consult-jj-embark--file-history-visit)
    (consult-jj-bookmark . consult-jj-new-onto)
    (consult-jj-git-remote . consult-jj-git-remote-select)
    (consult-jj-diff-file . consult-jj-diff-show)
    (consult-jj-diff-hunk . consult-jj-diff-show)
    (consult-jj-evolution-entry . consult-jj-evolog-show)
    (consult-jj-operation . consult-jj-op-show)
    (consult-jj-workspace . consult-jj-workspace-select))
  "Default actions supplied for consult-jj target categories.")

(defconst consult-jj-embark--around-action-hooks
  '((consult-jj-conflicted-files . consult-jj-embark--single-commit-target)
    (consult-jj-conflicted-hunks . consult-jj-embark--conflicted-hunks)
    (consult-jj-conflict-accept-upper . consult-jj-embark--conflict-targets)
    (consult-jj-conflict-accept-lower . consult-jj-embark--conflict-targets)
    (consult-jj-conflict-accept-all . consult-jj-embark--conflict-targets)
    (consult-jj-conflict-restore . consult-jj-embark--conflict-targets)
    (consult-jj-modified-hunks . consult-jj-embark--file-hunks)
    (consult-jj-split . consult-jj-embark--change-targets)
    (consult-jj-squash . consult-jj-embark--change-targets)
    (consult-jj-restore . consult-jj-embark--change-targets)
    (consult-jj-restore-file-from-revision . consult-jj-embark--revision-files)
    (consult-jj-evolog . consult-jj-embark--evolog-target)
    (consult-jj-view-file-in-revision . consult-jj-embark--view-file)
    (consult-jj-ediff . consult-jj-embark--ediff)
    (consult-jj-file-untrack . consult-jj-embark--file-targets)
    (consult-jj-diff-file . consult-jj-embark--file-targets)
    (consult-jj-ediff-file . consult-jj-embark--ediff)
    (consult-jj-diff . consult-jj-embark--diff-revisions)
    (consult-jj-diff-show . consult-jj-embark--diff-targets)
    (consult-jj-diff-hunks . consult-jj-embark--diff-targets)
    (consult-jj-diff-revert . consult-jj-embark--diff-targets)
    (consult-jj-visit-hunk . consult-jj-embark--hunk-target)
    (consult-jj-default-log-visit . consult-jj-embark--commit-id-target)
    (consult-jj-modified-files-in-commit
     . consult-jj-embark--single-commit-target)
    (consult-jj-modified-hunks-in-commit
     . consult-jj-embark--single-commit-target)
    (consult-jj-rebase . consult-jj-embark--rebase-targets)
    (consult-jj-new-dwim . consult-jj-embark--revision-targets)
    (consult-jj-new . consult-jj-embark--revision-targets)
    (consult-jj-new-onto . consult-jj-embark--revision-targets)
    (consult-jj-merge . consult-jj-embark--revision-targets)
    (consult-jj-commit-abandon . consult-jj-embark--commit-target)
    (consult-jj-commit-revert . consult-jj-embark--commit-targets)
    (consult-jj-commit-describe . consult-jj-embark--commit-target)
    (consult-jj-commit-duplicate . consult-jj-embark--commit-target)
    (consult-jj-bookmark-move . consult-jj-embark--bookmark-or-commit-target)
    (consult-jj-bookmark-advance . consult-jj-embark--bookmark-targets)
    (consult-jj-bookmark-fetch . consult-jj-embark--bookmark-targets)
    (consult-jj-bookmark-push . consult-jj-embark--bookmark-targets)
    (consult-jj-bookmark-set . consult-jj-embark--bookmark-or-commit-target)
    (consult-jj-bookmark-delete . consult-jj-embark--bookmark-or-commit-target)
    (consult-jj-git-push . consult-jj-embark--push-target)
    (consult-jj-git-fetch . consult-jj-embark--remote-targets)
    (consult-jj-git-remote-select . consult-jj-embark--remote-targets)
    (consult-jj-git-remote-open . consult-jj-embark--remote-targets)
    (consult-jj-git-remote-copy-url . consult-jj-embark--remote-targets)
    (consult-jj-git-remote-set-url . consult-jj-embark--remote-targets)
    (consult-jj-git-remote-rename . consult-jj-embark--remote-targets)
    (consult-jj-git-remote-remove . consult-jj-embark--remote-targets)
    (consult-jj-edit . consult-jj-embark--revision-target)
    (consult-jj-commit-squash . consult-jj-embark--commit-targets)
    (consult-jj-evolog-show . consult-jj-embark--history-target)
    (consult-jj-evolog-show-operation . consult-jj-embark--history-target)
    (consult-jj-evolog-interdiff . consult-jj-embark--evolution-diff-targets)
    (consult-jj-op-ediff . consult-jj-embark--ediff)
    (consult-jj-op-diff . consult-jj-embark--history-diff-targets)
    (consult-jj-op-revert . consult-jj-embark--history-target)
    (consult-jj-op-restore . consult-jj-embark--history-target)
    (consult-jj-op-show . consult-jj-embark--history-target)
    (consult-jj-workspace-select . consult-jj-embark--workspace-target)
    (consult-jj-workspace-forget . consult-jj-embark--workspace-targets)
    (consult-jj-workspace-update-stale
     . consult-jj-embark--workspace-targets-individually))
  "Around hooks that adapt consult-jj candidates for core actions.")

(defconst consult-jj-embark--diff-categories
  '(consult-jj-diff-file consult-jj-diff-hunk consult-jj-modified-file consult-jj-modified-hunk
                         consult-jj-conflicted-file consult-jj-conflicted-hunk consult-jj-operation-file)
  "Completion categories exported as multi-file patches.")

(defvar consult-jj-embark--installed-exporters nil
  "Exporter entries installed by `consult-jj-embark-mode'.")

(defun consult-jj-embark--export-target (row)
  "Return the structured target on completion candidate ROW."
  (or (get-text-property 0 'consult-jj-hunk row)
      (cl-loop for category in consult-jj-embark--diff-categories
               thereis (get-text-property 0 category row))
      (user-error "Missing diff target on %s" row)))

(defun consult-jj-embark--export-file (target)
  "Identify the file section containing export TARGET."
  (cond ((consult-jj-hunk-p target) (consult-jj-hunk-file-header target))
        ((consult-jj-conflicted-hunk-p target) (consult-jj-conflicted-hunk-file target))
        (t target)))

(defun consult-jj-embark-export-diff (candidates)
  "Export the file or hunk CANDIDATES and leave the new diff buffer current."
  (let* ((context (get-text-property 0 'consult-jj-diff-context (car candidates)))
         (root (or (nth 2 context) (consult-jj-project-root)))
         (targets (cl-loop for row in candidates
                           for target = (consult-jj-embark--export-target row)
                           append (if (consult-jj-modified-file-p target)
                                      (consult-jj-modified-file-hunks target)
                                    (list target))))
         (patch
          (mapconcat
           (pcase-lambda (`(,file . ,selected))
             (cond ((stringp file) (consult-jj-diff-hunk-section selected root context))
                   ((consult-jj-conflicted-file-p file)
                    (consult-jj-conflict-diff-section file selected))
                   (t (consult-jj-ediff-operation-section file))))
           (seq-group-by #'consult-jj-embark--export-file targets) "")))
    (set-buffer (consult-jj-render-diff patch (generate-new-buffer "*consult-jj-export*")
                                        root #'consult-jj-diff-mode))))

(defvar consult-jj-embark--installed-keymap-entries nil
  "Embark target map entries installed by `consult-jj-embark-mode'.")

(defvar consult-jj-embark--installed-file-keymap-entry nil
  "Layered ordinary-file map installed by `consult-jj-embark-mode'.")

(defvar consult-jj-embark--installed-multitarget-actions nil
  "Multi-target actions installed by `consult-jj-embark-mode'.")

(defvar consult-jj-embark--installed-default-actions nil
  "Default actions installed by `consult-jj-embark-mode'.")

(defvar consult-jj-embark--installed-around-action-hooks nil
  "Actions whose around hook was installed by `consult-jj-embark-mode'.")

(defvar consult-jj-embark--installed-around-action-entries nil
  "Around-hook alist entries created by `consult-jj-embark-mode'.")

(defvar consult-jj-embark--installed-refresh-hook nil
  "Non-nil when the mode installed its live-refresh cleanup hook.")

;; TODO make these work interactively as well as through embark keymaps??
(defvar consult-jj-embark--installed-become-keymaps nil
  "Become keymaps installed by `consult-jj-embark-mode'.")

;;;###autoload
(define-minor-mode consult-jj-embark-mode
  "Toggle global Embark integration for consult-jj candidates."
  :global t
  :group 'consult-jj
  (if consult-jj-embark-mode
      (consult-jj-embark--enable)
    (consult-jj-embark--disable)))

(defun consult-jj-embark--diff-quit-setting ()
  "Default to closing the revision picker when using per-action Embark settings."
  (when (and (consp embark-quit-after-action)
             (not (assq 'consult-jj-diff embark-quit-after-action)))
    (setq-local embark-quit-after-action
                (cons '(consult-jj-diff . t) embark-quit-after-action))))

(defvar consult-jj-embark--installed-commit-keys nil
  "Commit key bindings installed by the current mode activation.")

(defun consult-jj-embark--install-action (action hook multitarget)
  "Register HOOK for ACTION, enabling list dispatch when MULTITARGET is set."
  (when (and multitarget (not (memq action embark-multitarget-actions)))
    (push action embark-multitarget-actions)
    (push action consult-jj-embark--installed-multitarget-actions))
  (let ((entry (assq action embark-around-action-hooks)))
    (unless (memq hook (cdr entry))
      (unless entry
        (setq entry (list action))
        (push entry embark-around-action-hooks)
        (push entry consult-jj-embark--installed-around-action-entries))
      (push hook (cdr entry))
      (push (cons action hook) consult-jj-embark--installed-around-action-hooks))))

(defun consult-jj-embark--install-commit-action (key command)
  "Install the single-commit COMMAND, preserving any existing binding of KEY."
  (consult-jj-embark--install-action command #'consult-jj-embark--single-commit-target t)
  (unless (lookup-key consult-jj-embark-commit-map (kbd key))
    (define-key consult-jj-embark-commit-map (kbd key) command)
    (push (cons key command) consult-jj-embark--installed-commit-keys)))

(defun consult-jj-embark--enable ()
  "Register consult-jj target maps with Embark."
  (dolist (category consult-jj-embark--diff-categories)
    (unless (assq category embark-exporters-alist)
      (let ((entry (cons category #'consult-jj-embark-export-diff)))
        (push entry embark-exporters-alist)
        (push entry consult-jj-embark--installed-exporters))))
  (add-hook 'minibuffer-setup-hook #'consult-jj-embark--diff-quit-setting)
  (unless consult-jj-embark--installed-file-keymap-entry
    (let* ((existing (assq 'file embark-keymap-alist))
           (maps (if existing (ensure-list (cdr existing))
                   '(embark-file-map))))
      (unless (memq 'consult-jj-embark-file-map maps)
        (setq consult-jj-embark--installed-file-keymap-entry
              (cons 'file (cons 'consult-jj-embark-file-map maps)))
        (push consult-jj-embark--installed-file-keymap-entry
              embark-keymap-alist))))
  (dolist (entry consult-jj-embark--keymap-entries)
    (unless (assq (car entry) embark-keymap-alist)
      (let ((installed (copy-tree entry)))
        (push installed embark-keymap-alist)
        (push (copy-tree installed)
              consult-jj-embark--installed-keymap-entries))))
  (pcase-dolist (`(,action . ,hook) consult-jj-embark--around-action-hooks)
    (consult-jj-embark--install-action
     action hook (or (eq hook #'consult-jj-embark--commit-target)
                     (memq action consult-jj-embark--multitarget-actions))))
  (add-hook 'consult-jj-commit-action-added-hook #'consult-jj-embark--install-commit-action)
  (pcase-dolist (`(,key . ,command) consult-jj-commit-actions)
    (consult-jj-embark--install-commit-action key command))
  (dolist (entry consult-jj-embark--default-actions)
    (unless (assq (car entry) embark-default-action-overrides)
      (let ((installed (copy-tree entry)))
        (push installed embark-default-action-overrides)
        (push (copy-tree installed)
              consult-jj-embark--installed-default-actions))))
  (dolist (map '(consult-jj-embark-become-map
                 consult-jj-embark-log-become-map
                 consult-jj-embark-op-log-become-map
                 consult-jj-embark-conflict-become-map))
    (unless (memq map embark-become-keymaps)
      (push map embark-become-keymaps)
      (push map consult-jj-embark--installed-become-keymaps)))
  (unless (memq #'consult-jj-embark--clear-selection
                consult-jj-candidate-session-refreshed-hook)
    (add-hook 'consult-jj-candidate-session-refreshed-hook
              #'consult-jj-embark--clear-selection)
    (setq consult-jj-embark--installed-refresh-hook t)))

(defun consult-jj-embark--disable ()
  "Remove consult-jj target map registrations owned by the mode."
  (dolist (entry consult-jj-embark--installed-exporters)
    (setq embark-exporters-alist (delq entry embark-exporters-alist)))
  (setq consult-jj-embark--installed-exporters nil)
  (remove-hook 'minibuffer-setup-hook #'consult-jj-embark--diff-quit-setting)
  (when consult-jj-embark--installed-file-keymap-entry
    (setq embark-keymap-alist
          (delq consult-jj-embark--installed-file-keymap-entry
                embark-keymap-alist))
    (setq consult-jj-embark--installed-file-keymap-entry nil))
  (dolist (entry consult-jj-embark--installed-keymap-entries)
    (setq embark-keymap-alist (delete entry embark-keymap-alist)))
  (dolist (action consult-jj-embark--installed-multitarget-actions)
    (setq embark-multitarget-actions
          (delq action embark-multitarget-actions)))
  (remove-hook 'consult-jj-commit-action-added-hook #'consult-jj-embark--install-commit-action)
  (pcase-dolist (`(,key . ,command) consult-jj-embark--installed-commit-keys)
    (when (eq command (lookup-key consult-jj-embark-commit-map (kbd key)))
      (define-key consult-jj-embark-commit-map (kbd key) nil)))
  (setq consult-jj-embark--installed-commit-keys nil)
  (pcase-dolist (`(,action . ,hook) consult-jj-embark--installed-around-action-hooks)
    (when-let* ((entry (assq action embark-around-action-hooks)))
      (setcdr entry (delq hook (cdr entry)))
      (when (and (memq entry consult-jj-embark--installed-around-action-entries)
                 (null (cdr entry)))
        (setq embark-around-action-hooks
              (delq entry embark-around-action-hooks)))))
  (dolist (entry consult-jj-embark--installed-default-actions)
    (setq embark-default-action-overrides
          (delete entry embark-default-action-overrides)))
  (dolist (map consult-jj-embark--installed-become-keymaps)
    (setq embark-become-keymaps (delq map embark-become-keymaps)))
  (when consult-jj-embark--installed-refresh-hook
    (remove-hook 'consult-jj-candidate-session-refreshed-hook
                 #'consult-jj-embark--clear-selection))
  (setq consult-jj-embark--installed-keymap-entries nil
        consult-jj-embark--installed-multitarget-actions nil
        consult-jj-embark--installed-default-actions nil
        consult-jj-embark--installed-around-action-hooks nil
        consult-jj-embark--installed-around-action-entries nil
        consult-jj-embark--installed-refresh-hook nil
        consult-jj-embark--installed-become-keymaps nil))

(cl-defun consult-jj-embark--conflicted-hunks (&rest args &key type &allow-other-keys)
  "Use TYPE in Embark ARGS to select a single commit or conflict targets."
  (if (eq type 'consult-jj-commit)
      (apply #'consult-jj-embark--single-commit-target args)
    (apply #'consult-jj-embark--conflict-targets args)))

(cl-defun consult-jj-embark--conflict-targets
    (&rest args &key run type candidates target &allow-other-keys)
  "Call RUN with ARGS carrying structured conflict objects of category TYPE.
Read the objects from CANDIDATES or a single TARGET."
  (let ((property (if (eq type 'consult-jj-modified-hunk) 'consult-jj-hunk type)))
    (apply run (plist-put (copy-sequence args) :candidates
                          (mapcar (lambda (row) (or (get-text-property 0 property row)
                                                    (user-error "Missing structured conflict target")))
                                  (or candidates (list target)))))))

(defun consult-jj-embark--clear-selection ()
  "Clear Embark selections owned by the refreshed minibuffer."
  (dolist (selection embark--selection)
    (when (overlayp (cdr selection))
      (delete-overlay (cdr selection))))
  (setq embark--selection nil)
  (force-mode-line-update t))

(cl-defun consult-jj-embark--file-hunks
    (&rest args &key run action candidates target &allow-other-keys)
  "Call RUN with ARGS adapted to pass file hunks to ACTION.
Collect the hunks from CANDIDATES or a single TARGET."
  (let ((hunks
         (mapcan
          (lambda (candidate)
            (let ((file (get-text-property
                         0 'consult-jj-modified-file candidate)))
              (unless file
                (user-error "consult-jj: Embark target does not carry a modified file"))
              (copy-sequence (consult-jj-modified-file-hunks file))))
          (or candidates (list target)))))
    (apply run
           (plist-put
            (copy-sequence args)
            :action
            (lambda (_targets) (funcall action hunks))))))

(cl-defun consult-jj-embark--change-targets
    (&rest args &key run action candidates target &allow-other-keys)
  "Run an Embark action after adapting its annotated change targets.
RUN receives ARGS with CANDIDATES replaced by structured targets.  The wrapped
ACTION receives their source revision through `:source-rev' and resolves
the repository root itself."
  (let* ((targets
          (mapcar #'consult-jj-embark--change-target
                  (or candidates (list target))))
         (source-rev (consult-jj-embark--change-source-rev (car targets)))
         (arguments (copy-sequence args)))
    (setq arguments (plist-put arguments :candidates targets))
    (setq arguments
          (plist-put
           arguments :action
           (lambda (adapted-targets)
             (funcall action adapted-targets :source-rev source-rev))))
    (apply run arguments)))

(defun consult-jj-embark--change-target (candidate)
  "Return the structured modified target carried by CANDIDATE."
  (or (get-text-property 0 'consult-jj-hunk candidate)
      (get-text-property 0 'consult-jj-modified-file candidate)
      (user-error
       "consult-jj: Embark candidate does not carry a structured modified target")))

(defun consult-jj-embark--change-source-rev (target)
  "Return TARGET's normalized source revision."
  (if (consult-jj-hunk-p target)
      (consult-jj-hunk-source-rev target)
    (consult-jj-modified-file-source-rev target)))

(cl-defun consult-jj-embark--hunk-target
    (&rest args &key run target &allow-other-keys)
  "Call RUN with the hunk carried by TARGET as the target in ARGS."
  (apply run
         (plist-put
          (copy-sequence args)
          :target
          (or (get-text-property 0 'consult-jj-hunk target)
              (user-error "consult-jj: Embark target does not carry a hunk")))))

(cl-defun consult-jj-embark--commit-id-target
    (&rest args &key run target &allow-other-keys)
  "Call RUN with the commit ID carried by TARGET as the target in ARGS."
  (let ((commit
         (or (consult-jj-embark--carried-commit target)
             (user-error
              "consult-jj: Embark target does not carry a commit"))))
    (apply run
           (plist-put
            (copy-sequence args)
            :target
            (consult-jj-commit-id commit)))))

(cl-defun consult-jj-embark--revision-target
    (&rest args &key run target candidates &allow-other-keys)
  "Call RUN with an edit action for the single revision selected in ARGS.
Read the revision from CANDIDATES or TARGET."
  (let* ((selected (or candidates (list target)))
         (target (car selected))
         (bookmark (get-text-property 0 'consult-jj-bookmark target))
         (tag (get-text-property 0 'consult-jj-tag target))
         (commit (consult-jj-embark--carried-commit target)))
    (unless (= (length selected) 1)
      (user-error "consult-jj: Edit requires exactly one revision"))
    (apply run
           (plist-put
            (copy-sequence args)
            :action
            (let ((revision
                   (cond
                    (bookmark (consult-jj-bookmark-revision bookmark))
                    (tag (consult-jj-tag-revision tag))
                    (commit commit)
                    (t
                     (user-error
                      "consult-jj: Embark target does not carry a revision")))))
              (lambda (&rest _)
                (interactive)
                (consult-jj-edit revision)))))))

(cl-defun consult-jj-embark--commit-target
    (&rest args &key action &allow-other-keys)
  "Call ACTION once per commit selected by Embark ARGS."
  (let ((extra-args (and (eq action #'consult-jj-commit-duplicate)
                         current-prefix-arg '(nil choose))))
    (apply #'consult-jj-embark--commit-targets
           (plist-put args :action
                      (lambda (commits)
                        (let ((enable-recursive-minibuffers t))
                          (dolist (commit commits)
                            (apply action commit extra-args))))))))

(cl-defun consult-jj-embark--rebase-targets
    (&rest args &key run candidates target &allow-other-keys)
  "Call RUN with rebase sources from Embark ARGS.
Pass a list of commits for multiple CANDIDATES, or a single bookmark
or commit for one selected candidate or TARGET."
  (if (cdr candidates)
      (apply #'consult-jj-embark--commit-targets args)
    (let* ((candidate (or (car candidates) target))
           (source (or (get-text-property 0 'consult-jj-bookmark candidate)
                       (consult-jj-embark--carried-commit candidate)
                       (user-error "consult-jj: Select a bookmark or commit to rebase"))))
      (apply run (plist-put (copy-sequence args) :candidates source)))))

(cl-defun consult-jj-embark--push-target
    (&rest args &key candidates target &allow-other-keys)
  "Adapt push ARGS for remote CANDIDATES or a single commit TARGET."
  (if (get-text-property 0 'consult-jj-git-remote (or (car candidates) target))
      (apply #'consult-jj-embark--remote-targets args)
    (apply #'consult-jj-embark--single-commit-target args)))

(cl-defun consult-jj-embark--remote-targets
    (&rest args &key run action candidates target &allow-other-keys)
  "Call RUN with ARGS adapted for a Git remote ACTION.
Fetch accepts multiple CANDIDATES.  Other actions use a single TARGET."
  (let ((remotes
         (mapcar (lambda (candidate)
                   (or (get-text-property 0 'consult-jj-git-remote candidate)
                       (user-error "consult-jj: Select a Git remote")))
                 (or candidates (list target)))))
    (cond
     ((eq action #'consult-jj-git-fetch)
      (apply run (plist-put args :candidates remotes)))
     ((cdr remotes)
      (user-error "consult-jj: Select one Git remote for this action"))
     ((eq action #'consult-jj-git-remote-copy-url)
      (apply run (plist-put args :action
                            (lambda (_targets)
                              (funcall action (car remotes) current-prefix-arg)))))
     (t (apply run (plist-put args :candidates (car remotes)))))))

(cl-defun consult-jj-embark--single-commit-target
    (&rest args &key candidates &allow-other-keys)
  "Require a single source commit in ARGS and reject multiple CANDIDATES."
  (when (cdr candidates)
    (user-error "consult-jj: Action accepts exactly one source commit"))
  (apply #'consult-jj-embark--commit-target args))

(cl-defun consult-jj-embark--commit-targets
    (&rest args &key run candidates target &allow-other-keys)
  "Call RUN with commit objects as the candidates in ARGS.
Read the commits from CANDIDATES or a single TARGET."
  (apply run
         (plist-put
          (copy-sequence args)
          :candidates
          (mapcar
           (lambda (candidate)
             (or (consult-jj-embark--carried-commit candidate)
                 (user-error
                  "consult-jj: Embark target does not carry a commit")))
           (or candidates (list target))))))

(cl-defun consult-jj-embark--view-file
    (&rest args &key run action type candidates target &allow-other-keys)
  "Adapt ARGS to view a file or prompt for one at the selected revision.
Call RUN with an ACTION appropriate for TYPE and the file or revision
selected by CANDIDATES or TARGET."
  (when (cdr candidates)
    (user-error "consult-jj: Select one file or revision to view"))
  (let ((candidate (or (car candidates) target))
        (enable-recursive-minibuffers t))
    (pcase type
      ('consult-jj-revision-file
       (apply #'consult-jj-embark--revision-files
              (plist-put args :action
                         (lambda (revision files root)
                           (funcall action revision (car files) root)))))
      ('file
       (let* ((file (expand-file-name candidate))
              (default-directory (file-name-directory file)))
         (apply run (plist-put args :action
                               (lambda (_targets)
                                 (funcall action nil file))))))
      (_
       (apply #'consult-jj-embark--revision-targets
              (plist-put args :action
                         (lambda (revisions)
                           (funcall action (car revisions)))))))))

(cl-defun consult-jj-embark--revision-files
    (&rest args &key run action candidates target &allow-other-keys)
  "Call RUN with ARGS adapted for a revision file ACTION.
Pass ACTION the revision, paths, and repository from CANDIDATES or TARGET."
  (let* ((files (or candidates (list target)))
         (contexts (mapcar (lambda (file)
                             (get-text-property 0 'consult-jj-revision-file file))
                           files))
         (context (car contexts)))
    (unless (and context (length= (delete-dups contexts) 1))
      (user-error "consult-jj: Select files from one revision and repository"))
    (apply run
           (plist-put args :action
                      (lambda (_targets)
                        (funcall action (car context) files (cdr context)))))))

(defun consult-jj-embark--carried-revision (candidate)
  "Return the structured revision carried by CANDIDATE."
  (or (get-text-property 0 'consult-jj-bookmark candidate)
      (get-text-property 0 'consult-jj-tag candidate)
      (consult-jj-embark--carried-commit candidate)
      (user-error "consult-jj: Embark target does not carry a revision")))

(cl-defun consult-jj-embark--evolog-target
    (&rest args &key run action target &allow-other-keys)
  "Call RUN with ARGS adapted to open the evolution of a single TARGET.
Pass its revision to ACTION."
  (unless target (user-error "Open evolution with embark-act on one revision"))
  (let ((revision (consult-jj-embark--carried-revision target))
        (enable-recursive-minibuffers t))
    (apply run (plist-put args :action (lambda (_) (funcall action revision))))))

(cl-defun consult-jj-embark--revision-targets
    (&rest args &key run candidates target &allow-other-keys)
  "Call RUN with revision objects as the candidates in ARGS.
Read them in source order from CANDIDATES or a single TARGET."
  (apply run
         (plist-put
          (copy-sequence args)
          :candidates
          (mapcar #'consult-jj-embark--carried-revision
                  (or candidates (list target))))))

(cl-defun consult-jj-embark--diff-revisions
    (&rest args &key run action candidates target &allow-other-keys)
  "Call RUN with ARGS adapted to compare revisions with ACTION.
Use CANDIDATES or TARGET for the first revision and optional second one."
  (let ((revisions
         (mapcar #'consult-jj-embark--carried-revision
                 (or candidates (list target)))))
    (when (> (length revisions) 2)
      (user-error "consult-jj: Diff accepts at most two revisions"))
    (apply run
           (plist-put
            (plist-put (copy-sequence args) :candidates revisions)
            :action
            (lambda (selected) (apply action selected))))))

(defvar-local consult-jj-embark--pending-ediff-panel nil
  "Last control panel opened while this minibuffer remains active.")

(defun consult-jj-embark--schedule-ediff-focus (&optional panel)
  "Select PANEL after Embark has restored its action window.
On minibuffer exit, use its most recent pending panel."
  (let ((control (or panel consult-jj-embark--pending-ediff-panel)))
    (embark--run-after-command
     (lambda ()
       (when (and (buffer-live-p control) (not (active-minibuffer-window)))
         ;; Exiting a kept-open picker can restore its pre-Ediff layout.
         (unless (get-buffer-window control t)
           (with-current-buffer control (ediff-recenter t)))
         (when-let* ((window (get-buffer-window control t)))
           (unless (eq (window-frame window) (selected-frame))
             (select-frame-set-input-focus (window-frame window)))
           (select-window window)))))))

(cl-defun consult-jj-embark--ediff (&rest args &key action &allow-other-keys)
  "Pass ARGS to the adapter for ACTION and focus the Ediff control panel."
  (let ((previous (car (bound-and-true-p ediff-session-registry))))
    (prog1
        (apply (pcase-exhaustive action
                 ('consult-jj-ediff #'consult-jj-embark--diff-revisions)
                 ('consult-jj-ediff-file #'consult-jj-embark--file-targets)
                 ('consult-jj-op-ediff #'consult-jj-embark--history-diff-targets))
               args)
      (let ((panel (window-buffer (selected-window))))
        (when (and (not (eq panel previous))
                   (eq panel (car (bound-and-true-p ediff-session-registry))))
          (if-let* ((minibuffer (active-minibuffer-window)))
              (with-current-buffer (window-buffer minibuffer)
                (setq consult-jj-embark--pending-ediff-panel panel)
                (add-hook 'minibuffer-exit-hook #'consult-jj-embark--schedule-ediff-focus nil t))
            (consult-jj-embark--schedule-ediff-focus panel)))))))

(cl-defun consult-jj-embark--file-targets
    (&rest args &key run action type candidates target &allow-other-keys)
  "Adapt Embark action arguments ARGS and pass them to RUN.
Call ACTION with file targets of category TYPE and any known comparison
revisions.  Use CANDIDATES when present, otherwise use TARGET."
  (let ((enable-recursive-minibuffers t))
    (if (eq type 'consult-jj-diff-file)
        (apply #'consult-jj-embark--diff-targets
               (plist-put (copy-sequence args) :action
                          (lambda (files)
                            (pcase-let ((`(,from ,to ,default-directory)
                                         (consult-jj-diff-context)))
                              (funcall action files from to)))))
      (apply run
             (plist-put (copy-sequence args) :candidates
                        (mapcar (lambda (row)
                                  (if (eq type 'file)
                                      (expand-file-name row)
                                    (or (get-text-property 0 type row)
                                        (user-error "Missing %s target" type))))
                                (or candidates (list target))))))))

(cl-defun consult-jj-embark--diff-targets
    (&rest args &key run action candidates target &allow-other-keys)
  "Call RUN with ARGS adapted for a diff ACTION.
Pass the files or hunks from CANDIDATES or TARGET in display order
and restore their comparison context for ACTION."
  (let* ((candidates
          (cl-stable-sort
           (copy-sequence (or candidates (list target)))
           (lambda (left right)
             (< (or (get-text-property 0 'consult-jj-diff-order left) 0)
                (or (get-text-property 0 'consult-jj-diff-order right) 0)))))
         (context (get-text-property 0 'consult-jj-diff-context
                                     (car candidates)))
         (targets
          (mapcar
           (lambda (candidate)
             (unless (equal (get-text-property 0 'consult-jj-diff-context
                                               candidate)
                            context)
               (user-error "consult-jj: Diff targets belong to different comparisons"))
             (or (get-text-property 0 'consult-jj-diff-file candidate)
                 (get-text-property 0 'consult-jj-diff-hunk candidate)
                 (user-error "consult-jj: Diff candidate has no target")))
           candidates)))
    (apply run
           (plist-put
            (plist-put (copy-sequence args) :candidates targets)
            :action
            (lambda (selected)
              (consult-jj-diff-call-with-context context action selected))))))

(cl-defun consult-jj-embark--history-target
    (&rest args &key run type target &allow-other-keys)
  "Call RUN with the history entry of category TYPE carried by TARGET in ARGS."
  (apply run (plist-put args :target (or (get-text-property 0 type target)
                                         (user-error "Missing %s target" type)))))

(cl-defun consult-jj-embark--workspace-target
    (&rest args &key run target &allow-other-keys)
  "Call RUN with the workspace carried by TARGET as the target in ARGS."
  (apply run
         (plist-put
          (copy-sequence args)
          :target
          (or (get-text-property 0 'consult-jj-workspace target)
              (user-error
               "consult-jj: Embark target does not carry a workspace")))))

(cl-defun consult-jj-embark--workspace-targets
    (&rest args &key run candidates target &allow-other-keys)
  "Call RUN with workspace objects as the candidates in ARGS.
Read them from CANDIDATES or a single TARGET."
  (apply run
         (plist-put
          (copy-sequence args)
          :candidates
          (mapcar
           (lambda (candidate)
             (or (get-text-property 0 'consult-jj-workspace candidate)
                 (user-error
                  "consult-jj: Embark target does not carry a workspace")))
           (or candidates (list target))))))

(cl-defun consult-jj-embark--workspace-targets-individually
    (&rest args &key run action candidates target &allow-other-keys)
  "Run ACTION once for every structured workspace target.
Pass the adapted target set through ARGS to RUN."
  (let ((workspaces
         (mapcar
          (lambda (candidate)
            (or (get-text-property 0 'consult-jj-workspace candidate)
                (user-error
                 "consult-jj: Embark target does not carry a workspace")))
          (or candidates (list target)))))
    (apply run
           (plist-put
            (plist-put
             (copy-sequence args)
             :candidates workspaces)
            :action
            (lambda (targets)
              (mapc action targets))))))

(cl-defun consult-jj-embark--evolution-diff-targets
    (&rest args &key action candidates target &allow-other-keys)
  "Adapt ARGS to pass the displayed evolution history to the comparison ACTION.
Read the history from TARGET or the first of CANDIDATES."
  (let ((history (get-text-property 0 'consult-jj-evolog-history
                                    (or target (car candidates)))))
    (apply #'consult-jj-embark--history-diff-targets
           (plist-put args :action (lambda (from &optional to)
                                     (funcall action from to history))))))

(cl-defun consult-jj-embark--history-diff-targets
    (&rest args &key run action type candidates target &allow-other-keys)
  "Call RUN with ARGS adapted to compare up to two entries of category TYPE.
Pass ACTION the entries from CANDIDATES or TARGET in lower-to-upper row order."
  (let ((rows (or candidates (list target)))
        (enable-recursive-minibuffers t))
    (when (> (length rows) 2)
      (user-error "Select at most two history entries to compare"))
    (let ((entries (mapcar (lambda (row) (or (get-text-property 0 type row)
                                             (user-error "Missing %s target" type)))
                           (cl-sort (copy-sequence rows) #'>
                                    :key (lambda (row)
                                           (get-text-property 0 'consult-jj-history-index row))))))
      (apply run (plist-put args :action (lambda (_) (apply action entries)))))))

(defun consult-jj-embark--carried-bookmark-or-commit (row)
  "Return the bookmark or commit selected by ROW."
  (or (get-text-property 0 'consult-jj-bookmark row)
      (consult-jj-embark--carried-commit row)
      (user-error "Select a bookmark or commit")))

(cl-defun consult-jj-embark--bookmark-targets
    (&rest args &key run candidates target &allow-other-keys)
  "Call RUN with bookmarks or commits from ARGS.
Pass a single TARGET directly, or all CANDIDATES as a list."
  (let ((enable-recursive-minibuffers t))
    (apply run (plist-put args :candidates
                          (if target (consult-jj-embark--carried-bookmark-or-commit target)
                            (mapcar #'consult-jj-embark--carried-bookmark-or-commit candidates))))))

(cl-defun consult-jj-embark--bookmark-or-commit-target
    (&rest args &key run target candidates &allow-other-keys)
  "Call RUN with one bookmark or commit from ARGS.
Read it from TARGET or a single entry in CANDIDATES."
  (when (cdr candidates)
    (user-error "Select one bookmark or commit"))
  (let ((enable-recursive-minibuffers t))
    (apply run (plist-put args :candidates
                          (consult-jj-embark--carried-bookmark-or-commit
                           (or (car candidates) target))))))

(defun consult-jj-embark--carried-commit (candidate)
  "Return the structured Commit carried by CANDIDATE."
  (or (get-text-property 0 'consult-jj-commit candidate)
      (when-let* ((entry
                   (get-text-property
                    0 'consult-jj-file-history-entry candidate)))
        (consult-jj-file-history-entry-commit entry))))

(defun consult-jj-embark--file-history-visit (candidate)
  "Visit the file change carried by file-history CANDIDATE."
  (let ((entry (or (get-text-property
                    0 'consult-jj-file-history-entry candidate)
                   (user-error
                    "consult-jj: Embark target has no file-history entry"))))
    (consult-jj-view-diff-in-revision
     (consult-jj-commit-id (consult-jj-file-history-entry-commit entry))
     (consult-jj-file-history-entry-file entry))))

(defun consult-jj-embark-unload-function ()
  "Disable Embark integration before unloading the feature."
  (when consult-jj-embark-mode (consult-jj-embark-mode -1))
  nil)

(when consult-jj-embark-mode (consult-jj-embark--enable))

(provide 'consult-jj-embark)
;;; consult-jj-embark.el ends here
