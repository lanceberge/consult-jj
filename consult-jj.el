;;; consult-jj.el --- Browse Jujutsu changes with Consult -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Assisted-By: Codex:GPT Sol
;; URL: https://github.com/lanceberge/consult-jj
;; Keywords: vc, tools, convenience
;; Package-Requires: ((emacs "29.1") (consult "2.0") (transient "0.3.0"))
;; Version: 0.1.0

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Browse Jujutsu revisions, history, diffs, conflicts, bookmarks, and
;; workspaces with Consult.  Edit commits and resolve conflicts from Emacs.

;;; Code:

(require 'consult-jj-bookmark)
(require 'consult-jj-commit)
(require 'consult-jj-conflict)
(require 'consult-jj-core)
(require 'consult-jj-diff)
(require 'consult-jj-files)
(require 'consult-jj-git)
(require 'consult-jj-log)
(require 'consult-jj-op-log)
(require 'consult-jj-rebase)
(require 'consult-jj-revision)
(require 'consult-jj-workspace)

(provide 'consult-jj)
;;; consult-jj.el ends here
