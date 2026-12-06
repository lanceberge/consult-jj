;;; consult-jj-core.el --- Shared foundations for consult-jj -*- lexical-binding: t; -*-

;; Author: Lance Bergeron
;; Keywords: vc, tools, convenience

;;; Commentary:

;; Locate the current project root for consult-jj commands.

;;; Code:

(require 'project)

(defun consult-jj--root ()
  "Return the current project root, or signal a `user-error'."
  (let ((project (project-current nil)))
    (unless project
      (user-error "consult-jj: No project found for %s" default-directory))
    (expand-file-name (project-root project))))

(provide 'consult-jj-core)
;;; consult-jj-core.el ends here
