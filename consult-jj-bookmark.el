;;; consult-jj-bookmark.el --- Bookmark model for consult-jj -*- lexical-binding: t; -*-

;; Author: Lance Bergeron
;; Keywords: vc, tools, convenience
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:

;; Establish a struct for local and remote Jujutsu bookmarks.

;;; Code:

(require 'cl-lib)
(require 'consult)

(cl-defstruct (consult-jj-bookmark
               (:constructor consult-jj-bookmark-create)
               (:copier nil))
  "One Jujutsu bookmark candidate.

NAME is the local name portion.  REMOTE is nil for a local bookmark and the
exact remote name otherwise.  REVISION is the exact revision accepted by
Jujutsu.  TARGET preserves Jujutsu's serialized target data, including
conflicted targets.  TARGET-COMMIT is the fully populated normal target commit
when one exists.  CONFLICTED-P is non-nil when TARGET is conflicted.
ABSENT-P marks a deletion or a bookmark awaiting its first push.
REMOTE-REFS lists the present remote copies of a local bookmark."
  name
  remote
  revision
  target
  target-commit
  conflicted-p
  tracked-p
  absent-p
  remote-refs
  tracking-refs
  tracking-ahead-count
  tracking-behind-count
  working-copy-behind-count)

(defvar consult-jj-bookmark-collected-hook nil)

(defun consult-jj-bookmark--associate-remotes (bookmarks)
  "Attach same-name remote refs to local BOOKMARKS and return BOOKMARKS."
  (let ((by-name (make-hash-table :test #'equal)))
    (dolist (ref bookmarks)
      (when (consult-jj-bookmark-remote ref)
        (push ref (gethash (consult-jj-bookmark-name ref) by-name))))
    (dolist (ref bookmarks bookmarks)
      (unless (consult-jj-bookmark-remote ref)
        (let ((remotes (reverse (gethash (consult-jj-bookmark-name ref) by-name))))
          (setf (consult-jj-bookmark-tracking-refs ref)
                (cl-remove-if-not #'consult-jj-bookmark-tracked-p remotes)
                (consult-jj-bookmark-remote-refs ref)
                (cl-remove-if (lambda (remote)
                                (or (equal (consult-jj-bookmark-remote remote) "git")
                                    (consult-jj-bookmark-absent-p remote)))
                              remotes)))))))

(defcustom consult-jj-bookmark-function #'consult-jj-collect-bookmarks
  "Function used by `consult-jj-bookmark' to collect bookmark candidates.
The function receives the repository root and must return a list of
`consult-jj-bookmark' objects."
  :type 'function
  :group 'consult-jj)

(defun consult-jj-bookmark--collect (root)
  "Collect bookmarks in ROOT with their known remote copies."
  (let ((bookmarks (funcall consult-jj-bookmark-function root)))
    (if (eq consult-jj-bookmark-function #'consult-jj-collect-bookmarks)
        bookmarks
      (consult-jj-bookmark--associate-remotes bookmarks))))

(defun consult-jj--bookmark-candidate (bookmark index)
  "Build a completion candidate for BOOKMARK disambiguated by INDEX."
  (let ((candidate
         (consult--tofu-append (consult-jj-bookmark-revision bookmark) index)))
    (add-text-properties 0 1 (list 'consult-jj-bookmark bookmark) candidate)
    candidate))

(defun consult-jj--bookmark-candidates (bookmarks)
  "Build completion candidates for structured BOOKMARKS in source order."
  (cl-loop for bookmark in bookmarks
           for index from 0
           collect (consult-jj--bookmark-candidate bookmark index)))

(provide 'consult-jj-bookmark)
;;; consult-jj-bookmark.el ends here
