;;; consult-jj-bookmark.el --- Bookmark model for consult-jj -*- lexical-binding: t; -*-

;; Author: Lance Bergeron
;; Keywords: vc, tools, convenience
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:

;; Establish a struct for local and remote Jujutsu bookmarks.

;;; Code:

(require 'cl-lib)
(require 'consult)
(require 'consult-jj-commit)

(declare-function consult-jj-read-bookmark "consult-jj")
(declare-function consult-jj-collect-bookmarks "consult-jj-jj")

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

(defun consult-jj-bookmark--collect-local (root)
  "Return local bookmarks in ROOT with their associated remote refs."
  (seq-remove #'consult-jj-bookmark-remote (consult-jj-bookmark--collect root)))

(defun consult-jj-bookmark--local-refs-on-commit (commit)
  "Return captured local refs, including names from older commit records."
  (or (and (> (length commit) (cl-struct-slot-offset 'consult-jj-commit 'local-refs))
           (consult-jj-commit-local-refs commit))
      (mapcar (lambda (name) (consult-jj-bookmark-create :name name :revision name))
              (consult-jj-commit-bookmarks commit))))

(defun consult-jj-bookmark--on-commit (commit)
  "Return local and distinct remote bookmarks captured on COMMIT.
Local bookmarks carry only remote copies pointing to this commit."
  (let* ((locals (consult-jj-bookmark--local-refs-on-commit commit))
         (names (mapcar #'consult-jj-bookmark-name locals))
         (refs (mapcar #'copy-sequence (append locals (consult-jj-commit-remote-refs commit)))))
    (dolist (ref refs)
      (when (and (consult-jj-commit-commit-id commit)
                 (equal (consult-jj-bookmark-target ref) (list (consult-jj-commit-commit-id commit))))
        (setf (consult-jj-bookmark-target-commit ref) commit)))
    (consult-jj-bookmark--associate-remotes refs)
    (seq-remove (lambda (ref)
                  (and (consult-jj-bookmark-remote ref)
                       (member (consult-jj-bookmark-name ref) names)))
                refs)))

(defun consult-jj-bookmark--choose-attached (commit prompt)
  "Return the only bookmark on COMMIT, or choose among its bookmarks with PROMPT.
Return nil when there are no attached bookmarks."
  (pcase (consult-jj-bookmark--on-commit commit)
    ('nil nil)
    (`(,only) only)
    (choices (or (consult-jj-read-bookmark choices prompt)
                 (user-error "No bookmark selected")))))

(defun consult-jj--bookmark-candidate (bookmark &optional label)
  "Attach BOOKMARK to its editable name or to the supplied LABEL."
  (propertize (or label (consult-jj-bookmark-name bookmark))
              'consult-jj-bookmark bookmark))

(defun consult-jj--bookmark-candidates (bookmarks)
  "Build candidates for BOOKMARKS, disambiguating only repeated revision labels."
  (let ((counts (make-hash-table :test #'equal)))
    (dolist (bookmark bookmarks)
      (cl-incf (gethash (consult-jj-bookmark-revision bookmark) counts 0)))
    (cl-loop for bookmark in bookmarks
             for revision = (consult-jj-bookmark-revision bookmark)
             for index from 0
             collect (consult-jj--bookmark-candidate
                      bookmark (if (= 1 (gethash revision counts)) revision
                                 (concat revision (consult--tofu-encode index)))))))

(defun consult-jj-bookmark--prompt (candidates prompt &rest options)
  "Read from bookmark CANDIDATES with PROMPT and Consult OPTIONS."
  (apply #'consult--read candidates
         :prompt (or prompt "Jujutsu bookmarks: ")
         :category 'consult-jj-bookmark
         :sort nil
         :history '(:input consult--line-history)
         options))

(defun consult-jj-read-bookmark-name (bookmarks prompt require-match &optional initial)
  "Read a local bookmark name from BOOKMARKS with PROMPT and editable INITIAL.
When REQUIRE-MATCH is nil, also accept a new name.  Return plain text."
  (substring-no-properties
   (consult-jj-bookmark--prompt
    (mapcar #'consult-jj--bookmark-candidate bookmarks) prompt
    :require-match require-match :initial initial)))

(defun consult-jj-bookmark--choose-name (attached root prompt &optional allow-new initial)
  "Choose among ATTACHED names, falling back to local bookmarks in ROOT.
ALLOW-NEW permits a new name with INITIAL input in the fallback prompt."
  (pcase attached
    ('nil (let ((locals (consult-jj-bookmark--collect-local root)))
            (unless (or locals allow-new) (user-error "No local bookmarks found"))
            (consult-jj-read-bookmark-name locals prompt (not allow-new) initial)))
    (`(,only) (consult-jj-bookmark-name only))
    (_ (consult-jj-read-bookmark-name attached prompt t))))

(defun consult-jj-bookmark--local-target-names (targets root prompt)
  "Resolve bookmark or commit TARGETS to distinct local names before mutation."
  (delete-dups
   (mapcar (lambda (target)
             (cond ((consult-jj-commit-p target)
                    (consult-jj-bookmark--choose-name
                     (seq-remove #'consult-jj-bookmark-remote (consult-jj-bookmark--on-commit target))
                     root prompt))
                   ((and (consult-jj-bookmark-p target) (not (consult-jj-bookmark-remote target)))
                    (consult-jj-bookmark-name target))
                   (t (user-error "Select a local bookmark or commit"))))
           (ensure-list targets))))

(provide 'consult-jj-bookmark)
;;; consult-jj-bookmark.el ends here
