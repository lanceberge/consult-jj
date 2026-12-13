;;; consult-jj-bookmark.el --- Bookmark model and readers for consult-jj -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Represent local and remote Jujutsu bookmarks and read them with Consult.

;;; Code:

(require 'cl-lib)
(require 'consult)
(require 'consult-jj-commit)
(require 'consult-jj-session)

(autoload 'consult-jj-collect-bookmarks "consult-jj-jj")
(autoload 'consult-jj-jj--bookmark-stack-commit-ids "consult-jj-jj")

(cl-defstruct (consult-jj-bookmark
               (:constructor consult-jj-bookmark-create)
               (:copier nil))
  "One Jujutsu bookmark candidate.

NAME is the local name portion.  REMOTE is nil for a local bookmark and the
exact remote name otherwise.  REVISION is the exact revision accepted by
Jujutsu.  TARGET preserves Jujutsu's serialized target data, including
conflicted targets.  TARGET-COMMIT is the fully populated normal target commit
when one exists.  CONFLICTED-P is non-nil when TARGET is conflicted.
TRUNK-P is non-nil when the normal target matches `trunk()'.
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
  working-copy-behind-count
  trunk-p)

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
  "Return the local refs captured on COMMIT."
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

(defun consult-jj-bookmark--target-id (bookmark)
  "Return BOOKMARK's single target commit ID when known."
  (or (when-let* ((commit (consult-jj-bookmark-target-commit bookmark)))
        (consult-jj-commit-commit-id commit))
      (pcase (consult-jj-bookmark-target bookmark)
        (`(,id) id))))

(defun consult-jj-bookmark--stack-first (candidates root)
  "Order labeled bookmark CANDIDATES by their target on the stack in ROOT.
Preserve input order for bookmarks on the same commit and outside the stack."
  (if-let* (((cdr candidates))
            (ids (condition-case nil
                     (consult-jj-jj--bookmark-stack-commit-ids root)
                   ((user-error file-missing) nil))))
      (let ((ranks (make-hash-table :test #'equal)))
        (cl-loop for id in ids for rank from 0 do (puthash id rank ranks))
        (seq-sort-by
         (lambda (candidate)
           (let ((bookmark (get-text-property 0 'consult-jj-bookmark candidate)))
             (gethash (consult-jj-bookmark--target-id bookmark) ranks most-positive-fixnum)))
         #'< candidates))
    candidates))

(defun consult-jj-bookmark--default-candidate (default candidates)
  "Find the candidate for DEFAULT in CANDIDATES, or nil."
  (when default
    (let ((name (consult-jj-bookmark-name default))
          (remote (consult-jj-bookmark-remote default))
          (revision (consult-jj-bookmark-revision default)))
      (seq-find
       (lambda (candidate)
         (let ((bookmark (get-text-property 0 'consult-jj-bookmark candidate)))
           (and (equal revision (consult-jj-bookmark-revision bookmark))
                (or (null name)
                    (and (equal name (consult-jj-bookmark-name bookmark))
                         (equal remote (consult-jj-bookmark-remote bookmark)))))))
       candidates))))

(defun consult-jj-bookmark--prompt (candidates prompt &rest options)
  "Read from bookmark CANDIDATES with PROMPT and Consult OPTIONS."
  (apply #'consult--read candidates
         :prompt (or prompt "Jujutsu bookmarks: ")
         :category 'consult-jj-bookmark
         :sort nil
         :history '(:input consult--line-history)
         options))

(defun consult-jj--collect-session-bookmarks (root _tier _source-rev)
  "Collect structured bookmarks under ROOT for a live session."
  (consult-jj-bookmark--collect root))

(defun consult-jj--present-session-bookmarks (bookmarks root)
  "Present structured BOOKMARKS as completion candidates in stack order in ROOT."
  ;; Give duplicate labels their suffixes before a change of stack can reorder them.
  (consult-jj-bookmark--stack-first (consult-jj--bookmark-candidates bookmarks) root))

(consult-jj--register-candidate-session-adapter
 'bookmark
 #'consult-jj--collect-session-bookmarks
 #'consult-jj--present-session-bookmarks)

(defun consult-jj-read-bookmark (bookmarks &optional prompt default)
  "Read and return one structured bookmark from BOOKMARKS, or nil.
PROMPT defaults to `Jujutsu bookmarks: '.  DEFAULT, when non-nil, is the
bookmark offered as the default candidate."
  (consult-jj--read-bookmark bookmarks prompt nil default))

(defun consult-jj-bookmark--narrow-p (candidate)
  "Return non-nil if CANDIDATE matches the active narrowing key."
  (let ((bookmark (get-text-property 0 'consult-jj-bookmark candidate)))
    (pcase consult--narrow
      (?l (null (consult-jj-bookmark-remote bookmark)))
      (?r (consult-jj-bookmark-remote bookmark))
      (?t (consult-jj-bookmark-trunk-p bookmark))
      (?c (consult-jj-bookmark-conflicted-p bookmark)))))

(defun consult-jj--read-bookmark
    (bookmarks prompt &optional live-root default remote)
  "Read one of BOOKMARKS using PROMPT, or return nil.
With LIVE-ROOT, refresh the list there.  With REMOTE, only include bookmarks
from that remote when refreshing.
DEFAULT, when non-nil, is the bookmark offered as the default candidate."
  (when-let* ((candidates (consult-jj--present-session-bookmarks
                           bookmarks (or live-root default-directory))))
    (consult-jj-bookmark--prompt
     (if live-root
         (consult-jj--live-candidate-collection
          candidates live-root 'bookmark nil nil
          (when remote
            (lambda (fresh root)
              (consult-jj--present-session-bookmarks
               (seq-filter (lambda (bookmark)
                             (equal remote (consult-jj-bookmark-remote bookmark)))
                           fresh)
               root))))
       candidates)
     prompt
     :async-wrap #'consult-jj--async-wrap
     :narrow (and live-root
                  '(:keys ((?l . "Local") (?r . "Remote")
                           (?t . "Trunk") (?c . "Conflicted"))
                          :predicate consult-jj-bookmark--narrow-p))
     :require-match t
     :lookup (apply-partially #'consult--lookup-prop 'consult-jj-bookmark)
     :default (consult-jj-bookmark--default-candidate default candidates))))

(defun consult-jj-read-bookmark-name (bookmarks prompt require-match &optional initial)
  "Read a local bookmark name from BOOKMARKS with PROMPT and editable INITIAL.
When REQUIRE-MATCH is nil, also accept a new name.  Return plain text."
  (substring-no-properties
   (consult-jj-bookmark--prompt
    (consult-jj-bookmark--stack-first
     (mapcar #'consult-jj--bookmark-candidate bookmarks) default-directory)
    prompt
    :require-match require-match :initial initial)))

(defun consult-jj-bookmark--choose-name (attached root prompt &optional allow-new initial)
  "Choose among ATTACHED names with PROMPT, or browse local bookmarks in ROOT.
ALLOW-NEW permits a new name with INITIAL input in the fallback prompt."
  (let ((default-directory root))
    (pcase attached
      ('nil (let ((locals (consult-jj-bookmark--collect-local root)))
              (unless (or locals allow-new) (user-error "No local bookmarks found"))
              (consult-jj-read-bookmark-name locals prompt (not allow-new) initial)))
      (`(,only) (consult-jj-bookmark-name only))
      (_ (consult-jj-read-bookmark-name attached prompt t)))))

(defun consult-jj-bookmark--local-target-names (targets root prompt)
  "Resolve bookmark or commit TARGETS to distinct local names in ROOT.
Use PROMPT when a commit's bookmark must be selected."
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
