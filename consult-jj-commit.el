;;; consult-jj-commit.el --- Commit model for consult-jj -*- lexical-binding: t; -*-

;; Author: Lance Bergeron
;; Keywords: vc, tools, convenience
;; Package-Requires: ((emacs "28.1"))

;;; Commentary:

;; Establish a struct for jj commits.

;;; Code:

(require 'cl-lib)

(cl-defstruct (consult-jj-commit
               (:constructor consult-jj-commit-create)
               (:copier nil))
  "One Jujutsu commit candidate.

CHANGE-ID and COMMIT-ID are full identifiers.  DESCRIPTION is retained
verbatim, including multiple lines.  AUTHOR-NAME, AUTHOR-EMAIL, and TIMESTAMP
describe authorship.  BOOKMARKS is a list of local bookmark names.  CURRENT-P
is non-nil for `@', and PARENT-P is non-nil for commits in `@-'.

SHORT-CHANGE-ID, CHANGE-ID-UNIQUE, CHANGE-ID-REMAINDER, SHORT-COMMIT-ID, and
CHANGE-OFFSET retain Jujutsu-formatted identity.  REMOTE-BOOKMARKS and TAGS
contain Jujutsu's non-redundant formatted reference names.  REMOTE-REFS
contains the structured remote bookmarks pointing to this commit, including
synchronized bookmarks.  LOCAL-REFS holds their local counterparts when
the collector supplies structured local bookmark targets.
WORKING-COPY-WORKSPACES names every workspace at this commit.  DIVERGENT-P,
IMMUTABLE-P, EMPTY-P, and CONFLICTED-P retain commit state.
GRAPH-PREFIX is ready-to-display compact Jujutsu topology, or nil.
TWO-LINE-GRAPH-PREFIX and TWO-LINE-GRAPH-CONTINUATION retain the opaque graph
rows used by the optional two-line commit presentation."
  change-id
  commit-id
  description
  author-name
  author-email
  timestamp
  bookmarks
  current-p
  parent-p
  short-change-id
  change-id-unique
  change-id-remainder
  short-commit-id
  change-offset
  remote-bookmarks
  tags
  working-copy-workspaces
  divergent-p
  immutable-p
  empty-p
  conflicted-p
  graph-prefix
  two-line-graph-prefix
  two-line-graph-continuation
  remote-refs
  local-refs)

(defun consult-jj--commit-id (commit)
  "Return the exact commit ID represented by COMMIT.
COMMIT may be a structured Commit candidate or a raw revision string."
  (cond
   ((stringp commit) commit)
   ((consult-jj-commit-p commit)
    (let ((commit-id (consult-jj-commit-commit-id commit)))
      (if (stringp commit-id)
          commit-id
        (user-error "Commit does not carry a full commit ID: %S" commit))))
   (t (user-error "Unsupported commit: %S" commit))))

(provide 'consult-jj-commit)
;;; consult-jj-commit.el ends here
