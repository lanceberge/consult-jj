;;; consult-jj-gh-pr.el --- GitHub pull requests from jj bookmarks -*- lexical-binding: t; -*-

;; URL: https://github.com/lanceberge/consult-jj
;; Package-Requires: ((emacs "29.4") (consult-jj "0.1.0") (consult-gh "3.0"))
;; Keywords: vc, tools
;; Version: 0.1.0

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Use a Jujutsu bookmark as the head branch for consult-gh PR commands.

;;; Code:

(require 'cl-lib)
(require 'consult)
(require 'consult-gh)
(require 'json)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'consult-jj-core)
(require 'consult-jj-git)
(require 'consult-jj-queries)
(require 'consult-jj-revision)

;; TODO consider just using `gh' or `glab' instead of the `consult-gh' dependency
(defgroup consult-jj-gh-pr nil
  "GitHub pull requests from Jujutsu bookmarks."
  :group 'consult-jj)

(defcustom consult-jj-gh-pr-latest-bookmark-function
  #'consult-jj-gh-pr--latest-bookmarks
  "Function called with the workspace root to find candidate head branches.
Return a list of local bookmark names, or nil to read a GitHub branch.
The default prefers bookmarks on @, then bookmarks on any parent of @."
  :type 'function)

(defcustom consult-jj-gh-pr-title-function nil
  "Optional function to suggest a title for a new pull request.
It receives the workspace root and selected head branch, and returns a
title string or nil.  With nil, leave the title to `consult-gh'."
  :type '(choice (const :tag "Let consult-gh handle the title" nil)
                 (const :tag "First line of the oldest commit up to @-"
                        consult-jj-gh-pr-title-function-use-commit-message)
                 function))

(define-obsolete-variable-alias 'consult-jj-pr-create-destination-branch-function
  'consult-jj-gh-pr-create-destination-branch-function "2026-12-20")

(defcustom consult-jj-gh-pr-create-destination-branch-function nil
  "Optional function to choose the destination branch for a new pull request.
It receives the workspace root and selected head branch.  Return a branch
name or nil to let `consult-gh' prompt.  A prefix argument always prompts."
  :type '(choice (const :tag "Prompt for the destination branch" nil)
                 (function-item :tag "Use the trunk bookmark"
                                consult-jj-gh-pr-create-destination-branch-use-trunk)
                 function))

(defun consult-jj-gh-pr-create-destination-branch-use-trunk (root _head-branch)
  "Return the branch name for Jujutsu's `trunk()' in ROOT.
On a commit with several bookmark names, prefer the bookmark named
directly by the trunk alias or a unique main, master, or trunk bookmark.
Return nil when no single destination can be identified."
  (ignore-error user-error
    (let* ((commit (consult-jj-query-commit root "exactly(trunk(), 1)"))
           (refs (append (consult-jj-commit-local-refs commit)
                         (consult-jj-commit-remote-refs commit)))
           (names (seq-uniq (mapcar #'consult-jj-bookmark-name refs))))
      (if (length< names 2)
          (car names)
        (let* ((alias (string-trim
                       (consult-jj-jj-run root "config" "get" "revset-aliases.'trunk()'")))
               (ref (cl-find alias refs :key #'consult-jj-bookmark-revision :test #'equal)))
          (if ref
              (consult-jj-bookmark-name ref)
            (pcase (seq-intersection names '("main" "master" "trunk"))
              (`(,only) only))))))))

(define-obsolete-function-alias 'consult-jj-pr-create-destination-branch-use-trunk
  'consult-jj-gh-pr-create-destination-branch-use-trunk "2026-12-20")

(defun consult-jj-gh-pr-title-function-use-commit-message (root _branch)
  "Return the first description line from the oldest commit in trunk()..@-.
Run jj in ROOT.  Return nil when no title is available."
  (when-let* ((output (condition-case nil
                          (consult-jj-jj-run
                           root "--ignore-working-copy" "log" "--quiet" "--no-graph"
                           "-r" "roots(trunk()..@-)" "-n" "1" "-T" "description.first_line()")
                        (user-error nil)))
              (title (string-trim output))
              ((not (string-empty-p title))))
    title))

(define-obsolete-function-alias 'consult-jj-gh-title-function-use-commit-message
  'consult-jj-gh-pr-title-function-use-commit-message "2026-12-20")

(defun consult-jj-gh-pr--latest-bookmarks (root)
  "Return bookmarks on @ in ROOT, falling back to those on its parents."
  (let ((commits (consult-jj-collect-commits root "@ | @-")))
    (or (when-let* ((current (seq-find #'consult-jj-commit-current-p commits)))
          (consult-jj-commit-bookmarks current))
        (seq-mapcat #'consult-jj-commit-bookmarks
                    (seq-filter #'consult-jj-commit-parent-p commits)))))

(defun consult-jj-gh-pr--read-head-bookmark (root names)
  "Read one of the configured local head NAMES in ROOT."
  (let* ((locals (consult-jj-bookmark-collect-local root))
         (bookmarks
          (mapcar (lambda (name)
                    (or (cl-find name locals :key #'consult-jj-bookmark-name :test #'equal)
                        (consult-jj-bookmark-create :name name :revision name)))
                  names)))
    (consult-jj-read-bookmark-name bookmarks "Head bookmark: " t)))

(defun consult-jj-gh-pr--read-head (root prompt &optional bookmark)
  "Return the GitHub repository and head branch for ROOT.
Use BOOKMARK when supplied.  Otherwise, when PROMPT is non-nil,
read the branch directly from GitHub."
  (let* ((default-directory root)
         (repo (or (pcase (consult-jj-gh-pr--gh "repo" "view" "--json" "nameWithOwner"
                                                "--jq" ".nameWithOwner")
                     (`(0 ,name) (unless (string-empty-p name) name)))
                   (when-let* ((choice (consult-gh-search-repos
                                        nil t "Select GitHub head repository: ")))
                     (get-text-property 0 :repo choice))
                   (user-error "No GitHub head repository selected")))
         (bookmarks (cond (bookmark (list bookmark))
                          ((not prompt)
                           (seq-uniq (funcall consult-jj-gh-pr-latest-bookmark-function root)))))
         (branch (pcase bookmarks
                   ('nil (consult-jj-gh-pr--read-branch repo))
                   (`(,only) only)
                   (_ (consult-jj-gh-pr--read-head-bookmark root bookmarks)))))
    (when (string-empty-p (or branch ""))
      (user-error "No head branch selected"))
    (list repo (substring-no-properties branch))))

(defun consult-jj-gh-pr--read-branch (repo)
  "Read an existing GitHub branch from REPO."
  (pcase (consult-jj-gh-pr--gh "api" (format "repos/%s/branches" repo)
                              "--paginate" "--jq" ".[].name")
    (`(0 ,output)
     (when-let* ((branches (split-string output "\n" t)))
       (consult--read branches :prompt "Head branch: " :require-match t
                      :category 'consult-gh-branches :sort t)))
    (`(,_ ,message) (user-error "Could not list branches for %s: %s" repo message))))

(defun consult-jj-gh-pr--gh (&rest args)
  "Run gh with ARGS and return its exit status and trimmed output."
  (with-temp-buffer
    (let ((status (condition-case nil
                      (apply #'call-process "gh" nil t nil args)
                    (file-missing (user-error "GitHub CLI (gh) is not installed")))))
      (list status (string-trim (buffer-string))))))

(defun consult-jj-gh-pr--root ()
  "Return the root of the current Jujutsu workspace."
  (or (locate-dominating-file default-directory ".jj")
      (user-error "Not in a Jujutsu workspace")))

(defconst consult-jj-gh-pr--query
  "query($owner: String!, $repo: String!, $ref: String!,
         $states: [PullRequestState!], $endCursor: String) {
     repository(owner: $owner, name: $repo) {
       ref(qualifiedName: $ref) {
         associatedPullRequests(states: $states, first: 100, after: $endCursor) {
           nodes { number title url state isDraft baseRefName repository { nameWithOwner } }
           pageInfo { hasNextPage endCursor }
         }
       }
     }
   }"
  "Query PRs by state, head repository, and head branch.")

(defun consult-jj-gh-pr--candidate (pr)
  "Make a `consult-gh' pull request candidate from GitHub record PR."
  (let ((base (map-nested-elt pr '(repository nameWithOwner)))
        (number (number-to-string (alist-get 'number pr))))
    (propertize (format "%s#%s  %s  (into %s)" base number
                        (alist-get 'title pr) (alist-get 'baseRefName pr))
                :repo base :baserepo base :number number :state (alist-get 'state pr) :type "pr"
                :url (alist-get 'url pr) :draft (eq t (alist-get 'isDraft pr)))))

(defun consult-jj-gh-pr--read-pr (state prompt)
  "Select a PR in STATE for the detected head.
With nil STATE, consider pull requests in any state.
When PROMPT is non-nil, read the head branch from GitHub."
  (pcase-let* ((default-directory (consult-jj-gh-pr--root))
               (`(,repo ,branch) (consult-jj-gh-pr--read-head default-directory prompt))
               (`(,owner ,name) (split-string repo "/"))
               (`(,status ,output)
                (apply #'consult-jj-gh-pr--gh "api" "graphql" "--paginate" "--slurp"
                       "-f" (concat "query=" consult-jj-gh-pr--query)
                       "-f" (concat "owner=" owner) "-f" (concat "repo=" name)
                       "-f" (concat "ref=refs/heads/" branch)
                       (when state (list "-F" (concat "states[]=" state))))))
    (unless (equal status 0)
      (user-error "Could not list pull requests for %s:%s: %s"
                  repo branch output))
    (let* ((pages (json-parse-string output :object-type 'alist :array-type 'list
                                     :null-object nil))
           (prs (cl-loop for page in pages
                         append (map-nested-elt
                                 page '(data repository ref associatedPullRequests nodes)))))
      (pcase (mapcar #'consult-jj-gh-pr--candidate prs)
        ('nil (user-error "No %spull request from %s:%s"
                          (if state (concat (downcase state) " ") "") repo branch))
        (`(,only) only)
        (choices (or (consult--read choices :prompt (if state (format "%s pull request: " (capitalize state))
                                                      "Pull request: ")
                                    :require-match t
                                    :lookup #'consult--lookup-member)
                     (user-error "No pull request selected")))))))

;;;###autoload
(defun consult-jj-gh-pr-create (&optional target)
  "Create a GitHub pull request from the selected head branch.
For a commit TARGET, run `consult-jj-git-push' and use its bookmark.
Otherwise use `consult-jj-gh-pr-latest-bookmark-function' to find a bookmark
or choose among several.  With no bookmark, choose a GitHub branch.
Use `consult-jj-gh-pr-create-destination-branch-function' to choose the
destination branch.  With a prefix argument, choose both branches.
`consult-jj-gh-pr-title-function' can supply the title."
  (interactive "P")
  (let* ((default-directory (consult-jj-gh-pr--root))
         (commit (and (consult-jj-commit-p target) target))
         (prompt (unless commit target))
         (bookmark (when commit (consult-jj-git-push commit))))
    (when (or (not commit) bookmark)
      (pcase-let* ((`(,repo ,branch) (consult-jj-gh-pr--read-head default-directory prompt bookmark))
                   (title (when consult-jj-gh-pr-title-function
                            (funcall consult-jj-gh-pr-title-function default-directory branch)))
                   (destination (when (and (not prompt) consult-jj-gh-pr-create-destination-branch-function)
                                  (funcall consult-jj-gh-pr-create-destination-branch-function
                                           default-directory branch))))
        (consult-gh-pr-create repo title nil destination repo branch)))))

;;;###autoload
(defun consult-jj-gh-pr-open-externally (&optional prompt)
  "Open a pull request for the selected head branch in the browser.
Choose a pull request when several match.  Select the head branch as in
`consult-jj-gh-pr-create'.  With PROMPT or a prefix, choose a GitHub branch.
`consult-gh-browse-url-func' controls how the URL is opened."
  (interactive "P")
  (let ((pr (consult-jj-gh-pr--read-pr nil prompt)))
    ;; The browser command prefers a consult-gh URL at point to the supplied PR.
    (with-temp-buffer
      (consult-gh-topics-open-in-browser pr))))

;;;###autoload
(defun consult-jj-gh-pr-edit (&optional prompt)
  "Edit an open pull request for the selected head branch.
Choose a pull request when several match.  Select the head branch as in
`consult-jj-gh-pr-create'.  With PROMPT or a prefix, choose a GitHub branch."
  (interactive "P")
  (let ((pr (consult-jj-gh-pr--read-pr "OPEN" prompt)))
    ;; consult-gh edits the displayed PR when invoked in a PR view buffer.
    (if (bound-and-true-p consult-gh-pr-view-mode)
        (with-temp-buffer (consult-gh-pr-edit pr))
      (consult-gh-pr-edit pr))))

;;;###autoload
(defun consult-jj-gh-pr-close (&optional prompt)
  "Close an open pull request for the selected head branch.
Select the head branch as in `consult-jj-gh-pr-create'.
With PROMPT or a prefix, choose a GitHub branch."
  (interactive "P")
  (let ((pr (consult-jj-gh-pr--read-pr "OPEN" prompt)))
    (consult-gh-pr-close pr)))

;;;###autoload
(defun consult-jj-gh-pr-reopen (&optional prompt)
  "Reopen a closed pull request for the selected head branch.
Select the head branch as in `consult-jj-gh-pr-create'.
With PROMPT or a prefix, choose a GitHub branch."
  (interactive "P")
  (let ((pr (consult-jj-gh-pr--read-pr "CLOSED" prompt)))
    (consult-gh-pr-reopen pr)))

;;;###autoload
(defun consult-jj-gh-pr-mark-ready (&optional prompt)
  "Mark an open pull request for the selected head branch ready for review.
Select the head branch as in `consult-jj-gh-pr-create'.
With PROMPT or a prefix, choose a GitHub branch."
  (interactive "P")
  (consult-gh-pr-mark-ready (consult-jj-gh-pr--read-pr "OPEN" prompt)))

;;;###autoload
(define-obsolete-function-alias 'consult-jj-pr-mark-ready
  'consult-jj-gh-pr-mark-ready "2026-12-20")

;;;###autoload
(defun consult-jj-gh-pr-mark-draft (&optional prompt)
  "Mark an open pull request for the selected head branch as a draft.
Select the head branch as in `consult-jj-gh-pr-create'.
With PROMPT or a prefix, choose a GitHub branch."
  (interactive "P")
  (consult-gh-pr-mark-draft (consult-jj-gh-pr--read-pr "OPEN" prompt)))

;;;###autoload
(define-obsolete-function-alias 'consult-jj-pr-mark-draft
  'consult-jj-gh-pr-mark-draft "2026-12-20")

;;;###autoload
(defun consult-jj-gh-pr-toggle-draft (&optional prompt)
  "Toggle draft status for an open pull request on the selected head branch.
Select the head branch as in `consult-jj-gh-pr-create'.
With PROMPT or a prefix, choose a GitHub branch."
  (interactive "P")
  (let ((pr (consult-jj-gh-pr--read-pr "OPEN" prompt)))
    (if (get-text-property 0 :draft pr)
        (consult-gh-pr-mark-ready pr)
      (consult-gh-pr-mark-draft pr))))

;;;###autoload
(define-obsolete-function-alias 'consult-jj-pr-toggle-draft
  'consult-jj-gh-pr-toggle-draft "2026-12-20")

(consult-jj-register-commit-action "P" #'consult-jj-gh-pr-create)

(provide 'consult-jj-gh-pr)
;;; consult-jj-gh-pr.el ends here
