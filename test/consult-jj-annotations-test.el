;;; consult-jj-annotations-test.el --- Native completion annotations -*- lexical-binding: t; -*-

(require 'ert)
(require 'consult-jj)

(ert-deftest consult-jj-annotations-revision-sources ()
  (let* ((consult-jj-commit-two-line-mode nil)
         (consult-jj-annotation-separator " | ")
         (commit (consult-jj-commit-create :short-change-id "yx" :description "Title"
                                           :author-name "Ada"))
         (bookmark (consult-jj-bookmark-create :name "main" :target-commit commit))
         (tag (consult-jj-tag-create :revision "v1" :target-commit commit))
         (sources (vector consult-jj-revision-source-bookmark
                          consult-jj-revision-source-tag
                          consult-jj-revision-source-commit))
         (consult--annotate-align-width 0))
    (cl-loop for source across sources
             for index from 0
             for item in (list (consult-jj--bookmark-candidate bookmark)
                               (car (consult-jj-tag-candidates (list tag)))
                               (consult-jj--commit-candidate commit 0))
             for expected in '("yx | Title" "yx | Title" "yx | Ada")
             for candidate = (car (consult--multi-format index source (list item)))
             do (should (equal (funcall (plist-get source :annotate) item) expected))
             (let ((annotation (consult--multi-annotate sources candidate)))
               (should (get-text-property 0 'display annotation))
               (should (equal (string-trim annotation) expected)))
             (let ((consult-jj-annotations nil))
               (should-not (consult--multi-annotate sources candidate))))))

(ert-deftest consult-jj-annotations-two-line-and-file-history ()
  (let* ((consult-jj-commit-two-line-mode t)
         (commit (consult-jj-commit-create :short-change-id "yx" :description "Title"
                                           :author-name "Ada" :tags '("v1")))
         (consult-jj-commit-annotations
          '(consult-jj-annotate-commit-author consult-jj-annotate-commit-change-identity
                                              consult-jj-annotate-commit-tags))
         (consult-jj-annotation-separator " / ")
         (annotate (consult-jj-annotator 'consult-jj-commit consult-jj-commit-annotations))
         (candidate (consult-jj--commit-candidate commit 0))
         (history (car (consult-jj-file-history--candidates (list commit) "file"))))
    (should (equal (get-text-property 0 'display candidate) "yx / Ada / v1\nTitle"))
    (should-not (funcall annotate candidate))
    (should (equal (string-trim (funcall annotate history)) "Ada / yx / v1"))
    (let ((consult-jj-annotations nil))
      (should (equal (get-text-property 0 'display (consult-jj--commit-candidate commit 0))
                     "yx\nTitle")))))

(ert-deftest consult-jj-annotations-file-hunk-conflict-workspace-remote ()
  (let ((file (consult-jj-conflicted-file-create :sides 2 :blocks '(block)))
        (consult-jj-annotation-separator " | "))
    (cl-flet ((check (property object fields expected)
                (let* ((candidate (propertize "row" property object))
                       (annotate (consult-jj-annotator property fields)))
                  (should (equal (string-trim (funcall annotate candidate)) expected))
                  (should-not (funcall annotate "missing")))))
      (check 'consult-jj-modified-file
             (consult-jj-modified-file-create :conflicted-p t :added 2 :removed 1)
             consult-jj-file-annotations "conflicted | +2 -1")
      (dolist (case '((added "New File | +0 -0")
                      (removed "Removed File | +0 -0")
                      (deleted "Removed File | +0 -0")
                      (modified "+0 -0")))
        (check 'consult-jj-modified-file
               (consult-jj-modified-file-create :status (car case) :added 0 :removed 0)
               consult-jj-file-annotations (cadr case)))
      (check 'consult-jj-hunk (consult-jj-hunk-create :added 1)
             consult-jj-hunk-annotations "+1 -0")
      (check 'consult-jj-conflicted-file file consult-jj-conflicted-file-annotations
             "Unresolved | 1 of 1 unresolved | 2-sided")
      (check 'consult-jj-conflicted-hunk
             (consult-jj-conflicted-hunk-create :file file :ordinal 1)
             consult-jj-conflicted-hunk-annotations "Unresolved | 1 of 1")
      (check 'consult-jj-workspace (consult-jj-workspace-create :error-state :unrecorded)
             consult-jj-workspace-annotations "root unrecorded")
      (check 'consult-jj-git-remote
             (consult-jj-git-remote-create :fetch-url "fetch" :push-url "push")
             consult-jj-remote-annotations "fetch | push → push"))))

(ert-deftest consult-jj-annotations-bookmark-distances-are-opt-in ()
  (let ((calls 0))
    (cl-letf (((symbol-function 'consult-jj-jj-run) (lambda (&rest _) ""))
              ((symbol-function 'consult-jj-jj-collect-bookmark-working-copy-distances)
               (lambda (&rest _) (cl-incf calls))))
      (consult-jj-bookmark-collect default-directory)
      (let ((consult-jj-bookmark-annotations
             '(consult-jj-annotate-bookmark-working-copy-distance)))
        (let ((consult-jj-annotations nil))
          (consult-jj-bookmark-collect default-directory))
        (consult-jj-collect-bookmarks default-directory)
        (should (zerop calls))
        (consult-jj-bookmark-collect default-directory)
        (should (= calls 1))))))

(ert-deftest consult-jj-annotations-reader-metadata ()
  (let* ((commit (consult-jj-commit-create :short-change-id "yx" :description "Title"))
         (item (consult-jj--bookmark-candidate
                (consult-jj-bookmark-create :name "main" :target-commit commit))))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (let* ((metadata (completion-metadata "" table nil))
                        (affix (completion-metadata-get metadata 'affixation-function)))
                   (if consult-jj-bookmark-annotations
                       (let ((suffix (caddar (funcall affix (all-completions "" table)))))
                         (should (equal (string-trim suffix) "yx  Title"))
                         (should (get-text-property 0 'display suffix)))
                     (should-not affix)))
                 item)))
      (consult-jj-bookmark--prompt (list item) nil)
      (let ((consult-jj-bookmark-annotations nil))
        (consult-jj-bookmark--prompt (list item) nil)))))

;;; consult-jj-annotations-test.el ends here
