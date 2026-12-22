;;; consult-jj-jj-test.el --- Tests for Jujutsu collection -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for collecting hunks from the Jujutsu working-copy commit.

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'consult-jj-jj)
(require 'consult-jj-diff)

(ert-deftest consult-jj-backend-loads-without-readers ()
  "Check dependencies in a fresh Emacs, before the test suite loads Consult."
  (let ((directory (file-name-directory (locate-library "consult-jj-core"))))
    (with-temp-buffer
      (let ((status
             (call-process
              (expand-file-name invocation-name invocation-directory)
              nil t nil "-Q" "--batch" "-L" directory
              "-l" "consult-jj-core"
              "--eval" "(when (featurep 'consult-jj-jj) (error \"Core loaded jj\"))"
              "-l" "consult-jj-jj"
              "--eval" "(dolist (feature '(consult consult-jj consult-jj-bookmark
                                           consult-jj-diff consult-jj-log consult-jj-ui))
                          (when (featurep feature) (error \"Loaded %s\" feature)))")))
        (unless (equal status 0) (ert-fail (buffer-string)))))))

(ert-deftest consult-jj-collect-hunks-uses-current-revision ()
  (let ((diff "diff --git a/file.txt b/file.txt
index 1111111..2222222 100644
--- a/file.txt
+++ b/file.txt
@@ -1 +1 @@
-before
+after
")
        (metadata (concat "{\"commit_id\":\"abc\",\"change_id\":\"def\",\"conflicts\":[],"
                          "\"files\":[{\"path\":\"file.txt\",\"status\":\"modified\"}]}"))
        calls)
    (cl-letf (((symbol-function 'consult-jj-jj-run)
               (lambda (root &rest args)
                 (push (cons root args) calls)
                 (concat metadata "\0" diff))))
      (let ((hunk (car (consult-jj-collect-hunks "/repo/"))))
        (should (equal calls
                       (list (list "/repo/" "log" "--no-graph" "--revision" "@"
                                   "--template" consult-jj-diff-data--batch-template))))
        (should (consult-jj-hunk-p hunk))
        (should (equal (consult-jj-hunk-new-path hunk) "file.txt"))
        (should (equal (consult-jj-hunk-source-rev hunk) "@"))))))

(ert-deftest consult-jj-collect-commits-classifies-authorship-after-rewrite ()
  (skip-unless (executable-find consult-jj-jj-executable))
  (ert-with-temp-directory directory
    (with-environment-variables (("JJ_CONFIG" null-device)
                                 ("JJ_USER" "Test")
                                 ("JJ_EMAIL" "test@example.org"))
      (consult-jj-jj-run directory "git" "init")
      (consult-jj-jj-run directory "metaedit" "--author" "Other <other@example.org>")
      (consult-jj-jj-run directory "describe" "-m" "Rewritten by Test")
      (consult-jj-jj-run directory "new" "-m" "Authored by Test")
      (pcase-let ((`(,mine ,other) (consult-jj-collect-commits directory "@ | @-")))
        (should (equal (consult-jj-commit-author-email mine) "test@example.org"))
        (should (consult-jj-commit-mine-p mine))
        (should (equal (consult-jj-commit-author-email other) "other@example.org"))
        (should-not (consult-jj-commit-mine-p other))))))

(ert-deftest consult-jj-collect-bookmarks-classifies-target-authorship ()
  (skip-unless (executable-find consult-jj-jj-executable))
  (ert-with-temp-directory directory
    (let ((remote (expand-file-name "remote/" directory))
          (local (expand-file-name "local/" directory)))
      (with-environment-variables (("JJ_CONFIG" null-device)
                                   ("JJ_USER" "Test")
                                   ("JJ_EMAIL" "test@example.org"))
        (cl-flet ((jj (root &rest args) (apply #'consult-jj-jj-run root args)))
          (jj directory "git" "init" "--colocate" remote)
          (jj remote "metaedit" "--author" "Test <other@example.org>" "-m" "Other author")
          (jj remote "bookmark" "create" "topic" "conflicted" "absent")
          (jj directory "git" "clone" "--no-colocate" remote local)
          (jj local "bookmark" "track" "topic@origin" "conflicted@origin" "absent@origin")
          (jj local "new" "topic@origin" "-m" "Local target")
          (jj local "bookmark" "move" "topic" "conflicted" "--to" "@")
          (jj local "bookmark" "delete" "absent")
          (jj remote "new" "-m" "Remote target")
          (jj remote "bookmark" "move" "conflicted" "--to" "@")
          (jj local "git" "fetch"))
        (let ((bookmarks (consult-jj-collect-bookmarks local)))
          (pcase-dolist (`(,revision ,mine ,conflicted ,absent)
                         '(("topic" t nil nil)
                           ("topic@origin" nil nil nil)
                           ("conflicted" nil t nil)
                           ("conflicted@origin" t nil nil)
                           ("absent" nil nil t)))
            (let ((bookmark (cl-find revision bookmarks :test #'equal
                                     :key #'consult-jj-bookmark-revision)))
              (should bookmark)
              (should (eq mine (consult-jj-bookmark-mine-p bookmark)))
              (should (eq conflicted (consult-jj-bookmark-conflicted-p bookmark)))
              (should (eq absent (consult-jj-bookmark-absent-p bookmark))))))))))

(provide 'consult-jj-jj-test)
;;; consult-jj-jj-test.el ends here
