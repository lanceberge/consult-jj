;;; consult-jj-jj-test.el --- Tests for Jujutsu collection -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for collecting hunks from the Jujutsu working-copy commit.

;;; Code:

(require 'ert)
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

(provide 'consult-jj-jj-test)
;;; consult-jj-jj-test.el ends here
