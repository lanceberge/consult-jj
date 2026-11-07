;;; -*- lexical-binding: t -*-

(require 'ert)
(require 'ert-x)
(require 'consult-jj)

(ert-deftest consult-jj-rebase-reads-destination-from-revision-sources ()
  (let* ((source (consult-jj-commit-create :commit-id "abc"))
         (destination (consult-jj-bookmark-create :revision "main"))
         (consult-jj-revision-sources '(consult-jj-revision-source-bookmark))
         (consult-jj-bookmark-function (lambda (_root) (list destination)))
         (completing-read-function
          (lambda (_prompt table predicate &rest _)
            (car (should (all-completions "main" table predicate))))))
    (cl-letf (((symbol-function 'consult-jj-new-onto)
               (lambda (&rest _) (ert-fail "Selecting a destination ran jj new"))))
      (should (equal (consult-jj--read-rebase-targets
                      source nil default-directory "Rebase destination: ")
                     (list source destination default-directory))))))

(ert-deftest consult-jj-revision-starts-with-empty-input ()
  (let ((consult-async-split-style 'perl)
        (consult-jj-revision-sources '((:name "Commit" :items ("topic")))))
    (cl-letf (((symbol-function 'consult-jj--root) (lambda () default-directory)))
      (should
       (equal ""
              (catch 'input
                (minibuffer-with-setup-hook
                    (lambda ()
                      (add-hook 'pre-command-hook
                                (lambda ()
                                  (throw 'input (minibuffer-contents-no-properties)))
                                nil t))
                  (ert-simulate-keys (kbd "C-e") (consult-jj-revision)))))))))
