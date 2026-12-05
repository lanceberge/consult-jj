;;; -*- lexical-binding: t -*-

(require 'ert)
(require 'ert-x)
(require 'consult-jj)

(ert-deftest consult-jj-modified-files-narrows-to-conflicts ()
  (let ((files (list (consult-jj-modified-file-create :after-path "one")
                     (consult-jj-modified-file-create :after-path "two"
                                                      :conflicted-p t)))
        (consult-async-split-style 'perl)
        (consult-jj-modified-files-preview-style 'none))
    (cl-letf (((symbol-function 'consult-jj--root) (lambda () default-directory))
              ((symbol-function 'consult-jj-collect-modified-files)
               (lambda (_root) files)))
      (cl-flet ((prompt-state-after (keys &optional command)
                  (catch 'state
                    (minibuffer-with-setup-hook
                        (lambda ()
                          (add-hook
                           'pre-command-hook
                           (lambda ()
                             (when (eq this-command 'move-end-of-line)
                               (throw 'state
                                      (list (minibuffer-contents-no-properties)
                                            (all-completions "" minibuffer-completion-table
                                                             minibuffer-completion-predicate)))))
                           nil t))
                      (ert-simulate-keys (kbd keys)
                        (funcall (or command #'consult-jj-modified-files)))))))
        (should (equal (prompt-state-after "C-e") '("" ("one" "two"))))
        (should (equal (prompt-state-after "c SPC C-e") '("" ("two"))))
        (should (equal (prompt-state-after "c SPC DEL C-e") '("" ("one" "two"))))
        (should (equal (prompt-state-after "C-e" #'consult-jj-conflicted-files)
                       '("" ("two"))))))))

(ert-deftest consult-jj-commit-squash-expands-destination ()
  (let* ((tip (consult-jj-commit-create :commit-id "tip" :description "tip"))
         (old (consult-jj-commit-create :commit-id "old" :description "older"))
         (consult-jj-log-revsets '("all()"))
         tiers
         (consult-jj-log-function
          (lambda (_root tier)
            (push tier tiers)
            (if (eq tier 'default) (list tip) (list tip old))))
         (consult-jj-log-preview-style 'none)
         (consult-jj-commit-modified-hook nil)
         destination)
    (cl-letf (((symbol-function 'consult-jj-jj--resolve-single-revision)
               (lambda (revision &rest _) revision))
              ((symbol-function 'consult-jj-jj--commit-squash)
               (lambda (_source dest &rest _) (setq destination dest))))
      (ert-simulate-keys (kbd "M-+ M-- M-+ o l d TAB RET")
        (consult-jj-commit-squash tip nil 'destination default-directory))
      (should (equal (nreverse tiers) '(default "all()" default "all()")))
      (should (equal destination "old")))))

(ert-deftest consult-jj-commit-squash-reuses-destination-after-rewrite ()
  (skip-unless (executable-find consult-jj-jj-executable))
  (ert-with-temp-directory root
    (let ((default-directory root)
          (consult-jj-commit-modified-hook nil))
      (with-environment-variables (("JJ_CONFIG" null-device)
                                   ("JJ_USER" "Test")
                                   ("JJ_EMAIL" "test@example.org"))
        (consult-jj-jj--run root "git" "init")
        (consult-jj-jj--run root "bookmark" "create" "dest")
        (let ((destination (consult-jj-jj--resolve-single-revision "dest" root)))
          (consult-jj-jj--run root "new")
          (with-temp-file "first" (insert "one\n"))
          (consult-jj-jj--run root "new")
          (with-temp-file "second" (insert "two\n"))

          ;; Reuse the destination selected before the first squash.
          (consult-jj-commit-squash "@-" destination 'destination root)
          (consult-jj-commit-squash "@" destination 'destination root)
          (should (equal (consult-jj-jj--run root "file" "list" "-r" "dest")
                         "first\nsecond\n")))))))

(ert-deftest consult-jj-timemachine-preview-keeps-source-position ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "first\nsecond\nthird")
      (narrow-to-region (line-beginning-position 0) (point-max))
      (move-to-column 3)
      (let* ((entry (consult-jj-file-history-entry-create
                     :commit "rev" :file "file.txt"))
             (state (consult-jj-log--file-preview-state default-directory)))
        (unwind-protect
            (pcase-dolist (`(,contents ,line ,column)
                           '(("one\ntwo\nthree" 3 3)
                             ("one\nx" 2 1)
                             ("one\ntwo\nthree" 3 3)))
              (cl-letf (((symbol-function 'consult-jj-jj--run)
                         (lambda (&rest _) contents)))
                (funcall state 'preview entry))
              (with-current-buffer (window-buffer)
                (should (= (line-number-at-pos) line))
                (should (= (current-column) column))))
          (funcall state 'preview nil)
          (funcall state 'exit nil)
          (funcall state 'return nil))))))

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

(ert-deftest consult-jj-read-revision-expands-commit-source ()
  (let* ((old (consult-jj-commit-create :commit-id "old" :description "older"))
         (consult-jj-revision-sources
          '((:name "Bookmark" :narrow ?b :items ("main"))
            consult-jj-revision-source-commit))
         (consult-jj-log-revsets '(default "all()"))
         (consult-jj-log-function (lambda (_root tier)
                                    (when (equal tier "all()") (list old))))
         (consult-preview-key nil))
    (should (eq old (ert-simulate-keys (kbd "c SPC M-+ TAB M-v RET")
                      (consult-jj-read-revision nil default-directory))))))
