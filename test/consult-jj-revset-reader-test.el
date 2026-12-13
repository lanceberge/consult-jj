;;; consult-jj-revset-reader-test.el --- Switching readers -*- lexical-binding: t; -*-

(require 'ert)
(require 'ert-x)
(require 'icomplete)
(require 'consult-jj)

(defun consult-jj-revset-reader-test--await-results ()
  "On C-e, wait until the expression has a selectable row."
  (when (eq this-command 'move-end-of-line)
    (let ((deadline (+ (float-time) 2)))
      (while (and (< (float-time) deadline)
                  (null (all-completions "" minibuffer-completion-table)))
        (accept-process-output nil 0.01)))))

(defun consult-jj-revset-reader-test--keys (keys read)
  "Run READ with Fido selection and KEYS."
  (let ((consult-jj-log-preview-style 'none)
        (consult-async-input-throttle 0)
        (consult-async-input-debounce 0.01)
        (consult-jj-revset-minibuffer-mode-hook
         (list (lambda () (add-hook 'post-command-hook
                                    #'consult-jj-revset-reader-test--await-results nil t))))
        (icomplete-mode t)
        (minibuffer-setup-hook minibuffer-setup-hook))
    ;; Fido normally disables its UI during ERT's keyboard macro.
    (add-hook 'minibuffer-setup-hook
              (lambda ()
                (let (executing-kbd-macro)
                  (icomplete-minibuffer-setup)
                  (icomplete--fido-mode-setup))))
    (ert-simulate-keys (kbd keys) (funcall read))))

(ert-deftest consult-jj-revset-selects-outside-the-squash-destination-list ()
  (skip-unless (executable-find consult-jj-jj-executable))
  (ert-with-temp-directory root
                           (consult-jj-jj-run root "git" "init")
                           (consult-jj-jj-run root "describe" "-m" "destination")
                           (consult-jj-jj-run root "new" "-m" "source")
                           (let* ((tip (car (consult-jj-collect-commits root "@")))
                                  (expected (consult-jj-jj-resolve-single-revision "@-" root))
                                  (consult-jj-commit-modified-hook nil))
                             (dolist (initial (list (list tip) nil))
                               (let ((consult-jj-log-function (lambda (_root _tier) initial))
                                     actual)
                                 (cl-letf (((symbol-function 'consult-jj-jj-commit-squash)
                                            (lambda (_source dest &rest _)
                                              (setq actual dest)
                                              (cons dest 0))))
                                   (consult-jj-revset-reader-test--keys
                                    "C-c C-r @ - C-e RET"
                                    (lambda () (consult-jj-commit-squash tip nil 'destination root))))
                                 (should (equal actual expected)))))))

(ert-deftest consult-jj-revset-chooses-a-rebase-destination-with-only-bookmarks ()
  (skip-unless (executable-find consult-jj-jj-executable))
  (ert-with-temp-directory root
                           (consult-jj-jj-run root "git" "init")
                           (consult-jj-jj-run root "new" "-m" "source")
                           (let ((consult-jj-revision-sources
                                  '((:name "Bookmarks" :category consult-jj-bookmark :items ("elsewhere"))))
                                 (consult-jj-commit-modified-hook nil)
                                 (expected (consult-jj-jj-resolve-single-revision "@-" root))
                                 actual)
                             (cl-letf (((symbol-function 'consult-jj-jj-rebase)
                                        (lambda (_source dest &rest _)
                                          (setq actual dest)
                                          (cons dest 0))))
                               (consult-jj-revset-reader-test--keys
                                "C-c C-r @ - C-e RET"
                                (lambda () (consult-jj-rebase-onto "@" nil root 'revision))))
                             (should (equal actual expected)))))

(ert-deftest consult-jj-revset-runs-the-standalone-revision-commit-action-once ()
  (skip-unless (executable-find consult-jj-jj-executable))
  (ert-with-temp-directory root
                           (consult-jj-jj-run root "git" "init")
                           (let* ((default-directory root)
                                  (project-find-functions (list (lambda (dir) (cons 'transient dir))))
                                  called
                                  (commit-source (list :name "My commits" :category 'consult-jj-commit
                                                       :items '("different commit")
                                                       :action (lambda (commit)
                                                                 (push (consult-jj-commit-commit-id commit) called))))
                                  (consult-jj-revision-sources (list commit-source))
                                  (expected (consult-jj-jj-resolve-single-revision "@" root)))
                             (consult-jj-revset-reader-test--keys "C-c C-r @ C-e RET" #'consult-jj-revision)
                             (should (equal called (list expected))))))

(ert-deftest consult-jj-revset-quit-restores-the-outer-commit-or-revision-selection ()
  (let* ((one (consult-jj-commit-create :description "target one" :bookmarks '("one") :commit-id "1"))
         (two (consult-jj-commit-create :description "target two" :bookmarks '("two") :commit-id "2"))
         (consult-jj-revision-sources
          '((:name "Bookmarks" :narrow ?b :category consult-jj-bookmark
                   :items ("target one" "target two"))))
         (readers (list (lambda () (consult-jj-read-commit (list one two)))
                        (lambda () (consult-jj-read-revision nil default-directory)))))
    (dolist (reader readers)
      (let* (states
             (pre-command-hook
              (cons (lambda ()
                      (when (and (= (minibuffer-depth) 1)
                                 (memq this-command '(consult-jj-choose-by-revset
                                                      icomplete-fido-ret)))
                        (push (list (minibuffer-contents-no-properties)
                                    consult--narrow
                                    (car (completion-all-sorted-completions))) states)))
                    pre-command-hook)))
        (consult-jj-revset-reader-test--keys "b SPC t C-s C-c C-r @ C-g RET" reader)
        (should (= (length states) 2))
        (should (equal (car states) (cadr states)))
        (pcase-let ((`(,input ,narrow ,selected) (car states)))
          (should (equal input "t"))
          (should (eq narrow ?b))
          (should (string-match-p "target two" selected)))))))

(ert-deftest consult-jj-choose-by-revset-requires-an-active-reader ()
  (with-temp-buffer
    (let ((minibuffer-setup-hook (list (lambda () (error "Unexpected picker")))))
      (should-error (call-interactively #'consult-jj-choose-by-revset) :type 'user-error))))

(ert-deftest consult-jj-revset-preserves-merge-finish-after-quitting ()
  (let ((consult-jj-revision-sources
         '((:name "Bookmarks" :category consult-jj-bookmark :items ("second"))))
        parents)
    (cl-letf (((symbol-function 'consult-jj-new-onto)
               (lambda (targets &rest _) (setq parents targets))))
      (consult-jj-revset-reader-test--keys
       "C-c C-r C-g M-RET"
       (lambda () (consult-jj-merge '("first") t default-directory))))
    (should (equal parents '("first" "second")))))

(ert-deftest consult-jj-revset-lets-the-log-visit-a-commit-beyond-its-tier ()
  (skip-unless (executable-find consult-jj-jj-executable))
  (ert-with-temp-directory root
                           (let* ((default-directory root)
                                  (project-find-functions (list (lambda (dir) (cons 'transient dir))))
                                  (consult-jj-log-revsets '("none()" "@-"))
                                  visited
                                  (consult-jj-log-visit-function (lambda (id) (push id visited))))
                             (consult-jj-jj-run root "git" "init")
                             (consult-jj-jj-run root "new" "-m" "tip")
                             (consult-jj-revset-reader-test--keys
                              "M-+ C-c C-r C-g M-- C-c C-r @ - C-e RET" #'consult-jj-log)
                             (should (equal visited (list (consult-jj-jj-resolve-single-revision "@-" root)))))))

(provide 'consult-jj-revset-reader-test)
;;; consult-jj-revset-reader-test.el ends here
