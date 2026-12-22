;;; consult-jj-test.el --- Revision commands and picker tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'ert-x)
(require 'consult-jj)

(defvar embark-around-action-hooks)

(ert-deftest consult-jj-embark-optional-commit-actions ()
  "Honor registrations on either side of mode activation and user bindings."
  (skip-unless (require 'consult-jj-embark nil t))
  (let ((was-enabled consult-jj-embark-mode))
    (unwind-protect
        (progn
          (consult-jj-embark-mode -1)
          (let ((consult-jj-commit-actions nil)
                (consult-jj-embark-commit-map (make-sparse-keymap))
                (action (make-symbol "commit-action")))
            (dolist (early '(t nil))
              (setq consult-jj-commit-actions nil)
              (when early (consult-jj-register-commit-action "P" action))
              (consult-jj-embark-mode 1)
              (consult-jj-register-commit-action "P" action)
              (should (eq (lookup-key consult-jj-embark-commit-map (kbd "P")) action))
              (should (= (cl-count action embark-multitarget-actions) 1))
              (should (equal (alist-get action embark-around-action-hooks)
                             '(consult-jj-embark--single-commit-target)))
              (consult-jj-embark-mode -1)
              (should-not (lookup-key consult-jj-embark-commit-map (kbd "P")))
              (should-not (memq action embark-multitarget-actions))
              (should-not (assq action embark-around-action-hooks)))
            (define-key consult-jj-embark-commit-map (kbd "P") #'ignore)
            (consult-jj-embark-mode 1)
            (should (eq (lookup-key consult-jj-embark-commit-map (kbd "P")) #'ignore))
            (consult-jj-embark-mode -1)
            (should (eq (lookup-key consult-jj-embark-commit-map (kbd "P")) #'ignore))))
      (consult-jj-embark-mode (if was-enabled 1 -1)))))

(defun consult-jj-test--choices (command keys)
  "Return the minibuffer input and choices after KEYS in COMMAND."
  (catch 'choices
    (minibuffer-with-setup-hook
        (lambda ()
          (add-hook 'pre-command-hook
                    (lambda ()
                      (when (eq this-command 'move-end-of-line)
                        (throw 'choices
                               (list (minibuffer-contents-no-properties)
                                     (all-completions "" minibuffer-completion-table
                                                      minibuffer-completion-predicate)))))
                    nil t))
      (ert-simulate-keys (kbd keys) (funcall command)))))

(ert-deftest consult-jj-bookmark-narrows-from-empty-input ()
  (let* ((consult-async-split-style 'perl)
         (bookmarks (list (consult-jj-bookmark-create :name "topic" :revision "topic"
                                                      :conflicted-p t)
                          (consult-jj-bookmark-create :name "release" :revision "release"
                                                      :trunk-p t)
                          (consult-jj-bookmark-create :name "topic" :revision "topic@origin"
                                                      :remote "origin" :trunk-p t)))
         (consult-jj-bookmark-function (lambda (_root) bookmarks)))
    (cl-letf (((symbol-function 'consult-jj-project-root) (lambda () default-directory))
              ((symbol-function 'consult-jj-jj-bookmark-stack-commit-ids) (lambda (_) nil)))
      (cl-flet ((choices (keys) (consult-jj-test--choices #'consult-jj-bookmark keys)))
        (should (equal (choices "C-e") '("" ("topic" "release" "topic@origin"))))
        (should (equal (choices "l SPC C-e") '("" ("topic" "release"))))
        (should (equal (choices "r SPC C-e") '("" ("topic@origin"))))
        (should (equal (choices "t SPC C-e") '("" ("release" "topic@origin"))))
        (should (equal (choices "c SPC C-e") '("" ("topic"))))))))

(ert-deftest consult-jj-bookmark-duplicate-labels-survive-stack-reordering ()
  (let* ((local (consult-jj-bookmark-create :name "topic@origin" :revision "topic@origin"
                                            :target '("local-id")))
         (remote (consult-jj-bookmark-create :name "topic" :remote "origin"
                                             :revision "topic@origin" :target '("remote-id")))
         (alias (consult-jj-bookmark-create :name "alias" :remote "origin" :revision "topic@origin"))
         (other (consult-jj-bookmark-create :name "topic" :remote "origin" :revision "other"))
         (bookmarks (list local remote alias other))
         (stack '("local-id")))
    (cl-letf (((symbol-function 'consult-jj-jj-bookmark-stack-commit-ids)
               (lambda (_root) stack)))
      (let ((saved (car (consult-jj--present-session-bookmarks bookmarks default-directory))))
        (setq stack '("remote-id"))
        (let ((fresh (consult-jj--present-session-bookmarks bookmarks default-directory)))
          (should (eq remote (get-text-property 0 'consult-jj-bookmark (car fresh))))
          (should (eq local (consult--lookup-prop 'consult-jj-bookmark saved fresh)))))
      (dolist (default bookmarks)
        (should (eq default (ert-simulate-keys (kbd "RET")
                                               (consult-jj-read-bookmark bookmarks nil default))))))))

(ert-deftest consult-jj-bookmark-prompts-order-current-stack-first ()
  (skip-unless (executable-find consult-jj-jj-executable))
  (ert-with-temp-directory root
                           (let ((default-directory root)
                                 (project-find-functions (list (lambda (_) (cons 'transient root)))))
                             (with-environment-variables (("JJ_CONFIG" null-device)
                                                          ("JJ_USER" "Test") ("JJ_EMAIL" "test@example.org"))
                               (cl-flet ((jj (&rest args) (apply #'consult-jj-jj-run root args)))
                                 (jj "git" "init")
                                 (jj "bookmark" "create" "b-base")
                                 (jj "new" "-m" "Near bookmark")
                                 (jj "bookmark" "create" "z-near")
                                 (jj "new" "b-base" "-m" "Side branch")
                                 (jj "bookmark" "create" "a-side")
                                 (jj "new" "z-near" "-m" "Working copy"))
                               (dolist (command (list (lambda () (consult-jj-bookmark-set "@"))
                                                      (lambda ()
                                                        (consult-jj-bookmark-set
                                                         (car (consult-jj-collect-commits root "z-near"))))
                                                      #'consult-jj-bookmark))
                                 (should (equal (cadr (consult-jj-test--choices command "C-e"))
                                                '("z-near" "b-base" "a-side"))))
                               (let ((consult-jj-jj-global-flags
                                      (append '("--config" "revset-aliases.'trunk()'='b-base'")
                                              consult-jj-jj-global-flags)))
                                 (should (equal (consult-jj-test--choices #'consult-jj-bookmark "t SPC C-e")
                                                '("" ("b-base")))))))))

(ert-deftest consult-jj-restore-file-from-revision-prompts-in-order ()
  (let ((consult-jj-commit-modified-hook nil)
        prompts)
    (cl-letf (((symbol-function 'consult-jj-project-root) (lambda () default-directory))
              ((symbol-function 'consult-jj-read-revision)
               (lambda (&rest _) (push 'revision prompts)
                 (consult-jj-tag-create :revision "v1")))
              ((symbol-function 'consult-jj--read-file-at-revision)
               (lambda (revision _root) (push 'file prompts)
                 (should (equal revision "v1")) "glob:*"))
              ((symbol-function 'consult-jj-jj-run)
               (lambda (_root &rest args)
                 (should (equal args '("restore" "--from" "v1" "--into" "@"
                                       "--" "file:\"glob:*\""))))))
      (call-interactively #'consult-jj-restore-file-from-revision)
      (should (equal (reverse prompts) '(revision file))))))

(ert-deftest consult-jj-view-file-in-revision-embark-targets ()
  (skip-unless (require 'consult-jj-embark nil t))
  (let (prompts)
    (cl-letf (((symbol-function 'consult-jj-project-root) (lambda () default-directory))
              ((symbol-function 'consult-jj-read-revision)
               (lambda (&rest _) (push 'revision prompts) "picked-rev"))
              ((symbol-function 'consult-jj--read-file-at-revision)
               (lambda (&rest _) (push 'file prompts) "picked-file"))
              ((symbol-function 'consult-jj--revision-file-buffer)
               (lambda (rev file &rest _) (list rev file)))
              ((symbol-function 'display-buffer) #'ignore))
      (pcase-dolist
          (`(,type ,map ,key ,target ,expected)
           `((consult-jj-commit ,consult-jj-embark-commit-map "F"
                                ,(propertize "row" 'consult-jj-commit (consult-jj-commit-create :commit-id "abc"))
                                ("abc" "picked-file"))
             (consult-jj-bookmark ,consult-jj-embark-bookmark-map "F"
                                  ,(propertize "row" 'consult-jj-bookmark (consult-jj-bookmark-create :revision "main"))
                                  ("main" "picked-file"))
             (consult-jj-tag ,consult-jj-embark-tag-map "F"
                             ,(propertize "row" 'consult-jj-tag (consult-jj-tag-create :revision "v1"))
                             ("v1" "picked-file"))
             (file ,consult-jj-embark-file-map "J f" "/tmp/nested/file"
                   ("picked-rev" "/tmp/nested/file"))))
        (let* ((action (lookup-key map (kbd key)))
               (embark-around-action-hooks
                (list (list action (alist-get action consult-jj-embark--around-action-hooks)))))
          (should (equal expected
                         (embark--run-around-action-hooks
                          action (list :type type :target target) nil t)))))
      (should (equal prompts '(revision file file file))))))

(ert-deftest consult-jj-modified-files-narrowing ()
  (let ((files (list (consult-jj-modified-file-create :after-path "one" :status 'added)
                     (consult-jj-modified-file-create :after-path "two" :status 'added
                                                      :conflicted-p t)
                     (consult-jj-modified-file-create :before-path "old" :after-path "three"
                                                      :status 'renamed)
                     (consult-jj-modified-file-create :before-path "four" :status 'removed)
                     (consult-jj-modified-file-create :before-path "five" :status 'deleted)))
        (consult-async-split-style 'perl)
        (consult-jj-modified-files-preview-style 'none)
        (consult-jj-conflicted-files-preview-style 'none))
    (cl-letf (((symbol-function 'consult-jj-project-root) (lambda () default-directory))
              ((symbol-function 'consult-jj-collect-modified-files)
               (lambda (_root) files))
              ((symbol-function 'consult-jj-conflict-files)
               (lambda (root paths source)
                 (should (equal root default-directory))
                 (should-not paths)
                 (should (equal source "@"))
                 (list (consult-jj-conflicted-file-create :path "two" :source-rev "@")))))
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
        (let ((all '("" ("one" "two" "three" "four" "five"))))
          (should (equal (prompt-state-after "C-e") all))
          (should (equal (prompt-state-after "c SPC DEL C-e") all)))
        (should (equal (prompt-state-after "c SPC C-e") '("" ("two"))))
        (should (equal (prompt-state-after "n SPC C-e") '("" ("one" "two"))))
        (should (equal (prompt-state-after "r SPC C-e") '("" ("three"))))
        (should (equal (prompt-state-after "d SPC C-e") '("" ("four" "five"))))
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
    (cl-letf (((symbol-function 'consult-jj-jj-resolve-single-revision)
               (lambda (revision &rest _) revision))
              ((symbol-function 'consult-jj-jj-commit-squash)
               (lambda (_source dest &rest _)
                 (setq destination dest)
                 (cons dest 0))))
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
                               (consult-jj-jj-run root "git" "init")
                               (consult-jj-jj-run root "bookmark" "create" "dest")
                               (let ((destination (consult-jj-jj-resolve-single-revision "dest" root)))
                                 (consult-jj-jj-run root "new")
                                 (with-temp-file "first" (insert "one\n"))
                                 (consult-jj-jj-run root "new")
                                 (with-temp-file "second" (insert "two\n"))

                                 ;; Reuse the destination selected before the first squash.
                                 (consult-jj-commit-squash "@-" destination 'destination root)
                                 (consult-jj-commit-squash "@" destination 'destination root)
                                 (should (equal (consult-jj-jj-run root "file" "list" "-r" "dest")
                                                "first\nsecond\n")))))))

(ert-deftest consult-jj-timemachine-narrows-file-history ()
  (let ((commits (list (consult-jj-commit-create :description "one" :bookmarks '("main"))
                       (consult-jj-commit-create :description "two" :conflicted-p t)
                       (consult-jj-commit-create :description "three" :divergent-p t)
                       (consult-jj-commit-create :description "four" :tags '("v1"))))
        (consult-async-split-style 'perl)
        (consult-jj-timemachine-preview-style 'none))
    (cl-loop for key in '("b" "c" "d" "t")
             for commit in commits
             do (let ((entry
                       (ert-simulate-keys (kbd (concat key " SPC TAB RET"))
                                          (consult-jj--read-file-history commits "file.txt" default-directory))))
                  (should (eq (consult-jj-file-history-entry-commit entry) commit))
                  (should (equal (consult-jj-file-history-entry-file entry) "file.txt"))))))

(ert-deftest consult-jj-timemachine-preview-keeps-source-position ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "first\nsecond\nthird")
      (narrow-to-region (line-beginning-position 0) (point-max))
      (move-to-column 3)
      (let* ((entry (consult-jj-file-history-entry-create
                     :commit "rev" :file "file.txt"))
             (state (consult-jj-file-history--preview-state default-directory)))
        (unwind-protect
            (pcase-dolist (`(,contents ,line ,column)
                           '(("one\ntwo\nthree" 3 3)
                             ("one\nx" 2 1)
                             ("one\ntwo\nthree" 3 3)))
              (cl-letf (((symbol-function 'consult-jj-jj-run)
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
    (cl-letf (((symbol-function 'consult-jj-create-commit)
               (lambda (&rest _) (ert-fail "Selecting a destination ran jj new"))))
      (should (equal (consult-jj--read-rebase-targets
                      source nil default-directory "Rebase destination: ")
                     (list source destination default-directory))))))

(ert-deftest consult-jj-revision-narrows-by-source-and-filter ()
  (let* ((consult-preview-key nil)
         (consult-jj-annotations nil)
         (consult-jj-revision-sources
          (append consult-jj-revision-sources
                  '((:name "Hidden" :narrow ?h :hidden t :items ("hidden")))))
         (consult-jj-bookmark-function
          (lambda (_)
            (list (consult-jj-bookmark-create :revision "dev" :name "dev" :conflicted-p t)
                  (consult-jj-bookmark-create :revision "main" :name "main" :trunk-p t)
                  (consult-jj-bookmark-create :revision "main@origin" :name "main"
                                              :remote "origin" :trunk-p t))))
         (consult-jj-tag-function (lambda (_) (list (consult-jj-tag-create :revision "v1"))))
         (consult-jj-log-function
          (lambda (_root _tier)
            (list (consult-jj-commit-create :description "alpha" :bookmarks '("dev"))
                  (consult-jj-commit-create :description "beta" :remote-bookmarks '("dev@origin")
                                            :divergent-p t)
                  (consult-jj-commit-create :description "gamma" :conflicted-p t)
                  (consult-jj-commit-create :description "delta" :tags '("v1"))))))
    (cl-letf (((symbol-function 'consult-jj-project-root) (lambda () default-directory))
              ((symbol-function 'process-file) (lambda (&rest args) (ert-fail args))))
      (cl-flet ((choices (keys)
                  (pcase-let ((`(,input ,rows) (consult-jj-test--choices
                                              #'consult-jj-revision (concat keys " C-e"))))
                    (cons input (mapcar #'consult--tofu-strip rows)))))
        (should (equal (choices "b SPC") '("" "dev" "main" "main@origin")))
        (should (equal (choices "b l SPC") '("" "dev" "main")))
        (should (equal (choices "b r SPC") '("" "main@origin")))
        (should (equal (choices "b t SPC") '("" "main" "main@origin")))
        (should (equal (choices "b c SPC") '("" "dev")))
        (should (equal (choices "t SPC") '("" "v1")))
        (should (equal (choices "c SPC") '("" "alpha" "beta" "gamma" "delta")))
        (should (equal (choices "c b SPC") '("" "alpha" "beta")))
        (should (equal (choices "c c SPC") '("" "gamma")))
        (should (equal (choices "c d SPC") '("" "beta")))
        (should (equal (choices "c t SPC") '("" "delta")))
        (should (equal (choices "b r SPC DEL")
                       '("" "dev" "main" "main@origin" "v1" "alpha" "beta" "gamma" "delta")))
        (should (equal (choices "b r SPC b SPC") (choices "b SPC")))
        (should (equal (choices "b r SPC h SPC") '("" "hidden")))
        (should (equal (choices "b r SPC h SPC DEL") (choices "b r SPC DEL")))
        (should (equal (car (choices "b r")) "br"))
        (should (equal (car (choices "b x SPC")) "bx "))
        (should (equal (car (choices "x b r SPC")) "xbr "))))))

(ert-deftest consult-jj-read-revision-searches-filtered-bookmarks ()
  (let* ((consult-jj-revision-sources '(consult-jj-revision-source-bookmark))
         (remote (consult-jj-bookmark-create :name "main" :revision "main@origin" :remote "origin"))
         (consult-jj-bookmark-function
          (lambda (_)
            (list (consult-jj-bookmark-create :name "dev" :revision "dev@origin" :remote "origin")
                  (consult-jj-bookmark-create :name "main" :revision "main")
                  remote))))
    (should (eq remote (ert-simulate-keys (kbd "b r SPC m TAB M-v RET")
                                          (consult-jj-read-revision nil default-directory))))))

(ert-deftest consult-jj-revision-narrows-paired-bookmark-items ()
  (let* ((remote (consult-jj-bookmark-create :revision "main@origin" :remote "origin"))
         (source (copy-sequence consult-jj-revision-source-bookmark))
         (consult-jj-revision-sources (list source))
         (keys (kbd "b r SPC TAB M-v RET"))
         selected)
    (setf (plist-get source :items) (list (cons "Local" (consult-jj-bookmark-create :revision "main"))
                                          (cons "Remote" remote))
          (plist-get source :annotate) nil
          (plist-get source :action) (lambda (value) (setq selected value)))
    (cl-letf (((symbol-function 'consult-jj-project-root) (lambda () default-directory)))
      (should (eq remote (ert-simulate-keys keys (consult-jj-read-revision))))
      (ert-simulate-keys keys (consult-jj-revision))
      (should (eq remote selected)))))

(ert-deftest consult-jj-revision-searches-refreshed-filtered-bookmarks ()
  (let* ((consult-preview-key nil)
         (consult-jj-annotations nil)
         (remote (consult-jj-bookmark-create :name "new" :revision "new@origin" :remote "origin"))
         (bookmarks (list (consult-jj-bookmark-create :name "old" :revision "old@origin"
                                                      :remote "origin")))
         (consult-jj-bookmark-function (lambda (_) bookmarks))
         selected
         (source (copy-sequence consult-jj-revision-source-bookmark))
         (consult-jj-revision-sources (list source))
         (pre-command-hook
          (cons (lambda ()
                  (when (eq this-command 'move-end-of-line)
                    (push remote bookmarks)
                    (push (consult-jj-bookmark-create :name "new" :revision "new") bookmarks)
                    (consult-jj-session-refresh-once default-directory)))
                pre-command-hook)))
    (setf (plist-get source :narrow) ?x
          (plist-get source :category) 'custom-bookmark
          (plist-get source :action) (lambda (value) (push value selected)))
    (cl-letf (((symbol-function 'consult-jj-project-root) (lambda () default-directory)))
      (should (equal (car (consult-jj-test--choices #'consult-jj-revision "b r SPC C-e"))
                     "br "))
      (ert-simulate-keys (kbd "x r SPC C-e n TAB M-v RET") (consult-jj-revision))
      (should (equal selected (list remote))))))

(ert-deftest consult-jj-revision-starts-with-empty-input ()
  (let ((consult-async-split-style 'perl)
        (consult-jj-revision-sources '((:name "Commit" :items ("topic")))))
    (cl-letf (((symbol-function 'consult-jj-project-root) (lambda () default-directory)))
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
