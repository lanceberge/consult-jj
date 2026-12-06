;;; consult-jj-history-test.el --- Operation and evolution history tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'ert-x)
(require 'consult-jj)
(require 'consult-jj-ediff)

(defvar embark-target-finders)
(defvar embark-candidate-collectors)
(defvar embark-prompter)
(defvar vertico-map)
(defvar embark-quit-after-action)
(defvar embark-indicators)
(defvar embark-confirm-act-all)
(declare-function consult-jj-embark-mode "consult-jj-embark")
(declare-function vertico-mode "vertico")
(declare-function embark-act "embark")
(declare-function embark-act-all "embark")

(defun consult-jj-history-test--act (type rows key &optional all)
  "Invoke Embark KEY on the first row, or on ALL given ROWS."
  (unless (and (require 'embark nil t) (require 'consult-jj-embark nil t))
    (ert-skip "Embark is unavailable"))
  (let ((enabled (bound-and-true-p consult-jj-embark-mode))
        (embark-target-finders (list (lambda () (cons type (car rows)))))
        (embark-candidate-collectors (list (lambda () (cons type rows))))
        (embark-prompter (lambda (map _) (lookup-key map (kbd key))))
        (embark-indicators nil)
        (embark-confirm-act-all nil))
    (unwind-protect
        (progn
          (unless enabled (consult-jj-embark-mode 1))
          (if all (embark-act-all) (embark-act)))
      (unless enabled (consult-jj-embark-mode -1)))))

(defmacro consult-jj-history-test--with-repo (&rest body)
  "Run BODY in a disposable repository with two versions of a file."
  (declare (indent 0))
  `(progn
     (skip-unless (executable-find consult-jj-jj-executable))
     (ert-with-temp-directory root
       (let ((default-directory (file-name-as-directory root))
             (project-find-functions (list (lambda (_) (cons 'transient root))))
             (consult-jj-hunk-diff-buffer-name (generate-new-buffer-name " *test file diff*"))
             (consult-jj-op-show-buffer-name (generate-new-buffer-name " *test op show*"))
             (consult-jj-op-diff-buffer-name (generate-new-buffer-name " *test op diff*"))
             (consult-jj-evolog-buffer-name (generate-new-buffer-name " *test evolog*")))
         (with-environment-variables (("JJ_CONFIG" null-device)
                                      ("JJ_USER" "Test") ("JJ_EMAIL" "test@example.org"))
           (consult-jj-jj--run root "git" "init")
           (with-temp-file "example" (insert "before\n"))
           (consult-jj-jj--run root "status")
           (with-temp-file "example" (insert "after\n"))
           (consult-jj-jj--run root "status")
           (unwind-protect (progn ,@body)
             (dolist (name (list consult-jj-hunk-diff-buffer-name consult-jj-op-show-buffer-name consult-jj-op-diff-buffer-name
                                 consult-jj-evolog-buffer-name))
               (when-let* ((buffer (get-buffer name))) (kill-buffer buffer)))))))))

(ert-deftest consult-jj-history-operation-preview-shows-description-and-highlighted-patch ()
  (consult-jj-history-test--with-repo
    (let ((operation (car (consult-jj-collect-operations root 1)))
          shown)
      (cl-letf (((symbol-function 'consult--buffer-preview)
                 (lambda () (lambda (_action buffer) (setq shown buffer))))
                ((symbol-function 'consult--read)
                 (lambda (_rows &rest options)
                   (let ((state (plist-get options :state)))
                     (unwind-protect
                         (progn
                           (funcall state 'preview operation)
                           (with-current-buffer shown
                             (should (string-prefix-p (consult-jj-operation-description operation)
                                                      (buffer-string)))
                             (should (derived-mode-p 'diff-mode))
                             (font-lock-ensure)
                             (goto-char (point-min))
                             (re-search-forward "^\\+after$")
                             (should (get-text-property (1- (point)) 'face))))
                       (funcall state 'exit nil))))))
        (consult-jj-read-operation (list operation))))))

(ert-deftest consult-jj-history-operation-diff-compares-two-selections ()
  (consult-jj-history-test--with-repo
    (let* ((ops (consult-jj-collect-operations root 3))
           (rows (consult-jj-op-log--candidates ops)))
      (dolist (count '(0 1 2))
        (let ((answers (pcase count (0 (list (cadr ops) (car ops))) (1 (list (car ops))))))
          (cl-letf (((symbol-function 'consult-jj-read-operation)
                     (lambda (choices &rest _)
                       (let ((answer (pop answers)))
                         (should (member answer choices))
                         answer))))
            (pcase count
              (0 (call-interactively #'consult-jj-op-diff))
              (1 (consult-jj-history-test--act 'consult-jj-operation (cdr rows) "d"))
              (2 (consult-jj-history-test--act 'consult-jj-operation (seq-take rows 2) "d" t)))
            (with-current-buffer consult-jj-op-diff-buffer-name
              (should (derived-mode-p 'diff-mode))
              (should (string-match-p "^-before\n\\+after" (buffer-string))))
            (should-not answers))))
      (should-error (consult-jj-history-test--act 'consult-jj-operation rows "d" t)
                    :type 'user-error))))

(ert-deftest consult-jj-history-evolog-visits-selected-historical-patch ()
  (consult-jj-history-test--with-repo
    (let ((description "snapshot working copy")
          (snapshot-id (consult-jj-jj--run root "log" "-G" "-r" "@" "-T" "commit_id")))
      (consult-jj-jj--run root "describe" "-m" "Latest version")
      (consult-jj-jj--run root "bookmark" "create" snapshot-id "-r" "@")
      (cl-letf (((symbol-function 'consult--read)
                 (lambda (rows &rest options)
                   (let ((snapshot (cl-find-if (lambda (row) (string-match-p description row))
                                               rows)))
                     (should snapshot)
                     (funcall (plist-get options :lookup) snapshot rows)))))
        (let ((buffer (consult-jj-evolog "@")))
          (unwind-protect
              (with-current-buffer buffer
                (should (derived-mode-p 'diff-mode))
                (should (string-prefix-p description (buffer-string)))
                (should (string-match-p "^-before\n\\+after" (buffer-string))))
            (kill-buffer buffer)))))))

(ert-deftest consult-jj-history-evolog-embark-accepts-one-revision ()
  (consult-jj-history-test--with-repo
    (consult-jj-jj--run root "bookmark" "create" "release")
    (consult-jj-jj--run root "new" "-m" "Tagged version")
    (consult-jj-jj--run root "tag" "set" "release" "-r" "@")
    (pcase-dolist
        (`(,type ,revision ,expected)
         `((consult-jj-bookmark ,(car (consult-jj-collect-bookmarks root)) "snapshot working copy")
           (consult-jj-tag ,(car (consult-jj-collect-tags root)) "new empty commit")
           (consult-jj-commit ,(car (consult-jj-collect-commits root "bookmarks(release)")) "snapshot working copy")))
      (let ((rows (list (propertize "release" type revision))))
        (cl-letf (((symbol-function 'consult--read)
                   (lambda (versions &rest options)
                     (funcall (plist-get options :lookup) (car versions) versions))))
          (consult-jj-history-test--act type rows "E")
          (with-current-buffer consult-jj-evolog-buffer-name
            (should (string-prefix-p expected (buffer-string))))
          (should-error (consult-jj-history-test--act type rows "E" t) :type 'user-error))))))

(ert-deftest consult-jj-history-evolog-compares-marked-versions ()
  (consult-jj-history-test--with-repo
    (cl-letf (((symbol-function 'consult--read)
               (lambda (rows &rest _)
                 (consult-jj-history-test--act 'consult-jj-evolution-entry (seq-take rows 2) "d" t)
                 nil)))
      (consult-jj-evolog "@"))
    (with-current-buffer consult-jj-evolog-buffer-name
      (should (string-match-p "^-before\n\\+after" (buffer-string))))))

(ert-deftest consult-jj-history-evolog-opens-creating-operation ()
  (consult-jj-history-test--with-repo
    (cl-letf (((symbol-function 'consult--read)
               (lambda (rows &rest _)
                 (consult-jj-history-test--act 'consult-jj-evolution-entry rows "o")
                 nil)))
      (consult-jj-evolog "@"))
    (with-current-buffer consult-jj-op-show-buffer-name
      (should (derived-mode-p 'consult-jj-op-mode))
      (should (eq (key-binding "q") 'quit-window))
      (should (string-match-p "^Changed commits:" (buffer-string))))))

(ert-deftest consult-jj-history-evolog-compares-from-open-picker ()
  (skip-unless (and (require 'vertico nil t) (require 'embark nil t)
                    (require 'consult-jj-embark nil t)))
  (consult-jj-history-test--with-repo
    (let ((had-vertico (bound-and-true-p vertico-mode))
          (had-embark (bound-and-true-p consult-jj-embark-mode))
          (embark-quit-after-action nil)
          (embark-prompter (lambda (map _) (lookup-key map "d")))
          (keys (make-sparse-keymap)))
      (define-key keys (kbd "<f5>") #'embark-act)
      (define-key keys (kbd "<f6>") (lambda () (interactive) (throw 'done t)))
      (unwind-protect
          (progn
            (unless had-vertico (vertico-mode 1))
            (unless had-embark (consult-jj-embark-mode 1))
            (let ((vertico-map (make-composed-keymap keys vertico-map)))
              (pcase-dolist
                  (`(,sequence ,patch)
                   '(("<f5> RET <f6>" "^-after\n\\+before")
                     ("<f5> <f5> RET <f6>" "^-before\n\\+after")))
                (catch 'done
                  (ert-simulate-keys (kbd sequence) (consult-jj-evolog "@")))
                (with-current-buffer consult-jj-evolog-buffer-name
                  (should (string-match-p patch (buffer-string)))))))
        (unless had-embark (consult-jj-embark-mode -1))
        (unless had-vertico (vertico-mode -1))))))


(ert-deftest consult-jj-ediff-file-chooses-current-or-prompts ()
  (let* ((picks 0) paths
        (consult-jj-find-file-command
         (lambda () (interactive) (cl-incf picks) "/tmp/picked")))
    (cl-letf (((symbol-function 'consult-jj-diff--with-revisions)
               (lambda (_from _to action) (funcall action)))
              ((symbol-function 'consult-jj-ediff--open-files)
               (lambda (files) (push files paths))))
      (with-temp-buffer
        (let ((buffer-file-name "/tmp/current"))
          (call-interactively #'consult-jj-ediff-file)
          (let ((current-prefix-arg '(4)))
            (call-interactively #'consult-jj-ediff-file)))
        (call-interactively #'consult-jj-ediff-file)))
    (should (= picks 2))
    (should (equal (nreverse paths) '(("/tmp/current") ("/tmp/picked") ("/tmp/picked"))))))

(ert-deftest consult-jj-ediff-quit-restores-origin-for-each-marked-file ()
  (consult-jj-history-test--with-repo
    (with-temp-file "second" (insert "another change\n"))
    (consult-jj-jj--run root "status")
    (save-window-excursion
      (delete-other-windows)
      (with-temp-buffer
        (set-window-buffer (split-window-right) (current-buffer))
        (let ((origin (current-window-configuration))
              (ediff-window-setup-function #'ediff-setup-windows-plain)
              (ediff-keep-variants t)
              (ediff-session-registry nil))
          (consult-jj-ediff-file '("example" "second") "@-" "@")
          (should (= (length ediff-session-registry) 2))
          (dolist (control (copy-sequence ediff-session-registry))
            (with-current-buffer control
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                (ediff-quit nil)))
            (should (compare-window-configurations origin (current-window-configuration)))))))))

(ert-deftest consult-jj-ediff-operation-runs-custom-quit-hook ()
  (consult-jj-history-test--with-repo
    (save-window-excursion
      (let* ((ediff-window-setup-function #'ediff-setup-windows-plain)
             (ediff-session-registry nil)
             (ediff-keep-variants t)
             (ediff-quit-hook (list (lambda () (ert-fail "Ran the global quit hook"))))
             (origin (current-window-configuration))
             seen
             (consult-jj-ediff-quit-hook
              (list (lambda () (setq seen consult-jj-ediff-previous-winconf)))))
        (cl-letf (((symbol-function 'consult--read) (lambda (choices &rest _) (car choices))))
          (consult-jj-op-ediff "@-" "@"))
        (with-current-buffer (car ediff-session-registry)
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
            (ediff-quit nil)))
        (should (compare-window-configurations origin seen))))))

(ert-deftest consult-jj-ediff-file-compares-multiple-snapshots ()
  (consult-jj-history-test--with-repo
    (let ((from (consult-jj-jj--run root "log" "-G" "-r" "@" "-T" "commit_id"))
          (consult-jj-jj--global-flags
           (append consult-jj-jj--global-flags '("--config" "templates.file_show=\"'custom header'\"")))
          sessions)
      (rename-file "example" "renamed")
      (with-temp-file "added" (insert "new\n"))
      (consult-jj-jj--run root "status")
      (cl-letf (((symbol-function 'ediff-buffers)
                 (lambda (a b hooks)
                   (with-temp-buffer
                     (mapc #'funcall hooks)
                     (push (list (with-current-buffer a (buffer-string))
                                 (with-current-buffer b (buffer-string))) sessions)
                     (run-hooks 'ediff-after-quit-hook-internal)
                     (should-not (buffer-live-p a))
                     (should-not (buffer-live-p b))))))
        (consult-jj-ediff-file
         (list (consult-jj-modified-file-create :before-path "example" :after-path "renamed")
               (expand-file-name "added" root)
               (consult-jj-conflicted-file-create :path "example"))
         from "@")
        (should (equal (nreverse sessions)
                       '(("after\n" "after\n") ("" "new\n") ("after\n" ""))))
        (let ((rename (consult-jj-modified-file-create :before-path "example" :after-path "renamed")))
          (setq sessions nil)
          (consult-jj-ediff-file rename "@" from)
          (consult-jj-ediff-file rename "@" "@")
          (should (equal sessions '(("after\n" "after\n") ("after\n" "after\n")))))
        (should-error (consult-jj-ediff-file "missing" from "@") :type 'user-error)))))

(ert-deftest consult-jj-ediff-embark-revision-targets ()
  (consult-jj-history-test--with-repo
    (dolist (pair (list (cons 'consult-jj-commit (consult-jj-commit-create :commit-id "deadbeef"))
                        (cons 'consult-jj-bookmark (consult-jj-bookmark-create :revision "topic"))
                        (cons 'consult-jj-tag (consult-jj-tag-create :revision "v1"))))
      (let ((row (propertize "row" (car pair) (cdr pair))) seen)
        (cl-letf (((symbol-function 'consult-jj-read-revision) (lambda (&rest _) "@"))
                  ((symbol-function 'consult-jj-diff--browse-files)
                   (lambda (action)
                     (should (eq action #'consult-jj-ediff--open-files))
                     (setq seen (list consult-jj-diff--from consult-jj-diff--to)))))
          (consult-jj-history-test--act (car pair) (list row) "=")
          (should (equal seen (list (consult-jj--revision-id (cdr pair)) "@"))))))))

(ert-deftest consult-jj-ediff-embark-focuses-last-control-panel ()
  (consult-jj-history-test--with-repo
    (with-temp-file "second" (insert "second file\n"))
    (consult-jj-jj--run root "status")
    (save-window-excursion
      (let ((ediff-window-setup-function #'ediff-setup-windows-plain)
            (ediff-keep-variants t)
            (ediff-session-registry nil)
            (rows (mapcar (lambda (path)
                            (propertize path 'consult-jj-diff-file
                                        (consult-jj-modified-file-create :after-path path)
                                        'consult-jj-diff-context (list "@-" "@" root)))
                          '("example" "second"))))
        (dolist (all '(nil t))
          (unwind-protect
              (progn
                (consult-jj-history-test--act 'consult-jj-diff-file rows "=" all)
                (run-hooks 'post-command-hook)
                (should (= (length ediff-session-registry) (if all 2 1)))
                (should (eq (window-buffer (selected-window)) (car ediff-session-registry))))
            (dolist (control (copy-sequence ediff-session-registry))
              (with-current-buffer control
                (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                  (ediff-quit nil))))))))))

(ert-deftest consult-jj-ediff-embark-focus-after-picker-exit ()
  (skip-unless (and (require 'vertico nil t) (require 'embark nil t)
                    (require 'consult-jj-embark nil t)))
  (consult-jj-history-test--with-repo
    (let ((had-vertico (bound-and-true-p vertico-mode))
          (had-embark (bound-and-true-p consult-jj-embark-mode))
          (ediff-window-setup-function #'ediff-setup-windows-plain)
          (ediff-keep-variants t)
          (ediff-session-registry nil)
          (embark-prompter (lambda (map _) (lookup-key map "=")))
          (embark-indicators nil)
          (keys (make-sparse-keymap)))
      (define-key keys (kbd "<f5>") #'embark-act)
      (define-key keys (kbd "<f6>") (lambda ()
                                      (interactive)
                                      (should (eq (selected-window) (active-minibuffer-window)))
                                      (abort-recursive-edit)))
      (unwind-protect
          (save-window-excursion
            (unless had-vertico (vertico-mode 1))
            (unless had-embark (consult-jj-embark-mode 1))
            (let ((vertico-map (make-composed-keymap keys vertico-map)))
              (dolist (quit '(t nil))
                (let ((embark-quit-after-action quit))
                  (condition-case nil
                      (ert-simulate-keys (kbd (if quit "<f5>" "<f5> <f6>"))
                        (consult-jj-diff "@-" "@"))
                    (quit nil)))
                (run-hooks 'post-command-hook)
                (should (= (length ediff-session-registry) 1))
                (should (eq (window-buffer (selected-window)) (car ediff-session-registry)))
                (with-current-buffer (car ediff-session-registry)
                  (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                    (ediff-quit nil))))))
        (unless had-vertico (vertico-mode -1))
        (unless had-embark (consult-jj-embark-mode -1))))))

(ert-deftest consult-jj-ediff-embark-file-targets ()
  (consult-jj-history-test--with-repo
    (dolist (type '(file consult-jj-modified-file consult-jj-conflicted-file consult-jj-diff-file))
      (let* ((file (pcase type
                     ('file (expand-file-name "example" root))
                     ('consult-jj-conflicted-file (consult-jj-conflicted-file-create :path "example"))
                     (_ (consult-jj-modified-file-create :before-path "example" :after-path "example"))))
             (row (if (eq type 'file) file
                    (propertize "example" type file 'consult-jj-diff-context (list "@-" "@" root))))
             (answers '("@-" "@"))
             seen)
        (cl-letf (((symbol-function 'consult-jj-read-revision) (lambda (&rest _) (pop answers)))
                  ((symbol-function 'consult-jj-ediff--open-files)
                   (lambda (files)
                     (setq seen (list files consult-jj-diff--from consult-jj-diff--to)))))
          (consult-jj-history-test--act type (list row) (if (eq type 'file) "J =" "="))
          (should (equal seen (list (list file) "@-" "@")))
          (should (eq (null answers) (not (eq type 'consult-jj-diff-file)))))))))

(ert-deftest consult-jj-ediff-operation-compares-changes-outside-working-copy ()
  (consult-jj-history-test--with-repo
    (let ((target (consult-jj-jj--run root "log" "-G" "-r" "@" "-T" "commit_id")))
      (consult-jj-jj--run root "new" "root()")
      (consult-jj-jj--run root "restore" "--from" "root()" "--into" target)
      (let* ((ops (consult-jj-collect-operations root 2))
             (rows (consult-jj-op-log--candidates ops))
             compared)
        (cl-letf (((symbol-function 'consult--read)
                   (lambda (choices &rest _)
                     (should (string-prefix-p "example " (car choices)))
                     (car choices)))
                  ((symbol-function 'ediff-buffers)
                   (lambda (a b hooks)
                     (with-temp-buffer
                       (mapc #'funcall hooks)
                       (setq compared (list (with-current-buffer a (buffer-string))
                                            (with-current-buffer b (buffer-string))))
                       (run-hooks 'ediff-after-quit-hook-internal)))))
          (consult-jj-history-test--act 'consult-jj-operation rows "=" t)
          (should (equal compared '("after\n" ""))))))))

(ert-deftest consult-jj-ediff-operation-index-and-cancel ()
  (ert-with-temp-directory root
    (let ((default-directory root) retained)
      (cl-letf (((symbol-function 'consult-jj-jj--stdout)
                 (lambda (_root args strict)
                   (should strict)
                   (let* ((setting (seq-find (lambda (arg) (string-prefix-p "merge-tools.consult-ediff.diff-args=" arg)) args))
                          (arguments (json-parse-string (substring setting (1+ (string-match "=" setting)))))
                          (stage (aref arguments 4)))
                     (setq retained stage)
                     (dolist (group '("pair-A" "pair-B"))
                       (dolist (side '("left" "right"))
                         (let ((dir (expand-file-name (concat group "/" side) stage)))
                           (make-directory dir t)
                           (with-temp-file (expand-file-name "same" dir) (insert group)))))
                     (mapconcat #'identity
                                '("+" "commit:meta" "\n+" "commit:first" "\n" "pair-A"
                                  "\n+" "commit:second" "\n" "pair-B" "\n") "\0"))))
                ((symbol-function 'consult--read)
                 (lambda (choices &rest _)
                   (should (equal (mapcar #'consult--tofu-strip choices)
                                  '("same  first" "same  second")))
                   (signal 'quit nil))))
        (should (eq 'cancelled (condition-case nil
                                   (consult-jj-ediff--operations root "from" "to")
                                 (quit 'cancelled))))
        (should-not (file-exists-p retained))))))

(ert-deftest consult-jj-ediff-operation-rejects-failed-formatter ()
  (consult-jj-history-test--with-repo
    (let ((consult-jj-ediff--retain-trees '(kill-emacs 1)))
      (cl-letf (((symbol-function 'consult--read)
                 (lambda (&rest _) (ert-fail "Opened a partial comparison"))))
        (let ((err (should-error (consult-jj-op-ediff "@-" "@") :type 'user-error)))
          (should (string-match-p "Tool exited" (error-message-string err))))))))

(ert-deftest consult-jj-diff-from-log-shows-file-without-resuming-commit-prompt ()
  (skip-unless (and (require 'vertico nil t) (require 'consult-jj-embark nil t)))
  (consult-jj-history-test--with-repo
    (consult-jj-jj--run root "bookmark" "create" "master" "-r" "@")
    (consult-jj-jj--run root "new" "-m" "Working copy")
    (with-temp-file "example" (insert "working copy\n"))
    (let ((had-vertico (bound-and-true-p vertico-mode))
          (had-embark (bound-and-true-p consult-jj-embark-mode))
          (enable-recursive-minibuffers t)
          (embark-quit-after-action '((consult-jj-ediff . t) (t . nil)))
          (embark-prompter (lambda (map _) (lookup-key map "d")))
          (embark-indicators nil)
          (consult-jj-revision-sources '(consult-jj-revision-source-bookmark))
          (keys (make-sparse-keymap))
          resumed-prompt)
      (define-key keys (kbd "<f5>") #'embark-act)
      (define-key keys (kbd "<f6>")
                  (lambda () (interactive)
                    (setq resumed-prompt (minibuffer-prompt))
                    (throw 'picker-resumed nil)))
      (unwind-protect
          (save-window-excursion
            (unless had-vertico (vertico-mode 1))
            (unless had-embark (consult-jj-embark-mode 1))
            (let ((vertico-map (make-composed-keymap keys vertico-map)))
              ;; Act on @, accept the sole bookmark (master), then the sole file.
              (catch 'picker-resumed
                (ert-simulate-keys (kbd "<f5> RET RET <f6>")
                  (condition-case nil (consult-jj-log) (quit nil))
                  (run-hooks 'post-command-hook))))
            (with-current-buffer consult-jj-hunk-diff-buffer-name
              (should (string-search "-working copy\n+after\n" (buffer-string))))
            (should-not resumed-prompt)
            (should (get-buffer-window consult-jj-hunk-diff-buffer-name)))
        (unless had-embark (consult-jj-embark-mode -1))
        (unless had-vertico (vertico-mode -1))))))

(ert-deftest consult-jj-diff-file-compares-visited-file ()
  (consult-jj-history-test--with-repo
    (with-temp-file "unrelated" (insert "excluded\n"))
    (consult-jj-jj--run root "status")
    (let ((answers '("@" "@-")))
      (with-temp-buffer
        (setq buffer-file-name (expand-file-name "example" root))
        (cl-letf (((symbol-function 'consult-jj-read-revision)
                   (lambda (&rest _) (pop answers))))
          (with-current-buffer (call-interactively #'consult-jj-diff-file)
            (should (derived-mode-p 'diff-mode))
            (should (string-search "-after\n" (buffer-string)))
            (should-not (string-search "unrelated" (buffer-string))))))
      (should-not answers))))

(ert-deftest consult-jj-diff-file-uses-configured-picker ()
  (consult-jj-history-test--with-repo
    (with-temp-file "picked file" (insert "picked\n"))
    (consult-jj-jj--run root "status")
    (let* ((picks 0)
           (consult-jj-find-file-command
            (lambda () (interactive) (cl-incf picks) (expand-file-name "picked file" root))))
      (dolist (visiting '(t nil))
        (with-temp-buffer
          (setq buffer-file-name (and visiting (expand-file-name "example" root)))
          (let ((current-prefix-arg (and visiting '(4)))
                (answers '("@-" "@")))
            (cl-letf (((symbol-function 'consult-jj-read-revision)
                       (lambda (&rest _) (pop answers))))
              (with-current-buffer (call-interactively #'consult-jj-diff-file)
                (should (string-search "+picked\n" (buffer-string)))
                (should-not (string-search "+after\n" (buffer-string))))))))
      (should (= picks 2)))))

(ert-deftest consult-jj-diff-file-embark-combines-selected-files ()
  (consult-jj-history-test--with-repo
    (with-temp-file "second" (insert "also selected\n"))
    (with-temp-file "third" (insert "excluded\n"))
    (consult-jj-jj--run root "status")
    (dolist (type '(file consult-jj-modified-file consult-jj-conflicted-file consult-jj-diff-file))
      (let ((rows
             (mapcar
              (lambda (path)
                (if (eq type 'file) (expand-file-name path root)
                  (propertize path type
                              (if (eq type 'consult-jj-conflicted-file)
                                  (consult-jj-conflicted-file-create :path path)
                                (consult-jj-modified-file-create :after-path path))
                              'consult-jj-diff-context (list "@-" "@" root))))
              '("example" "second")))
            (answers (unless (eq type 'consult-jj-diff-file) (list "@-" "@"))))
        (cl-letf (((symbol-function 'consult-jj-read-revision)
                   (lambda (&rest _)
                     (or (pop answers) (ert-fail "Unexpected revision prompt")))))
          (consult-jj-history-test--act
           type rows (pcase type ('file "J d") ('consult-jj-diff-file "D") (_ "d")) t))
        (should-not answers)
        (with-current-buffer consult-jj-hunk-diff-buffer-name
          (should (string-search "+after\n" (buffer-string)))
          (should (string-search "+also selected\n" (buffer-string)))
          (should-not (string-search "excluded" (buffer-string)))
          (kill-buffer))))))

(ert-deftest consult-jj-diff-file-resolves-historical-file-targets ()
  (consult-jj-history-test--with-repo
    (let ((before (consult-jj-jj--run root "log" "-G" "-r" "@" "-T" "commit_id"))
          (rename (consult-jj-modified-file-create :before-path "example" :after-path "renamed")))
      (rename-file "example" "renamed")
      (with-temp-file "renamed" (insert "new contents\n"))
      (consult-jj-jj--run root "status")
      (with-current-buffer (consult-jj-diff-file rename before "@")
        (should (string-search "-after\n" (buffer-string)))
        (should (string-search "+new contents\n" (buffer-string))))
      (with-current-buffer (consult-jj-diff-file rename "@" before)
        (should (string-search "+after\n" (buffer-string)))
        (should (string-search "-new contents\n" (buffer-string))))
      (with-current-buffer (consult-jj-diff-file "renamed" before "@")
        (should (string-search "new file mode" (buffer-string))))
      (with-current-buffer (consult-jj-diff-file "renamed" "@" before)
        (should (string-search "deleted file mode" (buffer-string))))
      (with-current-buffer (consult-jj-diff-file rename "@" "@")
        (should (equal "" (buffer-string))))
      (should-error (consult-jj-diff-file "missing" before "@") :type 'user-error))))

(provide 'consult-jj-history-test)
;;; consult-jj-history-test.el ends here
