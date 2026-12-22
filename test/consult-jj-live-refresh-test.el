;;; consult-jj-live-refresh-test.el --- Live menu behavior -*- lexical-binding: t; -*-

(require 'ert)
(require 'ert-x)
(require 'consult-jj)

(defvar vertico-map)
(defvar embark-default-action-overrides)
(defvar embark-quit-after-action)
(defvar embark-confirm-act-all)
(defvar embark-prompter)

(defmacro consult-jj-test--with-squash-repo (&rest body)
  "Run BODY in a repository whose working copy can be squashed into dest."
  (declare (indent 0))
  `(progn
     (skip-unless (executable-find consult-jj-jj-executable))
     (ert-with-temp-directory root
                              (let ((default-directory root)
                                    (project-find-functions (list (lambda (_) (cons 'transient root))))
                                    (consult-jj-log-preview-style 'none)
                                    (consult-jj-modified-files-preview-style 'none)
                                    (enable-recursive-minibuffers t))
                                (with-environment-variables (("JJ_CONFIG" null-device)
                                                             ("JJ_USER" "Test")
                                                             ("JJ_EMAIL" "test@example.org"))
                                  (consult-jj-jj-run root "git" "init")
                                  (with-temp-file "existing" (insert "before\n"))
                                  (consult-jj-jj-run root "bookmark" "create" "dest")
                                  (consult-jj-jj-run root "new")
                                  (with-temp-file "existing" (insert "after\n"))
                                  (with-temp-file "added" (insert "new file\n"))
                                  ,@body)))))

(ert-deftest consult-jj-describe-prompt-starts-before-the-final-newline ()
  (consult-jj-test--with-squash-repo
   (consult-jj-jj-describe "@" "Subject\n\nBody" root)
   (let ((commit (car (consult-jj-collect-commits root "@")))
         (consult-jj-description-style 'prompt))
     (should-not (ert-simulate-keys (kbd "RET") (consult-jj-commit-describe commit)))
     (should (equal (ert-simulate-keys (kbd "! RET") (consult-jj-commit-describe commit))
                    "Subject\n\nBody!\n")))))

(ert-deftest consult-jj-revision-file-restores-one-or-all-from-the-picker ()
  (skip-unless (and (require 'vertico nil t) (require 'consult-jj-embark nil t)))
  (consult-jj-test--with-squash-repo
   (let* ((had-vertico (bound-and-true-p vertico-mode))
          (had-embark (bound-and-true-p consult-jj-embark-mode))
          (consult-preview-key nil)
          (embark-quit-after-action nil)
          (embark-confirm-act-all nil)
          (embark-prompter (lambda (map _update) (lookup-key map (kbd "r"))))
          (keys (make-sparse-keymap))
          (files '("pick-one" "pick [two]" "keep"))
          (notifications 0)
          (consult-jj-commit-modified-hook
           (list (lambda () (cl-incf notifications)))))
     (dolist (file files) (with-temp-file file (insert "old")))
     (consult-jj-jj-run root "new")
     (unwind-protect
         (progn
           (vertico-mode 1)
           (consult-jj-embark-mode 1)
           (define-key keys (kbd "<f5>") #'embark-act)
           (define-key keys (kbd "<f6>") #'embark-act-all)
           (let ((vertico-map (make-composed-keymap keys vertico-map)))
             (dolist (batch '(nil t))
               (dolist (file files) (with-temp-file file (insert "new")))
               (delete-file "pick-one")
               (ert-simulate-keys (kbd (if batch "p i c k <f6> RET"
                                         "p i c k - o n e <f5> RET"))
                                  (consult-jj-show-file-in-revision "@-"))
               (dolist (file files)
                 (should (equal (with-temp-buffer
                                  (insert-file-contents file) (buffer-string))
                                (if (or (equal file "pick-one")
                                        (and batch (equal file "pick [two]")))
                                    "old" "new"))))))
           (should (= notifications 2)))
       (unless had-embark (consult-jj-embark-mode -1))
       (unless had-vertico (vertico-mode -1))
       (when-let* ((buffer (get-buffer consult-jj-view-file-buffer-name)))
         (kill-buffer buffer))))))

(ert-deftest consult-jj-log-opens-current-files-after-nested-squash ()
  (skip-unless (and (require 'vertico nil t) (require 'consult-jj-embark nil t)))
  (consult-jj-test--with-squash-repo
   (let ((had-vertico (bound-and-true-p vertico-mode))
         (had-embark (bound-and-true-p consult-jj-embark-mode))
         (keys (make-sparse-keymap)))
     (define-key keys (kbd "<f5>") #'embark-dwim)
     (define-key keys (kbd "<f6>")
                 (lambda () (interactive)
                   (consult-jj-commit-squash "@" "dest" 'destination root)
                   (throw 'close-files nil)))
     (define-key keys (kbd "<f7>")
                 (lambda () (interactive)
                   (throw 'files (all-completions "" minibuffer-completion-table))))
     (unwind-protect
         (progn
           (vertico-mode 1)
           (consult-jj-embark-mode 1)
           (let ((vertico-map (make-composed-keymap keys vertico-map))
                 (embark-quit-after-action nil)
                 (embark-default-action-overrides
                  '((consult-jj-commit . consult-jj-modified-files-in-commit))))
             ;; Suspend the log in its file picker, rewrite the commit, then
             ;; immediately dispatch the same action from the resumed log.
             (define-key keys (kbd "<f8>")
                         (lambda () (interactive) (catch 'close-files (embark-dwim))))
             (should (equal (sort (catch 'files
                                    (ert-simulate-keys (kbd "<f8> <f6> <f5> <f7>")
                                                       (consult-jj-log "dest")))
                                  #'string-lessp)
                            '("added" "existing")))))
       (unless had-embark (consult-jj-embark-mode -1))
       (unless had-vertico (vertico-mode -1))))))

(ert-deftest consult-jj-log-keeps-author-narrowing-across-refresh-and-expansion ()
  (consult-jj-test--with-squash-repo
   (consult-jj-jj-run root "metaedit" "--author" "Other <other@example.org>"
                      "-m" "Other author")
   (consult-jj-jj-run root "describe" "dest" "-m" "Older mine")
   (consult-jj-jj-run root "new" "-m" "Initial mine")
   (let ((consult-jj-log-revsets '("@ | @-" "@ | @- | @-- | @---"))
         (keys (make-sparse-keymap))
         observed)
     (define-key keys (kbd "<f5>")
                 (lambda ()
                   (interactive)
                   (push
                    (mapcar
                     (lambda (row)
                       (consult-jj-commit-description
                        (get-text-property 0 'consult-jj-commit row)))
                     (all-completions "" minibuffer-completion-table
                                      minibuffer-completion-predicate))
                    observed)))
     (define-key keys (kbd "<f6>")
                 (lambda ()
                   (interactive)
                   (consult-jj-jj-run root "new" "-m" "Refreshed mine")
                   (consult-jj-session-refresh-once root)))
     (define-key keys (kbd "<f7>")
                 (lambda () (interactive) (throw 'done (nreverse observed))))
     (should
      (equal
       (catch 'done
         (minibuffer-with-setup-hook
             (lambda ()
               (use-local-map (make-composed-keymap keys (current-local-map))))
           (ert-simulate-keys (kbd "m SPC <f5> <f6> <f5> M-+ <f5> DEL <f5> <f7>")
                              (consult-jj-log))))
       '(("Initial mine\n")
         ("Refreshed mine\n" "Initial mine\n")
         ("Refreshed mine\n" "Initial mine\n" "Older mine\n")
         ("Refreshed mine\n" "Initial mine\n" "Other author\n" "Older mine\n")))))))

(ert-deftest consult-jj-refreshed-file-picker-opens-added-file ()
  (consult-jj-test--with-squash-repo
   (let ((destination (car (consult-jj-collect-commits root "dest")))
         (consult-jj-view-file-buffer-name (generate-new-buffer-name " *jj test file*")))
     (unwind-protect
         (let ((buffer
                (minibuffer-with-setup-hook
                    (lambda ()
                      (use-local-map (copy-keymap (current-local-map)))
                      (local-set-key
                       (kbd "<f6>") (lambda () (interactive)
                                      (consult-jj-commit-squash "@" "dest" 'destination root))))
                  (ert-simulate-keys (kbd "<f6> a d d e d RET")
                                     (consult-jj-modified-files-in-commit destination)))))
           (with-current-buffer buffer (should (equal (buffer-string) "new file\n"))))
       (when-let* ((buffer (get-buffer consult-jj-view-file-buffer-name)))
         (kill-buffer buffer))))))

(ert-deftest consult-jj-refreshed-pickers-preview-rewritten-file-contents ()
  (skip-unless (require 'vertico nil t))
  (dolist (reader '(consult-jj-modified-files-in-commit consult-jj-modified-hunks-in-commit))
    (consult-jj-test--with-squash-repo
     (let ((destination (car (consult-jj-collect-commits root "dest")))
           (consult-jj-modified-files-preview-style 'visit)
           (consult-jj-modified-hunks-preview-style 'visit)
           (consult-preview-key 'any)
           (keys (make-sparse-keymap))
           (had-vertico (bound-and-true-p vertico-mode)))
       (define-key keys (kbd "<f6>")
                   (lambda () (interactive)
                     (consult-jj-commit-squash "@" "dest" 'destination root)))
       (define-key keys (kbd "<f9>") #'vertico-last)
       (define-key keys (kbd "<f7>")
                   (lambda () (interactive)
                     (throw 'preview (with-current-buffer
                                         (window-buffer (minibuffer-selected-window))
                                       (buffer-string)))))
       (unwind-protect
           (progn
             (vertico-mode 1)
             (let ((vertico-map (make-composed-keymap keys vertico-map)))
               (should (equal (catch 'preview
                                (ert-simulate-keys (kbd "e x i s t i n g <f6> <f9> <f7>")
                                                   (funcall reader destination)))
                              "after\n"))))
         (unless had-vertico (vertico-mode -1)))))))

(ert-deftest consult-jj-squash-prompts-with-current-destinations ()
  (skip-unless (require 'vertico nil t))
  (consult-jj-test--with-squash-repo
   (let ((keys (make-sparse-keymap))
         (had-vertico (bound-and-true-p vertico-mode)))
     (define-key keys (kbd "<f6>")
                 (lambda () (interactive)
                   (consult-jj-commit-describe "dest" "updated destination")))
     (define-key keys (kbd "<f7>")
                 (lambda () (interactive)
                   (should (equal (minibuffer-prompt) "Squash destination: "))
                   (throw 'destinations (all-completions "" minibuffer-completion-table))))
     (unwind-protect
         (progn
           (vertico-mode 1)
           (let ((vertico-map (make-composed-keymap keys vertico-map)))
             (should (seq-some
                      (lambda (row) (string-match-p "updated destination" row))
                      (catch 'destinations
                        (ert-simulate-keys (kbd "<f6> RET <f7>")
                                           (consult-jj-commit-squash nil nil 'destination root)))))))
       (unless had-vertico (vertico-mode -1))))))

(defun consult-jj-test--operation (root)
  "Return the current jj operation ID in ROOT."
  (consult-jj-jj-run root "op" "log" "-n1" "-T" "id" "--no-graph"))

(ert-deftest consult-jj-squash-rejects-ambiguous-destination-before-writing ()
  (consult-jj-test--with-squash-repo
   (let ((original (consult-jj-jj-resolve-single-revision "dest" root))
         (change (consult-jj-jj-revision-change-id "dest" root))
         (base (consult-jj-test--operation root)))
     ;; Concurrent rewrites give the selected destination two visible successors.
     (consult-jj-jj-run root "describe" "-r" original "-m" "left")
     (consult-jj-jj-run root "--at-operation" base "describe" "-r" original "-m" "right")
     (should (= 2 (length (consult-jj-collect-commits root (format "change_id(%s)" change)))))
     (let ((before (consult-jj-test--operation root)))
       (should-error (consult-jj-commit-squash "@" original 'destination root)
                     :type 'user-error)
       (should (equal before (consult-jj-test--operation root)))))))

(defun consult-jj-test--files-after (commit action)
  "Return the file rows after running ACTION with COMMIT's file picker open."
  (let ((result
         (catch 'rows
           (minibuffer-with-setup-hook
               (lambda ()
                 (use-local-map (copy-keymap (current-local-map)))
                 (local-set-key
                  (kbd "<f6>")
                  (lambda () (interactive)
                    ;; Propagate command errors past the minibuffer's command loop.
                    (throw 'rows
                           (condition-case err
                               (progn (funcall action)
                                      (sort (all-completions "" minibuffer-completion-table)
                                            #'string-lessp))
                             (error (cons 'failed err)))))))
             (ert-simulate-keys (kbd "<f6>")
                                (consult-jj-modified-files-in-commit commit))))))
    (if (eq (car result) 'failed)
        (signal (cadr result) (cddr result))
      result)))

(ert-deftest consult-jj-file-picker-keeps-the-successor-it-already-followed ()
  (consult-jj-test--with-squash-repo
   (let ((original (car (consult-jj-collect-commits root "dest")))
         (base (consult-jj-test--operation root)))
     (should
      (equal
       (consult-jj-test--files-after
        original
        (lambda ()
          (consult-jj-commit-squash "@" "dest" 'destination root)
          ;; Introduce a sibling of the rewrite the picker already followed.
          (consult-jj-jj-run root "--at-operation" base "describe" "-r" "dest" "-m" "sibling")
          (consult-jj-commit-describe "@" "refresh")))
       '("added" "existing"))))))

(ert-deftest consult-jj-file-picker-clears-rows-when-source-becomes-ambiguous ()
  (consult-jj-test--with-squash-repo
   (let ((original (car (consult-jj-collect-commits root "dest")))
         (base (consult-jj-test--operation root)))
     (should-not
      (consult-jj-test--files-after
       original
       (lambda ()
         (consult-jj-jj-run root "describe" "-r" "dest" "-m" "left")
         (consult-jj-jj-run root "--at-operation" base "describe" "-r" "dest" "-m" "right")
         (consult-jj-commit-describe "@" "refresh")))))))

(provide 'consult-jj-live-refresh-test)
;;; consult-jj-live-refresh-test.el ends here
