;;; consult-jj-revset-test.el --- Live revset reader tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'ert-x)
(require 'consult-jj)

(defun consult-jj-revset-test--wait (predicate)
  "Wait for PREDICATE while Emacs processes timers and subprocess output."
  (let ((deadline (+ (float-time) 3)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (should (funcall predicate))))

(defun consult-jj-revset-test--rows ()
  (all-completions "" minibuffer-completion-table minibuffer-completion-predicate))

(defun consult-jj-revset-test--drive (command interaction &optional keys)
  "Run COMMAND, type KEYS, then execute INTERACTION in its active minibuffer."
  (let ((consult-async-input-debounce 0.01)
        (consult-async-input-throttle 0)
        (consult-jj-log-preview-style 'none)
        failure)
    (unwind-protect
        (catch 'failed
          (minibuffer-with-setup-hook
              (lambda ()
                (add-hook 'pre-command-hook
                          (lambda ()
                            (when (eq this-command 'move-end-of-line)
                              ;; Deliver assertion failures outside the command loop.
                              (condition-case err
                                  (let (unread-command-events) (funcall interaction))
                                (error (setq failure err) (throw 'failed nil)))))
                          nil t))
            (ert-simulate-keys (vconcat keys (kbd "C-e")) (funcall command))))
      (when failure (signal (car failure) (cdr failure))))))

(ert-deftest consult-jj-revset-reads-a-matching-commit ()
  (skip-unless (executable-find consult-jj-jj-executable))
  (ert-with-temp-directory root
                           (let ((default-directory root))
                             (consult-jj-jj-run root "git" "init")
                             (consult-jj-jj-run root "describe" "-m" "previous")
                             (consult-jj-jj-run root "new" "-m" "current")
                             (let ((chosen
                                    (consult-jj-revset-test--drive
                                     (lambda () (consult-jj-read-revset-commit root))
                                     (lambda ()
                                       (should (equal (minibuffer-prompt) "Revset: "))
                                       (should consult-jj-revset-minibuffer-mode)
                                       (should (equal (minibuffer-contents) ""))
                                       (should-not (consult-jj-revset-test--rows))
                                       (insert "@ | @-")
                                       (consult-jj-revset-test--wait
                                        (lambda () (= (length (consult-jj-revset-test--rows)) 2)))
                                       (let* ((rows (consult-jj-revset-test--rows))
                                              (commits (mapcar (lambda (row)
                                                                 (get-text-property 0 'consult-jj-commit row))
                                                               rows)))
                                         (should (equal (mapcar #'consult-jj-commit-description commits)
                                                        '("current\n" "previous\n")))
                                         (delete-minibuffer-contents)
                                         (insert (cadr rows))
                                         (exit-minibuffer))))))
                               (should (equal (consult-jj-commit-description chosen) "previous\n"))))))

(defun consult-jj-revset-test--message ()
  "Return overlay text shown beside the expression."
  (mapconcat (lambda (ov) (or (overlay-get ov 'after-string) ""))
             (overlays-in (point-min) (point-max)) ""))

(ert-deftest consult-jj-revset-distinguishes-invalid-empty-and-matching-expressions ()
  (skip-unless (executable-find consult-jj-jj-executable))
  (ert-with-temp-directory root
                           (consult-jj-jj-run root "git" "init")
                           (catch 'verified
                             (consult-jj-revset-test--drive
                              (lambda () (consult-jj-read-revset-commit root))
                              (lambda ()
                                (insert "none()")
                                (consult-jj-revset-test--wait
                                 (lambda () (string-match-p "No matching commits" (consult-jj-revset-test--message))))
                                (should-not (consult-jj-revset-test--rows))
                                (delete-minibuffer-contents)
                                (insert "(@")
                                (consult-jj-revset-test--wait
                                 (lambda () (string-match-p "Syntax error" (consult-jj-revset-test--message))))
                                (should (equal (minibuffer-contents) "(@"))
                                (should-not (consult-jj-revset-test--rows))
                                (insert ")")
                                (consult-jj-revset-test--wait #'consult-jj-revset-test--rows)
                                (should-not (string-match-p "Syntax error" (consult-jj-revset-test--message)))
                                (delete-minibuffer-contents)
                                (consult-jj-revset-test--wait (lambda () (null (consult-jj-revset-test--rows))))
                                (should-not (string-match-p "Syntax error\\|No matching commits"
                                                            (consult-jj-revset-test--message)))
                                (throw 'verified t))))))

(ert-deftest consult-jj-revset-supersedes-a-running-query ()
  (skip-unless (executable-find consult-jj-jj-executable))
  (ert-with-temp-directory root
                           (consult-jj-jj-run root "git" "init")
                           (let ((jj (executable-find consult-jj-jj-executable))
                                 (consult-jj-jj-executable (expand-file-name "slow-jj" root)))
                             (with-temp-file consult-jj-jj-executable
                               (insert "#!/bin/sh\n"
                                       "for arg do\n"
                                       "  if [ \"$arg\" = slow ]; then\n"
                                       "    touch started\n"
                                       "    sleep 0.5\n"
                                       "    touch finished\n"
                                       "    echo 'Obsolete query failed' >&2\n"
                                       "    exit 1\n"
                                       "  fi\n"
                                       "done\n"
                                       "exec " (shell-quote-argument jj) " \"$@\"\n"))
                             (set-file-modes consult-jj-jj-executable #o700)
                             (catch 'verified
                               (consult-jj-revset-test--drive
                                (lambda () (consult-jj-read-revset-commit root))
                                (lambda ()
                                  (insert "slow")
                                  (consult-jj-revset-test--wait
                                   (lambda () (file-exists-p (expand-file-name "started" root))))
                                  (should-not (file-exists-p (expand-file-name "finished" root)))
                                  (delete-minibuffer-contents)
                                  (insert "@")
                                  (consult-jj-revset-test--wait #'consult-jj-revset-test--rows)
                                  (accept-process-output nil 0.6)
                                  (should (= 1 (length (consult-jj-revset-test--rows))))
                                  (should-not (string-match-p "Obsolete" (consult-jj-revset-test--message)))
                                  (throw 'verified t)))))))

(ert-deftest consult-jj-revset-visits-one-commit-for-a-bookmark-and-tag-union ()
  (skip-unless (executable-find consult-jj-jj-executable))
  (ert-with-temp-directory root
                           (let* ((default-directory root)
                                  (project-find-functions (list (lambda (dir) (cons 'transient dir))))
                                  visited
                                  (consult-jj-log-visit-function (lambda (id) (setq visited id))))
                             (consult-jj-jj-run root "git" "init")
                             (consult-jj-jj-run root "bookmark" "create" "feature")
                             (consult-jj-jj-run root "tag" "set" "v1" "-r" "@")
                             (with-temp-file (expand-file-name ".jj/alias.toml" root)
                               (insert "[revset-aliases]\nnamed = 'feature | v1'\n"))
                             (with-environment-variables (("JJ_CONFIG" (expand-file-name ".jj/alias.toml" root)))
                               (let ((id (consult-jj-jj-run root "log" "-r" "feature" "--no-graph" "-T" "commit_id")))
                                 (consult-jj-revset-test--drive
                                  (lambda () (call-interactively #'consult-jj-revset))
                                  (lambda ()
                                    (insert "named")
                                    (consult-jj-revset-test--wait #'consult-jj-revset-test--rows)
                                    (pcase-let ((`(,row) (consult-jj-revset-test--rows)))
                                      (let ((commit (get-text-property 0 'consult-jj-commit row)))
                                        (should (member "feature" (consult-jj-commit-bookmarks commit)))
                                        (should (member "v1" (consult-jj-commit-tags commit))))
                                      (delete-minibuffer-contents)
                                      (insert row)
                                      (exit-minibuffer))))
                                 (should (equal visited id)))))))

(ert-deftest consult-jj-revset-types-literal-spaces-and-narrows-explicitly ()
  (skip-unless (executable-find consult-jj-jj-executable))
  (ert-with-temp-directory root
    (with-environment-variables (("JJ_CONFIG" null-device)
                                 ("JJ_USER" "Test")
                                 ("JJ_EMAIL" "test@example.org"))
      (consult-jj-jj-run root "git" "init")
      (consult-jj-jj-run root "metaedit" "--author" "Other <other@example.org>"
                         "-m" "Other author")
      (consult-jj-jj-run root "bookmark" "create" "b")
      (consult-jj-jj-run root "new" "-m" "My commit")
      (dolist (prefix '("C-c C-n" "C-c C-o"))
        (let ((consult-jj-revset-narrow-key prefix))
          (pcase-dolist (`(,keys . ,expected)
                         `(("" "My commit\n" "Other author\n")
                           (,(concat prefix " b") "Other author\n")
                           (,(concat prefix " m") "My commit\n")
                           (,(concat prefix " m " prefix " SPC")
                            "My commit\n" "Other author\n")))
            (catch 'verified
              (consult-jj-revset-test--drive
               (lambda () (consult-jj-read-revset-commit root))
               (lambda ()
                 (should (equal (minibuffer-contents-no-properties) "b | @"))
                 (consult-jj-revset-test--wait
                  (lambda ()
                    (equal
                     (mapcar (lambda (row)
                               (consult-jj-commit-description
                                (get-text-property 0 'consult-jj-commit row)))
                             (consult-jj-revset-test--rows))
                     expected)))
                 (throw 'verified t))
               (kbd (concat "b SPC | SPC @ " keys))))))))))

(ert-deftest consult-jj-revset-reads-log-output-alongside-a-snapshot-warning ()
  (skip-unless (executable-find consult-jj-jj-executable))
  (ert-with-temp-directory root
                           (consult-jj-jj-run root "git" "init")
                           (let ((config (expand-file-name ".jj/snapshot.toml" root)))
                             (with-temp-file config (insert "[snapshot]\nmax-new-file-size = 1\n"))
                             (with-temp-file (expand-file-name "{large}.txt" root) (insert "too large"))
                             (with-environment-variables (("JJ_CONFIG" config))
                               (catch 'verified
                                 (consult-jj-revset-test--drive
                                  (lambda () (consult-jj-read-revset-commit root))
                                  (lambda ()
                                    (insert "@")
                                    (consult-jj-revset-test--wait #'consult-jj-revset-test--rows)
                                    (should (= 1 (length (consult-jj-revset-test--rows))))
                                    (throw 'verified t))))))))

(defmacro consult-jj-capfs-test--with-repo (root &rest body)
  "Run BODY in a revset completion fixture whose repository is ROOT."
  (declare (indent 1) (debug (symbolp body)))
  `(progn
     (require 'consult-jj-capfs)
     (skip-unless (executable-find consult-jj-jj-executable))
     (ert-with-temp-directory ,root
                              (consult-jj-jj-run ,root "git" "init")
                              (let ((consult-jj-revset-minibuffer-mode-hook nil)
                                    (consult-jj-capfs-mode nil))
                                (consult-jj-capfs-mode 1)
                                ,@body))))

(ert-deftest consult-jj-capfs-completes-a-bookmark-and-selects-the-matching-commit ()
  (consult-jj-capfs-test--with-repo root
                                    (consult-jj-jj-run root "bookmark" "create" "main")
                                    (consult-jj-jj-run root "new" "-m" "login")
                                    (consult-jj-jj-run root "bookmark" "create" "feature-login")
                                    (let ((selected
                                           (consult-jj-revset-test--drive
                                            (lambda () (consult-jj-read-revset-commit root))
                                            (lambda ()
                                              (should (equal (minibuffer-contents-no-properties) "main..feature-login"))
                                              (consult-jj-revset-test--wait #'consult-jj-revset-test--rows)
                                              (let ((row (car (consult-jj-revset-test--rows))))
                                                (delete-minibuffer-contents)
                                                (insert row)
                                                (exit-minibuffer)))
                                            (kbd "m a i n . . f e a t u r e - TAB"))))
                                      (should (equal (consult-jj-commit-description selected) "login\n")))))

(ert-deftest consult-jj-capfs-offers-bookmarks-and-tags-sharing-a-prefix ()
  (consult-jj-capfs-test--with-repo root
                                    (consult-jj-jj-run root "bookmark" "create" "rel-one")
                                    (consult-jj-jj-run root "tag" "set" "rel-two" "-r" "@")
                                    (catch 'verified
                                      (consult-jj-revset-test--drive
                                       (lambda () (consult-jj-read-revset-commit root))
                                       (lambda ()
                                         (insert "roots(rel)")
                                         (backward-char)
                                         (let ((completion-in-region-function
                                                (lambda (beg end table pred)
                                                  (should (equal (buffer-substring beg end) "rel"))
                                                  (should (equal (sort (all-completions "rel" table pred) #'string<)
                                                                 '("rel-one" "rel-two"))))))
                                           (completion-at-point))
                                         (insert "-t")
                                         (completion-at-point)
                                         (should (equal (minibuffer-contents-no-properties) "roots(rel-two)"))
                                         (throw 'verified t))))))

(ert-deftest consult-jj-capfs-quotes-a-completed-revset-symbol ()
  (consult-jj-capfs-test--with-repo root
                                    (consult-jj-jj-run root "bookmark" "create" "\"release-\"")
                                    (catch 'verified
                                      (consult-jj-revset-test--drive
                                       (lambda () (consult-jj-read-revset-commit root))
                                       (lambda ()
                                         (should (equal (minibuffer-contents-no-properties) "roots(\"release-\")"))
                                         (consult-jj-revset-test--wait #'consult-jj-revset-test--rows)
                                         (throw 'verified t))
                                       (kbd "r o o t s ( r e l ) C-b TAB")))))

(ert-deftest consult-jj-capfs-preserves-operators-around-dotted-reference ()
  (consult-jj-capfs-test--with-repo root
                                    (consult-jj-jj-run root "tag" "set" "rel.v1" "-r" "@")
                                    (catch 'verified
                                      (consult-jj-revset-test--drive
                                       (lambda () (consult-jj-read-revset-commit root))
                                       (lambda ()
                                         (should (equal (minibuffer-contents-no-properties) "@..rel.v1-"))
                                         (throw 'verified t))
                                       (kbd "@ . . r e l . v - C-b TAB")))))

(ert-deftest consult-jj-capfs-completes-an-already-quoted-symbol ()
  (consult-jj-capfs-test--with-repo root
                                    (consult-jj-jj-run root "bookmark" "create" "topic-branch")
                                    (dolist (quote '("\"" "'"))
                                      (catch 'verified
                                        (consult-jj-revset-test--drive
                                         (lambda () (consult-jj-read-revset-commit root))
                                         (lambda ()
                                           (should (equal (minibuffer-contents-no-properties)
                                                          (concat "(" quote "topic-branch" quote ")")))
                                           (consult-jj-revset-test--wait #'consult-jj-revset-test--rows)
                                           (throw 'verified t))
                                         (kbd (concat "( " quote " t o p " quote " ) C-b C-b TAB")))))))

(ert-deftest consult-jj-capfs-respects-provider-order-and-minibuffer-locality ()
  (require 'consult-jj-capfs)
  (let* ((consult-jj-revset-minibuffer-mode-hook nil)
         (consult-jj-capfs-mode nil)
         seen
         (first (lambda () (push 'first seen) nil))
         (second (lambda () (push 'second seen) nil))
         (local (lambda () (push 'local seen) nil))
         (inherited (lambda () (push 'inherited seen) nil)))
    (cl-letf (((default-value 'completion-at-point-functions) (list inherited)))
      (consult-jj-capfs-mode 1)
      (dolist (providers (list (list first second) (list second first)))
        (let ((consult-jj-capfs-revset-functions providers))
          (catch 'verified
            (consult-jj-revset-test--drive
             (lambda () (consult-jj-read-revset-commit default-directory))
             (lambda ()
               (add-hook 'completion-at-point-functions local nil t)
               (consult-jj-revset-minibuffer-mode 1)
               (setq seen nil)
               (completion-at-point)
               (should (equal (nreverse seen)
                              (append '(local) (if (eq (car providers) first)
                                                   '(first second) '(second first))
                                      '(inherited))))
               (throw 'verified t))))))
      (cl-flet ((check-inactive (reader)
                  (catch 'verified
                    (consult-jj-revset-test--drive
                     reader
                     (lambda ()
                       (should-not consult-jj-capfs-minibuffer-mode)
                       (should-not (memq #'consult-jj-capfs-revset-references
                                         completion-at-point-functions))
                       (throw 'verified t))))))
        (check-inactive (lambda () (read-from-minibuffer "Unrelated: ")))
        (consult-jj-capfs-mode -1)
        (check-inactive (lambda () (consult-jj-read-revset-commit default-directory))))
      (should (equal (default-value 'completion-at-point-functions) (list inherited))))))

(defun consult-jj-capfs-test--choose (label)
  "Choose LABEL from Consult's completion-at-point menu."
  (let ((completion-in-region-function #'consult--in-region)
        (completing-read-function
         (lambda (_prompt table predicate _require-match initial &rest _)
           (let ((choices (completion-all-completions initial table predicate (length initial))))
             (when choices (setcdr (last choices) nil))
             (car (should (member label choices)))))))
    (completion-at-point)))

(ert-deftest consult-jj-capfs-selects-a-quoted-name-sharing-a-longer-prefix ()
  (consult-jj-capfs-test--with-repo root
                                    (consult-jj-jj-run root "describe" "-m" "short name")
                                    (consult-jj-jj-run root "bookmark" "create" "\"release-\"")
                                    (consult-jj-jj-run root "new" "-m" "long name")
                                    (consult-jj-jj-run root "bookmark" "create" "release-next")
                                    (catch 'verified
                                      (consult-jj-revset-test--drive
                                       (lambda () (consult-jj-read-revset-commit root))
                                       (lambda ()
                                         (consult-jj-capfs-test--choose "\"release-\"")
                                         (should (equal (minibuffer-contents-no-properties) "\"release-\""))
                                         (consult-jj-revset-test--wait #'consult-jj-revset-test--rows)
                                         (let ((commit (get-text-property 0 'consult-jj-commit
                                                                          (car (consult-jj-revset-test--rows)))))
                                           (should (equal (consult-jj-commit-description commit) "short name\n")))
                                         (throw 'verified t))
                                       (kbd "r e l")))))

(ert-deftest consult-jj-capfs-distinguishes-literal-at-from-remote-qualifier ()
  (consult-jj-capfs-test--with-repo root
                                    (consult-jj-jj-run root "describe" "-m" "remote target")
                                    (consult-jj-jj-run root "bookmark" "create" "feature")
                                    (consult-jj-jj-run root "new" "-m" "literal target")
                                    (consult-jj-jj-run root "bookmark" "create" "\"feature@git\"")
                                    (consult-jj-jj-run root "git" "export")
                                    (let ((consult-jj-show-git-bookmarks t))
                                      (dolist (case '(("\"feature@git\"" . "literal target\n")
                                                      ("feature@git" . "remote target\n")))
                                        (catch 'verified
                                          (consult-jj-revset-test--drive
                                           (lambda () (consult-jj-read-revset-commit root))
                                           (lambda ()
                                             (consult-jj-capfs-test--choose (car case))
                                             (should (equal (minibuffer-contents-no-properties) (car case)))
                                             (consult-jj-revset-test--wait #'consult-jj-revset-test--rows)
                                             (let ((commit (get-text-property 0 'consult-jj-commit
                                                                              (car (consult-jj-revset-test--rows)))))
                                               (should (equal (consult-jj-commit-description commit) (cdr case))))
                                             (throw 'verified t))
                                           (kbd "f e a")))))))

(provide 'consult-jj-revset-test)
;;; consult-jj-revset-test.el ends here
