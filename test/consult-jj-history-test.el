;;; consult-jj-history-test.el --- Operation and evolution history tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'ert-x)
(require 'consult-jj)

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
             (dolist (name (list consult-jj-op-show-buffer-name consult-jj-op-diff-buffer-name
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

(provide 'consult-jj-history-test)
;;; consult-jj-history-test.el ends here
