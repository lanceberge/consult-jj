;;; consult-jj-git-test.el --- Git push tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise push against a local bare Git repository.

;;; Code:

(require 'ert)
(require 'ert-x)
(require 'consult-jj)

(defmacro consult-jj-git-test--with-remote (&rest body)
  "Run BODY in a temporary repository with a bare origin remote."
  (declare (indent 0))
  `(progn
     (skip-unless (and (executable-find consult-jj-jj-executable) (executable-find "git")))
     (ert-with-temp-directory dir
                              (let ((default-directory (expand-file-name "work/" dir))
                                    (remote (expand-file-name "origin" dir)))
                                (with-environment-variables (("JJ_CONFIG" null-device) ("XDG_CONFIG_HOME" dir)
                                                             ("JJ_USER" "Test") ("JJ_EMAIL" "test@example.org"))
                                  (should (zerop (let ((default-directory dir))
                                                   (process-file "git" nil nil nil "init" "--bare" remote))))
                                  (consult-jj-jj-run dir "git" "init" "--colocate" default-directory)
                                  ;; Keep pushed commits mutable so jj does not create a child itself.
                                  (consult-jj-git-test--jj "config" "set" "--repo"
                                                           "revset-aliases.'immutable_heads()'" "root()")
                                  (consult-jj-git-test--jj "git" "remote" "add" "origin" remote)
                                  ,@body)))))

(defun consult-jj-git-test--jj (&rest args)
  "Run jj with ARGS in the test repository."
  (apply #'consult-jj-jj-run default-directory args))

(defun consult-jj-git-test--id (revision)
  "Return the commit ID of REVISION in the test repository."
  (consult-jj-git-test--jj "log" "-G" "-r" revision "-T" "commit_id"))

(ert-deftest consult-jj-git-push-creates-child-of-described-commit ()
  (consult-jj-git-test--with-remote
   (consult-jj-git-test--jj "describe" "-m" "Ready to push")
   (consult-jj-git-test--jj "bookmark" "create" "topic")
   (let ((target (car (consult-jj-collect-commits default-directory "@"))))
     (consult-jj-git-push target)
     (should (equal (consult-jj-git-test--id "@- & topic@origin")
                    (consult-jj-commit-commit-id target))))))

(ert-deftest consult-jj-git-push-notifies-when-jj-creates-child ()
  (consult-jj-git-test--with-remote
   (consult-jj-git-test--jj "config" "set" "--repo"
                            "revset-aliases.'immutable_heads()'" "remote_bookmarks()")
   (consult-jj-git-test--jj "describe" "-m" "Ready to push")
   (consult-jj-git-test--jj "bookmark" "create" "topic")
   (let* ((target (car (consult-jj-collect-commits default-directory "@")))
          notifications
          (consult-jj-commit-modified-hook
           (list (lambda () (push consult-jj-commit-modified-root notifications)))))
     (consult-jj-git-push target)
     (should (equal (consult-jj-git-test--id "@- & topic@origin")
                    (consult-jj-commit-commit-id target)))
     (should (equal notifications (list (consult-jj-project-root)))))))

(ert-deftest consult-jj-git-push-creates-child-after-default-push ()
  (consult-jj-git-test--with-remote
   (consult-jj-git-test--jj "describe" "-m" "Published")
   (consult-jj-git-test--jj "bookmark" "create" "topic")
   (consult-jj-git-test--jj "git" "push" "-b" "topic")
   (consult-jj-git-test--jj "new" "-m" "Next version")
   (consult-jj-git-test--jj "bookmark" "set" "topic" "-r" "@")
   (let ((pushed (consult-jj-git-test--id "@")))
     (call-interactively #'consult-jj-git-push)
     (should (equal (consult-jj-git-test--id "@- & topic@origin") pushed)))))

(ert-deftest consult-jj-git-push-keeps-existing-child ()
  (consult-jj-git-test--with-remote
   (consult-jj-git-test--jj "describe" "-m" "Ready to push")
   (consult-jj-git-test--jj "bookmark" "create" "topic")
   (consult-jj-git-test--jj "new" "-m" "Work in progress")
   (let ((target (car (consult-jj-collect-commits default-directory "topic")))
         (child (consult-jj-git-test--id "@")))
     (consult-jj-git-test--jj "new" "root()" "-m" "Unrelated work")
     (let ((working-copy (consult-jj-git-test--id "@")))
       (consult-jj-git-push target)
       (should (equal (consult-jj-git-test--id "topic@origin")
                      (consult-jj-commit-commit-id target)))
       (should (equal (consult-jj-git-test--id "(topic@origin)+") child))
       (should (equal (consult-jj-git-test--id "@") working-copy))))))

(ert-deftest consult-jj-git-push-creates-child-of-newly-described-commit ()
  (consult-jj-git-test--with-remote
   (consult-jj-git-test--jj "bookmark" "create" "topic")
   (let ((target (car (consult-jj-collect-commits default-directory "@")))
         (consult-jj-description-style 'prompt)
         (consult-jj-description-function nil))
     (cl-letf (((symbol-function 'read-from-minibuffer)
                (lambda (&rest _) "Entered description")))
       (consult-jj-git-push target))
     (should (equal (consult-jj-git-test--jj "log" "-G" "-r" "topic@origin"
                                             "-T" "description")
                    "Entered description\n"))
     (should (equal (consult-jj-git-test--id "@-") (consult-jj-git-test--id "topic@origin"))))))

(ert-deftest consult-jj-git-push-leaves-working-copy-on-no-op ()
  (consult-jj-git-test--with-remote
   (consult-jj-git-test--jj "describe" "-m" "Published")
   (consult-jj-git-test--jj "bookmark" "create" "topic")
   (consult-jj-git-test--jj "git" "push" "-b" "topic")
   (let ((target (car (consult-jj-collect-commits default-directory "@"))))
     (consult-jj-git-push target)
     (should (equal (consult-jj-git-test--id "@") (consult-jj-git-test--id "topic@origin"))))))

(ert-deftest consult-jj-git-push-to-selected-remote-creates-one-child-for-shared-tip ()
  (consult-jj-git-test--with-remote
   (consult-jj-git-test--jj "describe" "-m" "Published")
   (consult-jj-git-test--jj "bookmark" "create" "topic" "other")
   (consult-jj-git-test--jj "git" "push" "-b" "topic" "-b" "other")
   (consult-jj-git-test--jj "new" "topic" "-m" "Topic update")
   (consult-jj-git-test--jj "bookmark" "set" "other" "-r" "@")
   (consult-jj-git-test--jj "bookmark" "set" "topic" "-r" "@")
   (let ((origin (car (consult-jj-collect-git-remotes default-directory)))
         (pushed (consult-jj-git-test--id "@")))
     (consult-jj-git-push origin)
     (should (equal (consult-jj-git-test--id "@- & topic@origin & other@origin") pushed))
     (should (equal (consult-jj-git-test--id "(topic@origin)+") (consult-jj-git-test--id "@"))))))

(provide 'consult-jj-git-test)
;;; consult-jj-git-test.el ends here
