;;; consult-jj-ediff.el --- Compare Jujutsu revisions in Ediff -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Use the directional diff browser or compare specific files across revisions.

;;; Code:

(require 'consult-jj)
(require 'ediff)

(defvar consult-jj-ediff-previous-winconf nil
  "Saved window configuration, bound during `consult-jj-ediff-quit-hook'.")

(defun consult-jj-ediff-restore-previous-winconf ()
  "Restore the window configuration saved for this consult-jj comparison."
  (set-window-configuration consult-jj-ediff-previous-winconf))

(defcustom consult-jj-ediff-quit-hook '(consult-jj-ediff-restore-previous-winconf)
  "Hook run after quitting a consult-jj Ediff session and cleaning its buffers.
Consult-jj uses this hook in place of the user's `ediff-quit-hook'."
  :type 'hook
  :options '(consult-jj-ediff-restore-previous-winconf)
  :group 'consult-jj)

;;;###autoload
(defun consult-jj-ediff (&optional from to)
  "Browse the directional diff from FROM to TO and open a file in Ediff.
Prompt for either missing revision as in `consult-jj-diff'."
  (interactive)
  (consult-jj-diff--with-revisions
   from to (lambda () (consult-jj-diff--browse-files #'consult-jj-ediff--open-files))))

;;;###autoload
(defun consult-jj-ediff-file (&optional files from to)
  "Open an Ediff session for each of FILES between FROM and TO.
Interactively, use the visited file and prompt for both revisions.
With a prefix or without a visited file, call `consult-jj-find-file-command'
first.  FILES accepts one path, modified file, or conflicted file, or a
list of those targets."
  (interactive)
  (consult-jj-diff--with-files files from to #'consult-jj-ediff--open-files))

(defun consult-jj-ediff--open-files (files)
  "Open one independent Ediff session per member of FILES."
  (let ((origin (current-window-configuration)))
    (pcase-dolist (`(,left . ,right) (consult-jj-diff--resolve-files files))
      (consult-jj-ediff--session
       consult-jj-diff--from consult-jj-diff--to
       (when left (cons left (consult-jj-jj--file-contents
                              consult-jj-diff--root consult-jj-diff--from left)))
       (when right (cons right (consult-jj-jj--file-contents
                                consult-jj-diff--root consult-jj-diff--to right)))
       origin))))

(defun consult-jj-ediff--session (from to left right &optional origin)
  "Compare snapshots LEFT and RIGHT labeled FROM and TO.
Each snapshot is (PATH . CONTENTS), or nil for an absent file.
ORIGIN defaults to the current window configuration."
  (let ((configuration (or origin (current-window-configuration)))
        buffers started)
    (unwind-protect
        (progn
          (cl-mapc
           (lambda (label snapshot)
             (let* ((path (car snapshot))
                    (buffer (generate-new-buffer
                             (format "*jj %s:%s*" label (or path "(absent)")))))
               (push buffer buffers)
               (if path
                   (consult-jj--file-content-buffer (cdr snapshot) path default-directory buffer)
                 (with-current-buffer buffer (setq buffer-read-only t)))))
           (list from to) (list left right))
          (ediff-buffers
           (cadr buffers) (car buffers)
           (list (lambda ()
                   (setq-local ediff-quit-hook '(ediff-cleanup-mess))
                   (add-hook 'ediff-after-quit-hook-internal
                             (lambda ()
                               (mapc #'kill-buffer buffers)
                               (let ((consult-jj-ediff-previous-winconf configuration))
                                 (run-hooks 'consult-jj-ediff-quit-hook)))
                             nil t))))
          (setq started t))
      (unless started (mapc #'kill-buffer buffers)))))

;; jj can rebase the old tree for an operation interdiff.  Retain the
;; directories supplied by its formatter until the user selects a file.
(defconst consult-jj-ediff--retain-trees
  '(let* ((destination (pop command-line-args-left))
          (pair (make-temp-file (expand-file-name "pair-" destination) t)))
     (rename-file (pop command-line-args-left) (expand-file-name "left" pair))
     (rename-file (pop command-line-args-left) (expand-file-name "right" pair))
     (princ (concat (string 0) (file-name-nondirectory pair) (string 0))))
  "Batch Emacs form run once per change by jj's directory diff formatter.")

(defun consult-jj-ediff--diff-trees (root command directory)
  "Run jj COMMAND under ROOT, staging its pairs of trees in DIRECTORY."
  (let* ((local-dir (file-local-name directory))
         (program (if (file-remote-p root) "emacs"
                    (expand-file-name invocation-name invocation-directory)))
         (args (vector "-Q" "--batch" "--eval" (prin1-to-string consult-jj-ediff--retain-trees)
                       local-dir "$left" "$right"))
         ;; jj can return success after a formatter failure and report the
         ;; missing diff only on stderr.  Require a clean export here.
         (output
          (consult-jj-jj--stdout
           root (append
                 command
                 (list "--tool" "consult-ediff"
                       "--config" "templates.commit_summary='\"\\0commit:\" ++ commit_id ++ \"\\0\"'"
                       "--config" "merge-tools.consult-ediff.diff-invocation-mode='dir'"
                       "--config" "merge-tools.consult-ediff.diff-expected-exit-codes=[0]"
                       "--config" (concat "merge-tools.consult-ediff.program=" (json-serialize program))
                       "--config" (concat "merge-tools.consult-ediff.diff-args=" (json-serialize args))))
           t))
         commit trees)
    ;; Only framed records come from our template and formatter.  In a
    ;; rewritten change either commit header identifies the comparison.
    (cl-loop for (_ record) on (split-string output "\0") by #'cddr
             while record do
             (cond ((string-prefix-p "commit:" record) (setq commit (substring record 7)))
                   ((string-match-p (rx string-start "pair-" (+ alnum) string-end) record)
                    (push (cons commit (expand-file-name record directory)) trees))))
    (nreverse trees)))

(defun consult-jj-ediff--tree-files (directory)
  "Return a table of relative paths and their files in DIRECTORY.
A symlink is a leaf even if its target is a directory."
  (let ((files (make-hash-table :test #'equal)))
    (dolist (file (directory-files-recursively directory "" t))
      (when (or (file-symlink-p file) (not (file-directory-p file)))
        (puthash (file-relative-name file directory) file files)))
    files))

(cl-defstruct (consult-jj-operation-file (:constructor consult-jj-operation-file-create))
  "A changed path staged by Jujutsu for an operation comparison."
  path left right from to)

(defun consult-jj-ediff--operation-files (trees from to)
  "Build candidates from the staged TREES for comparing FROM and TO."
  (let ((index 0) candidates)
    (pcase-dolist (`(,commit . ,directory) trees)
      (let ((left (consult-jj-ediff--tree-files (expand-file-name "left" directory)))
            (right (consult-jj-ediff--tree-files (expand-file-name "right" directory))))
        (dolist (path (sort (delete-dups (append (hash-table-keys left) (hash-table-keys right)))
                            #'string<))
          (let ((label (format "%s  %.12s" path commit)))
            (push (propertize (consult--tofu-append label (cl-incf index))
                              'consult-jj-operation-file
                              (consult-jj-operation-file-create
                               :path path :left (gethash path left) :right (gethash path right)
                               :from from :to to))
                  candidates)))))
    (nreverse candidates)))

(defun consult-jj-ediff--staged-file (path file)
  "Read FILE as a snapshot named PATH, or return nil for an absent side."
  (when file
    (cons path (or (file-symlink-p file)
                   (with-temp-buffer
                     (set-buffer-multibyte nil)
                     (insert-file-contents-literally file)
                     (decode-coding-string (buffer-string) 'undecided))))))

(defun consult-jj-ediff--git-mode (file)
  "Return the Git mode of staged FILE, or nil for an absent side."
  (when file
    (cond ((file-symlink-p file) "120000")
          ((zerop (logand (file-modes file) #o100)) "100644")
          (t "100755"))))

(defun consult-jj-ediff--operation-section (file)
  "Capture FILE before its staged trees are cleaned up, for export and Ediff."
  (let* ((path (consult-jj-operation-file-path file))
         (left-file (consult-jj-operation-file-left file))
         (right-file (consult-jj-operation-file-right file))
         (left (consult-jj-ediff--staged-file path left-file))
         (right (consult-jj-ediff--staged-file path right-file))
         (from (consult-jj-operation-file-from file))
         (to (consult-jj-operation-file-to file)))
    (propertize (consult-jj--snapshot-diff path (cdr left) (cdr right)
                                           (consult-jj-ediff--git-mode left-file)
                                           (consult-jj-ediff--git-mode right-file))
                'consult-jj-ediff (lambda () (consult-jj-ediff--session from to left right)))))

(defun consult-jj-ediff--staged-comparison (root command commit old new from to)
  "Ediff OLD and NEW for COMMIT from jj COMMAND in ROOT.
Label the two sides FROM and TO."
  (let* ((default-directory root)
         (directory (make-nearby-temp-file "consult-jj-ediff-" t)))
    (unwind-protect
        (let* ((trees (consult-jj-ediff--diff-trees root command directory))
               (pair (if commit (cdr (assoc commit trees)) (cdar trees))))
          (unless pair (user-error "No comparison for %s" (or new old)))
          (cl-flet ((snapshot (side path)
                      (when path
                        (let ((file (expand-file-name (concat side "/" path) pair)))
                          (when (or (file-exists-p file) (file-symlink-p file))
                            (consult-jj-ediff--staged-file path file))))))
            (consult-jj-ediff--session from to (snapshot "left" old) (snapshot "right" new))))
      (delete-directory directory t))))

(defun consult-jj-ediff--operations (root from to)
  "Compare a changed file between operations FROM and TO under ROOT."
  (let* ((default-directory root)
         (directory (make-nearby-temp-file "consult-jj-ediff-" t)))
    (unwind-protect
        (let* ((trees (consult-jj-ediff--diff-trees
                       root (list "--ignore-working-copy" "op" "diff" "--no-graph"
                                  "--from" from "--to" to) directory))
               (candidates (consult-jj-ediff--operation-files trees from to)))
          (if (null candidates)
              (message "No changed files between these operations.")
            (when-let* ((choice (consult--read candidates
                                               :prompt "Operation diff file: "
                                               :category 'consult-jj-operation-file
                                               :require-match t :sort nil))
                        (row (car (member choice candidates)))
                        (file (get-text-property 0 'consult-jj-operation-file row))
                        (path (consult-jj-operation-file-path file)))
              (consult-jj-ediff--session
               from to (consult-jj-ediff--staged-file path (consult-jj-operation-file-left file))
               (consult-jj-ediff--staged-file path (consult-jj-operation-file-right file))))))
      (delete-directory directory t))))

(provide 'consult-jj-ediff)
;;; consult-jj-ediff.el ends here
