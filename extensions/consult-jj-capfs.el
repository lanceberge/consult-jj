;;; consult-jj-capfs.el --- Completion at point for revset operands -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience
;; Package-Requires: ((emacs "29.1") (consult "2.0"))

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Enable `consult-jj-capfs-mode' to complete references with TAB while
;; editing a revset.  Customize `consult-jj-capfs-revset-functions' to
;; install your own completion-at-point functions in those minibuffers.

;;; Code:

(require 'cl-lib)
(require 'consult-jj-core)
(require 'consult-jj-log)
(require 'consult-jj-queries)

(defconst consult-jj-capfs--identifier
  (let ((part "[[:alnum:]_*/]+"))
    (concat part "\\(?:\\(?:[.+]\\|-+\\)" part "\\)*"))
  "Unquoted jj identifier.  Punctuation separates identifier parts.")

(defconst consult-jj-capfs--operand
  (let ((symbol (rx (or (regexp consult-jj-capfs--identifier)
                        (seq "\"" (* (or (not (in "\\\"")) (seq "\\" nonl))) (? "\""))
                        (seq "'" (* (not (in "'"))) (? "'"))))))
    (concat "\\(" symbol "\\(?:@\\(?:" symbol "\\)?\\)?\\)\\(?:-+\\|[.+]\\)?"))
  "A reference and any trailing punctuation.  Group 1 is the complete symbol.")

(defun consult-jj-capfs--references (delimiter)
  "Return bookmark and tag symbols, honoring an explicit quote DELIMITER."
  (let* ((name (pcase delimiter
                 (?\" "json(self.name())")
                 (?' "if(self.name().contains(\"'\"), self.name(), \"'\" ++ self.name().substr(0) ++ \"'\")")
                 (_ "self.name()")))
         (template (concat "if(self.present()"
                           (unless consult-jj-show-git-bookmarks
                             " && stringify(self.remote()) != \"git\"")
                           ", concat(" name ", if(self.remote(), \"@\" ++ self.remote()), \"\\0\"))")))
    (delete-dups
     (cl-loop for kind in '("bookmark" "tag")
              append (split-string
                      (consult-jj-jj-run default-directory kind "list" "--all-remotes"
                                         "--quiet" "--template" template)
                      "\0" t)))))

(defun consult-jj-capfs--bounds ()
  "Return the bounds of the revset identifier at point."
  (let ((pos (point)))
    (save-excursion
      (goto-char (minibuffer-prompt-end))
      (or (cl-loop while (re-search-forward consult-jj-capfs--operand nil t)
                   until (> (match-beginning 0) pos)
                   when (>= (match-end 0) pos)
                   ;; A typed trailing dash can start another identifier part.
                   ;; A dash after point is the revset parent operator.
                   return (cons (match-beginning 0) (max pos (match-end 1))))
          (cons pos pos)))))

(add-to-list 'completion-category-defaults
             '(consult-jj-revset-reference (styles substring)))

(defun consult-jj-capfs-revset-references ()
  "Complete a bookmark or tag operand at point, including its revset quoting."
  (pcase-let* ((`(,beg . ,end) (consult-jj-capfs--bounds))
               (references (consult-jj-capfs--references (char-after beg)))
               (table (lambda (string pred action)
                        (if (eq action 'metadata)
                            '(metadata (category . consult-jj-revset-reference))
                          (complete-with-action action references string pred))))
               (prefix (buffer-substring-no-properties beg (point))))
    ;; A quoted reference can match after its opening quote.  The usual
    ;; :exclusive 'no check in completion-at-point only tries literal prefixes.
    (when (completion-try-completion prefix table nil (length prefix))
      (list beg end table))))

(defcustom consult-jj-capfs-revset-functions '(consult-jj-capfs-revset-references)
  "Ordered completion-at-point functions to add to a revset minibuffer."
  :type '(repeat function)
  :group 'consult-jj)

(defvar consult-jj-capfs-minibuffer-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") #'completion-at-point)
    (define-key map (kbd "<tab>") #'completion-at-point)
    map)
  "Keymap active for revset operand completion.")

(define-minor-mode consult-jj-capfs-minibuffer-mode
  "Bind TAB to completion at point in this revset minibuffer."
  :lighter nil)

(defun consult-jj-capfs--setup ()
  "Install the configured CAPFs in the current revset minibuffer."
  (when consult-jj-revset-minibuffer-mode
    (dolist (function (reverse consult-jj-capfs-revset-functions))
      (add-hook 'completion-at-point-functions function nil t))
    (consult-jj-capfs-minibuffer-mode 1)))

;;;###autoload
(define-minor-mode consult-jj-capfs-mode
  "Enable TAB completion of revset operands in consult-jj minibuffers."
  :global t
  :group 'consult-jj
  (if consult-jj-capfs-mode
      (add-hook 'consult-jj-revset-minibuffer-mode-hook #'consult-jj-capfs--setup)
    (remove-hook 'consult-jj-revset-minibuffer-mode-hook #'consult-jj-capfs--setup)))

(provide 'consult-jj-capfs)
;;; consult-jj-capfs.el ends here
