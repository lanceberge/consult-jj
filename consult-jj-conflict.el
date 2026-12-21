;;; consult-jj-conflict.el --- Browse and resolve conflicts -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Track conflict snapshots, edit drafts and publish resolutions.

;;; Code:

(require 'cl-lib)
(require 'consult)
(require 'json)
(require 'seq)
(require 'smerge-mode)
(require 'subr-x)
(require 'consult-jj-core)
(require 'consult-jj-diff)
(require 'consult-jj-jj)
(require 'consult-jj-log)
(require 'consult-jj-ui)

;;; Snapshots and resolution records

(cl-defstruct (consult-jj-conflict-snapshot (:constructor consult-jj-conflict-snapshot-create))
  text ranges lines buffer anchors)

(cl-defstruct (consult-jj-conflict-receipt (:constructor consult-jj-conflict-receipt-create))
  "Record original conflict blocks and their resolution state across rewrites.
Track the current ranges so a resolved block can be revisited or restored."
  original terms versions text ranges states buffer markers canonical-text canonical-ranges working layout)

(define-error 'consult-jj-conflict-stale-revision "Stale or ambiguous conflict revision" 'user-error)

(defvar consult-jj-conflict-data--operations (make-hash-table :test #'equal))

(defvar consult-jj-conflict-data--receipts (make-hash-table :test #'equal))

(defun consult-jj-conflict-destination (file)
  "Return a revset that pins FILE to its original commit and visibility."
  (format "(commit_id(%s) & %s)" (consult-jj-conflicted-file-commit-id file)
          (if (equal (consult-jj-conflicted-file-source-rev file) "@") "@" "(visible() ~ @)")))

(defun consult-jj-conflict-matching-index (file current index)
  "Match block INDEX of FILE against CURRENT conflict data."
  (let ((text (consult-jj-conflicted-file-contents file))
        (blocks (consult-jj-conflicted-file-blocks current)))
    (if (equal text (consult-jj-conflicted-file-contents current)) index
      (with-temp-buffer
        (insert (consult-jj-conflicted-file-contents current))
        (let* ((snapshot (consult-jj-conflict-snapshot-create :text text :ranges (consult-jj-conflicted-file-blocks file)))
               (matched (nth index (consult-jj-conflict-match-blocks snapshot blocks)))
               (old (nth index (consult-jj-conflicted-file-blocks file))))
          (if (and matched (equal (substring text (1- (car old)) (1- (cdr old)))
                                  (buffer-substring-no-properties (car matched) (cdr matched))))
              (cl-position matched blocks :test #'equal)
            (user-error "Selected conflict block has changed in %s" (consult-jj-conflicted-file-path file))))))))

(defun consult-jj-conflict-block-ids (file)
  "Return the stored or derived block identifiers for FILE."
  (or (consult-jj-conflicted-file-block-ids file)
      (cl-loop for _ in (consult-jj-conflicted-file-blocks file) for i from 0
               collect (cons (consult-jj-conflicted-file-commit-id file) i))))

(defun consult-jj-conflict-initial-receipt (file hunk)
  "Create a resolution receipt for FILE, optionally using the snapshot from HUNK."
  (let* ((snapshot (and hunk (consult-jj-conflicted-hunk-working-snapshot hunk)))
         (blocks (consult-jj-conflicted-file-blocks file))
         (anchors (cond (snapshot (consult-jj-conflict-data--anchors snapshot (consult-jj-conflict-buffer-blocks)))
                        ((not (equal "@" (consult-jj-conflicted-file-source-rev file)))
                         (mapcar #'consult-jj-conflict-range-markers blocks)))))
    (unless (and anchors (cl-every #'identity anchors)
                 (= (length anchors) (length (consult-jj-conflicted-file-blocks file))))
      (user-error "Cannot verify all conflict blocks in %s" (consult-jj-conflicted-file-path file)))
    (consult-jj-conflict-receipt-create
     :original file :versions (list (consult-jj-conflicted-file-commit-id file))
     :terms (cl-loop for (start . end) in blocks collect (substring (consult-jj-conflicted-file-contents file) (1- start) (1- end)))
     :states (make-list (length anchors) 'unresolved)
     :text (if snapshot (consult-jj-conflict-snapshot-text snapshot) (consult-jj-conflicted-file-contents file))
     :ranges (if snapshot (consult-jj-conflict-snapshot-ranges snapshot) blocks)
     :canonical-text (consult-jj-conflicted-file-contents file) :canonical-ranges blocks
     :buffer (current-buffer) :markers anchors)))

(defun consult-jj-conflict-remember (root file receipt revision)
  "Record RECEIPT for FILE at REVISION in ROOT."
  (setf (consult-jj-conflict-receipt-terms receipt)
        (cl-loop with text = (consult-jj-conflict-receipt-canonical-text receipt)
                 for prior in (consult-jj-conflict-receipt-terms receipt)
                 for state in (consult-jj-conflict-receipt-states receipt)
                 for range in (consult-jj-conflict-receipt-canonical-ranges receipt)
                 collect (if (and range (eq state 'unresolved))
                             (substring text (1- (car range)) (1- (cdr range))) prior)))
  (push revision (consult-jj-conflict-receipt-versions receipt))
  (consult-jj-conflict-record-receipt root file receipt))

(defun consult-jj-conflict-materialized-ranges (states ranges)
  "Map stored RANGES to the current buffer according to resolution STATES."
  (let ((blocks (consult-jj-conflict-buffer-blocks)) (shift 0))
    (cl-loop for state in states for range in ranges
             collect (when range (if (eq state 'unresolved)
                                     (let ((block (pop blocks)))
                                       (unless block (error "Jujutsu did not materialize the expected conflict"))
                                       (setq shift (- (cdr block) (cdr range)))
                                       block)
                                   (cons (+ shift (car range)) (+ shift (cdr range))))))))

(defun consult-jj-conflict-range-markers (range)
  "Return a pair of insertion markers for RANGE, or nil when absent."
  (and range (cons (copy-marker (car range) t) (copy-marker (cdr range)))))

(defun consult-jj-conflict-receipt-positions (receipt)
  "Find the current buffer positions of the blocks recorded in RECEIPT."
  (let* ((text (consult-jj-conflict-receipt-text receipt))
         (ranges (consult-jj-conflict-receipt-ranges receipt))
         (markers (and (eq (current-buffer) (consult-jj-conflict-receipt-buffer receipt))
                       (consult-jj-conflict-receipt-markers receipt)))
         (offset (unless markers (consult-jj-conflict-data--unique-offset text))))
    (cl-loop for original in ranges for i from 0
             for anchor = (nth i markers)
             for start = (cond ((null original) nil) (anchor (marker-position (car anchor)))
                               (offset (+ offset (car original)))
                               (t (consult-jj-conflict-data--find-resolution text original)))
             for end = (and start (if anchor (marker-position (cdr anchor))
                                    (+ start (- (cdr original) (car original)))))
             collect
             (and start (<= (point-min) start end (point-max))
                  (equal (substring text (1- (car original)) (1- (cdr original)))
                         (buffer-substring-no-properties start end))
                  (cons start end)))))

(defun consult-jj-conflict-data--find-resolution (text original)
  "Locate the resolution of ORIGINAL using TEXT and its surrounding lines."
  (let ((live (current-buffer)))
    (with-temp-buffer
      (insert text)
      (goto-char (car original))
      (forward-line -1)
      (let ((before (point)))
        (goto-char (cdr original))
        (forward-line 1)
        (let ((context (buffer-substring-no-properties before (point))))
          (when-let* (((not (string-empty-p context)))
                      ((consult-jj-conflict-data--unique-offset context))
                      (offset (with-current-buffer live (consult-jj-conflict-data--unique-offset context))))
            (+ 1 offset (- (car original) before))))))))

(defun consult-jj-conflict-side-text (block side)
  "Extract the text for SIDE from a native conflict BLOCK."
  (with-temp-buffer
    ;; An smerge command may auto-save.  This buffer only computes text for JJ.
    (setq-local write-contents-functions '(always)
                before-save-hook nil
                after-save-hook nil
                require-final-newline nil)
    (insert block)
    (unless (bolp) (insert "\n"))
    (goto-char (point-min))
    (let* ((width (save-excursion (skip-chars-forward "<")))
           (smerge-begin-re (concat "^" (make-string width ?<) " \\(.*\\)\n"))
           (smerge-base-re (concat "^" (make-string width ?|) " \\(.*\\)\n"))
           (smerge-lower-re (concat "^" (make-string width ?=) "\n"))
           (smerge-end-re (concat "^" (make-string width ?>) " \\(.*\\)\n")))
      (funcall (pcase side
                 ('upper #'smerge-keep-upper)
                 ('base #'smerge-keep-base)
                 ('lower #'smerge-keep-lower)
                 ('all #'smerge-keep-all))))
    (if (string-suffix-p "\n" block) (buffer-string)
      (string-remove-suffix "\n" (buffer-string)))))

(defun consult-jj-conflict-file-hunks (file root)
  "Return conflict and recorded resolution hunks in FILE under ROOT."
  (when-let* ((blocks (consult-jj-conflicted-file-blocks file)))
    (with-temp-buffer
      (insert (consult-jj-conflicted-file-contents file))
      (let* ((receipt (consult-jj-conflicted-file-receipt file))
             (lines (and receipt (consult-jj-conflict-data--receipt-lines root file receipt)))
             (snapshot (and (not receipt) (equal (consult-jj-conflicted-file-source-rev file) "@")
                            (consult-jj-conflict-data--working-snapshot root file))))
        (cl-loop for range in blocks for ordinal from 1
                 do (goto-char (car range))
                 collect (consult-jj-conflicted-hunk-create
                          :file file :ordinal ordinal :range range
                          :state (if receipt (nth (1- ordinal) (consult-jj-conflict-receipt-states receipt))
                                   'unresolved)
                          :line (cond (receipt (nth (1- ordinal) lines))
                                      (snapshot (nth (1- ordinal) (consult-jj-conflict-snapshot-lines snapshot)))
                                      (t (line-number-at-pos)))
                          :working-snapshot snapshot
                          :excerpt (if receipt
                                       (with-temp-buffer
                                         (insert (nth (1- ordinal) (consult-jj-conflict-receipt-terms receipt)))
                                         (goto-char (point-min)) (consult-jj-conflict-data--excerpt (point-max)))
                                     (consult-jj-conflict-data--excerpt (cdr range)))))))))

(defun consult-jj-conflict-data--receipt-lines (root file receipt)
  "Return display lines for FILE in ROOT using RECEIPT."
  (let* ((path (expand-file-name (concat "./" (consult-jj-conflicted-file-path file)) root))
         (working (equal (consult-jj-conflicted-file-source-rev file) "@"))
         (live (and working (find-buffer-visiting path))))
    (with-temp-buffer
      (unless live
        (if working (insert-file-contents path)
          (insert (consult-jj-conflict-contents root (consult-jj-conflicted-file-commit-id file)
                                                (consult-jj-conflicted-file-path file)))))
      (with-current-buffer (or live (current-buffer))
        (save-restriction
          (widen)
          (mapcar (lambda (range) (and range (line-number-at-pos (car range))))
                  (consult-jj-conflict-receipt-positions receipt)))))))

(defun consult-jj-conflict-data--working-snapshot (root file)
  "Capture the working buffer and block positions for FILE in ROOT."
  (let* ((path (expand-file-name (concat "./" (consult-jj-conflicted-file-path file)) root))
         (live (find-buffer-visiting path)))
    (when (file-regular-p path)
      (with-temp-buffer
        (insert-file-contents path)
        (let* ((ranges (consult-jj-conflict-buffer-blocks))
               (snapshot (consult-jj-conflict-snapshot-create
                          :text (buffer-string) :ranges ranges
                          :lines (mapcar (lambda (range) (line-number-at-pos (car range))) ranges))))
          (when live
            (with-current-buffer live
              (save-restriction
                (widen)
                (setf (consult-jj-conflict-snapshot-lines snapshot)
                      (mapcar (lambda (anchor) (and anchor (line-number-at-pos (car anchor))))
                              (consult-jj-conflict-data--anchors snapshot (consult-jj-conflict-buffer-blocks)))))))
          snapshot)))))

(defun consult-jj-conflict-data--anchors (snapshot blocks)
  "Attach markers for BLOCKS to SNAPSHOT in the current buffer."
  (unless (eq (current-buffer) (consult-jj-conflict-snapshot-buffer snapshot))
    (setf (consult-jj-conflict-snapshot-buffer snapshot) (current-buffer)
          (consult-jj-conflict-snapshot-anchors snapshot)
          (mapcar (lambda (block)
                    (when block (cons (copy-marker (car block) t) (copy-marker (cdr block)))))
                  (consult-jj-conflict-match-blocks snapshot blocks))))
  (consult-jj-conflict-snapshot-anchors snapshot))

(defun consult-jj-conflict-match-blocks (snapshot blocks)
  "Match SNAPSHOT's ranges to the current BLOCKS."
  (let ((text (consult-jj-conflict-snapshot-text snapshot))
        (originals (consult-jj-conflict-snapshot-ranges snapshot)))
    (or (consult-jj-conflict-data--offset-blocks text originals blocks)
        (let ((visible (consult-jj-conflict-data--block-index blocks))
              (forward (make-hash-table :test #'eq))
              (backward (make-hash-table :test #'eq)))
          (with-temp-buffer
            (insert text)
            (maphash (lambda (key original)
                       (let ((match (gethash key visible)))
                         (when (and (consp original) (consp match))
                           (consult-jj-conflict-claim forward original match)
                           (consult-jj-conflict-claim backward match original))))
                     (consult-jj-conflict-data--block-index originals)))
          (mapcar (lambda (original)
                    (let ((match (gethash original forward)))
                      (and (eq original (gethash match backward)) match)))
                  originals)))))

(defun consult-jj-conflict-data--offset-blocks (text originals blocks)
  "Match ORIGINALS to BLOCKS by locating TEXT in the current buffer."
  (when-let* ((offset (consult-jj-conflict-data--unique-offset text)))
    (cl-loop for (start . end) in originals
             for begin = (+ start offset)
             do (while (and blocks (< (caar blocks) begin)) (pop blocks))
             collect (and (equal (car blocks) (cons begin (+ end offset))) (car blocks)))))

(defun consult-jj-conflict-data--unique-offset (text)
  "Return the zero-based offset of TEXT if it occurs exactly once."
  (if (string-empty-p text) (and (= (point-min) (point-max)) 0)
    (save-excursion
      (let ((case-fold-search nil))
        (goto-char (point-min))
        (when (search-forward text nil t)
          (let ((begin (match-beginning 0)))
            (goto-char (1+ begin))
            (unless (search-forward text nil t) (- begin (point-min)))))))))

(defun consult-jj-conflict-data--block-index (blocks)
  "Index BLOCKS by their text and available context in the current buffer."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (block blocks)
      (dolist (key (consult-jj-conflict-data--block-keys block))
        (consult-jj-conflict-claim table key block)))
    table))

(defun consult-jj-conflict-claim (table key value)
  "Record KEY and VALUE in TABLE, marking conflicting claims as ambiguous."
  (let ((prior (gethash key table)))
    (puthash key (if (or (null prior) (eq value prior)) value 'ambiguous) table)))

(defun consult-jj-conflict-data--block-keys (block)
  "Return matching keys for BLOCK in the current buffer."
  (save-excursion
    (let ((body (buffer-substring-no-properties (car block) (cdr block))) before after)
      (goto-char (car block))
      (when (zerop (forward-line -1))
        (setq before (buffer-substring-no-properties (point) (line-end-position))))
      (goto-char (cdr block))
      (unless (eobp) (setq after (buffer-substring-no-properties (point) (line-end-position))))
      (list (list body before after) body (list 'context before after)))))

(defun consult-jj-conflict-data--excerpt (end)
  "Read a display excerpt from point through END of a conflict block."
  (forward-line)
  (while (and (< (point) end)
              (looking-at-p (rx bol (or (seq (* blank) eol)
                                        (seq (>= 7 (in "|=>")) (or blank eol))))))
    (forward-line))
  (if (>= (point) end) ""
    (truncate-string-to-width
     (string-trim (buffer-substring (point) (line-end-position))) 70 nil nil "…")))

(defun consult-jj-conflict-working-start (hunk blocks)
  "Return the current start of HUNK among BLOCKS."
  (let* ((index (1- (consult-jj-conflicted-hunk-ordinal hunk)))
         (snapshot (consult-jj-conflicted-hunk-working-snapshot hunk)))
    (when-let* ((snapshot) (anchor (nth index (consult-jj-conflict-data--anchors snapshot blocks)))
                (block (assq (marker-position (car anchor)) blocks))
                ((= (cdr block) (cdr anchor))))
      (car block))))

(defun consult-jj-conflict-files (root scope source &optional raw)
  "Collect conflict files in SCOPE at SOURCE under ROOT.
With RAW non-nil, omit files known only from recorded resolutions."
  (let* ((source (if (equal source "@") source (consult-jj-conflict-visible-source root source)))
         (template (concat "commit_id ++ \"\\0\" ++ change_id ++ \"\\0\" ++ current_working_copy ++ \"\\0\" ++ "
                           "conflicted_files.map(|f| f.path() ++ \"\\0\" ++ "
                           "f.conflict_side_count() ++ \"\\0\").join(\"\")"))
         (fields (split-string
                  (apply #'consult-jj-conflict-read root
                         (append (unless (equal source "@") '("--ignore-working-copy"))
                                 (list "log" "--no-graph" "-r" (consult-jj-conflict-revision source) "-T" template)))
                  "\0" t)))
    (pcase-let* ((`(,id ,change ,current . ,paths) fields)
                 (descriptions (and paths (consult-jj-conflict-read
                                           root "--ignore-working-copy" "resolve" "--list" "-r" (consult-jj-conflict-revision id)))))
      (let ((files (cl-loop for (path sides) on paths by #'cddr
                            when (or (null scope) (member path scope))
                            collect (consult-jj-conflict-data--collect-file
                                     root id change (if (equal current "true") "@" id)
                                     path (string-to-number sides) descriptions))))
        (unless raw (setq files (consult-jj-conflict-data--recorded-files root scope id change (equal current "true") files)))
        (sort files (lambda (a b) (string< (consult-jj-conflicted-file-path a)
                                           (consult-jj-conflicted-file-path b))))))))

(defun consult-jj-conflict-data--recorded-files (root scope id change working files)
  "Merge recorded resolutions for CHANGE into FILES filtered by SCOPE.
Use ID and WORKING to reconcile the records with the visible tree in ROOT."
  (let* ((records (gethash (list (file-truename root) change) consult-jj-conflict-data--receipts))
         (history (when records
                    (split-string (consult-jj-conflict-read root "--ignore-working-copy" "evolog" "-r" (consult-jj-conflict-revision id) "-G"
                                                            "-T" "commit.commit_id() ++ \"\\n\"") "\n" t)))
         seen)
    (dolist (receipt records)
      (let* ((original (consult-jj-conflict-receipt-original receipt))
             (path (consult-jj-conflicted-file-path original)))
        (when (and (or (null scope) (member path scope)) (not (member path seen))
                   (member (car (consult-jj-conflict-receipt-versions receipt)) history))
          (push path seen)
          (let ((fresh (cl-find path files :key #'consult-jj-conflicted-file-path :test #'equal)))
            (when-let* ((receipt (consult-jj-conflict-data--current-receipt root id fresh receipt))
                        (receipt (consult-jj-conflict-scope-receipt root id path receipt working)))
              (let ((tracked (copy-consult-jj-conflicted-file (or (consult-jj-conflict-receipt-layout receipt) original))))
                (setf (consult-jj-conflicted-file-block-ids tracked) (consult-jj-conflict-block-ids tracked)
                      (consult-jj-conflicted-file-receipt tracked) receipt
                      (consult-jj-conflicted-file-commit-id tracked) id
                      (consult-jj-conflicted-file-source-rev tracked) (if working "@" id))
                (setq files (cons tracked (delq fresh files)))))))))
    files))

(defun consult-jj-conflict-visible-source (root source)
  "Resolve SOURCE to a unique visible conflict revision in ROOT."
  (let* ((consult-jj-jj-global-flags (cons "--ignore-working-copy" consult-jj-jj-global-flags))
         (visible (consult-jj-conflict-read root "log" "-G" "-r"
                                            (format "(%s & visible())" (consult-jj-conflict-revision source)) "-T" "commit_id")))
    (if (not (string-empty-p visible)) visible
      (let* ((change (consult-jj-jj-revision-change-id (consult-jj-conflict-revision source) root))
             (successor (condition-case nil (consult-jj-jj-rewritten-commit-id source change root)
                          (error nil)))
             (id successor))
        (when successor
          (dolist (row (split-string
                        (consult-jj-conflict-read
                         root "--ignore-working-copy" "evolog" "-G" "-r" (consult-jj-conflict-revision successor) "-T"
                         (concat "commit.commit_id() ++ ' ' ++ operation.id() ++ ' ' ++ "
                                 "predecessors.map(|p| p.commit_id()).join(' ') ++ \"\\n\"")) "\n" t))
            (pcase (split-string row)
              (`(,child ,operation ,parent)
               (when (and (equal id child) (not (equal id source))
                          (gethash operation consult-jj-conflict-data--operations))
                 (setq id parent))))))
        (if (equal id source) successor (signal 'consult-jj-conflict-stale-revision (list source)))))))

(defun consult-jj-conflict-data--current-receipt (root id fresh receipt)
  "Reconcile RECEIPT at ID with FRESH conflict data in ROOT."
  (let* ((count (cl-count 'unresolved (consult-jj-conflict-receipt-states receipt)))
         (previous (car (consult-jj-conflict-receipt-versions receipt)))
         (blocks (and fresh (consult-jj-conflicted-file-blocks fresh)))
         (path (consult-jj-conflicted-file-path (consult-jj-conflict-receipt-original receipt)))
         (text-file (if fresh (not (consult-jj-conflicted-file-unsupported fresh))
                      (equal "file" (consult-jj-conflict-read
                                     root "--ignore-working-copy" "file" "list" "-r" (consult-jj-conflict-revision id)
                                     "-T" "file_type" "--" (concat "root-file:" (json-encode-string path)))))))
    (when text-file
      (if (and (not (equal previous id))
               (equal id (condition-case nil (consult-jj-conflict-visible-source root previous)
                           (consult-jj-conflict-stale-revision nil))))
          (let ((text (if fresh (consult-jj-conflicted-file-contents fresh) (consult-jj-conflict-contents root id path))))
            (if (and (= count (length blocks)) (equal text (consult-jj-conflict-receipt-canonical-text receipt)))
                receipt
              (and (not (memq nil (consult-jj-conflict-receipt-canonical-ranges receipt)))
                   (consult-jj-conflict-reconcile receipt text blocks))))
        (and (= count (length blocks)) receipt)))))

(defun consult-jj-conflict-scope-receipt (root id path receipt working)
  "Adapt RECEIPT for the file at ID and PATH in ROOT.
WORKING selects working-copy rather than historical positions."
  (if (eq working (consult-jj-conflict-receipt-working receipt)) receipt
    (let ((copy (copy-consult-jj-conflict-receipt receipt)))
      (setf (consult-jj-conflict-receipt-working copy) working
            (consult-jj-conflict-receipt-buffer copy) nil
            (consult-jj-conflict-receipt-markers copy) nil
            (consult-jj-conflict-receipt-text copy) (consult-jj-conflict-receipt-canonical-text receipt)
            (consult-jj-conflict-receipt-ranges copy) (consult-jj-conflict-receipt-canonical-ranges receipt))
      (if (not working) copy
        (with-temp-buffer
          (insert (consult-jj-conflict-contents root id path))
          (let ((ranges (consult-jj-conflict-receipt-positions copy)))
            (when (cl-every #'identity ranges)
              (erase-buffer)
              (insert (consult-jj-conflict-contents root id path t))
              (setf (consult-jj-conflict-receipt-text copy) (buffer-string)
                    (consult-jj-conflict-receipt-ranges copy)
                    (consult-jj-conflict-materialized-ranges (consult-jj-conflict-receipt-states copy) ranges))
              copy)))))))

(defun consult-jj-conflict-reconcile (receipt text blocks)
  "Match RECEIPT's stored blocks to the current BLOCKS in TEXT."
  (let* ((previous (consult-jj-conflict-receipt-canonical-text receipt))
         (ranges (consult-jj-conflict-receipt-canonical-ranges receipt))
         (windows (consult-jj-conflict-block-windows previous ranges text blocks))
         (choices
          (cl-loop for range in ranges for state in (consult-jj-conflict-receipt-states receipt)
                   for block in (consult-jj-conflict-receipt-terms receipt) for window in windows
                   for sides = (if (eq state 'unresolved)
                                   (mapcar (lambda (side) (cons side (consult-jj-conflict-side-text block side)))
                                           '(upper lower))
                                 (list (cons state (substring previous (1- (car range)) (1- (cdr range))))))
                   collect (consult-jj-conflict-block-matches text window blocks block sides)))
         (matches (and choices (consult-jj-conflict-data--ordered-matches choices))))
    (when (and matches
               (equal blocks (cl-loop for (state start end) in matches when (eq state 'unresolved)
                                      collect (cons start end))))
      (let ((copy (copy-consult-jj-conflict-receipt receipt))
            (positions (cl-loop for (_ start end) in matches collect (cons start end))))
        (setf (consult-jj-conflict-receipt-working copy) nil
              (consult-jj-conflict-receipt-states copy) (mapcar #'car matches)
              (consult-jj-conflict-receipt-text copy) text
              (consult-jj-conflict-receipt-ranges copy) positions
              (consult-jj-conflict-receipt-canonical-text copy) text
              (consult-jj-conflict-receipt-canonical-ranges copy) positions
              (consult-jj-conflict-receipt-buffer copy) nil
              (consult-jj-conflict-receipt-markers copy) nil)
        copy))))

(defun consult-jj-conflict-block-windows (previous ranges text blocks)
  "Find windows in TEXT for the old RANGES in PREVIOUS using current BLOCKS."
  (let ((old-lines (consult-jj-conflict-data--line-index previous))
        (new-lines (consult-jj-conflict-data--line-index text))
        (last 1) (lower 1) (upper (1+ (length text))) gaps limits)
    (catch 'disordered
      (dolist (range (append ranges (list (cons (1+ (length previous)) nil))))
        (let (first final)
          (dolist (line (string-lines (substring previous (1- last) (1- (car range)))))
            (let ((pos (gethash line new-lines)))
              (when (and (not (string-blank-p line)) (consp (gethash line old-lines)) (consp pos)
                         (not (cl-some (lambda (block) (<= (car block) (car pos) (1- (cdr block)))) blocks)))
                (when (< (car pos) lower) (throw 'disordered nil))
                (unless first (setq first (car pos)))
                (setq lower (cdr pos) final lower))))
          (push (cons first final) gaps)
          (setq last (cdr range))))
      (dolist (gap (butlast gaps))
        (setq upper (or (car gap) upper))
        (push upper limits))
      (setq lower 1)
      (cl-loop for gap in (nreverse gaps) for limit in limits
               do (setq lower (or (cdr gap) lower))
               collect (cons lower limit)))))

(defun consult-jj-conflict-data--line-index (text)
  "Return an index of line positions in TEXT."
  (let ((index (make-hash-table :test #'equal)) (start 1))
    (dolist (line (string-lines text))
      (let ((end (min (1+ (length text)) (+ start (length line) 1))))
        (puthash line (if (gethash line index) 'repeated (cons start end)) index)
        (setq start end)))
    index))

(defun consult-jj-conflict-block-matches (text window blocks original sides)
  "Find BLOCKS in WINDOW in TEXT that match ORIGINAL or its SIDES."
  (let ((matches
         (cl-loop for (start . end) in blocks
                  when (and original (<= (car window) start end (cdr window))
                            (equal (consult-jj-conflict-unlabelled original)
                                   (consult-jj-conflict-unlabelled (substring text (1- start) (1- end)))))
                  collect (list 'unresolved start end))))
    (dolist (choice sides)
      (let ((body (cdr choice)) (cursor (1- (car window))) pos)
        (if (string-empty-p body)
            (when (= (car window) (cdr window))
              (push (list (car choice) (car window) (cdr window)) matches))
          (while (and (setq pos (string-search body text cursor))
                      (<= (+ 1 pos (length body)) (cdr window)))
            (let ((start (1+ pos)) (end (+ 1 pos (length body))))
              (when (and (or (zerop pos) (eq (aref text (1- pos)) ?\n))
                         (or (= end (1+ (length text))) (string-suffix-p "\n" body))
                         (not (cl-some (lambda (block) (and (< start (cdr block)) (< (car block) end))) blocks)))
                (push (list (car choice) start end) matches)))
            (setq cursor (1+ pos))))))
    matches))

(defun consult-jj-conflict-data--ordered-matches (choices)
  "Choose a unique ordered sequence from candidate block CHOICES."
  (let ((lower 1) (upper most-positive-fixnum) limits result)
    (catch 'ambiguous
      (dolist (row (reverse choices))
        (push upper limits)
        (let ((starts (cl-loop for (_ start end) in row when (<= end upper) collect start)))
          (unless starts (throw 'ambiguous nil))
          (setq upper (apply #'max starts))))
      (cl-loop for row in choices for limit in limits
               for feasible = (cl-loop for match in row when (<= lower (cadr match) (caddr match) limit)
                                       collect match)
               do (unless (length= feasible 1) (throw 'ambiguous nil))
               do (push (car feasible) result)
               do (setq lower (caddr (car feasible))))
      (nreverse result))))

(defun consult-jj-conflict-unlabelled (block)
  "Remove the descriptive labels from native conflict BLOCK markers."
  (string-match (rx string-start (+ "<")) block)
  (let* ((width (match-end 0))
         (markers (mapcar (lambda (char) (make-string width char)) '(?< ?| ?>))))
    (replace-regexp-in-string (concat "^" (regexp-opt markers t) " .*$") "\\1" block)))

(defun consult-jj-conflict-data--collect-file (root id change source path sides descriptions)
  "Collect conflict details for PATH in ROOT at commit ID and CHANGE.
SOURCE identifies the selection, SIDES counts the terms, and
DESCRIPTIONS supplies the conflict description."
  (let* ((contents (consult-jj-conflict-contents root id path))
         (blocks (and (= sides 2) (not (string-match-p "\0" contents))
                      (with-temp-buffer
                        (insert contents)
                        (consult-jj-conflict-buffer-blocks))))
         (description
          (when (string-match (concat "^" (regexp-quote path)
                                      "[ \t]+[0-9]+-sided conflict including \\(.+\\)$")
                              descriptions)
            (match-string 1 descriptions))))
    (consult-jj-conflicted-file-create
     :source-rev source :path path :sides sides :contents contents :blocks blocks
     :commit-id id :change-id change :workspace (file-name-as-directory (file-truename root))
     :description description
     :unsupported (cond ((> sides 2) "Multi-sided conflict")
                        ((null blocks) "Non-text conflict")))))

(defun consult-jj-conflict-contents (root revision path &optional working-style)
  "Read PATH at REVISION in ROOT with Git-style conflict markers.
When WORKING-STYLE is non-nil, use Jujutsu's configured marker style."
  (let ((coding-system-for-read 'undecided))
    (apply #'consult-jj-conflict-read root "--ignore-working-copy"
           (append (unless working-style '("--config" "ui.conflict-marker-style=\"git\""))
                   (list "--config" "templates.file_show=''" "file" "show" "-r" (consult-jj-conflict-revision revision)
                         "--" (concat "root-file:" (json-encode-string path)))))))

(defun consult-jj-conflict-revision (source)
  "Return a revset for SOURCE, making full commit IDs exact."
  (if (string-match-p (rx string-start (or (= 40 hex-digit) (= 64 hex-digit)) string-end) source)
      (format "commit_id(%s)" source)
    source))

(defun consult-jj-conflict-read (root &rest args)
  "Return stdout from running jj with ARGS in ROOT."
  (consult-jj-jj-stdout root args))

(defun consult-jj-conflict-buffer-blocks ()
  "Return the conflict block ranges in the current buffer."
  (save-excursion
    (goto-char (point-min))
    (let ((max-width 0) blocks)
      (while (re-search-forward "^\\(<\\{7,\\}\\)\\(?: \\(.*\\)\\)?$" nil t)
        (let* ((begin (match-beginning 0))
               (width (- (match-end 1) begin))
               (label (or (match-string 2) "")))
          (when-let* (((>= width max-width))
                      (end (consult-jj-conflict-data--block-end width label)))
            (when (> width max-width) (setq max-width width blocks nil))
            (push (cons begin end) blocks))))
      (nreverse blocks))))

(defun consult-jj-conflict-data--block-end (width label)
  "Find the end of a conflict block with marker WIDTH and opener LABEL."
  (save-excursion
    (let ((from (point))
          (native (string-match-p "\\`conflict [0-9]+ of [0-9]+\\'" label)))
      (when (and (re-search-forward (format "^\\(<\\{%d\\}\\|>\\{%d\\}\\)\\(?: \\(.*\\)\\)?$"
                                            width width) nil t)
                 (eq (char-after (match-beginning 1)) ?>)
                 (or (not native) (equal (match-string 2) (concat label " ends"))))
        (let ((close (line-beginning-position))
              (end (min (point-max) (1+ (point)))))
          (goto-char from)
          (and (re-search-forward (if native
                                      (format "^[+]\\{%d\\} " width)
                                    (format "^=\\{%d\\}$" width))
                                  close t)
               end))))))

(defun consult-jj-conflict-record-operation (operation)
  "Remember OPERATION as a conflict rewrite for subsequent selections."
  (puthash operation t consult-jj-conflict-data--operations))

(defun consult-jj-conflict-record-receipt (root file receipt)
  "Index RECEIPT by the identity of FILE in ROOT."
  (let ((key (list (file-truename root) (consult-jj-conflicted-file-change-id file))))
    (cl-pushnew receipt (gethash key consult-jj-conflict-data--receipts) :test #'eq)))

;;; Write and synchronize edits

(cl-defstruct (consult-jj-conflict-edit (:constructor consult-jj-conflict-edit-create))
  file receipt indices states ranges text coding seed buffer tick dirty origin stage-operation stage-revision rebase-time before-states)

(defcustom consult-jj-conflict-modify-historical-conflict-confirm t
  "Whether to confirm before editing conflicts in a historical commit." :type 'boolean :group 'consult-jj)

(defcustom consult-jj-conflict-immutable-policy 'prompt
  "How conflict resolution handles immutable commits." :type '(choice (const prompt) (const ignore) (const refuse)) :group 'consult-jj)

(defun consult-jj-conflict-check-buffer (edit)
  "Verify that EDIT's working buffer can still be updated."
  (when-let* ((buffer (consult-jj-conflict-edit-buffer edit)))
    (unless (and (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (and (not buffer-read-only) (= (consult-jj-conflict-edit-tick edit) (buffer-chars-modified-tick))
                        (if-let* ((time (consult-jj-conflict-edit-rebase-time edit)))
                            (equal time (file-attribute-modification-time (file-attributes buffer-file-name)))
                          (verify-visited-file-modtime buffer)))))
      (user-error "%s changed before resolution.  Revisit it and try again"
                  (consult-jj-conflicted-file-path (consult-jj-conflict-edit-file edit))))))

(defun consult-jj-conflict-finish-edit (root edit revision)
  "Finish EDIT after writing REVISION in ROOT and refresh local state."
  (let* ((file (consult-jj-conflict-edit-file edit))
         (receipt (consult-jj-conflict-edit-receipt edit))
         (ranges (consult-jj-conflict-edit-ranges edit))
         (states (consult-jj-conflict-edit-states edit))
         (buffer (consult-jj-conflict-edit-buffer edit))
         (text (consult-jj-conflict-contents root revision (consult-jj-conflicted-file-path file))))
    (with-temp-buffer
      (insert text)
      (setf (consult-jj-conflict-receipt-canonical-text receipt) text
            (consult-jj-conflict-receipt-canonical-ranges receipt) (consult-jj-conflict-materialized-ranges states ranges))
      (with-current-buffer (or buffer (current-buffer))
        (save-restriction
          (widen)
          (when buffer (consult-jj-conflict-sync-working-buffer))
          (let ((actual (consult-jj-conflict-materialized-ranges states ranges)))
            (setf (consult-jj-conflict-receipt-working receipt) (and buffer t)
                  (consult-jj-conflict-receipt-states receipt) states
                  (consult-jj-conflict-receipt-text receipt) (buffer-substring-no-properties (point-min) (point-max))
                  (consult-jj-conflict-receipt-ranges receipt) actual
                  (consult-jj-conflict-receipt-buffer receipt) buffer
                  (consult-jj-conflict-receipt-markers receipt) (and buffer (mapcar #'consult-jj-conflict-range-markers actual)))
            (when buffer (goto-char (car (nth (car (consult-jj-conflict-edit-indices edit)) actual))))))))
    (consult-jj-conflict-remember root file receipt revision)))

(defun consult-jj-conflict-rewrite-flags (root revision)
  "Return the flags needed to rewrite REVISION in ROOT, asking when required."
  (if (let ((consult-jj-jj-global-flags (cons "--ignore-working-copy" consult-jj-jj-global-flags)))
        (consult-jj-jj-revision-immutable-p (consult-jj-conflict-revision revision) root))
      (progn
        (unless (pcase consult-jj-conflict-immutable-policy
                  ('ignore t)
                  ('prompt (y-or-n-p (format "Rewrite immutable commit %.12s? " revision)))
                  ('refuse nil)
                  (_ (user-error "Unknown conflict immutable policy: %s" consult-jj-conflict-immutable-policy)))
          (user-error "Refusing to rewrite immutable commit %.12s" revision))
        (cons "--ignore-immutable" consult-jj-jj-global-flags))
    consult-jj-jj-global-flags))

(defun consult-jj-conflict-sync-working-buffer ()
  "Reload the working file into the current buffer after a resolution."
  (let ((live (current-buffer)) (absolute buffer-file-name))
    (set-visited-file-modtime)
    (with-temp-buffer
      (insert-file-contents absolute)
      (let ((source (current-buffer)) (inhibit-modification-hooks t) (inhibit-read-only t))
        (with-current-buffer live
          (replace-region-contents (point-min) (point-max) (lambda () source)))))
    (set-buffer-modified-p nil)))

(defun consult-jj-conflict-write-group (root edits)
  "Write one commit's conflict EDITS in ROOT and return the operation ID."
  (mapc #'consult-jj-conflict-check-buffer edits)
  (let* ((file (consult-jj-conflict-edit-file (car edits)))
         (revision (consult-jj-conflicted-file-commit-id file))
         (change (consult-jj-conflicted-file-change-id file))
         (guard (consult-jj-conflict-destination file))
         (staged (cl-find-if #'consult-jj-conflict-edit-stage-operation edits))
         (fileset (concat "root-file:" (json-encode-string (consult-jj-conflicted-file-path file))))
         (seed (consult-jj-conflict-edit-seed (car edits))))
    (if (and (not staged) (length= edits 1)
             (or (not seed) (equal (consult-jj-conflict-write--executable-flag root guard fileset)
                                   (consult-jj-conflict-write--executable-flag root seed fileset))))
        (consult-jj-conflict-write--write-file root nil guard fileset (car edits))
      (consult-jj-conflict-write--publish-tree
       root edits guard (if staged (consult-jj-conflict-edit-stage-operation staged)
                          (consult-jj-conflict-read root "--ignore-working-copy" "op" "log" "-G" "-n" "1" "-T" "id"))
       (if staged (consult-jj-conflict-edit-stage-revision staged) revision) change))))

(defun consult-jj-conflict-write--publish-tree (root edits guard base revision change)
  "Publish EDITS in ROOT if GUARD still identifies the expected operation.
Use BASE as the starting operation and track the rewrite of REVISION and CHANGE."
  (let ((op base) (prepared revision) filesets)
    (dolist (edit edits)
      (let* ((path (consult-jj-conflicted-file-path (consult-jj-conflict-edit-file edit)))
             (fileset (concat "root-file:" (json-encode-string path)))
             (seed (consult-jj-conflict-edit-seed edit))
             (executable-flag (and seed (consult-jj-conflict-write--executable-flag root guard fileset))))
        (push fileset filesets)
        (setq op (consult-jj-conflict-write--write-file root op (consult-jj-conflict-revision prepared) fileset edit))
        (setq prepared (consult-jj-conflict-rewritten-at root op prepared change))
        (when (and executable-flag
                   (not (equal executable-flag (consult-jj-conflict-write--executable-flag root seed fileset))))
          (setq op (consult-jj-conflict-write--stage root "--at-op" op "file" "chmod" executable-flag "-r"
                                                     (consult-jj-conflict-revision prepared) "--" fileset))
          (setq prepared (consult-jj-conflict-rewritten-at root op prepared change)))))
    (let ((neutral (consult-jj-conflict-write--stage root "--at-op" op "op" "restore" base)))
      (consult-jj-conflict-read root "op" "integrate" neutral))
    (dolist (edit edits) (consult-jj-conflict-check-buffer edit))
    (apply #'consult-jj-conflict-read root "restore" "--from" (consult-jj-conflict-revision prepared)
           "--into" guard "--" (nreverse filesets))
    (consult-jj-conflict-write--operation root prepared)))

(defun consult-jj-conflict-write--write-file (root operation revision fileset edit)
  "Write EDIT to FILESET in REVISION in ROOT at OPERATION."
  (let* ((default-directory root)
         (payload (make-nearby-temp-file "consult-jj-resolution-"))
         (coding-system-for-write (consult-jj-conflict-edit-coding edit))
         (seed (consult-jj-conflict-edit-seed edit)))
    (unwind-protect
        (progn
          (write-region (consult-jj-conflict-edit-text edit) nil payload nil 'silent)
          (let ((args (append
                       (and operation (list "--at-op" operation))
                       (list "--config" "merge-tools.consult-jj-resolution.conflict-marker-style=\"git\""
                             "--config" "merge-tools.consult-jj-resolution.program=\"cp\""
                             "--config" "merge-tools.consult-jj-resolution.edit-invocation-mode=\"file-by-file\""
                             "--config" (concat "merge-tools.consult-jj-resolution.edit-args="
                                                (json-encode (list (file-local-name payload) "$right"))))
                       (if seed (list "restore" "--interactive" "--from" (consult-jj-conflict-revision seed) "--into" revision)
                         (list "diffedit" "--from" "root()" "--to" revision))
                       (list "--tool" "consult-jj-resolution" "--" fileset))))
            (if operation (apply #'consult-jj-conflict-write--stage root args)
              (apply #'consult-jj-conflict-read root args)
              (consult-jj-conflict-write--operation root (file-name-nondirectory payload)))))
      (delete-file payload))))

(defun consult-jj-conflict-write--operation (root token)
  "Find the operation in ROOT marked with TOKEN."
  (let* ((template (format "if(!snapshot && attributes.contains(%s), id ++ \"\\n\")"
                           (json-encode-string token)))
         (args (list "--ignore-working-copy" "op" "log" "-G" "-T" template))
         (id (string-trim (apply #'consult-jj-conflict-read root (append args '("-n" "1"))))))
    (or (and (not (string-empty-p id)) id)
        (car (split-string (apply #'consult-jj-conflict-read root args) "\n" t))
        (user-error "Jujutsu did not record the conflict resolution"))))

(defun consult-jj-conflict-write--executable-flag (root revision fileset)
  "Return \"x\" or \"n\" for the executable flag of FILESET at REVISION in ROOT."
  (consult-jj-conflict-read root "--ignore-working-copy" "file" "list" "-r" (consult-jj-conflict-revision revision)
                            "-T" "if(executable, 'x', 'n')" "--" fileset))

(defun consult-jj-conflict-rewritten-at (root operation revision change)
  "Find the successor of REVISION and CHANGE at OPERATION in ROOT."
  (let* ((consult-jj-jj-global-flags (append (list "--at-op" operation) consult-jj-jj-global-flags))
         (versions (split-string
                    (consult-jj-conflict-read root "log" "-G" "-r"
                                              (format "change_id(%s) & (visible() ~ at_operation(@-, visible()))" change)
                                              "-T" "commit_id ++ \"\\n\"") "\n" t))
         (matches (cl-loop for id in versions
                           when (member revision
                                        (split-string (consult-jj-conflict-read
                                                       root "evolog" "-G" "-n" "1" "-r" (consult-jj-conflict-revision id) "-T"
                                                       "predecessors.map(|p| p.commit_id()).join(' ')")))
                           collect id)))
    (if (length= matches 1) (car matches)
      (user-error "Cannot verify the rewritten version of %.12s" revision))))

(defun consult-jj-conflict-write--stage (root &rest args)
  "Run jj with ARGS in ROOT without integrating the resulting operation.
Return the staged operation ID."
  (let ((process-environment (copy-sequence process-environment)))
    (setenv "LC_ALL" "C")
    (let ((output (apply #'consult-jj-jj-run root "--config" "ui.quiet=false" "--config"
                         (concat "user.name=" (json-encode-string (make-temp-name "consult-jj-private-")))
                         "--no-integrate-operation" args)))
      (unless (string-match (rx "Operation left uncommitted because --no-integrate-operation was requested: "
                                (group (+ hex-digit)) (* (in " \t\r\n")) eos) output)
        (user-error "Jujutsu did not identify the staged conflict operation: %s" (string-trim output)))
      (match-string 1 output))))

(defun consult-jj-conflict-check-literal-markers (unresolved)
  "Check for literal conflict markers outside the UNRESOLVED ranges."
  (goto-char (point-min))
  (let (literal-opener)
    (while (re-search-forward (rx bol (or (>= 7 "<") (>= 7 ">"))) nil t)
      (let ((start (match-beginning 0)))
        (while (and unresolved (<= (cdar unresolved) start)) (pop unresolved))
        (cond ((and unresolved (<= (caar unresolved) start)) (goto-char (cdar unresolved)))
              ((eq (char-after start) ?<) (setq literal-opener t))
              (literal-opener
               (user-error "Literal conflict markers cannot be distinguished from the selected conflicts")))))))

;;; Select and resolve blocks

(cl-defstruct (consult-jj-conflict-resolve--selection (:constructor consult-jj-conflict-resolve--selection-create))
  file hunk indices)

;;;###autoload
(defun consult-jj-conflict-accept-upper (&optional targets)
  "Accept the upper side for conflict TARGETS.
When called interactively, resolve the block at point in a working-copy file.
TARGETS can be commits, conflicted or modified files, or conflict or diff hunks."
  (interactive)
  (consult-jj-conflict-resolve--resolve 'upper targets))

;;;###autoload
(defun consult-jj-conflict-accept-lower (&optional targets)
  "Accept the lower side for conflict TARGETS.
When called interactively, resolve the block at point in a working-copy file.
TARGETS can be commits, conflicted or modified files, or conflict or diff hunks."
  (interactive)
  (consult-jj-conflict-resolve--resolve 'lower targets))

;;;###autoload
(defun consult-jj-conflict-accept-all (&optional targets)
  "Keep all versions of conflict TARGETS as in `smerge-keep-all'.
When called interactively, resolve the block at point in a working-copy file.
TARGETS can be commits, conflicted or modified files, or conflict or diff hunks.
See `consult-jj-conflict-modify-historical-conflict-confirm',
`consult-jj-conflict-immutable-policy' and `consult-jj-commit-modified-hook'."
  (interactive)
  (consult-jj-conflict-resolve--resolve 'all targets))

;;;###autoload
(defun consult-jj-conflict-restore (&optional targets)
  "Restore unresolved conflict blocks for TARGETS.
When called interactively, restore the block or recorded resolution at point.
TARGETS can be commits, conflicted or modified files, or conflict or diff hunks."
  (interactive)
  (consult-jj-conflict-resolve--resolve 'unresolved targets))

(defun consult-jj-conflict-resolve--resolve (side target)
  "Apply SIDE to TARGET, or use the conflict at point when TARGET is nil."
  (let* ((root (file-name-as-directory (consult-jj-project-root)))
         (targets (or (ensure-list target) (list (save-restriction (widen) (consult-jj-conflict-resolve--at-point root)))))
         (edits (delq nil (mapcar (lambda (item) (consult-jj-conflict-resolve--prepare-selection root item side))
                                  (consult-jj-conflict-resolve--selection root targets))))
         (groups (seq-group-by (lambda (edit) (consult-jj-conflicted-file-commit-id (consult-jj-conflict-edit-file edit))) edits))
         (permissions (mapcar (lambda (group) (cons (car group) (consult-jj-conflict-rewrite-flags root (car group)))) groups))
         (consult-jj-commit-modified-root root)
         (initial-operation (and (cdr groups) (consult-jj-conflict-read root "--ignore-working-copy" "op" "log" "-n" "1" "-G" "-T" "id")))
         completed written)
    (dolist (edit edits) (consult-jj-conflict-check-buffer edit))
    (setq groups (consult-jj-conflict-resolve--ordered-sources root groups))
    (unwind-protect
        (dolist (group groups)
          (let ((id (car group)) (changes (cdr group)))
            (condition-case err
                (let* ((consult-jj-jj-global-flags (cdr (assoc id permissions)))
                       (current (consult-jj-conflict-visible-source root id))
                       (updated (if (equal id current) changes
                                  (consult-jj-conflict-resolve--rebase-edits root current changes side written initial-operation))))
                  (when updated
                    (let* ((operation (consult-jj-conflict-write-group root updated))
                           (file (consult-jj-conflict-edit-file (car updated))))
                      (push id completed)
                      (setq written (append updated written))
                      (consult-jj-conflict-record-operation operation)
                      (let ((successor (consult-jj-conflict-rewritten-at root operation current (consult-jj-conflicted-file-change-id file))))
                        (dolist (edit updated)
                          (consult-jj-conflict-finish-edit root edit successor))))))
              ((error quit) (if completed
                                (user-error "Completed conflict changes in %s. Failure at %.12s: %s"
                                            (mapconcat (lambda (hash) (substring hash 0 12)) (reverse completed) ", ")
                                            id (error-message-string err))
                              (signal (car err) (cdr err)))))))
      (when completed (run-hooks 'consult-jj-commit-modified-hook)))
    (unless completed (message "No selected conflict needs this change"))))

(defun consult-jj-conflict-resolve--ordered-sources (root groups)
  "Order conflict edit GROUPS by ancestry in ROOT, with ancestors first."
  (when groups
    (let* ((union (mapconcat (lambda (group) (consult-jj-conflict-destination
                                              (consult-jj-conflict-edit-file (cadr group)))) groups " | "))
           (ordered (split-string (consult-jj-conflict-read root "--ignore-working-copy" "log" "--reversed" "-G"
                                                            "-r" union "-T" "commit_id ++ \"\\n\"") "\n" t)))
      (unless (= (length groups) (length ordered)) (user-error "A selected conflict revision changed before resolution"))
      (mapcar (lambda (id) (assoc id groups)) ordered))))

(defun consult-jj-conflict-resolve--rebase-edits (root revision edits side written initial-operation)
  "Rebuild EDITS for REVISION in ROOT after earlier conflict rewrites.
SIDE is the requested resolution, WRITTEN lists prior edits, and
INITIAL-OPERATION identifies the tree before any edits."
  (let* ((paths (mapcar (lambda (edit) (consult-jj-conflicted-file-path (consult-jj-conflict-edit-file edit))) edits))
         (raw (consult-jj-conflict-files root paths revision t))
         inherited updated)
    (dolist (edit edits)
      (let* ((file (copy-consult-jj-conflicted-file (consult-jj-conflict-edit-file edit)))
             (path (consult-jj-conflicted-file-path file))
             (working (equal (consult-jj-conflicted-file-source-rev file) "@"))
             (fresh (cl-find path raw :key #'consult-jj-conflicted-file-path :test #'equal))
             (text (if fresh (consult-jj-conflicted-file-contents fresh) (consult-jj-conflict-contents root revision path)))
             (receipt (and (not (and fresh (consult-jj-conflicted-file-unsupported fresh)))
                           (consult-jj-conflict-reconcile (consult-jj-conflict-edit-receipt edit) text
                                                          (and fresh (consult-jj-conflicted-file-blocks fresh))))))
        (when working (consult-jj-conflict-resolve--verify-rebased-buffer root revision edit))
        (if (or (not receipt) (consult-jj-conflict-edit-dirty edit))
            (push (consult-jj-conflict-resolve--prepare-overlap root revision edit side written initial-operation fresh) updated)
          (when working
            (with-current-buffer (consult-jj-conflict-edit-buffer edit)
              (consult-jj-conflict-sync-working-buffer)))
          (setq receipt (consult-jj-conflict-scope-receipt root revision path receipt working))
          (unless receipt (user-error "Cannot locate rebased conflicts in %s" path))
          (push revision (consult-jj-conflict-receipt-versions receipt))
          (setf (consult-jj-conflicted-file-commit-id file) revision
                (consult-jj-conflicted-file-source-rev file) (if working "@" revision)
                (consult-jj-conflicted-file-receipt file) receipt)
          (let* ((item (consult-jj-conflict-resolve--selection-create :file file :indices (consult-jj-conflict-edit-indices edit)))
                 (next (consult-jj-conflict-resolve--prepare-selection root item side)))
            (if next
                (progn (setf (consult-jj-conflict-edit-origin next) (consult-jj-conflict-edit-origin edit))
                       (push next updated))
              (push receipt inherited))))))
    (dolist (record inherited)
      (consult-jj-conflict-record-receipt
       root (consult-jj-conflict-receipt-original record) record))
    (nreverse updated)))

(defun consult-jj-conflict-resolve--prepare-overlap (root successor edit side written initial-operation fresh)
  "Carry EDIT forward when SUCCESSOR in ROOT overlaps an earlier write.
Use FRESH conflict data, WRITTEN edits, and INITIAL-OPERATION to apply SIDE."
  (let* ((file (consult-jj-conflict-edit-file edit))
         (revision (consult-jj-conflicted-file-commit-id file))
         (path (consult-jj-conflicted-file-path file))
         (record (consult-jj-conflict-edit-receipt edit))
         (terms (consult-jj-conflict-receipt-terms record))
         (blocks (mapcar #'consult-jj-conflict-unlabelled terms))
         (indices (copy-sequence (consult-jj-conflict-edit-indices edit)))
         inherited)
    (unless (or (consult-jj-conflict-edit-dirty edit)
                (and fresh (equal "Multi-sided conflict" (consult-jj-conflicted-file-unsupported fresh))))
      (user-error "Cannot verify rebased conflicts in %.12s %s" successor path))
    (dolist (parent written)
      (let* ((parent-file (consult-jj-conflict-edit-file parent))
             (parent-id (consult-jj-conflict-edit-origin parent)))
        (when (and (equal path (consult-jj-conflicted-file-path parent-file))
                   (not (string-empty-p (consult-jj-conflict-read
                                         root "--ignore-working-copy" "log" "-G" "-r"
                                         (format "commit_id(%s) & ::commit_id(%s)" parent-id revision) "-T" "commit_id"))))
          (unless (and (not (consult-jj-conflict-edit-dirty parent))
                       (equal blocks (mapcar #'consult-jj-conflict-unlabelled
                                             (consult-jj-conflict-receipt-terms (consult-jj-conflict-edit-receipt parent)))))
            (user-error "Cannot verify inherited conflict contents in %.12s %s" successor path))
          (setq inherited t)
          (dolist (i (consult-jj-conflict-edit-indices parent))
            (when (eq (nth i (consult-jj-conflict-edit-before-states parent))
                      (nth i (consult-jj-conflict-edit-before-states edit)))
              (cl-pushnew i indices))))))
    (unless (or inherited (equal (consult-jj-conflict-contents root revision path)
                                 (consult-jj-conflict-contents root successor path)))
      (user-error "Cannot verify the origin of rebased conflict in %.12s %s" successor path))
    (let ((copy (copy-consult-jj-conflict-edit edit))
          (states (copy-sequence (consult-jj-conflict-edit-states edit)))
          (target (copy-consult-jj-conflicted-file file)))
      (dolist (index indices) (setf (nth index states) side))
      (with-temp-buffer
        (insert (consult-jj-conflict-edit-text edit))
        (pcase-let ((`(,text . ,ranges) (consult-jj-conflict-resolve--render
                                         terms (consult-jj-conflict-edit-ranges edit) states indices)))
          (setf (consult-jj-conflict-edit-text copy) text (consult-jj-conflict-edit-ranges copy) ranges)))
      (setf (consult-jj-conflicted-file-commit-id target) successor
            (consult-jj-conflict-edit-file copy) target (consult-jj-conflict-edit-indices copy) indices
            (consult-jj-conflict-edit-states copy) states
            (consult-jj-conflict-edit-stage-operation copy) initial-operation
            (consult-jj-conflict-edit-stage-revision copy) revision)
      copy)))

(defun consult-jj-conflict-resolve--verify-rebased-buffer (root revision edit)
  "Verify the working buffer for EDIT against REVISION in ROOT."
  (let* ((file (consult-jj-conflict-edit-file edit))
         (path (consult-jj-conflicted-file-path file))
         (buffer (consult-jj-conflict-edit-buffer edit)))
    (unless (and (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (and (not buffer-read-only) (= (buffer-chars-modified-tick) (consult-jj-conflict-edit-tick edit))
                        (equal (file-truename buffer-file-name) (file-truename (expand-file-name (concat "./" path) root)))))
                 (equal (consult-jj-conflict-contents root revision path t)
                        (with-temp-buffer (insert-file-contents (expand-file-name (concat "./" path) root)) (buffer-string))))
      (user-error "Working buffer or file changed unexpectedly during resolution of %s" path))
    (setf (consult-jj-conflict-edit-rebase-time edit)
          (file-attribute-modification-time (file-attributes (buffer-file-name buffer))))))

(defun consult-jj-conflict-resolve--selection (root targets)
  "Collect and deduplicate conflict selections for TARGETS in ROOT."
  (let ((sources (make-hash-table :test #'equal))
        (diffs (make-hash-table :test #'equal))
        (paths (make-hash-table :test #'equal)) result)
    (dolist (target targets)
      (pcase-let* ((`(,source ,path ,original ,hunk) (consult-jj-conflict-resolve--target-scope target))
                   (cached (gethash source sources 'missing))
                   (files (if (eq cached 'missing) (puthash source (consult-jj-conflict-files root nil source) sources) cached))
                   (selected (if path (when-let* ((file (cl-find path files :key #'consult-jj-conflicted-file-path :test #'equal)))
                                        (list file))
                               files)))
        (let ((hunks (cond ((consult-jj-hunk-p target) (list target))
                           ((consult-jj-modified-file-p target) (consult-jj-modified-file-hunks target)))))
          (when hunks
            (let* ((revision (if files (consult-jj-conflicted-file-commit-id (car files))
                               (if (equal source "@") source (consult-jj-conflict-visible-source root source))))
                   (snapshot (gethash revision diffs 'missing))
                   (live (if (eq snapshot 'missing)
                             (puthash revision (consult-jj-collect-hunks root (consult-jj-conflict-revision revision)) diffs)
                           snapshot)))
              (consult-jj-conflict-resolve--check-modified root target hunks path live))))
        (when original (consult-jj-conflict-resolve--check-source root original (car selected)))
        (dolist (file selected)
          (when-let* ((indices (consult-jj-conflict-resolve--target-indices root target hunk file))
                      (key (cons (consult-jj-conflicted-file-commit-id file) (consult-jj-conflicted-file-path file)))
                      (item (or (gethash key paths)
                                (puthash key (consult-jj-conflict-resolve--selection-create
                                              :file file :hunk (or hunk (car (consult-jj-conflict-file-hunks file root)))) paths))))
            (cl-pushnew item result :test #'eq)
            (setf (consult-jj-conflict-resolve--selection-indices item)
                  (cl-union (consult-jj-conflict-resolve--selection-indices item) indices))))))
    (nreverse result)))

(defun consult-jj-conflict-resolve--target-indices (root target hunk file)
  "Return the block indices in FILE selected by TARGET in ROOT.
Use HUNK when the target identifies a specific conflict block."
  (cond ((consult-jj-conflicted-file-unsupported file)
         (unless (and (consult-jj-hunk-p target) (consult-jj-hunk-supported target)
                      (> (consult-jj-conflicted-file-sides file) 2)
                      (null (consult-jj-conflict-resolve--diff-indices root file target)))
           (user-error "%.12s %s: %s" (consult-jj-conflicted-file-commit-id file) (consult-jj-conflicted-file-path file)
                       (consult-jj-conflicted-file-unsupported file))))
        (hunk (list (consult-jj-conflict-resolve--selection-index hunk file)))
        ((consult-jj-hunk-p target) (consult-jj-conflict-resolve--diff-indices root file target))
        (t (number-sequence 0 (1- (length (consult-jj-conflicted-file-blocks file)))))))

(defun consult-jj-conflict-resolve--target-scope (target)
  "Return the source, path, original file, and conflict hunk for TARGET."
  (if (consult-jj-commit-p target) (list (consult-jj-commit-id target) nil nil nil)
    (let* ((hunk (and (consult-jj-conflicted-hunk-p target) target))
           (file (if hunk (consult-jj-conflicted-hunk-file hunk) (and (consult-jj-conflicted-file-p target) target)))
           (scope
            (cond (file (list (consult-jj-conflicted-file-source-rev file) (consult-jj-conflicted-file-path file) file hunk))
                  ((consult-jj-modified-file-p target)
                   (list (consult-jj-modified-file-source-rev target)
                         (or (consult-jj-modified-file-after-path target) (consult-jj-modified-file-before-path target)) nil nil))
                  ((consult-jj-hunk-p target)
                   (list (consult-jj-hunk-source-rev target) (or (consult-jj-hunk-new-path target) (consult-jj-hunk-old-path target))
                         nil nil))
                  (t (user-error "Expected a commit, file, or hunk conflict target")))))
      (unless (and (stringp (cadr scope)) (not (string-empty-p (cadr scope)))) (user-error "Missing target path"))
      scope)))

(defun consult-jj-conflict-resolve--check-modified (root target hunks path live)
  "Verify that TARGET's HUNKS at PATH still match the LIVE diff in ROOT."
  (let ((current (cl-remove-if-not
                  (lambda (hunk) (equal path (or (consult-jj-hunk-new-path hunk) (consult-jj-hunk-old-path hunk)))) live)))
    (unless (and current (or (not (consult-jj-modified-file-p target)) (= (length hunks) (length current))))
      (user-error "Stale modified target for %s" path))
    (dolist (hunk hunks)
      (let* ((captured (consult-jj-hunk-snapshot hunk))
             (now (consult-jj-hunk-snapshot (car current)))
             (changes (cl-remove-if-not (lambda (line) (memq (consult-jj-hunk-line-type line) '(added removed)))
                                        (consult-jj-hunk-lines hunk))))
        (unless
            (and
             (or (null captured)
                 (and (equal (car captured) (car now)) (equal (nth 2 captured) (nth 2 now))
                      (or (equal (cadr captured) (cadr now))
                          (equal (consult-jj-conflict-visible-source root (cadr captured)) (cadr now)))))
             (cl-some (lambda (candidate)
                        (and (equal (consult-jj-hunk-old-path candidate) (consult-jj-hunk-old-path hunk))
                             (equal (consult-jj-hunk-new-path candidate) (consult-jj-hunk-new-path hunk))
                             (eq (consult-jj-hunk-status candidate) (consult-jj-hunk-status hunk))
                             (if captured
                                 (and (equal (consult-jj-hunk-hunk-header hunk) (consult-jj-hunk-hunk-header candidate))
                                      (equal (consult-jj-hunk-file-header hunk) (consult-jj-hunk-file-header candidate))
                                      (equal (consult-jj-hunk-lines hunk) (consult-jj-hunk-lines candidate)))
                               (and changes (cl-subsetp changes (consult-jj-hunk-lines candidate) :test #'equal)))))
                      current))
          (user-error "Stale modified hunk in %s" path))))))

(defun consult-jj-conflict-resolve--check-source (root original current)
  "Verify that ORIGINAL and CURRENT still identify the same conflict in ROOT."
  (let ((revision (consult-jj-conflicted-file-commit-id original))
        (receipt (and current (consult-jj-conflicted-file-receipt current))))
    (unless (and current (equal (file-truename root) (consult-jj-conflicted-file-workspace original))
                 (equal (consult-jj-conflicted-file-change-id original) (consult-jj-conflicted-file-change-id current))
                 (if (equal (consult-jj-conflicted-file-source-rev original) "@")
                     (and (equal (consult-jj-conflicted-file-source-rev current) "@")
                          (or (equal revision (consult-jj-conflicted-file-commit-id current))
                              (and receipt (member revision (consult-jj-conflict-receipt-versions receipt)))))
                   (not (equal (consult-jj-conflicted-file-source-rev current) "@"))))
      (user-error "Stale conflict target for %s" (consult-jj-conflicted-file-path original)))))

(defun consult-jj-conflict-resolve--diff-indices (root file hunk)
  "Return the conflict block indices in FILE touched by diff HUNK in ROOT."
  (when (consult-jj-hunk-supported hunk)
    (let* ((id (consult-jj-conflicted-file-commit-id file))
           (path (consult-jj-conflicted-file-path file))
           (receipt (consult-jj-conflicted-file-receipt file))
           (record (and receipt (consult-jj-conflict-scope-receipt root id path receipt t))))
      (when (zerop (consult-jj-hunk-new-count hunk))
        (let* ((diff (consult-jj-conflict-read
                      root "--ignore-working-copy" "diff" "--git" "--context" "0" "-r" (consult-jj-conflict-revision id)
                      "--" (concat "root-file:" (json-encode-string path))))
               (current (consult-jj-diff-parse-diff diff root id)))
          (unless (cl-some (lambda (now)
                             (and (= (consult-jj-hunk-new-start now) (consult-jj-hunk-new-start hunk))
                                  (equal (consult-jj-hunk-lines now) (consult-jj-hunk-lines hunk)))) current)
            (user-error "Stale deletion boundary in %.12s %s" id path))))
      (with-temp-buffer
        (insert (consult-jj-conflict-contents root id path t))
        (let ((ranges (if record (consult-jj-conflict-receipt-positions record) (consult-jj-conflict-buffer-blocks)))
              (changes (consult-jj-conflict-resolve--diff-spans hunk)) indices)
          (when (and (consult-jj-conflicted-file-unsupported file)
                     (or (null ranges) (save-excursion (goto-char (point-min)) (search-forward "\0" nil t))))
            (user-error "%.12s %s: %s" id path (consult-jj-conflicted-file-unsupported file)))
          (when (or (and receipt (not record)) (memq nil ranges)) (user-error "Stale conflict positions in %s" path))
          (dolist (span changes)
            (let* ((start (car span)) (end (cdr span)) (boundary (= start end))
                   (matches
                    (cl-loop for (begin . stop) in ranges for i from 0
                             for retained = (and record (not (eq 'unresolved (nth i (consult-jj-conflict-receipt-states record)))))
                             when (cond (boundary (if retained (<= begin start stop) (< begin start stop)))
                                        ((= begin stop) (and retained (<= start begin) (< begin end)))
                                        (t (and (< start stop) (< begin end))))
                             collect i)))
              (when (and boundary (cdr matches)) (user-error "Ambiguous deletion boundary in %s" path))
              (setq indices (cl-union indices matches))))
          indices)))))

(defun consult-jj-conflict-resolve--diff-spans (hunk)
  "Return the changed line spans of HUNK in the current buffer."
  (goto-char (point-min))
  (let* ((line (if (zerop (consult-jj-hunk-new-count hunk)) (1+ (consult-jj-hunk-new-start hunk))
                 (consult-jj-hunk-new-start hunk)))
         (lines (consult-jj-hunk-lines hunk))
         removed added changes)
    (unless (zerop (forward-line (1- line))) (user-error "Stale modified hunk"))
    (dolist (entry (append lines (list nil)))
      (pcase (and entry (consult-jj-hunk-line-type entry))
        ((or 'context 'nil)
         (when (and removed (not added)) (push (cons removed removed) changes))
         (setq removed nil added nil))
        ('removed (unless removed (setq removed (point)))))
      (when (and entry (memq (consult-jj-hunk-line-type entry) '(context added)))
        (let ((start (point)))
          (unless (and (= line (consult-jj-hunk-line-new-lineno entry))
                       (equal (consult-jj-hunk-line-text entry) (buffer-substring-no-properties start (line-end-position))))
            (user-error "Stale modified hunk at line %d" line))
          (forward-line)
          (cl-incf line)
          (when (eq 'added (consult-jj-hunk-line-type entry))
            (setq added t)
            (push (cons start (point)) changes)))))
    changes))

(defun consult-jj-conflict-resolve--prepare-selection (root item side)
  "Prepare a resolution of SIDE for selected ITEM in ROOT."
  (let* ((file (consult-jj-conflict-resolve--selection-file item))
         (hunk (consult-jj-conflict-resolve--selection-hunk item))
         (path (consult-jj-conflicted-file-path file))
         (receipt (consult-jj-conflicted-file-receipt file))
         (indices (cl-remove-if
                   (lambda (i) (eq side (if receipt (nth i (consult-jj-conflict-receipt-states receipt)) 'unresolved)))
                   (consult-jj-conflict-resolve--selection-indices item))))
    (when indices
      (if (equal (consult-jj-conflicted-file-source-rev file) "@")
          (let ((absolute (expand-file-name (concat "./" path) root)))
            (with-current-buffer (or (find-buffer-visiting absolute) (find-file-noselect absolute))
              (save-restriction
                (widen)
                (consult-jj-conflict-resolve--prepare-choice file (or receipt (consult-jj-conflict-initial-receipt file hunk))
                                                             indices side))))
        (with-temp-buffer
          (insert (consult-jj-conflict-contents root (consult-jj-conflicted-file-commit-id file) path))
          (setq buffer-file-coding-system last-coding-system-used)
          (set-buffer-modified-p nil)
          (consult-jj-conflict-resolve--prepare-choice file
                                                       (if receipt (copy-consult-jj-conflict-receipt receipt)
                                                         (consult-jj-conflict-initial-receipt file hunk)) indices side))))))

(defun consult-jj-conflict-resolve--selection-index (hunk current)
  "Find the block index for HUNK in CURRENT conflict data."
  (let* ((file (consult-jj-conflicted-hunk-file hunk))
         (index (1- (consult-jj-conflicted-hunk-ordinal hunk)))
         (receipt (consult-jj-conflicted-file-receipt current)))
    (unless (and (>= index 0) (nth index (consult-jj-conflicted-file-blocks file)))
      (user-error "Invalid conflict block"))
    (if (not (and receipt (consult-jj-conflict-receipt-layout receipt)))
        (consult-jj-conflict-matching-index file current index)
      (let* ((origin (consult-jj-conflict-receipt-original receipt))
             (id (or (nth index (consult-jj-conflicted-file-block-ids file))
                     (nth (consult-jj-conflict-matching-index file origin index) (consult-jj-conflict-block-ids origin)))))
        (or (cl-position id (consult-jj-conflicted-file-block-ids current) :test #'equal)
            (user-error "The selected conflict in %s changed shape.  Select its current blocks" (consult-jj-conflicted-file-path file)))))))

(defun consult-jj-conflict-resolve--prepare-choice (file receipt indices side)
  "Prepare a resolution of SIDE for block INDICES of FILE using RECEIPT."
  (let* ((path (consult-jj-conflicted-file-path file))
         (states (copy-sequence (consult-jj-conflict-receipt-states receipt)))
         (ranges (consult-jj-conflict-receipt-positions receipt))
         (original (consult-jj-conflict-receipt-original receipt))
         (tick (buffer-chars-modified-tick)))
    (when buffer-read-only (user-error "Cannot resolve a conflict in read-only buffer %s" (buffer-name)))
    (unless (and (cl-every (lambda (index) (nth index ranges)) indices)
                 (cl-loop with previous = (point-min) for range in ranges for saved in (consult-jj-conflict-receipt-ranges receipt)
                          always (if range (and (<= previous (car range) (cdr range)) (setq previous (cdr range)))
                                   (null saved))))
      (user-error "Cannot verify the recorded conflict in %s" path))
    (when (and (buffer-modified-p)
               (not (y-or-n-p (format "Include unsaved edits to %s in this resolution? " path))))
      (user-error "Conflict resolution cancelled"))
    (dolist (index indices) (setf (nth index states) side))
    (pcase-let ((`(,text . ,new-ranges) (consult-jj-conflict-resolve--render (consult-jj-conflict-receipt-terms receipt) ranges states indices)))
      (consult-jj-conflict-edit-create
       :file file :origin (consult-jj-conflicted-file-commit-id file) :receipt receipt :states states :indices indices
       :before-states (consult-jj-conflict-receipt-states receipt) :ranges new-ranges :text text
       :coding buffer-file-coding-system :dirty (and buffer-file-name (buffer-modified-p)) :seed (and (eq side 'unresolved) (consult-jj-conflicted-file-commit-id original))
       :buffer (and (equal (consult-jj-conflicted-file-source-rev file) "@") (current-buffer)) :tick tick))))

(defun consult-jj-conflict-resolve--render (terms ranges states indices)
  "Render conflict TERMS at RANGES according to STATES and selected INDICES."
  (let ((live (current-buffer)) (cursor (point-min)) result)
    (with-temp-buffer
      (cl-loop for range in ranges for state in states
               for block in terms for i from 0
               if (null range) do (push nil result)
               else do (insert-buffer-substring live cursor (car range))
               and do (let ((start (point)))
                        (cond ((eq state 'unresolved) (insert block))
                              ((memq i indices) (insert (consult-jj-conflict-side-text block state)))
                              (t (insert-buffer-substring live (car range) (cdr range))))
                        (push (cons start (point)) result))
               and do (setq cursor (cdr range)))
      (insert-buffer-substring live cursor)
      (setq result (nreverse result))
      (consult-jj-conflict-check-literal-markers
       (cl-loop for state in states for range in result when (eq state 'unresolved) collect range))
      (cons (buffer-string) result))))

(defun consult-jj-conflict-resolve--at-point (root)
  "Return the conflict or recorded resolution at point in ROOT."
  (unless buffer-file-name (user-error "Visit a conflicted working file first"))
  (let* ((path (file-relative-name buffer-file-name root))
         (file (car (consult-jj-conflict-files root (list path) "@")))
         (receipt (and file (consult-jj-conflicted-file-receipt file)))
         (blocks (consult-jj-conflict-buffer-blocks))
         (locations (and receipt (consult-jj-conflict-receipt-positions receipt)))
         (matches
          (when file
            (cl-loop for hunk in (consult-jj-conflict-file-hunks file root) for i from 0
                     for range = (if receipt (nth i locations)
                                   (assq (consult-jj-conflict-working-start hunk blocks) blocks))
                     when (and range (<= (car range) (point))
                               (or (< (point) (cdr range)) (= (point) (car range) (cdr range))))
                     collect hunk))))
    (unless (= (length matches) 1) (user-error "Point must identify one known conflict in %s" path))
    (car matches)))

;;; Historical drafts and previews

(cl-defstruct (consult-jj-conflict-draft--row (:constructor consult-jj-conflict-draft--row-create))
  state range term id position)

(defvar-local consult-jj-conflict-draft--draft-file nil)
(defvar-local consult-jj-conflict-draft--draft-receipt nil)
(defvar-local consult-jj-conflict-draft--draft-markers nil)
(defvar-local consult-jj-conflict-draft--draft-base nil)
(defvar-local consult-jj-conflict-draft--visited nil)

(defconst consult-jj-conflict-draft--native-marker-faces
  '(("^[<>]\\{7,\\} conflict [0-9]+ of [0-9]+.*$" . 'smerge-markers)
    ("^%\\{7,\\} diff from:.*$" . 'smerge-markers)
    ("^\\\\\\{7,\\} +to:.*$" . 'smerge-markers)
    ("^\\(?:[+]\\{7,\\}\\|[-]\\{7,\\}\\) .*$" . 'smerge-markers)))

(defun consult-jj-conflict-draft--find-draft (file)
  "Find a live draft buffer for FILE's workspace, revision, and path."
  (let ((root (consult-jj-conflicted-file-workspace file))
        (revision (consult-jj-conflicted-file-commit-id file)))
    (cl-loop for buffer in (buffer-list)
             for draft = (buffer-local-value 'consult-jj-conflict-draft--draft-file buffer)
             when (and draft (equal root (consult-jj-conflicted-file-workspace draft))
                       (equal (consult-jj-conflicted-file-path draft) (consult-jj-conflicted-file-path file))
                       (equal (consult-jj-conflicted-file-change-id draft) (consult-jj-conflicted-file-change-id file)))
             thereis (let ((previous (consult-jj-conflicted-file-commit-id draft)))
                       (cond ((equal previous revision) buffer)
                             ((equal revision (condition-case nil (consult-jj-conflict-visible-source root previous)
                                                (user-error nil)))
                              (with-current-buffer buffer
                                (unless (buffer-modified-p)
                                  (consult-jj-conflict-draft--load-draft file (consult-jj-conflicted-file-receipt file))))
                              buffer))))))

(defun consult-jj-conflict-draft--historical-buffer (root absolute file)
  "Create a historical conflict draft for FILE in ROOT.
Use ABSOLUTE to select the major mode for the draft."
  (let ((buffer (generate-new-buffer (format "*jj %s at %.12s*" (consult-jj-conflicted-file-path file)
                                             (consult-jj-conflicted-file-commit-id file)))))
    (with-current-buffer buffer
      (setq default-directory root)
      (consult-jj-conflict-draft--load-draft file (consult-jj-conflicted-file-receipt file) absolute)
      (add-hook 'before-change-functions #'consult-jj-conflict-draft--draft-before-change nil t)
      (add-hook 'write-contents-functions #'consult-jj-conflict-draft--save-draft nil t))
    buffer))

(defun consult-jj-conflict-draft--load-draft (file receipt &optional absolute)
  "Load FILE and RECEIPT into the current draft, using ABSOLUTE for mode setup."
  (save-restriction
    (widen)
    (let* ((root (consult-jj-conflicted-file-workspace file))
           (path (consult-jj-conflicted-file-path file))
           (revision (consult-jj-conflicted-file-commit-id file))
           (text (consult-jj-conflict-contents root revision path))
           (coding last-coding-system-used)
           (draft (current-buffer)))
      (unless (equal text (buffer-substring-no-properties (point-min) (point-max)))
        (with-temp-buffer
          (insert text)
          (let ((source (current-buffer)) (inhibit-read-only t))
            (with-current-buffer draft
              (replace-region-contents (point-min) (point-max) (lambda () source))))))
      (when absolute (let ((buffer-file-name absolute)) (set-auto-mode)))
      (setq buffer-file-coding-system coding consult-jj-conflict-draft--draft-base text
            consult-jj-conflict-draft--draft-file file
            consult-jj-conflict-draft--draft-receipt (or receipt (and (consult-jj-conflicted-file-blocks file)
                                                                      (consult-jj-conflict-initial-receipt file nil)))
            consult-jj-conflict-draft--draft-markers
            (mapcar #'consult-jj-conflict-range-markers
                    (if consult-jj-conflict-draft--draft-receipt (consult-jj-conflict-receipt-positions consult-jj-conflict-draft--draft-receipt)
                      (consult-jj-conflict-buffer-blocks))))
      (when receipt
        (let ((copy (copy-consult-jj-conflict-receipt receipt))
              (ranges (mapcar (lambda (markers) (and markers (cons (marker-position (car markers)) (marker-position (cdr markers)))))
                              consult-jj-conflict-draft--draft-markers)))
          (setf (consult-jj-conflict-receipt-ranges copy) ranges
                (consult-jj-conflict-receipt-text copy) text
                (consult-jj-conflict-receipt-buffer copy) nil
                (consult-jj-conflict-receipt-markers copy) nil)
          (setq consult-jj-conflict-draft--draft-receipt copy)))
      (rename-buffer (format "*jj %s at %.12s*" path revision) t)
      (setq-local header-line-format (format "%s  ·  %s  ·  %s" path revision root))
      (set-buffer-modified-p nil))))

(defun consult-jj-conflict-draft--save-draft ()
  "Save the current draft through Jujutsu, returning non-nil when handled."
  (save-restriction
    (widen)
    (let ((text (buffer-substring-no-properties (point-min) (point-max))))
      (if (equal text consult-jj-conflict-draft--draft-base)
          (set-buffer-modified-p nil)
        (consult-jj-conflict-draft--write-draft text (buffer-chars-modified-tick)))))
  t)

(defun consult-jj-conflict-draft--write-draft (text tick)
  "Write draft TEXT if the current buffer still has modification TICK."
  (let* ((file (copy-consult-jj-conflicted-file consult-jj-conflict-draft--draft-file))
         (path (consult-jj-conflicted-file-path file))
         (root (consult-jj-conflicted-file-workspace file))
         (revision (consult-jj-conflict-visible-source root (consult-jj-conflicted-file-commit-id file)))
         (base consult-jj-conflict-draft--draft-base)
         (receipt (and consult-jj-conflict-draft--draft-receipt (copy-consult-jj-conflict-receipt consult-jj-conflict-draft--draft-receipt))))
    (when (and (consult-jj-conflicted-file-unsupported file)
               (or (<= (consult-jj-conflicted-file-sides file) 2)
                   (string-search "\0" base)
                   (not (with-temp-buffer (insert base) (consult-jj-conflict-buffer-blocks)))))
      (user-error "Cannot write the non-text conflict in %.12s %s" revision path))
    (unless (equal base (consult-jj-conflict-contents root revision path))
      (user-error "The source contents of %.12s %s changed.  The draft has been retained" revision path))
    (when (and consult-jj-conflict-modify-historical-conflict-confirm
               (not (y-or-n-p (format "Modify %s in commit %s? " path revision))))
      (user-error "Historical conflict save cancelled"))
    (setf (consult-jj-conflicted-file-source-rev file) revision
          (consult-jj-conflicted-file-commit-id file) revision)
    (let ((consult-jj-jj-global-flags (consult-jj-conflict-rewrite-flags root revision)))
      (unless (= tick (buffer-chars-modified-tick))
        (user-error "Draft changed during confirmation.  Review it before saving"))
      (let* ((edit (consult-jj-conflict-draft--draft-edit file receipt text))
             (operation (consult-jj-conflict-write-group root (list edit)))
             (successor (consult-jj-conflict-rewritten-at root operation revision (consult-jj-conflicted-file-change-id file))))
        (consult-jj-conflict-record-operation operation)
        (when receipt (consult-jj-conflict-draft--record-draft root edit successor))
        (setf (consult-jj-conflicted-file-source-rev file) successor
              (consult-jj-conflicted-file-commit-id file) successor)
        (consult-jj-conflict-draft--load-draft file receipt)
        (let ((consult-jj-commit-modified-root root)) (run-hooks 'consult-jj-commit-modified-hook))))))

(defun consult-jj-conflict-draft--record-draft (root edit revision)
  "Record the draft resolution from EDIT at REVISION in ROOT."
  (let* ((file (consult-jj-conflict-edit-file edit))
         (receipt (consult-jj-conflict-edit-receipt edit))
         (text (consult-jj-conflict-contents root revision (consult-jj-conflicted-file-path file)))
         (submitted (consult-jj-conflict-edit-text edit))
         (states (consult-jj-conflict-edit-states edit))
         (ranges (consult-jj-conflict-edit-ranges edit)))
    (unless (equal submitted text)
      (let ((rows (consult-jj-conflict-draft--normalized-rows receipt submitted states ranges text revision)))
        (consult-jj-conflict-draft--set-layout receipt rows text)
        (setq states (mapcar #'consult-jj-conflict-draft--row-state rows)
              ranges (mapcar #'consult-jj-conflict-draft--row-range rows))))
    (setf (consult-jj-conflict-receipt-states receipt) states
          (consult-jj-conflict-receipt-working receipt) nil
          (consult-jj-conflict-receipt-buffer receipt) nil
          (consult-jj-conflict-receipt-markers receipt) nil
          (consult-jj-conflict-receipt-text receipt) text
          (consult-jj-conflict-receipt-canonical-text receipt) text
          (consult-jj-conflict-receipt-ranges receipt) ranges
          (consult-jj-conflict-receipt-canonical-ranges receipt) ranges)
    (consult-jj-conflict-remember root file receipt revision)))

(defun consult-jj-conflict-draft--normalized-rows (receipt submitted states ranges text revision)
  "Map RECEIPT's submitted RANGES and STATES to materialized TEXT at REVISION.
Use SUBMITTED as the draft before materialization."
  (let* ((layout (or (consult-jj-conflict-receipt-layout receipt) (consult-jj-conflict-receipt-original receipt)))
         (blocks (with-temp-buffer (insert text) (consult-jj-conflict-buffer-blocks)))
         (known (delq nil (copy-sequence ranges)))
         (windows (consult-jj-conflict-block-windows submitted known text blocks))
         (old-windows (consult-jj-conflict-block-windows submitted known submitted
                                                         (cl-loop for r in ranges for s in states when (eq s 'unresolved) collect r)))
         (claims (make-hash-table :test #'equal))
         rows)
    (cl-loop for state in states for range in ranges for term in (consult-jj-conflict-receipt-terms receipt)
             for id in (consult-jj-conflict-block-ids layout)
             for window = (and range (pop windows)) for old-window = (and range (pop old-windows))
             for matches = (and range (consult-jj-conflict-draft--saved-matches submitted range state old-window text window blocks))
             for match = (and (length= matches 1) (car matches))
             do (cond ((eq (car match) 'unresolved)
                       (consult-jj-conflict-claim claims (cons (cadr match) (caddr match)) id))
                      ((or match (not (eq state 'unresolved)))
                       (push (consult-jj-conflict-draft--row-create
                              :state (or (car match) state) :range (and match (cons (cadr match) (caddr match)))
                              :term term :id id :position (or (cadr match) (car window) 1)) rows))))
    (pcase-dolist (`(,start . ,end) blocks)
      (let ((id (gethash (cons start end) claims)))
        (push (consult-jj-conflict-draft--row-create
               :state 'unresolved :range (cons start end) :term (substring text (1- start) (1- end))
               :id (if (consp id) id (list revision 'part start)) :position start) rows)))
    (seq-sort-by #'consult-jj-conflict-draft--row-position #'< (nreverse rows))))

(defun consult-jj-conflict-draft--set-layout (receipt rows text)
  "Update RECEIPT's block layout from ROWS in TEXT."
  (let ((layout (copy-consult-jj-conflicted-file (consult-jj-conflict-receipt-original receipt)))
        (cursor 1) ranges)
    (with-temp-buffer
      (dolist (row rows)
        (let* ((range (consult-jj-conflict-draft--row-range row))
               (start (max cursor (consult-jj-conflict-draft--row-position row))))
          (insert (substring text (1- cursor) (1- start)))
          (let ((begin (point)))
            (insert (consult-jj-conflict-draft--row-term row))
            (push (cons begin (point)) ranges))
          (setq cursor (or (cdr range) start))))
      (insert (substring text (1- cursor)))
      (setf (consult-jj-conflicted-file-contents layout) (buffer-string)
            (consult-jj-conflicted-file-blocks layout) (nreverse ranges)
            (consult-jj-conflicted-file-block-ids layout) (mapcar #'consult-jj-conflict-draft--row-id rows)
            (consult-jj-conflict-receipt-layout receipt) layout
            (consult-jj-conflict-receipt-terms receipt) (mapcar #'consult-jj-conflict-draft--row-term rows)))))

(defun consult-jj-conflict-draft--saved-matches (submitted range state old-window text window blocks)
  "Match a saved block by comparing SUBMITTED and TEXT around their windows.
Use RANGE, STATE, OLD-WINDOW, WINDOW, and BLOCKS to constrain the match."
  (when window
    (let* ((body (substring submitted (1- (car range)) (1- (cdr range))))
           (conflict (eq state 'unresolved))
           (sides (if conflict (delete-dups (cl-loop for side in '(upper lower)
                                                     collect (cons 'manual (consult-jj-conflict-side-text body side))))
                    (list (cons state body))))
           (choices (consult-jj-conflict-block-matches text window blocks (and conflict body) sides))
           (parts (and conflict old-window (not (assq 'unresolved choices))
                       (cl-loop for region in blocks when (<= (car window) (car region) (cdr region) (cdr window)) collect region))))
      (or (and parts
               (when-let* ((prior (consult-jj-conflict-draft--window-sides submitted old-window (list range)))
                           ((equal prior (consult-jj-conflict-draft--window-sides text window parts))))
                 (cl-loop for (start . end) in parts collect (list 'unresolved start end))))
          (and (length= choices 1) choices)))))

(defun consult-jj-conflict-draft--window-sides (text window ranges)
  "Return the sides between the conflict RANGES inside WINDOW in TEXT."
  (condition-case nil
      (mapcar (lambda (side)
                (with-temp-buffer
                  (let ((cursor (car window)))
                    (pcase-dolist (`(,begin . ,end) ranges)
                      (insert (substring text (1- cursor) (1- begin))
                              (consult-jj-conflict-side-text (substring text (1- begin) (1- end)) side))
                      (setq cursor end))
                    (insert (substring text (1- cursor) (1- (cdr window))))
                    (buffer-string))))
              '(upper base lower))
    (error nil)))

(defun consult-jj-conflict-draft--draft-before-change (begin end)
  "Discard draft markers when a change from BEGIN to END crosses a boundary."
  (when (< begin end)
    (setq consult-jj-conflict-draft--draft-markers
          (mapcar (lambda (pair)
                    (when pair
                      (let ((start (min (car pair) (cdr pair))) (stop (max (car pair) (cdr pair))))
                        (unless (and (< begin stop) (< start end) (or (< begin start) (> end stop))) pair))))
                  consult-jj-conflict-draft--draft-markers))))

(defun consult-jj-conflict-draft--draft-edit (file receipt text)
  "Build a draft edit for FILE from RECEIPT and the submitted TEXT."
  (let* ((blocks (consult-jj-conflict-buffer-blocks))
         (ranges (consult-jj-conflict-draft--draft-ranges receipt text blocks))
         (states
          (cl-loop for range in ranges for old in (and receipt (consult-jj-conflict-receipt-ranges receipt))
                   for state in (and receipt (consult-jj-conflict-receipt-states receipt))
                   collect (cond ((member range blocks) 'unresolved)
                                 ((and range old (not (eq state 'unresolved))
                                       (equal (substring text (1- (car range)) (1- (cdr range)))
                                              (substring consult-jj-conflict-draft--draft-base (1- (car old)) (1- (cdr old))))) state)
                                 (t 'manual)))))
    (consult-jj-conflict-check-literal-markers (seq-filter (lambda (block) (member block ranges)) blocks))
    (consult-jj-conflict-edit-create :file file :receipt receipt :states states :ranges ranges
                                     :text text :coding buffer-file-coding-system)))

(defun consult-jj-conflict-draft--draft-ranges (receipt text blocks)
  "Match the blocks in TEXT to RECEIPT using the draft markers and BLOCKS."
  (let ((live (mapcar (lambda (pair) (and pair (cons (min (car pair) (cdr pair)) (max (car pair) (cdr pair)))))
                      consult-jj-conflict-draft--draft-markers)))
    (if (not (and receipt (memq nil live))) live
      (let* ((base consult-jj-conflict-draft--draft-base)
             (saved (consult-jj-conflict-receipt-ranges receipt))
             (states (consult-jj-conflict-receipt-states receipt))
             (originals (cl-loop for range in saved for state in states when (and range (eq state 'unresolved)) collect range))
             (matches (consult-jj-conflict-match-blocks
                       (consult-jj-conflict-snapshot-create :text base :ranges originals) blocks))
             (windows (consult-jj-conflict-block-windows base (delq nil (copy-sequence saved)) text blocks)))
        (cl-loop for pos in live for old in saved for state in states
                 for window = (and old (pop windows))
                 for match = (and old (eq state 'unresolved) (pop matches))
                 collect
                 (or pos
                     (and match window (<= (car window) (car match) (cdr match) (cdr window))
                          (equal (consult-jj-conflict-draft--marker-lines (substring base (1- (car old)) (1- (cdr old))))
                                 (consult-jj-conflict-draft--marker-lines (substring text (1- (car match)) (1- (cdr match)))))
                          match)
                     (and old (consult-jj-conflict-draft--replacement-range base old text blocks))))))))

(defun consult-jj-conflict-draft--marker-lines (block)
  "Return the native conflict marker lines in BLOCK."
  (when (string-match (rx string-start (>= 7 "<")) block)
    (let* ((width (match-end 0))
           (markers (regexp-opt (mapcar (lambda (char) (make-string width char)) '(?< ?| ?= ?>))))
           (pattern (concat "\\`" markers "\\(?: .*\\)?\\'")))
      (seq-filter (lambda (line) (string-match-p pattern line)) (string-lines block)))))

(defun consult-jj-conflict-draft--replacement-range (base old text blocks)
  "Locate the replacement for OLD in TEXT using BASE and neighboring BLOCKS."
  (let* ((prefix (substring base 0 (1- (car old))))
         (suffix (substring base (1- (cdr old))))
         (start (1+ (length prefix)))
         (end (1+ (- (length text) (length suffix)))))
    (and (not (string-empty-p prefix)) (not (string-empty-p suffix))
         (<= start end) (string-prefix-p prefix text) (string-suffix-p suffix text)
         (not (cl-some (lambda (block) (and (< (car block) end) (< start (cdr block)))) blocks))
         (cons start end))))

(defun consult-jj-conflict-preview-state (root style)
  "Return a Consult preview state for conflicts in ROOT using STYLE."
  (let* ((preview (consult--buffer-preview))
         (jump (consult--jump-preview))
         owned
         (keep-visited
          (lambda (frame)
            (let ((buffer (window-buffer (frame-selected-window frame))))
              (setq owned (assq-delete-all buffer owned))))))
    (cl-labels
        ((location
           (target)
           (let* ((hunk (and (consult-jj-conflicted-hunk-p target) target))
                  (file (if hunk (consult-jj-conflicted-hunk-file hunk) target))
                  (path (consult-jj-conflicted-file-path file))
                  (absolute (expand-file-name (concat "./" path) root))
                  (working (equal (consult-jj-conflicted-file-source-rev file) "@"))
                  (existing (if working (find-buffer-visiting absolute) (consult-jj-conflict-draft--find-draft file)))
                  (buffer (cond ((buffer-live-p existing) existing)
                                (working (find-file-noselect absolute))
                                (t (consult-jj-conflict-draft--historical-buffer root absolute file)))))
             (unless (buffer-live-p existing)
               (push (cons buffer (buffer-chars-modified-tick buffer)) owned))
             (consult-jj-conflict-draft--file-position buffer file working hunk))))
      (lambda (action target)
        (pcase action
          ('setup (add-hook 'window-selection-change-functions keep-visited))
          ('preview
           (when (eq style 'smerge)
             (funcall jump 'preview nil)
             (let ((pos (and target (location target))))
               (funcall preview action (and pos (marker-buffer pos)))
               (when pos (funcall jump action pos)))))
          ('exit (funcall preview action nil))
          ('return
           (remove-hook 'window-selection-change-functions keep-visited)
           (unwind-protect
               (progn
                 (funcall preview action nil)
                 (when target
                   (if-let* ((pos (location target)))
                       (progn
                         (with-current-buffer (marker-buffer pos) (setq consult-jj-conflict-draft--visited t))
                         (setq owned (assq-delete-all (marker-buffer pos) owned))
                         (consult--jump pos))
                     (user-error "Cannot locate conflict %d in the current buffer"
                                 (consult-jj-conflicted-hunk-ordinal target)))))
             (pcase-dolist (`(,buffer . ,tick) owned)
               (when (and (buffer-live-p buffer) (not (buffer-modified-p buffer))
                          (not (buffer-local-value 'consult-jj-conflict-draft--visited buffer))
                          (= tick (buffer-chars-modified-tick buffer))
                          (not (get-buffer-window buffer t)))
                 (kill-buffer buffer))))))))))

(defun consult-jj-conflict-draft--file-position (buffer file working hunk)
  "Move point in BUFFER to FILE's conflict or selected HUNK.
When WORKING is non-nil, use the live block positions."
  (with-current-buffer buffer
    (unless smerge-mode (smerge-mode 1))
    (save-restriction
      (widen)
      (let* ((blocks (if working (consult-jj-conflict-buffer-blocks)
                       (consult-jj-conflicted-file-blocks file)))
             (receipt (consult-jj-conflicted-file-receipt file))
             (start (cond (consult-jj-conflict-draft--draft-markers
                           (let* ((i (if hunk (1- (consult-jj-conflicted-hunk-ordinal hunk))
                                       (or (and consult-jj-conflict-draft--draft-receipt
                                                (cl-position 'unresolved (consult-jj-conflict-receipt-states consult-jj-conflict-draft--draft-receipt))) 0)))
                                  (markers (nth i consult-jj-conflict-draft--draft-markers)))
                             (and markers (min (car markers) (cdr markers)))))
                          (receipt
                           (let* ((positions (consult-jj-conflict-receipt-positions receipt))
                                  (index (if hunk (1- (consult-jj-conflicted-hunk-ordinal hunk))
                                           (or (cl-position 'unresolved (consult-jj-conflict-receipt-states receipt)) 0))))
                             (car (nth index positions))))
                          ((null hunk) (caar blocks))
                          ((not working) (car (consult-jj-conflicted-hunk-range hunk)))
                          (t (consult-jj-conflict-working-start hunk blocks)))))
        (when (and start (save-excursion
                           (goto-char start)
                           (looking-at "<+ conflict [0-9]+ of [0-9]+")))
          (font-lock-add-keywords nil consult-jj-conflict-draft--native-marker-faces 'append)
          (font-lock-flush))
        (cond (start (copy-marker start))
              ((null hunk) (point-min-marker)))))))

;;; Conflict browser and annotations

(defcustom consult-jj-conflicted-file-annotations
  '(consult-jj-conflict-file-state
    consult-jj-conflict-file-count
    consult-jj-conflict-file-sides
    consult-jj-conflict-file-details)
  "Ordered field functions used to annotate conflicted-file candidates.
Each function receives a `consult-jj-conflicted-file' object and the
original candidate.  Return a string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-conflicted-hunk-annotations
  '(consult-jj-conflict-hunk-state consult-jj-conflict-hunk-ordinal)
  "Ordered field functions used to annotate conflicted-hunk candidates.
Each function receives a `consult-jj-conflicted-hunk' object and the
original candidate.  Return a string, or nil to omit the field."
  :type '(repeat function)
  :group 'consult-jj)

(defcustom consult-jj-conflicted-files-preview-style 'smerge
  "Preview style for the conflicted-file picker." :type '(choice (const smerge) (const none)) :group 'consult-jj)

(defcustom consult-jj-conflicted-hunks-preview-style 'smerge
  "Preview style for the conflicted-hunk picker." :type '(choice (const smerge) (const none)) :group 'consult-jj)

(defun consult-jj-conflict--variant (file side &optional ordinals)
  "Materialize FILE using SIDE for ORDINALS and the upper side elsewhere.
With no ORDINALS, use SIDE for every conflict block."
  (let ((text (consult-jj-conflicted-file-contents file))
        (start 0))
    (with-temp-buffer
      (cl-loop for (begin . end) in (consult-jj-conflicted-file-blocks file)
               for ordinal from 1
               do (insert (substring text start (1- begin))
                          (consult-jj-conflict-side-text
                           (substring text (1- begin) (1- end))
                           (if (or (null ordinals) (memq ordinal ordinals)) side 'upper)))
               do (setq start (1- end)))
      (insert (substring text start))
      (buffer-string))))

(defun consult-jj-conflict--parent-diff (file reason)
  "Return a first-parent patch for conflicted FILE, labeled with REASON.
Attach an Ediff action for the comparison."
  (let* ((root (consult-jj-conflicted-file-workspace file))
         (path (consult-jj-conflicted-file-path file))
         (to (consult-jj-conflict-revision (consult-jj-conflicted-file-commit-id file)))
         (from (consult-jj-conflict-revision
                (car (split-string
                      (consult-jj-jj-run root "--ignore-working-copy" "log" "-G" "-r" to
                                         "-T" "parents.map(|p| p.commit_id()).join(' ')")
                      " " t))))
         (patch (consult-jj-jj-stdout
                 root (list "--ignore-working-copy" "diff" "--git" "--from" from "--to" to
                            "--" (consult-jj-jj-file-pattern path)))))
    (propertize (concat (format "%s (first parent to conflicted revision)\n" reason)
                        (if (string-empty-p patch)
                            (format "diff --git a/%s b/%s\nUnchanged from first parent\n" path path)
                          patch))
                'consult-jj-ediff (lambda () (consult-jj-ediff-file (list file) from to)))))

(defun consult-jj-conflict-diff-section (file targets)
  "Render selected blocks or the complete conflict FILE represented by TARGETS."
  (let ((path (consult-jj-conflicted-file-path file)))
    (if-let* ((reason (consult-jj-conflicted-file-unsupported file)))
        (consult-jj-conflict--parent-diff file reason)
      (let* ((ordinals (unless (memq file targets)
                         (mapcar #'consult-jj-conflicted-hunk-ordinal targets)))
             (upper (consult-jj-conflict--variant file 'upper))
             (lower (consult-jj-conflict--variant file 'lower)))
        (propertize
         (consult-jj-snapshot-diff path upper
                                   (if ordinals (consult-jj-conflict--variant file 'lower ordinals) lower))
         'consult-jj-ediff
         (lambda ()
           (consult-jj-ediff-start-session "upper" "lower" (cons path upper) (cons path lower))))))))

;;;###autoload
(defun consult-jj-conflicted-files (&optional commit)
  "Browse and visit conflicted files in COMMIT, a commit candidate.
Interactively, use the working-copy commit.  With a universal prefix,
choose a commit.  Narrow with u SPC for unresolved or r SPC for resolved."
  (interactive (when (equal current-prefix-arg '(4))
                 (list (consult-jj-conflict--read-source))))
  (consult-jj-conflict--browse (if commit (consult-jj-commit-id commit) "@")
                               nil 'consult-jj-conflicted-file))

;;;###autoload
(defun consult-jj-conflicted-hunks (&optional targets)
  "Browse and visit conflicted hunks for TARGETS.
TARGETS can be a commit candidate or one or more conflicted files from
the same revision.  Interactively, use the working-copy commit.
With a universal prefix, choose a commit.
Narrow with u SPC for unresolved or r SPC for resolved."
  (interactive (when (equal current-prefix-arg '(4))
                 (list (consult-jj-conflict--read-source))))
  (let* ((selected (unless (consult-jj-commit-p targets) (ensure-list targets)))
         (source (cond ((null targets) "@")
                       ((consult-jj-commit-p targets) (consult-jj-commit-id targets))
                       (t (consult-jj-conflict--file-source selected)))))
    (consult-jj-conflict--browse source (mapcar #'consult-jj-conflicted-file-path selected)
                                 'consult-jj-conflicted-hunk)))

(defun consult-jj-conflict--browse (source paths category)
  "Browse conflict candidates of CATEGORY in SOURCE for PATHS."
  (let* ((default-directory (consult-jj-project-root))
         (hunks (eq category 'consult-jj-conflicted-hunk))
         (present (if hunks #'consult-jj-conflict--hunk-rows #'consult-jj-conflict--file-rows))
         (style (if hunks consult-jj-conflicted-hunks-preview-style consult-jj-conflicted-files-preview-style))
         (files (consult-jj-conflict-files default-directory paths source))
         (rows (funcall present files default-directory)))
    (cond
     (rows
      (consult--read
       (consult-jj-session-collection
        rows default-directory (if hunks 'conflicted-hunk 'conflicted-file) paths
        #'consult-jj-conflict--refresh-files present (consult-jj-conflicted-file-source-rev (car files)))
       :prompt (if hunks "Conflicted hunks: " "Conflicted files: ") :category category
       :annotate (consult-jj-annotator
                  category (if hunks consult-jj-conflicted-hunk-annotations
                             consult-jj-conflicted-file-annotations))
       :async-wrap #'consult-jj-session-async-wrap :sort nil :require-match t
       :state (consult-jj-conflict-preview-state default-directory style)
       :narrow '(:keys ((?r . "Resolved") (?u . "Unresolved")) :predicate consult-jj-conflict--narrow)
       :lookup (apply-partially #'consult--lookup-prop category)))
     ((not hunks) (message "No conflicted files in %s." source))
     (files
      (message "No supported conflict blocks in %s: %s." source
               (mapconcat (lambda (file) (format "%s (%s)" (consult-jj-conflicted-file-path file)
                                                 (consult-jj-conflicted-file-unsupported file)))
                          files ", ")))
     (t (message "No supported conflict blocks in %s." source)))))

(defun consult-jj-conflict--file-source (files)
  "Return the revision shared by all conflicted FILES."
  (unless (cl-every #'consult-jj-conflicted-file-p files)
    (user-error "Expected conflicted file targets"))
  (let ((source (consult-jj-conflicted-file-source-rev (car files))))
    (unless (cl-every (lambda (file) (equal source (consult-jj-conflicted-file-source-rev file))) files)
      (user-error "Conflicted files must share one source revision"))
    source))

(defun consult-jj-conflict--hunk-rows (files root)
  "Build conflicted-hunk candidates for FILES in ROOT."
  (cl-loop for file in files append
           (cl-loop for hunk in (consult-jj-conflict-file-hunks file root)
                    collect (propertize (format "%s:%s  %s" (consult-jj-conflicted-file-path file)
                                                (or (consult-jj-conflicted-hunk-line hunk)
                                                    (format "? (block %d)" (consult-jj-conflicted-hunk-ordinal hunk)))
                                                (consult-jj-conflicted-hunk-excerpt hunk))
                                        'consult-jj-conflicted-hunk hunk))))

(defun consult-jj-conflict--read-source ()
  "Prompt for a commit whose conflicts should be browsed."
  (let ((default-directory (consult-jj-project-root)))
    (or (consult-jj-read-commit (funcall consult-jj-log-function default-directory 'default)
                                "Source commit: ")
        (user-error "No source commit selected"))))

(defun consult-jj-conflict--refresh-files (root scope source)
  "Refresh the conflict files in SCOPE at SOURCE under ROOT."
  (condition-case err (consult-jj-conflict-files root scope source)
    (consult-jj-conflict-stale-revision (message "%s" (error-message-string err)) nil)))

(defun consult-jj-conflict--narrow (candidate)
  "Return non-nil when CANDIDATE matches the active conflict-state filter."
  (eq (eq consult--narrow ?u)
      (if-let* ((hunk (get-text-property 0 'consult-jj-conflicted-hunk candidate)))
          (eq 'unresolved (consult-jj-conflicted-hunk-state hunk))
        (consult-jj-conflict--unresolved-p (get-text-property 0 'consult-jj-conflicted-file candidate)))))

(defun consult-jj-conflict--unresolved-p (file)
  "Return non-nil if FILE still has unresolved conflicts."
  (if-let* ((receipt (consult-jj-conflicted-file-receipt file)))
      (and (memq 'unresolved (consult-jj-conflict-receipt-states receipt)) t)
    (and (or (consult-jj-conflicted-file-unsupported file) (consult-jj-conflicted-file-blocks file)) t)))

(defun consult-jj-conflict--file-rows (files _root)
  "Build completion candidates for conflicted FILES."
  (mapcar (lambda (file) (propertize (consult-jj-conflicted-file-path file)
                                     'consult-jj-conflicted-file file))
          files))

;;;###autoload
(defun consult-jj-conflicted-commits (&optional prefix)
  "Open the commit log narrowed to conflicted commits.
Interactively, choose and visit a commit.  With a universal PREFIX,
start at the broadest configured log tier."
  (interactive "P")
  (let* ((this-command 'consult-jj-log)
         (settings (copy-sequence (alist-get this-command consult--customize-alist)))
         (consult--customize-alist
          (cons (cons this-command (plist-put settings :initial-narrow ?c))
                consult--customize-alist)))
    (consult-jj-log prefix)))

(defun consult-jj-conflict-hunk-state (hunk _candidate)
  "Describe the resolution state of HUNK."
  (pcase (consult-jj-conflicted-hunk-state hunk)
    ('unresolved "Unresolved") ('upper "Resolved upper")
    ('lower "Resolved lower") ('manual "Resolved manually")))

(defun consult-jj-conflict-hunk-ordinal (hunk _candidate)
  "Show the position of HUNK among conflicts in its file."
  (format "%d of %d" (consult-jj-conflicted-hunk-ordinal hunk)
          (length (consult-jj-conflicted-file-blocks (consult-jj-conflicted-hunk-file hunk)))))

(defun consult-jj-conflict-file-state (file _candidate)
  "Describe the resolution state of FILE."
  (if (consult-jj-conflict--unresolved-p file) "Unresolved" "Resolved"))

(defun consult-jj-conflict-file-count (file _candidate)
  "Show the remaining and total conflict counts for FILE."
  (unless (consult-jj-conflicted-file-unsupported file)
    (let ((count (length (consult-jj-conflicted-file-blocks file)))
          (receipt (consult-jj-conflicted-file-receipt file)))
      (format "%d of %d unresolved" (if receipt (cl-count 'unresolved (consult-jj-conflict-receipt-states receipt))
                                      count) count))))

(defun consult-jj-conflict-file-sides (file _candidate)
  "Show the number of sides of the conflict in FILE when known."
  (when-let* ((sides (consult-jj-conflicted-file-sides file)))
    (format "%d-sided" sides)))

(defun consult-jj-conflict-file-details (file _candidate)
  "Show any unsupported shape or description for FILE."
  (when-let* ((details (delq nil (list (consult-jj-conflicted-file-unsupported file)
                                       (consult-jj-conflicted-file-description file)))))
    (string-join details " · ")))

(provide 'consult-jj-conflict)
;;; consult-jj-conflict.el ends here
