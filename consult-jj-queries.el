;;; consult-jj-queries.el --- Jujutsu queries -*- lexical-binding: t; -*-

;; Author: Lance Bergeron <@lanceberge>
;; Keywords: vc, tools, convenience

;; SPDX-License-Identifier: GPL-3.0-only

;;; Commentary:

;; Collect and decode revision graphs, references, workspaces and history.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)
(require 'consult-jj-core)

;;; Commit and bookmark queries

(defcustom consult-jj-show-git-bookmarks nil
  "Whether bookmark and tag discovery includes Git-backed revisions.
These references have the special remote name `git' and are displayed with an
`@git' suffix."
  :type 'boolean
  :group 'consult-jj)

(defun consult-jj-jj-author-timestamp-template (commit)
  "Return a jj template for COMMIT's RFC 3339 author timestamp."
  (concat commit ".author().timestamp().format(\"%Y-%m-%dT%H:%M:%S%.3f%:z\")"))

(defun consult-jj-jj-commit-record-template (commit)
  "Return a JSON-record template for Jujutsu COMMIT expression."
  (concat
   "concat("
   "\"{\\\"change_id\\\":\", stringify(" commit
   ".change_id()).escape_json(),"
   "\",\\\"short_change_id\\\":\", stringify(" commit
   ".change_id().shortest(" commit
   ".change_id().short().len()).prefix()).escape_json(),"
   "\",\\\"change_id_unique\\\":\", stringify(" commit
   ".change_id().shortest(" commit
   ".change_id().short().len()).prefix()).escape_json(),"
   "\",\\\"change_id_remainder\\\":\", stringify(" commit
   ".change_id().shortest(" commit
   ".change_id().short().len()).rest()).escape_json(),"
   "\",\\\"commit_id\\\":\", stringify(" commit
   ".commit_id()).escape_json(),"
   "\",\\\"short_commit_id\\\":\", stringify(" commit
   ".commit_id().short()).escape_json(),"
   "\",\\\"change_offset\\\":\", json(" commit ".change_offset()),"
   "\",\\\"description\\\":\", " commit ".description().escape_json(),"
   "\",\\\"author_name\\\":\", " commit ".author().name().escape_json(),"
   "\",\\\"author_email\\\":\", stringify(" commit
   ".author().email()).escape_json(),"
   "\",\\\"timestamp\\\":\", " (consult-jj-jj-author-timestamp-template commit)
   ".escape_json(),"
   "\",\\\"local_refs\\\":\", json(" commit ".local_bookmarks()),"
   "\",\\\"remote_refs\\\":\", json(" commit
   ".remote_bookmarks().filter(|r| r.remote() != \"git\")),"
   "\",\\\"remote_bookmarks\\\":\", stringify(" commit
   ".bookmarks().filter(|r| r.remote()).map("
   "|r| r.name() ++ \"@\" ++ r.remote()).join(\"\\0\")).escape_json(),"
   "\",\\\"tags\\\":\", stringify(" commit
   ".tags().map(|r| r.name() ++ if("
   "r.remote(), \"@\" ++ r.remote(), \"\")).join(\"\\0\")).escape_json(),"
   "\",\\\"working_copies\\\":\", stringify(" commit
   ".working_copies().map(|w| w.name()).join(\"\\0\")).escape_json(),"
   "\",\\\"mine\\\":\", json(" commit ".mine()),"
   "\",\\\"divergent\\\":\", json(" commit ".divergent()),"
   "\",\\\"immutable\\\":\", json(" commit ".immutable()),"
   "\",\\\"empty\\\":\", json(" commit ".empty()),"
   "\",\\\"conflicted\\\":\", json(" commit ".conflict()),"
   "\",\\\"current\\\":\", json(" commit ".current_working_copy()),"
   "\",\\\"parent\\\":\", json(" commit
   ".contained_in(\"@-\")), \"}\")"))

(defconst consult-jj-log-data--bookmark-template
  (concat
   "concat("
   "\"{\\\"bookmark\\\":\", json(self),"
   "\",\\\"conflicted\\\":\", json(self.conflict()),"
   "\",\\\"trunk\\\":\", json(self.normal_target() && self.normal_target().contained_in(\"trunk()\")),"
   "\",\\\"mine\\\":\", json(self.normal_target() && self.normal_target().mine()),"
   "if(self.normal_target() && self.tracking_present(), concat("
   "\",\\\"tracking_ahead_count\\\":\", json(self.tracking_ahead_count()),"
   "\",\\\"tracking_behind_count\\\":\", json(self.tracking_behind_count()))),"
   "\",\\\"normal_target\\\":\","
   "if(self.normal_target(), "
   (consult-jj-jj-commit-record-template "self.normal_target()")
   ","
   "\"null\"), \"}\\n\")")
  "Template used to serialize bookmark records and normal target commits.")

(defconst consult-jj-log-data--log-template
  (concat (consult-jj-jj-commit-record-template "self") " ++ \"\\n\"")
  "Template used to serialize `jj log' commits as JSON lines.")

(defconst consult-jj-log-data--two-line-log-template
  (concat
   "\"\\x1e\" ++ "
   (consult-jj-jj-commit-record-template "self")
   " ++ \"\\n\\x1f\\n\"")
  "Template separating opaque graph rows from commit records by sentinel.")

(defconst consult-jj-log-data--log-graph-style-config
  "ui.graph.style=\"curved\""
  "Graph style enforced for parseable `jj log' topology.")

(defconst consult-jj-log-data--log-node-config
  (concat
   "templates.log_node='"
   "coalesce(if(!self, \" \"), "
   "if(current_working_copy, \"@\"), "
   "if(immutable, \"◆\", \"○\"))'")
  "Canonical node symbols enforced for parseable `jj log' topology.")

(defconst consult-jj-log-data--graph-connector-regexp
  "\\`[ \t│─├┤┬┴┼╭╮╯╰┌┐┘└]*\\'"
  "Regexp matching graph-only connector rows in the enforced style.")

(defconst consult-jj-log-data--graph-direction-bits
  '((?╰ . 3) (?└ . 3) (?│ . 5) (?╭ . 6) (?┌ . 6) (?├ . 7)
    (?╯ . 9) (?┘ . 9) (?─ . 10) (?┴ . 11) (?╮ . 12) (?┐ . 12)
    (?┤ . 13) (?┬ . 14) (?┼ . 15))
  "Connection bits for glyphs in the enforced graph style.")

(defconst consult-jj-log-data--graph-glyphs-by-direction
  '((3 . ?╰) (5 . ?│) (6 . ?╭) (7 . ?├)
    (9 . ?╯) (10 . ?─) (11 . ?┴) (12 . ?╮)
    (13 . ?┤) (14 . ?┬) (15 . ?┼))
  "Canonical compact glyph for each set of connection bits.")

(defun consult-jj-log-data--log-query (revset two-line)
  "Return (PARSER . ARGS) for REVSET using TWO-LINE graph records if requested."
  (cons (if two-line
            #'consult-jj-log-data--parse-two-line-graph-commits
          #'consult-jj-log-data--parse-graph-commits)
        (append (list "log")
                (when (stringp revset) (list "--revision" revset))
                (if two-line
                    (list "--template" consult-jj-log-data--two-line-log-template)
                  (list "--config" consult-jj-log-data--log-graph-style-config
                        "--config" consult-jj-log-data--log-node-config
                        "--template" consult-jj-log-data--log-template)))))

(defun consult-jj-collect-commits (root revset &optional two-line)
  "Return structured Jujutsu log commits collected in ROOT for REVSET.
If TWO-LINE is non-nil, request two graph rows per commit.
The `default' REVSET uses Jujutsu's configured `revsets.log'."
  (pcase-let ((`(,parse . ,args) (consult-jj-log-data--log-query revset two-line)))
    (funcall parse (apply #'consult-jj-jj-run root args))))

(defun consult-jj-collect-bookmarks (root)
  "Return visible structured local and remote Jujutsu bookmarks in ROOT."
  (let ((bookmarks
         (mapcar #'consult-jj-log-data--parse-bookmark
                 (split-string
                  (consult-jj-jj-run
                   root "bookmark" "list" "--all-remotes"
                   "--quiet"
                   "--template" consult-jj-log-data--bookmark-template)
                  "\n" t))))
    (unless consult-jj-show-git-bookmarks
      (setq bookmarks (cl-remove "git" bookmarks
                                 :key #'consult-jj-bookmark-remote
                                 :test #'equal)))
    (consult-jj-bookmark-associate-remotes bookmarks)))

(defun consult-jj-jj-bookmark-stack-commit-ids (root)
  "Return bookmarked ancestors of @ in ROOT, newest first in log order."
  (split-string
   (consult-jj-jj-stdout
    root '("--ignore-working-copy" "log" "--no-graph" "--quiet"
           "--revision" "::@ & (bookmarks() | remote_bookmarks())"
           "--template" "commit_id ++ \"\\n\""))
   "\n" t))

(defun consult-jj-jj-collect-bookmark-working-copy-distances (bookmarks root)
  "Add working-copy distance metadata to BOOKMARKS collected in ROOT."
  (let ((counts (make-hash-table :test #'equal)))
    (dolist (bookmark bookmarks)
      (when-let* ((commit (consult-jj-bookmark-target-commit bookmark))
                  (id (consult-jj-commit-commit-id commit)))
        (setf (consult-jj-bookmark-working-copy-behind-count bookmark)
              (or (gethash id counts)
                  (puthash id
                           (if (consult-jj-commit-current-p commit) 0
                             (string-to-number
                              (consult-jj-jj-run root "--ignore-working-copy"
                                                 "log" "--count" "-r"
                                                 (concat id "..@"))))
                           counts)))))))

(defun consult-jj-log-data--parse-graph-commits (output)
  "Parse graph-prefixed commit records from Jujutsu OUTPUT."
  (let ((connectors (make-hash-table :test #'eq))
        (separators (make-hash-table :test #'eq))
        records)
    (dolist (line (split-string output "\n" t))
      (if (string-match "{" line)
          (push
           (cons (string-trim-right (substring line 0 (match-beginning 0)))
                 (substring line (match-beginning 0)))
           records)
        (when records
          (if (string-match-p
               consult-jj-log-data--graph-connector-regexp line)
              (progn
                (puthash
                 (car records)
                 (cons (string-trim-right line)
                       (gethash (car records) connectors))
                 connectors)
                (setcar
                 (car records)
                 (consult-jj-log-data--overlay-graph-row
                  (caar records) (string-trim-right line))))
            (puthash (car records) t separators)))))
    (setq records (nreverse records))
    (setq records
          (consult-jj-log-data--connect-adjacent-graph-nodes
           records connectors separators))
    (let ((width
           (cl-loop for (graph . _) in records
                    maximize (string-width graph))))
      (cl-loop for (graph . record) in records
               collect
               (consult-jj-log-data--parse-commit
                record
                (concat graph
                        (make-string (+ (- width (string-width graph)) 3)
                                     ?\s)))))))

(defun consult-jj-log-data--parse-two-line-graph-commits (output)
  "Parse sentinel-separated commit records and opaque graph rows from OUTPUT."
  (let (commits current)
    (dolist (line (split-string output "\n"))
      (cond
       ((string-match "\x1e" line)
        (let ((sentinel-begin (match-beginning 0))
              (sentinel-end (match-end 0)))
          (setq current
                (consult-jj-log-data--parse-commit
                 (substring line sentinel-end)))
          (setf (consult-jj-commit-two-line-graph-prefix current)
                (substring line 0 sentinel-begin)))
        (push current commits))
       ((and current (string-match "\x1f" line))
        (setf (consult-jj-commit-two-line-graph-continuation current)
              (substring line 0 (match-beginning 0))))))
    (nreverse commits)))

(defun consult-jj-log-data--connect-adjacent-graph-nodes
    (records connectors separators)
  "Add topology tails to commit nodes in RECORDS.
CONNECTORS maps each record to graph-only rows folded into that record.
SEPARATORS identifies records followed by non-topology rows."
  (let* ((entries (vconcat records))
         (graphs (vconcat (mapcar #'car records)))
         (nodes
          (vconcat
           (mapcar
            (lambda (record)
              (consult-jj-log-data--graph-node-column (car record)))
            records)))
         (bottom-connections (make-vector (length entries) nil)))
    (dotimes (index (length entries))
      (let* ((node-column (aref nodes index))
             (connector-rows
              (gethash (aref entries index) connectors)))
        (when node-column
          (aset
           bottom-connections index
           (cond
            (connector-rows
             (cl-some
              (lambda (connector)
                (consult-jj-log-data--graph-glyph-connects-p
                 connector node-column 4))
              connector-rows))
            ((gethash (aref entries index) separators) nil)
            (t
             (and
              (< index (1- (length entries)))
              (let ((next-graph (aref graphs (1+ index))))
                (or
                 (equal node-column (aref nodes (1+ index)))
                 (consult-jj-log-data--graph-glyph-connects-p
                  next-graph node-column 1))))))))))
    (cl-loop
     for (graph . record) in records
     for index from 0
     for node-column = (aref nodes index)
     for top-connected =
     (and
      node-column
      (> index 0)
      (if (equal node-column (aref nodes (1- index)))
          (aref bottom-connections (1- index))
        (consult-jj-log-data--graph-glyph-connects-p
         (aref graphs (1- index)) node-column 4)))
     collect
     (cons
      (consult-jj-log-data--decorate-graph-node
       graph node-column top-connected
       (aref bottom-connections index))
      record))))

(defun consult-jj-log-data--graph-node-column (graph)
  "Return the character column of the commit node in GRAPH."
  (cl-position-if
   (lambda (glyph) (memq glyph '(?@ ?○ ?◆)))
   graph))

(defun consult-jj-log-data--graph-glyph-connects-p (graph column direction)
  "Whether GRAPH's glyph at COLUMN connects in DIRECTION."
  (and
   (< column (length graph))
   (/= 0
       (logand
        direction
        (consult-jj-log-data--graph-directions (aref graph column))))))

(defun consult-jj-log-data--decorate-graph-node
    (graph node-column top-connected bottom-connected)
  "Render GRAPH's node at NODE-COLUMN.
TOP-CONNECTED and BOTTOM-CONNECTED control the tails above and below the node."
  (if (not node-column)
      graph
    (concat
     (substring graph 0 node-column)
     (if (eq (aref graph node-column) ?@) "●"
       (substring graph node-column (1+ node-column)))
     (when top-connected "̍")
     (when bottom-connected "̩")
     (substring graph (1+ node-column)))))

(defun consult-jj-log-data--overlay-graph-row (graph connector)
  "Overlay CONNECTOR topology onto the preceding commit GRAPH."
  (let ((width (max (length graph) (length connector))))
    (string-trim-right
     (apply
      #'string
      (cl-loop for index below width
               for graph-char = (or (and (< index (length graph))
                                         (aref graph index))
                                    ?\s)
               for connector-char =
               (or (and (< index (length connector))
                        (aref connector index))
                   ?\s)
               collect
               (consult-jj-log-data--overlay-graph-char
                graph-char connector-char))))))

(defun consult-jj-log-data--overlay-graph-char (graph-char connector-char)
  "Return the connected glyph for GRAPH-CHAR and CONNECTOR-CHAR."
  (cond
   ((memq graph-char '(?@ ?○ ?◆)) graph-char)
   ((eq graph-char ?\s) connector-char)
   ((eq connector-char ?\s) graph-char)
   ((and (eq graph-char ?│)
         (memq connector-char '(?╭ ?╮ ?╯ ?╰ ?┌ ?┐ ?┘ ?└)))
    connector-char)
   (t
    (or
     (alist-get
      (logior (consult-jj-log-data--graph-directions graph-char)
              (consult-jj-log-data--graph-directions connector-char))
      consult-jj-log-data--graph-glyphs-by-direction)
     graph-char))))

(defun consult-jj-log-data--graph-directions (glyph)
  "Return connection bits for curved graph GLYPH."
  (or
   (alist-get
    glyph
    consult-jj-log-data--graph-direction-bits)
   0))

(defun consult-jj-log-data--parse-commit (line &optional graph-prefix)
  "Parse one JSON log record from LINE with optional GRAPH-PREFIX."
  (let ((record (json-parse-string line :object-type 'alist
                                   :array-type 'list
                                   :null-object nil
                                   :false-object nil)))
    (consult-jj-jj-commit-from-record record graph-prefix)))

(defun consult-jj-jj-commit-from-record (record &optional graph-prefix)
  "Build a structured commit from JSON alist RECORD with GRAPH-PREFIX.
RECORD may contain flat log fields or a serialized commit under `commit'."
  (let* ((commit (or (alist-get 'commit record) record))
         (author (alist-get 'author commit))
         (local-refs (mapcar #'consult-jj-log-data--bookmark-from-record (alist-get 'local_refs record))))
    (consult-jj-commit-create
     :change-id (alist-get 'change_id commit)
     :short-change-id (alist-get 'short_change_id record)
     :change-id-unique (alist-get 'change_id_unique record)
     :change-id-remainder (alist-get 'change_id_remainder record)
     :commit-id (alist-get 'commit_id commit)
     :short-commit-id (alist-get 'short_commit_id record)
     :change-offset (alist-get 'change_offset record)
     :description (alist-get 'description commit)
     :author-name (or (alist-get 'author_name record)
                      (alist-get 'name author))
     :author-email (or (alist-get 'author_email record)
                       (alist-get 'email author))
     :timestamp (or (alist-get 'timestamp record)
                    (alist-get 'timestamp author))
     :bookmarks
     (or (mapcar #'consult-jj-bookmark-name local-refs)
         (let ((names (alist-get 'bookmarks record)))
           (if (stringp names) (split-string names "\0" t) names)))
     :local-refs local-refs
     :remote-refs
     (mapcar #'consult-jj-log-data--bookmark-from-record (alist-get 'remote_refs record))
     :remote-bookmarks
     (split-string (or (alist-get 'remote_bookmarks record) "") "\0" t)
     :tags (split-string (or (alist-get 'tags record) "") "\0" t)
     :working-copy-workspaces
     (split-string (or (alist-get 'working_copies record) "") "\0" t)
     :mine-p (alist-get 'mine record)
     :divergent-p (alist-get 'divergent record)
     :immutable-p (alist-get 'immutable record)
     :empty-p (alist-get 'empty record)
     :conflicted-p (alist-get 'conflicted record)
     :current-p (alist-get 'current record)
     :parent-p (alist-get 'parent record)
     :graph-prefix graph-prefix)))

(defun consult-jj-log-data--parse-bookmark (line)
  "Parse one JSON bookmark record from LINE into a bookmark object."
  (let* ((serialized
          (json-parse-string line :object-type 'alist
                             :array-type 'list
                             :null-object nil
                             :false-object nil))
         (bookmark (consult-jj-log-data--bookmark-from-record
                    (alist-get 'bookmark serialized) (alist-get 'normal_target serialized)
                    (alist-get 'conflicted serialized))))
    (setf (consult-jj-bookmark-trunk-p bookmark) (alist-get 'trunk serialized)
          (consult-jj-bookmark-mine-p bookmark) (alist-get 'mine serialized)
          (consult-jj-bookmark-tracking-ahead-count bookmark)
          (alist-get 'tracking_ahead_count serialized)
          (consult-jj-bookmark-tracking-behind-count bookmark)
          (alist-get 'tracking_behind_count serialized))
    bookmark))

(defun consult-jj-log-data--bookmark-from-record (record &optional normal-target conflicted)
  "Build a bookmark from RECORD, its NORMAL-TARGET commit and CONFLICTED flag."
  (let* ((name (alist-get 'name record))
         (remote (alist-get 'remote record))
         (target (alist-get 'target record)))
    (consult-jj-bookmark-create
     :name name
     :remote remote
     :revision (if remote (concat name "@" remote) name)
     :target target
     :target-commit
     (and normal-target
          (consult-jj-jj-commit-from-record normal-target))
     :conflicted-p (or conflicted (consp (cdr target)))
     :absent-p (not (seq-some #'identity target))
     :tracked-p (and (assq 'tracking_target record) t))))

(defcustom consult-jj-bookmark-function #'consult-jj-collect-bookmarks
  "Function used by `consult-jj-bookmark' to collect bookmark candidates.
The function receives the repository root and must return a list of
`consult-jj-bookmark' objects."
  :type 'function
  :group 'consult-jj)

(defun consult-jj-query-commits-async (input two-line finish)
  "Query INPUT and call FINISH with the process, parser and relevant output.
TWO-LINE selects the graph format.  A successful log produces structured
records on stdout.  A failed log reports its diagnostic on stderr."
  (pcase-let* ((`(,parse . ,args) (consult-jj-log-data--log-query input two-line))
               (stderr (generate-new-buffer " *consult-jj-revset-stderr*"))
               (chunks nil)
               (process nil))
    (unwind-protect
        (setq process
              (make-process
               :name "consult-jj-revset" :connection-type 'pipe :noquery t :file-handler t
               :command (cons consult-jj-jj-executable (append consult-jj-jj-global-flags args))
               :filter (lambda (_ text) (push text chunks))
               :stderr stderr
               :sentinel
               (lambda (proc _event)
                 (when (memq (process-status proc) '(exit signal))
                   (unwind-protect
                       (funcall finish proc parse
                                (if (zerop (process-exit-status proc))
                                    (apply #'concat (nreverse chunks))
                                  (when-let* ((pipe (get-buffer-process stderr)))
                                    (while (accept-process-output pipe 0 nil t)))
                                  (with-current-buffer stderr (buffer-string))))
                     (kill-buffer stderr))))))
      (unless process (kill-buffer stderr)))))

(defun consult-jj-log-data--commit-parents (source root)
  "Return structured parent commits of SOURCE under ROOT."
  (mapcar
   #'consult-jj-log-data--parse-commit
   (split-string
    (consult-jj-jj-run
     root "log" "--no-graph" "--revision" (concat source "-")
     "--template" consult-jj-log-data--log-template)
    "\n" t)))

(defun consult-jj-query-commit (root revision)
  "Read one commit for REVISION in ROOT without snapshotting the working copy."
  (consult-jj-log-data--parse-commit
   (consult-jj-jj-stdout
    root (list "--ignore-working-copy" "log" "--no-graph" "-r" revision
               "-T" consult-jj-log-data--log-template))))

(defun consult-jj-commit-diff (root commit-id)
  "Return the Git-format diff presentation of COMMIT-ID under ROOT."
  (consult-jj-jj-run root "show" "--git" commit-id))

;;; Tags, workspaces, remotes and history

(defconst consult-jj-queries--tag-template
  (concat
   "concat("
   "\"{\\\"tag\\\":\", json(self),"
   "\",\\\"conflicted\\\":\", json(self.conflict()),"
   "\",\\\"normal_target\\\":\","
   "if(self.normal_target(), "
   (consult-jj-jj-commit-record-template "self.normal_target()")
   ","
   "\"null\"), \"}\\n\")")
  "Template used to serialize tag records and normal target commits.")

(defun consult-jj-collect-tags (root)
  "Return visible structured local and remote Jujutsu tags in ROOT."
  (let ((tags
         (mapcar
          #'consult-jj-queries--parse-tag
          (split-string
           (consult-jj-jj-run
            root "tag" "list" "--quiet" "--template" consult-jj-queries--tag-template)
           "\n" t))))
    (if consult-jj-show-git-bookmarks
        tags
      (cl-remove "git" tags
                 :key #'consult-jj-tag-remote
                 :test #'equal))))

(defun consult-jj-queries--parse-tag (line)
  "Parse one JSON tag record from LINE into a tag object."
  (let* ((serialized
          (json-parse-string line :object-type 'alist
                             :array-type 'list
                             :null-object nil
                             :false-object nil))
         (record (alist-get 'tag serialized))
         (normal-target (alist-get 'normal_target serialized))
         (name (alist-get 'name record))
         (remote (alist-get 'remote record))
         (target (alist-get 'target record))
         (conflicted-p (alist-get 'conflicted serialized)))
    (consult-jj-tag-create
     :name name
     :remote remote
     :revision (if remote (concat name "@" remote) name)
     :target target
     :target-commit
     (and normal-target
          (consult-jj-jj-commit-from-record normal-target))
     :conflicted-p conflicted-p
     :targetless-p (and (null target) (not conflicted-p)))))

(defconst consult-jj-queries--workspace-template
  (concat
   "concat("
   "\"{\\\"name\\\":\", stringify(name).escape_json(),"
   "\",\\\"target\\\":\","
   (consult-jj-jj-commit-record-template "target")
   ", \"}\", \"\\t\", json(root), \"\\n\")")
  "Template for a workspace JSON record and its root, separated by a tab.")

(defun consult-jj-collect-workspaces (root)
  "Return structured attached Jujutsu workspaces discovered under ROOT.
Discovery does not snapshot or update any working copy."
  (mapcar
   #'consult-jj-queries--parse-workspace
   (split-string
    (consult-jj-jj-run
     root "--ignore-working-copy" "workspace" "list"
     "--template" consult-jj-queries--workspace-template)
    "\n" t)))

(defun consult-jj-workspace-diff (workspace)
  "Return the working-copy diff for WORKSPACE without snapshotting."
  (consult-jj-jj-run
   (consult-jj-workspace-root workspace)
   "--ignore-working-copy" "diff" "--git" "--revision"
   (consult-jj-commit-commit-id
    (consult-jj-workspace-working-copy workspace))))

(defun consult-jj-queries--parse-workspace (line)
  "Parse the workspace record and root separated by a tab in LINE.
The record is JSON.  The root is a JSON string or a Jujutsu root error."
  (pcase-let* ((`(,record-json ,root-json)
                (split-string line "\t"))
               (record
                (json-parse-string record-json :object-type 'alist
                                   :array-type 'list
                                   :null-object nil
                                   :false-object nil))
               (name (alist-get 'name record))
               (error-state
                (cond
                 ((null root-json)
                  (user-error
                   "consult-jj: Malformed workspace record for `%s'"
                   name))
                 ((and (string-prefix-p "<Error:" root-json)
                       (string-match-p
                        "Workspace has no recorded path" root-json))
                  :unrecorded)
                 ((and (string-prefix-p "<Error:" root-json)
                       (string-match-p
                        "Failed to resolve workspace root" root-json))
                  :unresolvable)
                 ((string-prefix-p "<Error:" root-json)
                  (user-error
                   "consult-jj: Unexpected root error for workspace `%s': %s"
                   name root-json))))
               (root
                (unless error-state
                  (json-parse-string root-json)))
               (target (alist-get 'target record))
               (working-copy
                (consult-jj-jj-commit-from-record target))
               (_
                (unless (or error-state
                            (and (stringp root)
                                 (file-name-absolute-p root)))
                  (user-error
                   "consult-jj: Workspace `%s' has malformed root data"
                   name))))
    (unless
        (member
         name
         (consult-jj-commit-working-copy-workspaces working-copy))
      (setf
       (consult-jj-commit-working-copy-workspaces working-copy)
       (append
        (consult-jj-commit-working-copy-workspaces working-copy)
        (list name))))
    (consult-jj-workspace-create
     :name name
     :root (and root
                (file-name-as-directory
                 (expand-file-name root)))
     :working-copy working-copy
     :error-state error-state)))

(defun consult-jj-collect-git-remotes (root)
  "Collect Git remote candidates and their known bookmarks in ROOT."
  (let* ((consult-jj-jj-global-flags
          (cons "--ignore-working-copy" consult-jj-jj-global-flags))
         (lines (split-string
                 (consult-jj-jj-run root "git" "remote" "list" "--quiet")
                 "\n" t))
         (bookmarks (when lines
                      (seq-group-by #'consult-jj-bookmark-remote
                                    (funcall consult-jj-bookmark-function root)))))
    (mapcar
     (lambda (line)
       (unless (string-match
                "\\`\\([^[:space:]]+\\) \\(.*?\\)\\(?: (push: \\(.*\\))\\)?\\'" line)
         (user-error "Unrecognized jj git remote list entry: %s" line))
       (let ((name (match-string 1 line)))
         (consult-jj-git-remote-create
          :name name :fetch-url (match-string 2 line) :push-url (match-string 3 line)
          :bookmarks (alist-get name bookmarks nil nil #'equal))))
     lines)))

(defconst consult-jj-queries--operation-template
  (concat
   "concat("
   "\"{\\\"operation\\\":\", json(self),"
   "\",\\\"short_id\\\":\", stringify(self.id().short()).escape_json(),"
   "\",\\\"duration\\\":\","
   "stringify(self.time().duration()).escape_json(),"
   "\",\\\"user\\\":\", json(user),"
   "\",\\\"current\\\":\", json(current_operation),"
   "\",\\\"root\\\":\", json(root), \"}\\n\")")
  "Template used to serialize `jj op log' entries as JSON lines.")

(defun consult-jj-collect-operations (root count)
  "Return structured operation-log entries collected in ROOT.
COUNT must be a positive integer or the symbol `all'."
  (unless (or (eq count 'all)
              (and (integerp count) (> count 0)))
    (user-error "consult-jj: Operation-log count must be positive or `all'"))
  (mapcar
   #'consult-jj-queries--parse-operation
   (split-string
    (apply #'consult-jj-jj-run
           root "op" "log" "--at-op=@" "--ignore-working-copy" "--no-graph"
           (append
            (when (integerp count)
              (list "--limit" (number-to-string count)))
            (list "--template" consult-jj-queries--operation-template)))
    "\n" t)))

(defun consult-jj-queries--parse-operation (line)
  "Parse one JSON operation-log record from LINE."
  (let* ((record (json-parse-string line :object-type 'alist
                                    :array-type 'list
                                    :null-object nil
                                    :false-object nil))
         (operation (alist-get 'operation record))
         (time (alist-get 'time operation)))
    (consult-jj-operation-create
     :id (alist-get 'id operation)
     :short-id (alist-get 'short_id record)
     :parent-ids (alist-get 'parents operation)
     :description (alist-get 'description operation)
     :time-start (alist-get 'start time)
     :time-end (alist-get 'end time)
     :duration (alist-get 'duration record)
     :user (alist-get 'user record)
     :workspace (alist-get 'workspace_name operation)
     :attributes (alist-get 'attributes operation)
     :snapshot-p (alist-get 'is_snapshot operation)
     :current-p (alist-get 'current record)
     :root-p (alist-get 'root record))))

(defun consult-jj-collect-evolution-entries (root revision)
  "Return the evolution of REVISION under ROOT in Jujutsu's display order."
  (cl-loop for line in (split-string
                        (consult-jj-jj-run root "--ignore-working-copy" "evolog"
                                           "--no-graph" "-r" revision
                                           "-T" "json(self) ++ \"\\n\"") "\n" t)
           for record = (json-parse-string line :object-type 'alist
                                           :null-object nil :false-object nil)
           for operation = (alist-get 'operation record)
           for id = (alist-get 'commit_id (alist-get 'commit record))
           collect (make-consult-jj-evolution-entry
                    :commit-id id
                    :operation-id (alist-get 'id operation)
                    :description (or (alist-get 'description operation) "No recorded operation")
                    :time (alist-get 'end (alist-get 'time operation))
                    :snapshot-p (alist-get 'is_snapshot operation))))

(defun consult-jj-queries--entry-revset (entry)
  "Return an exact revset for ENTRY even if a bookmark shadows its hex ID."
  (format "commit_id(%s)" (consult-jj-evolution-entry-commit-id entry)))

(defun consult-jj-evolution-patch (root entry)
  "Show what changed in ENTRY, relative to its predecessors, under ROOT."
  (concat (consult-jj-evolution-entry-description entry) "\n\n"
          (consult-jj-jj-run root "--ignore-working-copy" "evolog" "--no-graph"
                             "-n" "1" "-r" (consult-jj-queries--entry-revset entry)
                             "--patch" "--git" "-T" "\"\"")))

(defun consult-jj-evolution-interdiff (root from to)
  "Return the patch difference between evolution entries FROM and TO in ROOT."
  (consult-jj-jj-run root "--ignore-working-copy" "interdiff" "--git"
                     "--from" (consult-jj-queries--entry-revset from)
                     "--to" (consult-jj-queries--entry-revset to)))

(defun consult-jj-resolve-operation-id (root operation)
  "Resolve symbolic OPERATION in ROOT to an exact ID for display."
  (if (string-match-p (rx string-start (= 128 hex-digit) string-end) operation)
      operation
    (consult-jj-jj-run root "--at-operation" operation "op" "log" "--no-graph" "-n1" "-T" "id")))

(defun consult-jj-operation-summary (root operation-id &optional patch)
  "Return OPERATION-ID's summary under ROOT, including the diff with PATCH."
  (apply #'consult-jj-jj-run
         root "op" "show" "--at-op=@" "--ignore-working-copy" operation-id
         (when patch
           '("--no-graph" "--patch" "--git" "-T" "description ++ \"\\n\""))))

(provide 'consult-jj-queries)
;;; consult-jj-queries.el ends here
