;;; total-review.el --- Total Reviews Instead of Total Rewrites -*- lexical-binding: t; -*-

;; Version: 0.5.2
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, convenience

;;; Commentary:
;;
;; I used to rewrite projects just to get reacquainted with them.
;; Now I do total reviews instead of total rewrites.
;;
;; Enable `total-review-mode' to highlight unreviewed lines. Use
;; `total-review-mark-reviewed' to mark the lines as reviewed.
;;
;; Use `total-review-track' to include files in reports, then
;; `total-review-report' to see your progress. Reviewing a file does
;; not include it in reports automatically.
;;
;; For files committed to Git, only committed lines can be marked as
;; reviewed. For other files, total-review maintains its own database
;; to keep track of which lines have been reviewed.
;;
;; total-review never modifies the files being reviewed.
;; All persistent review data is stored in `total-review-directory'.
;;
;; Alternate profiles can be created, all of which will be stored in
;; the `total-review-directory'. A profile is essentially an alternate
;; copy of the app and database. If, for some reason, you want a fresh
;; total-review state without losing your old data, you can create a
;; new profile.
;;
;; Overview of select functions (minus their total-review- prefix):
;;
;; mode - Highlight lines that have not been marked as reviewed
;; mark-reviewed - Mark a line as reviewed
;; mark-unreviewed - Mark a line as needing review
;; recover - Recover reviewed lines from similar historical Git versions
;; track - Include the tracked file in reports
;; track-project - Track all files in the project
;; untrack - Stop including the file in reports
;; report - See a report of tracked files and their reviewed lines
;; random - Go to a random unreviewed line in the buffer
;; random-project - Go to a random unreviewed line in the project
;; *-dired - dired functions apply to files marked in dired
;; forget - Delete review history for selected files, preserving tracking
;; forget-project - Delete all review data and tracking for the project
;; switch-profile - Create or use an alternate named database
;; forget-profile - Delete an entire profile's review database

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'crm)
(require 'diff)
(require 'project)
(require 'sqlite)

(declare-function dired-get-marked-files "dired")

(defgroup total-review nil
  "Track coverage of code you have reviewed."
  :group 'tools)

(defcustom total-review-directory
  (locate-user-emacs-file "total-review/")
  "Dedicated directory containing all Total Review SQLite databases."
  :type 'directory
  :group 'total-review)

(defcustom total-review-profile "default"
  "Name of the active review profile.
Each profile has one SQLite database, partitioned by project.
Use the default profile name or any other valid string name.

Profile names must begin with an alpha numeric character, followed by
zero or more alpha numeric characters, underscores, periods, and
hyphens."
  :type 'string
  :group 'total-review)

(defcustom total-review-recover-similarity-threshold 80
  "The required similarity percentage for recovering reviewed lines.

Operations like Git amends can cause review progress to be lost,
because an amend replaces one commit with another. We can recover
that review progress by looking at previously reviewed versions of
the file, including versions from discarded commits.

Similarity is calculated by dividing the number of unchanged lines
by the line count of the larger version. Only unchanged lines can
inherit review progress."
  :type '(number :tag "Similarity percentage (0-100)")
  :group 'total-review)

(defun total-review--pending-face ()
  "Return the face for lines awaiting review.
Use `total-review-pending-face' if it exists.  Otherwise, draw
a subtle underline derived from the theme background,
without changing syntax highlighting or the text background."
  (if (facep 'total-review-pending-face)
      'total-review-pending-face
    (let* ((background (face-background 'default nil t))
           (rgb (and (stringp background)
                     (color-name-to-rgb background)))
           (line-color
            (when rgb
              (if (color-dark-p rgb)
                  (color-lighten-name background 20)
                (color-darken-name background 20)))))
      (if line-color
          `(:underline ,line-color)
        ;; colorless terminals (or an unspecified background)
        '(:underline t)))))

(defvar total-review-mode nil)
(defvar global-total-review-mode nil)

(defvar-local total-review--git-backed-p nil
  "Buffer-local flag used when deciding to refresh highlights after edits.

The flag is non-nil if the last check found the file in Git's current
commit or found review data based on a Git version of the file. That
saved data can keep the flag set even if the file is absent from the
current commit.")

(defvar-local total-review--refresh-timer nil
  "Buffer-local idle timer for a pending highlight refresh, or nil.

Files compared against Git commits have their review highlights
refreshed automatically; this variable is used to debounce that
refreshing.

Files are compared against Git commits, or, for other files, we keep
our own snapshots to compare against. These other files refresh their
review highlights on save, but not continuously, and so their
refreshes don't need to be debounced.")

(defvar-local total-review--wanted nil
  "Buffer-local record of the intent to keep highlighting enabled.

This records intent, not whether `total-review-mode' is currently on.
Enabling `global-total-review-mode' leaves it unchanged.")

(defvar total-review--automatic-mode nil
  "Non-nil while an internal caller enables highlighting automatically.

Not buffer-local. Callers dynamically bind this flag so enabling
`total-review-mode' leaves the intent in `total-review--wanted'
unchanged.")

(defvar total-review--switching-profile nil
  "Non-nil while updating open buffers after a profile switch.

Not buffer-local. `total-review--refresh-open-buffers' dynamically
binds this flag so temporarily disabling `total-review-mode' preserves
the intent in `total-review--wanted'.")

;;; Database helpers
;; `total-review--path' returns a canonical existing source pathname.
;; `total-review--project-key' returns the canonical project root, or ""
;; for files outside projects. Both are used directly as SQLite keys.
;; `total-review--db-file' returns the SQLite file for a profile, e.g.
;; ~/.emacs.d/total-review/default.sqlite. These helpers do not create data.
;; `total-review--load' reads the saved plist, including snapshot text if any.

(defun total-review--path (&optional file)
  "Return canonical path for FILE or current file, requiring a local file."
  (let ((path (or file buffer-file-name)))
    (unless (and path (not (file-remote-p path))
                 (file-regular-p path))
      (user-error "Total Review requires an existing local, regular file"))
    (file-truename path)))

(cl-defun total-review--db-file (&optional (name total-review-profile))
  "Return the SQLite filename for profile NAME or the active profile."
  (unless (and (stringp name)
               ;; This regex matches the following:
               ;; beginning of string
               ;; 1 alpha numeric (alnum)
               ;; 0 or more alpha numerics, or _.-
               ;; end string
               (string-match-p "\\`[[:alnum:]][[:alnum:]_.-]*\\'" name))
    (error "Invalid Total Review profile name: %S" name))
  (expand-file-name (concat name ".sqlite") total-review-directory))

(defun total-review--project-key (&optional location)
  "Return canonical project root for LOCATION, or an empty string as the global key."
  (let* ((location (or location buffer-file-name default-directory))
         (source-dir (if (file-directory-p location)
                         location (file-name-directory (expand-file-name location))))
         (project (and (not (file-remote-p source-dir))
                       (project-current nil source-dir))))
    (if project (file-name-as-directory (file-truename (project-root project))) "")))

(defun total-review--db-query (sql parameters &optional write)
  "Execute SQL with PARAMETERS in the active profile database.
Read operations never create a database.  WRITE initializes it if needed.
Close the connection even on failure; no connection survives a command."
  (unless (sqlite-available-p)
    (user-error "Total Review requires Emacs with SQLite support"))
  (let ((db-file (total-review--db-file)))
    (when (file-symlink-p db-file)
      (user-error "Refusing to use a symbolic-link review database"))
    (when (or write (file-exists-p db-file))
      (when write (make-directory total-review-directory t))
      (let ((db (sqlite-open db-file)))
        (unwind-protect
            (if write
                (progn
                  (sqlite-execute db "CREATE TABLE IF NOT EXISTS files
                    (project TEXT NOT NULL, path TEXT NOT NULL, state TEXT NOT NULL,
                     PRIMARY KEY (project, path))")
                  (sqlite-execute db sql parameters))
              (sqlite-select db sql parameters))
          (sqlite-close db))))))

(defun total-review--db-paths (project-key)
  "Return saved source paths in PROJECT-KEY in the active profile."
  ;; (mapcar #'car ...) just flattens the query results:
  ;; (mapcar #'car '(("foo") ("bar") ("baz")))
  ;; => ("foo" "bar" "baz")
  (mapcar #'car (total-review--db-query
                 "SELECT path FROM files WHERE project = ? ORDER BY path"
                 (list project-key))))

(defun total-review--decode-state (serialized path)
  "Read SERIALIZED state, checking its identity and review data for PATH."
  (let* ((read-circle nil)
         (state (read serialized))
         (backend (plist-get state :backend)))
    (unless (and (equal path (plist-get state :path))
                 (plist-member state :tracked)
                 (memq (plist-get state :tracked) '(nil t))
                 (pcase backend
                   ('snapshot
                    (and (stringp (plist-get state :snapshot))
                         (stringp (plist-get state :flags))
                         (string-match-p "\\`[01]*\\'" (plist-get state :flags))))
                   ('git
                    (and (stringp (plist-get state :git-root))
                         (stringp (plist-get state :git-path))
                         (stringp (plist-get state :active))
                         (total-review--git-version state (plist-get state :active))
                         (cl-every
                          (lambda (version)
                            (and (stringp (plist-get version :blob))
                                 (stringp (plist-get version :commit))
                                 (stringp (plist-get version :flags))
                                 (string-match-p "\\`[01]*\\'" (plist-get version :flags))))
                          (plist-get state :versions))))))
      (error "Invalid Total Review state for %s" path))
    state))

(defun total-review--load (path &optional project-key)
  "Load review state for canonical PATH, or nil if none exists."
  (let ((serialized (caar (total-review--db-query
                           "SELECT state FROM files WHERE project = ? AND path = ?"
                           (list (or project-key (total-review--project-key path)) path)))))
    (when serialized (total-review--decode-state serialized path))))

(defun total-review--line-count ()
  "Count actual lines, excluding the imaginary line after a final LF."
  (save-restriction
    (widen)
    (if (= (point-min) (point-max))
        0
      (count-lines (point-min) (point-max)))))

(defun total-review--write-state (path state project-key)
  "Atomically persist STATE for PATH in PROJECT-KEY."
  (let ((print-length nil) (print-level nil) (print-circle nil)
        (print-escape-control-characters t) (print-escape-nonascii t)
        (print-escape-multibyte t) (print-escape-newlines t))
    (total-review--db-query
     "INSERT OR REPLACE INTO files (project, path, state) VALUES (?, ?, ?)"
     (list project-key path (prin1-to-string state)) t)))

(defun total-review--save-snapshot (path flags project-key tracked)
  "Store current buffer text and FLAGS together for PATH in PROJECT-KEY."
  (total-review--write-state
   path (list :backend 'snapshot :path path :tracked tracked :flags flags
              :snapshot (save-restriction
                          (widen)
                          (buffer-substring-no-properties (point-min) (point-max))))
   project-key))

(defun total-review--git-output (directory &rest args)
  "Return Git standard output in DIRECTORY for successful ARGS, else nil."
  (when (executable-find "git")
    (with-temp-buffer
      (when (eq 0 (apply #'process-file
                         "git" nil t nil "-C" directory args))
        (replace-regexp-in-string "\n\\'" "" (buffer-string))))))

(defun total-review--git-info (path)
  "Return HEAD's committed file identity for PATH, or nil.
The index and working tree are deliberately ignored."
  ;; git rev-parse --show-toplevel finds the repository root.
  ;; git rev-parse --verify HEAD resolves the current commit's ID.
  ;; git rev-parse --verify HEAD:<path> resolves the object ID for the
  ;; repository-relative path in that commit.
  ;; git cat-file -t <object> reports its type so we can require a blob.
  (let* ((directory (file-name-directory path))
         (root (total-review--git-output directory "rev-parse" "--show-toplevel")))
    (when root
      (let* ((root (file-name-as-directory (file-truename root)))
             (relative (file-relative-name path root))
             (head (total-review--git-output root "rev-parse" "--verify" "HEAD"))
             (blob (and head
                        (not (string-prefix-p "../" relative))
                        (total-review--git-output
                         root "rev-parse" "--verify" (concat "HEAD:" relative)))))
        (when (and blob (equal (total-review--git-output root "cat-file" "-t" blob)
                               "blob"))
          (list :root root :relative relative :head head :blob blob))))))

(defun total-review--git-blob-buffer (root blob)
  "Return a temporary buffer containing BLOB from Git repository ROOT.
Signal an error when Git cannot read the historical object."
  (let ((buffer (generate-new-buffer " *total-review-git-blob*")))
    (condition-case err
        (progn
          (with-current-buffer buffer
            ;; git -C <root> cat-file blob <blob> writes the stored blob
            ;; contents to stdout. The `t' destination tells `process-file'
            ;; to insert the output into this temporary buffer.
            (unless (eq 0 (process-file "git" nil t nil
                                        "-C" root "cat-file" "blob" blob))
              (error "Git object %s is unavailable" blob))
            (set-buffer-modified-p nil))
          buffer)
      (error
       (kill-buffer buffer)
       (signal (car err) (cdr err))))))

(defun total-review--git-state (path info flags &optional tracked)
  "Construct initial Git review state for PATH and committed INFO using FLAGS."
  (list :backend 'git :path path :tracked tracked
        :git-root (plist-get info :root)
        :git-path (plist-get info :relative)
        :active (plist-get info :blob)
        :versions (list (list :blob (plist-get info :blob)
                              :commit (plist-get info :head)
                              :flags flags))))

(defun total-review--git-version (state blob)
  "Return the saved review version in STATE for BLOB, or nil."
  (cl-find blob (plist-get state :versions)
           :key (lambda (entry) (plist-get entry :blob)) :test #'equal))

(defun total-review--git-ancestor-distance (root older newer)
  "Return commit distance from OLDER to NEWER in ROOT if ancestor, else nil."
  ;; git -C <root> merge-base --is-ancestor <older> <newer> exits with
  ;; status 0 if OLDER is an ancestor of NEWER.  Discard output; only
  ;; the exit status matters.
  (when (eq 0 (process-file "git" nil nil nil "-C" root
                            "merge-base" "--is-ancestor" older newer))
    ;; git rev-list --count <older>..<newer> counts commits reachable
    ;; from NEWER but not from OLDER.
    (let ((count (total-review--git-output
                  root "rev-list" "--count" (concat older ".." newer))))
      (and count (string-to-number count)))))

(defun total-review--git-inheritance-source (state info)
  "Find a saved version from which to inherit review progress for INFO.
Prefer the closest known ancestor; if none survives, use the last active
version, conservatively re-diffing it against the new committed content."
  (let ((versions (plist-get state :versions))
        (root (plist-get info :root))
        (head (plist-get info :head))
        chosen distance)
    (dolist (candidate-version versions)
      (let ((n (total-review--git-ancestor-distance
                root (plist-get candidate-version :commit) head)))
        (when (and n (or (not distance) (< n distance)))
          (setq chosen candidate-version distance n))))
    (or chosen (total-review--git-version state (plist-get state :active))
        (car versions))))

(defun total-review--git-transfer (root old-blob old-flags new-blob)
  "Transfer OLD-FLAGS from OLD-BLOB to NEW-BLOB in ROOT.
If the historical source object has been garbage-collected, return all
pending flags rather than incorrectly guessing reviewed lines."
  (let ((new-buffer (total-review--git-blob-buffer root new-blob))
        old-buffer)
    (unwind-protect
        (let ((new-count (with-current-buffer new-buffer
                           (total-review--line-count))))
          (condition-case nil
              (setq old-buffer (total-review--git-blob-buffer root old-blob))
            (error nil))
          (if (not old-buffer)
              (make-string new-count ?0)
            (unless (= (length old-flags)
                       (with-current-buffer old-buffer (total-review--line-count)))
              (error "Stored Git review bits disagree with their baseline"))
            (with-current-buffer new-buffer
              (total-review--transfer
               old-flags new-count (total-review--hunks old-buffer)))))
      (when (buffer-live-p new-buffer) (kill-buffer new-buffer))
      (when (buffer-live-p old-buffer) (kill-buffer old-buffer)))))

(defun total-review--snapshot-to-git (path state info project-key)
  "Replace snapshot STATE with Git baseline INFO, transferring review flags."
  (let ((committed (total-review--git-blob-buffer
                    (plist-get info :root) (plist-get info :blob)))
        new-flags)
    (unwind-protect
        (with-temp-buffer
          (insert (plist-get state :snapshot))
          (unless (= (length (plist-get state :flags)) (total-review--line-count))
            (error "Review snapshot and flags disagree; refusing to overwrite"))
          (let ((snapshot-buffer (current-buffer)))
            (with-current-buffer committed
              (setq new-flags
                    (total-review--transfer (plist-get state :flags)
                                            (total-review--line-count)
                                            (total-review--hunks snapshot-buffer))))))
      (kill-buffer committed))
    (let ((git-state (total-review--git-state path info new-flags (plist-get state :tracked))))
      (total-review--write-state path git-state project-key)
      git-state)))

(defun total-review--line-map (old-count new-count hunks)
  "Map unchanged lines of NEW to their OLD zero-based indices.
Changed lines have nil mappings.  OLD-COUNT and NEW-COUNT are line counts."
  (let ((mapping (make-vector new-count nil))
        (old-position 0) (new-position 0))
    (dolist (hunk hunks)
      (pcase-let ((`(,old-start ,old-size ,new-start ,new-size) hunk))
        (let* ((old-before (if (zerop old-size) old-start (1- old-start)))
               (new-before (if (zerop new-size) new-start (1- new-start)))
               (old-gap (- old-before old-position))
               (new-gap (- new-before new-position)))
          (unless (and (>= old-gap 0) (= old-gap new-gap)
                       (<= (+ old-before old-size) old-count)
                       (<= (+ new-before new-size) new-count))
            (error "Inconsistent diff hunk: %S" hunk))
          (dotimes (i old-gap)
            (aset mapping (+ new-position i) (+ old-position i)))
          (setq old-position (+ old-before old-size)
                new-position (+ new-before new-size)))))
    (unless (= (- old-count old-position) (- new-count new-position))
      (error "Diff did not account for all lines"))
    (dotimes (i (- new-count new-position))
      (aset mapping (+ new-position i) (+ old-position i)))
    mapping))

(defun total-review--git-sync (path state project-key info)
  "Reconcile Git STATE with current committed INFO and working buffer."
  (unless (and info
               (equal (plist-get state :git-root) (plist-get info :root))
               (equal (plist-get state :git-path) (plist-get info :relative)))
    (user-error "Git file not present at its original path in HEAD; review state kept"))
  (let* ((blob (plist-get info :blob))
         (version (total-review--git-version state blob))
         (changed nil))
    (unless version
      (let* ((from (total-review--git-inheritance-source state info))
             (flags (if from
                        (total-review--git-transfer
                         (plist-get info :root) (plist-get from :blob)
                         (plist-get from :flags) blob)
                      (let ((committed (total-review--git-blob-buffer
                                        (plist-get info :root) blob)))
                        (unwind-protect
                            (with-current-buffer committed
                              (make-string (total-review--line-count) ?0))
                          (kill-buffer committed))))))
        (setq version (list :blob blob :commit (plist-get info :head)
                            :flags flags))
        (setq state (plist-put state :versions
                               (cons version (plist-get state :versions))))
        (setq changed t)))
    (unless (equal (plist-get state :active) blob)
      (setq state (plist-put state :active blob)
            changed t))
    (when changed
      (total-review--write-state path state project-key))
    (let ((committed (total-review--git-blob-buffer
                      (plist-get info :root) blob)))
      (unwind-protect
          (let* ((flags (plist-get version :flags))
                 (base-count (with-current-buffer committed
                               (total-review--line-count)))
                 (work-count (total-review--line-count))
                 (hunks (total-review--hunks committed))
                 (mapping (total-review--line-map base-count work-count hunks))
                 (working (make-string work-count ?-)))
            (unless (= base-count (length flags))
              (error "Stored Git flags disagree with committed baseline"))
            (dotimes (i work-count)
              (let ((old (aref mapping i)))
                (when old (aset working i (aref flags old)))))
            (list :working working :baseline flags :mapping mapping))
        (kill-buffer committed)))))

(defun total-review--hunks (snapshot)
  "Return zero-context diff hunks from SNAPSHOT to current buffer.
Each hunk is (OLD-START OLD-COUNT NEW-START NEW-COUNT).  Fail closed
if diff reports binary changes, errors, or unexpected output."
  (let ((diff-buffer (generate-new-buffer " *total-review-diff*"))
        (diff-entire-buffers t)
        hunks)
    (unwind-protect
        (progn
          (diff-no-select snapshot (current-buffer) "-U0" t diff-buffer)
          (with-current-buffer diff-buffer
            (goto-char (point-min))
            (when (or (search-forward "Diff finished (diff error)" nil t)
                      (progn (goto-char (point-min))
                             (re-search-forward "^Binary files .* differ" nil t)))
              (error "Diff failed or reported binary files; review data unchanged"))
            (goto-char (point-min))
            ;; Unified diff hunk headers use @@ -OLD[,COUNT] +NEW[,COUNT] @@.
            ;; An omitted count means 1; a count of 0 means an empty range.
            ;;
            ;; The meaning of the starting number depends on the count:
            ;; - Nonzero count: the line at which the range begins.
            ;; - Zero count: the gap immediately AFTER the specified line.
            ;;
            ;;   5,2  Lines 5 and 6.
            ;;   5,1  Line 5 only.
            ;;   5    Line 5 only (implicit count of 1).
            ;;   5,0  The gap between lines 5 and 6.
            ;;   0,0  The gap before line 1 (after imaginary line 0).
            ;;
            ;; Examples of complete hunks:
            ;;
            ;;   @@ -5 +5 @@
            ;;   Replace old line 5 with new line 5.
            ;;
            ;;   @@ -5,0 +6,2 @@
            ;;   Insert two lines after old line 5.
            ;;   The inserted lines become new lines 6 and 7.
            ;;
            ;;   @@ -5,2 +4,0 @@
            ;;   Delete old lines 5 and 6.
            ;;   The resulting gap is immediately after new line 4.
            ;;
            ;;   @@ -0,0 +1,2 @@
            ;;   Insert two lines at the beginning of the file.
            ;;
            ;;   @@ -1,2 +0,0 @@
            ;;   Delete the first two lines of the file.
            (while (re-search-forward
                    "^@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? +\\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
                    nil t)
              (push (list (string-to-number (match-string 1))
                          (if (match-string 2)
                              (string-to-number (match-string 2)) 1)
                          (string-to-number (match-string 3))
                          (if (match-string 4)
                              (string-to-number (match-string 4)) 1))
                    hunks))
            (unless (or hunks
                        (progn (goto-char (point-min))
                               (search-forward "Diff finished (no differences)" nil t)))
              (error "Unexpected diff output; review data unchanged")))
          (nreverse hunks))
      (when (buffer-live-p diff-buffer) (kill-buffer diff-buffer)))))

(defun total-review--transfer (old-flags new-count hunks)
  "Transfer OLD-FLAGS to NEW-COUNT lines using zero-context HUNKS.
Only unchanged lines keep their review status."
  (let ((new-flags (make-string new-count ?0))
        (old-processed 0)
        (new-processed 0)
        (old-count (length old-flags)))
    ;; Walk the hunks in order, tracking how many lines we've
    ;; processed in each version. The gap before each hunk contains
    ;; unchanged lines: check that the gaps are the same length, then
    ;; copy the flags in lockstep, even if the old and new line
    ;; numbers differ. Next, skip the hunk's range on each side
    ;; without copying. An empty range sits after its stated line and
    ;; consumes no lines. Inserted or replaced lines keep their
    ;; initial 0 (unreviewed). After the last hunk, check that the
    ;; remaining lengths match and copy the flags for that unchanged
    ;; tail.
    (dolist (hunk hunks)
      (pcase-let ((`(,old-start ,old-size ,new-start ,new-size) hunk))
        ;; Zero-size ranges are positioned after the given line.
        (let* ((old-before (if (zerop old-size) old-start (1- old-start)))
               (new-before (if (zerop new-size) new-start (1- new-start)))
               (old-gap (- old-before old-processed))
               (new-gap (- new-before new-processed)))
          (unless (and (>= old-gap 0) (= old-gap new-gap)
                       (<= (+ old-before old-size) old-count)
                       (<= (+ new-before new-size) new-count))
            (error "Inconsistent diff hunk: %S" hunk))
          (dotimes (j old-gap)
            (aset new-flags (+ new-processed j)
                  (aref old-flags (+ old-processed j))))
          (setq old-processed (+ old-before old-size)
                new-processed (+ new-before new-size)))))
    (let ((old-tail (- old-count old-processed))
          (new-tail (- new-count new-processed)))
      (unless (and (>= old-tail 0) (= old-tail new-tail))
        (error "Diff did not account for all source lines"))
      (dotimes (j old-tail)
        (aset new-flags (+ new-processed j)
              (aref old-flags (+ old-processed j)))))
    new-flags))

(defun total-review--sync (&optional git-only)
  "Reconcile the current buffer with its review baseline and return a plist.
:working and :baseline are strings of review flags (?1 reviewed, ?0 pending).
Changed working lines in Git files have flag ?- and cannot be reviewed.
:mapping is a vector from working to committed line indices (nil entries
for changed lines), or nil for snapshots where indices already match.
:new-state, when present, is an unsaved initial Git review record.
If GIT-ONLY is non-nil and no committed baseline is available, return nil
without synchronizing a snapshot."
  (let* ((path (total-review--path))
         (project-key (total-review--project-key path))
         (state (total-review--load path project-key))
         (info (total-review--git-info path)))
    (setq total-review--git-backed-p
          (or (and info t) (eq (plist-get state :backend) 'git)))
    (when (or info (not git-only))
      (when (and (eq (plist-get state :backend) 'snapshot) info)
        (setq state (total-review--snapshot-to-git path state info project-key)))
      (cond
       ((and (not state) info)
        (let ((new-state (total-review--initial-git-state path info nil)))
          (plist-put (total-review--git-sync path new-state project-key info)
                     :new-state new-state)))
       ((eq (plist-get state :backend) 'git)
        (total-review--git-sync path state project-key info))
       ((not state)
        (let ((flags (make-string (total-review--line-count) ?0)))
          (list :working flags :baseline flags)))
       (t
        (let* ((old-flags (plist-get state :flags))
               (new-count (total-review--line-count))
               (working-buffer (current-buffer))
               (hunks (with-temp-buffer
                        (insert (plist-get state :snapshot))
                        (unless (= (length old-flags) (total-review--line-count))
                          (error "Review snapshot and flags disagree; refusing to overwrite"))
                        (let ((snapshot-buffer (current-buffer)))
                          (with-current-buffer working-buffer
                            (total-review--hunks snapshot-buffer)))))
               (flags (if hunks (total-review--transfer old-flags new-count hunks)
                        old-flags)))
          (unless (= (length flags) new-count)
            (error "Review status length does not match current buffer"))
          (when hunks
            (total-review--save-snapshot path flags project-key (plist-get state :tracked)))
          (list :working flags :baseline flags)))))))

(defun total-review--format-progress-counts (reviewed total)
  "Format REVIEWED / TOTAL baseline progress consistently."
  (format "Reviewed %d / %d lines (%.1f%%), %d pending"
          reviewed total
          (if (zerop total) 100.0 (* 100.0 (/ (float reviewed) total)))
          (- total reviewed)))

(defun total-review--format-progress (flags)
  "Format review progress for baseline FLAGS consistently."
  (total-review--format-progress-counts (cl-count ?1 flags) (length flags)))

(defun total-review--clear-highlights ()
  "Remove only Total Review's overlays."
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'total-review-overlay t)))

(defun total-review--cancel-refresh-timer ()
  "Cancel this buffer's pending idle refresh, if any."
  (when total-review--refresh-timer
    (cancel-timer total-review--refresh-timer)
    (setq total-review--refresh-timer nil)))

(defun total-review--draw (flags)
  "Highlight runs of unreviewed lines according to FLAGS."
  (total-review--cancel-refresh-timer)
  (total-review--clear-highlights)
  (when total-review-mode
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (let ((run-start nil)
              (face (total-review--pending-face)))
          (dotimes (i (length flags))
            (let ((pending (= (aref flags i) ?0)))
              (when (and pending (not run-start))
                (setq run-start (point)))
              (when (and (not pending) run-start)
                (let ((ov (make-overlay run-start (point))))
                  (overlay-put ov 'face face)
                  (overlay-put ov 'total-review-overlay t)
                  (overlay-put ov 'priority -40))
                (setq run-start nil))
              (forward-line 1)))
          (when run-start
            (let ((ov (make-overlay run-start (point-max))))
              (overlay-put ov 'face face)
              (overlay-put ov 'total-review-overlay t)
              (overlay-put ov 'priority -40))))))))

(defun total-review--refresh-pending-faces (&rest _)
  "Recolor pending overlays after a theme change.
Do not change overlay positions or synchronize review data."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when total-review-mode
        (save-restriction
          (widen)
          (let ((face (total-review--pending-face)))
            (dolist (ov (overlays-in (point-min) (point-max)))
              (when (overlay-get ov 'total-review-overlay)
                (overlay-put ov 'face face)))))))))

(add-hook 'enable-theme-functions #'total-review--refresh-pending-faces)
(add-hook 'disable-theme-functions #'total-review--refresh-pending-faces)

(defun total-review--idle-refresh (buffer)
  "Silently refresh Git-backed highlighting in BUFFER after edits."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (total-review--cancel-refresh-timer)
      (when (and total-review-mode total-review--git-backed-p
                 buffer-file-name (file-regular-p buffer-file-name))
        (condition-case err
            (let* ((inhibit-message t)
                   (message-log-max nil)
                   (flags (plist-get (total-review--sync t) :working)))
              (if flags
                  (total-review--draw flags)
                (total-review--clear-highlights)))
          (error (message "Total Review idle refresh failed: %s"
                          (error-message-string err))))))))

(defun total-review--after-edit (&rest _)
  "Schedule a highlight refresh for a file reviewed against Git.
Keep the existing overlays until the refresh runs."
  (when (and total-review-mode total-review--git-backed-p
             (not total-review--refresh-timer))
    (setq total-review--refresh-timer
          (run-with-idle-timer 0.3 nil #'total-review--idle-refresh
                               (current-buffer)))))

(defun total-review--after-save ()
  "Refresh the current review buffer after saving."
  (condition-case err
      (total-review-refresh)
    (error (message "Total Review refresh failed: %s"
                    (error-message-string err)))))

;;;###autoload
(define-minor-mode total-review-mode
  "Highlight unreviewed source lines in this file buffer.
Overlays follow edits and are rebuilt on save or refresh.  Git-backed
files are also refreshed automatically after 0.3 seconds of idle time."
  :lighter " Review"
  (if total-review-mode
      (condition-case err
          (progn
            (total-review-refresh)
            (unless total-review--automatic-mode
              (setq total-review--wanted t))
            (add-hook 'after-change-functions #'total-review--after-edit nil t)
            (add-hook 'after-save-hook #'total-review--after-save nil t)
            (add-hook 'kill-buffer-hook #'total-review--cancel-refresh-timer nil t)
            (add-hook 'change-major-mode-hook #'total-review--cancel-refresh-timer nil t))
        (error
         (setq total-review-mode nil)
         (signal (car err) (cdr err))))
    (remove-hook 'after-change-functions #'total-review--after-edit t)
    (remove-hook 'after-save-hook #'total-review--after-save t)
    (remove-hook 'kill-buffer-hook #'total-review--cancel-refresh-timer t)
    (remove-hook 'change-major-mode-hook #'total-review--cancel-refresh-timer t)
    (total-review--cancel-refresh-timer)
    (setq total-review--git-backed-p nil)
    (unless total-review--switching-profile
      (setq total-review--wanted nil))
    (total-review--clear-highlights)))

(defun total-review--turn-on ()
  "Enable highlighting for a local file with saved review data."
  (when (and buffer-file-name
             (not (file-remote-p buffer-file-name))
             (file-regular-p buffer-file-name)
             (total-review--load (file-truename buffer-file-name)))
    (let ((total-review--automatic-mode t))
      (total-review-mode 1))))

;;;###autoload
(define-globalized-minor-mode global-total-review-mode
  total-review-mode total-review--turn-on
  :group 'total-review)

(defun total-review--activate-file (path)
  "Activate highlights in a visiting buffer for PATH if requested."
  (let ((buffer (find-buffer-visiting path)))
    (when buffer
      (with-current-buffer buffer
        (when (and (or global-total-review-mode total-review--wanted)
                   (not total-review-mode))
          (let ((total-review--automatic-mode t))
            (total-review-mode 1)))))))

(defun total-review--initial-git-state (path info tracked)
  "Create empty review bits for PATH at committed INFO, without writing."
  (let ((committed (total-review--git-blob-buffer
                    (plist-get info :root) (plist-get info :blob))))
    (unwind-protect
        (total-review--git-state
         path info (with-current-buffer committed
                     (make-string (total-review--line-count) ?0)) tracked)
      (kill-buffer committed))))

(defun total-review--initialize (path project-key tracked)
  "Write a fresh review state for PATH in PROJECT-KEY with TRACKED status."
  (let ((info (total-review--git-info path)))
    (if info
        (total-review--write-state
         path (total-review--initial-git-state path info tracked) project-key)
      (let ((buffer (find-buffer-visiting path)))
        (if buffer
            (with-current-buffer buffer
              (total-review--save-snapshot path (make-string (total-review--line-count) ?0)
                                           project-key tracked))
          (with-temp-buffer
            (insert-file-contents path)
            (total-review--save-snapshot path (make-string (total-review--line-count) ?0)
                                         project-key tracked)))))))

(defun total-review--track-path (file)
  "Include local FILE in project-wide review, preserving review history."
  (let* ((path (total-review--path file))
         (project-key (total-review--project-key path))
         (state (total-review--load path project-key)))
    (unless (plist-get state :tracked)
      (if state
          (total-review--write-state path (plist-put state :tracked t) project-key)
        (total-review--initialize path project-key t))
      (total-review--activate-file path)
      t)))

;;;###autoload
(defun total-review-track ()
  "Track the current file; existing review data is preserved."
  (interactive)
  (let ((path (total-review--path)))
    (if (total-review--track-path path)
        (message "Total Review: tracking %s" path)
      (message "Total Review: already tracking %s" path))
    (when total-review-mode (total-review-refresh))))

(defun total-review--delete-state (path project-key)
  "Remove PATH's complete review record from PROJECT-KEY."
  (total-review--db-query "DELETE FROM files WHERE project = ? AND path = ?"
                          (list project-key path) t))

(defun total-review--forget-state (path project-key)
  "Discard saved state for deleted PATH and turn off its visiting highlights."
  (total-review--delete-state path project-key)
  (let ((buffer (find-buffer-visiting path)))
    (when buffer
      (with-current-buffer buffer
        (when total-review-mode
          (total-review-mode -1))
        (setq total-review--wanted nil)
        (total-review--clear-highlights)))))

;;;###autoload
(defun total-review-untrack ()
  "Exclude the current file from project-wide review, preserving its history."
  (interactive)
  (let* ((path (total-review--path))
         (project-key (total-review--project-key path))
         (state (total-review--load path project-key)))
    (unless (plist-get state :tracked)
      (user-error "File is not tracked in profile %s"
                  total-review-profile))
    (total-review--write-state path (plist-put state :tracked nil) project-key)
    (message "Total Review: stopped tracking %s" path)
    t))

(defun total-review--read-forget-files ()
  "Read one or more paths with saved state in the current review scope."
  (let* ((project-key (total-review--project-key))
         (candidates (mapcar (lambda (path)
                               (cons (if (equal project-key "") path
                                       (file-relative-name path project-key)) path))
                             (total-review--db-paths project-key))))
    (unless candidates
      (user-error "No saved Total Review state in this scope"))
    (let ((crm-separator crm-separator)
          (separator "|"))
      ;; CRM cannot split a candidate containing its separator.  Choose a
      ;; different literal separator if any filename contains the usual one.
      (when (cl-some (lambda (entry) (string-match-p crm-separator (car entry)))
                     candidates)
        (while (cl-some (lambda (entry) (string-match-p (regexp-quote separator)
                                                       (car entry)))
                        candidates)
          (setq separator (concat separator "|")))
        (setq crm-separator (regexp-quote separator)))
      (let* ((names (completing-read-multiple
                     (if (equal crm-separator (regexp-quote separator))
                         (format "Forget review history (separate with %s): " separator)
                       "Forget review history for files: ")
                     (sort (mapcar #'car candidates) #'string-lessp) nil t))
             (paths (mapcar (lambda (name) (cdr (assoc name candidates))) names)))
        (unless paths (user-error "No files selected"))
        (delete-dups paths)))))

(defun total-review--reset-stored-state (path state project-key)
  "Reset tracked STATE for PATH without requiring the source to exist."
  (if (eq (plist-get state :backend) 'git)
      (let ((version (total-review--git-version state (plist-get state :active))))
        (setq version (plist-put version :flags
                                 (make-string (length (plist-get version :flags)) ?0)))
        (setq state (plist-put state :versions (list version))))
    (setq state (plist-put state :flags
                           (make-string (length (plist-get state :flags)) ?0))))
  (total-review--write-state path state project-key))

(defun total-review--forget-path (path state project-key)
  "Reset review history for PATH, preserving its tracking status."
  (let* ((exists (file-regular-p path))
         (git (eq (plist-get state :backend) 'git))
         (info (and exists git (total-review--git-info path)))
         (available (and exists (or (not git) info)))
         (buffer (find-buffer-visiting path)))
    (cond
     ((not (plist-get state :tracked))
      (total-review--delete-state path project-key))
     (available
      (total-review--initialize path project-key t))
     (t
      ;; Missing tracked paths remain tracked, but all marks are forgotten.
      (total-review--reset-stored-state path state project-key)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (total-review--cancel-refresh-timer)
        (total-review--clear-highlights)
        (when (and available total-review-mode)
          (total-review--draw (plist-get (total-review--sync) :working)))))))

(defun total-review--confirm-forget (entries)
  "Confirm and forget ENTRIES, each a (PATH STATE PROJECT-KEY) list.
Return non-nil on completion, nil on cancellation or an empty list."
  (if (null entries)
      (progn (message "Total Review: no matching saved files in profile %s"
                      total-review-profile)
             nil)
    (when (yes-or-no-p
           (format "Forget all Total Review progress for %s in profile %s? "
                   (if (= (length entries) 1)
                       (abbreviate-file-name (caar entries))
                     (format "%d files" (length entries)))
                   total-review-profile))
      (dolist (entry entries)
        (apply #'total-review--forget-path entry))
      (message "Total Review: forgot review history for %d file(s)" (length entries))
      t)))

;;;###autoload
(defun total-review-forget (&optional paths)
  "Discard all review history for selected PATHS after confirmation.
Interactively select one or more saved files in the current review scope.
With a prefix argument, operate on the current file instead.
When called from Lisp with no PATHS, operate on the current file.
Keep tracking status and leave all source files untouched."
  (interactive (list (if current-prefix-arg
                         (list (total-review--path))
                       (total-review--read-forget-files))))
  (let* ((paths (delete-dups (copy-sequence (or paths (list (total-review--path))))))
         (project-key (total-review--project-key))
         (entries (mapcar
                   (lambda (path)
                     (let ((state (total-review--load path project-key)))
                       (unless state
                         (user-error "No saved Total Review state for %s" path))
                       (list path state project-key)))
                   paths)))
    (total-review--confirm-forget entries)))

;;;###autoload
(defun total-review-forget-dired ()
  "Forget review history for Dired's marked files, or the file at point.
Use each file's own review scope in the active profile.  Ignore files
without saved state and preserve tracking status.  Confirm once."
  (interactive)
  (require 'dired)
  (unless (derived-mode-p 'dired-mode)
    (user-error "This command must be run in Dired"))
  (let (entries seen)
    (dolist (file (dired-get-marked-files))
      (when (and (not (file-remote-p file)) (file-regular-p file))
        (let ((path (file-truename file)))
          (unless (member path seen)
            (push path seen)
            (let* ((project-key (total-review--project-key path))
                   (state (total-review--load path project-key)))
              (when state
                (push (list path state project-key) entries)))))))
    (total-review--confirm-forget (nreverse entries))))

(defun total-review--confirmed-missing-p (path)
  "Return non-nil if local PATH is absent under an accessible directory.
Walk upward through missing parent directories.  Do not treat an existing
but inaccessible directory, or a dangling symbolic link, as absent."
  (when (not (file-remote-p path))
    (let ((candidate (directory-file-name path))
          parent done missing)
      (while (not done)
        (setq parent (file-name-directory candidate))
        (cond
         ((or (file-exists-p candidate) (file-symlink-p candidate))
          (setq done t))
         ((or (not parent) (equal candidate (directory-file-name parent)))
          (setq done t))
         ((file-accessible-directory-p parent)
          ;; A directory listing also distinguishes an absent entry from a
          ;; present entry whose attributes cannot be read.
          (setq missing (not (member (file-name-nondirectory candidate)
                                     (directory-files parent nil nil t)))
                done t))
         ((or (file-exists-p (directory-file-name parent))
              (file-symlink-p (directory-file-name parent)))
          (setq done t))
         (t (setq candidate (directory-file-name parent)))))
      missing)))

;;;###autoload
(defun total-review-forget-missing-files ()
  "Forget history for absent files in the current review scope.
Include tracked and untracked records in the active profile.  Confirm
once and preserve tracking status.  Do not infer deletion from an
inaccessible directory."
  (interactive)
  (let ((project-key (total-review--project-key)) entries)
    (dolist (path (total-review--db-paths project-key))
      (when (total-review--confirmed-missing-p path)
        (let ((state (total-review--load path project-key)))
          (when state (push (list path state project-key) entries)))))
    (total-review--confirm-forget (nreverse entries))))

(defun total-review--project-reset-buffers (project-key paths)
  "Return visiting buffers associated with PROJECT-KEY or saved PATHS."
  (cl-remove-if-not
   (lambda (buffer)
     (with-current-buffer buffer
       (when (and buffer-file-name (not (file-remote-p buffer-file-name)))
         (let ((path (file-truename buffer-file-name)))
           (or (member path paths)
               (and (file-regular-p path)
                    (equal project-key (total-review--project-key path))))))))
   (buffer-list)))

(defun total-review--reset-buffer (buffer)
  "Clear review state and disable highlighting in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when total-review-mode (total-review-mode -1))
      (total-review--cancel-refresh-timer)
      (setq total-review--wanted nil
            total-review--git-backed-p nil)
      (total-review--clear-highlights))))

;;;###autoload
(defun total-review-forget-project ()
  "Delete all data for the current project in the active profile.
Discard tracking, review history and snapshots after confirmation.
Disable review highlighting and cancel refreshes in affected buffers."
  (interactive)
  (let ((project-key (total-review--project-key)))
    (when (equal project-key "")
      (user-error "Total Review: not in a project"))
    (let ((paths (total-review--db-paths project-key)))
      (if (not paths)
          (message "Total Review: no saved database for this project")
        (when (yes-or-no-p
               (format "Delete ALL Total Review data and tracking for %s in profile %s? "
                       (abbreviate-file-name project-key) total-review-profile))
          (let ((buffers (total-review--project-reset-buffers project-key paths)))
            (total-review--db-query "DELETE FROM files WHERE project = ?" (list project-key) t)
            (dolist (buffer buffers) (total-review--reset-buffer buffer)))
          (message "Total Review: deleted project database for %s" project-key)
          t)))))

;;;###autoload
(defun total-review-track-dired ()
  "Track Dired's marked regular files, or the file at point.
Explicitly selected files bypass the automatic project-file filter."
  (interactive)
  (require 'dired)
  (unless (derived-mode-p 'dired-mode)
    (user-error "This command must be run in Dired"))
  (let ((files (dired-get-marked-files)) (added 0) (skipped 0))
    (dolist (file files)
      (if (and (file-regular-p file) (not (file-remote-p file)))
          (when (total-review--track-path file)
            (cl-incf added))
        (cl-incf skipped)))
    (message "Total Review: added %d file(s); %d non-regular/remote skipped"
             added skipped)))

;;;###autoload
(defun total-review-untrack-dired ()
  "Untrack Dired's marked files, or the file at point.
Preserve review history and never modify the source files or other profiles."
  (interactive)
  (require 'dired)
  (unless (derived-mode-p 'dired-mode)
    (user-error "This command must be run in Dired"))
  (let (tracked seen)
    (dolist (file (dired-get-marked-files))
      (when (and (not (file-remote-p file)) (file-regular-p file))
        (let ((path (file-truename file)))
          (unless (member path seen)
            (push path seen)
            (let* ((project-key (total-review--project-key path))
                   (state (total-review--load path project-key)))
              (when (plist-get state :tracked)
                (push (list path state project-key) tracked)))))))
    (if (null tracked)
        (message "Total Review: no marked files are tracked in profile %s"
                 total-review-profile)
      (dolist (entry tracked)
        (pcase-let ((`(,path ,state ,project-key) entry))
          (total-review--write-state path (plist-put state :tracked nil) project-key)))
      (message "Total Review: stopped tracking %d file(s)" (length tracked)))))

(defconst total-review--binary-extensions
  '("png" "jpg" "jpeg" "gif" "webp" "ico" "bmp" "tif" "tiff"
    "pdf" "zip" "gz" "xz" "zst" "7z" "so" "o" "a"
    "elc" "eln" "exe" "dll" "dylib" "pyc" "class"
    "mp3" "wav" "ogg" "flac" "mp4" "mov" "sqlite")
  "Common binary extensions excluded from automatic project tracking.")

(defun total-review--project-file-skip-reason (file)
  "Return why FILE is excluded from automatic tracking, or nil if eligible."
  (condition-case err
      (cond
       ((file-remote-p file) "remote file")
       ((file-symlink-p file) "symbolic link")
       ((not (file-regular-p file)) "not a regular file")
       ((and (file-directory-p total-review-directory)
             (file-in-directory-p file total-review-directory))
        "inside the Total Review database")
       (t
        (let ((size (file-attribute-size (file-attributes file))))
          (cond
           ((> size (* 1024 1024)) "larger than 1 MiB")
           ((member (downcase (or (file-name-extension file) ""))
                    total-review--binary-extensions)
            "binary file extension")
           ((with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally file nil 0 (min size 8192))
              (goto-char (point-min))
              (search-forward (string 0) nil t))
            "NUL byte in first 8 KiB")
           (t nil)))))
    (error (format "cannot inspect file: %s" (error-message-string err)))))

(defun total-review--project-selection (project)
  "Return (ELIGIBLE . SKIPPED) from PROJECT's `project-files'.
ELIGIBLE contains absolute paths.  SKIPPED contains (FILE . REASON)
pairs, with absolute FILE paths.  Both lists preserve project order."
  (let ((root (project-root project))
        eligible skipped)
    (dolist (file (project-files project))
      (let* ((path (expand-file-name file root))
             (reason (total-review--project-file-skip-reason path)))
        (if reason
            (push (cons path reason) skipped)
          (push path eligible))))
    (cons (nreverse eligible) (nreverse skipped))))

(defun total-review--show-skipped-project-files (root skipped)
  "Display SKIPPED files and reasons, relative to project ROOT."
  (with-help-window "*Total Review Skipped*"
    (princ (format "Total Review: %d file(s) skipped in %s\n\n"
                   (length skipped) root))
    (dolist (entry skipped)
      (princ (format "%s — %s\n"
                     (file-relative-name (car entry) root)
                     (cdr entry))))
    (princ "\nOnly files returned by `project-files' are included.\n")))

;;;###autoload
(defun total-review-list-skipped-project-files ()
  "List files filtered out by automatic tracking in the current project.
Does not change review state.  Files excluded by the project backend
itself (such as Git-ignored files) are not included."
  (interactive)
  (let* ((project (or (project-current nil)
                      (user-error "Not in a recognized Emacs project")))
         (skipped (cdr (total-review--project-selection project))))
    (if skipped
        (total-review--show-skipped-project-files
         (project-root project) skipped)
      (message "Total Review: no files skipped by the project filter"))))

;;;###autoload
(defun total-review-track-project ()
  "Track eligible files in the current project, using `project-files'.
Project exclusions are respected.  Confirm the selection before adding.
Show the skipped file names and reasons in a separate buffer."
  (interactive)
  (let* ((project (or (project-current nil)
                      (user-error "Not in a recognized Emacs project")))
         (root (project-root project))
         (forgotten (plist-get
                     (total-review--enumerate (total-review--project-key root))
                     :forgotten))
         (selection (total-review--project-selection project))
         (eligible (car selection))
         (excluded (cdr selection))
         (skipped (length excluded))
         (added 0)
         (existing 0))
    (when (and eligible
               (y-or-n-p
                (format "Track %d eligible file(s) in %s? (%d skipped) "
                        (length eligible) root skipped)))
      (dolist (file (delete-dups eligible))
        (if (total-review--track-path file)
            (cl-incf added)
          (cl-incf existing)))
      (message "Total Review: %d added, %d already tracked, %d excluded%s"
               added existing skipped
               (if (zerop forgotten) ""
                 (format ", %d deleted forgotten" forgotten))))
    (unless eligible
      (message "Total Review: no eligible files (%d excluded)%s" skipped
               (if (zerop forgotten) ""
                 (format "; %d deleted forgotten" forgotten))))
    (when excluded
      (total-review--show-skipped-project-files root excluded))))

;;;###autoload
(defun total-review-refresh ()
  "Map the current file against its baseline and repaint highlights."
  (interactive)
  (total-review--cancel-refresh-timer)
  (let ((result (total-review--sync)))
    (total-review--draw (plist-get result :working))
    (when (called-interactively-p 'interactive)
      (message "Total Review: %s"
               (total-review--format-progress (plist-get result :baseline))))))

(defun total-review--line-range (count)
  "Return zero-based (FIRST . LAST) selected line indices within COUNT."
  (when (zerop count) (user-error "File has no lines to mark"))
  (save-restriction
    (widen)
    (if (use-region-p)
        (let* ((beg (region-beginning))
               (end (region-end))
               (first (1- (line-number-at-pos beg)))
               (last (1- (line-number-at-pos (max beg (1- end))))))
          (cons (min (1- count) first) (min (1- count) last)))
      (let ((line (min (1- count) (1- (line-number-at-pos)))))
        (cons line line)))))

(defun total-review--set-lines (value)
  "Set current or selected reviewable lines to VALUE (?1 or ?0).
Skip changed Git lines, which have no corresponding committed review bits.
If the selection has no reviewable lines, do nothing silently."
  (let* ((result (total-review--sync))
         (working (copy-sequence (plist-get result :working)))
         (path (total-review--path))
         (project-key (total-review--project-key path))
         (state (total-review--load path project-key))
         (baseline (copy-sequence (plist-get result :baseline)))
         (mapping (plist-get result :mapping))
         (range (unless (zerop (length working))
                  (total-review--line-range (length working))))
         (reviewable 0))
    (when range
      (cl-loop for i from (car range) to (cdr range)
               for old = (if mapping (aref mapping i) i)
               when old
               do (progn
                    (aset baseline old value)
                    (aset working i value)
                    (cl-incf reviewable))))
    (when (and (> reviewable 0) (or state (= value ?1)))
      (let ((target (or state (plist-get result :new-state))))
        (cond
         ((eq (plist-get target :backend) 'git)
          (let* ((blob (plist-get target :active))
                 (version (total-review--git-version target blob)))
            (unless version (error "Active Git review version missing"))
            (setf (plist-get version :flags) baseline)
            (total-review--write-state path target project-key)))
         (state
          (total-review--write-state path (plist-put state :flags baseline) project-key))
         (t
          (total-review--save-snapshot path baseline project-key nil))))
      (unless state (total-review--activate-file path)))
    (total-review--draw working)
    (when (> reviewable 0)
      (message "Total Review: %s" (total-review--format-progress baseline)))))

;;;###autoload
(defun total-review-mark-reviewed ()
  "Mark reviewable lines at point or in the region as reviewed.
Silently skip lines changed relative to the committed baseline.
Deactivate the region after successful completion."
  (interactive)
  (total-review--set-lines ?1)
  (deactivate-mark))

;;;###autoload
(defun total-review-mark-unreviewed ()
  "Mark reviewable lines at point or in the region as unreviewed.
Silently skip lines changed relative to the committed baseline.
Deactivate the region after successful completion."
  (interactive)
  (total-review--set-lines ?0)
  (deactivate-mark))

(defun total-review--recover-flags (root blob versions baseline)
  "Combine BASELINE with reviewed lines from similar VERSIONS of BLOB.
Read the historical blobs from Git repository ROOT. Return a list of the
combined flags and the number of similar historical versions. Missing
historical blobs are skipped. BASELINE and VERSIONS are not modified."
  (let ((committed (total-review--git-blob-buffer root blob))
        (recovered (copy-sequence baseline))
        (similar-versions 0))
    (unwind-protect
        (with-current-buffer committed
          (let ((new-count (total-review--line-count)))
            (unless (= (length baseline) new-count)
              (error "Stored Git review bits disagree with their baseline"))
            (dolist (version versions)
              (unless (equal blob (plist-get version :blob))
                (let ((old-buffer
                       (condition-case nil
                           (total-review--git-blob-buffer root (plist-get version :blob))
                         (error nil)))
                      (old-flags (plist-get version :flags)))
                  (when old-buffer
                    (unwind-protect
                        (let ((old-count (with-current-buffer old-buffer
                                           (total-review--line-count))))
                          (unless (= (length old-flags) old-count)
                            (error "Stored Git review bits disagree with their baseline"))
                          (let* ((mapping (total-review--line-map
                                           old-count new-count
                                           (total-review--hunks old-buffer)))
                                 (unchanged (cl-count-if #'identity mapping)))
                            ;; Compare percentages without rounding or dividing by zero.
                            (when (>= (* 100 unchanged)
                                      (* total-review-recover-similarity-threshold
                                         (max old-count new-count)))
                              (cl-incf similar-versions)
                              (dotimes (i new-count)
                                (let ((old-index (aref mapping i)))
                                  (when (and old-index (= (aref old-flags old-index) ?1))
                                    (aset recovered i ?1)))))))
                      (kill-buffer old-buffer))))))))
      (kill-buffer committed))
    (list recovered similar-versions)))

;;;###autoload
(defun total-review-recover ()
  "Recover reviewed lines from similar historical Git versions of this file.
Combine reviewed flags from unchanged lines, without removing any existing
review marks. Only the current committed version in the active profile is
updated. This can restore marks that were intentionally removed in the past.
Use `total-review-recover-similarity-threshold' to control which historical
versions qualify. Confirm before writing any recovered progress."
  (interactive)
  (unless (and (numberp total-review-recover-similarity-threshold)
               (<= 0 total-review-recover-similarity-threshold 100))
    (user-error "Total Review recovery similarity must be between 0 and 100"))
  (let* ((path (total-review--path))
         (project-key (total-review--project-key path))
         (db-file (total-review--db-file))
         (state (total-review--load path project-key))
         (info (total-review--git-info path))
         (root (plist-get info :root))
         (blob (plist-get info :blob)))
    (unless (and info (eq (plist-get state :backend) 'git)
                 (equal root (plist-get state :git-root))
                 (equal (plist-get info :relative) (plist-get state :git-path)))
      (user-error "Total Review recovery requires saved Git review history for this file in HEAD"))
    (let* ((version (total-review--git-version state blob))
           ;; If HEAD has not been seen yet, calculate its ordinary inherited
           ;; flags without saving them. Cancelling recovery leaves the database alone.
           (baseline (if version
                         (plist-get version :flags)
                       (let ((source (total-review--git-inheritance-source state info)))
                         (total-review--git-transfer
                          root (plist-get source :blob) (plist-get source :flags) blob))))
           (result (total-review--recover-flags root blob (plist-get state :versions) baseline))
           (recovered (car result))
           (similar-versions (cadr result))
           (added (- (cl-count ?1 recovered) (cl-count ?1 baseline))))
      (if (zerop added)
          (message "Total Review: no additional reviewed lines to recover")
        (when (yes-or-no-p
               (format "Recover %d reviewed line(s) from %d similar historical version(s)? "
                       added similar-versions))
          ;; A pending idle refresh or another command could have changed the
          ;; database while confirmation was being entered.
          (unless (and (equal db-file (total-review--db-file))
                       (equal project-key (total-review--project-key path))
                       (equal info (total-review--git-info path))
                       (equal state (total-review--load path project-key)))
            (user-error "Total Review state changed during recovery; please retry"))
          (if version
              (setf (plist-get version :flags) recovered)
            (push (list :blob blob :commit (plist-get info :head) :flags recovered)
                  (plist-get state :versions)))
          (setf (plist-get state :active) blob)
          (total-review--write-state path state project-key)
          (total-review-refresh)
          (message "Total Review: recovered %d line(s). %s"
                   added (total-review--format-progress recovered))
          t)))))

(defun total-review--jump (index)
  "Jump to zero-based line INDEX in the current source buffer."
  (widen)
  (goto-char (point-min))
  (forward-line index)
  (recenter))

(defun total-review--navigate (direction)
  "Jump to a pending line in DIRECTION (1 forward, -1 backward)."
  (let* ((result (total-review--sync))
         (flags (plist-get result :working))
         (n (length flags))
         (line (save-restriction (widen) (1- (line-number-at-pos))))
         (found nil))
    (when (zerop n) (user-error "File has no lines"))
    ;; Point can be on the imaginary line after the final newline.
    (when (>= line n)
      (setq line (if (> direction 0) -1 n)))
    (let ((step 0))
      (while (and (< step n) (not found))
        (setq step (1+ step))
        (let ((i (mod (+ line (* direction step)) n)))
          (when (= (aref flags i) ?0) (setq found i)))))
    (unless found
      (user-error "No unchanged pending lines in the buffer (%d pending in baseline)"
                  (cl-count ?0 (plist-get result :baseline))))
    (total-review--draw flags)
    (total-review--jump found)))

;;;###autoload
(defun total-review-next ()
  "Jump to the next unreviewed line in the current file, wrapping around."
  (interactive)
  (total-review--navigate 1))

;;;###autoload
(defun total-review-previous ()
  "Jump to the previous unreviewed line in the current file, wrapping around."
  (interactive)
  (total-review--navigate -1))

;;;###autoload
(defun total-review-random ()
  "Jump to a random unreviewed line in the current file."
  (interactive)
  (let* ((result (total-review--sync))
         (flags (plist-get result :working))
         (pending (cl-loop for i below (length flags)
                           when (= (aref flags i) ?0) collect i)))
    (unless pending
      (user-error "No unchanged pending lines in the buffer (%d pending in baseline)"
                  (cl-count ?0 (plist-get result :baseline))))
    (total-review--draw flags)
    (total-review--jump (nth (random (length pending)) pending))))

;;;###autoload
(defun total-review-progress ()
  "Display baseline review progress for the current file."
  (interactive)
  (let ((result (total-review--sync)))
    (message "Total Review: %s"
             (total-review--format-progress (plist-get result :baseline)))))

(defun total-review--enumerate (project-key)
  "List tracked files in PROJECT-KEY; forget deleted tracked snapshot files.
Return :paths, :errors and :forgotten.  Missing Git-backed paths are
silently omitted, retaining their review states across branch switches.
Untracked records are not considered.  An inaccessible parent directory
is not evidence that a snapshot-backed file was deleted."
  (let (paths errors (forgotten 0))
    (dolist (path (total-review--db-paths project-key))
      (condition-case err
          (let ((state (total-review--load path project-key)))
            (cond
             ((not (plist-get state :tracked)) nil)
             ((file-exists-p path) (push path paths))
             ((eq (plist-get state :backend) 'git) nil)
             ((file-accessible-directory-p (file-name-directory path))
              (total-review--forget-state path project-key)
              (cl-incf forgotten))
             (t (push (format "%s: parent directory inaccessible; review data preserved" path)
                      errors))))
        (error (push (format "%s: %s" path (error-message-string err)) errors))))
    (list :paths (nreverse paths) :errors (nreverse errors) :forgotten forgotten)))

(defun total-review--sync-path (path)
  "Return the review summary for PATH, considering visiting buffers.
The returned baseline flags are independent of uncommitted edits."
  (let ((buffer (find-buffer-visiting path)))
    (if buffer
        (with-current-buffer buffer
          (let ((result (total-review--sync)))
            (when total-review-mode
              (total-review--draw (plist-get result :working)))
            result))
      (with-temp-buffer
        (insert-file-contents path)
        ;; Only dynamically bind the visiting name during synchronization.
        (let ((buffer-file-name path))
          (total-review--sync))))))

(defun total-review--collect (project-key)
  "Collect progress using committed or snapshot baselines in PROJECT-KEY.
The review denominator is the full baseline, including committed lines
that are no longer visible in the working buffer.  :navigable counts
pending lines currently present and unchanged in the working buffer."
  (let* ((enumeration (total-review--enumerate project-key))
         (paths (plist-get enumeration :paths))
         (errors (plist-get enumeration :errors))
         entries (reviewed 0) (total 0) (navigable 0)
         (changed 0) (hidden 0))
    (dolist (path paths)
      (condition-case err
          (let* ((progress (total-review--sync-path path))
                 (baseline (plist-get progress :baseline))
                 (working (plist-get progress :working))
                 (mapping (plist-get progress :mapping))
                 (n (length baseline))
                 (r (cl-count ?1 baseline))
                 (visible (cl-count ?0 working))
                 (new (cl-count ?- working))
                 (old-hidden (if mapping
                                 (- n (cl-count-if #'identity mapping))
                               0)))
            (push (list path r (- n r) n visible new old-hidden) entries)
            (cl-incf reviewed r)
            (cl-incf total n)
            (cl-incf navigable visible)
            (cl-incf changed new)
            (cl-incf hidden old-hidden))
        (error (push (format "%s: %s" path (error-message-string err))
                     errors))))
    (list :entries (sort entries (lambda (a b) (string-lessp (car a) (car b))))
          :errors (nreverse errors)
          :forgotten (plist-get enumeration :forgotten)
          :reviewed reviewed :total total :pending (- total reviewed)
          :navigable navigable :working-changed changed :baseline-hidden hidden)))

(defun total-review--pending-index (flags ordinal)
  "Return the index of the ORDINAL-th unreviewed line in FLAGS."
  (let ((index 0))
    (while (and (< index (length flags))
                (or (/= (aref flags index) ?0) (> ordinal 0)))
      (when (= (aref flags index) ?0)
        (setq ordinal (1- ordinal)))
      (setq index (1+ index)))
    (unless (< index (length flags))
      (error "Pending line count changed during navigation"))
    index))

;;;###autoload
(defun total-review-random-project ()
  "Jump to a random visible, unchanged, pending line in this review scope.
Committed lines absent or modified in the working buffer cannot be visited.
Every navigable pending line has an equal chance of selection."
  (interactive)
  (let* ((project-key (total-review--project-key))
         (stats (total-review--collect project-key))
         (pending (plist-get stats :navigable))
         (target (and (> pending 0) (random pending)))
         chosen)
    (when (plist-get stats :errors)
      (message "Total Review: %d tracked file(s) could not be read"
               (length (plist-get stats :errors))))
    (unless target
      (user-error "No reviewable pending lines in this %s database (%d pending in baselines)"
                  (if (equal project-key "") 'global 'project) (plist-get stats :pending)))
    (dolist (entry (plist-get stats :entries))
      (when (and (not chosen) (< target (nth 4 entry)))
        (setq chosen (cons (car entry) target)))
      (unless chosen (setq target (- target (nth 4 entry)))))
    (let* ((path (car chosen))
           (progress (total-review--sync-path path))
           (index (total-review--pending-index
                   (plist-get progress :working) (cdr chosen))))
      (find-file path)
      (unless total-review-mode (total-review-mode 1))
      (total-review--jump index)
      (message "Total Review: unreviewed line %d of %s"
               (1+ index) (abbreviate-file-name path)))))

;;;###autoload
(defun total-review-report ()
  "Show a report for the current project or global fallback database.
Progress counts committed baselines for Git files and the current
snapshot for other files, even when visiting buffers have unsaved edits."
  (interactive)
  (let* ((project-key (total-review--project-key))
         (stats (total-review--collect project-key))
         (entries (plist-get stats :entries))
         (errors (plist-get stats :errors))
         (reviewed (plist-get stats :reviewed))
         (total (plist-get stats :total))
         (pending (plist-get stats :pending))
         ;; Align numbers with their headings, widening columns for large totals.
         (row-format (format "%%%ds  %%%ds  %%%ds  "
                             (max 8 (length (number-to-string reviewed)))
                             (max 7 (length (number-to-string pending)))
                             (max 5 (length (number-to-string total)))))
         (root (unless (equal project-key "") project-key))
         (source-dir default-directory)
         (out (get-buffer-create "*Total Review Report*")))
    (with-current-buffer out
      (let ((inhibit-read-only t))
        (erase-buffer)
        (setq default-directory (or root source-dir))
        (insert (format "Total Review — %s profile\n"
                        total-review-profile))
        (insert (format "Scope: %s\nDatabase: %s\n\n"
                        (or root "Global (files outside projects)") (total-review--db-file)))
        (insert (format "Tracked files: %d\n" (length entries)))
        (insert (total-review--format-progress-counts reviewed total) "\n")
        (when (or (> (or (plist-get stats :working-changed) 0) 0)
                  (> (or (plist-get stats :baseline-hidden) 0) 0))
          (insert (format "Uncommitted changes: %d insertions, %d deletions\n"
                          (or (plist-get stats :working-changed) 0)
                          (or (plist-get stats :baseline-hidden) 0))))
        (insert "\n")
        (when (> (or (plist-get stats :forgotten) 0) 0)
          (insert (format "Forgot %d deleted tracked file(s).\n\n"
                          (plist-get stats :forgotten))))
        (when errors
          (insert (format "WARNING: %d file(s) could not be processed; totals exclude them.\n\n"
                          (length errors)))
          (insert "Errors (not counted as reviewed):\n")
          (dolist (error-message errors)
            (insert "  " error-message "\n"))
          (insert "\n"))
        (insert (format row-format "Reviewed" "Pending" "Total") "File\n")
        (insert (make-string 65 ?-) "\n")
        (dolist (entry entries)
          (pcase-let ((`(,path ,r ,p ,n) entry))
            (insert (format row-format r p n))
            (insert-text-button
             (if root (file-relative-name path root)
               (abbreviate-file-name path))
             'follow-link t
             'total-review-file path
             'action (lambda (button)
                       (find-file (button-get button 'total-review-file))))
            (insert "\n")))
        (insert (make-string 65 ?-) "\n")
        (insert (format row-format reviewed pending total) "Totals\n")
        (goto-char (point-min))
        (special-mode)))
    (pop-to-buffer out)))

(defun total-review--known-profiles ()
  "Return names of existing profiles, always including default."
  (delete-dups (cons "default" (total-review--existing-profiles))))

(defun total-review--refresh-open-buffers ()
  "Re-evaluate review mode in open buffers after a profile change."
  (let ((total-review--switching-profile t))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when buffer-file-name
          (when total-review-mode (total-review-mode -1))
          (when (and (not (file-remote-p buffer-file-name))
                     (file-regular-p buffer-file-name)
                     (or total-review--wanted
                         (and global-total-review-mode
                              (total-review--load (file-truename buffer-file-name)))))
            (let ((total-review--automatic-mode t))
              (total-review-mode 1))))))))

;;;###autoload
(defun total-review-switch-profile (name)
  "Switch to review profile NAME, updating already open review buffers.
NAME is a string, for example default or first-pass.  New names are
created when tracking or marking the first file.  Each profile maintains its own
database with separate project and global scopes."
  (interactive
   (list (completing-read "Total Review profile (default or name): "
                          (total-review--known-profiles) nil nil nil nil
                          total-review-profile)))
  (total-review--db-file name)
  (setq total-review-profile name)
  (total-review--refresh-open-buffers)
  (message "Total Review profile: %s" total-review-profile))

(defun total-review--existing-profiles ()
  "Return profile names with SQLite files on disk."
  (when (file-directory-p total-review-directory)
    (mapcar (lambda (db-file) (file-name-base db-file))
            (cl-remove-if-not
             (lambda (db-file) (or (file-regular-p db-file) (file-symlink-p db-file)))
             (directory-files total-review-directory t
                              "\\`[[:alnum:]][[:alnum:]_.-]*\\.sqlite\\'")))))

;;;###autoload
(defun total-review-forget-profile (name)
  "Delete all review data and tracking in profile NAME after confirmation.
Select an existing profile, including default, with minibuffer completion.
Delete its SQLite database, including all project and global records.  If NAME is the
active profile, leave it selected but clear open-buffer review state,
including highlighting and pending refresh timers.  Other profiles and
source files are not modified."
  (interactive
   (let ((profiles (total-review--existing-profiles)))
     (unless profiles (user-error "Total Review: no saved profiles"))
     (list (completing-read "Forget Total Review profile: " profiles
                            nil t nil nil
                            (and (member total-review-profile profiles)
                                 total-review-profile)))))
  (let ((db-file (total-review--db-file name))
        (active (equal name total-review-profile)))
    (when (file-symlink-p db-file)
      (user-error "Refusing to delete a symbolic-link review database"))
    (if (not (file-regular-p db-file))
        (progn (message "Total Review: no saved database for profile %s" name)
               nil)
      (when (yes-or-no-p
             (format "Delete ALL Total Review data and tracking for profile %s? "
                     name))
        (delete-file db-file)
        (when active
          (dolist (buffer (buffer-list))
            (with-current-buffer buffer
              (when (or buffer-file-name total-review-mode
                        total-review--refresh-timer)
                (total-review--reset-buffer buffer)))))
        (message "Total Review: deleted profile database for %s" name)
        t))))

(provide 'total-review)
;;; total-review.el ends here
