;;; total-review.el --- Total Reviews, Not Total Rewrites -*- lexical-binding: t; -*-

;; Version: 0.7.2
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
;; Use `total-review-track', or `total-review-track-project' to track
;; the review progress of files, and then `total-review-report' to see
;; that progress.
;;
;; Only files committed to Git can be reviewed. Review progress is
;; stored per blob (a specific version of a file's contents), and only
;; unchanged, committed lines can be marked as reviewed.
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
;; track - Track review progress of the file
;; track-project - Track all files in the project
;; untrack - Erase the file’s review data and leave it untracked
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
(require 'subr-x)
(require 'sqlite)

;;; Path variable name conventions
;;
;; Consider "/home/user/project/src/main.el":
;; ROOT is "/home/user/project/"
;; RELATIVE-FILEPATH is "src/main.el"
;; FILEPATH is "/home/user/project/src/main.el"
;; DIR is "/home/user/project/src/"
;; FILENAME is "main.el"
;;
;; FILEPATH is absolute.  DIR is absolute with a trailing slash.  ROOT
;; is a Git working tree's canonical DIR.  RELATIVE-FILEPATH is always
;; relative to ROOT, independent of the current buffer's
;; default-directory.  Path-related variables can refer to a missing
;; file or directory.  For example, the database might contain review
;; data about a file that exists only on another branch.
;; DB is an open SQLite connection.  DB-FILEPATH names its file on disk.

;;; Configuration
;; Each profile uses a separate database.
;; Use the switch command to change profiles and repaint visiting buffers.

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

Each profile has one SQLite database.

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
inherit review progress. Use a prefix argument to override this
percentage for one recovery operation."
  :type '(number :tag "Similarity percentage (0-100)")
  :group 'total-review)

;;; Database
;;
;; The database stores review data for many versions of each file.
;; Each distinct version of a file's contents in Git has its own blob ID.
;; If two commits contain identical contents for a file at the same
;; filepath, they share a review row.
;;
;; Each review profile has its own SQLite database
;; with a single table containing four columns:
;;
;;   project_root - The canonical absolute path to the Git repository root.
;;   project_file - The file path relative to the Git repository root.
;;   blob         - The Git blob ID identifying a particular version of
;;                  the file's contents.
;;   flags        - A string containing one character per line of the
;;                  blob.  A '0' means the line needs review, and a '1'
;;                  means the line has been reviewed.  For example,
;;                  "101" represents a three-line file whose first and
;;                  third lines have been reviewed.
;;
;; The first three columns together form the primary key.  This allows
;; us to retain review progress for multiple versions of the same file
;; independently.
;;
;; The arguments ROOT, RELATIVE-FILEPATH, BLOB and FLAGS correspond
;; to these columns in order.  DB is an open SQLite connection.
;;
;; A file is considered tracked if at least one row exists for its
;; ROOT and RELATIVE-FILEPATH, regardless of the blob or its flags.
;; An empty file has an empty flags string, "".  A lookup returning
;; nil means that no review data was found for that version.
;;
;; Use `total-review--call-with-db' to open a database, perform operations,
;; and automatically close the connection afterward.
;; Use `total-review--with-profile-db' to do the same with the active
;; review profile's database.
;;
;; `total-review--db-load' retrieves the flags for a specific version.
;; --db-track creates the initial row.  --db-save inserts or updates
;; one version of an already tracked file.
;;
;; Explicit tracking commands create the first database row for a
;; file. Other operations may create rows for new blobs of an already
;; tracked file, but should never implicitly start tracking a file.

(cl-defun total-review--db-filepath (&optional (name total-review-profile))
  "Return the absolute SQLite filepath for profile NAME or the active profile."
  (unless (and (stringp name)
               ;; This regex matches the following:
               ;; beginning of string
               ;; 1 alpha numeric (alnum)
               ;; 0 or more alpha numerics, or _.-
               ;; end string
               (string-match-p "\\`[[:alnum:]][[:alnum:]_.-]*\\'" name))
    (error "Invalid Total Review profile name: %S" name))
  (expand-file-name (concat name ".sqlite") total-review-directory))

(defun total-review--db-initialize (db)
  "Ensure the database DB has an appropriate table."
  (sqlite-execute db "CREATE TABLE IF NOT EXISTS trflags (
    project_root TEXT NOT NULL,
    project_file TEXT NOT NULL,
    blob         TEXT NOT NULL,
    flags        TEXT NOT NULL,
    PRIMARY KEY (project_root, project_file, blob)
    );"))

(defun total-review--check-flags (flags &optional count)
  "Check that FLAGS are binary digits, optionally matching line COUNT."
  (unless (and (stringp flags) (string-match-p "\\`[01]*\\'" flags)
               (or (null count) (= count (length flags))))
    (error "Review flags disagree with their committed baseline"))
  flags)

(defun total-review--db-track (db root relative-filepath blob flags)
  "Insert BLOB and FLAGS as the first row for ROOT and RELATIVE-FILEPATH in DB.
Return non-nil if added.  Repeated tracking preserves all existing marks."
  (total-review--check-flags flags)
  (= 1 (sqlite-execute db "INSERT INTO trflags
    (project_root, project_file, blob, flags)
    SELECT ?1, ?2, ?3, ?4 WHERE NOT EXISTS
      (SELECT 1 FROM trflags WHERE project_root = ?1 AND project_file = ?2)"
                       (list root relative-filepath blob flags))))

(defun total-review--db-save (db root relative-filepath blob flags)
  "Save FLAGS for BLOB of a tracked RELATIVE-FILEPATH under ROOT in DB.
The SQL statement itself prevents a stale save from tracking a file."
  (total-review--check-flags flags)
  (when (zerop (sqlite-execute db "INSERT INTO trflags
    (project_root, project_file, blob, flags)
    SELECT ?1, ?2, ?3, ?4 WHERE EXISTS
      (SELECT 1 FROM trflags WHERE project_root = ?1 AND project_file = ?2)
    ON CONFLICT (project_root, project_file, blob)
    DO UPDATE SET flags = excluded.flags"
                               (list root relative-filepath blob flags)))
    (user-error "File is no longer tracked: %s" relative-filepath)))

(defun total-review--db-load (db root relative-filepath blob)
  "Return flags from DB for BLOB at RELATIVE-FILEPATH under ROOT, or nil."
  (caar (sqlite-select db "SELECT flags FROM trflags
    WHERE project_root = ? AND project_file = ? AND blob = ?"
                       (list root relative-filepath blob))))

(defun total-review--call-with-db (db-filepath function)
  "Call FUNCTION with the database at DB-FILEPATH.

If DB-FILEPATH is nil, then it will be an in-memory database.

The database is initialized before FUNCTION receives it."
  (unless (sqlite-available-p) (user-error "Emacs needs SQLite support"))
  (let ((db (sqlite-open db-filepath)))
    (unwind-protect
        (progn
          (total-review--db-initialize db)
          (funcall function db))
      (sqlite-close db))))

(defun total-review--with-profile-db (function &optional create)
  "Return the result of calling FUNCTION with the active database.
If it is absent, return nil without calling FUNCTION unless CREATE
is non-nil.  Only explicit tracking requests creation."
  (let ((db-filepath (total-review--db-filepath)))
    (when create (make-directory (file-name-directory db-filepath) t))
    (when (or create (file-exists-p db-filepath))
      (total-review--call-with-db db-filepath function))))

(defun total-review--db-tracked-p (db root relative-filepath)
  "Return non-nil if DB has any version of RELATIVE-FILEPATH under ROOT."
  (caar (sqlite-select db "SELECT 1 FROM trflags
    WHERE project_root = ? AND project_file = ? LIMIT 1" (list root relative-filepath))))

(defun total-review--db-versions (db root relative-filepath)
  "Return all (BLOB . FLAGS) pairs for RELATIVE-FILEPATH under ROOT from DB."
  (mapcar (lambda (row) (cons (car row) (total-review--check-flags (cadr row))))
          (sqlite-select db "SELECT blob, flags FROM trflags
    WHERE project_root = ? AND project_file = ? ORDER BY blob" (list root relative-filepath))))

(defun total-review--db-filepaths (root)
  "List absolute tracked paths in ROOT, including temporarily missing files."
  (total-review--with-profile-db
   (lambda (db)
     (mapcar (lambda (row)
               (let ((relative-filepath (car row)))
                 (when (or (string-prefix-p "/" relative-filepath)
                           (member ".." (split-string relative-filepath "/")))
                   (error "Invalid repository path %S" relative-filepath))
                 (expand-file-name (concat "./" relative-filepath) root)))
             (sqlite-select db "SELECT DISTINCT project_file FROM trflags
    WHERE project_root = ? ORDER BY project_file" (list root))))))

(defun total-review--db-remove (db root &optional relative-filepath)
  "Delete RELATIVE-FILEPATH from DB, or all of ROOT if omitted."
  (if relative-filepath
      (sqlite-execute db "DELETE FROM trflags
        WHERE project_root = ? AND project_file = ?" (list root relative-filepath))
    (sqlite-execute db "DELETE FROM trflags WHERE project_root = ?" (list root))))

(defun total-review--db-reset (db root relative-filepath blob flags)
  "Reset RELATIVE-FILEPATH in ROOT to BLOB and FLAGS in DB."
  (sqlite-execute db "BEGIN IMMEDIATE")
  (unwind-protect
      (progn
        (total-review--db-remove db root relative-filepath)
        (total-review--db-track db root relative-filepath blob flags)
        (sqlite-execute db "COMMIT")
        (setq db nil))
    (when db (sqlite-execute db "ROLLBACK"))))

;;; Git identities and blob contents
;; --git-info identifies an ordinary file at a particular HEAD.  All later
;; reads use that commit or an exact blob ID, never the staging area.
;; --git-output is for metadata.  For source text use --git-blob-buffer
;; and kill the returned buffer when done, even if the comparison fails.

(defun total-review--source-exclusion (filepath)
  "Return a reason to exclude FILEPATH, or nil for local regular files."
  (cond ((file-remote-p filepath) "remote file")
        ((not (file-regular-p filepath)) "not a regular file")))

(defun total-review--source-filepath (filepath)
  "Return FILEPATH with its containing directory resolved to an absolute path.
Keep the filename unchanged so Git can identify the entry at that filename.
The file need not exist."
  (expand-file-name (concat "./" (file-name-nondirectory filepath))
                    (file-truename (file-name-directory filepath))))

(defun total-review--current-filepath ()
  "Return the current local regular filepath or signal a user error.
Resolve the containing directory and preserve the filename."
  (unless buffer-file-name (user-error "Buffer is not visiting a file"))
  (let ((reason (total-review--source-exclusion buffer-file-name)))
    (when reason (user-error "Cannot review %s: %s" buffer-file-name reason)))
  (total-review--source-filepath buffer-file-name))

(defun total-review--git-output (&rest args)
  "Run Git with ARGS in `default-directory'.  Drop one trailing newline.
Return nil for a nonzero exit status, keeping stderr out of the result."
  (when (and (not (file-remote-p default-directory)) (executable-find "git"))
    (with-temp-buffer
      (when (equal 0 (apply #'call-process "git" nil '(t nil) nil args))
        (string-remove-suffix "\n" (buffer-string))))))

(defun total-review--git-root (&optional dir)
  "Return the canonical Git root for DIR, or nil outside Git."
  (let* ((default-directory (or dir default-directory))
         (root (total-review--git-output "rev-parse" "--show-toplevel")))
    (when root (file-name-as-directory (file-truename root)))))

(defun total-review--require-root (&optional filepath)
  "Find the Git root containing FILEPATH or the current directory."
  (or (total-review--git-root (and filepath (file-name-directory filepath)))
      (user-error "Not inside a local Git repository")))

(defun total-review--git-blob (root commit relative-filepath)
  "Find the regular file's blob for RELATIVE-FILEPATH in COMMIT under ROOT.
Git records the target path of a symbolic link as its blob contents.
Such blobs and other non-regular Git entries cannot be reviewed."
  (let ((entry (total-review--git-output
                "-C" root "--literal-pathspecs" "ls-tree" "-z" commit "--" relative-filepath)))
    (when (and entry (string-match "\\`100[0-7]+ blob \\([0-9a-f]+\\)\t" entry))
      (match-string 1 entry))))

(defun total-review--committed-info (filepath)
  "Look up a local regular FILEPATH in its Git repository.
FILEPATH must have a resolved containing directory, as returned by
`total-review--source-filepath'.  Return nil if HEAD lacks a regular
file at that path.  On success, the plist contains the filepath and
the exact commit and blob used for this operation."
  (let* ((root (total-review--git-root (file-name-directory filepath)))
         (relative-filepath (and root (file-relative-name filepath root)))
         (head (and root (total-review--git-output "-C" root "rev-parse" "--verify" "HEAD")))
         (blob (and head (total-review--git-blob root head relative-filepath))))
    (when blob
      (list :filepath filepath :root root :relative-filepath relative-filepath
            :head head :blob blob))))

(defun total-review--git-info (filepath)
  "Return committed information for a candidate FILEPATH, or nil if ineligible."
  (when (and filepath (not (total-review--source-exclusion filepath)))
    (total-review--committed-info (total-review--source-filepath filepath))))

(defun total-review--git-attributes ()
  "Require a committed file for a command in the current buffer."
  (or (total-review--committed-info (total-review--current-filepath))
      (user-error "File is not tracked as a regular file in Git HEAD. Commit it first")))

(define-error 'total-review-missing-blob "Unavailable Git blob")

(defun total-review--git-blob-buffer (root blob)
  "Put the contents of Git BLOB from ROOT into a new buffer and return it."
  (let ((buf (generate-new-buffer " *total-review-blob*"))
        (success nil))
    (unwind-protect
        (progn
          (unless (equal 0 (call-process
                            "git" nil (list buf nil) nil
                            "-C" root "cat-file" "blob" blob))
            (signal 'total-review-missing-blob (list blob)))
          (with-current-buffer buf
            (goto-char (point-min))
            (when (search-forward (string 0) nil t)
              (user-error "Binary Git blobs cannot be reviewed"))
            (set-buffer-modified-p nil))
          (setq success t)
          buf)
      (unless success
        (kill-buffer buf)))))

;;; Line correspondence
;; --changed-hunks normalizes diff coordinates once.  --line-map fills the
;; gaps between changed hunks.  The vector points from NEW to OLD so a
;; cursor position can be translated directly into a committed flag index.
;; Changes have no mapping, even when a replacement has the same line count.

(defun total-review--line-count ()
  "Count actual lines, excluding the imaginary line after a final LF."
  (save-restriction
    (widen)
    (if (= (point-min) (point-max))
        0
      (count-lines (point-min) (point-max)))))

(defun total-review--current-line-index ()
  "Return the 0-based index of the current line."
  (save-restriction
    (widen)
    (1- (min (total-review--line-count) (line-number-at-pos)))))

(defun total-review--changed-hunks (old-buffer new-buffer)
  "Return changed hunks from OLD-BUFFER to NEW-BUFFER.

The hunks in the diff output will indicate where changes have happened.

Hunk ranges, such as \"3,2\" mean lines 3 and 4: starting at line 3
and 2 lines long.

\"3,0\" means the gap between lines 3 and 4.

\"3,1\" means just line 3, and \"3\" means \"3,1\" or just line 3.

These will be prefixed with a - or + to indicate whether they're the
left or right file of the comparison.

Hunks are of the form (OLD-START OLD-COUNT NEW-START NEW-COUNT).

The hunks from the diff are 1-based, but the hunks we return are
adjusted to be 0-based.

\"3,1\" from the diff output will become (2 1 ...). \"3,0\" will
become (3 0 ...); no adjustment is needed for 0-length hunks, because
they are already 0-based."
  (let ((diff-buff (generate-new-buffer " *total-review-diff*"))
        (diff-entire-buffers t)
        (hunks nil))
    (unwind-protect
        (progn
          (diff-no-select old-buffer new-buffer "-U0" t diff-buff)
          (with-current-buffer diff-buff
            (goto-char (point-min))
            (unless (re-search-forward
                     "^Diff finished\\(?: (no differences)\\)?[.]" nil t)
              (error "Diff failed, review data unchanged"))
            (let ((identical (string-match-p "no differences" (match-string 0))))
              (goto-char (point-min))
              (while (re-search-forward
                      "^@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
                      nil t)
                (let ((old-start (string-to-number (match-string 1)))
                      (old-count (string-to-number (or (match-string 2) "1")))
                      (new-start (string-to-number (match-string 3)))
                      (new-count (string-to-number (or (match-string 4) "1"))))
                  (push (list (if (zerop old-count)
                                  old-start
                                (1- old-start))
                              old-count
                              (if (zerop new-count)
                                  new-start
                                (1- new-start))
                              new-count)
                        hunks)))
              (unless (if identical (null hunks) hunks)
                (error "Unexpected or binary diff output, review data unchanged"))))
          (nreverse hunks))
      (kill-buffer diff-buff))))

(defun total-review--line-map (old-count new-count hunks)
  "Map unchanged lines of NEW to their OLD zero-based indices.
Changed lines have nil mappings.  OLD-COUNT and NEW-COUNT are line counts."
  (let ((mapping (make-vector new-count nil))
        (old-position 0) (new-position 0))
    (dolist (hunk hunks)
      (pcase-let ((`(,old-start ,old-size ,new-start ,new-size) hunk))
        (let* ((old-before old-start)
               (new-before new-start)
               (old-gap (- old-before old-position))
               (new-gap (- new-before new-position)))
          (unless (and (>= old-size 0) (>= new-size 0) (>= old-gap 0) (= old-gap new-gap)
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

(defun total-review--transfer (old-flags new-count hunks)
  "Transfer OLD-FLAGS to NEW-COUNT lines using zero-context HUNKS.
Only unchanged lines keep their review status."
  (let ((mapping (total-review--line-map (length old-flags) new-count hunks))
        (new-flags (make-string new-count ?0)))
    (dotimes (i new-count)
      (let ((baseline-index (aref mapping i)))
        (when baseline-index
          (aset new-flags i (aref old-flags baseline-index)))))
    new-flags))

;;; Review state for one operation
;; --sync is the entry point for marking, navigation and display.  It
;; reads the current blob's flags and projects them onto the live text.
;; :baseline belongs to the commit, :working is for drawing, and :mapping
;; connects them.  Only the baseline goes into SQLite.  Keep this result
;; for one operation only, since both the text and HEAD can change.

(defun total-review--tracked-p (root relative-filepath)
  "Check whether RELATIVE-FILEPATH has been explicitly tracked in ROOT."
  (total-review--with-profile-db
   (lambda (db) (total-review--db-tracked-p db root relative-filepath))))

(defun total-review--require-tracked (info)
  "Reject an untracked committed file identified by INFO."
  (unless (total-review--tracked-p (plist-get info :root) (plist-get info :relative-filepath))
    (user-error "File is not tracked by Total Review in %s. Use M-x total-review-track"
                total-review-profile)))

(defun total-review--inherit (db info committed)
  "Derive initial flags for COMMITTED from the immediate parents of INFO.
Use the first available saved version in Git parent order, even if
all its flags are zero.  Never search grandparents or combine parents."
  (let* ((root (plist-get info :root))
         (relative-filepath (plist-get info :relative-filepath))
         (parents (total-review--git-output
                   "-C" root "rev-list" "--parents" "-1" (plist-get info :head)))
         (count (with-current-buffer committed (total-review--line-count)))
         inherited)
    (unless parents (error "Could not read Git parents"))
    (cl-loop for parent in (cdr (split-string parents))
             for blob = (total-review--git-blob root parent relative-filepath)
             for flags = (and blob (total-review--db-load db root relative-filepath blob))
             when flags do
             (let ((old (total-review--git-blob-buffer root blob)))
               (unwind-protect
                   (progn
                     (total-review--check-flags flags
                                                (with-current-buffer old (total-review--line-count)))
                     (setq inherited (total-review--transfer
                                      flags count
                                      (total-review--changed-hunks old committed))))
                 (kill-buffer old)))
             and return nil)
    (or inherited (make-string count ?0))))

(defun total-review--sync (&optional info)
  "Map the committed lines of INFO onto the entire current buffer.
An unmapped working line has flag ?- and cannot be marked.  A deleted
line is still part of the committed baseline and counts in the report."
  (setq info (or info (total-review--git-attributes)))
  (total-review--require-tracked info)
  (let* ((root (plist-get info :root))
         (relative-filepath (plist-get info :relative-filepath))
         (blob (plist-get info :blob))
         (committed (total-review--git-blob-buffer root blob)))
    (unwind-protect
        (let* ((size (with-current-buffer committed (total-review--line-count)))
               (count (total-review--line-count))
               (mapping (total-review--line-map
                         size count (total-review--changed-hunks committed (current-buffer))))
               (working (make-string count ?-))
               (flags (total-review--with-profile-db
                       (lambda (db)
                         (or (total-review--db-load db root relative-filepath blob)
                             (let ((initial (total-review--inherit db info committed)))
                               (total-review--db-save db root relative-filepath blob initial)
                               initial))))))
          (total-review--check-flags flags size)
          (dotimes (i count)
            (let ((source (aref mapping i)))
              (when source (aset working i (aref flags source)))))
          (list :info info :mapping mapping :baseline flags :working working))
      (kill-buffer committed))))

(defun total-review--save-flags (info flags)
  "Update the exact version identified by INFO with committed FLAGS."
  (let ((root (plist-get info :root)) (relative-filepath (plist-get info :relative-filepath)))
    (unless (total-review--with-profile-db
             (lambda (db)
               (total-review--db-save db root relative-filepath (plist-get info :blob) flags)
               t))
      (user-error "Review database disappeared before saving"))))

;;; Display and refresh
;; --draw accepts projected flags and never reads the database.  A run of
;; pending lines shares an overlay.  Empty lines get a display-only space
;; so the same underline is visible there without changing buffer text.
;; After edits, keep overlays until the idle timer, a save or a redraw.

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

(defvar-local total-review--refresh-timer nil
  "Buffer-local idle timer for a pending highlight refresh, or nil.

Review highlights are refreshed automatically after edits; this timer
is used to debounce that refreshing.")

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

(defun total-review--format-progress-counts (reviewed total)
  "Format REVIEWED / TOTAL baseline progress consistently."
  (format "Reviewed %d / %d lines (%.1f%%), %d pending"
          reviewed total
          (if (zerop total) 100.0 (* 100.0 (/ (float reviewed) total)))
          (- total reviewed)))

(defun total-review--format-progress (flags)
  "Format review progress for baseline FLAGS consistently."
  (total-review--format-progress-counts (total-review--reviewed-count flags) (length flags)))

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

(defun total-review--reviewed-count (flags)
  "Count reviewed lines in FLAGS."
  (cl-count ?1 flags))

(defun total-review--highlight (start end face &optional empty)
  "Highlight START through END using FACE, including an EMPTY line."
  (let ((ov (make-overlay start end)))
    (overlay-put ov 'total-review-overlay t)
    (overlay-put ov 'priority -40)
    (if empty
        (progn
          (overlay-put ov 'total-review-empty t)
          (overlay-put ov 'before-string (propertize " " 'face face)))
      (overlay-put ov 'face face))))

(defun total-review--draw (flags)
  "Highlight pending committed lines according to projected FLAGS."
  (total-review--cancel-refresh-timer)
  (total-review--clear-highlights)
  (when total-review-mode
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (let ((face (total-review--pending-face)) start)
          (dotimes (i (length flags))
            (let* ((pending (= (aref flags i) ?0))
                   (empty (eolp)))
              (when (and start (or empty (not pending)))
                (total-review--highlight start (point) face)
                (setq start nil))
              (when pending
                (if empty
                    (total-review--highlight (point) (1+ (point)) face t)
                  (unless start (setq start (point)))))
              (forward-line 1)))
          (when start (total-review--highlight start (point-max) face)))))))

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
                (if (overlay-get ov 'total-review-empty)
                    (overlay-put ov 'before-string (propertize " " 'face face))
                  (overlay-put ov 'face face))))))))))

(add-hook 'enable-theme-functions #'total-review--refresh-pending-faces)
(add-hook 'disable-theme-functions #'total-review--refresh-pending-faces)

(defun total-review--idle-refresh (buffer)
  "Silently refresh highlighting in BUFFER after edits."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (total-review--cancel-refresh-timer)
      (when total-review-mode
        (condition-case err
            (let ((inhibit-message t)
                  (message-log-max nil))
              (total-review--draw (plist-get (total-review--sync) :working)))
          (error (total-review--clear-highlights)
                 (message "Total Review idle refresh failed: %s"
                          (error-message-string err))))))))

(defun total-review--after-edit (&rest _)
  "Schedule a highlight refresh for a file reviewed against Git.
Keep the existing overlays until the refresh runs."
  (when (and total-review-mode buffer-file-name
             (not total-review--refresh-timer))
    (setq total-review--refresh-timer
          (run-with-idle-timer 0.3 nil #'total-review--idle-refresh
                               (current-buffer)))))

(defun total-review--after-save ()
  "Refresh the current review buffer after saving."
  (condition-case err
      (total-review-refresh)
    (error (total-review--clear-highlights)
           (message "Total Review refresh failed: %s"
                    (error-message-string err)))))

;;;###autoload
(define-minor-mode total-review-mode
  "Highlight unreviewed source lines in this file buffer.
Overlays follow edits and are rebuilt on save, refresh, or after
0.3 seconds of idle time."
  :lighter " Review"
  (if total-review-mode
      (condition-case err
          (progn
            (total-review-refresh)
            (unless total-review--automatic-mode
              (setq total-review--wanted t))
            (add-hook 'after-change-functions #'total-review--after-edit nil t)
            (add-hook 'after-revert-hook #'total-review--after-save nil t)
            (add-hook 'after-save-hook #'total-review--after-save nil t)
            (add-hook 'kill-buffer-hook #'total-review--cancel-refresh-timer nil t)
            (add-hook 'change-major-mode-hook #'total-review--cancel-refresh-timer nil t))
        (error
         (setq total-review-mode nil)
         (signal (car err) (cdr err))))
    (remove-hook 'after-change-functions #'total-review--after-edit t)
    (remove-hook 'after-revert-hook #'total-review--after-save t)
    (remove-hook 'after-save-hook #'total-review--after-save t)
    (remove-hook 'kill-buffer-hook #'total-review--cancel-refresh-timer t)
    (remove-hook 'change-major-mode-hook #'total-review--cancel-refresh-timer t)
    (total-review--cancel-refresh-timer)
    (unless total-review--switching-profile
      (setq total-review--wanted nil))
    (total-review--clear-highlights)))

(defun total-review--turn-on ()
  "Enable highlighting if the active profile tracks this committed file."
  (when (and buffer-file-name
             (file-exists-p (total-review--db-filepath)))
    (let ((info (total-review--git-info buffer-file-name)))
      (when (and info (total-review--tracked-p
                       (plist-get info :root) (plist-get info :relative-filepath)))
        (let ((total-review--automatic-mode t))
          (total-review-mode 1))))))

;;;###autoload
(define-globalized-minor-mode global-total-review-mode
  total-review-mode total-review--turn-on
  :group 'total-review)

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

(defun total-review--reset-buffer (buffer)
  "Clear review state and disable highlighting in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when total-review-mode (total-review-mode -1))
      (total-review--cancel-refresh-timer)
      (setq total-review--wanted nil)
      (total-review--clear-highlights))))


(defun total-review--visiting-buffers (filepath)
  "Return buffers with the same review filepath as FILEPATH.
A buffer visiting a different filename can have separate review marks,
even if both filenames refer to the same file on disk."
  (cl-loop for buffer in (buffer-list)
           when (with-current-buffer buffer
                  (and buffer-file-name
                       (not (file-remote-p buffer-file-name))
                       (equal filepath (total-review--source-filepath buffer-file-name))))
           collect buffer))

(defun total-review--update-visitors (filepath &optional reset)
  "Refresh buffers visiting FILEPATH, or disable them after a RESET."
  (dolist (buffer (total-review--visiting-buffers filepath))
    (with-current-buffer buffer
      (cond (reset (total-review--reset-buffer buffer))
            (total-review-mode (total-review--after-save))
            ((or global-total-review-mode total-review--wanted)
             (total-review--turn-on))))))

;;; Tracking
;; Tracking is explicit, including when global mode is on.  --track-info
;; creates a zeroed row from the committed line count.  Bulk commands
;; apply the same operation to a selection.  Untracking erases history.

(defun total-review--track-info (info)
  "Track the committed file identified by INFO, returning t if newly added."
  (let ((root (plist-get info :root))
        (relative-filepath (plist-get info :relative-filepath))
        (blob (plist-get info :blob)))
    (unless (total-review--tracked-p root relative-filepath)
      (let ((buf (total-review--git-blob-buffer root blob)))
        (unwind-protect
            (let ((flags (with-current-buffer buf
                           (make-string (total-review--line-count) ?0))))
              (when (total-review--with-profile-db
                     (lambda (db)
                       (total-review--db-track db root relative-filepath blob flags)) t)
                (total-review--update-visitors (plist-get info :filepath))
                t))
          (kill-buffer buf))))))

;;;###autoload
(defun total-review-track ()
  "Track the current committed file in the active profile."
  (interactive)
  (if (total-review--track-info (total-review--git-attributes))
      (message "Total Review: tracking %s" buffer-file-name)
    (message "Total Review: already tracking %s" buffer-file-name)))

;;;###autoload
(defun total-review-untrack ()
  "Stop tracking the current file and erase its history after confirmation."
  (interactive)
  (unless (and buffer-file-name (not (file-remote-p buffer-file-name)))
    (user-error "No local file"))
  (let* ((filepath (total-review--source-filepath buffer-file-name))
         (root (total-review--require-root filepath))
         (relative-filepath (file-relative-name filepath root)))
    (unless (total-review--tracked-p root relative-filepath) (user-error "File is not tracked"))
    (total-review--confirm-reset (list (cons root filepath)) t)))

(defun total-review--dired-filepaths ()
  "Collect local files from the Dired selection."
  (require 'dired)
  (unless (derived-mode-p 'dired-mode) (user-error "Run this command in Dired"))
  (cl-loop for filepath in (delete-dups (dired-get-marked-files))
           unless (total-review--source-exclusion filepath)
           collect (total-review--source-filepath filepath)))

;;;###autoload
(defun total-review-track-dired ()
  "Track eligible Dired files in their respective repositories."
  (interactive)
  (let ((added 0))
    (dolist (filepath (total-review--dired-filepaths))
      (let ((info (total-review--committed-info filepath)))
        (when (and info (total-review--track-info info)) (cl-incf added))))
    (message "Total Review: added %d file(s)" added)))

(defun total-review--dired-entries ()
  "Return tracked (ROOT . FILEPATH) pairs in this Dired selection."
  (cl-loop for filepath in (total-review--dired-filepaths)
           for root = (total-review--git-root (file-name-directory filepath))
           when (and root (total-review--tracked-p root (file-relative-name filepath root)))
           collect (cons root filepath)))

;;;###autoload
(defun total-review-untrack-dired ()
  "Untrack selected Dired files and erase their history after confirmation."
  (interactive)
  (total-review--confirm-reset (total-review--dired-entries) t))

;;; Project selection
;; Git supplies the filenames, including nonignored untracked files so
;; the skipped-files report can explain their exclusion.  Only explicitly
;; requested project tracking adds eligible files to this profile.

(defcustom total-review-binary-extensions
  '("png" "jpg" "jpeg" "gif" "webp" "ico" "bmp" "tif" "tiff"
    "pdf" "zip" "gz" "xz" "zst" "7z" "so" "o" "a"
    "elc" "eln" "exe" "dll" "dylib" "pyc" "class"
    "mp3" "wav" "ogg" "flac" "mp4" "mov" "sqlite")
  "Common binary extensions excluded from automatic project tracking."
  :type '(repeat string) :group 'total-review)

(defcustom total-review-max-file-size (* 1024 1024)
  "Maximum size in bytes for automatic project tracking."
  :type 'integer :group 'total-review)

(defun total-review--project-file-skip-reason (filepath)
  "Return why FILEPATH is excluded from automatic tracking, or nil if eligible."
  (condition-case err
      (cond
       ((total-review--source-exclusion filepath))
       ((and (file-directory-p total-review-directory)
             (file-in-directory-p filepath total-review-directory))
        "inside the Total Review database")
       (t
        (let ((size (file-attribute-size (file-attributes filepath))))
          (cond
           ((> size total-review-max-file-size) "exceeds project size limit")
           ((member (downcase (or (file-name-extension filepath) ""))
                    total-review-binary-extensions)
            "binary file extension")
           ((with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally filepath nil 0 (min size 8192))
              (goto-char (point-min))
              (search-forward (string 0) nil t))
            "NUL byte in first 8 KiB")
           (t nil)))))
    (error (format "cannot inspect file: %s" (error-message-string err)))))

(defun total-review--project-selection (root)
  "Return (ELIGIBLE . SKIPPED) for ROOT.  ELIGIBLE contains committed info."
  (let ((output (total-review--git-output
                 "-C" root "ls-files" "-z" "--cached" "--others" "--exclude-standard"))
        eligible skipped)
    (unless output (user-error "Git could not list project files"))
    (dolist (relative-filepath (delete-dups (split-string output "\0" t)))
      (let* ((filepath (expand-file-name (concat "./" relative-filepath) root))
             (reason (total-review--project-file-skip-reason filepath))
             (info (unless reason
                     (total-review--committed-info
                      (total-review--source-filepath filepath)))))
        (if (and (equal filepath (plist-get info :filepath))
                 (equal root (plist-get info :root)))
            (push info eligible)
          (push (cons filepath (or reason "not a regular file committed at this path")) skipped))))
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
    (princ "\nGit-ignored untracked files are omitted.\n")))

;;;###autoload
(defun total-review-list-skipped-project-files ()
  "List files filtered out by automatic tracking in the current project.
Does not change review state.  Files excluded by the project backend
itself (such as Git-ignored files) are not included."
  (interactive)
  (let* ((root (total-review--require-root))
         (skipped (cdr (total-review--project-selection root))))
    (if skipped
        (total-review--show-skipped-project-files
         root skipped)
      (message "Total Review: no files skipped by the project filter"))))

;;;###autoload
(defun total-review-track-project ()
  "Track eligible files in the current project, using Git.
Project exclusions are respected.  Confirm the selection before adding.
Show the skipped file names and reasons in a separate buffer."
  (interactive)
  (let* ((root (total-review--require-root))
         (selection (total-review--project-selection root))
         (eligible (car selection))
         (excluded (cdr selection))
         (skipped (length excluded))
         (added 0)
         (existing 0))
    (when (and eligible
               (y-or-n-p
                (format "Track %d eligible file(s) in %s? (%d skipped) "
                        (length eligible) root skipped)))
      (dolist (info eligible)
        (if (total-review--track-info info)
            (cl-incf added)
          (cl-incf existing)))
      (message "Total Review: %d added, %d already tracked, %d excluded"
               added existing skipped))
    (unless eligible
      (message "Total Review: no eligible files (%d excluded)" skipped))
    (when excluded
      (total-review--show-skipped-project-files root excluded))))


;;; Forgetting and untracking
;; Resetting a file replaces its history with zeroes for the current
;; commit.  Untracking removes all rows.  Missing paths are retained until
;; explicitly forgotten, at which point there is no baseline to retain.

(defun total-review--read-forget-filepaths ()
  "Read one or more paths with saved state in the current review scope."
  (let* ((root (total-review--require-root))
         (candidates (mapcar (lambda (filepath)
                               (cons (file-relative-name filepath root) filepath))
                             (total-review--db-filepaths root))))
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
             (filepaths (mapcar (lambda (name) (cdr (assoc name candidates))) names)))
        (unless filepaths (user-error "No files selected"))
        (delete-dups filepaths)))))

(defun total-review--confirmed-missing-p (filepath)
  "Return non-nil if local FILEPATH is absent under an accessible directory.
Walk upward through missing parent directories.  Do not treat an existing
but inaccessible directory, or a dangling symbolic link, as absent."
  (when (not (file-remote-p filepath))
    (let ((candidate (directory-file-name filepath))
          parent done missing)
      (while (not done)
        (setq parent (file-name-directory candidate))
        (cond
         ((file-attributes candidate)
          (setq done t))
         ((or (not parent) (equal candidate (directory-file-name parent)))
          (setq done t))
         ((file-accessible-directory-p parent)
          ;; A directory listing also distinguishes an absent entry from a
          ;; present entry whose attributes cannot be read.
          (setq missing (not (member (file-name-nondirectory candidate)
                                     (directory-files parent nil nil t)))
                done t))
         ((file-attributes (directory-file-name parent))
          (setq done t))
         (t (setq candidate (directory-file-name parent)))))
      missing)))

(defun total-review--confirm-reset (entries &optional untrack)
  "Confirm once before resetting (ROOT . FILEPATH) pairs in ENTRIES.
UNTRACK removes all rows.  Missing files also lose their tracking."
  (let ((profile total-review-profile))
    (if (null entries)
        (message "Total Review: no matching tracked files")
      (when (yes-or-no-p
             (format "%s for %s in %s? "
                     (if untrack "Untrack and erase ALL review history"
                       "Reset ALL review history (absent paths will be untracked)")
                     (if (cdr entries) (format "%d files" (length entries))
                       (abbreviate-file-name (cdar entries)))
                     profile))
        (unless (equal profile total-review-profile) (user-error "Profile changed"))
        (dolist (entry entries)
          (let* ((root (car entry)) (filepath (cdr entry))
                 (relative-filepath (file-relative-name filepath root))
                 (info (unless untrack (total-review--git-info filepath)))
                 (blob (plist-get info :blob)))
            (when (and info
                       (not (and (equal root (plist-get info :root))
                                 (equal filepath (plist-get info :filepath)))))
              (user-error "File now resolves to a different path: %s" filepath))
            (total-review--with-profile-db
             (lambda (db)
               (when (total-review--db-tracked-p db root relative-filepath)
                 (if (not blob)
                     (total-review--db-remove db root relative-filepath)
                   (let ((buf (total-review--git-blob-buffer root blob)))
                     (unwind-protect
                         (total-review--db-reset
                          db root relative-filepath blob
                          (with-current-buffer buf
                            (make-string (total-review--line-count) ?0)))
                       (kill-buffer buf)))))))
            (total-review--update-visitors filepath (not blob))))
        t))))

;;;###autoload
(defun total-review-forget (&optional filepaths)
  "Reset history for tracked FILEPATHS.  With a prefix use the current file.
Absent paths are untracked.  Source files are never changed."
  (interactive (list (unless current-prefix-arg (total-review--read-forget-filepaths))))
  (let* ((root (total-review--require-root))
         (known (total-review--db-filepaths root))
         (selection (delete-dups (copy-sequence (or filepaths (list (total-review--current-filepath)))))))
    (dolist (filepath selection)
      (unless (member filepath known) (user-error "File is not tracked: %s" filepath)))
    (total-review--confirm-reset (mapcar (lambda (p) (cons root p)) selection))))

;;;###autoload
(defun total-review-forget-dired ()
  "Reset review history of tracked files selected in Dired."
  (interactive)
  (total-review--confirm-reset (total-review--dired-entries)))

;;;###autoload
(defun total-review-forget-missing-files ()
  "Remove history and tracking for confirmed missing paths in this Git root."
  (interactive)
  (let ((root (total-review--require-root)))
    (total-review--confirm-reset
     (cl-loop for filepath in (total-review--db-filepaths root)
              when (total-review--confirmed-missing-p filepath) collect (cons root filepath))
     t)))

;;;###autoload
(defun total-review-forget-project ()
  "After confirmation delete every review record in the current Git root."
  (interactive)
  (let* ((root (total-review--require-root))
         (filepaths (total-review--db-filepaths root)))
    (when (and filepaths (yes-or-no-p
                          (format "Delete ALL tracking and history for %s in %s? "
                                  root total-review-profile)))
      (total-review--with-profile-db (lambda (db) (total-review--db-remove db root)))
      (dolist (filepath filepaths) (total-review--update-visitors filepath t))
      t)))

;;; Marking
;; Both public commands share --set-lines.  Always diff the current text
;; before marking.  The idle timer may not yet have repainted the buffer.
;; A region ending at the next line's beginning excludes that next line.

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
      (let ((line (total-review--current-line-index)))
        (cons line line)))))

(defun total-review--set-lines (value)
  "Set current or selected reviewable lines to VALUE (?1 or ?0).
Skip changed Git lines, which have no corresponding committed review bits.
If the selection has no reviewable lines, do nothing silently."
  (let* ((result (total-review--sync))
         (working (copy-sequence (plist-get result :working)))
         (baseline (copy-sequence (plist-get result :baseline)))
         (mapping (plist-get result :mapping))
         (range (unless (zerop (length working))
                  (total-review--line-range (length working))))
         (reviewable 0))
    (when range
      (cl-loop for i from (car range) to (cdr range)
               for baseline-index = (aref mapping i)
               when baseline-index
               do (progn
                    (aset baseline baseline-index value)
                    (aset working i value)
                    (cl-incf reviewable))))
    (when (> reviewable 0)
      (total-review--save-flags (plist-get result :info) baseline))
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

;;; Manual recovery
;; --recover-flags proposes additional marks from similar versions of
;; this path, regardless of ancestry.  Confirm the proposal before writing
;; and recheck the state in case it changed while reading the answer.

(defun total-review--recover-flags (root blob versions baseline threshold)
  "Combine BASELINE with reviewed lines from similar VERSIONS of BLOB.
Read the historical blobs from Git repository ROOT. Return a list of the
combined flags and the number of similar historical versions. Missing
historical blobs are skipped. BASELINE and VERSIONS are not modified.
THRESHOLD is the minimum similarity percentage."
  (let ((committed (total-review--git-blob-buffer root blob))
        (recovered (copy-sequence baseline))
        (similar-versions 0))
    (unwind-protect
        (with-current-buffer committed
          (let ((new-count (total-review--line-count)))
            (unless (= (length baseline) new-count)
              (error "Stored Git review bits disagree with their baseline"))
            (dolist (version versions)
              (unless (equal blob (car version))
                (let ((old-buffer
                       (condition-case nil
                           (total-review--git-blob-buffer root (car version))
                         (total-review-missing-blob nil)))
                      (old-flags (cdr version)))
                  (when old-buffer
                    (unwind-protect
                        (let ((old-count (with-current-buffer old-buffer
                                           (total-review--line-count))))
                          (unless (= (length old-flags) old-count)
                            (error "Stored Git review bits disagree with their baseline"))
                          (let* ((mapping (total-review--line-map
                                           old-count new-count
                                           (total-review--changed-hunks old-buffer committed)))
                                 (unchanged (cl-count-if #'identity mapping)))
                            ;; Compare percentages without rounding or dividing by zero.
                            (when (>= (* 100 unchanged)
                                      (* threshold (max old-count new-count)))
                              (cl-incf similar-versions)
                              (dotimes (i new-count)
                                (let ((old-index (aref mapping i)))
                                  (when (and old-index (= (aref old-flags old-index) ?1))
                                    (aset recovered i ?1)))))))
                      (kill-buffer old-buffer))))))))
      (kill-buffer committed))
    (list recovered similar-versions)))

;;;###autoload
(cl-defun total-review-recover (&optional (threshold total-review-recover-similarity-threshold))
  "Recover reviewed lines from similar historical Git blobs of this file.
Combine reviewed flags from unchanged lines without removing existing marks.
Only the current committed blob in the active profile is updated. This can
restore intentionally removed marks. With a prefix argument, prompt for
THRESHOLD (0-100) instead of using `total-review-recover-similarity-threshold'."
  (interactive (list (if current-prefix-arg
                         (read-number "Required similarity (0-100): "
                                      total-review-recover-similarity-threshold)
                       total-review-recover-similarity-threshold)))
  (unless (and (numberp threshold) (<= 0 threshold 100))
    (user-error "Total Review recovery similarity must be between 0 and 100"))
  (let* ((info (total-review--git-attributes))
         (root (plist-get info :root))
         (relative-filepath (plist-get info :relative-filepath))
         (blob (plist-get info :blob))
         (db-filepath (total-review--db-filepath)))
    (total-review--require-tracked info)
    (let* ((read-versions (lambda (db) (total-review--db-versions db root relative-filepath)))
           (versions (total-review--with-profile-db read-versions))
           (committed (total-review--git-blob-buffer root blob))
           (baseline
            (unwind-protect
                (or (cdr (assoc blob versions))
                    (total-review--with-profile-db
                     (lambda (db) (total-review--inherit db info committed))))
              (kill-buffer committed)))
           (result (total-review--recover-flags root blob versions baseline threshold))
           (recovered (car result))
           (added (- (cl-count ?1 recovered) (cl-count ?1 baseline))))
      (if (zerop added)
          (message "Total Review: no additional reviewed lines to recover")
        (when (yes-or-no-p
               (format "Recover %d line(s) from %d similar version(s)? " added (cadr result)))
          (unless (and (equal db-filepath (total-review--db-filepath))
                       (equal info (total-review--git-attributes))
                       (equal versions (total-review--with-profile-db read-versions)))
            (user-error "Review state changed during recovery, please retry"))
          (total-review--save-flags info recovered)
          (total-review-refresh)
          (message "Total Review: recovered %d line(s). %s"
                   added (total-review--format-progress recovered))
          t)))))

;;; File navigation and progress
;; Navigate the working projection.  Count progress on the full committed
;; baseline, even when a pending line is hidden by a local edit.

(defun total-review--jump (index)
  "Jump to zero-based line INDEX in the current source buffer."
  (widen)
  (goto-char (point-min))
  (forward-line index)
  (when (eq (current-buffer) (window-buffer)) (recenter)))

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

;;; Project reports and navigation
;; --collect visits tracked paths in one Git root.  --sync-source prefers
;; a live buffer, including unsaved changes.  Unavailable files keep their
;; history.  Project navigation weights files by visible pending lines.

(defun total-review--sync-source (info)
  "Project committed INFO onto the visiting buffer or a temporary copy.
Use the same Git identity for selection and synchronization.  A temporary
buffer needs only the file contents and never pretends to visit a file."
  (let* ((filepath (plist-get info :filepath))
         (buffer (car (total-review--visiting-buffers filepath))))
    (if buffer
        (with-current-buffer buffer
          (let ((result (total-review--sync info)))
            (when total-review-mode
              (total-review--draw (plist-get result :working)))
            result))
      (with-temp-buffer
        (insert-file-contents filepath)
        (total-review--sync info)))))

(defun total-review--collect (root)
  "Collect progress using committed baselines in ROOT.
The review denominator is the full baseline, including committed lines
that are no longer visible in the working buffer.  :navigable counts
pending lines currently present and unchanged in the working buffer."
  (let (errors entries (reviewed 0) (total 0) (navigable 0)
               (changed 0) (hidden 0))
    (dolist (filepath (total-review--db-filepaths root))
      (condition-case err
          (let ((info (total-review--git-info filepath)))
            ;; A checkout can replace a directory with a symlink.  Never
            ;; attribute a different file's marks to the stored filepath.
            (when (and (equal filepath (plist-get info :filepath))
                       (equal root (plist-get info :root)))
              (let* ((progress (total-review--sync-source info))
                     (baseline (plist-get progress :baseline))
                     (working (plist-get progress :working))
                     (mapping (plist-get progress :mapping))
                     (n (length baseline))
                     (r (cl-count ?1 baseline))
                     (visible (cl-count ?0 working))
                     (new (cl-count ?- working))
                     (old-hidden (- n (cl-count-if #'identity mapping))))
                (push (list filepath r (- n r) n visible new old-hidden) entries)
                (cl-incf reviewed r)
                (cl-incf total n)
                (cl-incf navigable visible)
                (cl-incf changed new)
                (cl-incf hidden old-hidden))))
        (error (push (format "%s: %s" filepath (error-message-string err))
                     errors))))
    (list :entries (sort entries (lambda (a b) (string-lessp (car a) (car b))))
          :errors (nreverse errors)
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
  (let* ((root (total-review--require-root))
         (stats (total-review--collect root))
         (pending (plist-get stats :navigable))
         (target (and (> pending 0) (random pending)))
         chosen)
    (when (plist-get stats :errors)
      (message "Total Review: %d tracked file(s) could not be read"
               (length (plist-get stats :errors))))
    (unless target
      (user-error "No reviewable pending lines in this project (%d pending in baselines)" (plist-get stats :pending)))
    (dolist (entry (plist-get stats :entries))
      (when (and (not chosen) (< target (nth 4 entry)))
        (setq chosen (cons (car entry) target)))
      (unless chosen (setq target (- target (nth 4 entry)))))
    (let* ((filepath (car chosen))
           (info (or (total-review--git-info filepath)
                     (user-error "Selected file is no longer available")))
           (progress (total-review--sync-source info))
           (index (total-review--pending-index
                   (plist-get progress :working) (cdr chosen))))
      (find-file filepath)
      (unless total-review-mode (total-review-mode 1))
      (total-review--jump index)
      (message "Total Review: unreviewed line %d of %s"
               (1+ index) (abbreviate-file-name filepath)))))

;;;###autoload
(defun total-review-report ()
  "Show a report for the current Git repository.
Count committed lines even when visiting buffers have unsaved edits."
  (interactive)
  (let* ((root (total-review--require-root))
         (stats (total-review--collect root))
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
         (out (get-buffer-create "*Total Review Report*")))
    (with-current-buffer out
      (let ((inhibit-read-only t))
        (erase-buffer)
        (setq default-directory root)
        (insert (format "Total Review — %s profile\n"
                        total-review-profile))
        (insert (format "Scope: %s\nDatabase: %s\n\n"
                        root (total-review--db-filepath)))
        (insert (format "Tracked files: %d\n" (length entries)))
        (insert (total-review--format-progress-counts reviewed total) "\n")
        (when (or (> (or (plist-get stats :working-changed) 0) 0)
                  (> (or (plist-get stats :baseline-hidden) 0) 0))
          (insert (format "Uncommitted changes: %d insertions, %d deletions\n"
                          (or (plist-get stats :working-changed) 0)
                          (or (plist-get stats :baseline-hidden) 0))))
        (insert "\n")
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
          (pcase-let ((`(,filepath ,r ,p ,n) entry))
            (insert (format row-format r p n))
            (insert-text-button
             (file-relative-name filepath root)
             'follow-link t
             'total-review-file filepath
             'action (lambda (button)
                       (find-file (button-get button 'total-review-file))))
            (insert "\n")))
        (insert (make-string 65 ?-) "\n")
        (insert (format row-format reviewed pending total) "Totals\n")
        (goto-char (point-min))
        (special-mode)))
    (pop-to-buffer out)))

;;; Profiles
;; Each profile owns a separate SQLite file.  A switch preserves the
;; user's manual mode preference, but can only enable tracked files in
;; the destination profile.  Forgetting a profile also clears that intent.

(defun total-review--known-profiles ()
  "Return names of existing profiles, always including default."
  (delete-dups (cons "default" (total-review--existing-profiles))))

(defun total-review--refresh-open-buffers ()
  "Reevaluate highlighting in visiting buffers after changing profiles."
  (let ((total-review--switching-profile t))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when total-review-mode (total-review-mode -1))
        (when (and buffer-file-name (or total-review--wanted global-total-review-mode))
          (total-review--turn-on))))))

;;;###autoload
(defun total-review-switch-profile (name)
  "Switch to review profile NAME, updating already open review buffers.
NAME is a string, for example default or first-pass.  New names are
created when tracking the first file.  Each profile maintains its own
database with separate Git roots."
  (interactive
   (list (completing-read "Total Review profile (default or name): "
                          (total-review--known-profiles) nil nil nil nil
                          total-review-profile)))
  (total-review--db-filepath name)
  (setq total-review-profile name)
  (total-review--refresh-open-buffers)
  (message "Total Review profile: %s" total-review-profile))

(defun total-review--existing-profiles ()
  "Return profile names with SQLite files on disk."
  (when (file-directory-p total-review-directory)
    (mapcar (lambda (db-filepath) (file-name-base db-filepath))
            (cl-remove-if-not
             (lambda (db-filepath) (file-regular-p db-filepath))
             (directory-files total-review-directory t
                              "\\`[[:alnum:]][[:alnum:]_.-]*\\.sqlite\\'")))))

;;;###autoload
(defun total-review-forget-profile (name)
  "Delete the database file for profile NAME after confirmation.
Select an existing profile, including default, with minibuffer completion.
If the database file is a symbolic link, delete the link and leave its
target database intact.  If NAME is the active profile, leave it selected
but clear open-buffer highlighting and pending refresh timers."
  (interactive
   (let ((profiles (total-review--existing-profiles)))
     (unless profiles (user-error "Total Review: no saved profiles"))
     (list (completing-read "Forget Total Review profile: " profiles
                            nil t nil nil
                            (and (member total-review-profile profiles)
                                 total-review-profile)))))
  (let ((db-filepath (total-review--db-filepath name))
        (active (equal name total-review-profile)))
    (if (not (file-regular-p db-filepath))
        (progn (message "Total Review: no saved database for profile %s" name)
               nil)
      (when (yes-or-no-p
             (format "Delete Total Review profile file for %s? "
                     name))
        (delete-file db-filepath)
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
