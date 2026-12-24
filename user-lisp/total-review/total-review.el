;;; total-review.el --- Total Reviews instead of total rewrites -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1"))
;; Version: 1.4.4

;;; Commentary:

;; I used to rewrite projects just to get reacquainted with them.
;; Now I do total reviews instead of total rewrites.
;;
;; To start, track files with `total-review-track-project' or
;; `total-review-track-file'.
;;
;; Enable `total-review-mode' to highlight unreviewed lines. Use
;; `total-review-mark-reviewed' to mark lines as reviewed.
;;
;; Use `total-review-report' to see review progress.
;;
;; Only files committed to Git can be reviewed. Review progress is
;; stored per blob (a specific version of a file's contents), and only
;; unchanged committed lines can be marked as reviewed.
;;
;; total-review never modifies the files being reviewed. All
;; persistent review data is stored in `total-review-database-file'.
;;
;; Overview of select functions (minus their total-review- prefix):
;;
;; mode - Highlight lines that have not been marked as reviewed
;; mark-reviewed - Mark a line as reviewed
;; mark-unreviewed - Mark a line as needing review
;; transfer-history - Transfer reviewed lines from similar historical Git versions
;; track-file - Track review progress of the file
;; track-project - Track all files in the project
;; untrack-file - Erase the file’s review data and stop tracking it
;; report - See a report of tracked files and their reviewed lines
;; random-project - Go to a random unreviewed line in the project
;; reset-file - Reset review history for selected files, keep tracking
;; reset-project - Reset all review data for the project, keep tracking
;; *-dired - dired functions apply to files marked in dired

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'crm)
(require 'dired)
(require 'sqlite)
(require 'subr-x)
(require 'button)

;;; Naming conventions

;; Projects and files
;;
;; Files are represented 2 ways with variables. The relative path
;; makes sense together with a root. The absolute filename stands on
;; its own.
;;
;; root
;;   String containing the absolute directory name of a Git working
;;   tree, including the trailing slash.
;;   Example: "/home/devin/projects/riftlike/"
;;
;; relative-path
;;   String containing a path relative to root, without a leading slash.
;;   Example: "src/player.gd"
;;
;; filename
;;   String containing an absolute file name.
;;   Example: "/home/devin/projects/riftlike/src/player.gd"
;;   (total-review--filename root relative-path) returns this string
;;   for the two examples above.
;;
;; directory
;;   String containing an absolute directory path.  It may end
;;   with a slash.
;;   Example: "/home/devin/projects/riftlike/src"
;;
;; Git and text
;;
;; revision
;;   String identifying a Git revision by name or object ID.
;;   Examples: "HEAD", "main", "HEAD^"
;;
;; commit-id
;;   String containing a full Git commit object ID.
;;
;; blob-id
;;   String containing the full Git object ID of committed file
;;   contents.  Two files with identical contents share a blob ID.
;;
;; content
;;   String containing the text of a file, buffer or blob.
;;
;; Database
;;
;; db
;;   An open SQLite connection object, or nil if none is open.
;;
;; db-filename
;;   String containing the absolute file name of a SQLite database.
;;
;; row
;;   List of values in one SQLite result row, in query column order.
;;
;; Review data
;;
;; reviewed
;;   Bool-vector with one bit per committed line.  A set bit means
;;   the line has been reviewed.  An absent review is nil, distinct
;;   from a vector with every bit clear.
;;
;; packed-reviewed
;;   Unibyte string containing the serialized review bits.
;;
;; line
;;   One-based line number.  The first line is line 1.
;;
;; index
;;   Zero-based offset in a sequence.  Line 1 has its bit at index 0.
;;
;; line-map
;;   Vector of old line numbers indexed by new line number minus one.
;;   A nil entry means the line is new or changed.
;;   Example: [1 nil 2] maps new line 3 to old line 2.
;;
;; view
;;   List of (ROOT RELATIVE-PATH BLOB-ID REVIEWED LINE-MAP).
;;   The review describes the committed file.  The map relates
;;   buffer lines to lines in that version.
;;
;; report-row
;;   Vector of [REVIEWED-COUNT PENDING-COUNT LINE-COUNT PERCENT
;;   RELATIVE-PATH].  The counts are integers and percent is a float.
;;
;; Emacs
;;
;; buffer
;;   An Emacs buffer object, or nil if no buffer was found.
;;
;; beg, end, pos
;;   Positions between characters in an Emacs buffer.
;;
;; overlay
;;   An Emacs overlay object.
;;
;; Qualifiers
;;
;; A prefix narrows the meaning of a name without changing its type.
;; For example, temp-directory is a directory, parent-commit-id is
;; a commit ID, and old-content and working-content are both text.
;;
;; A plural name denotes a collection.  For example, relative-paths
;; is a list of strings and report-rows is a list of vectors.
;;
;; A name ending in -count denotes an integer.  For example,
;; reviewed-count is the number of set bits in reviewed.

(defgroup total-review nil
  "Review committed lines in Git projects."
  :group 'tools)

(defcustom total-review-database-file
  (locate-user-emacs-file "total-review/reviews.sqlite")
  "Absolute filename of the review database."
  :type 'file)

(defcustom total-review-excluded-patterns
  '("\\.min\\.\\(css\\|js\\)\\'" "\\(?:^\\|/\\)vendor/")
  "Regular expressions matching paths to skip during bulk tracking.

An explicit `total-review-track-file' bypasses this list.

Binary files are always excluded, and there is no need to use these
patterns as the sole exclusion mechanism. So don't write patterns to
match *.so files, or *.pyc files."
  :type '(repeat regexp))

(defcustom total-review-binary-extensions
  '("png" "jpg" "jpeg" "gif" "webp" "ico" "bmp" "tif" "tiff"
    "pdf" "zip" "gz" "xz" "zst" "7z"
    "so" "o" "a" "elc" "eln" "exe" "dll" "dylib" "pyc" "class"
    "mp3" "wav" "ogg" "flac" "mp4" "mov" "woff" "woff2" "ttf" "sqlite")
  "Extensions that identify binary files, even during single-file tracking.

List extensions without the leading dot.  Matching ignores case.
Files that pass this check are still inspected to confirm they
contain text."
  :type '(repeat string))

(defcustom total-review-max-file-size (* 1024 1024)
  "Largest committed file in bytes to include in bulk tracking.

To include a larger text file, select it with `total-review-track-file'."
  :type 'natnum)

(defcustom total-review-unreviewed-face nil
  "Face for unreviewed lines.

With nil, derive an underline from the default background color."
  :type '(choice (const :tag "Automatic" nil) face))

(defface total-review-auto-unreviewed '((t (:underline t)))
  "Underline calculated from the current theme.")

;;; Storage

(defvar total-review--db nil)
(defvar total-review--db-filename nil)

(defun total-review--db ()
  "Return the open SQLite database connection, opening it if needed.

Maintain a single cached connection to `total-review-database-file'.
If the database is not open yet, or if `total-review-database-file'
has changed, open the new file and ensure the `reviews' table exists."
  (unless (sqlite-available-p) (user-error "Emacs requires SQLite support"))
  (unless (and total-review--db
               (equal total-review--db-filename total-review-database-file))
    (when total-review--db
      (sqlite-close total-review--db)
      (setq total-review--db nil))
    (make-directory (file-name-directory total-review-database-file) t)
    (setq total-review--db (sqlite-open total-review-database-file)
          total-review--db-filename total-review-database-file)
    (sqlite-execute
     total-review--db
     "CREATE TABLE IF NOT EXISTS reviews (
        root TEXT, path TEXT, blob_id TEXT, line_count INTEGER, reviewed BLOB,
        PRIMARY KEY(root, path, blob_id))"))
  total-review--db)

(defun total-review--relative-paths (root)
  "Return all tracked relative paths in ROOT, including missing ones.

A file stays tracked in the database even if it is deleted or absent
on another branch, so this list can include paths that do not exist
in the current working tree."
  (mapcar #'car (sqlite-select (total-review--db)
                               "SELECT DISTINCT path FROM reviews WHERE root=?"
                               (list root))))

(defun total-review--tracked-p (root relative-path)
  "Return non-nil if RELATIVE-PATH in ROOT is tracked in the database.

A file counts as tracked as long as at least one version of it is
stored, even if none of its lines are marked reviewed."
  (sqlite-select (total-review--db)
                 "SELECT 1 FROM reviews WHERE root=? AND path=? LIMIT 1"
                 (list root relative-path)))

(defun total-review--pack-reviewed (reviewed)
  "Pack the bool-vector REVIEWED into a unibyte string for SQLite storage."
  ;; SQLite stores each review as a raw binary BLOB rather than an Elisp
  ;; bool-vector.  Pack eight lines into each byte (high bit first: line 1
  ;; is the high bit of byte 0, line 8 is the low bit, and line 9 starts
  ;; byte 1).  Any unused trailing bits in the last byte stay clear.
  (let ((packed-reviewed (make-string (ceiling (length reviewed) 8) 0)))
    (dotimes (i (length reviewed))
      (when (aref reviewed i)
        (let ((byte-index (/ i 8))
              (mask (ash 128 (- (% i 8)))))
          (aset packed-reviewed byte-index
                (logior (aref packed-reviewed byte-index) mask)))))
    packed-reviewed))

(defun total-review--unpack-reviewed (packed-reviewed line-count)
  "Unpack LINE-COUNT review bits from PACKED-REVIEWED into a bool-vector."
  ;; Reconstruct the bool-vector from the packed SQLite BLOB.  Because
  ;; bytes always come in multiples of 8 bits, the last byte may have
  ;; clear padding bits that look identical to unreviewed lines.
  ;; LINE-COUNT tells us how many bits actually belong to the file.
  (let ((reviewed (make-bool-vector line-count nil)))
    (dotimes (i line-count)
      (let ((byte (aref packed-reviewed (/ i 8)))
            (mask (ash 128 (- (% i 8)))))
        (aset reviewed i (> (logand byte mask) 0))))
    reviewed))

(defun total-review--db-put (root relative-path blob-id reviewed)
  "Save and return REVIEWED for BLOB-ID at RELATIVE-PATH in ROOT.

Store the line count alongside the packed bit-vector so
`total-review--db-get' knows how many bits to unpack."
  (sqlite-execute (total-review--db)
                  "INSERT OR REPLACE INTO reviews VALUES (?,?,?,?,CAST(? AS BLOB))"
                  (list root relative-path blob-id (length reviewed)
                        (total-review--pack-reviewed reviewed)))
  reviewed)

(defun total-review--db-get (root relative-path blob-id &optional expected-line-count)
  "Return the review bool-vector for BLOB-ID at RELATIVE-PATH in ROOT, or nil.

Look up the stored review for a specific committed version of a file.
When EXPECTED-LINE-COUNT is non-nil, signal an error if the stored
line count disagrees with it."
  (when-let* ((row (car (sqlite-select
                         (total-review--db)
                         "SELECT line_count, reviewed FROM reviews
                          WHERE root=? AND path=? AND blob_id=?"
                         (list root relative-path blob-id)))))
    (let ((line-count (car row))
          (packed-reviewed (cadr row)))
      ;; Because each packed byte holds up to 8 lines, several different
      ;; line counts share the same byte length (e.g., 1 to 8 lines all
      ;; take 1 byte).  Verify both the byte length and, when the caller
      ;; knows the blob's length, the exact line count to catch corruption.
      (unless (and (natnump line-count) (stringp packed-reviewed)
                   (= (length packed-reviewed) (ceiling line-count 8))
                   (or (null expected-line-count) (= line-count expected-line-count)))
        (error "Inconsistent review data for %s at %s" relative-path blob-id))
      (total-review--unpack-reviewed packed-reviewed line-count))))

;;; Committed files

(defun total-review--git (directory &rest args)
  "Run Git with ARGS in DIRECTORY and return its output as UTF-8 text.

Pass `--literal-pathspecs' so special characters in file paths (such
as globs or leading colons) are matched literally.  Signal an error
if Git exits with a non-zero status."
  (let ((default-directory directory)
        (coding-system-for-read 'utf-8-unix)
        (coding-system-for-write 'utf-8-unix))
    (with-temp-buffer
      (unless (equal 0 (apply #'process-file "git" nil '(t nil) nil
                              "--literal-pathspecs" args))
        (error "Git %s failed in %s" (car args) directory))
      (buffer-string))))

(defun total-review--root ()
  "Return the local Git root directory for the current buffer.

The returned directory always ends with a trailing slash.  Signal a
`user-error' for remote (TRAMP) buffers."
  (when (file-remote-p default-directory) (user-error "Local files only"))
  (file-name-as-directory
   (string-remove-suffix "\n" (total-review--git default-directory
                                                 "rev-parse" "--show-toplevel"))))

(defun total-review--filename (root relative-path)
  "Return the absolute filename of RELATIVE-PATH under ROOT."
  ;; Normally `expand-file-name' treats a leading "~" as the user's home
  ;; directory, ignoring ROOT.  Because Git allows files or directories
  ;; literally named "~", prefix with "./" so the path stays under ROOT.
  (expand-file-name (concat "./" relative-path) root))

(defun total-review--tree (root revision &optional relative-path include-sizes)
  "List regular files in ROOT at REVISION as (RELATIVE-PATH BLOB-ID SIZE) lists.

Query Git's committed tree snapshot without touching the working
directory, skipping symlinks and submodules.  When RELATIVE-PATH is
non-nil, restrict the listing to that path.  When INCLUDE-SIZES is
non-nil, populate SIZE with the byte count; otherwise SIZE is nil."
  ;; Git's `ls-tree' normally quotes unusual filenames and separates
  ;; entries with newlines, which breaks if a filename itself contains
  ;; a newline.  Using `-z' separates entries with NUL bytes and emits
  ;; raw filenames, with a single tab separating metadata from the path.
  (let* ((flags (if include-sizes "-rzl" "-rz"))
         (path-args (when relative-path (list relative-path)))
         (output (apply #'total-review--git root "ls-tree" flags revision "--" path-args))
         result)
    (dolist (entry (split-string output "\0" t) (nreverse result))
      (when-let* ((tab (string-search "\t" entry)))
        (cl-destructuring-bind (mode type blob-id &optional size)
            (split-string (substring entry 0 tab))
          (when (and (equal type "blob") (string-prefix-p "100" mode))
            (push (list (substring entry (1+ tab))
                        blob-id
                        (and size (string-to-number size)))
                  result)))))))

(defun total-review--blob-id (root relative-path revision)
  "Return the blob ID for RELATIVE-PATH in ROOT at REVISION, or nil.

Return nil if RELATIVE-PATH is not a regular file at REVISION (for
example, if it was deleted, is a directory, or is a symlink)."
  (cadr (assoc relative-path (total-review--tree root revision relative-path))))

(defun total-review--content (root blob-id)
  "Read BLOB-ID in ROOT as text with LF line endings."
  ;; Emacs decodes CRLF files to LF in buffers, whereas `git cat-file'
  ;; outputs the raw committed bytes.  Normalize CRLF to LF here so
  ;; committed text matches buffer text when diffing.
  (string-replace "\r\n" "\n" (total-review--git root "cat-file" "blob" blob-id)))

(defun total-review--line-count (content)
  "Count lines in CONTENT, including an unterminated last line.

POSIX and Git consider \\n to be a line terminator that comes at the end of a line."
  (+ (cl-count ?\n content)
     (if (or (string-empty-p content) (string-suffix-p "\n" content)) 0 1)))

;;; Line correspondence

(defun total-review--diff-hunks (old-content new-content)
  "Return changed spans between OLD-CONTENT and NEW-CONTENT as a list of hunks.

This function runs `git diff --no-index -U0' on OLD-CONTENT and
NEW-CONTENT, parses its `@@' hunk headers, and converts the hunks
into a list of (OLD-INDEX OLD-COUNT NEW-INDEX NEW-COUNT) entries.

OLD-INDEX and NEW-INDEX are zero-based line offsets where each
changed span begins, and OLD-COUNT and NEW-COUNT are the number of
lines covered by that span on each side.  OLD-CONTENT and
NEW-CONTENT must differ; signal an error if Git fails or finds no
hunks."
  (let* ((coding-system-for-write 'utf-8-unix)
         (coding-system-for-read 'utf-8-unix)
         (temp-directory (make-temp-file "total-review-" t))
         (default-directory temp-directory)
         hunks)
    (unwind-protect
        (with-temp-buffer
          (write-region old-content nil "old" nil 'silent)
          (write-region new-content nil "new" nil 'silent)
          (unless (eq 1 (call-process "git" nil '(t nil) nil "diff"
                                      "--no-index" "--no-color" "--no-ext-diff"
                                      "--no-textconv" "--text" "--inter-hunk-context=0"
                                      "-U0" "--"
                                      "old" "new"))
            (error "Could not compare review versions"))
          (goto-char (point-min))
          (unless (re-search-forward "^@@ " nil t) (error "Missing Git hunk"))
          (beginning-of-line)
          ;; Unified diff hunk headers (with -U0) have the form:
          ;;
          ;;   @@ -OLD-START[,OLD-COUNT] +NEW-START[,NEW-COUNT] @@
          ;;
          ;; "-" is the old file, "+" is the new file, and line numbers
          ;; are 1-based.  An omitted count means 1 (so "-2" is "-2,1").
          ;;
          ;; When COUNT > 0, START is the first line of the changed span,
          ;; so its 0-based index is (1- START).  When COUNT = 0 (pure
          ;; insertion or deletion), there is no span on that side, so
          ;; Git reports START as the 1-based line immediately BEFORE
          ;; the gap (or 0 at the very top of the file).  That number
          ;; equals the count of preceding lines, so START is already the
          ;; 0-based index where the gap begins.
          ;;
          ;; Examples -> (OLD-INDEX OLD-COUNT NEW-INDEX NEW-COUNT):
          ;;   @@ -0,0 +1 @@     -> (0 0 0 1)  insert 1 line at top
          ;;   @@ -1,0 +2,2 @@   -> (1 0 1 2)  insert 2 lines after line 1
          ;;   @@ -1 +0,0 @@     -> (0 1 0 0)  delete line 1
          ;;   @@ -2,2 +1,0 @@   -> (1 2 1 0)  delete lines 2-3
          ;;   @@ -2 +2 @@       -> (1 1 1 1)  replace line 2 with 1 line
          ;;   @@ -5,2 +5,3 @@   -> (4 2 4 3)  replace lines 5-6 with 3 lines
          ;;
          ;; Converting to 0-based offsets here keeps Git's 1-based and
          ;; 0-count quirks out of `total-review--line-map'.
          (while (re-search-forward
                  (rx bol "@@ -" (group (+ digit)) (opt "," (group (+ digit)))
                      " +" (group (+ digit)) (opt "," (group (+ digit))) " @@")
                  nil t)
            (let* ((old-start (string-to-number (match-string 1)))
                   (old-count (string-to-number (or (match-string 2) "1")))
                   (new-start (string-to-number (match-string 3)))
                   (new-count (string-to-number (or (match-string 4) "1")))
                   (old-index (if (zerop old-count) old-start (1- old-start)))
                   (new-index (if (zerop new-count) new-start (1- new-start))))
              (push (list old-index old-count new-index new-count) hunks))))
      (delete-directory temp-directory t))
    (nreverse hunks)))

(defun total-review--line-map (old-content new-content)
  "Return a vector mapping each line of NEW-CONTENT to OLD-CONTENT.

Entry i corresponds to line i+1 of NEW-CONTENT and holds its
unchanged 1-based line number in OLD-CONTENT, or nil if the line
was added or modified.

Examples (where old lines are \"a\", \"b\", \"c\"):
  [1 2 3]         — all three lines are unchanged.
  [1 nil 2 3]     — a new line was inserted between \"a\" and \"b\".
  [2 3]           — \"a\" was deleted; new line 1 was old line 2.
  [1 nil 3]       — \"b\" was edited; \"a\" and \"c\" are unchanged.
  [nil 1 2 3 nil] — lines were added at the start and end.
  []              — NEW-CONTENT is empty."
  (let* ((new-line-count (total-review--line-count new-content))
         (line-map (make-vector new-line-count nil))
         (old-offset 0)
         (new-offset 0))
    ;; Because `git diff -U0' reports only changed lines, every stretch
    ;; of lines outside a hunk is unchanged.  Walk through both files:
    ;; record the matching old line numbers for each unchanged stretch,
    ;; then advance past the hunk (leaving changed or new lines as nil).
    (unless (equal old-content new-content)
      (pcase-dolist (`(,old-index ,old-count ,new-index ,new-count)
                     (total-review--diff-hunks old-content new-content))
        (let ((gap (- old-index old-offset)))
          (unless (= gap (- new-index new-offset))
            (error "Inconsistent Git hunk"))
          (dotimes (i gap)
            (aset line-map (+ new-offset i) (+ old-offset i 1)))
          (cl-incf old-offset (+ gap old-count))
          (cl-incf new-offset (+ gap new-count)))))
    ;; Copy any unchanged lines remaining after the last hunk.
    (dotimes (i (- new-line-count new-offset))
      (aset line-map (+ new-offset i) (+ old-offset i 1)))
    line-map))

;;; Review history

(defun total-review--transfer (old-reviewed line-map reviewed &optional threshold)
  "Merge reviewed bits from OLD-REVIEWED into REVIEWED via LINE-MAP.

Modify REVIEWED in place, setting bits for unchanged lines that were
reviewed in OLD-REVIEWED without clearing existing marks.

When THRESHOLD is non-nil, perform the transfer only if unchanged
lines account for at least THRESHOLD percent of the longer version.
Return non-nil if the version meets THRESHOLD (or if THRESHOLD is
nil), even if no bits in REVIEWED are modified; otherwise return nil."
  ;; When recovering history across heavily edited versions, the two
  ;; files may have very different lengths.  Divide unchanged lines by
  ;; the longer file's length so both large additions and large
  ;; deletions lower the similarity percentage.
  (when (or (null threshold)
            (>= (* 100 (cl-count-if #'identity line-map))
                (* threshold (max (length old-reviewed) (length reviewed)))))
    (dotimes (i (length line-map))
      (when-let* ((line (aref line-map i)))
        (when (aref old-reviewed (1- line)) (aset reviewed i t))))
    t))

(defun total-review--transfer-or-create-new-head-review
    (root relative-path blob-id content &optional preview)
  "Initialize a new HEAD review for RELATIVE-PATH in ROOT from BLOB-ID and CONTENT.

When a tracked file is edited and committed, its new blob has no
stored review yet.  Build a new review bool-vector by inheriting
reviewed lines from the first parent commit that has a stored
review, save it to the database, and return it.  With PREVIEW
non-nil, return the bool-vector without saving it to the database."
  ;; Review data only stores two states per line (reviewed or unreviewed),
  ;; with no record of whether a line was never reviewed or was
  ;; deliberately marked unreviewed.  Because `total-review--transfer' is
  ;; additive (it only sets reviewed bits and never clears them) merging
  ;; multiple versions has a reviewed-line bias: if a line is marked
  ;; reviewed in any one version, that mark wins and overwrites an
  ;; unreviewed state in the others.
  ;;
  ;; Walking further back through history or merging every parent of a
  ;; merge commit would amplify that bias, letting older commits or
  ;; other branches silently resurrect marks the reviewer deliberately
  ;; cleared or reset. Instead, check only HEAD's direct parents in
  ;; Git's parent order and stop at the first parent that has a stored
  ;; review, even if every bit in that review is clear. (Recovering
  ;; from arbitrary older versions is left to the explicit
  ;; `total-review-transfer-history' command.)
  (let* ((reviewed (make-bool-vector (total-review--line-count content) nil))
         ;; `git rev-list --parents -1 HEAD' prints: HEAD PARENT1 PARENT2 ...
         ;; Drop HEAD itself with `cdr' to get only the parent commit IDs.
         (parent-commit-ids
          (cdr (split-string (total-review--git root "rev-list" "--parents" "-1" "HEAD"))))
         (parent-match
          (cl-some (lambda (parent-commit-id)
                     (when-let* ((parent-blob-id
                                  (total-review--blob-id root relative-path parent-commit-id))
                                 (parent-reviewed
                                  (total-review--db-get root relative-path parent-blob-id)))
                       (cons parent-blob-id parent-reviewed)))
                   parent-commit-ids)))
    (when parent-match
      (pcase-let* ((`(,parent-blob-id . ,parent-reviewed) parent-match)
                   (old-content (total-review--content root parent-blob-id)))
        (unless (= (length parent-reviewed) (total-review--line-count old-content))
          (error "Review length disagrees with parent of %s" relative-path))
        (total-review--transfer parent-reviewed
                                (total-review--line-map old-content content)
                                reviewed)))
    (if preview reviewed (total-review--db-put root relative-path blob-id reviewed)))

(defun total-review--head-review (root relative-path blob-id &optional content)
  "Return the review bool-vector for BLOB-ID at RELATIVE-PATH in ROOT.

If a review for BLOB-ID is already in the database, return it.
Otherwise, initialize and save a new review by inheriting unchanged
reviewed lines from HEAD's parent commit.  When CONTENT is non-nil,
use it instead of reading BLOB-ID from Git."
  (or (total-review--db-get root relative-path blob-id
                            (and content (total-review--line-count content)))
      (total-review--transfer-or-create-new-head-review
       root relative-path blob-id (or content (total-review--content root blob-id)))))

(defun total-review--view ()
  "Return a (ROOT RELATIVE-PATH BLOB-ID REVIEWED LINE-MAP) list for this buffer.

Commands need both the file's committed review state and a mapping
from the live buffer's lines back to HEAD so unsaved local edits are
not marked or underlined.  Return nil if the file is untracked or
absent from HEAD.  Signal a `user-error' if the buffer is not
visiting a file."
  ;; Switching branches or committing outside Emacs can change HEAD
  ;; without modifying this buffer.  Re-read HEAD and recompute the
  ;; diff once per command; the resulting view is discarded afterward.
  (unless buffer-file-name (user-error "Visit a tracked file first"))
  (let* ((root (total-review--root))
         (relative-path (file-relative-name buffer-file-name root))
         (blob-id (and (total-review--tracked-p root relative-path)
                       (total-review--blob-id root relative-path "HEAD"))))
    (when blob-id
      (save-restriction
        (widen)
        (let ((content (total-review--content root blob-id)))
          (list root relative-path blob-id
                (total-review--head-review root relative-path blob-id content)
                (total-review--line-map
                 content (buffer-substring-no-properties (point-min) (point-max)))))))))

(defvar total-review-mode)
(defvar global-total-review-mode)

;;;###autoload
(defun total-review-transfer-history (&optional threshold)
  "Merge reviews from similar historical versions of this file into HEAD.

Normally, review progress only carries forward automatically from a
commit's immediate parent.  Use this command after a rebase,
cherry-pick, or branch switch to recover reviewed lines from any
previously reviewed version stored in the database.

Only historical versions where at least THRESHOLD percent of lines
are unchanged qualify (default 80).  With a prefix argument, prompt
for THRESHOLD.  Recovering history is additive and can restore lines
that were manually marked unreviewed."
  (interactive (list (when current-prefix-arg (read-number "Similarity (%): " 80))))
  (setq threshold (or threshold 80))
  (unless (<= 0 threshold 100) (user-error "Expected 0 to 100"))
  (unless buffer-file-name (user-error "Visit a tracked file first"))
  (let* ((root (total-review--root))
         (relative-path (file-relative-name buffer-file-name root))
         (blob-id (or (and (total-review--tracked-p root relative-path)
                           (total-review--blob-id root relative-path "HEAD"))
                      (user-error "No tracked HEAD file")))
         (content (total-review--content root blob-id))
         (saved-reviewed (total-review--db-get root relative-path blob-id
                                               (total-review--line-count content)))
         (reviewed (if saved-reviewed (copy-sequence saved-reviewed)
                     (total-review--transfer-or-create-new-head-review
                      root relative-path blob-id content t)))
         (before-count (bool-vector-count-population reviewed))
         (similar-count 0))
    (dolist (row (sqlite-select (total-review--db)
                                "SELECT blob_id FROM reviews
                                 WHERE root=? AND path=? AND blob_id<>?"
                                (list root relative-path blob-id)))
      (when-let* ((old-content (ignore-errors (total-review--content root (car row)))))
        (when (total-review--transfer
               (total-review--db-get root relative-path (car row)
                                     (total-review--line-count old-content))
               (total-review--line-map old-content content)
               reviewed threshold)
          (cl-incf similar-count))))
    (let ((added-count (- (bool-vector-count-population reviewed) before-count)))
      (cond
       ((zerop added-count) (message "No additional reviewed lines to recover"))
       ((y-or-n-p (format "Recover %d reviewed line(s) from %d similar version(s) of %s? "
                          added-count similar-count relative-path))
        (unless (and (equal blob-id (total-review--blob-id root relative-path "HEAD"))
                     (total-review--tracked-p root relative-path)
                     (equal saved-reviewed (total-review--db-get root relative-path blob-id)))
          (user-error "Review changed during confirmation.  Please try again"))
        (total-review--db-put root relative-path blob-id reviewed)
        (total-review--sync root relative-path)
        (message "Restored %d reviewed lines" added-count))))))

;;; Display and commands

(defun total-review--update-face (&optional _theme)
  "Update `total-review-auto-unreviewed' to contrast with the default background."
  ;; Emacs allows multiple themes to be enabled at once.  Theme hooks
  ;; only pass the theme being toggled, so ignore _THEME and read the
  ;; effective default background color directly.
  (let* ((background (face-background 'default nil t))
         (rgb (and background (color-name-to-rgb background))))
    (set-face-attribute
     'total-review-auto-unreviewed nil :underline
     (if rgb
         (funcall (if (color-dark-p rgb) #'color-lighten-name #'color-darken-name)
                  background 15)
       t))))

(defun total-review--clear ()
  "Remove this package's overlays throughout the buffer."
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'total-review t)))

(defun total-review-refresh ()
  "Read the current review and redraw unreviewed lines."
  (interactive)
  (total-review--draw (total-review--view)))

(defun total-review--draw (view)
  "Highlight unreviewed lines in VIEW and return each group's start position.

Cancel any pending refresh timer and clear existing review overlays
first.  When VIEW is non-nil, place an overlay over each contiguous
run of unchanged unreviewed lines and return a list of their
starting buffer positions in order."
  ;; Contiguous unreviewed lines are grouped into a single overlay so
  ;; navigation commands can jump by group.  An empty line still has a
  ;; newline character; including it in the same overlay keeps the
  ;; visual highlight and region selection aligned.
  (total-review--cancel)
  (total-review--clear)
  (when view
    (pcase-let ((`(,_ ,_ ,_ ,reviewed ,line-map) view)
                (face (or total-review-unreviewed-face 'total-review-auto-unreviewed))
                (starts nil) (beg nil))
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-min))
          ;; One extra iteration closes a group that reaches the end.
          (dotimes (i (1+ (length line-map)))
            (let ((line (and (< i (length line-map)) (aref line-map i))))
              (if (and line (not (aref reviewed (1- line))))
                  (unless beg
                    (setq beg (point))
                    (push beg starts))
                (when beg
                  (let ((overlay (make-overlay beg (point))))
                    (overlay-put overlay 'total-review t)
                    (overlay-put overlay 'face face))
                  (setq beg nil))))
            (forward-line 1))))
      (nreverse starts))))

(defun total-review--percent (reviewed-count line-count)
  "Return the percentage of LINE-COUNT covered by REVIEWED-COUNT."
  ;; Avoid division by zero on empty files; with zero lines remaining,
  ;; the file is considered 100% reviewed.
  (if (zerop line-count) 100.0 (/ (* 100.0 reviewed-count) line-count)))

(defun total-review--show-progress (reviewed)
  "Display review progress for REVIEWED."
  (let* ((line-count (length reviewed))
         (reviewed-count (bool-vector-count-population reviewed)))
    (message "Total Review: %d/%d reviewed (%.1f%%)"
             reviewed-count line-count
             (total-review--percent reviewed-count line-count))))

;;;###autoload
(defun total-review-progress ()
  "Show how much of this file's HEAD version has been reviewed.

Progress is always measured against the committed HEAD version.
Unsaved local edits can hide committed lines in the buffer, but
those lines still count toward the total, matching
`total-review-report'."
  (interactive)
  (total-review--show-progress
   (or (nth 3 (total-review--view))
       (user-error "No tracked HEAD file"))))

(defun total-review--mark (value)
  "Set the committed lines touched by the region or point to VALUE.

Map buffer lines at point (or within the active region) back to HEAD
via the current view, update their bits in the review vector, save to
the database, and refresh all visiting buffers.  Unsaved or modified
lines have no HEAD counterpart and are ignored."
  ;; In Emacs, an active region ends between characters.  When a region
  ;; ends at column 0 of the next line (such as after selecting whole
  ;; lines), stepping back one character excludes that trailing line so
  ;; it is not unintentionally marked.
  (pcase-let* ((view (or (total-review--view) (user-error "No tracked HEAD file")))
               (`(,root ,relative-path ,blob-id ,reviewed ,line-map) view)
               (active (use-region-p))
               (beg (if active (region-beginning) (point)))
               (end (if active (max beg (1- (region-end))) beg)))
    (cl-loop for i from (1- (line-number-at-pos beg t))
             below (min (length line-map) (line-number-at-pos end t))
             for line = (aref line-map i)
             when line do (aset reviewed (1- line) value))
    (total-review--db-put root relative-path blob-id reviewed)
    (deactivate-mark)
    (total-review--sync root relative-path view)
    (total-review--show-progress reviewed)))

(defun total-review-mark-reviewed ()
  "Mark the current line or region reviewed, ignoring local edits."
  (interactive)
  (total-review--mark t))

(defun total-review-mark-unreviewed ()
  "Mark the current line or region unreviewed, ignoring local edits."
  (interactive)
  (total-review--mark nil))

(defun total-review-next-unreviewed (&optional backward)
  "Visit the next unreviewed group, wrapping within the accessible text.

Unreviewed lines are grouped into contiguous runs; this command
jumps to the start of the next run after point (or wraps to the
first run if none follow).  With BACKWARD non-nil, visit the
preceding group instead."
  (interactive)
  (unless total-review-mode (user-error "Enable total-review-mode first"))
  (let* ((starts (cl-remove-if-not (lambda (pos) (<= (point-min) pos (point-max)))
                                   (total-review-refresh)))
         (ordered (if backward (reverse starts) starts)))
    (unless starts (user-error "No unreviewed groups"))
    (goto-char (or (cl-find-if (lambda (pos) (if backward (< pos (line-beginning-position))
                                               (> pos (point))))
                               ordered)
                   (car ordered)))))

(defun total-review-previous-unreviewed ()
  "Visit the preceding unreviewed group."
  (interactive)
  (total-review-next-unreviewed t))

;;; Mode lifetime

(defvar-local total-review--timer nil)

(defun total-review--cancel ()
  "Cancel any pending buffer refresh."
  (when total-review--timer
    (cancel-timer total-review--timer)
    (setq total-review--timer nil)))

(defun total-review--auto-refresh (&optional buffer)
  "Refresh BUFFER or the current buffer without signaling errors.

Used by background hooks (saving, reverting, idle timers, and window
switches) so a transient Git or SQLite failure never interrupts
editing."
  ;; A file save can succeed even when Git or SQLite is temporarily
  ;; unavailable.  Remove stale underlines and report the problem as a
  ;; message; an explicit `total-review-refresh' still signals the error.
  (when (buffer-live-p (or buffer (current-buffer)))
    (with-current-buffer (or buffer (current-buffer))
      (when total-review-mode
        (condition-case err
            (total-review-refresh)
          (error
           (total-review--cancel)
           (total-review--clear)
           (message "Total Review: %s" (error-message-string err))))))))

(defun total-review--schedule (_beg _end _old-length)
  "Schedule a buffer refresh after one idle second."
  ;; Re-running `git diff' on every keystroke would slow down typing.
  ;; Because typing restarts Emacs's idle clock, a single 1-second idle
  ;; timer batches a whole burst of edits into one refresh.
  (unless total-review--timer
    (setq total-review--timer
          (run-with-idle-timer 1 nil #'total-review--auto-refresh (current-buffer)))))

(defun total-review--selected (window)
  "Refresh when this buffer becomes active."
  (when (eq window (selected-window))
    (with-current-buffer (window-buffer window)
      (total-review--auto-refresh))))

;;;###autoload
(define-minor-mode total-review-mode
  "Underline unreviewed lines in a tracked file.

Use `total-review-track-file' to begin tracking a new path."
  :lighter " Review"
  (if total-review-mode
      (progn
        (unless buffer-file-name
          (setq total-review-mode nil)
          (user-error "Visit a file first"))
        (total-review--update-face)
        (add-hook 'after-change-functions #'total-review--schedule nil t)
        (add-hook 'after-save-hook #'total-review--auto-refresh nil t)
        (add-hook 'after-revert-hook #'total-review--auto-refresh nil t)
        (add-hook 'window-selection-change-functions #'total-review--selected nil t)
        (add-hook 'window-buffer-change-functions #'total-review--selected nil t)
        (add-hook 'change-major-mode-hook #'total-review--cancel nil t)
        (add-hook 'kill-buffer-hook #'total-review--cancel nil t)
        (total-review--auto-refresh))
    (remove-hook 'after-change-functions #'total-review--schedule t)
    (remove-hook 'after-save-hook #'total-review--auto-refresh t)
    (remove-hook 'after-revert-hook #'total-review--auto-refresh t)
    (remove-hook 'window-selection-change-functions #'total-review--selected t)
    (remove-hook 'window-buffer-change-functions #'total-review--selected t)
    (remove-hook 'change-major-mode-hook #'total-review--cancel t)
    (remove-hook 'kill-buffer-hook #'total-review--cancel t)
    (total-review--cancel)
    (total-review--clear)))

(add-hook 'enable-theme-functions #'total-review--update-face)
(add-hook 'disable-theme-functions #'total-review--update-face)

(defun total-review--maybe-enable ()
  "Enable highlighting for a tracked local file."
  (when (and buffer-file-name (not (file-remote-p buffer-file-name))
             (locate-dominating-file default-directory ".git"))
    (let ((root (total-review--root)))
      (when (total-review--tracked-p root (file-relative-name buffer-file-name root))
        (total-review-mode 1)))))

;;;###autoload
(define-globalized-minor-mode global-total-review-mode
  total-review-mode total-review--maybe-enable)

(defun total-review--sync (root &optional relative-path view)
  "Update visiting buffers for ROOT, optionally limited to RELATIVE-PATH.

After tracking, untracking, resetting, or marking lines, open
buffers for those files may have stale overlays or mode state.  Sync
all matching buffers with the database.  When VIEW is non-nil, reuse
it when redrawing the current buffer without re-running Git."
  ;; Marking lines only flips review bits, so the current buffer can
  ;; reuse its already-computed view.  Other open buffers may have
  ;; different unsaved edits and need their own comparison against HEAD.
  (let ((source (current-buffer)))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and buffer-file-name (or total-review-mode global-total-review-mode)
                   (string-prefix-p root buffer-file-name)
                   (or (null relative-path)
                       (equal relative-path (file-relative-name buffer-file-name root))))
          (cond ((not (total-review--tracked-p root (file-relative-name buffer-file-name root)))
                 (when total-review-mode (total-review-mode -1)))
                ((and view (eq source buffer) total-review-mode)
                 (total-review--draw view))
                (total-review-mode (total-review--auto-refresh))
                (t (total-review-mode 1))))))))

;;; Tracking

(defun total-review--inspect (root relative-path blob-id size explicit)
  "Inspect RELATIVE-PATH in ROOT; return its line count or a skip reason.

Before tracking a file, verify that it is a reviewable text file.
Return an integer line count if it qualifies, or a human-readable
string explaining why it was excluded.  When EXPLICIT is non-nil
(single-file tracking), ignore bulk size and pattern exclusions
while still rejecting binary files."
  ;; Repositories often contain large binary assets.  Check cheap
  ;; metadata first (file size, path patterns, extension, and
  ;; .gitattributes) before loading the full blob contents from Git.
  (let ((case-fold-search t))
    (cond
     ((and (not explicit) (> size total-review-max-file-size))
      (format "Over size limit (%d bytes)" size))
     ((and (not explicit)
           (cl-some (lambda (pattern) (string-match-p pattern relative-path))
                    total-review-excluded-patterns))
      "Excluded by pattern")
     ((member-ignore-case (or (file-name-extension relative-path) "")
                          total-review-binary-extensions)
      "Binary extension")
     ((string-match-p
       "\0\\(?:binary\0set\\|diff\0unset\\)\0"
       (or (ignore-errors (total-review--git root "check-attr" "--source=HEAD"
                                             "-z" "binary" "diff" "--" relative-path))
           (total-review--git root "check-attr" "-z" "binary" "diff" "--" relative-path)))
      "Git attributes mark this file as binary")
     (t
      (let ((content (total-review--content root blob-id)))
        (cond
         ((string-match-p "\0" content) "Contains NUL bytes")
         ((> (* 50 (cl-count-if (lambda (c) (and (< c 32) (not (memq c '(9 10 12 13)))))
                                content))
             (length content))
          "Frequent control characters")
         ((cl-loop with start-index = 0
                   for end-index = (or (string-search "\n" content start-index) (length content))
                   thereis (> (- end-index start-index) 10000)
                   until (= end-index (length content))
                   do (setq start-index (1+ end-index)))
          "Line longer than 10,000 characters")
         (t (total-review--line-count content))))))))

(defun total-review--track (root &optional relative-paths explicit preview)
  "Track RELATIVE-PATHS in ROOT and return skipped paths with reasons.

Inspect candidate files from HEAD, prompt for confirmation if
needed, and insert initial unreviewed entries into the database.
Without RELATIVE-PATHS, consider every regular file in HEAD.
EXPLICIT means the user picked a single file (bypassing bulk
exclusions and confirmation, and signaling an error if binary).
PREVIEW runs all checks without prompting or writing to the database."
  (let ((existing-count 0) pending-files skipped)
    ;; Inspect every candidate up front so the confirmation prompt can
    ;; report exact counts (new, already tracked, skipped).  Each new
    ;; file needs only a path, a blob ID, and a line count; keeping
    ;; those three values lets us write them in one transaction without
    ;; inspecting any file twice.
    (pcase-dolist (`(,relative-path ,blob-id ,size) (total-review--tree root "HEAD" nil t))
      (when (or (null relative-paths) (member relative-path relative-paths))
        (if (total-review--tracked-p root relative-path)
            (cl-incf existing-count)
          (let ((result (total-review--inspect root relative-path blob-id size explicit)))
            (cond ((numberp result) (push (list relative-path blob-id result) pending-files))
                  (explicit (user-error "%s: %s" relative-path result))
                  (t (push (cons relative-path result) skipped)))))))
    (unless preview
      (cond
       ((null pending-files)
        (message "No new files to track (%d already tracked, %d skipped)"
                 existing-count (length skipped)))
       ((or explicit
            (y-or-n-p
             (format "Track %d new file(s) in %s? (%d already tracked, %d skipped) "
                     (length pending-files) (abbreviate-file-name root)
                     existing-count (length skipped))))
        (with-sqlite-transaction (total-review--db)
          (pcase-dolist (`(,relative-path ,blob-id ,line-count) pending-files)
            (unless (total-review--tracked-p root relative-path)
              (total-review--db-put root relative-path blob-id (make-bool-vector line-count nil)))))
        (total-review--sync root)
        (message "Added %d files, %d already tracked, %d skipped"
                 (length pending-files)
                 existing-count (length skipped)))))
    (nreverse skipped)))

(defun total-review--show-skipped (skipped)
  "Display SKIPPED paths and the reason each was excluded."
  (with-output-to-temp-buffer "*Total Review exclusions*"
    (unless skipped (princ "No regular files excluded.\n"))
    (pcase-dolist (`(,relative-path . ,reason) skipped)
      (princ (format "%s  —  %s\n" relative-path reason)))))

;;;###autoload
(defun total-review-list-skipped-project-files ()
  "Show which regular files in HEAD bulk tracking would skip.

Run this again after changing the size limit or exclusion patterns.
The listing leaves review data alone."
  (interactive)
  (total-review--show-skipped (total-review--track (total-review--root) nil nil t)))

;;;###autoload
(defun total-review-track-project ()
  "Track all reviewable files currently committed in HEAD.

Prompt for confirmation before adding new files, and display any
excluded files in a temporary buffer.  Existing reviews are
preserved; run this command again later to pick up newly added files."
  (interactive)
  (when-let* ((skipped (total-review--track (total-review--root))))
    (total-review--show-skipped skipped)))

(defun total-review--dired-relative-paths (root)
  "Return Dired's selected filenames as paths relative to ROOT."
  (mapcar (lambda (filename) (file-relative-name filename root))
          (dired-get-marked-files)))

;;;###autoload
(defun total-review-track-dired ()
  "Track selected regular files in Dired using the project exclusions."
  (interactive)
  (let ((root (total-review--root)))
    (total-review--track root (total-review--dired-relative-paths root))))

(defun total-review--read-relative-path (root prompt relative-paths &optional multiple)
  "Prompt for one of RELATIVE-PATHS in ROOT using PROMPT.

Default to the current buffer's file when it is among the
candidates, and annotate paths that are missing from disk.  With
MULTIPLE non-nil, allow selecting several distinct paths at once."
  (unless relative-paths (user-error "No candidate files"))
  (let* ((visited-relative-path
          (and buffer-file-name (file-relative-name buffer-file-name root)))
         (completion-extra-properties
          (list :annotation-function
                (lambda (relative-path)
                  (unless (file-exists-p (total-review--filename root relative-path))
                    " (missing)")))))
    (let ((default-relative-path
           (and (member visited-relative-path relative-paths)
                visited-relative-path)))
      (if (not multiple)
          (completing-read prompt relative-paths nil t nil nil
                           default-relative-path)
        ;; `completing-read-multiple' splits input on commas by default.
        ;; If any candidate path contains a comma, pick a fallback
        ;; separator that does not appear in any path and tell the user.
        (let ((crm-separator crm-separator))
          (when (cl-some (lambda (relative-path)
                           (string-match-p crm-separator relative-path))
                         relative-paths)
            (let ((separator
                   (cl-find-if (lambda (sep)
                                 (not (cl-some (lambda (relative-path)
                                                 (string-search sep relative-path))
                                               relative-paths)))
                               '("|" ";" ":" "#" "@" "~" "^" "!" "·"))))
              (unless separator (user-error "No unused separator.  Select one file at a time"))
              (setq crm-separator (regexp-quote separator)
                    prompt (format "%s(separate with %s) " prompt separator))))
          (delete-dups (completing-read-multiple prompt relative-paths nil t nil nil
                                                 default-relative-path)))))))

;;;###autoload
(defun total-review-track-file ()
  "Track a committed text file even if excluded from bulk tracking."
  (interactive)
  (let* ((root (total-review--root))
         (tree (total-review--tree root "HEAD"))
         (relative-path (total-review--read-relative-path root "Track: " (mapcar #'car tree))))
    (total-review--track root (list relative-path) t)))

(defun total-review--forget (delete &optional scope)
  "Clear saved progress for SCOPE, removing tracking too with DELETE.

When DELETE is nil, reset stored review bits to unreviewed while
keeping the files tracked.  When DELETE is non-nil, erase the
database rows completely so the files are no longer tracked.  SCOPE
is t for one prompted path, `multiple' for several prompted paths,
`dired' for files marked in Dired, or nil for the whole project."
  ;; A tracked path can have stored reviews for multiple historical
  ;; blobs across branches.  Reset or delete every stored version so a
  ;; later `total-review-transfer-history' cannot resurrect old marks.
  (let* ((root (total-review--root))
         (action (if delete "Untrack" "Reset"))
         (tracked-relative-paths (total-review--relative-paths root))
         (selected-relative-paths
          (pcase scope
            ('dired (cl-intersection tracked-relative-paths
                                     (total-review--dired-relative-paths root)
                                     :test #'equal))
            ('multiple (when tracked-relative-paths
                         (total-review--read-relative-path
                          root (concat action ": ")
                          tracked-relative-paths t)))
            ('t (when tracked-relative-paths
                  (list (total-review--read-relative-path
                         root (concat action ": ")
                         tracked-relative-paths))))
            (_ tracked-relative-paths)))
         ;; A reset only applies to paths that actually have at least
         ;; one reviewed line.  An untrack (DELETE) must also include
         ;; paths with zero reviewed lines, since an all-zero row still
         ;; marks the path as tracked.
         (relative-paths
          (if delete selected-relative-paths
            (cl-intersection
             selected-relative-paths
             (mapcar #'car (sqlite-select
                            (total-review--db)
                            "SELECT DISTINCT path FROM reviews WHERE root=?
                                   AND reviewed<>zeroblob(length(reviewed))" (list root)))
             :test #'equal)))
         (target (if (and (memq scope '(t multiple)) (length= relative-paths 1))
                     (car relative-paths)
                   (format "%d file(s) in %s" (length relative-paths) (abbreviate-file-name root)))))
    (cond
     ((null relative-paths) (message "Nothing to %s" (downcase action)))
     ((yes-or-no-p (format (if delete "Untrack %s and erase all review history? "
                             "Reset all review history for %s? ") target))
      (with-sqlite-transaction (total-review--db)
        (dolist (relative-path relative-paths)
          (sqlite-execute (total-review--db)
                          (if delete "DELETE FROM reviews WHERE root=? AND path=?"
                            "UPDATE reviews SET reviewed=zeroblob(length(reviewed))
                             WHERE root=? AND path=?")
                          (list root relative-path))))
      (total-review--sync root (and (length= relative-paths 1) (car relative-paths)))))))

;;;###autoload
(defun total-review-reset-dired ()
  "Clear all versions of selected files in Dired and keep tracking them."
  (interactive)
  (total-review--forget nil 'dired))

;;;###autoload
(defun total-review-untrack-dired ()
  "Remove selected files in Dired from tracking along with their reviews."
  (interactive)
  (total-review--forget t 'dired))

;;;###autoload
(defun total-review-reset-file (&optional multiple)
  "Clear progress for a tracked path, even if missing.

With a prefix argument MULTIPLE, select several tracked paths by
name and confirm the whole selection once."
  (interactive "P")
  (total-review--forget nil (if multiple 'multiple t)))

;;;###autoload
(defun total-review-untrack-file (&optional multiple)
  "Remove a tracked path and its history, even if missing.

With a prefix argument MULTIPLE, select several tracked paths by
name and confirm the whole selection once."
  (interactive "P")
  (total-review--forget t (if multiple 'multiple t)))

;;;###autoload
(defun total-review-reset-project ()
  "Clear progress across all versions and keep tracking the same paths."
  (interactive)
  (total-review--forget nil))

;;;###autoload
(defun total-review-untrack-project ()
  "Remove all tracked paths and history for this project."
  (interactive)
  (total-review--forget t))

;;;###autoload
(defun total-review-untrack-missing-files ()
  "Offer to forget paths absent from the current working tree.

A branch change can temporarily hide files.  Review the list before
confirming removal of their history across branches."
  (interactive)
  (let* ((root (total-review--root))
         (missing-relative-paths
          (cl-remove-if (lambda (relative-path)
                          (file-exists-p (total-review--filename root relative-path)))
                        (total-review--relative-paths root))))
    (if (null missing-relative-paths)
        (message "No missing files")
      (with-output-to-temp-buffer "*Missing review files*"
        (dolist (relative-path missing-relative-paths) (princ relative-path) (terpri)))
      (when (yes-or-no-p (format "Untrack these %d missing files? " (length missing-relative-paths)))
        (with-sqlite-transaction (total-review--db)
          (dolist (relative-path missing-relative-paths)
            (sqlite-execute (total-review--db)
                            "DELETE FROM reviews WHERE root=? AND path=?"
                            (list root relative-path))))
        (total-review--sync root)))))

;;; Project progress

(defun total-review--project-reviews (root function)
  "Call FUNCTION with relative path, blob ID, and review for each tracked file in ROOT.

Walk every tracked path in ROOT that exists in HEAD, loading or
initializing its HEAD review and passing (RELATIVE-PATH BLOB-ID
REVIEWED) to FUNCTION.  Return (ABSENT ERRORS), where ABSENT is a
list of tracked paths missing from HEAD and ERRORS is a list of
formatted error strings."
  ;; Both the project report and random-line navigation need HEAD's
  ;; review state for every tracked file.  Fetch the HEAD tree once to
  ;; map paths to blob IDs, and only read blob contents from Git when a
  ;; file has a new version without a stored review.  Collect per-file
  ;; errors instead of aborting so one bad row does not hide the rest
  ;; of the project.
  (let ((tree (make-hash-table :test #'equal)) absent-relative-paths errors)
    (pcase-dolist (`(,relative-path ,blob-id _) (total-review--tree root "HEAD"))
      (puthash relative-path blob-id tree))
    (with-sqlite-transaction (total-review--db)
      (dolist (relative-path (total-review--relative-paths root))
        (if-let* ((blob-id (gethash relative-path tree)))
            (when-let* ((reviewed (condition-case err
                                      (total-review--head-review root relative-path blob-id)
                                    (error
                                     (push (format "%s — %s" relative-path (error-message-string err))
                                           errors)
                                     nil))))
              (funcall function relative-path blob-id reviewed))
          (push relative-path absent-relative-paths))))
    (list (nreverse absent-relative-paths) (nreverse errors))))

;;; Project navigation

(defun total-review--pending-lines (root filename blob-id reviewed)
  "Return one-based working line numbers in FILENAME still awaiting review.

A file's review state is stored against its committed HEAD blob, but
the user may have unsaved edits in Emacs or on disk.  Compare
BLOB-ID in ROOT against the live buffer (or file on disk) and return
the current line numbers of unchanged lines whose bit is clear in
REVIEWED."
  ;; Prefer the live buffer over the file on disk so unsaved edits
  ;; that modified or deleted a committed line are respected.
  (let ((buffer (get-file-buffer filename)))
    (when (or buffer (and (file-regular-p filename) (file-readable-p filename)
                          (file-in-directory-p filename root)))
      (let* ((content (total-review--content root blob-id))
             (working-content (if buffer
                                  (with-current-buffer buffer
                                    (save-restriction
                                      (widen)
                                      (buffer-substring-no-properties (point-min) (point-max))))
                                (with-temp-buffer
                                  (insert-file-contents filename)
                                  (buffer-string))))
             (line-map (total-review--line-map content working-content)))
        (unless (= (length reviewed) (total-review--line-count content))
          (error "Review length disagrees with HEAD for %s" filename))
        (cl-loop for old-line across line-map for line from 1
                 when (and old-line (not (aref reviewed (1- old-line)))) collect line)))))

(defun total-review--random-target (root)
  "Choose a (FILENAME . LINE) uniformly among eligible lines in ROOT.

Pick uniformly across all unchanged, unreviewed lines in the project
without diffing every file up front.  Signal a `user-error' if no
unchanged unreviewed lines remain."
  ;; Diffing every file in a large repository just to pick one random
  ;; line would be slow.  Instead, use two-stage rejection sampling:
  ;;
  ;; 1. Weight each file by its committed pending line count from
  ;;    SQLite and pick a random global slot to select a file.
  ;; 2. Diff only that chosen file to find its surviving unchanged
  ;;    pending lines, caching the result in case we land on it again.
  (let ((total-pending-count 0) candidates target)
    (let ((errors
           (cadr (total-review--project-reviews
                  root (lambda (relative-path blob-id reviewed)
                         (let ((pending-count (- (length reviewed)
                                                 (bool-vector-count-population reviewed))))
                           (when (> pending-count 0)
                             (cl-incf total-pending-count pending-count)
                             (push (list pending-count
                                         (total-review--filename root relative-path)
                                         blob-id reviewed nil) candidates))))))))
      (when errors (message "Skipped %d unreadable reviews" (length errors))))
    (while (and (> total-pending-count 0) (not target))
      (let ((index (random total-pending-count))
            (rest candidates))
        (while (>= index (caar rest))
          (cl-decf index (caar rest))
          (setq rest (cdr rest)))
        ;; Unsaved edits may have modified or deleted some of this
        ;; file's pending lines, leaving fewer surviving lines than its
        ;; committed pending count.  Assign surviving lines to the front
        ;; of the file's slot range; if the chosen slot falls past the
        ;; end, shrink this file's weight to its actual surviving count
        ;; and draw again.  This keeps every surviving line equally likely.
        (pcase-let* ((`(,pending-count ,filename ,blob-id ,reviewed ,cached-lines) (car rest))
                     (lines (or cached-lines
                                (total-review--pending-lines root filename blob-id reviewed))))
          (if-let* ((line (nth index lines)))
              (setq target (cons filename line))
            (cl-decf total-pending-count (- pending-count (length lines)))
            (setcar rest (list (length lines) filename blob-id reviewed lines))))))
    (or target (user-error "No unchanged unreviewed lines to visit"))))

;;;###autoload
(defun total-review-random-project ()
  "Visit a random unreviewed line in this project.

Each unchanged pending line has the same chance of being picked.
Unsaved edits count when deciding which lines are still present."
  (interactive)
  (pcase-let ((`(,filename . ,line) (total-review--random-target (total-review--root))))
    (find-file filename)
    (unless total-review-mode (total-review-mode 1))
    (widen)
    (goto-char (point-min))
    (forward-line (1- line))))

;;; Reporting

(defvar-local total-review--sort-column 4)
(defvar-local total-review--descending nil)

(defun total-review--visit (button)
  "Visit the path at BUTTON and jump to its first unreviewed group."
  (let* ((root default-directory)
         (relative-path (button-get button 'relative-path))
         (filename (total-review--filename root relative-path)))
    (unless (file-regular-p filename) (user-error "Missing working file"))
    (find-file filename)
    (unless total-review-mode (total-review-mode 1))
    (when-let* ((beg (car (total-review-refresh))))
      (goto-char beg))))

(defun total-review--sort-report (button)
  "Sort by the column at BUTTON, reversing a repeated selection."
  (let ((column (button-get button 'column)))
    (setq total-review--descending (and (= column total-review--sort-column)
                                        (not total-review--descending))
          total-review--sort-column column)
    (total-review--render-report)))

(defun total-review--render-report (&rest _revert-args)
  "Rebuild the report in the current buffer."
  ;; Build each row with raw numeric values before formatting them into
  ;; columns so clicking a header sorts counts and percentages
  ;; numerically rather than alphabetically.
  (let* ((inhibit-read-only t)
         (root default-directory)
         (total-line-count 0) (total-reviewed-count 0) report-rows
         (diagnostics
          (total-review--project-reviews
           root (lambda (relative-path _blob-id reviewed)
                  (let ((line-count (length reviewed))
                        (reviewed-count (bool-vector-count-population reviewed)))
                    (cl-incf total-line-count line-count)
                    (cl-incf total-reviewed-count reviewed-count)
                    (push (vector reviewed-count (- line-count reviewed-count) line-count
                                  (total-review--percent reviewed-count line-count)
                                  relative-path) report-rows)))))
         (absent-relative-paths (car diagnostics))
         (errors (cadr diagnostics))
         (total-percent (total-review--percent total-reviewed-count total-line-count))
         (width (max 8 (length (number-to-string total-line-count))))
         (numbers (format "%%%dd  %%%dd  %%%dd  %%8.2f%%%%  " width width width))
         (rule (concat (make-string (+ (* 3 width) 44) ?-) "\n"))
         (column total-review--sort-column))
    (setq report-rows (sort report-rows (lambda (a b)
                                          (let ((x (aref a column)) (y (aref b column)))
                                            (if (equal x y) (string< (aref a 4) (aref b 4))
                                              (funcall (if (= column 4) #'string< #'<)
                                                       (if total-review--descending y x)
                                                       (if total-review--descending x y)))))))
    (erase-buffer)
    (insert (propertize "Total Review\n\n" 'face 'bold)
            "Project:   " (abbreviate-file-name root) "\n"
            "Database:  " (abbreviate-file-name total-review-database-file) "\n\n"
            (format "Tracked files: %d" (+ (length report-rows)
                                           (length absent-relative-paths) (length errors)))
            (if (or absent-relative-paths errors)
                (format " (%d included in totals)" (length report-rows)) "")
            "\n"
            (format "Reviewed:      %d / %d lines (%.2f%%)\n" total-reviewed-count total-line-count
                    total-percent)
            (format "Remaining:     %d lines\n" (- total-line-count total-reviewed-count)))
    (when absent-relative-paths
      (insert (format "Absent from HEAD: %d\n" (length absent-relative-paths))))
    (when errors
      (insert (propertize (format "Errors: %d (excluded from totals)\n" (length errors))
                          'face 'warning)))
    (insert "\n")
    (cl-loop for label in '("Reviewed" "Pending" "Total" "Progress" "File")
             for i from 0 do
             (when (< i 4)
               (insert (make-string (- (if (= i 3) 9 width) (length label)) ?\s)))
             (insert-text-button label 'column i 'action #'total-review--sort-report
                                 'follow-link t 'help-echo "Sort by this column")
             (insert "  "))
    (insert "\n" rule)
    (pcase-dolist (`[,reviewed-count ,pending-count ,line-count ,percent ,relative-path] report-rows)
      (insert (format numbers reviewed-count pending-count line-count percent))
      (insert-text-button (string-replace "\n" "\\n" relative-path)
                          'relative-path relative-path 'action #'total-review--visit 'follow-link t)
      (insert "\n"))
    (insert rule (format numbers total-reviewed-count (- total-line-count total-reviewed-count)
                         total-line-count total-percent) "Totals\n")
    (when absent-relative-paths
      (insert "\nTracked files absent from HEAD\n")
      (dolist (relative-path absent-relative-paths)
        (insert "  " (string-replace "\n" "\\n" relative-path) "\n")))
    (when errors
      (insert "\nErrors excluded from totals\n")
      (dolist (problem errors) (insert "  " problem "\n")))
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

;;;###autoload
(defun total-review-report ()
  "Show committed review progress for this Git project.

Display a per-file and project-wide summary of reviewed versus
pending lines in HEAD; unsaved local edits do not affect these
totals.  Choose a column heading to sort, choose a path to visit its
first unreviewed group, or use `revert-buffer' to refresh the report
without losing the sort order."
  (interactive)
  (let ((root (total-review--root)))
    (pop-to-buffer (get-buffer-create (format "*Total Review %s*" root)))
    (unless (eq major-mode 'special-mode) (special-mode))
    (setq default-directory root)
    (setq-local revert-buffer-function #'total-review--render-report)
    (total-review--render-report)))

(provide 'total-review)

;;; total-review.el ends here
