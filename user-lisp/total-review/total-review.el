;;; total-review.el --- Total Reviews instead of total rewrites -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1"))
;; Version: 1.4

;;; Commentary:

;; I used to rewrite projects just to get reacquainted with them.
;; Now I do total reviews instead of total rewrites.
;;
;; To start, track files with with `total-review-track-project' or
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
;; track - Track review progress of the file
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
;; A single file has several names here.  Git and SQLite use a path
;; relative to the project root.  Emacs can visit the same file by
;; its absolute filename.
;;
;; root
;;   Absolute directory name of the Git working tree, as a string
;;   with a trailing slash.  This identifies the project in SQLite.
;;   Example: "/home/devin/projects/riftlike/"
;;
;; path
;;   File name relative to root, as a string.
;;   Example: "src/player.gd"
;;
;; filename
;;   Absolute file name, as a string.
;;   Example: "/home/devin/projects/riftlike/src/player.gd"
;;
;; directory
;;   Absolute name of the temporary directory used for a diff.
;;   The string need not end in a slash.
;;
;; Git and file contents
;;
;; revision
;;   String naming a commit.  Git accepts a name such as "HEAD"
;;   or a commit ID here.
;;
;; parent
;;   Full commit ID of an immediate parent of HEAD, as a string.
;;   A merge can have more than one parent.
;;
;; blob-id, id
;;   Full Git object ID of a committed file's contents, as a string.
;;   Two commits can have the same blob ID for a path if the file
;;   didn't change between them.
;;
;; content
;;   String containing the text of a file or blob.  When comparing
;;   two versions, old-content and new-content name the two strings.
;;
;; working
;;   Text used to find a line we can visit.  Take it from the
;;   visiting buffer, including unsaved edits, or read it from disk
;;   if the file has no visiting buffer.
;;
;; Database
;;
;; total-review--db
;;   Open SQLite connection object, or nil before opening it.
;;
;; total-review--db-filename
;;   Absolute filename of the database opened by total-review--db.
;;   The user can change total-review-database-file while the old
;;   connection is still open.
;;
;; row
;;   One result row from SQLite.  Its elements correspond to the
;;   columns selected by the query.
;;
;; packed
;;   Byte string containing the review bits stored in a SQLite BLOB.
;;   The first line occupies the high bit of the first byte.  The
;;   line_count column tells us where the meaningful bits end.
;;
;; Review data
;;
;; reviewed, bits
;;   Bool-vector with one bit per committed line.  A set bit means
;;   the line has been reviewed.  See below for the separate use
;;   of reviewed when printing a report row.
;;
;; previous, saved
;;   Review vectors retrieved from SQLite, or nil if absent.
;;   Automatic transfer looks for a parent's previous review.
;;   Manual transfer starts with the review saved for HEAD.
;;
;; line
;;   One-based line number.  Line 1 has its review bit at index 0.
;;
;; index
;;   Zero-based position.  During random selection it starts as an
;;   offset among all pending lines and becomes an offset within
;;   the chosen file.
;;
;; line-map
;;   Vector indexed by new line number minus one.  Each entry is
;;   the corresponding old line number, or nil for a changed or
;;   inserted line.  For example, [1 nil 2] maps new line 3 to
;;   old line 2.
;;
;; view
;;   List of (ROOT PATH BLOB-ID REVIEWED LINE-MAP) for one command.
;;   REVIEWED belongs to HEAD.  LINE-MAP tells us which bit, if any,
;;   belongs to each line of the current buffer.
;;
;; Emacs
;;
;; buffer
;;   An Emacs buffer object.  Looking up a visiting buffer can
;;   return nil if the file isn't open.
;;
;; beg, end, pos
;;   Buffer positions when working with Emacs text.  In the check
;;   for long lines, start and end are offsets into a string instead.
;;
;; overlay
;;   An Emacs overlay object used to display unreviewed text.
;;
;; Project report
;;
;; rows
;;   List of vectors, one per file included in the totals.  Each
;;   vector holds [REVIEWED PENDING COUNT PERCENT PATH].
;;
;; reviewed, pending, count
;;   Integer counts of reviewed, unreviewed and total committed
;;   lines in a report row.  While building the row, k is the
;;   reviewed count and n is the total.
;;
;; done, total
;;   Project-wide counts of reviewed and committed lines in the
;;   report.  In random selection, total counts pending candidates.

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
Binary files are always excluded."
  :type '(repeat regexp))

(defcustom total-review-binary-extensions
  '("png" "jpg" "jpeg" "gif" "webp" "ico" "bmp" "tif" "tiff"
    "pdf" "zip" "gz" "xz" "zst" "7z"
    "so" "o" "a" "elc" "eln" "exe" "dll" "dylib" "pyc" "class"
    "mp3" "wav" "ogg" "flac" "mp4" "mov" "woff" "woff2" "ttf" "sqlite")
  "Extensions that identify binary files, even during single-file tracking.

A filename is cheap to check before reading a large blob.  List
extensions without the dot.  Matching ignores case.  Files that
pass this check still have to pass the content checks."
  :type '(repeat string))

(defcustom total-review-max-file-size (* 1024 1024)
  "Largest committed file in bytes to include in bulk tracking.

Git knows the size before Emacs reads the contents.  To include a
larger text file, select it with `total-review-track-file'."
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
  "Open the database on first use or after a filename change."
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

(defun total-review--paths (root)
  "Return all tracked paths in ROOT, including missing ones."
  (mapcar #'car (sqlite-select (total-review--db)
                               "SELECT DISTINCT path FROM reviews WHERE root=?"
                               (list root))))

(defun total-review--tracked-p (root path)
  "Return non-nil if ROOT and PATH have any stored version."
  (sqlite-select (total-review--db)
                 "SELECT 1 FROM reviews WHERE root=? AND path=? LIMIT 1"
                 (list root path)))

(defun total-review--put (root path blob-id reviewed)
  "Save REVIEWED for BLOB-ID at PATH in ROOT.

Each byte holds eight lines, starting with the high bit.  The line
count tells us how many bits to use in the last byte."
  (let ((packed (make-string (/ (+ 7 (length reviewed)) 8) 0)))
    (dotimes (i (length reviewed))
      (when (aref reviewed i)
        (let ((j (/ i 8)))
          (aset packed j (logior (aref packed j) (ash 128 (- (% i 8))))))))
    (sqlite-execute (total-review--db)
                    "INSERT OR REPLACE INTO reviews VALUES (?,?,?,?,CAST(? AS BLOB))"
                    (list root path blob-id (length reviewed) packed)))
  reviewed)

(defun total-review--get (root path blob-id &optional content)
  "Return the review for ROOT, PATH and BLOB-ID, or nil if absent.

A byte can hold up to eight lines.  Check the byte count before
unpacking.  When CONTENT is available, check the exact line count too."
  (when-let* ((row (car (sqlite-select
                         (total-review--db)
                         "SELECT line_count, reviewed FROM reviews
                          WHERE root=? AND path=? AND blob_id=?"
                         (list root path blob-id)))))
    (unless (and (natnump (car row)) (stringp (cadr row))
                 (= (length (cadr row)) (/ (+ 7 (car row)) 8))
                 (or (null content) (= (car row) (total-review--line-count content))))
      (error "Inconsistent review data for %s at %s" path blob-id))
    (let ((reviewed (make-bool-vector (car row) nil))
          (packed (cadr row)))
      (dotimes (i (length reviewed))
        (aset reviewed i (> (logand (ash 128 (- (% i 8)))
                                    (aref packed (/ i 8))) 0)))
      reviewed)))

;;; Committed files

(defun total-review--git (root &rest args)
  "Run Git with ARGS in ROOT and return its output as UTF-8 text."
  (let ((default-directory root)
        (coding-system-for-read 'utf-8-unix)
        (coding-system-for-write 'utf-8-unix))
    (with-temp-buffer
      (unless (equal 0 (apply #'process-file "git" nil '(t nil) nil
                              "--literal-pathspecs" args))
        (error "Git %s failed in %s" (car args) root))
      (buffer-string))))

(defun total-review--root ()
  "Find the local Git root for this buffer."
  (when (file-remote-p default-directory) (user-error "Local files only"))
  (file-name-as-directory
   (string-remove-suffix "\n" (total-review--git default-directory
                                                 "rev-parse" "--show-toplevel"))))

(defun total-review--tree (root revision &optional path sizes)
  "List regular files in ROOT at REVISION as (path . blob-id) pairs.

A path can contain spaces, tabs and even newlines.  Git's NUL
separator keeps the name intact.  PATH restricts the listing.
Supply a SIZES hash table to record byte counts by path."
  (cl-loop for entry in (split-string
                         (apply #'total-review--git root "ls-tree"
                                (if sizes "-rzl" "-rz") revision "--"
                                (and path (list path))) "\0" t)
           when (string-match (rx bos "100" (+ digit) " blob " (group (+ xdigit))
                                  (opt (+ " ") (group (+ digit))) "\t") entry)
           collect (let ((name (substring entry (match-end 0))))
                     (when sizes (puthash name (string-to-number (match-string 2 entry)) sizes))
                     (cons name (match-string 1 entry)))))

(defun total-review--content (root blob-id)
  "Read BLOB-ID in ROOT, matching Emacs's usual CRLF decoding."
  (string-replace "\r\n" "\n" (total-review--git root "cat-file" "blob" blob-id)))

(defun total-review--line-count (content)
  "Count lines in CONTENT, including an unterminated last line."
  (+ (cl-count ?\n content)
     (if (or (string-empty-p content) (string-suffix-p "\n" content)) 0 1)))

;;; Line correspondence

(defun total-review--line-map (old-content new-content)
  "Map each line of NEW-CONTENT to its unchanged line in OLD-CONTENT.

An insertion shifts the lines that follow it.  For example, adding
a line between two existing lines gives [1 nil 2].  The last entry
says that new line three corresponds to old line two."
  (let* ((size (total-review--line-count new-content))
         (line-map (make-vector size nil))
         (old 0) (new 0))
    (unless (equal old-content new-content)
      (let* ((coding-system-for-write 'utf-8-unix)
             (coding-system-for-read 'utf-8-unix)
             (directory (make-temp-file "total-review-" t))
             (default-directory directory))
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
              ;; Each hunk describes one changed span.
              ;;
              ;; Git numbers lines from one.  In @@ -5,2 +5,3 @@ the old
              ;; span starts at line 5 and covers two lines.  Its replacement
              ;; starts at new line 5 and covers three.  An omitted count
              ;; means one.  A count of zero names the line BEFORE the gap,
              ;; so -0,0 describes an insertion at the very beginning.
              ;;
              ;; With zero context the gaps between hunks are unchanged.
              ;; OLD and NEW count lines consumed on each side.  Copy the
              ;; gap into the map, then skip both changed spans.
              (while (re-search-forward
                      (rx bol "@@ -" (group (+ digit)) (opt "," (group (+ digit)))
                          " +" (group (+ digit)) (opt "," (group (+ digit))) " @@")
                      nil t)
                (let* ((a (string-to-number (match-string 1)))
                       (n (string-to-number (or (match-string 2) "1")))
                       (b (string-to-number (match-string 3)))
                       (m (string-to-number (or (match-string 4) "1")))
                       (gap (- (if (zerop n) a (1- a)) old)))
                  (unless (= gap (- (if (zerop m) b (1- b)) new))
                    (error "Inconsistent Git hunk"))
                  (dotimes (i gap) (aset line-map (+ new i) (+ old i 1)))
                  (cl-incf old (+ gap n))
                  (cl-incf new (+ gap m)))))
          (delete-directory directory t))))
    (dotimes (i (- size new))
      (aset line-map (+ new i) (+ old i 1)))
    line-map))

;;; Review history

(defun total-review--transfer (old-reviewed line-map reviewed &optional threshold)
  "Copy set bits from OLD-REVIEWED into REVIEWED using LINE-MAP.

A manual transfer compares versions of different lengths.  Divide
the unchanged count by the longer length so both additions and
deletions count against the percentage THRESHOLD.  Return non-nil
if the version qualifies, even if its lines were already reviewed."
  (when (or (null threshold)
            (>= (* 100 (cl-count-if #'identity line-map))
                (* threshold (max (length old-reviewed) (length reviewed)))))
    (dotimes (i (length line-map))
      (when-let* ((line (aref line-map i)))
        (when (aref old-reviewed (1- line)) (aset reviewed i t))))
    t))

(defun total-review--transfer-or-create-new-head-review (root path blob-id content &optional preview)
  "Initialize a new HEAD review for PATH in ROOT from BLOB-ID and CONTENT.

A merge can have several parents.  Try them in Git order and stop
at the first stored review, even if every bit is clear.  Looking
further could restore marks the reviewer deliberately cleared.
With PREVIEW, return the initial bits without saving them."
  (let ((reviewed (make-bool-vector (total-review--line-count content) nil))
        (history (total-review--git root "rev-list" "--parents" "-1" "HEAD")))
    (cl-loop for parent in (cdr (split-string history))
             for id = (cdr (assoc path (total-review--tree root parent path)))
             for previous = (and id (total-review--get root path id))
             when previous return
             (let ((old-content (total-review--content root id)))
               (unless (= (length previous) (total-review--line-count old-content))
                 (error "Review length disagrees with parent of %s" path))
               (total-review--transfer previous
                                       (total-review--line-map old-content content)
                                       reviewed)))
    (if preview reviewed (total-review--put root path blob-id reviewed))))

(defun total-review--head-review (root path blob-id &optional content)
  "Read or initialize BLOB-ID for tracked PATH in ROOT.

Callers that already read the HEAD blob can supply CONTENT."
  (or (total-review--get root path blob-id content)
      (total-review--transfer-or-create-new-head-review
       root path blob-id (or content (total-review--content root blob-id)))))

(defun total-review--view ()
  "Return (ROOT PATH BLOB-ID REVIEWED LINE-MAP) or nil for an untracked path.

A checkout can change HEAD without touching this buffer.  Read
the committed version and compare it with the buffer once per
command.  The resulting view lasts only as long as the command."
  (unless buffer-file-name (user-error "Visit a tracked file first"))
  (let* ((root (total-review--root))
         (path (file-relative-name buffer-file-name root))
         (blob-id (and (total-review--tracked-p root path)
                       (cdr (assoc path (total-review--tree root "HEAD" path))))))
    (when blob-id
      (save-restriction
        (widen)
        (let ((content (total-review--content root blob-id)))
          (list root path blob-id
                (total-review--head-review root path blob-id content)
                (total-review--line-map
                 content (buffer-substring-no-properties (point-min) (point-max)))))))))

(defvar total-review-mode)
(defvar global-total-review-mode)

(defun total-review-transfer-history (&optional threshold)
  "Merge reviews from similar versions of this path into HEAD.

The default THRESHOLD is 80 percent.  With a prefix, ask for a
percentage.  Historical reviews can restore manually cleared bits."
  (interactive (list (when current-prefix-arg (read-number "Similarity (%): " 80))))
  (setq threshold (or threshold 80))
  (unless (<= 0 threshold 100) (user-error "Expected 0 to 100"))
  (unless buffer-file-name (user-error "Visit a tracked file first"))
  (let* ((root (total-review--root))
         (path (file-relative-name buffer-file-name root))
         (id (or (and (total-review--tracked-p root path)
                      (cdr (assoc path (total-review--tree root "HEAD" path))))
                 (user-error "No tracked HEAD file")))
         (content (total-review--content root id))
         (saved (total-review--get root path id content))
         (bits (if saved (copy-sequence saved)
                 (total-review--transfer-or-create-new-head-review root path id content t)))
         (before (bool-vector-count-population bits))
         (similar 0))
    (dolist (row (sqlite-select (total-review--db)
                                "SELECT blob_id FROM reviews
                                 WHERE root=? AND path=? AND blob_id<>?"
                                (list root path id)))
      (when-let* ((old-content (ignore-errors (total-review--content root (car row)))))
        (when (total-review--transfer (total-review--get root path (car row) old-content)
                                      (total-review--line-map old-content content)
                                      bits threshold)
          (cl-incf similar))))
    (let ((added (- (bool-vector-count-population bits) before)))
      (cond
       ((zerop added) (message "No additional reviewed lines to recover"))
       ((y-or-n-p (format "Recover %d reviewed line(s) from %d similar version(s) of %s? "
                          added similar path))
        (unless (and (equal id (cdr (assoc path (total-review--tree root "HEAD" path))))
                     (total-review--tracked-p root path)
                     (equal saved (total-review--get root path id)))
          (user-error "Review changed during confirmation.  Please try again"))
        (total-review--put root path id bits)
        (total-review--sync root path)
        (message "Restored %d reviewed lines" added))))))

;;; Display and commands

(defun total-review--update-face (&optional _theme)
  "Choose a subtle underline against the default background.

Several themes can be enabled together.  The theme hook names
one of them, but the displayed background reflects all of them."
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
  "Underline pending lines in VIEW and return the start of each group.

An empty line has no text to underline.  Give it one display
space and keep the regular face overlay off its newline.  The
whole run still counts as one group for navigation."
  (total-review--cancel)
  (total-review--clear)
  (when view
    (pcase-let ((`(,_ ,_ ,_ ,reviewed ,line-map) view)
                (face (or total-review-unreviewed-face 'total-review-auto-unreviewed))
                (starts nil) (beg nil) (in-group nil))
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-min))
          (dotimes (i (1+ (length line-map)))
            (let* ((line (and (< i (length line-map)) (aref line-map i)))
                   (pending (and line (not (aref reviewed (1- line))))))
              (when (and pending (not in-group)) (push (point) starts))
              (setq in-group pending)
              (when (and beg (or (not pending) (eolp)))
                (let ((overlay (make-overlay beg (point))))
                  (overlay-put overlay 'total-review t)
                  (overlay-put overlay 'face face))
                (setq beg nil))
              (when pending
                (if (eolp)
                    (let ((overlay (make-overlay (point) (1+ (point)))))
                      (overlay-put overlay 'total-review t)
                      ;; Point is on the newline.  Show the cursor on
                      ;; the space that represents it in column zero.
                      (overlay-put overlay 'before-string
                                   (propertize " " 'face face 'cursor t)))
                  (unless beg (setq beg (point))))))
            (forward-line 1))))
      (nreverse starts))))

(defun total-review-progress (&optional reviewed)
  "Show how much of this file's HEAD version has been reviewed.

Local edits can hide committed lines.  They still count toward
the total, just as they do in the project report.  A marking
command can pass REVIEWED directly to avoid reading it again."
  (interactive)
  (let* ((bits (or reviewed (nth 3 (total-review--view))
                   (user-error "No tracked HEAD file")))
         (n (length bits))
         (done (bool-vector-count-population bits)))
    (message "Total Review: %d/%d reviewed (%.1f%%)"
             done n (if (zerop n) 100.0 (/ (* 100.0 done) n)))))

(defun total-review--mark (value)
  "Set the committed lines touched by the region or point to VALUE.

The region ends between characters.  Its last character belongs
to the preceding line when the region ends at a line beginning."
  (pcase-let* ((view (or (total-review--view) (user-error "No tracked HEAD file")))
               (`(,root ,path ,blob-id ,reviewed ,line-map) view)
               (active (use-region-p))
               (beg (if active (region-beginning) (point)))
               (end (if active (max beg (1- (region-end))) beg)))
    (cl-loop for i from (1- (line-number-at-pos beg t))
             below (min (length line-map) (line-number-at-pos end t))
             for line = (aref line-map i)
             when line do (aset reviewed (1- line) value))
    (total-review--put root path blob-id reviewed)
    (deactivate-mark)
    (total-review--sync root path view)
    (total-review-progress reviewed)))

(defun total-review-mark-reviewed ()
  "Mark the current line or region reviewed, ignoring local edits."
  (interactive)
  (total-review--mark t))

(defun total-review-mark-unreviewed ()
  "Clear review bits for the current line or region, ignoring local edits."
  (interactive)
  (total-review--mark nil))

(defun total-review-next-unreviewed (&optional backward)
  "Visit the next unreviewed group, wrapping within the accessible text.

With BACKWARD, visit the preceding group."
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
  "Refresh BUFFER or the current buffer without interrupting editing.

A save can succeed even when Git or SQLite is unavailable.  Remove
stale underlines and report the problem.  An explicit refresh still
raises the original error."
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
  "Refresh after one idle second.

Typing already restarts Emacs's idle clock.  One pending timer
therefore covers a whole sequence of edits."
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

(defun total-review--sync (root &optional path view)
  "Update visiting buffers for ROOT, optionally limited to PATH.

Marking changes only the review bits.  The current buffer can
reuse its VIEW.  Another buffer may have different unsaved edits
and needs its own comparison."
  (let ((source (current-buffer)))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and buffer-file-name (or total-review-mode global-total-review-mode)
                   (string-prefix-p root buffer-file-name)
                   (or (null path) (equal path (file-relative-name buffer-file-name root))))
          (cond ((not (total-review--tracked-p root (file-relative-name buffer-file-name root)))
                 (when total-review-mode (total-review-mode -1)))
                ((and view (eq source buffer) total-review-mode)
                 (total-review--draw view))
                (total-review-mode (total-review--auto-refresh))
                (t (total-review-mode 1))))))))

;;; Tracking

(defun total-review--inspect (root path blob-id size explicit)
  "Return a line count for PATH in ROOT, or a reason to skip it.

A project can contain huge assets.  Check SIZE and the name before
loading BLOB-ID.  An EXPLICIT selection bypasses bulk limits but
still has to look like text."
  (let ((case-fold-search t))
    (cond
     ((and (not explicit) (> size total-review-max-file-size))
      (format "Over size limit (%d bytes)" size))
     ((and (not explicit)
           (cl-some (lambda (pattern) (string-match-p pattern path))
                    total-review-excluded-patterns))
      "Excluded by pattern")
     ((member-ignore-case (or (file-name-extension path) "")
                          total-review-binary-extensions)
      "Binary extension")
     ((string-match-p
       "\0\\(?:binary\0set\\|diff\0unset\\)\0"
       (or (ignore-errors (total-review--git root "check-attr" "--source=HEAD"
                                             "-z" "binary" "diff" "--" path))
           (total-review--git root "check-attr" "-z" "binary" "diff" "--" path)))
      "Git attributes mark this file as binary")
     (t
      (let ((content (total-review--content root blob-id)))
        (cond
         ((string-match-p "\0" content) "Contains NUL bytes")
         ((> (* 50 (cl-count-if (lambda (c) (and (< c 32) (not (memq c '(9 10 12 13)))))
                                content))
             (length content))
          "Frequent control characters")
         ((cl-loop with start = 0
                   for end = (or (string-search "\n" content start) (length content))
                   thereis (> (- end start) 10000)
                   until (= end (length content))
                   do (setq start (1+ end)))
          "Line longer than 10,000 characters")
         (t (total-review--line-count content))))))))

(defun total-review--track (root &optional paths explicit preview)
  "Track PATHS in ROOT and return the skipped paths with their reasons.

Without PATHS, consider every regular file in HEAD.  EXPLICIT means
the user picked one file.  PREVIEW runs the same checks without
adding any files."
  (let ((sizes (make-hash-table :test #'equal))
        (existing 0) pending skipped)
    ;; Count first so the question describes exactly what will change.
    ;;
    ;; Each new file needs only a path, a blob ID and a line count.
    ;; Keep those three values until the user answers, then open the
    ;; write transaction.  No file needs a second inspection.
    (pcase-dolist (`(,path . ,id) (total-review--tree root "HEAD" nil sizes))
      (when (or (null paths) (member path paths))
        (if (total-review--tracked-p root path)
            (cl-incf existing)
          (let ((result (total-review--inspect root path id (gethash path sizes) explicit)))
            (cond ((numberp result) (push (list path id result) pending))
                  (explicit (user-error "%s: %s" path result))
                  (t (push (cons path result) skipped)))))))
    (unless preview
      (cond
       ((null pending)
        (message "No new files to track (%d already tracked, %d skipped)"
                 existing (length skipped)))
       ((or explicit
            (y-or-n-p
             (format "Track %d new file(s) in %s? (%d already tracked, %d skipped) "
                     (length pending) (abbreviate-file-name root) existing (length skipped))))
        (with-sqlite-transaction (total-review--db)
          (pcase-dolist (`(,path ,id ,count) pending)
            (unless (total-review--tracked-p root path)
              (total-review--put root path id (make-bool-vector count nil)))))
        (total-review--sync root)
        (message "Added %d files, %d already tracked, %d skipped"
                 (length pending) existing (length skipped)))))
    (nreverse skipped)))

(defun total-review--show-skipped (skipped)
  "Display SKIPPED paths and the reason each was excluded."
  (with-output-to-temp-buffer "*Total Review exclusions*"
    (unless skipped (princ "No regular files excluded.\n"))
    (pcase-dolist (`(,path . ,reason) skipped)
      (princ (format "%s  —  %s\n" path reason)))))

(defun total-review-list-skipped-project-files ()
  "Show which regular files in HEAD bulk tracking would skip.

Run this again after changing the size limit or exclusion patterns.
The listing leaves review data alone."
  (interactive)
  (total-review--show-skipped (total-review--track (total-review--root) nil nil t)))

(defun total-review-track-project ()
  "Track the reviewable files currently in HEAD.

The set of paths grows only when you ask.  Run this command again
to pick up new files.  Existing reviews are preserved."
  (interactive)
  (when-let* ((skipped (total-review--track (total-review--root))))
    (total-review--show-skipped skipped)))

(defun total-review--dired-paths (root)
  "Return Dired's selected filenames as paths relative to ROOT."
  (mapcar (lambda (filename) (file-relative-name filename root))
          (dired-get-marked-files)))

(defun total-review-track-dired ()
  "Track selected regular files in Dired using the project exclusions."
  (interactive)
  (let ((root (total-review--root)))
    (total-review--track root (total-review--dired-paths root))))

(defun total-review--read-path (root prompt paths &optional multiple)
  "Read one of PATHS in ROOT with PROMPT, defaulting to the visited path.

With MULTIPLE, return a list of distinct paths.  A path can contain
commas, so check that the completion separator won't split any of
the candidates before asking for a selection."
  (unless paths (user-error "No candidate files"))
  (let* ((path (and buffer-file-name (file-relative-name buffer-file-name root)))
         (completion-extra-properties
          (list :annotation-function
                (lambda (candidate)
                  (unless (file-exists-p (expand-file-name candidate root))
                    " (missing)")))))
    (let ((default (and (member path paths) path)))
      (if (not multiple)
          (completing-read prompt paths nil t nil nil default)
        (let ((crm-separator crm-separator))
          (when (cl-some (lambda (name) (string-match-p crm-separator name)) paths)
            (let ((separator
                   (cl-find-if (lambda (sep)
                                 (not (cl-some (lambda (name) (string-search sep name))
                                               paths)))
                               '("|" ";" ":" "#" "@" "~" "^" "!" "·"))))
              (unless separator (user-error "No unused separator.  Select one file at a time"))
              (setq crm-separator (regexp-quote separator)
                    prompt (format "%s(separate with %s) " prompt separator))))
          (delete-dups (completing-read-multiple prompt paths nil t nil nil default)))))))

(defun total-review-track-file ()
  "Track a committed text file even if excluded from bulk tracking."
  (interactive)
  (let* ((root (total-review--root))
         (tree (total-review--tree root "HEAD"))
         (path (total-review--read-path root "Track: " (mapcar #'car tree))))
    (total-review--track root (list path) t)))

(defun total-review--forget (delete &optional scope)
  "Clear saved progress for SCOPE, removing tracking too with DELETE.

A path can have reviews on several branches.  Clear every version
so a later history transfer cannot resurrect old marks.  SCOPE is
t for one path, `multiple' for names chosen together, `dired' for
marked files or nil for the project."
  (let* ((root (total-review--root))
         (action (if delete "Untrack" "Reset"))
         (tracked (total-review--paths root))
         (selected (pcase scope
                     ('dired (cl-intersection tracked (total-review--dired-paths root)
                                              :test #'equal))
                     ('multiple (when tracked
                                  (total-review--read-path root (concat action ": ") tracked t)))
                     ('t (when tracked
                           (list (total-review--read-path root (concat action ": ") tracked))))
                     (_ tracked)))
         ;; A reset has work to do only if some version has a set bit.
         ;;
         ;; An empty review still tracks the path, so always include
         ;; it when the user wants to remove tracking altogether.
         (paths (if delete selected
                  (cl-intersection
                   selected
                   (mapcar #'car (sqlite-select
                                  (total-review--db)
                                  "SELECT DISTINCT path FROM reviews WHERE root=?
                                   AND reviewed<>zeroblob(length(reviewed))" (list root)))
                   :test #'equal)))
         (target (if (and (memq scope '(t multiple)) (length= paths 1)) (car paths)
                   (format "%d file(s) in %s" (length paths) (abbreviate-file-name root)))))
    (cond
     ((null paths) (message "Nothing to %s" (downcase action)))
     ((yes-or-no-p (format (if delete "Untrack %s and erase all review history? "
                             "Reset all review history for %s? ") target))
      (with-sqlite-transaction (total-review--db)
        (dolist (path paths)
          (sqlite-execute (total-review--db)
                          (if delete "DELETE FROM reviews WHERE root=? AND path=?"
                            "UPDATE reviews SET reviewed=zeroblob(length(reviewed))
                             WHERE root=? AND path=?")
                          (list root path))))
      (total-review--sync root (and (length= paths 1) (car paths)))))))

(defun total-review-reset-dired ()
  "Clear all versions of selected files in Dired and keep tracking them."
  (interactive)
  (total-review--forget nil 'dired))

(defun total-review-untrack-dired ()
  "Remove selected files in Dired from tracking along with their reviews."
  (interactive)
  (total-review--forget t 'dired))

(defun total-review-reset-file (&optional multiple)
  "Clear progress for a tracked path, even if missing.

With a prefix argument MULTIPLE, select several tracked paths by
name and confirm the whole selection once."
  (interactive "P")
  (total-review--forget nil (if multiple 'multiple t)))

(defun total-review-untrack-file (&optional multiple)
  "Remove a tracked path and its history, even if missing.

With a prefix argument MULTIPLE, select several tracked paths by
name and confirm the whole selection once."
  (interactive "P")
  (total-review--forget t (if multiple 'multiple t)))

(defun total-review-reset-project ()
  "Clear progress across all versions and keep tracking the same paths."
  (interactive)
  (total-review--forget nil))

(defun total-review-untrack-project ()
  "Remove all tracked paths and history for this project."
  (interactive)
  (total-review--forget t))

(defun total-review-untrack-missing-files ()
  "Offer to forget paths absent from the current working tree.

A branch change can temporarily hide files.  Review the list before
confirming removal of their history across branches."
  (interactive)
  (let* ((root (total-review--root))
         (missing (cl-remove-if (lambda (path) (file-exists-p (expand-file-name path root)))
                                (total-review--paths root))))
    (if (null missing)
        (message "No missing files")
      (with-output-to-temp-buffer "*Missing review files*"
        (dolist (path missing) (princ path) (terpri)))
      (when (yes-or-no-p (format "Untrack these %d missing files? " (length missing)))
        (with-sqlite-transaction (total-review--db)
          (dolist (path missing)
            (sqlite-execute (total-review--db)
                            "DELETE FROM reviews WHERE root=? AND path=?"
                            (list root path))))
        (total-review--sync root)))))

;;; Project progress

(defun total-review--project-reviews (root function)
  "Call FUNCTION with the path, blob ID and review for each tracked file.

Both the report and random navigation start with committed lines.
A single tree listing identifies the versions in HEAD.  Only new
versions need Git contents to initialize their review.

Return (ABSENT ERRORS) so one unreadable review need not hide
the rest of the project."
  (let ((tree (make-hash-table :test #'equal)) absent errors)
    (pcase-dolist (`(,path . ,id) (total-review--tree root "HEAD"))
      (puthash path id tree))
    (with-sqlite-transaction (total-review--db)
      (dolist (path (total-review--paths root))
        (if-let* ((id (gethash path tree)))
            (when-let* ((bits (condition-case err
                                  (total-review--head-review root path id)
                                (error
                                 (push (format "%s — %s" path (error-message-string err))
                                       errors)
                                 nil))))
              (funcall function path id bits))
          (push path absent))))
    (list (nreverse absent) (nreverse errors))))

;;; Project navigation

(defun total-review--pending-lines (root filename id bits)
  "Find the working lines in FILENAME still awaiting review.

A committed line can disappear during editing.  Compare blob ID
in ROOT with the live buffer when possible.  Only unchanged lines
with clear review BITS can be visited."
  (let ((buffer (get-file-buffer filename)))
    (when (or buffer (and (file-regular-p filename) (file-readable-p filename)
                          (file-in-directory-p filename root)))
      (let* ((content (total-review--content root id))
             (working (if buffer
                          (with-current-buffer buffer
                            (save-restriction
                              (widen)
                              (buffer-substring-no-properties (point-min) (point-max))))
                        (with-temp-buffer
                          (insert-file-contents filename)
                          (buffer-string))))
             (line-map (total-review--line-map content working)))
        (unless (= (length bits) (total-review--line-count content))
          (error "Review length disagrees with HEAD for %s" filename))
        (cl-loop for old across line-map for line from 1
                 when (and old (not (aref bits (1- old)))) collect line)))))

(defun total-review--random-target (root)
  "Choose a (filename . line) uniformly among eligible lines in ROOT.

Imagine numbering all pending lines across the project.  We can
pick a number and locate its file using only the counts in SQLite.
The actual line numbers can wait until we know which file to open."
  (let ((total 0) candidates target)
    (let ((errors
           (cadr (total-review--project-reviews
                  root (lambda (path id bits)
                         (let ((n (- (length bits) (bool-vector-count-population bits))))
                           (when (> n 0)
                             (cl-incf total n)
                             (push (list n (expand-file-name (concat "./" path) root)
                                         id bits nil) candidates))))))))
      (when errors (message "Skipped %d unreadable reviews" (length errors))))
    (while (and (> total 0) (not target))
      (let ((index (random total))
            (rest candidates))
        (while (>= index (caar rest))
          (cl-decf index (caar rest))
          (setq rest (cdr rest)))
        ;; Some of the file's pending lines may be gone.
        ;;
        ;; Give each surviving line one slot at the front of this
        ;; file's range.  If we picked an empty slot, discard all
        ;; empty slots for this file and draw again across the project.
        ;; Each retry reduces TOTAL and keeps the remaining odds equal.
        (pcase-let* ((`(,count ,filename ,id ,bits ,cached) (car rest))
                     (lines (or cached (total-review--pending-lines root filename id bits))))
          (if-let* ((line (nth index lines)))
              (setq target (cons filename line))
            (cl-decf total (- count (length lines)))
            (setcar rest (list (length lines) filename id bits lines))))))
    (or target (user-error "No unchanged unreviewed lines to visit"))))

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
  (let ((filename (expand-file-name (concat "./" (button-get button 'path)))))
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
  "Rebuild the report in the current buffer.

Each row holds the numbers shown in the report followed by the
relative path.  Keeping numbers unformatted until the last step
lets us sort percentages and counts by their actual values."
  (let* ((inhibit-read-only t)
         (root default-directory)
         (total 0) (done 0) rows
         (diagnostics
          (total-review--project-reviews
           root (lambda (path _id bits)
                  (let ((n (length bits)) (k (bool-vector-count-population bits)))
                    (cl-incf total n)
                    (cl-incf done k)
                    (push (vector k (- n k) n (if (zerop n) 100.0 (/ (* 100.0 k) n))
                                  path) rows)))))
         (absent (car diagnostics))
         (errors (cadr diagnostics))
         (progress (if (zerop total) 100.0 (/ (* 100.0 done) total)))
         (width (max 8 (length (number-to-string total))))
         (numbers (format "%%%dd  %%%dd  %%%dd  %%8.2f%%%%  " width width width))
         (rule (concat (make-string (+ (* 3 width) 44) ?-) "\n"))
         (column total-review--sort-column))
    (setq rows (sort rows (lambda (a b)
                            (let ((x (aref a column)) (y (aref b column)))
                              (if (equal x y) (string< (aref a 4) (aref b 4))
                                (funcall (if (= column 4) #'string< #'<)
                                         (if total-review--descending y x)
                                         (if total-review--descending x y)))))))
    (erase-buffer)
    (insert (propertize "Total Review\n\n" 'face 'bold)
            "Project:   " (abbreviate-file-name root) "\n"
            "Database:  " (abbreviate-file-name total-review-database-file) "\n\n"
            (format "Tracked files: %d" (+ (length rows) (length absent) (length errors)))
            (if (or absent errors) (format " (%d included in totals)" (length rows)) "")
            "\n"
            (format "Reviewed:      %d / %d lines (%.2f%%)\n" done total progress)
            (format "Remaining:     %d lines\n" (- total done)))
    (when absent (insert (format "Absent from HEAD: %d\n" (length absent))))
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
    (pcase-dolist (`[,reviewed ,pending ,count ,percent ,path] rows)
      (insert (format numbers reviewed pending count percent))
      (insert-text-button (string-replace "\n" "\\n" path)
                          'path path 'action #'total-review--visit 'follow-link t)
      (insert "\n"))
    (insert rule (format numbers done (- total done) total progress) "Totals\n")
    (when absent
      (insert "\nTracked files absent from HEAD\n")
      (dolist (path absent) (insert "  " (string-replace "\n" "\\n" path) "\n")))
    (when errors
      (insert "\nErrors excluded from totals\n")
      (dolist (problem errors) (insert "  " problem "\n")))
    (goto-char (point-min))
    (set-buffer-modified-p nil)))

(defun total-review-report ()
  "Show committed review progress for this Git project.

Local edits leave the totals alone.  Choose a heading to sort,
or a path to visit its first unreviewed group.  Use `revert-buffer'
to refresh the report without losing the sort order."
  (interactive)
  (let ((root (total-review--root)))
    (pop-to-buffer (get-buffer-create (format "*Total Review %s*" root)))
    (unless (eq major-mode 'special-mode) (special-mode))
    (setq default-directory root)
    (setq-local revert-buffer-function #'total-review--render-report)
    (total-review--render-report)))

(provide 'total-review)
;;; total-review.el ends here
