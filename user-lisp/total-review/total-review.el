;;; total-review.el --- Review committed lines in Git projects -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1"))
;; Version: 1.2

;;; Commentary:

;; A review can take longer than the code stays the same.
;;
;; Suppose you reviewed lines 1 through 20 yesterday.  Today someone
;; inserted a line at the top.  Lines 2 through 21 are still familiar.
;; Total Review uses Git to find those lines and SQLite to remember them.
;;
;; Start with M-x total-review-track-project or M-x total-review-track-file.
;;
;; Tracking selects paths once.  Enable global-total-review-mode to see
;; what remains.  Use total-review-mark-reviewed on a line or region.
;; Try total-review-random-project when you have no particular starting
;; point in mind.  Use total-review-report for a project overview.
;;
;; Reviews belong to committed versions.
;;
;; You can keep editing as you review.  A local change has no matching
;; line in HEAD, so it gets no underline and marking skips it.  Once you
;; commit, it becomes a new line to review.
;;
;; Requires Emacs 29.1 or newer with SQLite, Git and local UTF-8 files.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'dired)
(require 'sqlite)
(require 'subr-x)
(require 'tabulated-list)

;; Names describe what variables hold.
;;
;; A project has a root (absolute directory string with trailing slash).
;; A path is relative to that root.  A filename is an absolute string.
;; A revision names a commit.  A blob-id is the full Git object name
;; of committed content.  Content is text.  A buffer is an Emacs object.
;;
;; The db is an open SQLite connection.  A row describes one version
;; of one path.  Reviewed is a bool-vector and packed is a byte string.
;; Lines start at one.  Vector indices start at zero.  A line-map holds
;; old line numbers or nil.  Prefixes like old- and head- qualify a name
;; without changing its type.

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

Each run of unreviewed lines shares a face overlay.  An empty
line has no glyph to underline, so display one extra space there
without changing the text or splitting the navigation group."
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
          (dotimes (i (1+ (length line-map)))
            (let ((line (and (< i (length line-map)) (aref line-map i))))
              (if (and line (not (aref reviewed (1- line))))
                  (progn
                    (unless beg (push (setq beg (point)) starts))
                    (when (eolp)
                      (let ((overlay (make-overlay (point) (1+ (point)))))
                        (overlay-put overlay 'total-review t)
                        (overlay-put overlay 'before-string
                                     (propertize " " 'face face)))))
                (when beg
                  (let ((overlay (make-overlay beg (point))))
                    (overlay-put overlay 'total-review t)
                    (overlay-put overlay 'face face))
                  (setq beg nil))))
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

(defun total-review--read-path (root prompt paths)
  "Read one of PATHS in ROOT with PROMPT, defaulting to the visited path."
  (unless paths (user-error "No candidate files"))
  (let* ((path (and buffer-file-name (file-relative-name buffer-file-name root)))
         (completion-extra-properties
          (list :annotation-function
                (lambda (candidate)
                  (unless (file-exists-p (expand-file-name candidate root))
                    " (missing)")))))
    (completing-read prompt paths nil t nil nil (and (member path paths) path))))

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
t for one path, `dired' for selected paths or nil for the project."
  (let* ((root (total-review--root))
         (action (if delete "Untrack" "Reset"))
         (tracked (total-review--paths root))
         (selected (pcase scope
                     ('dired (cl-intersection tracked (total-review--dired-paths root)
                                              :test #'equal))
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
         (target (if (eq scope t) (car paths)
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
      (total-review--sync root (and (eq scope t) (car paths)))))))

(defun total-review-reset-dired ()
  "Clear all versions of selected files in Dired and keep tracking them."
  (interactive)
  (total-review--forget nil 'dired))

(defun total-review-untrack-dired ()
  "Remove selected files in Dired from tracking along with their reviews."
  (interactive)
  (total-review--forget t 'dired))

(defun total-review-reset-file ()
  "Clear progress for a tracked path, even if missing."
  (interactive)
  (total-review--forget nil t))

(defun total-review-untrack-file ()
  "Remove a tracked path and its history, even if missing."
  (interactive)
  (total-review--forget t t))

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

;;; Project navigation

(defun total-review-random-project ()
  "Visit a random unreviewed line in this project.

A file with ten lines left should be ten times as likely to come
up as a file with one.  Count only lines still present and unchanged
in the working copy, including unsaved edits in visiting buffers."
  (interactive)
  (let* ((root (total-review--root))
         (tracked (make-hash-table :test #'equal))
         (seen 0) target line)
    (dolist (path (total-review--paths root)) (puthash path t tracked))
    (pcase-dolist (`(,path . ,id) (total-review--tree root "HEAD"))
      (when (gethash path tracked)
        (let* ((filename (expand-file-name (concat "./" path) root))
               (buffer (get-file-buffer filename))
               (bits (total-review--head-review root path id)))
          (when (and (< (bool-vector-count-population bits) (length bits))
                     (or buffer (and (file-regular-p filename) (file-readable-p filename)
                                     (file-in-directory-p filename root))))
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
                (error "Review length disagrees with HEAD for %s" path))
              ;; Keep one choice as we scan.
              ;;
              ;; The first eligible line wins automatically.  The second
              ;; replaces it half the time, the third a third of the time,
              ;; and so on.  Each line ends up equally likely to survive.
              (dotimes (i (length line-map))
                (let ((old (aref line-map i)))
                  (when (and old (not (aref bits (1- old)))
                             (zerop (random (cl-incf seen))))
                    (setq target filename line (1+ i))))))))))
    (unless target (user-error "No unchanged unreviewed lines to visit"))
    (find-file target)
    (unless total-review-mode (total-review-mode 1))
    (widen)
    (goto-char (point-min))
    (forward-line (1- line))))

;;; Reporting

(defun total-review--visit (button)
  "Visit the report path at BUTTON and show its first outstanding group."
  (let ((filename (expand-file-name (button-get button 'path))))
    (unless (file-regular-p filename) (user-error "Missing working file"))
    (find-file filename)
    (unless total-review-mode (total-review-mode 1))
    (when-let* ((beg (car (total-review-refresh))))
      (goto-char beg))))


(defun total-review--report-entries ()
  "Build the sortable rows and project totals for the report.

Progress describes HEAD.  A path absent from this commit stays
tracked but contributes no lines to the total."
  (let ((root default-directory)
        (tree (make-hash-table :test #'equal))
        (total 0) (done 0) rows)
    (pcase-dolist (`(,path . ,blob-id) (total-review--tree root "HEAD"))
      (puthash path blob-id tree))
    (with-sqlite-transaction (total-review--db)
      (dolist (path (total-review--paths root))
        (if-let* ((blob-id (gethash path tree))
                  (reviewed (total-review--head-review root path blob-id)))
            (let ((n (length reviewed))
                  (k (bool-vector-count-population reviewed)))
              (cl-incf total n)
              (cl-incf done k)
              (push (list path (vector (list (string-replace "\n" "\\n" path)
                                             'path path 'action #'total-review--visit)
                                       (number-to-string n) (number-to-string k)
                                       (number-to-string (- n k))
                                       (format "%.1f%%" (if (zerop n) 100.0 (/ (* 100.0 k) n)))))
                    rows))
          (push (list path (vector (string-replace "\n" "\\n" path) "-" "-" "-" "Absent")) rows))))
    (setq-local mode-line-process
                (format " %d files | %d lines | %d reviewed | %d left | %.1f%%%%"
                        (length rows) total done (- total done)
                        (if (zerop total) 100.0 (/ (* 100.0 done) total))))
    (nreverse rows)))

(defun total-review--numeric-sort (column)
  "Return a comparison function for numeric COLUMN in the report."
  (lambda (a b)
    (< (string-to-number (aref (cadr a) column))
       (string-to-number (aref (cadr b) column)))))

(defun total-review-report ()
  "Show a sortable project report with totals in the mode line.

Each path is a button leading to its first unreviewed group.
Use the standard tabulated list refresh command to update the report."
  (interactive)
  (let ((root (total-review--root)))
    (pop-to-buffer (get-buffer-create (format "*Total Review %s*" root)))
    (tabulated-list-mode)
    (setq default-directory root
          tabulated-list-format
          `[("Path" 46 t) ("Lines" 9 ,(total-review--numeric-sort 1))
            ("Reviewed" 10 ,(total-review--numeric-sort 2))
            ("Unreviewed" 12 ,(total-review--numeric-sort 3))
            ("Progress" 10 ,(total-review--numeric-sort 4))]
          tabulated-list-entries #'total-review--report-entries)
    (tabulated-list-init-header)
    (tabulated-list-print)))

(provide 'total-review)
;;; total-review.el ends here
