;;; total-review.el --- Total Reviews, Not Total Rewrites -*- lexical-binding: t; -*-

;;; Commentary:
;; TODO

;;; Code:

(require 'cl-lib)
(require 'sqlite)

(define-minor-mode total-review-mode
  "Track and highlight lines needing review."
  :lighter " TRev"
  (if total-review-mode
      (total-review--create-overlays)
    (total-review--clear-overlays)))

(defcustom total-review-database-location
  (file-name-concat user-emacs-directory "total-review/" "total-review.sqlite")
  "The location of the SQLite database that stores which lines have
  been reviewed.")

(defvar-local total-review--flags nil
  "Tracks which lines in the local buffer have been reviewed.")

(defun total-review--db-initialize (db)
  "Ensure the database DB has an appropriate table."
  (sqlite-execute db "CREATE TABLE IF NOT EXISTS trflags (
    project_root TEXT NOT NULL,
    project_file TEXT NOT NULL,
    blob         TEXT NOT NULL,
    flags        TEXT NOT NULL,
    PRIMARY KEY (project_root, project_file, blob)
    );"))

(defun total-review--db-save (db root file blob flags)
  "Persist ROOT FILE BLOB and FLAGS to the database."
  (sqlite-execute db "INSERT INTO trflags
    (project_root, project_file, blob, flags)
    VALUES (?, ?, ?, ?)
    ON CONFLICT (project_root, project_file, blob)
    DO UPDATE SET flags = excluded.flags"
                  (list root file blob flags)))

(defun total-review--db-load (db root file blob)
  "Load and return the flags for ROOT FILE BLOB."
  (caar (sqlite-select db "SELECT flags FROM trflags
    WHERE project_root = ? AND project_file = ? AND blob = ?"
                       (list root file blob))))

(defun total-review--call-with-db (filename function)
  "Call FUNCTION with the database at FILENAME.

If FILENAME is nil, then it will be an in-memory database.

The database is initialized before FUNCTION receives it."
  (let ((db (sqlite-open filename)))
    (unwind-protect
        (progn
          (total-review--db-initialize db)
          (funcall function db))
      (sqlite-close db))))

(defun total-review--save-flags (flags)
  "Save `total-review--flags' to database."
  (cl-destructuring-bind (root file blob) (total-review--git-attributes)
    (when (and root file blob)
      (total-review--call-with-db
       total-review-database-location
       (lambda (db)
         (total-review--db-save db root file blob flags))))))

(defun total-review--load-flags ()
  "Load and return `total-review--flags' from database."
  (cl-destructuring-bind (root file blob) (total-review--git-attributes)
    (when (and root file blob)
      (total-review--call-with-db
       total-review-database-location
       (lambda (db)
         (total-review--db-load db root file blob))))))

(defun total-review--git-output (&rest args)
  "Run a git command and return its output as a string.

If the git command has a non-zero exit-code, return nil."
  (with-temp-buffer
    (let ((exit-code (apply #'call-process "git" nil t nil args)))
      (when (equal exit-code 0)
        (string-trim (buffer-string))))))

(defun total-review--git-root ()
  "Return the root of the git project for the current buffer as a string.

Returns nil if the current buffer is not part of a git project."
  (let ((root (total-review--git-output "rev-parse" "--show-toplevel")))
    (when root
      (file-truename root))))

(defun total-review--git-relative-path ()
  "Return the relative path to the current buffer from the git root.

See: `total-review--git-root'.

Return nil if the current buffer is not part of a git project."
  (let ((git-root (total-review--git-root)))
    (when (and buffer-file-name git-root)
      (file-relative-name (file-truename buffer-file-name) git-root))))

(defun total-review--git-blob ()
  "Return the git blob id of the currently committed version of the current buffer.

Return nil if the current buffer is not part of a git project."
  (let ((relative-file (total-review--git-relative-path)))
    (when relative-file
      (total-review--git-output "rev-parse" (concat "HEAD:" relative-file)))))

(defun total-review--git-attributes ()
  "Return git project root, relative file path, and blob for current buffer.

Some of these values may be nil for files not in a git project."
  (list (total-review--git-root)
        (total-review--git-relative-path)
        (total-review--git-blob)))

(defun total-review--initialize-flags ()
  "Initialize the local buffer's flags if they are not already initialized.

The `total-review--flags' variable is used to track which lines have
been reviewed."
  (unless total-review--flags
    (let ((flags (total-review--load-flags)))
      (setq-local total-review--flags (if flags flags (total-review--make-flags))))))

(defun total-review--line-count ()
  "Return line count of current buffer."
  ;; TODO: Handle narrowed buffers
  (count-lines (point-min) (point-max)))

(defun total-review--current-line-index ()
  "Return the 0-based index of the current line."
  (1- (min (total-review--line-count) (line-number-at-pos nil t))))

(defun total-review--make-flags ()
  "Return a string of unreviewed flags for the current buffer."
  (make-string (total-review--line-count) ?0))

(defun total-review--reviewed-count (flags)
  "Return the number of reviewed FLAGS.

FLAGS are stored in buffer-local `total-review--flags'."
  (cl-count ?1 flags))

(defun total-review--format-progress (flags)
  "Return a human readable progress string based on FLAGS.

FLAGS are stored in buffer-local total-review--flags'."
  (let ((reviewed (total-review--reviewed-count flags))
        (total (length flags)))
    (if (= 0 total)
        "Reviewed 0 / 0 lines (100.0%), 0 pending"
      (format "Reviewed %d / %d lines (%2.1f%%), %d pending"
              reviewed
              total
              (* 100 (/ (float reviewed) total))
              (- total reviewed)))))

(defun total-review--create-overlays ()
  "Create to highlight unreviewed lines.

Unreviewed lines are determined based on `total-review--flags'."
  (total-review--initialize-flags)
  (total-review--clear-overlays)
  (save-excursion
    (goto-char (point-min))
    (dotimes (line-idx (total-review--line-count))
      (when (= (aref total-review--flags line-idx) ?0)
        (let ((ov (make-overlay (line-beginning-position) (line-end-position) nil t nil)))
          (overlay-put ov 'face '(:underline t))
          (overlay-put ov 'total-review t)))
      (forward-line))))

(defun total-review--clear-overlays ()
  "Clear the total-review related overlays and highlights."
  (remove-overlays (point-min) (point-max) 'total-review t))

(defun total-review-mark-reviewed ()
  "Mark the current line as reviewed."
  (interactive)
  (total-review--initialize-flags)
  (unless (zerop (total-review--line-count))
    (aset total-review--flags (total-review--current-line-index) ?1))
  (total-review--save-flags total-review--flags)
  (when total-review-mode (total-review--create-overlays)))

(defun total-review-mark-unreviewed ()
  "Mark the current line as unreviewed."
  (interactive)
  (total-review--initialize-flags)
  (unless (zerop (total-review--line-count))
    (aset total-review--flags (total-review--current-line-index) ?0))
  (total-review--save-flags total-review--flags)
  (when total-review-mode (total-review--create-overlays)))

(defun total-review-progress ()
  "Display review progress."
  (interactive)
  (total-review--initialize-flags)
  (message (total-review--format-progress total-review--flags)))

(provide 'total-review)

;;; total-review.el ends here
