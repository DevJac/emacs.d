;;; total-review.el --- Total Reviews, Not Total Rewrites -*- lexical-binding: t; -*-

;;; Commentary:
;; TODO

;;; Code:

(require 'cl-lib)

(defvar-local total-review--flags nil
  "Tracks which lines in the local buffer have been reviewed.")

(defun total-review--ensure-flags ()
  "Initialize the local buffer's flags if they are not already initialized.

The `total-review--flags' variable is used to track which lines have
been reviewed."
  (unless total-review--flags
    (setq-local total-review--flags (total-review--make-flags))))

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
  "Return the number of reviewed flags."
  (cl-count ?1 flags))

(defun total-review--unreviewed-count (flags)
  "Return the number of unreviewed flags."
  (cl-count ?0 flags))

(defun total-review--format-progress (flags)
  "Return a human readable progress string."
  (let ((reviewed (total-review--reviewed-count flags))
        (total (length flags)))
    (if (= 0 total)
        "Reviewed 0 / 0 lines (100.0%), 0 pending"
      (format "Reviewed %d / %d lines (%2.1f%%), %d pending"
              reviewed
              total
              (* 100 (/ (float reviewed) total))
              (- total reviewed)))))

(defun total-review-mark-reviewed ()
  "Mark the current line as reviewed."
  (interactive)
  (total-review--ensure-flags)
  (unless (zerop (total-review--line-count))
    (aset total-review--flags (total-review--current-line-index) ?1)))

(defun total-review-mark-unreviewed ()
  "Mark the current line as unreviewed."
  (interactive)
  (total-review--ensure-flags)
  (unless (zerop (total-review--line-count))
    (aset total-review--flags (total-review--current-line-index) ?0)))

(defun total-review-progress ()
  "Display review progress."
  (interactive)
  (total-review--ensure-flags)
  (message (total-review--format-progress total-review--flags)))

(provide 'total-review)

;;; total-review.el ends here
