;;; total-review.el --- Total Reviews, Not Total Rewrites -*- lexical-binding: t; -*-

;;; Commentary:
;; TODO

;;; Code:

(require 'cl-lib)

(define-minor-mode total-review-mode
  "Track and highlight lines needing review."
  :lighter " TRev"
  (if total-review-mode
      (total-review--create-overlays)
    (total-review--clear-overlays)))

(defvar-local total-review--flags nil
  "Tracks which lines in the local buffer have been reviewed.")

(defun total-review--initialize-flags ()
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
  (when total-review-mode (total-review--create-overlays)))

(defun total-review-mark-unreviewed ()
  "Mark the current line as unreviewed."
  (interactive)
  (total-review--initialize-flags)
  (unless (zerop (total-review--line-count))
    (aset total-review--flags (total-review--current-line-index) ?0))
  (when total-review-mode (total-review--create-overlays)))

(defun total-review-progress ()
  "Display review progress."
  (interactive)
  (total-review--initialize-flags)
  (message (total-review--format-progress total-review--flags)))

(provide 'total-review)

;;; total-review.el ends here
