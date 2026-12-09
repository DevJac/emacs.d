;;; total-review-tests.el --- ERT tests for Total Review  -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'recentf)
(require 'saveplace)
(require 'total-review)

(defvar total-review-tests--sources nil
  "Temporary source directory for the current test sandbox.")

(defun total-review-tests--recentf-exclusions (&rest directories)
  "Return Recentf exclusions for files under DIRECTORIES."
  (mapcar (lambda (directory)
            (concat "\\`" (regexp-quote
                           (file-name-as-directory
                            (recentf-expand-file-name directory)))))
          (delete-dups (append directories (mapcar #'file-truename directories)))))

(defmacro total-review-tests--sandbox (&rest body)
  "Execute BODY with temporary review data and global mode initially off."
  (declare (indent 0) (debug t))
  (let ((was-enabled (make-symbol "was-enabled")))
    `(let ((,was-enabled global-total-review-mode))
       (unwind-protect
           (progn
             (when ,was-enabled
               (global-total-review-mode -1))
             (let* ((total-review-directory (make-temp-file "total-review-db-" t))
                    (total-review-profile "default")
                    (total-review-tests--sources (make-temp-file "total-review-src-" t)))
               (unwind-protect
                   (let ((recentf-exclude
                          (append (total-review-tests--recentf-exclusions
                                   total-review-directory total-review-tests--sources)
                                  recentf-exclude))
                         ;; Keep Save Place enabled without using the user's history.
                         (save-place-alist nil)
                         (save-place-loaded t)
                         (save-place-file
                          (expand-file-name "places" total-review-directory))
                         (make-backup-files nil)
                         (auto-save-default nil))
                     (save-window-excursion
                       ,@body))
                 (when global-total-review-mode
                   (global-total-review-mode -1))
                 (delete-directory total-review-directory t)
                 (delete-directory total-review-tests--sources t))))
         ;; Re-enable against the caller's database and profile, not the sandbox.
         (when ,was-enabled
           (global-total-review-mode 1))))))

(defun total-review-tests--write (path text)
  "Write TEXT to PATH, returning PATH."
  (make-directory (file-name-directory path) t)
  (with-temp-file path (insert text))
  path)

(defun total-review-tests--working-flags ()
  "Return the working-line flags from synchronizing the current buffer."
  (plist-get (total-review--sync) :working))

(defun total-review-tests--baseline-flags ()
  "Return the baseline flags from synchronizing the current buffer."
  (plist-get (total-review--sync) :baseline))

(defun total-review-tests--highlighted-lines ()
  "Return the one-based line numbers covered by Total Review overlays."
  (save-excursion
    (goto-char (point-min))
    (cl-loop for line from 1
             while (< (point) (point-max))
             when (cl-some (lambda (ov) (overlay-get ov 'total-review-overlay))
                           (overlays-at (point)))
             collect line
             do (forward-line 1))))

(ert-deftest total-review-transfer-insertion ()
  (should (equal (total-review--transfer "101" 4 '((1 0 2 1)))
                 "1001")))

(ert-deftest total-review-transfer-deletion ()
  (should (equal (total-review--transfer "101" 2 '((2 1 1 0)))
                 "11")))

(ert-deftest total-review-transfer-replacement ()
  (should (equal (total-review--transfer "111" 3 '((2 1 2 1)))
                 "101")))

(ert-deftest total-review-transfer-all-inserted ()
  (should (equal (total-review--transfer "" 2 '((0 0 1 2)))
                 "00")))

(ert-deftest total-review-transfer-all-deleted ()
  (should (equal (total-review--transfer "11" 0 '((1 2 0 0)))
                 "")))

(ert-deftest total-review-transfer-invalid-diff ()
  (should-error (total-review--transfer "111" 4 '((1 1 3 1)))))

(ert-deftest total-review-final-newline-and-empty-file ()
  (with-temp-buffer
    (should (= (total-review--line-count) 0))
    (insert "one\n")
    (should (= (total-review--line-count) 1))
    (insert "two")
    (should (= (total-review--line-count) 2))))

(ert-deftest total-review-live-sync ()
  "The snapshot follows edits while preserving unchanged review flags."
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "sample.el" total-review-tests--sources)
                  "alpha\nbeta\ngamma\n"))
           (buffer (find-file-noselect path)))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (should (equal (total-review-tests--working-flags) "000"))
            (forward-line 1)
            (total-review-mark-reviewed)
            (should (equal (total-review-tests--working-flags) "010"))
            (goto-char (point-min))
            (insert "new\n")
            (should (equal (total-review-tests--working-flags) "0010"))
            (goto-char (point-min))
            (forward-line 2)
            (insert "changed-")
            (should (equal (total-review-tests--working-flags) "0000"))
            (should (equal
                     (plist-get (total-review--load (total-review--path)) :flags)
                     "0000")))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-mark-and-unmark-deactivate-region ()
  "Marking and unmarking preserve text, point and mark, but clear selection."
  (total-review-tests--sandbox
    (let* ((text "alpha\nbeta\ngamma\n")
           (path (total-review-tests--write
                  (expand-file-name "sample.el" total-review-tests--sources)
                  text))
           (buffer (find-file-noselect path)))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (let ((transient-mark-mode t))
              (goto-char (point-min))
              (set-mark (point))
              (forward-line 2)
              (activate-mark)
              (let ((saved-point (point))
                    (saved-mark (mark)))
                (should (use-region-p))
                (total-review-mark-reviewed)
                (should-not mark-active)
                (should (= (point) saved-point))
                (should (= (mark) saved-mark))
                (should (equal (total-review-tests--baseline-flags) "110"))
                (activate-mark)
                (should (use-region-p))
                (total-review-mark-unreviewed)
                (should-not mark-active)
                (should (= (point) saved-point))
                (should (= (mark) saved-mark))
                (should (equal (total-review-tests--baseline-flags) "000"))
                (should (equal (buffer-string) text)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest total-review-mark-and-unmark-error-preserve-region ()
  "An unsuccessful operation must not deactivate the selection."
  (with-temp-buffer
    (insert "alpha\nbeta\n")
    (let ((transient-mark-mode t))
      (set-mark (point-min))
      (activate-mark)
      (cl-letf (((symbol-function 'total-review--set-lines)
                 (lambda (&rest _) (user-error "Test error"))))
        (dolist (command '(total-review-mark-reviewed total-review-mark-unreviewed))
          (should-error (funcall command) :type 'user-error)
          (should (use-region-p)))))))

(ert-deftest total-review-untrack-preserves-review-data-and-highlights ()
  "Untracking changes scope only; retracking restores progress."
  (total-review-tests--sandbox
    (let* ((text "alpha\nbeta\n")
           (path (total-review-tests--write
                  (expand-file-name "sample.el" total-review-tests--sources) text))
           (buffer (find-file-noselect path)))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mode 1)
            (total-review-mark-reviewed)
            (let* ((canonical (total-review--path))
                   (project-key (total-review--project-key canonical))
                   (state (total-review--load canonical project-key))
                   (snapshot (plist-get state :snapshot)))
              (cl-letf (((symbol-function 'yes-or-no-p)
                         (lambda (&rest _) (ert-fail "Untracking is nondestructive"))))
                (should (total-review-untrack)))
              (should (equal (plist-get (total-review--load canonical project-key) :snapshot) snapshot))
              (should-not (plist-get (total-review--load canonical) :tracked))
              (should-not (plist-get (total-review--collect project-key) :entries))
              (should total-review-mode)
              (should (equal (total-review-tests--working-flags) "10"))
              (should (cl-some (lambda (ov) (overlay-get ov 'total-review-overlay))
                               (overlays-in (point-min) (point-max))))
              (total-review-track)
              (should (plist-get (total-review--load canonical) :tracked))
              (should (= (plist-get (total-review--collect project-key) :reviewed) 1))
              (should (equal (buffer-string) text))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest total-review-forget-cancel-preserves-everything ()
  "Declining confirmation leaves tracking and highlighting unchanged."
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "sample.el" total-review-tests--sources)
                  "alpha\nbeta\n"))
           (buffer (find-file-noselect path)))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mode 1)
            (let* ((canonical (total-review--path))
                   (project-key (total-review--project-key canonical))
                   (state (total-review--load canonical project-key))
                   (snapshot (plist-get state :snapshot)))
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
                (should-not (total-review-forget)))
              (should (equal (total-review--load canonical project-key) state))
              (should (equal (plist-get state :snapshot) snapshot))
              (should (total-review--load canonical project-key))
              (should total-review-mode)
              (should (cl-some
                       (lambda (ov) (overlay-get ov 'total-review-overlay))
                       (overlays-in (point-min) (point-max))))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest total-review-untrack-untracked-file-errors ()
  "An untracked file cannot be accidentally removed by this command."
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "sample.el" total-review-tests--sources)
                  "alpha\n"))
           (buffer (find-file-noselect path)))
      (unwind-protect
          (with-current-buffer buffer
            (cl-letf (((symbol-function 'yes-or-no-p)
                       (lambda (&rest _)
                         (ert-fail "Should not prompt for an untracked file"))))
              (should-error (total-review-untrack) :type 'user-error))
            (should (file-exists-p path)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest total-review-untrack-preserves-other-profiles ()
  "Untracking in one profile does not delete another profile's data."
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "sample.el" total-review-tests--sources)
                  "alpha\nbeta\n"))
           (buffer (find-file-noselect path)))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mark-reviewed)
            (let* ((canonical (total-review--path))
                   (default-project-key (total-review--project-key canonical))
                   (default-state (total-review--load canonical)))
              (let ((total-review-profile "second-pass"))
                (total-review-track)
                (should (equal (plist-get (total-review--load canonical) :flags)
                               "00"))
                (total-review-untrack)
                (should-not (plist-get (total-review--load canonical) :tracked)))
              (should (equal (total-review--project-key canonical)
                             default-project-key))
              (should (equal (total-review--load canonical) default-state))
              (should (equal (total-review-tests--working-flags) "10"))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest total-review-deleted-file-forgotten-on-collect ()
  "A missing file is removed from the active database on the next scan."
  (total-review-tests--sandbox
    (let* ((missing (total-review-tests--write
                     (expand-file-name "missing.el" total-review-tests--sources)
                     "one\ntwo\n"))
           (survivor (total-review-tests--write
                      (expand-file-name "survivor.el" total-review-tests--sources)
                      "three\n")))
      (total-review--track-path missing)
      (total-review--track-path survivor)
      (let ((project-key (total-review--project-key missing)))
        (delete-file missing)
        (let ((stats (total-review--collect project-key)))
          (should (= (plist-get stats :forgotten) 1))
          (should (= (plist-get stats :total) 1))
          (should (= (length (plist-get stats :entries)) 1))
          (should-not (plist-get stats :errors)))
        (should-not (total-review--load missing project-key))
        (should (total-review--load survivor project-key))
        (should (= (plist-get (total-review--collect project-key) :forgotten) 0))))))

(ert-deftest total-review-deleted-file-preserves-other-profile ()
  "Missing file cleanup only touches the profile being scanned."
  (total-review-tests--sandbox
    (let ((path (total-review-tests--write
                 (expand-file-name "vanished.el" total-review-tests--sources)
                 "value\n")))
      (total-review--track-path path)
      (let ((total-review-profile "second-pass"))
        (total-review--track-path path))
      (delete-file path)
      (should (= (plist-get (total-review--collect
                             (total-review--project-key path)) :forgotten) 1))
      (should-not (total-review--load path))
      (let ((total-review-profile "second-pass"))
        (should (total-review--load path))
        (should (= (plist-get (total-review--collect
                               (total-review--project-key path)) :forgotten) 1))
        (should-not (total-review--load path))))))

(ert-deftest total-review-deleted-file-with-inaccessible-parent-kept ()
  "A missing path without an accessible parent is not pruned."
  (total-review-tests--sandbox
    (let ((path (total-review-tests--write
                 (expand-file-name "unavailable.el" total-review-tests--sources)
                 "value\n")))
      (total-review--track-path path)
      (let ((state (total-review--load path)))
        (delete-file path)
        (cl-letf (((symbol-function 'file-accessible-directory-p)
                   (lambda (&rest _) nil)))
          (let ((stats (total-review--collect (total-review--project-key path))))
            (should (= (plist-get stats :forgotten) 0))
            (should (= (length (plist-get stats :errors)) 1))))
        (should (equal (total-review--load path) state))))))

(ert-deftest total-review-deleted-file-disables-visiting-highlights ()
  "A deleted tracked file is forgotten even if its buffer is still open."
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "opened.el" total-review-tests--sources)
                  "value\n"))
           (buffer (find-file-noselect path)))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mode 1)
            (should total-review-mode)
            (delete-file path)
            (should (= (plist-get (total-review--collect
                                   (total-review--project-key path)) :forgotten)
                       1))
            (should-not total-review-mode)
            (should-not total-review--wanted)
            (should-not
             (cl-some (lambda (ov) (overlay-get ov 'total-review-overlay))
                      (overlays-in (point-min) (point-max)))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-empty-file-is-not-forgotten ()
  "An existing zero-line file must remain tracked."
  (total-review-tests--sandbox
    (let ((path (total-review-tests--write
                 (expand-file-name "empty.el" total-review-tests--sources)
                 "value\n")))
      (total-review--track-path path)
      (total-review-tests--write path "")
      (let ((stats (total-review--collect (total-review--project-key path))))
        (should (= (plist-get stats :forgotten) 0))
        (should (= (plist-get stats :total) 0))
        (should (total-review--load path))))))

(ert-deftest total-review-untrack-dired-marked-files ()
  "Bulk untrack excludes only marked files without erasing progress."
  (total-review-tests--sandbox
    (let* ((one (total-review-tests--write
                 (expand-file-name "one.el" total-review-tests--sources) "one\n"))
           (two (total-review-tests--write
                 (expand-file-name "two.el" total-review-tests--sources) "two\n"))
           (extra (total-review-tests--write
                   (expand-file-name "extra.el" total-review-tests--sources) "extra\n"))
           (project-key (total-review--project-key one)))
      (mapc #'total-review--track-path (list one two extra))
      (let ((state (total-review--load one)))
        (total-review--write-state one (plist-put state :flags "1") project-key))
      (require 'dired)
      (cl-letf (((symbol-function 'derived-mode-p) (lambda (&rest _) t))
                ((symbol-function 'dired-get-marked-files)
                 (lambda (&rest _) (list one two one)))
                ((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (ert-fail "Untracking is nondestructive"))))
        (total-review-untrack-dired)
        (total-review-untrack-dired))
      (should-not (plist-get (total-review--load one) :tracked))
      (should-not (plist-get (total-review--load two) :tracked))
      (should (plist-get (total-review--load extra) :tracked))
      (should (equal (plist-get (total-review--load one) :flags) "1"))
      (should (equal (plist-get (total-review--enumerate project-key) :paths)
                     (list extra)))
      (should (file-exists-p one))
      (should (file-exists-p two)))))

(ert-deftest total-review-project-and-global-scopes ()
  "Project roots partition databases, and unprojected files share global."
  (total-review-tests--sandbox
    (let* ((root (file-name-as-directory
                  (expand-file-name "project-a" total-review-tests--sources)))
           (other (file-name-as-directory
                   (expand-file-name "other" total-review-tests--sources)))
           (file-a (total-review-tests--write
                    (expand-file-name "one.el" root) "a\n"))
           (file-b (total-review-tests--write
                    (expand-file-name "two.el" root) "b\n"))
           (file-c (total-review-tests--write
                    (expand-file-name "outside.el" other) "c\n")))
      (cl-letf (((symbol-function 'project-current)
                 (lambda (&optional _prompt dir)
                   (when (string-prefix-p root dir) 'fake-project)))
                ((symbol-function 'project-root)
                 (lambda (_project) root)))
        (should (equal (total-review--project-key file-a)
                       (total-review--project-key file-b)))
        (should-not (equal (total-review--project-key file-a)
                           (total-review--project-key file-c)))
        (let ((default-db (total-review--db-file))
              (project-key (total-review--project-key file-a)))
          (setq total-review-profile "first-pass")
          (should-not (equal default-db (total-review--db-file)))
          (should (equal project-key (total-review--project-key file-a)))
          (should (equal (total-review--project-key file-a)
                         (total-review--project-key file-b))))))))

(ert-deftest total-review-profile-is-a-string ()
  "Profile settings use a plain string and map to sibling SQLite files."
  (total-review-tests--sandbox
    (should (equal total-review-profile "default"))
    (should (eq (get 'total-review-profile 'custom-type) 'string))
    (should (equal (total-review--db-file)
                   (expand-file-name "default.sqlite" total-review-directory)))
    (setq total-review-profile "first-pass")
    (should (equal (total-review--db-file)
                   (expand-file-name "first-pass.sqlite" total-review-directory)))
    (dolist (bad '("" "../escape" "nested/name" default (named "old-style")))
      (let ((total-review-profile bad))
        (should-error (total-review--db-file))))))

(ert-deftest total-review-profiles-independent ()
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "sample.el" total-review-tests--sources)
                  "first\nsecond\n"))
           (buffer (find-file-noselect path)))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mark-reviewed)
            (should (equal (total-review-tests--working-flags) "10"))
            (total-review-switch-profile "second-pass")
            (should (equal total-review-profile "second-pass"))
            (should-not (total-review--load (total-review--path)))
            (should (equal (total-review--known-profiles) '("default")))
            (total-review-track)
            (should (equal (total-review--known-profiles)
                           '("default" "second-pass")))
            (should (equal (total-review-tests--working-flags) "00"))
            (total-review-switch-profile "default")
            (should (equal total-review-profile "default"))
            (should (equal (total-review-tests--working-flags) "10")))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest total-review-profile-switch-restores-manual-highlighting ()
  "Manual highlighting returns when a previously tracked profile is restored."
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "sample.el" total-review-tests--sources)
                  "alpha\nbeta\n"))
           (buffer (find-file-noselect path)))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mode 1)
            (should total-review-mode)
            (total-review-switch-profile "other-pass")
            (should total-review-mode)
            (should total-review--wanted)
            (should (equal (total-review-tests--highlighted-lines) '(1 2)))
            (should-not (total-review--load (total-review--path)))
            (total-review-switch-profile "default")
            (should total-review-mode)
            (total-review-mode -1))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest total-review-pending-index ()
  (should (= (total-review--pending-index "10100" 0) 1))
  (should (= (total-review--pending-index "10100" 1) 3))
  (should (= (total-review--pending-index "10100" 2) 4))
  (should-error (total-review--pending-index "10100" 3)))

(ert-deftest total-review-binary-diff-fails-closed ()
  "An explicitly tracked binary file must never silently transfer flags."
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "binary.dat" total-review-tests--sources)
                  (concat "alpha" (string 0) "beta")))
           (buffer (find-file-noselect path)))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (let* ((before (total-review--load (total-review--path)))
                   (snapshot (plist-get before :snapshot)))
              (goto-char (point-min))
              (insert "changed")
              (should-error (total-review--sync))
              (let ((after (total-review--load (total-review--path))))
                (should (equal (plist-get after :snapshot) snapshot))
                (should (equal (plist-get after :flags)
                               (plist-get before :flags))))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-file-filter ()
  (total-review-tests--sandbox
    (let ((txt (total-review-tests--write
                (expand-file-name "sample.el" total-review-tests--sources)
                "hello\n"))
          (binary (total-review-tests--write
                   (expand-file-name "mystery" total-review-tests--sources)
                   (concat "abc" (string 0) "def")))
          (png (total-review-tests--write
                (expand-file-name "logo.PNG" total-review-tests--sources)
                "plain bytes, but common binary extension"))
          (large (total-review-tests--write
                  (expand-file-name "huge.txt" total-review-tests--sources)
                  (make-string (1+ (* 1024 1024)) ?x))))
      (should-not (total-review--project-file-skip-reason txt))
      (should (total-review--project-file-skip-reason binary))
      (should (total-review--project-file-skip-reason png))
      (should (total-review--project-file-skip-reason large)))))

(ert-deftest total-review-project-file-skip-reasons ()
  "Automatic exclusions identify a specific reason for every skipped file."
  (total-review-tests--sandbox
    (let* ((root total-review-tests--sources)
           (txt (total-review-tests--write (expand-file-name "source.el" root)
                                           "code\n"))
           (binary (total-review-tests--write (expand-file-name "image.png" root)
                                              "plain text with binary extension"))
           (nul (total-review-tests--write (expand-file-name "mystery" root)
                                           (concat "abc" (string 0) "def")))
           (large (total-review-tests--write (expand-file-name "large.txt" root)
                                             (make-string (1+ (* 1024 1024)) ?a)))
           (link (expand-file-name "link.el" root)))
      (make-symbolic-link txt link)
      (should-not (total-review--project-file-skip-reason txt))
      (should (equal (total-review--project-file-skip-reason binary)
                     "binary file extension"))
      (should (equal (total-review--project-file-skip-reason nul)
                     "NUL byte in first 8 KiB"))
      (should (equal (total-review--project-file-skip-reason large)
                     "larger than 1 MiB"))
      (should (equal (total-review--project-file-skip-reason link)
                     "symbolic link")))))

(ert-deftest total-review-list-skipped-project-files ()
  "The inspection command reports skipped paths and reasons without tracking."
  (total-review-tests--sandbox
    (let* ((root (file-name-as-directory
                  (expand-file-name "project" total-review-tests--sources)))
           (source (total-review-tests--write (expand-file-name "main.el" root)
                                              "foo\n"))
           (binary (total-review-tests--write (expand-file-name "icon.png" root)
                                              "xyz"))
           (default-directory root))
      (cl-letf (((symbol-function 'project-current)
                 (lambda (&rest _) 'fake-project))
                ((symbol-function 'project-root)
                 (lambda (&rest _) root))
                ((symbol-function 'project-files)
                 (lambda (&rest _) (list source binary))))
        (unwind-protect
            (progn
              (total-review-list-skipped-project-files)
              (with-current-buffer "*Total Review Skipped*"
                (should (string-match-p
                         "icon\\.png — binary file extension"
                         (buffer-string)))
                (should-not (string-match-p "main\\.el —"
                                            (buffer-string))))
              (should-not (total-review--load source)))
          (when (get-buffer "*Total Review Skipped*")
            (kill-buffer "*Total Review Skipped*")))))))

(ert-deftest total-review-project-tracking-reports-skipped-files ()
  "Bulk tracking displays files rejected by the automatic filter."
  (total-review-tests--sandbox
    (let* ((root (file-name-as-directory
                  (expand-file-name "project" total-review-tests--sources)))
           (source (total-review-tests--write (expand-file-name "main.el" root)
                                              "foo\n"))
           (binary (total-review-tests--write (expand-file-name "icon.png" root)
                                              "xyz"))
           (default-directory root)
           reported-root reported-skips)
      (cl-letf (((symbol-function 'project-current)
                 (lambda (&rest _) 'fake-project))
                ((symbol-function 'project-root)
                 (lambda (&rest _) root))
                ((symbol-function 'project-files)
                 (lambda (&rest _) (list source binary)))
                ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'total-review--show-skipped-project-files)
                 (lambda (project-root excluded)
                   (setq reported-root project-root
                         reported-skips excluded))))
        (total-review-track-project)
        (should (equal reported-root root))
        (should (equal reported-skips
                       (list (cons binary "binary file extension"))))
        (should (total-review--load source))
        (should-not (total-review--load binary))))))

(ert-deftest total-review-project-tracking-and-collection ()
  (total-review-tests--sandbox
    (let* ((root (file-name-as-directory
                  (expand-file-name "project" total-review-tests--sources)))
           (one (total-review-tests--write (expand-file-name "one.el" root)
                                           "a\nb\n"))
           (two (total-review-tests--write (expand-file-name "two.el" root)
                                           "c\n"))
           (binary (total-review-tests--write (expand-file-name "logo.png" root)
                                              "not text"))
           (default-directory root))
      (cl-letf (((symbol-function 'project-current)
                 (lambda (&rest _) 'fake-project))
                ((symbol-function 'project-root)
                 (lambda (&rest _) root))
                ((symbol-function 'project-files)
                 (lambda (&rest _) (list one two binary)))
                ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (total-review-track-project)
        (let* ((stats (total-review--collect (total-review--project-key one)))
               (entries (plist-get stats :entries)))
          (should (= (length entries) 2))
          (should (= (plist-get stats :pending) 3))
          (should (= (plist-get stats :total) 3)))))))

(ert-deftest total-review-track-project-forgets-missing-files ()
  "Project tracking scans its database even when no new files are added."
  (total-review-tests--sandbox
    (let* ((root (file-name-as-directory
                  (expand-file-name "project" total-review-tests--sources)))
           (old (total-review-tests--write (expand-file-name "old.el" root)
                                           "old\n"))
           (current (total-review-tests--write
                     (expand-file-name "current.el" root) "current\n"))
           (default-directory root))
      (cl-letf (((symbol-function 'project-current)
                 (lambda (&rest _) 'fake-project))
                ((symbol-function 'project-root) (lambda (&rest _) root))
                ((symbol-function 'project-files)
                 (lambda (&rest _) (list current)))
                ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (total-review--track-path old)
        (total-review--track-path current)
        (delete-file old)
        (total-review-track-project)
        (should-not (total-review--load old))
        (should (total-review--load current))))))

(ert-deftest total-review-project-tracking-does-not-prompt-for-temp-buffers ()
  "Bulk tracking and progress collection must not kill a temp visiting a file.
A modified temp buffer visiting a file triggers a save/kill confirmation."
  (total-review-tests--sandbox
    (let* ((root (file-name-as-directory
                  (expand-file-name "project" total-review-tests--sources)))
           (one (total-review-tests--write
                 (expand-file-name "one.el" root) "one\n"))
           (two (total-review-tests--write
                 (expand-file-name "two.el" root) "two\n"))
           (default-directory root)
           (original-kill-buffer (symbol-function 'kill-buffer))
           (temp-kills 0))
      (cl-letf (((symbol-function 'project-current)
                 (lambda (&rest _) 'fake-project))
                ((symbol-function 'project-root)
                 (lambda (&rest _) root))
                ((symbol-function 'project-files)
                 (lambda (&rest _) (list one two)))
                ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'kill-buffer)
                 (lambda (&optional buffer-or-name)
                   (let ((target (get-buffer (or buffer-or-name
                                                 (current-buffer)))))
                     (when (and target
                                (string-prefix-p " *temp" (buffer-name target)))
                       (cl-incf temp-kills)
                       (should-not (buffer-local-value 'buffer-file-name
                                                       target))))
                   (funcall original-kill-buffer buffer-or-name))))
        (total-review-track-project)
        (should (total-review--load one))
        (should (total-review--load two))
        ;; Also exercise the temporary buffer used by `--sync-path'.
        (should (= (plist-get (total-review--collect
                               (total-review--project-key one)) :total)
                   2))
        (should (>= temp-kills 4))))))

(ert-deftest total-review-overlays-highlight-pending ()
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "sample.el" total-review-tests--sources)
                  "a\nb\n"))
           (buffer (find-file-noselect path)))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mode 1)
            (should (cl-some (lambda (ov)
                               (overlay-get ov 'total-review-overlay))
                             (overlays-in (point-min) (point-max))))
            (goto-char (point-min))
            (total-review-mark-reviewed)
            (should (equal (total-review-tests--working-flags) "10"))
            (total-review-mode -1)
            (should-not (cl-some (lambda (ov)
                                   (overlay-get ov 'total-review-overlay))
                                 (overlays-in (point-min) (point-max)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest total-review-sandbox-isolates-file-history ()
  (let ((recentf-list '("/example/existing.el"))
        (recentf-filename-handlers nil)
        (recentf-exclude '("existing-exclusion"))
        (save-place-alist '(("/example/existing.el" . 12)))
        (save-place-ignore-files-regexp nil))
    (total-review-tests--sandbox
      (let* ((path (total-review-tests--write
                    (expand-file-name "history.el" total-review-tests--sources)
                    "one\ntwo\n"))
             (buffer (find-file-noselect path)))
        (unwind-protect
            (with-current-buffer buffer
              ;; Exercise the history functions even when their modes are off.
              (recentf-add-file buffer-file-name)
              (should (equal recentf-list '("/example/existing.el")))
              (should (member "existing-exclusion" recentf-exclude))
              (goto-char (point-max))
              (setq-local save-place-mode t)
              (save-place-to-alist)
              (should (= (cdar save-place-alist) (point))))
          (kill-buffer buffer))))
    (should (equal recentf-list '("/example/existing.el")))
    (should (equal recentf-exclude '("existing-exclusion")))
    (should (equal save-place-alist '(("/example/existing.el" . 12))))))

(ert-deftest total-review-sandbox-restores-global-mode ()
  (total-review-tests--sandbox
    (total-review-tests--sandbox
      (global-total-review-mode 1))
    (should-not global-total-review-mode)
    (global-total-review-mode 1)
    (should (eq (catch 'sandbox-exit
                  (total-review-tests--sandbox
                    (should-not global-total-review-mode)
                    (throw 'sandbox-exit :exited)))
                :exited))
    (should global-total-review-mode)))

(ert-deftest total-review-global-mode-activates-tracked-files ()
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "sample.el" total-review-tests--sources)
                  "a\nb\n"))
           (buffer (find-file-noselect path)))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (global-total-review-mode 1)
            (should (bound-and-true-p total-review-mode))
            (global-total-review-mode -1)
            (should-not (bound-and-true-p total-review-mode)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest total-review-random-scope-total ()
  "Project-wide data covers multiple files and stores pending counts."
  (total-review-tests--sandbox
    (let* ((one (total-review-tests--write
                 (expand-file-name "one.el" total-review-tests--sources)
                 "a\nb\n"))
           (two (total-review-tests--write
                 (expand-file-name "two.el" total-review-tests--sources)
                 "c\n"))
           (buf1 (find-file-noselect one))
           (buf2 (find-file-noselect two)))
      (unwind-protect
          (progn
            (with-current-buffer buf1
              (total-review-track)
              (total-review-mark-reviewed))
            (with-current-buffer buf2 (total-review-track))
            (let* ((scope (total-review--project-key one))
                   (stats (total-review--collect scope)))
              (should (= (plist-get stats :reviewed) 1))
              (should (= (plist-get stats :pending) 2))
              (should (= (length (plist-get stats :entries)) 2))))
        (dolist (buffer (list buf1 buf2))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

;;; Pending-line face tests

(ert-deftest total-review-pending-face-custom-override ()
  "A user-defined face takes precedence over computed colors."
  (cl-letf (((symbol-function 'facep)
             (lambda (name) (eq name 'total-review-pending-face))))
    (should (eq (total-review--pending-face)
                'total-review-pending-face))))

(ert-deftest total-review-pending-face-dark-theme ()
  "Dark backgrounds are lightened for the pending underline."
  (cl-letf (((symbol-function 'facep) (lambda (&rest _) nil))
            ((symbol-function 'face-background)
             (lambda (&rest _) "#202020"))
            ((symbol-function 'color-name-to-rgb)
             (lambda (&rest _) '(0.125 0.125 0.125)))
            ((symbol-function 'color-lighten-name)
             (lambda (name percent)
               (should (equal name "#202020"))
               (should (= percent 20))
               "#444444")))
    (should (equal (total-review--pending-face)
                   '(:underline "#444444")))))

(ert-deftest total-review-pending-face-light-theme ()
  "Light backgrounds are darkened for the pending underline."
  (cl-letf (((symbol-function 'facep) (lambda (&rest _) nil))
            ((symbol-function 'face-background)
             (lambda (&rest _) "#eeeeee"))
            ((symbol-function 'color-name-to-rgb)
             (lambda (&rest _) '(0.93 0.93 0.93)))
            ((symbol-function 'color-darken-name)
             (lambda (name percent)
               (should (equal name "#eeeeee"))
               (should (= percent 20))
               "#cccccc")))
    (should (equal (total-review--pending-face)
                   '(:underline "#cccccc")))))

(ert-deftest total-review-pending-face-no-color ()
  "Unknown backgrounds fall back to a foreground-colored underline."
  (cl-letf (((symbol-function 'facep) (lambda (&rest _) nil))
            ((symbol-function 'face-background) (lambda (&rest _) nil)))
    (should (equal (total-review--pending-face)
                   '(:underline t)))))

(ert-deftest total-review-pending-face-draws-every-run ()
  "All pending runs share the computed face and retain overlay identity."
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (let ((total-review-mode t)
          (face '(:underline "#444444")))
      (cl-letf (((symbol-function 'total-review--pending-face)
                 (lambda () face)))
        (total-review--draw "010"))
      (let ((overlays (cl-remove-if-not
                       (lambda (ov) (overlay-get ov 'total-review-overlay))
                       (overlays-in (point-min) (point-max)))))
        (should (= (length overlays) 2))
        (dolist (ov overlays)
          (should (equal (overlay-get ov 'face) face))
          (should (= (overlay-get ov 'priority) -40)))))))

(ert-deftest total-review-pending-face-theme-refresh ()
  "Theme changes recolor existing overlays without tracking new lines."
  (let ((buffer (generate-new-buffer " *total-review-theme-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert "unreviewed\n")
          (setq-local total-review-mode t)
          (cl-letf (((symbol-function 'total-review--pending-face)
                     (lambda () '(:underline "#222222"))))
            (total-review--draw "0"))
          (let ((overlay (car (overlays-in (point-min) (point-max)))))
            (should overlay)
            (cl-letf (((symbol-function 'total-review--pending-face)
                       (lambda () '(:underline "#eeeeee"))))
              (total-review--refresh-pending-faces 'changed-theme))
            (should (eq overlay
                        (car (overlays-in (point-min) (point-max)))))
            (should (equal (overlay-get overlay 'face)
                           '(:underline "#eeeeee")))))
      (kill-buffer buffer))))

(ert-deftest total-review-pending-face-theme-refresh-after-edit ()
  "Edits retain existing overlays, and theme changes recolor them in place."
  (with-temp-buffer
    (insert "unreviewed\n")
    (setq-local total-review-mode t)
    (cl-letf (((symbol-function 'total-review--pending-face)
               (lambda () '(:underline t))))
      (total-review--draw "0"))
    (let ((overlay (car (overlays-in (point-min) (point-max)))))
      (should overlay)
      (total-review--after-edit)
      (should-not total-review--refresh-timer)
      (cl-letf (((symbol-function 'total-review--pending-face)
                 (lambda () '(:underline "#eeeeee"))))
        (total-review--refresh-pending-faces 'changed-theme))
      (should (eq overlay (car (overlays-in (point-min) (point-max)))))
      (should (equal (overlay-get overlay 'face)
                     '(:underline "#eeeeee"))))))

(ert-deftest total-review-report-layout-and-totals ()
  "Show tracked-file count first and a percentage-free totals row last."
  (let ((report (get-buffer-create "*Total Review Report*")))
    (unwind-protect
        (cl-letf (((symbol-function 'total-review--project-key)
                   (lambda (&optional _location) ""))
                  ((symbol-function 'total-review--collect)
                   (lambda (_directory)
                     (list :entries '(("/tmp/one.el" 2 1 3)
                                      ("/tmp/two.el" 0 1 1))
                           :errors '("/tmp/missing.el: unreadable")
                           :reviewed 2 :pending 2 :total 4
                           :working-changed 78 :baseline-hidden 32)))
                  ((symbol-function 'pop-to-buffer)
                   (lambda (buffer &rest _) buffer)))
          (total-review-report)
          (with-current-buffer report
            (let* ((body (buffer-string))
                   (tracked (string-match "Tracked files: 2" body))
                   (summary (string-match
                             (regexp-quote
                              "Reviewed 2 / 4 lines (50.0%), 2 pending")
                             body))
                   (table (string-match "Reviewed  Pending" body))
                   (footer (concat
                            (make-string 65 ?-) "\n"
                            "       2        2      4  Totals\n")))
              (should (string-match-p
                       "Uncommitted changes: 78 insertions, 32 deletions" body))
              (should tracked)
              (should summary)
              (should table)
              (should (string-match-p
                       (regexp-quote "Reviewed  Pending  Total  File\n") body))
              (should (string-match-p
                       (regexp-quote "       2        1      3  /tmp/one.el\n") body))
              (should (string-match-p
                       (regexp-quote "       0        1      1  /tmp/two.el\n") body))
              (should (< tracked summary))
              (should (< summary table))
              (should (string-match-p
                       (regexp-quote "Errors (not counted as reviewed):")
                       body))
              (should-not (string-match-p "Readable tracked files" body))
              (should (string-suffix-p footer body))
              (should-not (string-match-p "%" footer)))))
      (when (buffer-live-p report)
        (kill-buffer report)))))


(ert-deftest total-review-report-widens-numeric-columns ()
  "Keep the file column aligned when totals exceed the default widths."
  (let ((report (get-buffer-create "*Total Review Report*")))
    (unwind-protect
        (cl-letf (((symbol-function 'total-review--project-key)
                   (lambda (&optional _location) ""))
                  ((symbol-function 'total-review--collect)
                   (lambda (_directory)
                     (list :entries '(("/tmp/one.el" 45000 45000 90000)
                                      ("/tmp/two.el" 5000 5000 10000))
                           :reviewed 50000 :pending 50000 :total 100000)))
                  ((symbol-function 'pop-to-buffer)
                   (lambda (buffer &rest _) buffer)))
          (total-review-report)
          (with-current-buffer report
            (let ((body (buffer-string)))
              (dolist (line '("Reviewed  Pending   Total  File"
                              "   45000    45000   90000  /tmp/one.el"
                              "    5000     5000   10000  /tmp/two.el"
                              "   50000    50000  100000  Totals"))
                (should (string-match-p (regexp-quote (concat line "\n"))
                                        body))))))
      (when (buffer-live-p report)
        (kill-buffer report)))))


;;; Git-backed review tests

(defun total-review-tests--git (root &rest args)
  "Invoke Git with ARGS in ROOT; fail the test on an error."
  (with-temp-buffer
    (let ((status (apply #'process-file "git" nil t nil "-C" root args)))
      (unless (eq status 0)
        (ert-fail (format "Git %S failed (%S): %s" args status (buffer-string))))
      (buffer-string))))

(defun total-review-tests--git-repo ()
  "Create a small Git repository inside the sandbox sources."
  (unless (executable-find "git") (ert-skip "Git is unavailable"))
  (let ((root (expand-file-name "git-repo" total-review-tests--sources)))
    (make-directory root t)
    (total-review-tests--git root "init" "-q")
    root))

(defun total-review-tests--git-commit (root message)
  "Commit the current index and worktree changes in ROOT."
  (total-review-tests--git root "add" "--all")
  (total-review-tests--git root "-c" "user.name=Total Review Tests"
                           "-c" "user.email=total-review@example.invalid"
                           "-c" "commit.gpgsign=false"
                           "commit" "-q" "-m" message))

(ert-deftest total-review-git-idle-refresh-retains-and-rebuilds-overlays ()
  "Coalesce edits, preserve overlays until idle, and refresh the right buffer."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "sample.el" root) "a\nb\nc\n"))
           buffer timer state)
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (total-review-track)
              (total-review-mode 1)
              (goto-char (point-min))
              (total-review-mark-reviewed)
              (setq state (total-review--load path))
              (let ((overlay (car (overlays-at 3))))
                (should (overlay-get overlay 'total-review-overlay))
                (goto-char (point-min))
                (insert "new\n")
                (setq timer total-review--refresh-timer)
                (should (timerp timer))
                (should (eq (overlay-buffer overlay) buffer))
                (should (= (overlay-start overlay) 7))
                (forward-line 1)
                (insert "modified-")
                (should (eq timer total-review--refresh-timer))
                (should (eq (overlay-buffer overlay) buffer))))
            ;; Invoke the actual callback deterministically, as if Emacs had
            ;; become idle while visiting another buffer.
            (with-temp-buffer
              (let ((other (current-buffer)))
                (total-review--idle-refresh buffer)
                (should (eq (current-buffer) other))))
            (with-current-buffer buffer
              (should-not total-review--refresh-timer)
              (should (equal (total-review-tests--highlighted-lines) '(4)))
              (should (equal (total-review--load path) state))
              (goto-char (point-min))
              (forward-line 2)
              (should-not (cl-some (lambda (ov)
                                     (overlay-get ov 'total-review-overlay))
                                   (overlays-at (point))))
              (forward-line 1)
              (should (cl-some (lambda (ov)
                                 (overlay-get ov 'total-review-overlay))
                               (overlays-at (point))))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-git-idle-refresh-cancelled-on-redraw-and-disable ()
  "Explicit refresh, saving, and disabling the mode cancel pending work."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "sample.el" root) "a\nb\n"))
           buffer)
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-mode 1)
            (goto-char (point-min))
            (insert "new\n")
            (should (timerp total-review--refresh-timer))
            (total-review-refresh)
            (should-not total-review--refresh-timer)
            (should (equal (total-review-tests--highlighted-lines) '(2 3)))
            (insert "another\n")
            (should (timerp total-review--refresh-timer))
            (save-buffer)
            (should-not total-review--refresh-timer)
            (should (equal (total-review-tests--highlighted-lines) '(3 4)))
            (insert "third\n")
            (should (timerp total-review--refresh-timer))
            (total-review-mode -1)
            (should-not total-review--refresh-timer)
            (should-not (overlays-in (point-min) (point-max)))
            ;; Edits no longer schedule work after the mode is disabled.
            (insert "fourth\n")
            (should-not total-review--refresh-timer))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-git-idle-refresh-cancelled-on-buffer-cleanup ()
  "Killing a buffer or changing major mode cancels its pending timer."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "sample.el" root) "a\nb\n"))
           buffer timer cancelled
           (original-cancel (symbol-function 'cancel-timer)))
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (cl-letf (((symbol-function 'cancel-timer)
                     (lambda (value)
                       (push value cancelled)
                       (funcall original-cancel value))))
            (with-current-buffer buffer
              (total-review-mode 1)
              (insert "new\n")
              (setq timer total-review--refresh-timer)
              (should (timerp timer))
              (fundamental-mode)
              (should (memq timer cancelled))
              (should-not total-review--refresh-timer)
              (total-review-mode 1)
              (insert "more\n")
              (setq timer total-review--refresh-timer)
              (should (timerp timer))
              (set-buffer-modified-p nil))
            (kill-buffer buffer)
            (should (memq timer cancelled))
            ;; A stale callback for a killed buffer is harmless.
            (total-review--idle-refresh buffer))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-snapshot-edits-do-not-schedule-idle-refresh ()
  "Snapshot review data remains unchanged until an explicit synchronization."
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "sample.el" total-review-tests--sources)
                  "a\nb\n"))
           (buffer (find-file-noselect path)))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mode 1)
            (goto-char (point-min))
            (total-review-mark-reviewed)
            (let ((state (total-review--load path)))
              (insert "modified-")
              (should-not total-review--refresh-timer)
              (should-not total-review--git-backed-p)
              (should (equal (total-review--load path) state))
              ;; Even a stale Git-only callback cannot update a snapshot.
              (setq total-review--git-backed-p t)
              (total-review--idle-refresh buffer)
              (should (equal (total-review--load path) state))
              (should-not total-review--git-backed-p)
              (save-buffer)
              (should (equal (plist-get (total-review--load path) :flags) "00"))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-git-lines-based-on-head-not-working-tree ()
  "Unsaved edits never change Git review bits or the baseline line count."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "sample.el" root) "alpha\nbeta\ngamma\n"))
           buffer)
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (let ((state (total-review--load (total-review--path))))
              (should (eq (plist-get state :backend) 'git))
              (should (equal (plist-get state :active)
                             (plist-get (total-review--git-info path) :blob)))
              (should (equal (plist-get (car (plist-get state :versions)) :flags)
                             "000")))
            (total-review-mark-reviewed)
            (should (equal (total-review-tests--baseline-flags) "100"))
            (goto-char (point-min))
            (insert "new\n")
            (let ((result (total-review--sync)))
              (should (equal (plist-get result :working) "-100"))
              (should (equal (plist-get result :baseline) "100"))
              (should (equal (plist-get result :mapping) [nil 0 1 2])))
            (goto-char (point-min))
            ;; A changed line has no committed review bit: silently skip it.
            (total-review-mark-reviewed)
            (should (equal (total-review-tests--working-flags) "-100"))
            (should (equal (total-review-tests--baseline-flags) "100"))
            (should (equal (plist-get
                            (total-review--git-version
                             (total-review--load (total-review--path))
                             (plist-get (total-review--git-info path) :blob))
                            :flags)
                           "100")))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-git-erasing-and-restoring-buffer-keeps-progress ()
  "Erase/save/reinsert cannot destroy the stored committed review bits."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (text "one\ntwo\nthree\n")
           (path (total-review-tests--write
                  (expand-file-name "sample.el" root) text))
           buffer)
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (forward-line 1)
            (total-review-mark-reviewed)
            (should (equal (total-review-tests--working-flags) "010"))
            (erase-buffer)
            (save-buffer)
            (should (equal (total-review-tests--working-flags) ""))
            (should (equal (total-review-tests--baseline-flags) "010"))
            (insert text)
            (save-buffer)
            (should (equal (total-review-tests--working-flags) "010"))
            (should (= (length (plist-get
                                (total-review--load (total-review--path))
                                :versions)) 1)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-git-new-commit-transfers-only-unchanged-lines ()
  "A new commit creates version bits, preserving unchanged reviewed lines."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "sample.el" root) "one\ntwo\nthree\n"))
           buffer)
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mark-reviewed)
            (forward-line 2)
            (total-review-mark-reviewed)
            (should (equal (total-review-tests--working-flags) "101"))
            (goto-char (point-min))
            (delete-region (line-beginning-position) (line-end-position))
            (insert "modified")
            (save-buffer)
            (should (equal (total-review-tests--working-flags) "-01"))
            (should (equal (total-review-tests--baseline-flags) "101"))
            (total-review-tests--git-commit root "change first line")
            (should (equal (total-review-tests--working-flags) "001"))
            (should (equal (total-review-tests--baseline-flags) "001"))
            (let ((state (total-review--load (total-review--path))))
              (should (= (length (plist-get state :versions)) 2))
              (should (eq (plist-get state :backend) 'git))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-git-switch-branches-restores-versions ()
  "Previously visited committed versions retain separate review progress."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "sample.el" root) "first\nsecond\nthird\n"))
           buffer)
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mark-reviewed)
            (should (equal (total-review-tests--working-flags) "100"))
            (total-review-tests--git root "switch" "-q" "-c" "feature")
            (goto-char (point-min))
            (forward-line 1)
            (delete-region (line-beginning-position) (line-end-position))
            (insert "feature-change")
            (save-buffer)
            (total-review-tests--git-commit root "feature")
            (should (equal (total-review-tests--working-flags) "100"))
            (goto-char (point-max))
            (forward-line -1)
            (total-review-mark-reviewed)
            (should (equal (total-review-tests--baseline-flags) "101"))
            (total-review-tests--git root "switch" "-q" "-")
            (revert-buffer :ignore-auto :noconfirm)
            (should (equal (total-review-tests--working-flags) "100"))
            (total-review-tests--git root "switch" "-q" "feature")
            (revert-buffer :ignore-auto :noconfirm)
            (should (equal (total-review-tests--working-flags) "101"))
            (should (= (length (plist-get
                                (total-review--load (total-review--path))
                                :versions)) 2)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-git-untracked-file-falls-back-and-converts ()
  "An uncommitted file uses snapshots until its first commit."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           path buffer)
      (total-review-tests--write (expand-file-name "anchor" root) "anchor\n")
      (total-review-tests--git-commit root "initial")
      (setq path (total-review-tests--write
                  (expand-file-name "new.el" root) "first\nsecond\n"))
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (should (eq (plist-get (total-review--load (total-review--path))
                                   :backend) 'snapshot))
            (total-review-mark-reviewed)
            (should (equal (total-review-tests--working-flags) "10"))
            (total-review-tests--git-commit root "first appearance of new.el")
            (should (equal (total-review-tests--working-flags) "10"))
            (let ((state (total-review--load (total-review--path))))
              (should (eq (plist-get state :backend) 'git))
              (should (equal (plist-get (car (plist-get state :versions)) :flags)
                             "10"))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest total-review-git-missing-working-file-preserves-state ()
  "Missing Git-backed paths are silently omitted without losing review bits."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "sample.el" root) "value\n"))
           (survivor (total-review-tests--write
                      (expand-file-name "survivor.el" root) "one\ntwo\n"))
           (buffer nil))
      (total-review-tests--git-commit root "initial")
      (total-review--track-path survivor)
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (goto-char (point-min))
            (total-review-mark-reviewed))
        (when (buffer-live-p buffer) (kill-buffer buffer)))
      (let* ((project-key (total-review--project-key path))
             (state (total-review--load path project-key)))
        (delete-file path)
        (let ((stats (total-review--collect project-key)))
          (should (= (plist-get stats :forgotten) 0))
          (should-not (plist-get stats :errors))
          (should (= (plist-get stats :total) 2))
          (should (= (plist-get stats :reviewed) 0))
          (should (= (plist-get stats :navigable) 2))
          (should (equal (mapcar #'car (plist-get stats :entries))
                         (list (file-truename survivor)))))
        (should (equal (total-review--load path project-key) state))
        (total-review-tests--write path "value\n")
        (let ((stats (total-review--collect project-key)))
          (should-not (plist-get stats :errors))
          (should (= (length (plist-get stats :entries)) 2))
          (should (= (plist-get stats :total) 3))
          (should (= (plist-get stats :reviewed) 1))
          (should (= (plist-get stats :navigable) 2)))))))

(ert-deftest total-review-git-renamed-path-silently-retained ()
  "A committed rename and removal of its old parent do not erase review data."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "old/sample.el" root) "value\n"))
           (new-path (expand-file-name "renamed.el" root)))
      (total-review-tests--git-commit root "initial")
      (total-review--track-path path)
      (let* ((project-key (total-review--project-key path))
             (state (total-review--load path project-key)))
        (rename-file path new-path)
        (delete-directory (file-name-directory path))
        (total-review-tests--git-commit root "rename")
        (let ((stats (total-review--collect project-key)))
          (should-not (plist-get stats :errors))
          (should-not (plist-get stats :entries))
          (should (= (plist-get stats :forgotten) 0))
          (should (= (plist-get stats :total) 0))
          (should (= (plist-get stats :navigable) 0)))
        (should (equal (total-review--load path project-key) state))
        (should-not (total-review--load new-path project-key))))))

(ert-deftest total-review-git-progress-messages-consistent ()
  "Progress, mark and refresh messages use the same baseline summary."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "sample.el" root) "one\ntwo\n"))
           buffer log)
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (cl-letf (((symbol-function 'message)
                       (lambda (format-string &rest args)
                         (push (apply #'format format-string args) log))))
              (total-review-mark-reviewed)
              (total-review-progress)
              (total-review-refresh))
            (should (= (length log) 2))
            ;; `refresh' only prints progress when called interactively.
            (should (equal (car log) (cadr log)))
            (should (string-match-p
                     "Reviewed 1 / 2 lines (50.0%), 1 pending" (car log))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest total-review-line-map-keeps-only-unchanged-lines ()
  (should (equal (append (total-review--line-map 3 4 '((1 0 2 1))) nil)
                 '(0 nil 1 2)))
  (should (equal (append (total-review--line-map 3 3 '((2 1 2 1))) nil)
                 '(0 nil 2)))
  (should (equal (append (total-review--line-map 3 0 '((1 3 0 0))) nil)
                 nil)))


(ert-deftest total-review-git-commit-while-emacs-not-running ()
  "A commit made while a review buffer is closed is detected on reopening."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "sample.el" root) "one\ntwo\n"))
           buffer)
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (with-current-buffer buffer
        (total-review-track)
        (total-review-mark-reviewed))
      (kill-buffer buffer)
      (total-review-tests--write path "one\ntwo\nthree\n")
      (total-review-tests--git-commit root "external commit")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (should (equal (total-review-tests--working-flags) "100"))
            (should (= (length (plist-get
                                (total-review--load (total-review--path))
                                :versions)) 2)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest total-review-git-commit-with-unchanged-blob-reuses-bits ()
  "A commit touching another file doesn't duplicate this file's versions."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "sample.el" root) "one\ntwo\n"))
           buffer)
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mark-reviewed)
            (total-review-tests--write (expand-file-name "other" root) "other\n")
            (total-review-tests--git-commit root "unrelated file")
            (should (equal (total-review-tests--working-flags) "10"))
            (should (= (length (plist-get
                                (total-review--load (total-review--path))
                                :versions)) 1)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest total-review-git-selection-skips-changed-lines ()
  "A mixed region updates committed lines and skips changed ones."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "sample.el" root) "a\nb\nc\n"))
           buffer)
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (goto-char (point-min))
            (insert "new\n")
            (forward-line 1)
            (insert "modified-")
            (should (equal (buffer-string) "new\na\nmodified-b\nc\n"))
            (let ((result (total-review--sync)))
              (should (equal (plist-get result :working) "-0-0"))
              (should (equal (plist-get result :mapping) [nil 0 nil 2])))
            (goto-char (point-min))
            (set-mark (point))
            (goto-char (point-max))
            (activate-mark)
            (total-review-mark-reviewed)
            (should (equal (total-review-tests--baseline-flags) "101"))
            (should (equal (total-review-tests--working-flags) "-1-1"))
            (should (equal (plist-get
                            (total-review--git-version
                             (total-review--load (total-review--path))
                             (plist-get (total-review--git-info path) :blob))
                            :flags)
                           "101")))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-git-unmark-skips-changed-lines ()
  "Unmarking a mixed region leaves changed committed lines' bits alone."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "sample.el" root) "a\nb\nc\n"))
           buffer)
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (goto-char (point-min))
            (set-mark (point))
            (goto-char (point-max))
            (activate-mark)
            (total-review-mark-reviewed)
            (should (equal (total-review-tests--baseline-flags) "111"))
            (goto-char (point-min))
            (forward-line 1)
            (insert "modified-")
            (should (equal (total-review-tests--working-flags) "1-1"))
            (goto-char (point-min))
            (set-mark (point))
            (goto-char (point-max))
            (activate-mark)
            (total-review-mark-unreviewed)
            (should (equal (total-review-tests--baseline-flags) "010"))
            (should (equal (total-review-tests--working-flags) "0-0"))
            (should (equal (plist-get
                            (total-review--git-version
                             (total-review--load (total-review--path))
                             (plist-get (total-review--git-info path) :blob))
                            :flags)
                           "010")))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-git-changed-only-selection-is-silent ()
  "Neither mark nor unmark writes data or reports progress for changed lines."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "sample.el" root) "a\nb\n"))
           buffer)
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (goto-char (point-min))
            (insert "new\n")
            (should (equal (total-review-tests--working-flags) "-00"))
            (goto-char (point-min))
            (let ((writes 0) (messages 0))
              (cl-letf (((symbol-function 'total-review--write-state)
                         (lambda (&rest _) (cl-incf writes)))
                        ((symbol-function 'message)
                         (lambda (format-string &rest _)
                           (when (and (stringp format-string)
                                      (string-prefix-p "Total Review:" format-string))
                             (cl-incf messages)))))
                (total-review-mark-reviewed)
                (total-review-mark-unreviewed)
                (let ((transient-mark-mode t))
                  (dolist (command '(total-review-mark-reviewed total-review-mark-unreviewed))
                    (goto-char (point-min))
                    (set-mark (point))
                    (forward-line 1)
                    (activate-mark)
                    (should (use-region-p))
                    (funcall command)
                    (should-not mark-active))))
              (should (zerop writes))
              (should (zerop messages)))
            (should (equal (total-review-tests--baseline-flags) "00"))
            (should (equal (total-review-tests--working-flags) "-00")))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-git-empty-working-buffer-mark-is-silent ()
  "An empty working buffer has nothing to mark but retains HEAD flags."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "sample.el" root) "a\nb\n"))
           buffer)
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mark-reviewed)
            (should (equal (total-review-tests--baseline-flags) "10"))
            (erase-buffer)
            (total-review-mark-reviewed)
            (total-review-mark-unreviewed)
            (should (equal (total-review-tests--baseline-flags) "10"))
            (should (equal (total-review-tests--working-flags) "")))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-review-without-tracking-snapshot ()
  "File-local review does not include a file in project-wide operations."
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "sample.el" total-review-tests--sources) "a\nb\n"))
           (buffer (find-file-noselect path)))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-progress)
            (total-review-mark-unreviewed)
            (total-review-mode 1)
            (should-not (total-review--load path))
            (total-review-mark-reviewed)
            (should (equal (total-review-tests--working-flags) "10"))
            (should-not (plist-get (total-review--load path) :tracked))
            (should-not (plist-get (total-review--collect (total-review--project-key path)) :entries))
            (goto-char (point-min))
            (insert "new\n")
            (should (equal (total-review-tests--working-flags) "010"))
            (should-not (plist-get (total-review--load path) :tracked))
            (total-review-track)
            (should (= (plist-get (total-review--collect (total-review--project-key path)) :reviewed) 1)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-forget-preserves-tracking-and-mode ()
  "Forget resets history independently of tracking or highlighting."
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "sample.el" total-review-tests--sources) "a\nb\n"))
           (buffer (find-file-noselect path)))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mode 1)
            (total-review-mark-reviewed)
            (let ((snapshot (plist-get (total-review--load path) :snapshot)))
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                (should (total-review-forget)))
              (should (equal (plist-get (total-review--load path) :snapshot) snapshot))
              (should (plist-get (total-review--load path) :tracked))
              (should (equal (total-review-tests--working-flags) "00"))
              (should total-review-mode)
              (total-review-untrack)
              (total-review-mark-reviewed)
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                (should (total-review-forget)))
              (should-not (total-review--load path))
              (should (equal (total-review-tests--working-flags) "00"))
              (should total-review-mode)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest total-review-git-review-without-tracking-and-forget ()
  "Review independently of scope, retain Git versions on untrack, clear on forget."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write (expand-file-name "sample.el" root) "a\nb\n"))
           buffer)
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-progress)
            (insert "new\n")
            (let ((result (total-review--sync)))
              (should (eq (plist-get (plist-get result :new-state) :backend) 'git))
              (should (equal (plist-get result :working) "-00"))
              (should-not (total-review--load path)))
            (goto-char (point-min))
            (total-review-mark-reviewed)
            (should-not (total-review--load path))
            (forward-line 1)
            (total-review-mark-reviewed)
            (let ((result (total-review--sync)))
              (should (equal (plist-get result :baseline) "10"))
              (should-not (plist-get result :new-state)))
            (should-not (plist-get (total-review--load path) :tracked))
            (save-buffer)
            (total-review-tests--git-commit root "change")
            (should (equal (total-review-tests--working-flags) "010"))
            (should-not (plist-get (total-review--load path) :tracked))
            (should (= (length (plist-get (total-review--load path) :versions)) 2))
            (total-review-track)
            (total-review-untrack)
            (should (= (length (plist-get (total-review--load path) :versions)) 2))
            (total-review-track)
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
              (should (total-review-forget)))
            (should (plist-get (total-review--load path) :tracked))
            (should (= (length (plist-get (total-review--load path) :versions)) 1))
            (should (equal (total-review-tests--working-flags) "000")))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-tracking-flag-explicit ()
  "Saved state must contain an explicit boolean tracking flag."
  (let* ((path "/example.el")
         (state (list :path path :backend 'snapshot :snapshot "one\n" :flags "0")))
    (should-error (total-review--decode-state (prin1-to-string state) path))
    (dolist (tracked '(nil t))
      (let ((decoded (total-review--decode-state
                      (prin1-to-string (plist-put (copy-sequence state) :tracked tracked))
                      path)))
        (should (plist-member decoded :tracked))
        (should (eq (plist-get decoded :tracked) tracked))))
    (should-error (total-review--decode-state
                   (prin1-to-string (plist-put state :tracked 'invalid)) path))))

(ert-deftest total-review-forget-selects-multiple-saved-files ()
  "Completion includes tracked and untracked records, not unseen files."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (a (total-review-tests--write (expand-file-name "a.el" root) "a\nb\n"))
           (b (total-review-tests--write (expand-file-name "b.el" root) "c\nd\n"))
           (c (total-review-tests--write (expand-file-name "c.el" root) "e\nf\n"))
           (default-directory root)
           (current-prefix-arg nil)
           (prompts 0)
           buffers)
      (total-review-tests--git-commit root "initial")
      (unwind-protect
          (progn
            (dolist (path (list a b))
              (let ((buffer (find-file-noselect path)))
                (push buffer buffers)
                (with-current-buffer buffer
                  (when (equal path a) (total-review-track))
                  (total-review-mode 1)
                  (goto-char (point-min))
                  (total-review-mark-reviewed))))
            (cl-letf (((symbol-function 'completing-read-multiple)
                       (lambda (_prompt collection _predicate require-match &rest _)
                         (should require-match)
                         (should (equal collection '("a.el" "b.el")))
                         '("a.el" "b.el" "a.el")))
                      ((symbol-function 'yes-or-no-p)
                       (lambda (prompt)
                         (cl-incf prompts)
                         (should (string-match-p "2 files" prompt))
                         t)))
              (with-temp-buffer
                (setq default-directory root)
                (should (call-interactively #'total-review-forget))))
            (should (= prompts 1))
            (should (plist-get (total-review--load a) :tracked))
            (should-not (total-review--load b))
            (should-not (total-review--load c))
            (dolist (buffer buffers)
              (with-current-buffer buffer
                (should total-review-mode)
                (should (equal (total-review-tests--highlighted-lines) '(1 2)))
                (should-not (buffer-modified-p)))))
        (mapc #'kill-buffer buffers)))))

(ert-deftest total-review-forget-missing-git-path ()
  "A missing tracked path is selectable; reset its historical review bits."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write (expand-file-name "a.el" root) "a\nb\n"))
           (default-directory root)
           (current-prefix-arg nil)
           buffer)
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mark-reviewed)
            (goto-char (point-max))
            (insert "c\n")
            (save-buffer)
            (total-review-tests--git-commit root "second")
            (should (equal (total-review-tests--working-flags) "100")))
        (kill-buffer buffer))
      (let ((project-key (total-review--project-key path)))
        (should (= (length (plist-get (total-review--load path project-key) :versions)) 2))
        (delete-file path)
        (total-review-tests--git-commit root "delete")
        (with-temp-buffer
          (setq default-directory root)
          (cl-letf (((symbol-function 'completing-read-multiple)
                     (lambda (_prompt collection &rest _)
                       (should (equal collection '("a.el")))
                       '("a.el")))
                    ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
            (should (call-interactively #'total-review-forget))))
        (let ((state (total-review--load path project-key)))
          (should (plist-get state :tracked))
          (should (= (length (plist-get state :versions)) 1))
          (should (equal (plist-get (car (plist-get state :versions)) :flags) "000")))
        (should-not (file-exists-p path))))))

(ert-deftest total-review-forget-prefix-uses-current-file ()
  "The prefix argument bypasses completion but still confirms."
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "sample.el" total-review-tests--sources) "a\nb\n"))
           (buffer (find-file-noselect path))
           (current-prefix-arg '(4)))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mark-reviewed)
            (cl-letf (((symbol-function 'completing-read-multiple)
                       (lambda (&rest _) (ert-fail "Unexpected completion")))
                      ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
              (should (call-interactively #'total-review-forget)))
            (should (equal (total-review-tests--working-flags) "00")))
        (kill-buffer buffer)))))

(ert-deftest total-review-forget-empty-selection-does-not-reset-current-file ()
  "An empty interactive selection never falls back to the current file."
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "sample.el" total-review-tests--sources) "a\nb\n"))
           (buffer (find-file-noselect path))
           (current-prefix-arg nil))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mark-reviewed)
            (cl-letf (((symbol-function 'completing-read-multiple) (lambda (&rest _) nil))
                      ((symbol-function 'yes-or-no-p)
                       (lambda (&rest _) (ert-fail "Unexpected confirmation"))))
              (should-error (call-interactively #'total-review-forget) :type 'user-error))
            (should (equal (total-review-tests--working-flags) "10")))
        (kill-buffer buffer)))))

(ert-deftest total-review-forget-dired-preserves-scope ()
  "Reset marked records with one confirmation, leaving other files alone."
  (total-review-tests--sandbox
    (let* ((a (total-review-tests--write
               (expand-file-name "a.el" total-review-tests--sources) "a\n"))
           (b (total-review-tests--write
               (expand-file-name "b.el" total-review-tests--sources) "b\n"))
           (c (total-review-tests--write
               (expand-file-name "c.el" total-review-tests--sources) "c\n"))
           (unseen (total-review-tests--write
                    (expand-file-name "unseen.el" total-review-tests--sources) "d\n"))
           (project-key (total-review--project-key a))
           (prompts 0))
      (dolist (path (list a b c))
        (total-review--track-path path)
        (let ((state (total-review--load path)))
          (setq state (plist-put state :flags "1"))
          (when (equal path b) (setq state (plist-put state :tracked nil)))
          (total-review--write-state path state project-key)))
      (require 'dired)
      (with-temp-buffer
        (setq major-mode 'dired-mode)
        (cl-letf (((symbol-function 'dired-get-marked-files)
                   (lambda (&rest _) (list a b a unseen)))
                  ((symbol-function 'yes-or-no-p)
                   (lambda (prompt)
                     (cl-incf prompts)
                     (should (string-match-p "2 files" prompt)) t)))
          (should (total-review-forget-dired))))
      (should (= prompts 1))
      (should (plist-get (total-review--load a) :tracked))
      (should (equal (plist-get (total-review--load a) :flags) "0"))
      (should-not (total-review--load b))
      (should (equal (plist-get (total-review--load c) :flags) "1"))
      (should-not (total-review--load unseen))
      (dolist (path (list a b c unseen)) (should (file-regular-p path))))))

(ert-deftest total-review-forget-dired-cancel-and-empty ()
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "a.el" total-review-tests--sources) "a\n"))
           (project-key (total-review--project-key path)))
      (total-review--track-path path)
      (let ((state (total-review--load path)))
        (total-review--write-state path (plist-put state :flags "1") project-key))
      (require 'dired)
      (with-temp-buffer
        (setq major-mode 'dired-mode)
        (cl-letf (((symbol-function 'dired-get-marked-files) (lambda (&rest _) (list path)))
                  ((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
          (should-not (total-review-forget-dired)))
        (should (equal (plist-get (total-review--load path) :flags) "1"))
        (cl-letf (((symbol-function 'dired-get-marked-files) (lambda (&rest _) nil))
                  ((symbol-function 'yes-or-no-p) (lambda (&rest _) (ert-fail "Unexpected prompt"))))
          (should-not (total-review-forget-dired)))))))

(ert-deftest total-review-forget-missing-files-bulk ()
  "Missing paths (even removed directories) reset only in the active scope."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (a (total-review-tests--write (expand-file-name "gone/a.el" root) "a\n"))
           (b (total-review-tests--write (expand-file-name "b.el" root) "b\n"))
           (c (total-review-tests--write (expand-file-name "c.el" root) "c\n"))
           (outside (total-review-tests--write
                     (expand-file-name "outside.el" total-review-tests--sources) "d\n"))
           (default-directory root)
           (prompts 0))
      (total-review-tests--git-commit root "initial")
      (dolist (path (list a b c))
        (total-review--track-path path)
        (let* ((state (total-review--load path))
               (version (total-review--git-version state (plist-get state :active))))
          (setf (plist-get version :flags) "1")
          (when (equal path b) (setq state (plist-put state :tracked nil)))
          (total-review--write-state path state (total-review--project-key path))))
      (total-review--track-path outside)
      (let ((project-key (total-review--project-key a))
            (global-key (total-review--project-key outside)))
        (delete-directory (file-name-directory a) t)
        (delete-file b)
        (delete-file outside)
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (&rest _) (cl-incf prompts) nil)))
          (should-not (total-review-forget-missing-files)))
        (should (total-review--load b project-key))
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (prompt) (cl-incf prompts)
                     (should (string-match-p "2 files" prompt)) t)))
          (should (total-review-forget-missing-files)))
        (should (= prompts 2))
        (let ((state (total-review--load a project-key)))
          (should (plist-get state :tracked))
          (should (equal (plist-get (car (plist-get state :versions)) :flags) "0")))
        (should-not (total-review--load b project-key))
        (should (equal (plist-get (car (plist-get (total-review--load c project-key) :versions)) :flags) "1"))
        (should (total-review--load outside global-key))))))

(ert-deftest total-review-confirmed-missing-path-guard ()
  (total-review-tests--sandbox
    (let* ((parent (expand-file-name "parent/" total-review-tests--sources))
           (path (expand-file-name "a.el" parent)))
      (make-directory parent)
      (should (total-review--confirmed-missing-p path))
      (total-review-tests--write path "a\n")
      (should-not (total-review--confirmed-missing-p path))
      (delete-file path)
      (cl-letf (((symbol-function 'file-accessible-directory-p) (lambda (&rest _) nil)))
        (should-not (total-review--confirmed-missing-p path)))
      (delete-directory parent)
      (should (total-review--confirmed-missing-p path)))))

(ert-deftest total-review-forget-project-isolated-reset ()
  "Remove the whole project database and timers, not sources or other scopes."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write (expand-file-name "a.el" root) "a\nb\n"))
           (outside (total-review-tests--write
                     (expand-file-name "outside.el" total-review-tests--sources) "c\n"))
           (other (expand-file-name "other-project/" total-review-tests--sources))
           (other-file (total-review-tests--write (expand-file-name "x.el" other) "x\n"))
           (default-directory root)
           buffer project-key other-project-key global-key)
      (total-review-tests--git-commit root "initial")
      (total-review-tests--git other "init" "-q")
      (total-review-tests--git-commit other "initial")
      (total-review--track-path outside)
      (setq global-key (total-review--project-key outside))
      (total-review--track-path other-file)
      (setq other-project-key (total-review--project-key other-file))
      (let ((total-review-profile "second"))
        (total-review--track-path path))
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mode 1)
            (total-review-mark-reviewed)
            (setq project-key (total-review--project-key))
            (goto-char (point-max))
            (insert "unsaved\n")
            (should (timerp total-review--refresh-timer))
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
              (should-not (total-review-forget-project)))
            (should (total-review--load path project-key))
            (should total-review-mode)
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
              (should (total-review-forget-project)))
            (should-not (total-review--db-paths project-key))
            (should (file-regular-p (total-review--db-file)))
            (should-not total-review-mode)
            (should-not total-review--refresh-timer)
            (should-not (cl-some (lambda (ov) (overlay-get ov 'total-review-overlay))
                                 (overlays-in (point-min) (point-max))))
            (should (equal (buffer-string) "a\nb\nunsaved\n"))
            (should (buffer-modified-p))
            (let ((total-review-profile "second"))
              (should (total-review--load path project-key)))
            (should (total-review--load other-file other-project-key))
            (should (total-review--load outside global-key))
            (should (equal (with-temp-buffer (insert-file-contents path) (buffer-string)) "a\nb\n")))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-forget-project-requires-project ()
  (total-review-tests--sandbox
    (with-temp-buffer
      (setq default-directory (file-name-as-directory total-review-tests--sources))
      (cl-letf (((symbol-function 'project-current) (lambda (&rest _) nil))
                ((symbol-function 'yes-or-no-p) (lambda (&rest _) (ert-fail "Unexpected prompt"))))
        (should-error (total-review-forget-project) :type 'user-error)))))

(ert-deftest total-review-previous-wraps-and-skips-ineligible-lines ()
  "Reverse navigation skips changed/reviewed lines, wraps, and handles EOF."
  (with-temp-buffer
    (insert "a\nb\nc\nd\ne\n")
    (cl-letf (((symbol-function 'total-review--sync)
               (lambda (&rest _) '(:working "01-01" :baseline "0011")))
              ((symbol-function 'recenter) #'ignore))
      (goto-char (point-max))
      (total-review-previous)
      (should (= (line-number-at-pos) 4))
      (total-review-previous)
      (should (= (line-number-at-pos) 1))
      (total-review-previous)
      (should (= (line-number-at-pos) 4))
      (total-review-next)
      (should (= (line-number-at-pos) 1))
      (goto-char (point-max))
      (total-review-next)
      (should (= (line-number-at-pos) 1)))
    (cl-letf (((symbol-function 'total-review--sync)
               (lambda (&rest _) '(:working "11-11" :baseline "1111"))))
      (should-error (total-review-previous) :type 'user-error))
    (cl-letf (((symbol-function 'total-review--sync)
               (lambda (&rest _) '(:working "" :baseline ""))))
      (should-error (total-review-previous) :type 'user-error))))

(ert-deftest total-review-forget-profile-active-reset ()
  "Deleting default clears all its scopes and active buffers, not other profiles."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write (expand-file-name "a.el" root) "a\nb\n"))
           (outside (total-review-tests--write
                     (expand-file-name "outside.el" total-review-tests--sources) "c\n"))
           (profile-db-file (total-review--db-file))
           (buffer nil) other-db-file)
      (total-review-tests--git-commit root "initial")
      (total-review--track-path outside)
      (let ((total-review-profile "second"))
        (total-review--track-path path)
        (total-review--track-path outside)
        (setq other-db-file (total-review--db-file)))
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            (total-review-track)
            (total-review-mode 1)
            (goto-char (point-min))
            (total-review-mark-reviewed)
            (should (equal (total-review-tests--baseline-flags) "10"))
            (should (total-review--load outside ""))
            (should (total-review--load path (total-review--project-key path)))
            (goto-char (point-max))
            (insert "unsaved\n")
            (should (timerp total-review--refresh-timer))
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
              (should-not (total-review-forget-profile "default")))
            (should (file-regular-p profile-db-file))
            (should total-review-mode)
            (should (timerp total-review--refresh-timer))
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
              (should (total-review-forget-profile "default")))
            (should (equal total-review-profile "default"))
            (should-not (file-exists-p profile-db-file))
            (should (file-regular-p other-db-file))
            (should-not total-review-mode)
            (should-not total-review--wanted)
            (should-not total-review--refresh-timer)
            (should-not total-review--git-backed-p)
            (should-not (cl-some (lambda (ov) (overlay-get ov 'total-review-overlay))
                                 (overlays-in (point-min) (point-max))))
            (should (equal (buffer-string) "a\nb\nunsaved\n"))
            (should (buffer-modified-p))
            (should (equal (with-temp-buffer (insert-file-contents path) (buffer-string))
                           "a\nb\n"))
            (should (equal (with-temp-buffer (insert-file-contents outside) (buffer-string))
                           "c\n"))
            (let ((total-review-profile "second"))
              (should (total-review--load path))
              (should (total-review--load outside)))
            ;; The selected profile is recreated only when new data is saved.
            (goto-char (point-min))
            (total-review-mark-reviewed)
            (should (file-regular-p profile-db-file))
            (should-not (plist-get (total-review--load path) :tracked)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-forget-profile-inactive-preserves-active-buffer ()
  "Forgetting a different profile does not change active review state."
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "sample.el" total-review-tests--sources) "a\nb\n"))
           (buffer (find-file-noselect path)) other-db-file)
      (unwind-protect
          (with-current-buffer buffer
            (let ((total-review-profile "second"))
              (total-review-track)
              (setq other-db-file (total-review--db-file)))
            (total-review-track)
            (total-review-mode 1)
            (goto-char (point-min))
            (total-review-mark-reviewed)
            (let ((state (total-review--load path))
                  (overlays (overlays-in (point-min) (point-max))))
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                (should (total-review-forget-profile "second")))
              (should-not (file-exists-p other-db-file))
              (should (equal total-review-profile "default"))
              (should (equal state (total-review--load path)))
              (should total-review-mode)
              (should (equal overlays (overlays-in (point-min) (point-max))))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest total-review-forget-profile-completion ()
  "Completion requires an existing profile name and defaults to the active one."
  (total-review-tests--sandbox
    (should-not (total-review--existing-profiles))
    (let ((total-review-profile "second"))
      (total-review--db-query "DELETE FROM files" nil t))
    (total-review--db-query "DELETE FROM files" nil t)
    (let ((prompts 0))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection _predicate require-match
                          &optional _initial _history default _inherit)
                   (should (equal (sort (copy-sequence collection) #'string<)
                                  '("default" "second")))
                   (should require-match)
                   (should (equal default "default"))
                   "second"))
                ((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (cl-incf prompts) t)))
        (call-interactively #'total-review-forget-profile))
      (should (= prompts 1)))
    (should (equal (total-review--existing-profiles) '("default")))))

(ert-deftest total-review-forget-profile-missing-and-invalid ()
  "Missing or invalid profile names cannot trigger a deletion prompt."
  (total-review-tests--sandbox
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (&rest _) (ert-fail "Unexpected confirmation"))))
      (should-not (total-review-forget-profile "default"))
      (should-error (total-review-forget-profile "../outside"))
      (should-error (total-review-forget-profile nil))
      (should-error (call-interactively #'total-review-forget-profile)
                    :type 'user-error))))

(ert-deftest total-review-forget-profile-refuses-symlinks ()
  "Never open or delete a symbolic-link database."
  (total-review-tests--sandbox
    (let* ((external (total-review-tests--write
                      (expand-file-name "keep.sqlite" total-review-tests--sources) "keep"))
           (db-file (total-review--db-file)))
      (make-symbolic-link external db-file)
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (ert-fail "Unexpected confirmation"))))
        (should-error (total-review-forget-profile "default") :type 'user-error))
      (should-error (total-review--db-query "SELECT path FROM files" nil) :type 'user-error)
      (should (file-symlink-p db-file))
      (should (equal (with-temp-buffer (insert-file-contents external) (buffer-string)) "keep")))))

(ert-deftest total-review-sqlite-round-trip-and-lazy-creation ()
  "Use real SQL keys, preserve snapshot text, and avoid creating data on reads."
  (total-review-tests--sandbox
    (let* ((text "line \"quote\" \u03bb\nlast")
           (path (total-review-tests--write
                  (expand-file-name "a'b-λ.txt" total-review-tests--sources) text))
           (path (file-truename path))
           (project-key (total-review--project-key path))
           (db-file (total-review--db-file)))
      (should-not (total-review--load path project-key))
      (should-not (total-review--db-paths project-key))
      (should-not (file-exists-p db-file))
      (total-review--track-path path)
      (should (file-regular-p db-file))
      (should (equal (total-review--db-paths project-key) (list path)))
      (should (equal (plist-get (total-review--load path project-key) :snapshot) text))
      ;; Escaped control characters must also survive SQLite TEXT storage.
      (let* ((state (total-review--load path project-key))
             (snapshot (concat text (string 0))))
        (total-review--write-state path (plist-put state :snapshot snapshot) project-key)
        (should (equal (plist-get (total-review--load path project-key) :snapshot) snapshot)))
      (should (equal (total-review--db-query
                      "SELECT project, path FROM files" nil)
                     (list (list project-key path)))))))

(ert-deftest total-review-sqlite-corrupt-record-reported ()
  "Malformed records must not be silently interpreted as fresh progress."
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "sample.txt" total-review-tests--sources) "a\n"))
           (project-key (total-review--project-key path)))
      (total-review--track-path path)
      (total-review--db-query "UPDATE files SET state = ? WHERE project = ? AND path = ?"
                              (list "broken" project-key path) t)
      (should-error (total-review--load path project-key))
      (let ((stats (total-review--collect project-key)))
        (should-not (plist-get stats :entries))
        (should (= (length (plist-get stats :errors)) 1))))))

(ert-deftest total-review-recover-amended-commits ()
  "Recover the union of similar historical versions after repeated amends."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "sample.txt" root) "a\nb\nc\nd\ne\n"))
           buffer first-blob second-blob)
      (total-review-tests--git-commit root "initial")
      (setq buffer (find-file-noselect path))
      (unwind-protect
          (with-current-buffer buffer
            ;; The common ancestor has only line four reviewed.
            (goto-char (point-min))
            (forward-line 3)
            (total-review-mark-reviewed)
            (goto-char (point-min))
            (forward-line 4)
            (delete-region (line-beginning-position) (line-end-position))
            (insert "first")
            (save-buffer)
            (total-review-tests--git-commit root "change last line")
            (setq first-blob (plist-get (total-review--git-info path) :blob))
            (goto-char (point-min))
            (total-review-mark-reviewed)
            (forward-line 2)
            (total-review-mark-reviewed)
            (forward-line 2)
            (total-review-mark-reviewed)
            (should (equal (total-review-tests--baseline-flags) "10111"))
            ;; Amend twice, changing only the last line each time.
            (dolist (text '("second" "third"))
              (goto-char (point-min))
              (forward-line 4)
              (delete-region (line-beginning-position) (line-end-position))
              (insert text)
              (save-buffer)
              (total-review-tests--git root "add" "--all")
              (total-review-tests--git root "-c" "user.name=Total Review Tests"
                                       "-c" "user.email=total-review@example.invalid"
                                       "-c" "commit.gpgsign=false"
                                       "commit" "-q" "--amend" "--no-edit")
              (when (equal text "second")
                (setq second-blob (plist-get (total-review--git-info path) :blob))
                (goto-char (point-min))
                (forward-line 1)
                (total-review-mark-reviewed)
                (should (equal (total-review-tests--baseline-flags) "01010"))))
            ;; Current HEAD has not been synchronized. Cancellation must
            ;; preserve even the active blob and list of saved versions.
            (let ((before (total-review--load path))
                  (total-review-recover-similarity-threshold 81))
              (cl-letf (((symbol-function 'yes-or-no-p)
                         (lambda (&rest _) (ert-fail "No qualifying versions"))))
                (total-review-recover))
              (should (equal before (total-review--load path)))
              (let ((total-review-recover-similarity-threshold 80))
                (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
                  (should-not (total-review-recover)))
                (should (equal before (total-review--load path)))
                ;; An unsaved edit must not be part of the recovery diff.
                (goto-char (point-min))
                (insert "unsaved\n")
                (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                  (should (total-review-recover)))))
            (should (equal (total-review-tests--baseline-flags) "11110"))
            (should (equal (total-review-tests--working-flags) "-11110"))
            (let ((state (total-review--load path)))
              (should-not (plist-get state :tracked))
              (should (equal (plist-get (total-review--git-version state first-blob) :flags)
                             "10111"))
              (should (equal (plist-get (total-review--git-version state second-blob) :flags)
                             "01010"))
              ;; Repeating recovery adds nothing and does not ask again.
              (cl-letf (((symbol-function 'yes-or-no-p)
                         (lambda (&rest _) (ert-fail "Nothing left to recover"))))
                (total-review-recover))
              (should (equal state (total-review--load path)))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer))))))

(ert-deftest total-review-recover-skips-unavailable-blobs ()
  "Unavailable historical blobs do not prevent recovery from surviving ones."
  (total-review-tests--sandbox
    (let* ((root (total-review-tests--git-repo))
           (path (total-review-tests--write
                  (expand-file-name "sample.txt" root) "a\nb\nc\nd\ne\n"))
           (total-review-recover-similarity-threshold 80))
      (total-review-tests--git-commit root "initial")
      (let ((old-blob (plist-get (total-review--git-info path) :blob)))
        (total-review-tests--write path "a\nb\nc\nd\nf\n")
        (total-review-tests--git-commit root "new version")
        (let* ((blob (plist-get (total-review--git-info path) :blob))
               (baseline "01000")
               (versions (list (list :blob "unavailable" :flags "11111")
                               (list :blob old-blob :flags "10101")))
               (before (copy-tree versions)))
          (should (equal (total-review--recover-flags root blob versions baseline)
                         '("11100" 1)))
          (should (equal baseline "01000"))
          (should (equal versions before)))))))

(ert-deftest total-review-recover-requires-git-history ()
  (total-review-tests--sandbox
    (let* ((path (total-review-tests--write
                  (expand-file-name "snapshot.txt" total-review-tests--sources) "one\n"))
           (buffer (find-file-noselect path)))
      (unwind-protect
          (with-current-buffer buffer
            (should-error (total-review-recover) :type 'user-error)
            (should-not (file-exists-p (total-review--db-file)))
            (total-review-mark-reviewed)
            (let ((before (total-review--load path)))
              (should-error (total-review-recover) :type 'user-error)
              (should (equal before (total-review--load path)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(provide 'total-review-tests)
;;; total-review-tests.el ends here
