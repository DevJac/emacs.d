;;; total-review-tests.el --- Tests for total-review -*- lexical-binding: t; -*-

;;; Commentary:

;; Run from the directory containing both files.
;;
;; emacs -Q --batch -L . -l total-review-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'total-review)

(defmacro total-review-test--project (&rest body)
  "Run BODY with a private repository and a separate SQLite database."
  (declare (indent 0))
  `(let* ((temp-directory (make-temp-file "review-test-" t))
          (root (file-name-as-directory (expand-file-name "repo" temp-directory)))
          (total-review-database-file (expand-file-name "test.sqlite" temp-directory))
          (total-review--db nil)
          (total-review--db-filename nil)
          (global-total-review-mode nil)
          (process-environment (copy-sequence process-environment)))
     (setenv "GIT_CONFIG_GLOBAL" "/dev/null")
     (setenv "GIT_CONFIG_NOSYSTEM" "1")
     (dolist (name '("GIT_DIR" "GIT_WORK_TREE" "GIT_INDEX_FILE" "GIT_COMMON_DIR"))
       (setenv name nil))
     (unwind-protect
         (with-temp-buffer
           (make-directory root)
           (setq default-directory root)
           (total-review--git root "init" "-q")
           ;; Give the buffer a filename only while the test runs.
           ;;
           ;; Tests edit the buffer to simulate unsaved changes.  Once
           ;; the binding ends, Emacs can discard the temporary buffer
           ;; without asking whether to save those changes.
           (let ((buffer-file-name (total-review--filename root "a")))
             (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
               ,@body)))
       (when total-review--db (sqlite-close total-review--db))
       (delete-directory temp-directory t))))

(ert-deftest total-review-test-discard-unsaved-edits ()
  "Check that an interrupted test leaves no file to save at cleanup."
  (let (temporary)
    (catch 'stop
      (total-review-test--project
        (setq temporary (current-buffer))
        (insert "unsaved edit")
        (throw 'stop nil)))
    (should-not (buffer-live-p temporary))))

(defun total-review-test--commit (content &optional relative-path)
  "Commit CONTENT at RELATIVE-PATH and return its blob ID."
  (setq relative-path (or relative-path "a"))
  (let ((root default-directory))
    (write-region content nil (total-review--filename root relative-path) nil 'silent)
    (total-review--git root "add" "--" relative-path)
    (total-review--git root "-c" "user.name=Test" "-c" "user.email=t@example.org"
                       "commit" "-qm" "test")
    (total-review--blob-id root relative-path "HEAD")))

(ert-deftest total-review-test-filename ()
  "Resolve Git names relative to the project, including a literal tilde."
  (let ((root "/some/project/"))
    (should (equal (total-review--filename root "src/player.gd")
                   "/some/project/src/player.gd"))
    (should (equal (total-review--filename root "~/player.gd")
                   "/some/project/~/player.gd"))))

(ert-deftest total-review-test-pack-reviewed ()
  "Check the stored bytes independently of the unpacker."
  (let ((packed-reviewed (total-review--pack-reviewed
                          (bool-vector t nil nil nil nil nil nil t t))))
    (should-not (multibyte-string-p packed-reviewed))
    (should (equal packed-reviewed (unibyte-string #x81 #x80))))
  (should (equal (total-review--pack-reviewed (bool-vector)) "")))

(ert-deftest total-review-test-unpack-reviewed ()
  "Read only the requested lines, even when the padding bits are set."
  (should (equal (total-review--unpack-reviewed (unibyte-string #x41 #xff) 10)
                 (bool-vector nil t nil nil nil nil nil t t t)))
  (should (equal (total-review--unpack-reviewed "" 0) (bool-vector))))

(ert-deftest total-review-test-packed-bits ()
  "Round-trip packed review bits through SQLite across byte boundaries."
  (total-review-test--project
    (dolist (line-count '(0 1 4 7 8 9 16 19 256))
      (let ((reviewed (make-bool-vector line-count t)))
        (when (> line-count 3) (aset reviewed 3 nil))
        (total-review--db-put root "a" "id" reviewed)
        (should (equal (total-review--db-get root "a" "id") reviewed))
        (should (equal (total-review--db-get root "a" "id" line-count) reviewed))
        (should-error (total-review--db-get root "a" "id" (1+ line-count)))
        (should (equal (sqlite-select total-review--db
                                      "SELECT typeof(reviewed),length(reviewed) FROM reviews")
                       (list (list "blob" (/ (+ line-count 7) 8)))))))
    (should-not (total-review--db-get root "b" "id"))
    (should-not (total-review--db-get "/elsewhere/" "a" "id"))))

(ert-deftest total-review-test-line-count ()
  "Count lines using POSIX/Git semantics, including unterminated last lines."
  (should (= 0 (total-review--line-count "")))
  (should (= 1 (total-review--line-count "a")))
  (should (= 1 (total-review--line-count "a\n")))
  (should (= 1 (total-review--line-count "\n")))
  (should (= 2 (total-review--line-count "a\n\n")))
  (should (= 2 (total-review--line-count "a\nb"))))

(ert-deftest total-review-test-tree ()
  "List regular files with optional sizes, skipping symlinks and preserving tricky names."
  (total-review-test--project
    (let* ((a-blob (total-review-test--commit "hello\n" "a"))
           (sub-dir (expand-file-name "sub" root)))
      (make-directory sub-dir)
      (let ((sub-blob (total-review-test--commit "1234567890" "sub/two words\tname")))
        (make-symbolic-link "a" (total-review--filename root "link"))
        (total-review--git root "add" "--" "link")
        (total-review--git root "-c" "user.name=Test" "-c" "user.email=t@example.org"
                           "commit" "-qm" "add symlink")
        (should (equal (total-review--tree root "HEAD")
                       (list (list "a" a-blob nil)
                             (list "sub/two words\tname" sub-blob nil))))
        (should (equal (total-review--tree root "HEAD" nil t)
                       (list (list "a" a-blob 6)
                             (list "sub/two words\tname" sub-blob 10))))
        (should (equal (total-review--tree root "HEAD" "sub/two words\tname" t)
                       (list (list "sub/two words\tname" sub-blob 10))))
        (should (equal (total-review--blob-id root "sub/two words\tname" "HEAD") sub-blob))
        (should-not (total-review--blob-id root "sub" "HEAD"))
        (should-not (total-review--blob-id root "link" "HEAD"))))))

(ert-deftest total-review-test-diff-hunks ()
  "Convert Git diff headers into zero-based (old-index old-count new-index new-count) hunks."
  (should (equal (total-review--diff-hunks "" "a\n")
                 '((0 0 0 1))))
  (should (equal (total-review--diff-hunks "a\n" "")
                 '((0 1 0 0))))
  (should (equal (total-review--diff-hunks "a\nb\nc\n" "a\nB\nc\n")
                 '((1 1 1 1))))
  (should (equal (total-review--diff-hunks "a\nb\nc\n" "x\na\nb\nC\nD\n")
                 '((0 0 0 1) (2 1 3 2)))))

(ert-deftest total-review-test-hunks ()
  "Map unchanged lines across insertions, deletions, and edits."
  (pcase-dolist (`(,old-content ,new-content ,expected)
                 '(("" "" []) ("" "a\n" [nil]) ("a\n" "" [])
                   ("a" "a\n" [nil]) ("a\n\n" "a\n\n" [1 2])
                   ("a\nb\nc\n" "b\nc\n" [2 3])
                   ("a\nb\nc\n" "a\nB\nc\n" [1 nil 3])
                   ("x\ny\n" "\nx\ny\nz\n" [nil 1 2 nil])
                   ("α\nb\nc\nd\ne" "α\nb \nd\ne" [1 nil 4 5])))
    (should (equal expected (total-review--line-map old-content new-content)))))

(ert-deftest total-review-test-edits-and-overlay-lifetime ()
  "Verify marking, narrowing, timers, and overlay cleanup."
  (total-review-test--project
    (let* ((blob-id (total-review-test--commit "a\n\nb\n"))
           (foreign (make-overlay 1 1)))
      (total-review-track-project)
      (insert "local\na\n\nb\n")
      (set-buffer-modified-p nil)
      (total-review-mode 1)
      (should (equal (total-review-refresh) '(7)))
      (let ((group (cl-remove-if-not (lambda (o) (overlay-get o 'total-review))
                                     (overlays-in (point-min) (point-max)))))
        (should (length= group 1))
        (should (= 7 (overlay-start (car group))))
        (should (= (point-max) (overlay-end (car group))))
        (should (get-char-property 9 'face))
        (should-not (overlay-get (car group) 'before-string)))
      (should-not (buffer-modified-p))
      (goto-char 1)
      (total-review-mark-reviewed)
      (should (equal (total-review--db-get root "a" blob-id) (bool-vector nil nil nil)))
      (let ((transient-mark-mode t))
        (push-mark 10 t t)
        (total-review-mark-reviewed))
      (should (= (point) 1))
      (should (equal (total-review--db-get root "a" blob-id) (bool-vector t t nil)))
      (narrow-to-region 9 12)
      (goto-char 9)
      (total-review-mark-unreviewed)
      (should (equal (total-review--db-get root "a" blob-id) (bool-vector t nil nil)))
      (insert "x")
      (should (timerp total-review--timer))
      (total-review-mode -1)
      (widen)
      (should-not total-review--timer)
      (should (overlay-buffer foreign))
      (should-not (cl-some (lambda (o) (overlay-get o 'total-review))
                           (overlays-in 1 (point-max)))))))

(ert-deftest total-review-test-first-parent-and-manual-recovery ()
  "Carry reviews from parents, recover by similarity threshold, and reset history."
  (total-review-test--project
    (let* ((original-content "a\nb\nc\nd\ne\n")
           (first-blob-id (total-review-test--commit original-content)))
      (total-review--db-put root "a" first-blob-id (bool-vector t t nil nil nil))
      (let ((second-blob-id (total-review-test--commit "a\nB\nc\nd\ne\n")))
        (should (equal (total-review--head-review root "a" second-blob-id)
                       (bool-vector t nil nil nil nil)))
        (total-review--db-put root "a" second-blob-id (bool-vector nil nil t nil nil)))
      (let ((third-blob-id (total-review-test--commit "a\nb\nc\nd\nE\n")))
        (total-review-test--commit "other" "b")
        (should (equal (total-review--head-review root "a" third-blob-id)
                       (make-bool-vector 5 nil)))
        (total-review-transfer-history 81)
        (should (zerop (bool-vector-count-population (total-review--db-get root "a" third-blob-id))))
        (total-review-transfer-history)
        (should (equal (total-review--db-get root "a" third-blob-id) (bool-vector t t nil nil nil)))
        (total-review-transfer-history 60)
        (should (equal (total-review--db-get root "a" third-blob-id) (bool-vector t t t nil nil)))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (total-review-reset-project))
        (total-review-transfer-history 0)
        (should (equal (total-review--db-get root "a" third-blob-id) (make-bool-vector 5 nil)))))))

(ert-deftest total-review-test-bulk-exclusions-and-explicit-selection ()
  "Skip binary and excluded files in bulk tracking, while allowing explicit text files."
  (total-review-test--project
    (total-review-test--commit "ok\n" "a")
    (total-review-test--commit "data\0" "bytes")
    (total-review-test--commit "test" "x.min.js")
    (total-review-test--commit "image" "x.png")
    (total-review-test--commit "opaque binary\n" ".gitattributes")
    (total-review-test--commit "looks like text" "opaque")
    (total-review-track-project)
    (should (equal (sort (total-review--relative-paths root) #'string<) '(".gitattributes" "a")))
    (total-review-test--commit "late" "later")
    (should-not (total-review--tracked-p root "later"))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "x.min.js")))
      (total-review-track-file))
    (should (total-review--tracked-p root "x.min.js"))))

(ert-deftest total-review-test-missing-paths ()
  "Untrack files absent from the working tree only after confirmation."
  (total-review-test--project
    (total-review-test--commit "x")
    (total-review-test--commit "y" "b")
    (total-review-track-project)
    (delete-file "a")
    (save-window-excursion
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
        (total-review-untrack-missing-files))
      (should (total-review--tracked-p root "a"))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (total-review-untrack-missing-files)))
    (should (equal (total-review--relative-paths root) '("b")))))

(ert-deftest total-review-test-groups-and-report ()
  "Wrap between unreviewed groups and keep local edits out of report totals."
  (total-review-test--project
    (insert "a\nb\nc\n")
    (total-review-test--commit (buffer-string))
    (total-review-track-project)
    (total-review-mode 1)
    (goto-char 3)
    (total-review-mark-reviewed)
    (total-review-next-unreviewed)
    (should (= (point) 5))
    (total-review-next-unreviewed)
    (should (= (point) 1))
    (total-review-previous-unreviewed)
    (should (= (point) 5))
    (insert "extra\n")
    (with-temp-buffer
      (setq default-directory root)
      (total-review--render-report)
      (should (search-forward "1 / 3 lines (33.33%)" nil t)))))

(ert-deftest total-review-test-report-ui ()
  "Sort report columns and preserve sort order across `revert-buffer'."
  (total-review-test--project
    (let ((blob-id (total-review-test--commit "first\nsecond\n")))
      (total-review-test--commit "single\n" "b")
      (total-review-track-project)
      (save-window-excursion
        (total-review-report)
        (let ((report (current-buffer)))
          (unwind-protect
              (cl-labels ((first-relative-path ()
                            (save-excursion
                              (goto-char (point-min))
                              (re-search-forward "^[-]+$")
                              (forward-line 1)
                              (button-get (next-button (point)) 'relative-path)))
                          (sort-total ()
                            (goto-char (point-min))
                            (search-forward "Pending")
                            (search-forward "Total")
                            (button-activate (button-at (1- (point))))))
                (should (eq major-mode 'special-mode))
                (should (equal (first-relative-path) "a"))
                (should (search-forward "Tracked files: 2\n" nil t))
                (should (search-forward "0 / 3 lines (0.00%)" nil t))
                (sort-total)
                (should (equal (first-relative-path) "b"))
                (total-review--db-put root "a" blob-id (bool-vector t nil))
                (revert-buffer nil t)
                (should (equal (first-relative-path) "b"))
                (should (search-forward "1 / 3 lines (33.33%)" nil t))
                (should (re-search-forward "^ +1 +2 +3 +33\\.33% +Totals" nil t))
                (sort-total)
                (should (equal (first-relative-path) "a")))
            (kill-buffer report)))))))

(ert-deftest total-review-test-report-diagnostics ()
  "Report absent files and corrupted rows without reading cached blobs."
  (total-review-test--project
    (total-review-test--commit "one\n")
    (total-review-test--commit "bad\n" "b")
    (total-review-track-project)
    (total-review--db-put root "missing" "old" (bool-vector t))
    (sqlite-execute total-review--db "UPDATE reviews SET line_count=10 WHERE path='b'")
    (with-temp-buffer
      (setq default-directory root)
      (cl-letf (((symbol-function 'total-review--content)
                 (lambda (&rest _) (ert-fail "Read cached file contents")))
                ((symbol-function 'total-review--line-map)
                 (lambda (&rest _) (ert-fail "Compared working text"))))
        (total-review--render-report))
      (should (search-forward "Tracked files: 3 (1 included in totals)" nil t))
      (should (search-forward "0 / 1 lines" nil t))
      (should (search-forward "Absent from HEAD: 1" nil t))
      (should (search-forward "Errors: 1 (excluded from totals)" nil t))
      (should (search-forward "Totals" nil t))
      (should (search-forward "missing" nil t))
      (should (search-forward "b — Inconsistent review data" nil t)))))

(ert-deftest total-review-test-random-weights-and-retries ()
  "Weight random selection by pending lines and retry after vanishing slots."
  (total-review-test--project
    (total-review-test--commit "1\n2\n3\n")
    (total-review-test--commit "4\n" "b")
    (total-review-track-project)
    (let ((calls 0) draws)
      (cl-letf (((symbol-function 'total-review--pending-lines)
                 (lambda (_root filename _blob-id _reviewed)
                   (cl-incf calls)
                   (if (string-suffix-p "/b" filename) '(8) '(2 5))))
                ((symbol-function 'random)
                 (lambda (n)
                   (unless draws (ert-fail "Unexpected retry"))
                   (should (= (caar draws) n))
                   (cdr (pop draws)))))
        ;; The one-line file occupies slot zero.  The last slot
        ;; in the other file disappeared during editing.
        (setq draws '((4 . 0)))
        (should (= 8 (cdr (total-review--random-target root))))
        (should (= calls 1))
        (setq draws '((4 . 3) (3 . 2)))
        (should (= 5 (cdr (total-review--random-target root))))
        (should (= calls 2))
        (setq draws '((4 . 3) (3 . 0)))
        (should (= 8 (cdr (total-review--random-target root))))
        (should (= calls 4))))))

(ert-deftest total-review-test-dired-marks ()
  "Track, reset, and untrack files marked in Dired."
  (total-review-test--project
    (total-review-test--commit "one")
    (total-review-test--commit "two" "b file")
    (let ((buffer (dired-noselect root)))
      (unwind-protect
          (with-current-buffer buffer
            (dired-goto-file (total-review--filename root "b file"))
            (dired-mark 1)
            (total-review-track-dired)
            (should (equal (total-review--relative-paths root) '("b file")))
            (let ((blob-id (cadr (assoc "b file" (total-review--tree root "HEAD")))))
              (total-review--db-put root "b file" blob-id (bool-vector t))
              (total-review-track-project)
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
                (total-review-reset-dired)
                (should (equal (total-review--db-get root "b file" blob-id) (bool-vector nil)))
                (total-review-untrack-dired)
                (should (equal (total-review--relative-paths root) '("a"))))))
        (kill-buffer buffer)))))

(ert-deftest total-review-test-branch-revisit ()
  "Keep per-blob reviews independent when switching between branches."
  (total-review-test--project
    (let ((blob-id (total-review-test--commit "first\nsecond\n")))
      (total-review-track-project)
      (insert "first\nsecond\n")
      (goto-char 1)
      (total-review-mark-reviewed)
      (total-review--git root "checkout" "-qb" "topic-review")
      (total-review-test--commit "new\nfirst\nsecond\n")
      (should (equal (nth 3 (total-review--view)) (bool-vector nil t nil)))
      (total-review-mark-unreviewed)
      (total-review--git root "checkout" "-q" "-")
      (should (equal blob-id (nth 2 (total-review--view))))
      (should (equal (nth 3 (total-review--view)) (bool-vector t nil))))))

(ert-deftest total-review-test-complete-missing-path ()
  "Allow resetting and untracking a tracked file deleted from disk."
  (total-review-test--project
    (let ((blob-id (total-review-test--commit "a")))
      (total-review--db-put root "a" blob-id (bool-vector t))
      (delete-file "a")
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                ((symbol-function 'completing-read)
                 (lambda (_prompt relative-paths &rest args)
                   (should (equal relative-paths '("a")))
                   (should (equal (nth 4 args) "a"))
                   "a")))
        (total-review-reset-file)
        (should (equal (total-review--db-get root "a" blob-id) (bool-vector nil)))
        (total-review-untrack-file)
        (should-not (total-review--relative-paths root))))))

(ert-deftest total-review-test-size-before-content ()
  "Reject oversized files before reading their blob contents."
  (total-review-test--project
    (total-review-test--commit "large\n")
    (let ((total-review-max-file-size 3))
      (cl-letf (((symbol-function 'total-review--content)
                 (lambda (&rest _) (ert-fail "Read oversized blob"))))
        (total-review-track-project)
        (should (equal (total-review--track root nil nil t)
                       '(("a" . "Over size limit (6 bytes)"))))
        (should-not (total-review--relative-paths root)))
      (total-review--track root (list "a") t)
      (should (total-review--tracked-p root "a")))))

(ert-deftest total-review-test-detect-inconsistent-storage ()
  "Signal an error when stored review length disagrees with the blob or byte size."
  (total-review-test--project
    (let ((blob-id (total-review-test--commit "first\nsecond\n")))
      (total-review--db-put root "a" blob-id (bool-vector nil))
      (should-error (total-review--view))
      (sqlite-execute total-review--db "UPDATE reviews SET line_count=9")
      (should-error (total-review--db-get root "a" blob-id)))))

(ert-deftest total-review-test-mark-compares-once ()
  "Reuse the current view when marking so the buffer is diffed only once."
  (total-review-test--project
    (total-review-test--commit "first\nsecond\n")
    (insert "first\nlocal\n")
    (goto-char 1)
    (total-review-track-project)
    (total-review-mode 1)
    (let ((original-function (symbol-function 'total-review--line-map))
          (calls 0))
      (cl-letf (((symbol-function 'total-review--line-map)
                 (lambda (old-content new-content) (cl-incf calls) (funcall original-function old-content new-content))))
        (total-review-mark-reviewed)
        (should (= calls 1))))
    (should (string-match-p "1/2 reviewed" (total-review-progress)))
    (should-not (get-char-property 1 'total-review))))

(ert-deftest total-review-test-auto-refresh-failure ()
  "Clear stale overlays on auto-refresh error while explicit refresh still signals."
  (total-review-test--project
    (total-review-test--commit "hello\n")
    (total-review-track-project)
    (insert "hello\n")
    (total-review-mode 1)
    (insert "x")
    (let ((timer total-review--timer))
      (insert "y")
      (should (timerp timer))
      (should (eq timer total-review--timer)))
    (cl-letf (((symbol-function 'total-review--view) (lambda () (error "Test failure"))))
      (run-hooks 'after-save-hook)
      (should-not total-review--timer)
      (should-not (get-char-property 1 'total-review))
      (should-error (total-review-refresh)))))

(ert-deftest total-review-test-merge-parent-order ()
  "Check merge parents in Git order and stop at the first stored review."
  (total-review-test--project
    (total-review-test--commit "base\n")
    (total-review--git root "checkout" "-qb" "other")
    (let ((second-blob-id (total-review-test--commit "base\nadded\n")))
      (total-review--db-put root "a" second-blob-id (bool-vector nil t))
      (total-review--git root "checkout" "-q" "-")
      (let ((first-blob-id (total-review-test--commit "first\nbase\n")))
        (total-review--git root "-c" "user.name=Test" "-c" "user.email=t@example.org"
                           "merge" "--no-commit" "--no-ff" "-s" "ours" "other")
        (let* ((content "first\nbase\nadded\n")
               (blob-id (total-review-test--commit content)))
          (should (equal (total-review--head-review root "a" blob-id)
                         (bool-vector nil nil t)))
          (total-review--db-put root "a" first-blob-id (bool-vector nil nil))
          (should (equal (total-review--transfer-or-create-new-head-review
                          root "a" blob-id content)
                         (bool-vector nil nil nil))))))))

(ert-deftest total-review-test-random-uses-live-text ()
  "Jump to the current buffer line position reflecting unsaved edits."
  (total-review-test--project
    (total-review-test--commit "first\nsecond\n")
    (total-review-test--commit "removed\n" "b")
    (total-review-track-project)
    (delete-file "b")
    (insert "changed\nextra\nsecond\n")
    (let ((source (current-buffer)))
      (cl-letf (((symbol-function 'find-file)
                 (lambda (filename)
                   (should (equal filename buffer-file-name))
                   (set-buffer source))))
        (total-review-random-project)
        (should (= (line-number-at-pos) 3))
        (total-review-mark-reviewed)
        (should-error (total-review-random-project) :type 'user-error)))))

(ert-deftest total-review-test-bulk-confirmation ()
  "Confirm bulk tracking with accurate counts while skipping prompts for single files."
  (total-review-test--project
    (total-review-test--commit "one")
    (total-review-test--commit "two" "b")
    (total-review-test--commit "image" "icon.ICO")
    (let (questions exclusions)
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (prompt) (push prompt questions) nil))
                ((symbol-function 'total-review--show-skipped)
                 (lambda (entries) (setq exclusions entries)))
                ((symbol-function 'completing-read) (lambda (&rest _) "a"))
                ((symbol-function 'total-review--dired-relative-paths) (lambda (_) '("b"))))
        (total-review-track-file)
        (should-not questions)
        (total-review-track-project)
        (should (string-match-p "1 new .*1 already tracked, 1 skipped" (car questions)))
        (should (equal exclusions '(("icon.ICO" . "Binary extension"))))
        (total-review-track-dired)
        (should (= 2 (length questions)))
        (should (equal (total-review--relative-paths root) '("a")))
        (total-review--track root '("b") t)
        (total-review-track-project)
        (should (= 2 (length questions)))))))

(ert-deftest total-review-test-confirm-before-erasing ()
  "Prompt before resetting or untracking only when there is data to erase."
  (total-review-test--project
    (let ((blob-id (total-review-test--commit "one")) prompts)
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "a"))
                ((symbol-function 'yes-or-no-p)
                 (lambda (prompt) (push prompt prompts) nil)))
        (total-review-untrack-project)
        (total-review-track-project)
        (total-review-reset-project)
        (total-review-reset-file)
        (should-not prompts)
        (total-review--db-put root "a" blob-id (bool-vector t))
        (total-review-reset-file)
        (total-review-untrack-file)
        (total-review-reset-project)
        (total-review-untrack-project)
        (should (= 4 (length prompts)))
        (should (equal (total-review--db-get root "a" blob-id) (bool-vector t)))))))

(ert-deftest total-review-test-preview-without-writing ()
  "Leave the database unchanged when declining a history transfer."
  (total-review-test--project
    (let ((old-blob-id (total-review-test--commit "a\nb\nc\nd\ne\n")) prompts)
      (total-review--db-put root "a" old-blob-id (bool-vector t nil nil nil nil))
      (total-review-test--commit "unrelated\n")
      (let ((blob-id (total-review-test--commit "a\nb\nc\nd\nX\n")))
        (cl-letf (((symbol-function 'y-or-n-p)
                   (lambda (prompt) (push prompt prompts) nil)))
          (total-review-transfer-history 81)
          (should-not prompts)
          (total-review-transfer-history)
          (should (string-match-p "Recover 1 .*from 1 similar" (car prompts)))
          (should-not (total-review--db-get root "a" blob-id)))
        (total-review-transfer-history)
        (should (equal (total-review--db-get root "a" blob-id) (bool-vector t nil nil nil nil)))))))

(ert-deftest total-review-test-custom-binary-extensions ()
  "Respect customized binary extensions while still rejecting NUL bytes."
  (total-review-test--project
    (should (= 35 (length total-review-binary-extensions)))
    (total-review-test--commit "looks like text" "data.Custom")
    (total-review-test--commit "a\0b" "raw")
    (let ((total-review-binary-extensions '("CUSTOM")))
      (should-error (total-review--track root '("data.Custom") t) :type 'user-error))
    (let ((total-review-binary-extensions nil))
      (total-review--track root '("data.Custom") t)
      (should (total-review--tracked-p root "data.Custom"))
      (should-error (total-review--track root '("raw") t) :type 'user-error))))

(ert-deftest total-review-test-prefix-selects-missing-files ()
  "Exercise both prefix commands with the actual CRM parser."
  (total-review-test--project
    (let ((current-prefix-arg '(4))
          (crm-separator ",")
          (accept nil)
          prompts)
      (dolist (relative-path '("a" "gone,one" "gone-two" "keep"))
        (total-review--db-put root relative-path "id" (bool-vector t)))
      (cl-letf (((symbol-function 'read-from-minibuffer)
                 (lambda (prompt &rest _)
                   (should (string-match-p "separate with |" prompt))
                   "gone,one|gone-two|gone,one"))
                ((symbol-function 'yes-or-no-p)
                 (lambda (prompt) (push prompt prompts) accept)))
        (call-interactively #'total-review-untrack-file)
        (should (= 4 (length (total-review--relative-paths root))))
        (setq accept t)
        (call-interactively #'total-review-reset-file)
        (dolist (relative-path '("gone,one" "gone-two"))
          (should (equal (total-review--db-get root relative-path "id") (bool-vector nil))))
        (call-interactively #'total-review-untrack-file)
        (should (equal (sort (total-review--relative-paths root) #'string<) '("a" "keep")))
        (should (equal (total-review--db-get root "keep" "id") (bool-vector t)))
        (should (= 3 (length prompts)))
        (dolist (prompt prompts) (should (string-match-p "2 file" prompt)))))))

(ert-deftest total-review-test-prefix-default-and-annotations ()
  "Keep the visited path as default and label missing candidates."
  (total-review-test--project
    (let ((current-prefix-arg '(4)))
      (total-review--db-put root "a" "id" (bool-vector t))
      (total-review--db-put root "missing" "id" (bool-vector t))
      (cl-letf (((symbol-function 'completing-read-multiple)
                 (lambda (_prompt candidates _predicate require-match _init _hist default)
                   (should require-match)
                   (should (equal default "a"))
                   (should (member "missing" candidates))
                   (should (equal (funcall (plist-get completion-extra-properties
                                                      :annotation-function)
                                           "missing")
                                  " (missing)"))
                   nil))
                ((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (ert-fail "Empty selection prompted"))))
        (call-interactively #'total-review-untrack-file)
        (should (= 2 (length (total-review--relative-paths root))))))))

(provide 'total-review-tests)

;;; total-review-tests.el ends here
