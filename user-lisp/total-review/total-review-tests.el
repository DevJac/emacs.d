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
  `(let* ((directory (make-temp-file "review-test-" t))
          (root (file-name-as-directory (expand-file-name "repo" directory)))
          (total-review-database-file (expand-file-name "test.sqlite" directory))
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
           (setq default-directory root buffer-file-name (expand-file-name "a" root))
           (total-review--git root "init" "-q")
           ,@body)
       (when total-review--db (sqlite-close total-review--db))
       (delete-directory directory t))))

(defun total-review-test--commit (content &optional path)
  "Commit CONTENT at PATH and return its blob ID."
  (setq path (or path "a"))
  (let ((root default-directory))
    (write-region content nil (expand-file-name path root) nil 'silent)
    (total-review--git root "add" "--" path)
    (total-review--git root "-c" "user.name=Test" "-c" "user.email=t@example.org"
                       "commit" "-qm" "test")
    (cdr (assoc path (total-review--tree root "HEAD" path)))))

(ert-deftest total-review-packed-bits ()
  (total-review-test--project
   (dolist (size '(0 1 4 7 8 9 16 19 256))
     (let ((bits (make-bool-vector size t)))
       (when (> size 3) (aset bits 3 nil))
       (total-review--put root "a" "id" bits)
       (should (equal (total-review--get root "a" "id") bits))
       (should (equal (sqlite-select total-review--db
                                     "SELECT typeof(reviewed),length(reviewed) FROM reviews")
                      (list (list "blob" (/ (+ size 7) 8)))))))
   (should-not (total-review--get root "b" "id"))
   (should-not (total-review--get "/elsewhere/" "a" "id"))))

(ert-deftest total-review-hunks ()
  (pcase-dolist (`(,old ,new ,expected)
                 '(("" "" []) ("" "a\n" [nil]) ("a\n" "" [])
                   ("a" "a\n" [nil]) ("a\n\n" "a\n\n" [1 2])
                   ("a\nb\nc\n" "b\nc\n" [2 3])
                   ("a\nb\nc\n" "a\nB\nc\n" [1 nil 3])
                   ("x\ny\n" "\nx\ny\nz\n" [nil 1 2 nil])
                   ("α\nb\nc\nd\ne" "α\nb \nd\ne" [1 nil 4 5])))
    (should (equal expected (total-review--line-map old new)))))

(ert-deftest total-review-edits-and-overlay-lifetime ()
  (total-review-test--project
   (let* ((id (total-review-test--commit "a\n\nb\n"))
          (foreign (make-overlay 1 1)))
     (total-review-track-project)
     (insert "local\na\n\nb\n")
     (set-buffer-modified-p nil)
     (total-review-mode 1)
     (should (equal (total-review-refresh) '(7)))
     (should (equal (cl-loop for overlay in (overlays-at 9)
                             when (overlay-get overlay 'before-string)
                             collect (overlay-get overlay 'before-string))
                    '(" ")))
     (should-not (buffer-modified-p))
     (goto-char 1)
     (total-review-mark-reviewed)
     (should (equal (total-review--get root "a" id) (bool-vector nil nil nil)))
     (let ((transient-mark-mode t))
       (push-mark 10 t t)
       (total-review-mark-reviewed))
     (should (= (point) 1))
     (should (equal (total-review--get root "a" id) (bool-vector t t nil)))
     (narrow-to-region 9 12)
     (goto-char 9)
     (total-review-mark-unreviewed)
     (should (equal (total-review--get root "a" id) (bool-vector t nil nil)))
     (insert "x")
     (should (timerp total-review--timer))
     (total-review-mode -1)
     (widen)
     (should-not total-review--timer)
     (should (overlay-buffer foreign))
     (should-not (cl-some (lambda (o) (overlay-get o 'total-review))
                          (overlays-in 1 (point-max)))))))

(ert-deftest total-review-first-parent-and-manual-recovery ()
  (total-review-test--project
   (let* ((original "a\nb\nc\nd\ne\n")
          (first (total-review-test--commit original)))
     (total-review--put root "a" first (bool-vector t t nil nil nil))
     (let ((second (total-review-test--commit "a\nB\nc\nd\ne\n")))
       (should (equal (total-review--head-review root "a" second)
                      (bool-vector t nil nil nil nil)))
       (total-review--put root "a" second (bool-vector nil nil t nil nil)))
     (let ((third (total-review-test--commit "a\nb\nc\nd\nE\n")))
       (total-review-test--commit "other" "b")
       (should (equal (total-review--head-review root "a" third)
                      (make-bool-vector 5 nil)))
       (total-review-transfer-history 81)
       (should (zerop (bool-vector-count-population (total-review--get root "a" third))))
       (total-review-transfer-history)
       (should (equal (total-review--get root "a" third) (bool-vector t t nil nil nil)))
       (total-review-transfer-history 60)
       (should (equal (total-review--get root "a" third) (bool-vector t t t nil nil)))
       (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
         (total-review-reset-project))
       (total-review-transfer-history 0)
       (should (equal (total-review--get root "a" third) (make-bool-vector 5 nil)))))))

(ert-deftest total-review-bulk-exclusions-and-explicit-selection ()
  (total-review-test--project
   (total-review-test--commit "ok\n" "a")
   (total-review-test--commit "data\0" "bytes")
   (total-review-test--commit "test" "x.min.js")
   (total-review-test--commit "image" "x.png")
   (total-review-test--commit "opaque binary\n" ".gitattributes")
   (total-review-test--commit "looks like text" "opaque")
   (total-review-track-project)
   (should (equal (sort (total-review--paths root) #'string<) '(".gitattributes" "a")))
   (total-review-test--commit "late" "later")
   (should-not (total-review--tracked-p root "later"))
   (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "x.min.js")))
     (total-review-track-file))
   (should (total-review--tracked-p root "x.min.js"))))

(ert-deftest total-review-missing-paths ()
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
   (should (equal (total-review--paths root) '("b")))))

(ert-deftest total-review-groups-and-report ()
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
   (should (equal (substring (cadar (total-review--report-entries)) 1)
                  ["3" "1" "2" "33.3%"]))))

(ert-deftest total-review-report-ui ()
  (total-review-test--project
   (total-review-test--commit "first\nsecond\n")
   (total-review-test--commit "single\n" "b")
   (total-review-track-project)
   (save-window-excursion
     (total-review-report)
     (let ((report (current-buffer)))
       (unwind-protect
           (progn
             (setq tabulated-list-sort-key '("Lines" . nil))
             (tabulated-list-print)
             (goto-char (point-min))
             (should (equal (tabulated-list-get-id) "b"))
             (should (button-at (point)))
             (should (string-match-p "3 lines" mode-line-process)))
         (kill-buffer report))))))

(ert-deftest total-review-dired-marks ()
  (total-review-test--project
   (total-review-test--commit "one")
   (total-review-test--commit "two" "b file")
   (let ((buffer (dired-noselect root)))
     (unwind-protect
         (with-current-buffer buffer
           (dired-goto-file (expand-file-name "b file" root))
           (dired-mark 1)
           (total-review-track-dired)
           (should (equal (total-review--paths root) '("b file"))))
       (kill-buffer buffer)))))

(ert-deftest total-review-branch-revisit ()
  (total-review-test--project
   (let ((id (total-review-test--commit "first\nsecond\n")))
     (total-review-track-project)
     (insert "first\nsecond\n")
     (goto-char 1)
     (total-review-mark-reviewed)
     (total-review--git root "checkout" "-qb" "topic-review")
     (total-review-test--commit "new\nfirst\nsecond\n")
     (should (equal (nth 3 (total-review--view)) (bool-vector nil t nil)))
     (total-review-mark-unreviewed)
     (total-review--git root "checkout" "-q" "-")
     (should (equal id (nth 2 (total-review--view))))
     (should (equal (nth 3 (total-review--view)) (bool-vector t nil))))))

(ert-deftest total-review-complete-missing-path ()
  (total-review-test--project
   (let ((id (total-review-test--commit "a")))
     (total-review--put root "a" id (bool-vector t))
     (delete-file "a")
     (cl-letf (((symbol-function 'completing-read)
                (lambda (_prompt paths &rest args)
                  (should (equal paths '("a")))
                  (should (equal (nth 4 args) "a"))
                  "a")))
       (total-review-reset-file)
       (should (equal (total-review--get root "a" id) (bool-vector nil)))
       (total-review-untrack-file)
       (should-not (total-review--paths root))))))

(provide 'total-review-tests)
;;; total-review-tests.el ends here
