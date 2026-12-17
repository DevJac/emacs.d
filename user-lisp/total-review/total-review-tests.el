;; -*- lexical-binding: t; -*-

(require 'ert)
(require 'total-review)

(ert-deftest total-review-test-empty-buffer ()
  (with-temp-buffer
    (should (= (total-review--line-count) 0))))

(ert-deftest total-review-test-one-line-no-newline ()
  (with-temp-buffer
    (insert " ")
    (should (= (total-review--line-count) 1))))

(ert-deftest total-review-test-one-line-with-newline ()
  (with-temp-buffer
    (insert " \n")
    (should (= (total-review--line-count) 1))))

(ert-deftest total-review-test-multiple-lines ()
  (with-temp-buffer
    (insert "line 1\nline 2\n")
    (should (= (total-review--line-count) 2)))
  (with-temp-buffer
    (insert "line 1\nline 2")
    (should (= (total-review--line-count) 2)))
  (with-temp-buffer
    (insert "line 1\nline2\n\n")
    (should (= (total-review--line-count) 3))))

(ert-deftest total-review-test-two-empty-lines ()
  (with-temp-buffer
    (insert "\n\n")
    (should (= (total-review--line-count) 2))))

(ert-deftest total-review-test-point-not-moved ()
  (with-temp-buffer
    (insert "line 1\nline2\n\n")
    (let ((point-before (point)))
      (should (= (total-review--line-count) 3))
      (should (= (point) point-before)))
    (goto-char 3)
    (should (= (total-review--line-count) 3))
    (should (= (point) 3))))

(ert-deftest total-review-test-format-progress ()
  (should (equal (total-review--format-progress "01")
                 "Reviewed 1 / 2 lines (50.0%), 1 pending")))

(ert-deftest total-review-test-zero-flags ()
  (should (equal (total-review--format-progress "")
                 "Reviewed 0 / 0 lines (100.0%), 0 pending")))

(ert-deftest total-review-test-reviewed-flag-count ()
  (should (= (total-review--reviewed-count "0101") 2)))

(ert-deftest total-review-test-ensure-flags ()
  (with-temp-buffer
    (insert "line1\nline2\nline 3")
    (total-review--initialize-flags)
    (should (equal total-review--flags "000"))))

(ert-deftest total-review-test-mark-reviewed-in-empty-buffer ()
  (with-temp-buffer
    (total-review-mark-reviewed)
    (should (equal total-review--flags ""))))

(ert-deftest total-review-test-current-line-index ()
  (with-temp-buffer
    (insert "line 1\nline 2")
    (goto-char (point-min))
    (should (= (total-review--current-line-index) 0))
    (goto-char 10)
    (should (= (total-review--current-line-index) 1))
    (goto-char (point-max))
    (should (= (total-review--current-line-index) 1))))

(ert-deftest total-review-point-after-last-newline ()
  (with-temp-buffer
    (insert "line 1\nline 2\n")
    (goto-char (point-max))
    (total-review-mark-reviewed)
    (should (equal total-review--flags "01"))))

(ert-deftest total-review-3-line-mark-reviewed-happy-path ()
  (with-temp-buffer
    (insert "line1\nline2\nline3\n")
    (total-review--initialize-flags)
    (goto-char (point-min))
    (should (equal total-review--flags "000"))
    (total-review-mark-reviewed)
    (should (equal total-review--flags "100"))
    (goto-char 16)
    (total-review-mark-reviewed)
    (should (equal total-review--flags "101"))
    (total-review-mark-reviewed)
    (should (equal total-review--flags "101"))
    (total-review-mark-unreviewed)
    (should (equal total-review--flags "100"))
    (with-temp-buffer
      (insert "line1\nline2\nline3\n")
      (total-review--initialize-flags)
      (should (equal total-review--flags "000")))
    (goto-char (point-max))
    (total-review-mark-reviewed)
    (should (equal total-review--flags "101"))))

(ert-deftest total-review-test-creating-and-removing-overlays ()
  (with-temp-buffer
    (insert "line1\nline2\nline3")
    (total-review--initialize-flags)
    (setq total-review--flags "010")
    (goto-char (point-min))
    (should (= (length (overlays-at (point))) 0))
    (total-review--create-overlays)
    (should (= (length (overlays-at (point))) 1))
    (forward-line)
    (should (= (length (overlays-at (point))) 0))
    (forward-line)
    (should (= (length (overlays-at (point))) 1))
    (total-review--clear-overlays)
    (goto-char (point-min))
    (should (= (length (overlays-at (point))) 0))
    (forward-line)
    (should (= (length (overlays-at (point))) 0))
    (forward-line)
    (should (= (length (overlays-at (point))) 0))
    (total-review--create-overlays)
    (total-review--create-overlays)
    (should (= (length (overlays-at (point))) 1))))

(ert-deftest total-review-test-toggle-mode ()
  (with-temp-buffer
    (insert "line1\nline2\nline3")
    (with-temp-buffer
      (insert "line1\nline2\nline3")
      (total-review-mode 1)
      (goto-char (point-min))
      (should (= (length (overlays-at (point))) 1))
      (forward-line)
      (should (= (length (overlays-at (point))) 1))
      (total-review-mark-reviewed)
      (should (= (length (overlays-at (point))) 0))
      (goto-char (point-min))
      (total-review-mode -1)
      (should (= (length (overlays-at (point))) 0))
      (forward-line)
      (should (= (length (overlays-at (point))) 0))
      (goto-char (point-min))
      (total-review-mode 1)
      (should (= (length (overlays-at (point))) 1))
      (forward-line)
      (should (= (length (overlays-at (point))) 0)))
    (goto-char (point-min))
    (should (= (length (overlays-at (point))) 0))
    (forward-line)
    (should (= (length (overlays-at (point))) 0))))

(ert-deftest total-review-test-marking-lines-no-overlay-when-disabled ()
  (with-temp-buffer
    (insert "line1")
    (goto-char (point-min))
    (should (= (length (overlays-at (point))) 0))
    (total-review-mark-unreviewed)
    (should (= (length (overlays-at (point))) 0))
    (total-review-mark-reviewed)
    (should (= (length (overlays-at (point))) 0))
    (total-review-mode 1)
    (should (= (length (overlays-at (point))) 0))
    (total-review-mark-unreviewed)
    (should (= (length (overlays-at (point))) 1))
    (total-review-mark-reviewed)
    (should (= (length (overlays-at (point))) 0))
    (total-review-mode -1)
    (should (= (length (overlays-at (point))) 0))
    (total-review-mark-unreviewed)
    (should (= (length (overlays-at (point))) 0))
    (total-review-mark-reviewed)
    (should (= (length (overlays-at (point))) 0))))

(ert-deftest total-review-test-database-happy-path-insert-retrieve ()
  (total-review--call-with-db
   nil
   (lambda (db)
     (total-review--db-save db "a" "b" "c" "101")
     (should (equal (total-review--db-load db "a" "b" "c")
                    "101"))
     (should (equal (total-review--db-load db "a" "b" "x")
                    nil))
     (total-review--db-save db "a" "b" "x" "1100")
     (should (equal (total-review--db-load db "a" "b" "x")
                    "1100"))
     (total-review--db-save db "a" "b" "x" "0111")
     (should (equal (total-review--db-load db "a" "b" "x")
                    "0111"))
     (should (equal (total-review--db-load db "a" "b" "c")
                    "101"))
     (total-review--db-save db "b" "b" "x" "")
     (should (equal (total-review--db-load db "b" "b" "x")
                    ""))
     (should (equal (total-review--db-load db "a" "b" "x")
                    "0111"))
     (should (equal (total-review--db-load db "a" "b" "c")
                    "101")))))

(defun total-review-test--with-git-repo (function)
  (let* ((temp-dir (file-truename (make-temp-file "temp-git-project-" t)))
         (default-directory (file-name-as-directory temp-dir)))
    (unwind-protect
        (progn
          (should (zerop (call-process "git" nil nil nil "init")))
          (with-temp-file "hello.txt"
            (insert "hello"))
          (should (zerop  (call-process "git" nil nil nil "add" ".")))
          (should (zerop (call-process "git" nil nil nil "commit" "-m" ".")))
          (funcall function temp-dir))
      (delete-directory temp-dir t))))

(ert-deftest total-review-test-git-output ()
  (total-review-test--with-git-repo
   (lambda (temp-dir)
     (should (equal
              temp-dir
              (total-review--git-output "rev-parse" "--show-toplevel")))
     (should (equal
              nil
              (total-review--git-output "invalid-git-command-osiduofsodiu"))))))

(ert-deftest total-review-test-git-attributes ()
  (total-review-test--with-git-repo
   (lambda (temp-dir)
     (let ((buf (find-file-noselect "hello.txt")))
       (unwind-protect
           (with-current-buffer buf
             (should (equal (buffer-string) "hello"))
             (should (equal
                      temp-dir
                      (total-review--git-root)))
             (should (equal
                      "hello.txt"
                      (total-review--git-relative-path)))
             (should (stringp (total-review--git-blob))))
         (kill-buffer buf))))))

(ert-deftest total-review-test-git-attribute-error-cases ()
  (let* ((temp-file (make-temp-file "total-review-testing-"))
         (buf (find-file-noselect temp-file)))
    (unwind-protect
        (with-current-buffer buf
          (should (equal
                   nil
                   (total-review--git-root)))
          (should (equal
                   nil
                   (total-review--git-relative-path)))
          (should (equal
                   nil
                   (total-review--git-blob))))
      (kill-buffer buf)
      (delete-file temp-file))))

(ert-deftest total-review-test-save-load-flags ()
  (total-review-test--with-git-repo
   (lambda (temp-dir)
     (let ((buf (find-file-noselect "hello.txt"))
           (total-review-database-location (file-name-concat temp-dir "test.sqlite")))
       (unwind-protect
           (with-current-buffer buf
             (should (equal (buffer-string) "hello"))
             (total-review--initialize-flags)
             (total-review--save-flags total-review--flags)
             (should (equal (total-review--load-flags) "0"))
             (total-review-mark-reviewed)
             (should (equal (total-review--load-flags) "1")))
         (kill-buffer buf))))))

(provide 'total-review-tests)
