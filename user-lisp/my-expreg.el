;; -*- lexical-binding: t; -*-

(declare-function expreg-expand "expreg")
(declare-function expreg-contract "expreg")
(declare-function org-element-type "org-element-ast")
(declare-function org-element-context "org-element")
(declare-function org-element-lineage "org-element-ast")
(declare-function org-element-begin "org-element")
(declare-function org-element-end "org-element")
(declare-function org-element-contents-begin "org-element")
(declare-function org-element-contents-end "org-element")

(defun my/expreg--org-element ()
  "Return regions corresponding to Org syntax nodes."
  (when (derived-mode-p 'org-mode)
    (let ((nodes (org-element-lineage
                  (org-element-context) nil t))
          regions)
      (dolist (node nodes)
        (let ((type (org-element-type node))
              (beg (org-element-begin node))
              (end (org-element-end node))
              (inner-beg (org-element-contents-begin node))
              (inner-end (org-element-contents-end node)))
          ;; outer region, matches |*bold text*|
          (when (and beg end)
            (push (cons type (cons beg end))
                  regions))
          ;; inner region, matches *|bold text|*
          (when (and inner-beg inner-end)
            (push (cons type (cons inner-beg inner-end))
                  regions))))
      regions)))

;;; transient maps

(defvar my/expreg--repeat-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "v") #'expreg-expand)
    (define-key map (kbd "V") #'expreg-contract)
    map)
  "Repeat map for expreg commands.")

(provide 'my-expreg)
