;; -*- lexical-binding: t; -*-

(use-package expreg
  :ensure t)

(require 'my-expreg)

(add-hook 'org-mode-hook
          (lambda ()
            (make-local-variable 'expreg-functions)
            (add-to-list 'expreg-functions
                         #'my/expreg--org-element)))

;;; transient maps

(put 'expreg-expand 'repeat-map my/expreg--repeat-map)
(put 'expreg-contract 'repeat-map my/expreg--repeat-map)
