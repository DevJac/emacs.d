;; -*- lexical-binding: t; -*-

(use-package smartparens
  :ensure t
  :hook (emacs-lisp-mode . smartparens-mode))
(use-package evil-cleverparens
  :ensure t
  :hook (emacs-lisp-mode . evil-cleverparens-mode))
(use-package aggressive-indent
  :ensure t
  :hook (emacs-lisp-mode . aggressive-indent-mode))
