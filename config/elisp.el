;; -*- lexical-binding: t; -*-

(use-package smartparens
  :ensure t
  :hook (emacs-lisp-mode . smartparens-strict-mode)
  :config
  (require 'smartparens-config))
(use-package evil-cleverparens
  :ensure t
  :hook (emacs-lisp-mode . evil-cleverparens-mode))
(use-package aggressive-indent
  :ensure t
  :hook (emacs-lisp-mode . aggressive-indent-mode)
  :config
  (add-to-list 'aggressive-indent-protected-commands 'evil-undo)
  (add-to-list 'aggressive-indent-protected-commands 'evil-redo))
