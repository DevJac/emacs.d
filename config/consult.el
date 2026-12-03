;; -*- lexical-binding: t; -*-

(use-package consult
  :ensure t
  :bind
  ("C-x b" . #'consult-buffer)
  ;; :bind* overrides all minor mode bindings.
  :bind*
  ("C-M-i" . #'complete-in-minibuffer)
  :config
  (consult-customize
   ;; These consult commands will be debounced.
   consult-buffer consult-project-buffer
   consult-grep consult-git-grep consult-ripgrep
   consult-find consult-fd
   consult-theme
   :preview-key '(:debounce 0.4 any)))
(use-package corfu
  :ensure t
  ;; :bind causes deferred loading, so we demand loading.
  :demand t
  :bind
  (:map corfu-map
        ;; By default TAB is bound to corfu-complete, which fully
        ;; completes the current selection. I would prefer to only
        ;; complete the common prefix by using corfu-expand.
        ("TAB" . corfu-expand))
  :config
  ;; Save completion history and use it to enhance future completions
  (corfu-history-mode 1)
  (global-corfu-mode 1))
(use-package vertico
  :ensure t
  :config
  (vertico-mode 1))
(use-package orderless
  :ensure t
  :custom
  ;; These customizations are suggested by the orderless docs.
  ;; Apparently file completion in TRAMP must use basic; see docs for more info.
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles partial-completion))))
  (completion-pcm-leading-wildcard t))
(use-package marginalia
  :ensure t
  :config
  (marginalia-mode 1))
(use-package embark-consult
  :ensure t)
(use-package embark
  :ensure t
  :bind
  ("C-c c" . #'embark-act))
