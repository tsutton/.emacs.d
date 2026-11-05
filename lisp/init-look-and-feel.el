;;; init-look-and-feel.el --- Load my emacs config  -*- lexical-binding: t; -*-
;;; Commentary:

;;; Code:

;; Highlight the line that point is located on! Nifty little mode.
(global-hl-line-mode +1)

;; hl-todo-mode provides highlighting for TODO and NOTE and FIXME (by default, it's configurable)
(use-package hl-todo
  :ensure t
  :diminish
  :config
  (global-hl-todo-mode)
  )

;; rainbow-delimiters makes parens, brackets, etc different colors depending in nesting depth
;; It's a bit subtle so I don't get much value of it, but it's better than nothing.
;; The colors *are* configurable, but eh.
(use-package rainbow-delimiters
  :ensure t
  :diminish
  :hook (prog-mode . rainbow-delimiters-mode)
  )


;; THEMES
(use-package ample-theme
  :defer t
  :ensure t
  :config
(progn (load-theme 'ample t t)
  (load-theme 'ample-flat t t)
  (load-theme 'ample-light t t)
  )
)

(use-package doom-themes
  :ensure t
  :config
  (load-theme 'doom-Iosvkem t)
  ;; (load-theme 'doom-molokai t t)
  ;; (load-theme 'doom-Iosvkem t t)
  ;; (load-theme 'doom-tomorrow-night t t)
  ;; (load-theme 'doom-vibrant)
  )

;; Theme notes
;; Light-mode:
;; ample and spacemacs-light are the competitors
;; Dark mode:
;; spacemacs-dark, doom-Iosvkem are good.

(use-package zenburn-theme
  :ensure t
  :config
  (load-theme 'zenburn t t)
  )

(use-package solarized-theme
  :ensure t
  :init
  ; (load-theme 'solarized-light t)
  ; (load-theme 'solarized-dark t)
	    )

(use-package spacemacs-theme
  :ensure t
  :init
  ; (load-theme 'spacemacs-light t)
  ; (load-theme 'spacemacs-dark t)
	    )

;; Theme notes


;; =from prelude=
;; (except I removed the "Prelude" part)
(setq frame-title-format
      '("" invocation-name ": " (:eval (if (buffer-file-name)
                                            (abbreviate-file-name (buffer-file-name))
                                          "%b"))))
(menu-bar-mode -1)
(scroll-bar-mode -1)
(tool-bar-mode -1)

(setq scroll-preserve-screen-position t)
(setq blink-cursor-mode nil)
(setq column-number-mode t)

(provide 'init-look-and-feel)
;;; init-look-and-feel.el ends here
