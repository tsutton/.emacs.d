;;; init-term.el --- Setup terminals within emacs -*- lexical-binding: t; -*-

;;; Commentary:
;; vterm is a terminal emulator for Emacs. It's a fully featured term and runs your favorite shell (zsh, for me).
;; At the same time, it's within Emacs, so it integrates with your normal Emacs life.

;;; Code:

(use-package vterm
  :ensure t
  :bind
  ("C-x M-t" . vterm)
  :config
  ;; This code allows sets up message passing so that when you change directory inside vterm,
  ;; emacs also updates your working directory (so that find-file starts from the right place, e.g.)
  ;; It is required to also add some stuff to your shell config.
  ;; see https://github.com/akermu/emacs-libvterm
  ;; The recommended way seems to be modifying the prompt to print some message, but that didn't
  ;; work for me, so instead I use this method.
  (add-to-list 'vterm-eval-cmds '("update-pwd" (lambda (path) (setq default-directory path))))
  )
;; TODO Help with renaming vterms
;; I almost always rename terminal buffers (using rename-buffer), typically to ${something}-terminal
;; It would be nice to have some easy way to do this. Maybe just a thin wrapper around `vterm' which
;; does asks for a name.

(use-package ghostel
  :ensure t
  :bind (("C-x m" . ghostel)
         :map ghostel-semi-char-mode-map
         ("C-s"  . consult-line)
         ;; ("M-<backspace>" . ghostel-backward-kill-word)
         ;; ;; I'm used to go up/down the shell history with M-n/p from eshell
         ;; ;; Simulate this behavior in ghostel by sending C-p and C-n
         ("M-p" . (lambda () (interactive) (ghostel-send-key "p" "ctrl")))
         ("M-n" . (lambda () (interactive) (ghostel-send-key "n" "ctrl")))
         :map project-prefix-map
         ("m" . ghostel-project)
         ("M" . ghostel-project-list-buffers))
  :config
  (defun ghostel-send-C-k-and-kill ()
    "Send `C-k' to ghostel.
Like normal Emacs `C-k'.  Kill to end of line and put content in kill-ring."
    (interactive)
    (kill-ring-save (point) (line-end-position))
    (ghostel-send-key "k" "ctrl"))

  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
  (add-to-list 'project-switch-commands '(ghostel-project-list-buffers "Ghostel buffers") t)
  (add-to-list 'ghostel-eval-cmds '("magit-status-setup-buffer" magit-status-setup-buffer)))

;; (use-package ghostel-eshell
;;   :ensure t
;;   :hook (eshell-load . ghostel-eshell-visual-command-mode))

;; (use-package ghostel-compile
;;   :ensure t
;;   :hook (after-init . ghostel-compile-global-mode))

;; (use-package ghostel-comint
;;   :ensure t
;;   :hook (after-init . ghostel-comint-global-mode))

(provide 'init-term)
;;; init-term.el ends here
