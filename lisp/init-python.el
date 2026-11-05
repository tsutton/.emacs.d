;;; init-python.el --- Configuration for python projects -*- lexical-binding: t; -*-
;;; Commentary:
;;

;;; Code:

;; (use-package python-mode
;;   :hook (python-mode . lsp-deferred)
;;   )

(use-package lsp-pyright
  :ensure t
  :config
  (lsp-register-client
   (make-lsp-client :new-connection (lsp-stdio-connection '("pyrefly" "lsp"))
                    :major-modes '(python-mode python-ts-mode)
                    :priority 3
                    :server-id 'pyrefly))
  :hook (python-mode . (lambda ()
                          (require 'lsp-pyright)
                          (lsp))))

;; TODO add Black formatting, Ruff linting
;; https://emacs-lsp.github.io/lsp-mode/page/lsp-pylsp/
;; See https://github.com/python-lsp/python-lsp-server?tab=readme-ov-file

(provide 'init-python)
;;; init-python.el ends here
