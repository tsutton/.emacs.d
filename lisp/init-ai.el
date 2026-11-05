;;; init-ai.el --- Configuration for AI integrations code -*- lexical-binding: t; -*-
;;; Commentary:
;;

;;; Code:

(use-package claude-code-ide
  :ensure (:type git :host github :repo "manzaltu/claude-code-ide.el")
  :bind ("C-c C-'" . claude-code-ide-menu) ; Set your favorite keybinding
  :config
  (claude-code-ide-emacs-tools-setup)) ; Optionally enable Emacs MCP tools


(use-package agent-shell
    :ensure t
)

(require 'epg-config)
(setq epg-pinentry-mode 'loopback)


(use-package agent-shell-macext
  :ensure nil
  :load-path "elpa/agent-shell-macext"
  :after agent-shell
  :hook (agent-shell-mode . agent-shell-macext-setup)
  :custom
  (agent-shell-macext-file-copy-policy 'auto)
  (agent-shell-macext-notifications t)
  (agent-shell-macext-notify-current-buffer nil)
  :config

  (setq agent-shell-openai-authentication
	(agent-shell-openai-make-authentication
	 :api-key (lambda () (auth-source-pass-get 'secret "openai-api-key"))))

  (setq agent-shell-openai-codex-environment
        '("CODEX_PATH=/Users/taylor.sutton/.local/bin/codex")))


					; Other possibiliities  for notifications:
					; https://github.com/xenodium/agent-shell-knockknock
					; https://github.com/zackattackz/agent-shell-notifications
					; https://github.com/ultronozm/agent-shell-attention.el - mode line notices
					; for managing sessions:
					; https://github.com/jethrokuan/agent-shell-manager
					; https://github.com/gveres/agent-shell-workspace


(provide 'init-ai)
;;; init-ai.el ends here
