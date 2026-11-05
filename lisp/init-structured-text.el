;;; init-structured-text.el --- TODO -*- lexical-binding: t; -*-

;;; Commentary:
;;
;;; Code:

(use-package yaml-mode
  :ensure t
  :mode "\\.yml\\'")

(use-package highlight-indent-guides
  :ensure t
  :hook (yaml-mode . highlight-indent-guides-mode)
  :custom
  (highlight-indent-guides-method 'character)
  (highlight-indent-guides-responsive 'top)
  )

(use-package json-mode
  :ensure t
  )

(use-package outline-indent
  :ensure t
  :defer t
  :commands outline-indent-minor-mode
  :custom
  (outline-indent-ellipsis " ▼"))

(provide 'init-structured-text)
;;; init-structured-text.el ends here
