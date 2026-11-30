;;; init-org.el --- Setup org mode -*- lexical-binding: t; -*-
;;; Commentary:
;;

;;; Code:

(use-package org
  :ensure nil
  :config
  (add-hook 'org-mode-hook 'toggle-truncate-lines)
  (setq
   org-agenda-custom-commands
   '(("x" "Un-scheduled" tags "+TODO=\"TODO\"-SCHEDULED<>\"\"-DEADLINE<>\"\"" ((org-agenda-sorting-strategy '(priority-down)) ))
     ("n" "Agenda and all TODOs"
      ((agenda #1="")
       (alltodo #1#))))
   org-adapt-indentation nil
   org-agenda-skip-deadline-prewarning-if-scheduled 'pre-scheduled
   org-agenda-skip-scheduled-if-deadline-is-shown t
   org-agenda-todo-list-sublevels nil
   org-hide-leading-stars t
   org-hierarchical-todo-statistics nil
   org-refile-allow-creating-parent-nodes 'confirm
   org-refile-targets '((org-agenda-files :maxlevel . 2))
   org-todo-keywords  '((sequence "TODO" "DONE") (sequence "WAIT"))
   )
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((emacs-lisp . t) (calc . t))
   )
  (cond
   ((and (eq system-type 'darwin)
	 (equal (string-trim (shell-command-to-string "scutil --get ComputerName"))
		"KKPQFNPYNY"))
    (setq org-agenda-files '("~/notes.org" "~/todo.org"))
    (setq org-directory "~/"))
   ((equal (downcase (system-name)) "visionary-windo")
    (setq org-agenda-files '("c:/Users/taylo/OneDrive/todo.org"
                             "c:/Users/taylo/OneDrive/notes.org"
                             "c:/Users/taylo/OneDrive/cs.org"))
    (setq org-directory "c:/Users/taylo/OneDrive"))
   (t
    (setq org-agenda-files '("~/OneDrive/todo.org"
                             "~/OneDrive/notes.org"
                             "~/OneDrive/cs.org"))
    (setq org-directory "~/OneDrive")))
  :bind (:map org-mode-map
	      ("C-M-j" . org-shiftmetaleft)
	      ("C-M-k" . org-shiftmetaright)
	      )
  )

(use-package org-agenda
  :ensure nil
  :bind ("C-c a" . org-agenda)
  )

(use-package org-roam
  :ensure t
  :after org
  :config
  (setq org-roam-directory (concat org-directory "/" "org-roam"))
  (org-roam-db-autosync-mode)
  :bind
  (("C-c n f" . org-roam-node-find)
   :map org-mode-map
   ("C-c n i" . org-roam-node-insert)
   ("C-c n b" . org-roam-buffer-toggle)
   )
  )

(provide 'init-org)
;;; init-org.el ends here
