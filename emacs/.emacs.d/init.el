;;; package --- Emacs configuration
;;; Commentary:
;;; Rainer Poisel Emacs configuration
;;; Code:

(set-frame-font "DejaVu Sans Mono-10" nil t)

(setq inhibit-startup-screen t)

(tool-bar-mode -1)

(menu-bar-mode -1)

(scroll-bar-mode -1)

(setq make-backup-files nil)

(setq ring-bell-function 'ignore)

(defun rpo-load-file-if-exists (filename)
  "Load a file FILENAME from the user's Emacs directory if it exists."
  (let ((package-file (expand-file-name filename user-emacs-directory)))
    (when (file-exists-p package-file)
      (load package-file))))

(defun rpo-load-file-from-emacs-directory (filename)
  "Load a file FILENAME from the user's Emacs directory."
  (let ((package-file (expand-file-name filename user-emacs-directory)))
    (load package-file)))

;; Configure packages
(rpo-load-file-from-emacs-directory "package.el")

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(evil-undo-system 'undo-tree)
 '(ispell-dictionary nil)
 '(org-agenda-files (directory-files-recursively "~/Sync/org" "[a-zA-z]+.org$"))
 '(org-directory "~/Sync/org")
 '(org-trello-current-prefix-keybinding "C-c o")
 '(package-selected-packages
   '(agent-shell async capf-autosuggest chatgpt-shell clang-format
                 cmake-mode company consult-dir consult-flycheck corfu
                 csv-mode dape denote diff-hl dired-subtree
                 dockerfile-mode dracula-theme drag-stuff dumb-jump
                 dwim-shell-command eat emacs-material-theme
                 embark-consult envrc evil exec-path-from-shell
                 expand-region flycheck-eglot fontaine ghostel
                 git-commit git-link git-timemachine go-mode gptel
                 graphql-mode guru-mode jenkinsfile-mode json-mode
                 langtool ligature lua-mode magit marginalia
                 mixed-pitch multi-vterm multiple-cursors nix-mode
                 ob-dsq orderless org-appear org-clock-csv
                 org-noter-pdftools org-re-reveal org-roam
                 org-superstar ox-hugo pcsv php-mode projectile
                 request rg rustic shell-pop standard-themes
                 svg-tag-mode tempel treemacs undo-tree vertico
                 yaml-mode))
 '(package-vc-selected-packages
   '((emacs-material-theme :url
                           "https://github.com/xenodium/emacs-materialized-theme")))

;;; init.el ends here
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
