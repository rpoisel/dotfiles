(rpo-load-file-if-exists "~/Sync/org/private_variables.el")

(require 'package)
(setq package-enable-at-startup nil)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/"))
(add-to-list 'package-archives '("gnu" . "https://elpa.gnu.org/packages/"))
(package-initialize)

(unless (package-installed-p 'use-package)
  (package-refresh-contents)
  (package-install 'use-package))

(eval-and-compile
  (setq use-package-enable-imenu-support t)
  (setq use-package-hook-name-suffix nil))

(setq use-package-compute-statistics t)
(eval-when-compile
  (require 'use-package))

;; backups
(setq backup-directory-alist '(("." . "~/.emacs-backups/")))
(setq backup-by-copying t)
(setq version-control t)
(setq delete-old-versions t)
(setq kept-new-versions 6)
(setq kept-old-versions 2)
(setq create-lockfiles nil)

(with-eval-after-load "ispell"
  ;; Configure `LANG`, otherwise ispell.el cannot find a 'default
  ;; dictionary' even though multiple dictionaries will be configured
  ;; in next line.
  (setenv "LANG" "en_US.UTF-8")
  (setq ispell-program-name "hunspell")
  (setq ispell-dictionary "de_AT,de_DE,en_GB,en_US")
  ;; ispell-set-spellchecker-params has to be called
  ;; before ispell-hunspell-add-multi-dic will work
  (ispell-set-spellchecker-params)
  (ispell-hunspell-add-multi-dic "de_AT,de_DE,en_GB,en_US")
  ;; For saving words to the personal dictionary, don't infer it from
  ;; the locale, otherwise it would save to ~/.hunspell_de_DE.
  (setq ispell-personal-dictionary "~/.hunspell_personal")
  ;; The personal dictionary file has to exist, otherwise hunspell will
  ;; silently not use it.
  (unless (file-exists-p ispell-personal-dictionary)
    (write-region "" nil ispell-personal-dictionary nil 0)))


(add-to-list 'ispell-skip-region-alist '(":\\(PROPERTIES\\|LOGBOOK\\):" . ":END:"))
(add-to-list 'ispell-skip-region-alist '("#\\+BEGIN_SRC" . "#\\+END_SRC"))
(add-to-list 'ispell-skip-region-alist '("---" . "---"))

(setq fontaine-latest-state-file
      (locate-user-emacs-file "fontaine-latest-state.eld"))
(setq fontaine-presets
      '((tiny
         :default-family "Iosevka Comfy Wide Fixed"
         :default-height 70)
        (small
         :default-family "Iosevka Comfy Fixed"
         :default-height 90)
        (regular
         :default-height 100)
        (medium
         :default-height 110)
        (large
         :default-weight semilight
         :default-height 140
         :bold-weight extrabold)
        (presentation
         :default-weight semilight
         :default-height 170
         :bold-weight extrabold)
        (t
         ;; I keep all properties for didactic purposes, but most can be
         ;; omitted.  See the fontaine manual for the technicalities:
         ;; <https://protesilaos.com/emacs/fontaine>.
         :default-family "Iosevka Comfy"
         :default-weight regular
         :default-height 100
         :fixed-pitch-family nil ; falls back to :default-family
         :fixed-pitch-weight nil ; falls back to :default-weight
         :fixed-pitch-height 1.0
         :variable-pitch-family "Iosevka Comfy Duo"
         :variable-pitch-weight nil
         :variable-pitch-height 1.0
         :bold-family nil ; use whatever the underlying face has
         :bold-weight bold
         :italic-family nil
         :italic-slant italic
         :line-spacing nil)))
(use-package fontaine
  :ensure t)
(fontaine-set-preset (or (fontaine-restore-latest-preset) 'regular))
(fontaine-mode 1)

(use-package ligature
  :ensure t
  :config
  ;; Enable the "www" ligature in every possible major mode
  (ligature-set-ligatures 't '("www"))
  ;; Enable traditional ligature support in eww-mode, if the
  ;; `variable-pitch' face supports it
  (ligature-set-ligatures 'eww-mode '("ff" "fi" "ffi"))
  ;; Enable all Cascadia Code ligatures in programming modes
  (ligature-set-ligatures 'prog-mode '("|||>" "<|||" "<==>" "<!--" "####" "~~>" "***" "||=" "||>"
                                       ":::" "::=" "=:=" "===" "==>" "=!=" "=>>" "=<<" "=/=" "!=="
                                       "!!." ">=>" ">>=" ">>>" ">>-" ">->" "->>" "-->" "---" "-<<"
                                       "<~~" "<~>" "<*>" "<||" "<|>" "<$>" "<==" "<=>" "<=<" "<->"
                                       "<--" "<-<" "<<=" "<<-" "<<<" "<+>" "</>" "###" "#_(" "..<"
                                       "..." "+++" "/==" "///" "_|_" "www" "&&" "^=" "~~" "~@" "~="
                                       "~>" "~-" "**" "*>" "*/" "||" "|}" "|]" "|=" "|>" "|-" "{|"
                                       "[|" "]#" "::" ":=" ":>" ":<" "$>" "==" "=>" "!=" "!!" ">:"
                                       ">=" ">>" ">-" "-~" "-|" "->" "--" "-<" "<~" "<*" "<|" "<:"
                                       "<$" "<=" "<>" "<-" "<<" "<+" "</" "#{" "#[" "#:" "#=" "#!"
                                       "##" "#(" "#?" "#_" "%%" ".=" ".-" ".." ".?" "+>" "++" "?:"
                                       "?=" "?." "??" ";;" "/*" "/=" "/>" "//" "__" "~~" "(*" "*)"
                                       "\\\\" "://"))
  ;; Enables ligature checks globally in all buffers.  You can also do it
  ;; per mode with `ligature-mode'.
  (global-ligature-mode t))

(defun rpo/theme-post-load (&rest _)
  (fontaine-set-preset
   (or (fontaine-restore-latest-preset)
       'regular))

  ;; Your tab-bar customizations here
  (set-face-attribute 'tab-bar-tab nil
                      :background "#424242"
                      :foreground "#ffffff"
                      :weight 'bold)

  (set-face-attribute 'tab-bar-tab-inactive nil
                      :background "#212121"
                      :foreground "#bdbdbd"))

(add-hook 'enable-theme-functions #'rpo/theme-post-load)

(use-package dracula-theme
  :ensure t)

(use-package emacs-material-theme
  :ensure t
  :vc (:url "https://github.com/xenodium/emacs-materialized-theme")
  :no-require t)

(use-package standard-themes
  :ensure t)

(use-package modus-themes
  :ensure t)

;; (load-theme 'dracula t)
(load-theme 'materialized t)
(rpo/theme-post-load)

(use-package svg-tag-mode
  :ensure)
(add-hook 'org-mode-hook 'svg-tag-mode)

(defconst date-re "[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}")
(defconst time-re "[0-9]\\{2\\}:[0-9]\\{2\\}")
(defconst day-re "[A-Za-z]\\{3\\}")

(defun svg-progress-percent (value)
  (svg-image (svg-lib-concat
              (svg-lib-progress-bar (/ (string-to-number value) 100.0)
                                nil :margin 0 :stroke 2 :radius 3 :padding 2 :width 11)
              (svg-lib-tag (concat value "%")
                           nil :stroke 0 :margin 0)) :ascent 'center))

(defun svg-progress-count (value)
  (let* ((seq (mapcar #'string-to-number (split-string value "/")))
         (count (float (car seq)))
         (total (float (cadr seq))))
  (svg-image (svg-lib-concat
              (svg-lib-progress-bar (/ count total) nil
                                    :margin 0 :stroke 2 :radius 3 :padding 2 :width 11)
              (svg-lib-tag value nil
                           :stroke 0 :margin 0)) :ascent 'center)))

(setq svg-tag-tags
      `(
        ;; Org tags
        ;; (":\\([A-Za-z0-9]+\\)" . ((lambda (tag) (svg-tag-make tag))))
        ;; (":\\([A-Za-z0-9]+[ \-]\\)" . ((lambda (tag) tag)))

        ;; Task priority
        ("\\[#[A-Z]\\]" . ( (lambda (tag)
                              (svg-tag-make tag :face 'org-priority
                                            :beg 2 :end -1 :margin 0))))

        ;; Progress
        ("\\(\\[[0-9]\\{1,3\\}%\\]\\)" . ((lambda (tag)
                                            (svg-progress-percent (substring tag 1 -2)))))
        ("\\(\\[[0-9]+/[0-9]+\\]\\)" . ((lambda (tag)
                                          (svg-progress-count (substring tag 1 -1)))))

        ;; TODO / DONE
        ;; ("TODO" . ((lambda (tag) (svg-tag-make "TODO" :face 'org-todo :inverse t :margin 0))))
        ;; ("ACTIVE" . ((lambda (tag) (svg-tag-make "ACTIVE" :face 'org-todo :margin 0))))
        ;; ("DONE" . ((lambda (tag) (svg-tag-make "DONE" :face 'org-done :margin 0))))


        ;; Citation of the form [cite:@Knuth:1984]
        ("\\(\\[cite:@[A-Za-z]+:\\)" . ((lambda (tag)
                                          (svg-tag-make tag
                                                        :inverse t
                                                        :beg 7 :end -1
                                                        :crop-right t))))
        ("\\[cite:@[A-Za-z]+:\\([0-9]+\\]\\)" . ((lambda (tag)
                                                (svg-tag-make tag
                                                              :end -1
                                                              :crop-left t))))


        ;; Active date (without day name, with or without time)
        (,(format "\\(<%s>\\)" date-re) .
         ((lambda (tag)
            (svg-tag-make tag :beg 1 :end -1 :margin 0))))
        (,(format "\\(<%s *\\)%s>" date-re time-re) .
         ((lambda (tag)
            (svg-tag-make tag :beg 1 :inverse nil :crop-right t :margin 0))))
        (,(format "<%s *\\(%s>\\)" date-re time-re) .
         ((lambda (tag)
            (svg-tag-make tag :end -1 :inverse t :crop-left t :margin 0))))

        ;; Inactive date  (without day name, with or without time)
         (,(format "\\(\\[%s\\]\\)" date-re) .
          ((lambda (tag)
             (svg-tag-make tag :beg 1 :end -1 :margin 0 :face 'org-date))))
         (,(format "\\(\\[%s *\\)%s\\]" date-re time-re) .
          ((lambda (tag)
             (svg-tag-make tag :beg 1 :inverse nil :crop-right t :margin 0 :face 'org-date))))
         (,(format "\\[%s *\\(%s\\]\\)" date-re time-re) .
          ((lambda (tag)
             (svg-tag-make tag :end -1 :inverse t :crop-left t :margin 0 :face 'org-date))))))

(use-package exec-path-from-shell
  :ensure
  :config
  (when (display-graphic-p)
    (exec-path-from-shell-initialize)))

(require 'recentf)
(recentf-mode 1)

(use-package dired
  :init
  ;; (setq delete-by-moving-to-trash t)
  ;; (setq dired-dwim-target t)
  (setq dired-listing-switches "-AFhlv")
  (setq dired-ls-F-marks-symlinks t) ;; Required b/c of -F in `dired-listing-switches'.
  (setq dired-recursive-copies 'always)
  (setq dired-recursive-deletes 'always)
  (setq dired-use-ls-dired nil)
  ;; see: https://emacs.stackexchange.com/a/5604/36387
  (setq dired-dwim-target t)
  :config

  ;; See https://christiantietze.de/posts/2021/06/emacs-trash-file-macos.
  ;; Requires http://hasseg.org/trash, for example via `brew install trash`.
  ;; (defun system-move-file-to-trash (path)
  ;;   "Moves file at PATH to the macOS Trash according to `move-file-to-trash' convention."
  ;;   (shell-command (concat "trash -vF \"" path "\"") nil "*Trash Error Buffer*"))

  :hook ((dired-mode-hook . dired-hide-details-mode)
         (dired-mode-hook . hl-line-mode)))

(use-package dired-x
  :demand
  :after dired
  :init
  (setq dired-omit-verbose nil)
  :hook
  (dired-mode-hook . dired-hide-details-mode)
  (dired-mode-hook . dired-omit-mode)
  :config
  (progn
    ;; Hide .DS_Store (macOS Finder metadata) and undo-tree history
    ;; files in addition to the built-in defaults (autosave files,
    ;; "." and "..").
    (setq dired-omit-files
          (concat dired-omit-files
                  "\\|\\`\\.DS_Store\\'"
                  "\\|\\.~undo-tree~\\'"))
    ;; Binary artifacts (object files, shared objects, executables,
    ;; bytecode, ...) reach the omit list via `dired-omit-extensions',
    ;; which inherits `completion-ignored-extensions'.  Strip them so
    ;; they stay visible.  Toggle omit mode with C-x M-o.
    (setq dired-omit-extensions
          (seq-remove
           (lambda (ext)
             (member ext '(".o" ".obj" ".so" ".a" ".lib" ".dll" ".dylib"
                           ".exe" ".com" ".bin" ".lbin" ".ln" ".lo"
                           ".la" ".o1" ".elc" ".pyc" ".pyo" ".fas"
                           ".fasl" ".fsl" ".ufsl" ".sse" ".class")))
           completion-ignored-extensions))))

(use-package dired-aux
  :after dired
  :config
  ;; (setq dired-isearch-filenames 'dwim) ;; I use [j]ump instead
  (setq dired-create-destination-dirs 'ask))

(use-package async
  :ensure)

(use-package dired-async
  :after (dired async) ;; provided by package async
  :hook (dired-mode-hook . dired-async-mode))

(use-package wdired
  :after dired
  :config
  (setq dired-vc-rename-file t))

(use-package dired-subtree
  :ensure
  :config
  (bind-keys :map dired-mode-map
             ("i" . dired-subtree-insert)
             ("j" . dired-subtree-remove)))

(setq evil-auto-indent nil)
(setq sentence-end-double-space nil)
(use-package evil
  :ensure
  :demand
  :init
  (setq evil-want-C-w-delete t)
  (setq evil-want-C-i-jump nil))
(add-hook 'prog-mode-hook 'evil-local-mode)
(add-hook 'text-mode-hook 'evil-local-mode)
(add-hook 'conf-mode-hook 'evil-local-mode)

(use-package undo-tree
  :ensure
  :config
  (with-eval-after-load 'evil
    (custom-set-variables '(evil-undo-system 'undo-tree))) ;; requires use of custom-set; setq doesn't work here
  (let ((undo-dir (expand-file-name "~/.emacs.d/undo")))
    (unless (file-directory-p undo-dir)
      (make-directory undo-dir t))
    (setq undo-tree-history-directory-alist `(("." . ,undo-dir))))
  (global-undo-tree-mode))

;;; general editting
(setq-default indent-tabs-mode nil)
(setq-default tab-width 4)
(setq indent-line-function 'insert-tab)
(setq tab-always-indent nil)

(use-package editorconfig
  :ensure t
  :config
  (editorconfig-mode 1))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ediff                                                                  ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require 'ediff)
;; don't start another frame
;; this is done by default in preluse
(setq ediff-window-setup-function 'ediff-setup-windows-plain)
;; put windows side by side
(setq ediff-split-window-function (quote split-window-horizontally))
;;revert windows on exit - needs winner mode
(winner-mode)
(add-hook 'ediff-after-quit-hook-internal 'winner-undo)

(defun dw/minibuffer-backward-kill (arg)
  "When minibuffer is completing a file name delete up to parent folder, otherwise delete a word."
  (interactive "p")
  (if minibuffer-completing-file-name
      ;; Borrowed from https://github.com/raxod502/selectrum/issues/498#issuecomment-803283608
      (if (string-match-p "/." (minibuffer-contents))
          (zap-up-to-char (- arg) ?/)
        (delete-minibuffer-contents))
    (backward-kill-word arg)))

(use-package vertico
  :ensure
  :bind (:map vertico-map
              ("M-n" . vertico-next)
              ("M-p" . vertico-previous)
              ("C-m" . vertico-exit)
              :map minibuffer-local-map
              ("M-h" . dw/minibuffer-backward-kill))
  :custom
  (vertico-cycle t)
  :init
  (vertico-mode))

(use-package vertico-multiform
  :after vertico
  :ensure nil
  :init
  (vertico-multiform-mode))
(setq vertico-multiform-commands
      '((consult-ripgrep buffer)
        (consult-line buffer)
        (consult-imenu buffer)
        (consult-flycheck buffer)
        (t reverse)))
(setq vertico-multiform-categories
      '((t reverse)))

(use-package orderless
  :ensure
  :init
  (setq completion-styles '(orderless))
  (setq completion-category-defaults nil))

;; Enable richer annotations using the Marginalia package
(use-package marginalia
  :ensure
  ;; Either bind `marginalia-cycle` globally or only in the minibuffer
  :bind (("M-A" . marginalia-cycle)
         :map minibuffer-local-map
         ("M-A" . marginalia-cycle))

  ;; The :init configuration is always executed (Not lazy!)
  :init

  ;; Must be in the :init section of use-package such that the mode gets
  ;; enabled right away. Note that this forces loading the package.
  (marginalia-mode))

(use-package consult-flycheck
  :ensure)

;;; add missing, deprecated function (can be removed as soon not referenced anymore)
(defun consult-completing-read-multiple (&rest args)
  "Deprecated function; call `completing-read-multiple' with ARGS."
  (advice-remove #'completing-read-multiple #'consult-completing-read-multiple)
  (run-at-time 0 nil #'message "`consult-completing-read-multiple' has been deprecated")
  (apply #'completing-read-multiple args))

(use-package consult
  ;; Replace bindings. Lazily loaded by `use-package'.
  :bind (;; C-c bindings in `mode-specific-map'
         ("C-c M-x" . consult-mode-command)
         ("C-c h" . consult-history)
         ("C-c k" . consult-kmacro)
         ("C-c m" . consult-man)
         ("C-c i" . consult-info)
         ([remap Info-search] . consult-info)
         ;; C-x bindings in `ctl-x-map'
         ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
         ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
         ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
         ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
         ("C-x t b" . consult-buffer-other-tab)    ;; orig. switch-to-buffer-other-tab
         ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
         ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer
         ;; Custom M-# bindings for fast register access
         ("M-#" . consult-register-load)
         ("M-'" . consult-register-store)          ;; orig. abbrev-prefix-mark (unrelated)
         ("C-M-#" . consult-register)
         ;; Other custom bindings
         ("M-y" . consult-yank-pop)                ;; orig. yank-pop
         ;; M-g bindings in `goto-map'
         ("M-g e" . consult-compile-error)
         ("M-g r" . consult-grep-match)
         ("M-g f" . consult-flymake)               ;; Alternative: consult-flycheck
         ("M-g g" . consult-goto-line)             ;; orig. goto-line
         ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
         ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
         ("M-g m" . consult-mark)
         ("M-g k" . consult-global-mark)
         ("M-g i" . consult-imenu)
         ("M-g I" . consult-imenu-multi)
         ;; M-s bindings in `search-map'
         ("M-s d" . consult-find)                  ;; Alternative: consult-fd
         ("M-s c" . consult-locate)
         ("M-s g" . consult-grep)
         ("M-s G" . consult-git-grep)
         ("M-s r" . consult-ripgrep)
         ("M-s l" . consult-line)
         ("M-s L" . consult-line-multi)
         ("M-s k" . consult-keep-lines)
         ("M-s u" . consult-focus-lines)
         ;; Isearch integration
         ("M-s e" . consult-isearch-history)
         :map isearch-mode-map
         ("M-e" . consult-isearch-history)         ;; orig. isearch-edit-string
         ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
         ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
         ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch
         ;; Minibuffer history
         :map minibuffer-local-map
         ("M-s" . consult-history)                 ;; orig. next-matching-history-element
         ("M-r" . consult-history))                ;; orig. previous-matching-history-element

  ;; The :init configuration is always executed (Not lazy)
  :init

  ;; Tweak the register preview for `consult-register-load',
  ;; `consult-register-store' and the built-in commands.  This improves the
  ;; register formatting, adds thin separator lines, register sorting and hides
  ;; the window mode line.
  (advice-add #'register-preview :override #'consult-register-window)
  (setq register-preview-delay 0.5)

  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  ;; Configure other variables and modes in the :config section,
  ;; after lazily loading the package.
  :config

  ;; Optionally configure preview. The default value
  ;; is 'any, such that any key triggers the preview.
  ;; (setq consult-preview-key 'any)
  ;; (setq consult-preview-key "M-.")
  ;; (setq consult-preview-key '("S-<down>" "S-<up>"))
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep consult-man
   consult-bookmark consult-recent-file consult-xref
   consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file
   ;; :preview-key "M-."
   :preview-key '(:debounce 0.4 any))

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setq consult-narrow-key "<") ;; "C-+"

  ;; Optionally make narrowing help available in the minibuffer.
  ;; You may want to use `embark-prefix-help-command' or which-key instead.
  ;; (keymap-set consult-narrow-map (concat consult-narrow-key " ?") #'consult-narrow-help)
)

(use-package consult-dir
  :ensure t
  :bind (("C-x C-d" . consult-dir)
         :map vertico-map
         ("C-x C-d" . consult-dir)
         ("C-x C-j" . consult-dir-jump-file)))

(use-package embark
  :ensure t

  :bind
  (("C-." . embark-act)         ;; pick some comfortable binding
   ("C-;" . embark-dwim)        ;; good alternative: M-.
   ("C-h B" . embark-bindings)) ;; alternative for `describe-bindings'

  :init

  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)

  :config

  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

;; Consult users will also want the embark-consult package.
(use-package embark-consult
  :ensure t
  :after (embark consult)
  :demand t ; only necessary if you have the hook below
  ;; if you want to have consult previews as you move around an
  ;; auto-updating embark collect buffer
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

;; (use-package tree-sitter
;;   :ensure)

;; (use-package tree-sitter-langs
;;   :ensure)

;; https://company-mode.github.io/manual/Customization.html#Customization
;; configuration values might be overwritten by modes such as lsp-mode
(use-package company
  :ensure t
  :hook
  (after-init . global-company-mode)
  :config
  (setq company-backends (delete 'company-semantic company-backends)
        company-idle-delay 0
        company-minimum-prefix-length 4
        company-selection-wrap-around t
        company-tooltip-align-annotations t))

(use-package tempel
  :ensure
  :bind (("M-+" . tempel-complete) ;; Alternative tempel-expand
         ("M-*" . tempel-insert))

  :init
  (defvar-local tempel-buffer-local-templates nil
    "Buffer-local templates.")

  ;; Setup completion at point
  (defun tempel-setup-capf ()
    ;; Add the Tempel Capf to `completion-at-point-functions'. `tempel-expand'
    ;; only triggers on exact matches. Alternatively use `tempel-complete' if
    ;; you want to see all matches, but then Tempel will probably trigger too
    ;; often when you don't expect it.
    ;; NOTE: We add `tempel-expand' *before* the main programming mode Capf,
    ;; such that it will be tried first.
    (setq-local completion-at-point-functions
                (cons #'tempel-expand
                      completion-at-point-functions)))
  :config
  (add-to-list 'tempel-template-sources 'tempel-buffer-local-templates)

  :bind (:map tempel-map
              ("<tab>" . tempel-next)
              ("<backtab>" . tempel-previous))

  :hook ((prog-mode-hook . tempel-setup-capf)
         (text-mode-hook . tempel-setup-capf)
         (org-mode-hook . tempel-setup-capf))

  ;; Optionally make the Tempel templates available to Abbrev,
  ;; either locally or globally. `expand-abbrev' is bound to C-x '.
  ;; (add-hook 'prog-mode-hook #'tempel-abbrev-mode)
  ;; (tempel-global-abbrev-mode)
  )

(use-package corfu
  :ensure
  ;; Optional customizations
  ;; :custom
  ;; (corfu-cycle t)                ;; Enable cycling for `corfu-next/previous'
  ;; (corfu-auto t)                 ;; Enable auto completion
  ;; (corfu-commit-predicate nil)   ;; Do not commit selected candidates on next input
  ;; (corfu-quit-at-boundary t)     ;; Automatically quit at word boundary
  ;; (corfu-quit-no-match t)        ;; Automatically quit if there is no match
  ;; (corfu-echo-documentation nil) ;; Do not show documentation in the echo area

  ;; Optionally use TAB for cycling, default is `corfu-complete'.
  ;; :bind (:map corfu-map
  ;;        ("TAB" . corfu-next)
  ;;        ([tab] . corfu-next)
  ;;        ("S-TAB" . corfu-previous)
  ;;        ([backtab] . corfu-previous))

  ;; You may want to enable Corfu only for certain modes.
  ;; :hook ((prog-mode . corfu-mode)
  ;;        (shell-mode . corfu-mode)
  ;;        (eshell-mode . corfu-mode))

  ;; Recommended: Enable Corfu globally.
  ;; This is recommended since dabbrev can be used globally (M-/).
  :init
  (global-corfu-mode))

(use-package which-key
  :ensure
  :config
  (which-key-mode)
  (setq which-key-idle-delay 0.5
        which-key-idle-secondary-delay 0.5)
  (which-key-setup-side-window-bottom))

(use-package eglot
  :ensure t
  :hook ((python-mode-hook . eglot-ensure))
  :hook ((lua-ts-mode-hook . eglot-ensure))
  :config
  (add-to-list 'eglot-server-programs
               '(python-mode . ("uv" "run" "--no-sync" "ty" "server")))
  (add-to-list 'eglot-server-programs
               '((c-mode c++-mode)
                 . ("clangd"
                    "-j=8"
                    "--log=error"
                    "--malloc-trim"
                    "--background-index"
                    "--clang-tidy"
                    "--cross-file-rename"
                    "--completion-style=detailed"
                    "--pch-storage=memory"
                    "--header-insertion=never"
                    "--header-insertion-decorators=0"
                    "--query-driver=/**/cc*,/**/c++*,/**/*g++*,/**/*gcc*,/**/clang*")))
  (add-to-list 'eglot-server-programs
               '(bash-ts-mode . ("bash-language-server" "start")))
  (define-key eglot-mode-map (kbd "C-c l r r") 'eglot-rename))

(use-package flycheck-eglot
  :ensure t
  :after (flycheck eglot)
  :config
  (global-flycheck-eglot-mode 1))


;; Rust

(use-package rustic
  :ensure t
  :config
  (setq rustic-format-on-save t)
  (setq rustic-lsp-client 'eglot))

;; Lua

(defun rpo-pipe-and-replace-buffer (command error-buffer)
  "Pipe the current buffer through COMMAND.

Replace its contents with stdout only if COMMAND succeeds.
Send stderr to ERROR-BUFFER."
  (let ((output-buffer
         (generate-new-buffer " *rpo-command-output*"))
        (error-buffer
         (get-buffer-create error-buffer)))
    (unwind-protect
        (let ((exit-status
               (save-window-excursion
                 (shell-command-on-region
                  (point-min)
                  (point-max)
                  command
                  output-buffer  ; stdout
                  nil            ; do not replace the source yet
                  error-buffer   ; stderr
                  nil))))        ; do not display stderr automatically
          (if (equal exit-status 0)
              (replace-buffer-contents output-buffer)
            (display-buffer error-buffer)
            (user-error "Command failed with status %s: %s"
                        exit-status command)))
      (kill-buffer output-buffer))))

(defconst rpo-stylua-error-buffer "*stylua-errors*"
  "Buffer receiving stderr from StyLua.")

(defun rpo-stylua-format-buffer ()
  (let* ((stylua-cfg-dir (locate-dominating-file
                          "."
                          (lambda (dir)
                            (or (file-exists-p (expand-file-name ".stylua.toml" dir))
                                (file-exists-p (expand-file-name "stylua.toml" dir))))))
         (code-format-cfg-dir (locate-dominating-file "." ".editorconfig")))
    (cond
     (stylua-cfg-dir
      (rpo-pipe-and-replace-buffer
       (concat "stylua --config-path="
               (shell-quote-argument
                (expand-file-name ".stylua.toml" stylua-cfg-dir))
               " --stdin-filepath "
               (shell-quote-argument (or buffer-file-name "unnamed.lua"))
               " -")
       rpo-stylua-error-buffer))
     (code-format-cfg-dir
      ;; StyLua picks up .editorconfig automatically when no stylua.toml exists.
      (rpo-pipe-and-replace-buffer
       (concat "stylua --stdin-filepath "
               (shell-quote-argument (or buffer-file-name "unnamed.lua"))
               " -")
       rpo-stylua-error-buffer))
     (t #'er-indent-and-cleanup-region-or-buffer))))

(use-package lua-mode
  :ensure
  :mode "\\.lua$"
  :interpreter "lua"
  :config
  (setq lua-indent-level 4
        lua-indent-string-contents t
        lua-prefix-key nil))
(add-hook 'lua-mode-hook (lambda () (add-hook 'before-save-hook #'rpo-stylua-format-buffer nil 'local)))
(add-hook 'lua-mode-hook 'rpo-turn-on-indent)

;; (remove-hook 'lua-mode-hook #'lua-add-before-save-hook)

;; C/C++

(setq clang-format-style "file")
;; https://emacs.stackexchange.com/a/48503/36387
(defun clang-format-save-hook-for-this-buffer ()
  "Create a buffer local save hook."
  (add-hook 'before-save-hook
            (lambda ()
              (when (and rpo-format-on-save (locate-dominating-file "." ".clang-format"))
                (clang-format-buffer))
              ;; Continue to save.
              nil)
            nil
            ;; Buffer local hook.
            t))
(use-package clang-format
  :ensure)

(defun rpo-turn-on-indent ()
  (interactive)
  (setq-local evil-auto-indent t)
  (electric-indent-local-mode))
(defun rpo-c-like-lang-mode-hook ()
  (clang-format-save-hook-for-this-buffer)
  (rpo-turn-on-indent))
(add-hook 'c-mode-hook #'rpo-c-like-lang-mode-hook)
(add-hook 'c++-mode-hook #'rpo-c-like-lang-mode-hook)
(add-hook 'glsl-mode-hook #'rpo-c-like-lang-mode-hook)
(add-hook 'csharp-mode-hook #'rpo-turn-on-indent)

;; CMake
(use-package cmake-mode
  :ensure)
(add-hook 'cmake-mode-hook 'rpo-turn-on-indent)

;; Python

(add-hook 'python-mode-hook 'rpo-turn-on-indent)

(defconst rpo-ruff-error-buffer "*ruff-errors*"
  "Buffer receiving stderr from Ruff and uv.")

(defun rpo-python-format-buffer ()
  "Format the current Python buffer with Ruff."
  (interactive)
  (when rpo-format-on-save
    (let ((shell-command-default-error-buffer
           rpo-ruff-error-buffer))
      ;; Remove diagnostics left by the previous run.
      (with-current-buffer
          (get-buffer-create rpo-ruff-error-buffer)
        (erase-buffer))

      (rpo-pipe-and-replace-buffer
       "uv run --no-sync ruff check --select I --fix --quiet -"
       rpo-ruff-error-buffer)
      (rpo-pipe-and-replace-buffer
       "uv run --no-sync ruff format --quiet -"
       rpo-ruff-error-buffer))))

(add-hook 'python-mode-hook
          (lambda () (local-set-key
                      (kbd "C-c l = =")
                      #'rpo-python-format-buffer)))
(add-hook 'python-mode-hook (lambda () (add-hook 'before-save-hook #'rpo-python-format-buffer nil 'local)))

;; Golang
(setq-default eglot-workspace-configuration
    '((:gopls .
        ((staticcheck . t)
         (matcher . "CaseSensitive")))))

(add-hook 'before-save-hook
    (lambda ()
        (call-interactively 'eglot-code-action-organize-imports))
    nil t)

(require 'project)

(defun project-find-go-module (dir)
  (when-let ((root (locate-dominating-file dir "go.mod")))
    (cons 'go-module root)))

(cl-defmethod project-root ((project (head go-module)))
  (cdr project))

(add-hook 'project-find-functions #'project-find-go-module)

(use-package go-mode
  :ensure t
  :config
  (add-hook 'go-mode-hook 'rpo-turn-on-indent))

;; Optional: install eglot-format-buffer as a save hook.
;; The depth of -10 places this before eglot's willSave notification,
;; so that that notification reports the actual contents that will be saved.
(defun eglot-format-buffer-before-save ()
  (add-hook 'before-save-hook #'eglot-format-buffer -10 t))
(add-hook 'go-mode-hook #'eglot-format-buffer-before-save)

(defvar-local rpo-format-on-save t "Non-nil if format on save is enabled for this buffer.")
(defun rpo-toggle-format-on-save ()
  (interactive)
  (setq rpo-format-on-save (not rpo-format-on-save))
  (message "Format on save is now %s." (if rpo-format-on-save "enabled" "disabled")))

(defconst rpo-yamlfmt-error-buffer "*yamlfmt-errors*"
  "Buffer receiving stderr from yamlfmt.")

(use-package yaml-mode
  :ensure
  :hook ((yaml-mode-hook . flycheck-mode)
         (yaml-mode-hook . (lambda ()
                             (add-hook 'before-save-hook
                                       (lambda ()
                                         (when (and rpo-format-on-save (locate-dominating-file "." ".yamlfmt"))
                                           (rpo-pipe-and-replace-buffer
                                            "yamlfmt -"
                                            rpo-yamlfmt-error-buffer)))
                                       nil 'local)))))
(add-to-list 'auto-mode-alist '("\\.yml\\'" . yaml-mode))
(add-to-list 'auto-mode-alist '("\\.yaml\\'" . yaml-mode))
(add-to-list 'auto-mode-alist '("\\.gqlgen\\'" . yaml-mode))

(use-package rg
  :demand
  :ensure
  :after project
  :init
  (setq rg-show-header nil)
  :config
  (setq rg-custom-type-aliases '(("graphql" . "*.graphql *.graphqls gqlgen.yml")))
  ;; (setq rg-command-line-flags '("--hidden"))
  (rg-enable-default-bindings)

  ;; Redefine searches from transient, hardcode :files to "everything".
  (rg-define-search rg-dwim-current-dir :query point :format literal :files "everything" :dir current)
  (rg-define-search rg-dwim-project-dir :query point :format literal :files "everything" :dir project)
  (rg-define-search rg :confirm prefix :files "everything")
  (rg-define-search rg-literal :format literal :confirm prefix :files "everything")
  (rg-define-search rg-project :files "everything" :dir project)

  :bind (:map rg-mode-map
              ;; Use the same key-binding that `wdired' uses by default.
              ("C-x C-q" . wgrep-change-to-wgrep-mode))
  :hook (rg-mode-hook . (lambda () (select-window (display-buffer (current-buffer))))))

(use-package prog-mode
  :hook ((prog-mode-hook . bug-reference-prog-mode)
         (prog-mode-hook . flycheck-mode)))

(use-package flycheck
  :ensure t)

(use-package magit
  :ensure t
  :preface
  (defun rpo/magit-copy-current-branch-name ()
    "Copy the current Git branch name or commit hash."
    (interactive)
    (let ((name (or (magit-get-current-branch)
                    (magit-rev-parse "--short" "HEAD"))))
      (kill-new name)
      (message "%s" name)))
  :init
  :config
  (setq magit-auto-revert-mode -1)

  (define-key magit-mode-map (kbd "C-c w")
              #'rpo/magit-copy-current-branch-name))

;; (use-package git-gutter
;;   :ensure
;;   :config
;;   (setq git-gutter:update-interval 0.25)

;;   (defun rpo/git-gutter-mode ()
;;     "Enable git-gutter mode if current buffer's file is under version control."
;;     (if (and (buffer-file-name)
;; 	    (vc-backend (buffer-file-name))
;;             (not (cl-some (lambda (suffix) (string-suffix-p suffix (buffer-file-name)))
;;                         '(".pdf" ".svg" ".png" ".jpg" ".odt" ".ods" ".docx" ".xlsx"))))
;;         (git-gutter-mode 1))))
;; (add-hook 'find-file-hook #'rpo/git-gutter-mode)

;; (use-package git-gutter-fringe
;;   :ensure
;;   :config
;;   (set-face-attribute 'git-gutter-fr:added nil :foreground "#99cc99" :inherit 'fringe)
;;   (set-face-attribute 'git-gutter-fr:modified nil :foreground "#9999cc" :inherit 'fringe)
;;   (set-face-attribute 'git-gutter-fr:deleted nil :foreground "#cc9999" :inherit 'fringe)
;;   (define-fringe-bitmap 'git-gutter-fr:added [224] nil nil '(center repeated))
;;   (define-fringe-bitmap 'git-gutter-fr:modified [224] nil nil '(center repeated))
;;   (define-fringe-bitmap 'git-gutter-fr:deleted [128 192 224 240] nil nil 'bottom))

(use-package diff-hl
  :ensure
  :config
  (setq diff-hl-fallback-to-margin nil)
  (diff-hl-flydiff-mode 1)
  :hook
  ((magit-pre-refresh-hook . diff-hl-magit-pre-refresh)
   (magit-post-refresh-hook . diff-hl-magit-post-refresh)))
(global-diff-hl-mode)


(use-package with-editor
  :ensure)
(define-key (current-global-map)
            [remap async-shell-command] 'with-editor-async-shell-command)
(define-key (current-global-map)
            [remap shell-command] 'with-editor-shell-command)

(use-package git-timemachine
  :ensure
  :init
  :config)

(use-package dockerfile-mode
  :ensure
  :init
  :config)

(use-package avy
  :ensure
  :init
  (setq avy-background t))

(use-package treemacs
  :ensure
  :init
  :config)

(use-package project
  :ensure nil
  :init
  (require 'cl-lib)

  (defun my/project-try-uv (dir)
    "Treat the nearest ancestor containing uv.lock as a project root."
    (when-let ((root (locate-dominating-file dir "uv.lock")))
      (cons 'uv (file-name-as-directory (expand-file-name root)))))

  (cl-defmethod project-root ((project (head uv)))
    (cdr project))

  :config
  ;; Eglot uses project.el. Make uv.lock win before Projectile/VC.
  (setq project-find-functions
        (cons #'my/project-try-uv
              (remove #'my/project-try-uv project-find-functions))))

(use-package projectile
  :ensure t
  :init
  (setq projectile-indexing-method 'hybrid
        projectile-switch-project-action #'projectile-dired)

  :config
  ;; Enable Projectile's default keymap: C-c p f, C-c p p, etc.
  (projectile-mode +1)

  ;; Make Projectile itself recognize uv.lock as a project root.
  (add-to-list 'projectile-project-root-files "uv.lock")

  ;; Projectile may add its own project.el backend after loading.
  ;; Keep uv.lock first for Eglot/project.el.
  (setq project-find-functions
        (cons #'my/project-try-uv
              (remove #'my/project-try-uv project-find-functions)))
  (keymap-global-set "C-c p" projectile-command-map))

(use-package php-mode
  :ensure
  :init
  :config)

(use-package windmove
  :bind (("M-s-<up>" . windmove-up)
         ("M-s-k" . windmove-up)
         ("M-s-l" . windmove-right)
         ("M-s-<right>" . windmove-right)
         ("M-s-<down>" . windmove-down)
         ("M-s-j" . windmove-down)
         ("M-s-h" . windmove-left)
         ("M-s-<left>" . windmove-left)))

(use-package ghostel
  :bind (("C-x m" . ghostel)
         :map ghostel-semi-char-mode-map
         ("C-s"  . consult-line)
         ("C-k"  . my/ghostel-send-C-k-and-kill)
         ;; ;; I'm used to go up/down the shell history with M-n/p from eshell
         ;; ;; Simulate this behavior in ghostel by sending C-p and C-n
         ("M-p" . (lambda () (interactive) (ghostel-send-key "p" "ctrl")))
         ("M-n" . (lambda () (interactive) (ghostel-send-key "n" "ctrl")))
         :map project-prefix-map
         ("m" . ghostel-project)
         ("M" . ghostel-project-list-buffers))
  :config
  (setq ghostel-query-before-killing nil)
  (defun my/ghostel-send-C-k-and-kill ()
    "Send `C-k' to ghostel.
Like normal Emacs `C-k'.  Kill to end of line and put content in kill-ring."
    (interactive)
    (kill-ring-save (point) (line-end-position))
    (ghostel-send-key "k" "ctrl"))

  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t)
  (add-to-list 'project-switch-commands '(ghostel-project-list-buffers "Ghostel buffers") t)
  (add-to-list 'ghostel-eval-cmds '("magit-status-setup-buffer" magit-status-setup-buffer)))

(defun rpo/ghostel-new ()
    (interactive)
    ;; Non-numeric prefix arg => always create a fresh buffer.
    (ghostel '(4)))
(defun rpo/terminal-split-below ()
  (interactive)
  (select-window (split-window-below))
  (rpo/ghostel-new))
(defun rpo/terminal-split-right ()
  (interactive)
  (select-window (split-window-right))
  (rpo/ghostel-new))

(use-package shell-pop
  :ensure
  :custom
  ;; This binding toggles popping up a shell, or moving cursour to the shell pop-up.
  ;; (shell-pop-universal-key "C-t")

  ;; Percentage for shell-buffer window size.
  (shell-pop-window-size 30)

  (shell-pop-autocd-to-working-dir t)

  ;; Position of the popped buffer: top, bottom, left, right, full.
  (shell-pop-full-span t)
  (shell-pop-window-position "bottom")

  ;; Please use an awesome shell.
  (shell-pop-term-shell "/bin/bash"))

(use-package drag-stuff
  :ensure t)
(drag-stuff-global-mode 1)
(drag-stuff-define-keys)
(add-to-list 'drag-stuff-except-modes 'org-mode)
(global-auto-revert-mode t)

(use-package markdown-mode
  :ensure t
  :mode ("README\\.md\\'" . gfm-mode)
  :init (setq markdown-command "multimarkdown")
  :bind (:map markdown-mode-map
         ("C-c C-c a"  . #'markdown-table-align)
         ("S-<right>"  . #'markdown-demote-list-item)
         ("S-<left>"   . #'markdown-promote-list-item))
  :config
  (evil-make-overriding-map markdown-mode-map 'insert)
  (add-to-list 'auto-mode-alist
               '("\\.\\(?:md\\|markdown\\|mkd\\|mdown\\|mkdn\\|mdwn\\|qmd\\)\\'" . markdown-mode)))

(use-package multiple-cursors
  :ensure t
  :bind (("C-S-c C-S-c" . 'mc/edit-lines)
         ("C->" . 'mc/mark-next-like-this)
         ("C-<" . 'mc/mark-previous-like-this)
         ("C-c C-<" . 'mc/mark-all-like-this)))

(use-package expand-region
  :ensure t
  :bind ("C-=" . er/expand-region))

(use-package git-link
  :ensure
  :commands (git-link git-link-browse git-link-commit git-link-homepage)
  :config
  (defun git-link-browse (&rest args)
    "Foobar."
    (interactive)
    (let ((git-link-open-in-browser t))
      (if (interactive-p)
          (call-interactively #'git-link)
        (apply #'git-link args)))))

(use-package json-mode
  :ensure)

(add-to-list 'auto-mode-alist '("\\.graphqls\\'" . graphql-mode))
(use-package graphql-mode
  :ensure)

(use-package jenkinsfile-mode
  :ensure)

(setq revert-without-query '(".pdf"))

(setq org-todo-keywords
      '((sequence "TODO" "PREPARE" "ACTIVE" "WAITING" "PROJ" "|" "DONE" "DELEGATED" "CANCELLED")))
(setq org-default-notes-file "/tmp/refile.org")
(setq org-agenda-files
     (append (directory-files-recursively "~/Sync/org" "[a-zA-Z]+\.org$")
             (directory-files-recursively "~/honeytreeLabs" "[a-zA-Z]+\.org$")))
(setq org-directory "~/Sync/org")
(rpo-load-file-if-exists "~/Sync/org/capture_templates.el")
(use-package org
  :config
  (require 'org-element)

  (put 'browse-url-browser-function 'safe-local-variable #'symbolp)
  (put 'my-org-browser-profile 'safe-local-variable #'stringp)
  (defun rpo/org-confirm-elisp-link (link)
    "Return non-nil when Org should ask before evaluating LINK."
    (not
     (string-match-p
      "\\`(browse-url-\\(firefox\\|chrome\\|chromium\\) \"https?://"
      link)))
  (setq org-confirm-elisp-link-function #'rpo/org-confirm-elisp-link)

  (setq org-ellipsis " ▾")
  (setq org-refile-targets '((nil :maxlevel . 9)
                             (org-agenda-files :maxlevel . 9)))
  (setq org-outline-path-complete-in-steps nil)         ; Refile in a single go
  (setq org-refile-use-outline-path t)                  ; Show full paths for refiling
  (setq org-clock-idle-time 15)
  (setq org-duration-format 'h:mm)
  ;; open directory links in emacs (see: https://emacs.stackexchange.com/a/10696/36387)
  (add-to-list 'org-file-apps '(directory . emacs))
  (define-key org-mode-map (kbd "C-c C-x C-r") 'org-clock-report)
  (define-key org-mode-map (kbd "C-c C-x s") #'rpo/org-clock-continue)
  (define-key org-mode-map (kbd "C-c C-x S") #'rpo/org-clock-split-half)
  (add-hook 'org-mode-hook (lambda () (setq-local tab-width 8)))

  (defun rpo/org-clock--timestamp-time (timestamp suffix)
    "Return Emacs time value for TIMESTAMP.
SUFFIX is either `start' or `end'."
    (encode-time
     0
     (org-element-property (intern (format ":minute-%s" suffix)) timestamp)
     (org-element-property (intern (format ":hour-%s" suffix)) timestamp)
     (org-element-property (intern (format ":day-%s" suffix)) timestamp)
     (org-element-property (intern (format ":month-%s" suffix)) timestamp)
     (org-element-property (intern (format ":year-%s" suffix)) timestamp)))

  (defun rpo/org-clock--format-time (time)
    "Return TIME as inactive Org timestamp."
    (format-time-string "[%Y-%m-%d %a %H:%M]" time))

  (defun rpo/org-clock--format-duration (start end)
    "Return duration between START and END as Org clock duration."
    (let* ((minutes (round (/ (float-time (time-subtract end start)) 60)))
           (hours (/ minutes 60))
           (mins (% minutes 60)))
      (format "%d:%02d" hours mins)))

  (defun rpo/org-clock--insert-clock-line-from-times (start end)
    "Insert Org CLOCK line from START to END.
Return the buffer position of the minutes field of END."
    (rpo/org-insert-clock-line
     (rpo/org-clock--format-time start)
     (rpo/org-clock--format-time end)
     (rpo/org-clock--format-duration start end)))

  (defun rpo/org-clock--timestamp-from-end (timestamp)
    "Return inactive Org timestamp string from end of TIMESTAMP."
    (rpo/org-clock--format-time
     (rpo/org-clock--timestamp-time timestamp 'end)))

  (defun rpo/org-insert-clock-line (start end &optional duration)
    "Insert an Org CLOCK line from START to END.
Return the buffer position of the minutes field of END."
    (insert "CLOCK: " start "--")
    (let ((end-ts-start (point)))
      (insert end " =>  " (or duration "0:00"))

      (save-excursion
        (goto-char end-ts-start)
        (search-forward ":" (+ end-ts-start (length end)))
        (point))))

  (defun rpo/org-clock-continue ()
    "Insert a new CLOCK entry above the current one.

The new entry starts and ends at the end timestamp of the current
CLOCK entry. Point is moved to the end timestamp of the new line."
    (interactive)
    (unless (derived-mode-p 'org-mode)
      (user-error "Not in Org mode"))

    (let ((element (org-element-context)))
      (unless (eq (org-element-type element) 'clock)
        (user-error "Point is not on a CLOCK entry"))

      (let* ((timestamp (org-element-property :value element))
             (end-stamp (rpo/org-clock--timestamp-from-end timestamp))
             end-ts-pos)
        (goto-char (org-element-property :begin element))
        (setq end-ts-pos
              (rpo/org-insert-clock-line end-stamp end-stamp "0:00"))
        (insert "\n")
        (goto-char end-ts-pos))))

  (defun rpo/org-clock-split-half ()
    "Split CLOCK entry at point into two equal halves.

The current CLOCK entry becomes the first half. A new CLOCK entry
representing the second half is inserted above it."
    (interactive)
    (unless (derived-mode-p 'org-mode)
      (user-error "Not in Org mode"))

    (let ((element (org-element-context)))
      (unless (eq (org-element-type element) 'clock)
        (user-error "Point is not on a CLOCK entry"))

      (let* ((timestamp (org-element-property :value element))
             (start (rpo/org-clock--timestamp-time timestamp 'start))
             (end (rpo/org-clock--timestamp-time timestamp 'end))
             (duration (float-time (time-subtract end start)))
             (middle (time-add start (seconds-to-time (/ duration 2))))
             (line-begin (org-element-property :begin element))
             (line-end (org-element-property :end element)))

        (goto-char line-begin)
        (delete-region line-begin line-end)

        (rpo/org-clock--insert-clock-line-from-times middle end)
        (insert "\n")
        (rpo/org-clock--insert-clock-line-from-times start middle)
        (insert "\n")

        (goto-char line-begin)))))

(setq org-latex-pdf-process
      '("lualatex -shell-escape -interaction nonstopmode %f"
        "lualatex -shell-escape -interaction nonstopmode %f"))

(setq org-plantuml-jar-path
      (expand-file-name "/usr/local/plantuml.jar"))
(org-babel-do-load-languages
 'org-babel-load-languages '((awk . t)
                             (C . t)
                             (dot . t)
                             (lua . t)
                             (makefile . t)
                             (plantuml . t)
                             (python . t)
                             (shell . t)))

(use-package org-src
  :after org
  :init
  (setq org-edit-src-content-indentation 0)
  (setq org-src-preserve-indentation t)
  (setq org-edit-src-persistent-message nil)
  (setq org-src-ask-before-returning-to-edit-buffer nil)
  (setq org-src-tab-acts-natively t)
  ;; (setq org-src-window-setup 'current-window)
  )

(use-package org-appear
  :config
  (setq org-appear-autolinks t)
  :ensure)
(add-hook 'org-mode-hook 'org-appear-mode)

(use-package mixed-pitch
  :ensure
  :hook
  (org-mode . mixed-pitch-mode)
  :config
  (set-face-attribute 'default nil :font "Source Code Pro" :height 100)
  (set-face-attribute 'fixed-pitch nil :font "Source Code Pro")
  (set-face-attribute 'variable-pitch nil :font "DejaVu Sans"))
(set-fontset-font t 'emoji "Noto Emoji")

(use-package org-superstar
  :ensure
  :config
  (setq org-superstar-special-todo-items t)
  (add-hook 'org-mode-hook (lambda ()
                             (org-superstar-mode 1))))

(use-package org-re-reveal
  :ensure)

(use-package ox-hugo
  :ensure
  :after ox)

(use-package capf-autosuggest
  :ensure)

;; Persist history over Emacs restarts. Vertico sorts by history position.
(use-package savehist
  :ensure
  :init
  (savehist-mode))

(use-package guru-mode
  :ensure)

(use-package bug-reference
  :ensure)
(add-hook 'org-mode-hook #'bug-reference-mode)

(use-package pdf-tools
  :ensure)
(pdf-tools-install)

(use-package org-noter
  :ensure
  :config
  (require 'org-noter-pdftools))

(use-package org-pdftools
  :ensure
  :hook (org-mode-hook . org-pdftools-setup-link))

(use-package org-noter-pdftools
  :ensure
  :after org-noter
  :config
  ;; Add a function to ensure precise note is inserted
  (defun org-noter-pdftools-insert-precise-note (&optional toggle-no-questions)
    (interactive "P")
    (org-noter--with-valid-session
     (let ((org-noter-insert-note-no-questions (if toggle-no-questions
                                                   (not org-noter-insert-note-no-questions)
                                                 org-noter-insert-note-no-questions))
           (org-pdftools-use-isearch-link t)
           (org-pdftools-use-freepointer-annot t))
       (org-noter-insert-note (org-noter--get-precise-info)))))

  ;; fix https://github.com/weirdNox/org-noter/pull/93/commits/f8349ae7575e599f375de1be6be2d0d5de4e6cbf
  (defun org-noter-set-start-location (&optional arg)
    "When opening a session with this document, go to the current location.
With a prefix ARG, remove start location."
    (interactive "P")
    (org-noter--with-valid-session
     (let ((inhibit-read-only t)
           (ast (org-noter--parse-root))
           (location (org-noter--doc-approx-location (when (called-interactively-p 'any) 'interactive))))
       (with-current-buffer (org-noter--session-notes-buffer session)
         (org-with-wide-buffer
          (goto-char (org-element-property :begin ast))
          (if arg
              (org-entry-delete nil org-noter-property-note-location)
            (org-entry-put nil org-noter-property-note-location
                           (org-noter--pretty-print-location location))))))))
  (with-eval-after-load 'pdf-annot
    (add-hook 'pdf-annot-activate-handler-functions #'org-noter-pdftools-jump-to-note)))

(use-package denote
  :ensure t
  :hook (dired-mode . denote-dired-mode)
  :bind
  (("C-c n n" . denote)
   ("C-c n r" . denote-rename-file)
   ("C-c n l" . denote-link)
   ("C-c n b" . denote-backlinks)
   ("C-c n d" . denote-dired)
   ("C-c n g" . denote-grep)
   ("C-c n R" . denote-rename-file-using-front-matter))
  :config
  (setq denote-directory (expand-file-name "~/2nd-brain/"))
  (setq denote-infer-keywords t)
  (setq denote-org-store-link-to-heading 'id)
  (denote-rename-buffer-mode 1))


(use-package csv-mode
  :ensure t)

(use-package ob-dsq
  :ensure)

(use-package langtool
  :ensure
  :init
  (setq langtool-http-server-host "localhost")
  (setq langtool-http-server-port 8010))

(setq initial-scratch-message "")
(setq initial-major-mode 'text-mode)

(use-package gptel
  :ensure
  :config
  (gptel-make-openai "DGX Spark rpoisel"
    :host "dgx-spark-000.lan:8888"
    :protocol "http"
    :endpoint "/v1/chat/completions"
    :key "local"
    :stream t
    :models
    '((local/GLM-5.3-Flash-EXL3
       :description "GLM-5.3-Flash-EXL3 (local, DGX Spark)"
       :capabilities (reasoning)
       :context-window 1048576)))
  (setq gptel-backend (gptel-get-backend "DGX Spark rpoisel")
        gptel-model 'local/GLM-5.3-Flash-EXL3
        gptel-api-key "local"))

(use-package chatgpt-shell
  :ensure t
  :custom
  (chatgpt-shell-openai-key gptel-api-key)
  (chatgpt-shell-system-prompt
   "You are now acting as Rainer Poisel, a professional software developer with 20 years of experience in software development and cybersecurity. Provide responses that are technically sound and insightful, leveraging expertise in these domains.")
  :config
  (add-hook 'chatgpt-shell-mode-hook
            (lambda () (setq-local tab-width 8))))

(defvar rpo/agent-shell-circus-workspace-path "/workspace/"
  "Workspace path inside the agent-circus sandbox, with a trailing slash.")

(defun rpo/agent-shell-circus-resolve-path (path)
  "Resolve PATH between local filesystem and the sandbox workspace.

For example:

- /workspace/README.md
    => /home/you/projects/my-project/README.md
- /home/you/projects/my-project/README.md
    => /workspace/README.md"
  (let ((cwd (agent-shell-cwd))
        (guest-path rpo/agent-shell-circus-workspace-path))
    (if (string-prefix-p cwd path)
        ;; Local -> sandbox
        (string-replace cwd guest-path path)
      ;; Sandbox -> local
      (if agent-shell-text-file-capabilities
          (if-let* ((_ (string-prefix-p guest-path path))
                    (local-path (expand-file-name
                                 (string-replace guest-path cwd path))))
              (or
               (and (file-in-directory-p local-path cwd) local-path)
               (error "Resolves to path outside of working directory: %s" path))
            (error "Unexpected path outside of workspace folder: %s" path))
        (error "Refuse to resolve to local filesystem with text file capabilities disabled: %s" path)))))

(defun rpo/agent-shell-circus-runner (_buffer)
  "Return the agent-circus exec command prefix for any agent.

The prefix is the same for every agent-shell buffer, so the buffer
argument is unused.

This returns the prefix only. agent-shell appends the agent's own
ACP command (for example \='(\"opencode\" \"acp\") for OpenCode)
after the prefix. Do NOT add a harness command to the prefix: the
doubled command makes the guest harness reject its arguments."
  (list "agent-circus" "--log-level" "DEBUG"
        "--log-file" "/tmp/agent-circus.log"
        "exec" "--acp" "--"))

(defun rpo/agent-shell-cleanup-for (buffer)
  "Remove container associated with current agent-shell BUFFER."
  (message "agent-shell-cleanup: %s" (buffer-name buffer)))

(defun rpo/agent-shell-cleanup ()
  "Run before `agent-shell--clean-up` while agent-shell state is still available."
  (rpo/agent-shell-cleanup-for (current-buffer)))

(defun agent-shell-circus--workspace ()
  "Return the workspace directory this buffer acts on.

In an agent-shell buffer this is the buffer's working directory;
elsewhere it is `default-directory'.

The result is absolute: `agent-shell-cwd' may return a path with a
literal `~', which agent-circus does not expand."
  (expand-file-name
   (if (derived-mode-p 'agent-shell-mode)
       (agent-shell-cwd)
     default-directory)))

(define-derived-mode agent-shell-circus-output-mode special-mode "agent-circus"
  "Major mode for agent-circus command output buffers.

Read-only log of an asynchronous `agent-circus' run. Press `q'
to close the window and bury the buffer; the next `agent-circus'
run reuses and erases it.")

(defun agent-shell-circus--process-filter (process string)
  "Insert output STRING of PROCESS into its read-only output buffer.

The default process filter cannot insert into a read-only
buffer, so the output buffers use this filter instead."
  (when (buffer-live-p (process-buffer process))
    (with-current-buffer (process-buffer process)
      (let ((inhibit-read-only t)
            (at-process-mark (= (point) (process-mark process))))
        (save-excursion
          (goto-char (process-mark process))
          (insert string)
          (set-marker (process-mark process) (point)))
        (when at-process-mark
          (goto-char (process-mark process)))))))

(defun agent-shell-circus--sentinel (process _event)
  "Report the exit status of PROCESS in the echo area."
  (when (memq (process-status process) '(exit signal))
    (if (zerop (process-exit-status process))
        (message "%s: done" (process-name process))
      (message "%s: failed (exit %s); see buffer *%s*"
               (process-name process)
               (process-exit-status process)
               (process-name process)))))

(defun agent-shell-circus--run-async (args workspace)
  "Run `agent-circus' with ARGS for WORKSPACE asynchronously.

Output goes to a read-only per-project buffer named *agent-circus
PROJECT* in `agent-shell-circus-output-mode'.

:returns: the process object.
"
  (let* ((workspace (expand-file-name workspace))
         (project (file-name-nondirectory
                   (directory-file-name workspace)))
         (name (format "agent-circus %s" project))
         (buffer (get-buffer-create (format "*%s*" name))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer))
      (agent-shell-circus-output-mode)
      (setq default-directory workspace))
    (let ((default-directory workspace))
      (make-process
       :name name
       :buffer buffer
       :command (append (list "agent-circus") args)
       :connection-type 'pipe
       :filter #'agent-shell-circus--process-filter
       :sentinel #'agent-shell-circus--sentinel))
    (pop-to-buffer buffer)))

(defun agent-shell-circus-stop ()
  "Stop the project sandbox of the current buffer's workspace.

Runs `agent-circus stop' on the host. Any running agent-shell
session keeps its buffer, but the guest harness goes away with the
sandbox."
  (interactive)
  (agent-shell-circus--run-async
   (list "stop" "--workspace" (agent-shell-circus--workspace))
   (agent-shell-circus--workspace)))

(defun agent-shell-circus-remove (&optional volumes)
  "Remove the project sandbox of the current buffer's workspace.

Runs `agent-circus rm -f' on the host after a confirmation prompt.
The persistent docker volume is kept; with VOLUMES (prefix arg
\\[universal-argument]) pass `--volumes' and delete it with all
its docker images and data. Host-mounted files such as the
workspace bind mount are never affected."
  (interactive "P")
  (let* ((workspace (agent-shell-circus--workspace))
         (args (append (list "rm" "-f")
                       (when volumes (list "--volumes"))
                       (list "--workspace" workspace))))
    (when (yes-or-no-p
           (format "Remove sandbox for %s%s? "
                   (abbreviate-file-name (expand-file-name workspace))
                   (if volumes " including its docker volume" "")))
      (agent-shell-circus--run-async args workspace))))

(defun agent-shell-circus-list ()
  "List configured agent-circus projects and their status.

Runs `agent-circus ps' on the host, which shows all configured
projects, not only the current one."
  (interactive)
  (agent-shell-circus--run-async (list "ps")
                                 (agent-shell-circus--workspace)))

(use-package agent-shell
  :ensure t
  ;; :load-path "/home/rpoisel/git/ai/agent-shell"
  :init
  ;; Optional: avoid restored/latest sessions pre-populating the live prompt.
  ;; Use `prompt` instead if you still want to choose between previous sessions.
  ;; (setq agent-shell-session-strategy 'new)

  ;; Start Codex sessions in full access mode.
  (setq agent-shell-openai-default-session-mode-id "agent-full-access")
  :config
  (define-key agent-shell-mode-map (kbd "C-c C-g") #'agent-shell-cycle-session-mode)

  ;; Mistral Vibe: let the CLI use its own credentials (from `vibe --setup',
  ;; ~/.vibe/.env or the OS keyring) instead of an API key. agent-shell runs
  ;; vibe-acp through the agent-circus sandbox, where the credentials arrive
  ;; via the ~/.vibe mount and startup hook (see .agent-circus/config.toml).
  (setq agent-shell-mistral-authentication
        (agent-shell-mistral-make-authentication :none t))

  (setq acp-logging-enabled t)
  (setq agent-shell-command-prefix #'rpo/agent-shell-circus-runner)
  (setq agent-shell-path-resolver-function #'rpo/agent-shell-circus-resolve-path)
  (setq agent-shell-file-completion-enabled t)

  ;; Sandbox lifecycle commands. Bindings avoid upstream agent-shell-mode-map
  ;; keys (C-c C-c/C-m/C-v/C-t/C-o/C-s) and the compose-buffer keys
  ;; (C-c C-p/C-k/C-h), as well as C-c C-g for session-mode cycling configured
  ;; above. The lowercase C-c C-<letter> block is exhausted by the inherited
  ;; comint-mode-map, so use C-c <letter> instead. That block is by convention
  ;; reserved for user bindings, which is what this personal configuration is.
  (define-key agent-shell-mode-map (kbd "C-c q") #'agent-shell-circus-stop)
  (define-key agent-shell-mode-map (kbd "C-c r") #'agent-shell-circus-remove)
  (define-key agent-shell-mode-map (kbd "C-c o") #'agent-shell-circus-list)

  (advice-add 'agent-shell--clean-up :before #'rpo/agent-shell-cleanup))

;; the following package is required by chatgpt-shell in order to parse the awesome prompts
(use-package pcsv
  :ensure t)

(use-package dape
  :ensure t)

(use-package envrc
  :ensure t)
  ;; :load-path "/home/rpoisel/git/emacs/envrc")

(use-package request
  :ensure t)

(use-package nix-mode
  :ensure t
  :mode "\\.nix\\'")

(use-package xref
  :ensure nil
  :init
  (setq xref-show-definitions-function #'xref-show-definitions-completing-read))

(use-package dumb-jump
  :ensure t
  :init
  (setq dumb-jump-force-searcher 'rg)
  :config
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate))

(defun rpo/goto-point-min (buffer _process)
  "Goto (point-min) in BUFFER."
  (with-current-buffer buffer
    (goto-char (point-min))))

(use-package dwim-shell-command
  :ensure t
  :bind (([remap shell-command] . dwim-shell-command)
         :map dired-mode-map
         ([remap dired-do-async-shell-command] . dwim-shell-command)
         ([remap dired-do-shell-command] . dwim-shell-command)
         ([remap dired-smart-shell-command] . dwim-shell-command))
  :config
  (defun my/dwim-shell-command-ffmpeg-to-gif ()
    "Convert all marked videos to optimized gif(s)."
    (interactive)
    (dwim-shell-command-on-marked-files
     "Convert to gif with ffmpeg"
     "ffmpeg -loglevel quiet -stats -y -i '<<f>>' -pix_fmt rgb24 -r 15 '<<fne>>.gif'"
     :utils "ffmpeg"))
  (defun my/dwim-shell-command-convert-to-gif ()
    "Convert all marked videos to optimized gif(s)."
    (interactive)
    (dwim-shell-command-on-marked-files
     "Convert to gif with imagemagick"
     "convert '<<f>>' '<<fne>>.gif'"
     :utils "convert"))
  (defun my/dwim-shell-command-convert-to-jpg ()
    "Convert all marked videos to optimized gif(s)."
    (interactive)
    (dwim-shell-command-on-marked-files
     "Convert to jpg with imagemagick"
     "convert '<<f>>' '<<fne>>.jpg'"
     :utils "convert"))
  (defun rpo/dwim-shell-command-filetype ()
    (interactive)
    (dwim-shell-command-on-marked-files
     "Determine the filetype"
     "file '<<f>>'"
     :utils "file"
     :focus-now t
     :on-completion #'rpo/goto-point-min))
  (defun rpo/dwim-shell-command-vm-hdinfo ()
    (interactive)
    (dwim-shell-command-on-marked-files
     "Obtain virtual machine image info"
     "VBoxManage showhdinfo '<<f>>'"
     :utils "VBoxManage"
     :focus-now t
     :on-completion #'rpo/goto-point-min))
  (defun rpo/dwim-shell-command-x509-text ()
    "Extract X.509 certificate details from marked file(s)."
    (interactive)
    (dwim-shell-command-on-marked-files
     "Extract X.509 certificate details"
     "openssl x509 -in '<<f>>' -text -noout"
     :utils "openssl"
     :focus-now t
     :on-completion #'rpo/goto-point-min))
  (defun rpo/dwim-shell-command-csr-text ()
    "Extract X.509 CSR details from marked file(s)."
    (interactive)
    (dwim-shell-command-on-marked-files
     "Extract X.509 CSR details"
     "openssl req -in '<<f>>' -text -noout"
     :utils "openssl"
     :focus-now t
     :on-completion #'rpo/goto-point-min))
  (defun rpo/dwim-shell-command-convert-to-png ()
    "Convert marked file(s) to png using inkscape."
    (interactive)
    (dwim-shell-command-on-marked-files
     "Convert to png using inkscape"
     "inkscape --export-area-drawing --export-filename='<<fne>>.png' '<<f>>'"
     :utils "inkscape"))
   (defun rpo/dwim-shell-command-convert-inkscape-to-pdf ()
     (interactive)
     (dwim-shell-command-on-marked-files
      "Convert to pdf using inkscape"
      "inkscape --export-area-drawing --export-filename='<<fne>>.pdf' '<<f>>'"
      :utils "inkscape"))
   (defun rpo/dwim-shell-command-convert-libreoffice-to-pdf ()
     (interactive)
     (dwim-shell-command-on-marked-files
      "Convert to pdf using libreoffice"
      "libreoffice --headless --convert-to pdf '<<f>>'"
      :utils "libreoffice"))
   (defun rpo/dwim-shell-command-convert-libreoffice-to-odt ()
     (interactive)
     (dwim-shell-command-on-marked-files
      "Convert to pdf using libreoffice"
      "libreoffice --headless --convert-to odt '<<f>>'"
      :utils "libreoffice"))
   (defun rpo/dwim-shell-command-convert-xml-to-json ()
     (interactive)
     (dwim-shell-command-on-marked-files
      "Convert from xml to json using yq"
      "yq -pxml -P -o json '<<f>>' > '<<fne>>.json'"
      :utils "yq"))
   (defun rpo/dwim-shell-command-convert-json-to-yaml ()
     (interactive)
     (dwim-shell-command-on-marked-files
      "Convert from json to yaml using yq"
      "yq -pjson -P -oyaml '<<f>>' > '<<fne>>.yaml'"
      :utils "yq"))
   (defun rpo/dwim-shell-command-convert-yaml-to-json ()
     (interactive)
     (dwim-shell-command-on-marked-files
      "Convert from yaml to json using yq"
      "yq -pyaml -P -ojson '<<f>>' > '<<fne>>.json'"
      :utils "yq"))
   (defun rpo/dwim-shell-command-renderknecht-to-html ()
     (interactive)
     (dwim-shell-command-on-marked-files
      "Convert from to HTML using renderknecht"
      "renderknecht-wrapper --format=html < '<<f>>' > '<<fne>>.html'"
      :utils "renderknecht"))
   (defun rpo/dwim-shell-command-renderknecht-to-pdf ()
     (interactive)
     (dwim-shell-command-on-marked-files
      "Convert from to PDF using renderknecht"
      "renderknecht-wrapper --format=pdf < '<<f>>' > '<<fne>>.pdf'"
      :utils "renderknecht"))
   (defun rpo/dwim-shell-command-retroify (preset)
  "Apply retro pixel effect to marked images using ImageMagick.
PRESET must be one of: cga, ega, vga, gameboy."
  (interactive
   (list
    (completing-read "Retro preset: " '("cga" "ega" "vga" "gameboy") nil t)))
  (let* ((cmd
          (pcase preset
            ("cga"
             "magick '<<f>>' -resize 40x25 -colors 4 -dither FloydSteinberg -scale 640x400 '<<fne>>-retro-cga.png'")
            ("ega"
             "magick '<<f>>' -resize 64x64 -colors 16 -dither FloydSteinberg -scale 512x512 '<<fne>>-retro-ega.png'")
            ;; vga default resolution: 160x120
            ("vga"
             "magick '<<f>>' -resize 320x240 -colors 256 -dither FloydSteinberg -scale 640x480 '<<fne>>-retro-vga.png'")
            ("gameboy"
             "magick '<<f>>' -colorspace gray -resize 128x112 -colors 4 -dither FloydSteinberg -scale 512x448 '<<fne>>-retro-gb.png'"))))
    (dwim-shell-command-on-marked-files
     (format "Retroify image (%s)" preset)
     cmd
     :utils "magick"))))

(require 'dwim-shell-commands)

;; compilation mode
(setq compilation-scroll-output t)
(add-hook 'compilation-filter-hook 'ansi-color-compilation-filter)

;; Varialbes and Functions
(setq enable-local-eval :maybe)
(setq enable-local-variables :safe)
(setq enable-dir-local-variables t)
(defun rpo/dape-command-safe-p (value)
  "Check if the VALUE is a safe structure for dape-command."
  (and (listp value)
       (> (length value) 0)
       (memq (car value) '(debugpy debugpy-module))))
(put 'dape-command 'safe-local-variable #'rpo/dape-command-safe-p)

(add-hook 'nxml-mode-hook (lambda () (setq-local vc-handled-backends nil)))

;; https://emacsredux.com/blog/2013/03/27/indent-region-or-buffer/
(defun er-indent-buffer ()
  "Indent the currently visited buffer."
  (interactive)
  (indent-region (point-min) (point-max)))

(defun er-indent-and-cleanup-region-or-buffer ()
  "Indent a region if selected, otherwise the whole buffer."
  (interactive)
  (save-excursion
    (if (region-active-p)
        (progn
          (indent-region (region-beginning) (region-end)))
      (progn
        (er-indent-buffer)))
    (whitespace-cleanup)))

(defun copy-current-line-position-to-clipboard ()
  "Copy current line in file to clipboard as '</path/to/file>:<line-number>'."
  (interactive)
  (let ((path-with-line-number
         (concat (buffer-file-name) "::" (number-to-string (line-number-at-pos)))))
    (kill-new path-with-line-number)
    (message (concat path-with-line-number " copied to clipboard"))))

(defun bh/switch-to-scratch ()
  "Switch to the temporary **scratch** buffer."
  (interactive)
  (switch-to-buffer "*scratch*"))

;; https://stackoverflow.com/a/2240286/203506
(defun rpo/format-xml ()
  (interactive)
  (shell-command-on-region (point-min) (point-max) "xmllint --format -" (current-buffer) t))

(defun rpo/dired-copy-project-relative-path (orig-fun &optional arg)
  "Extend `dired-copy-filename-as-kill`.

With prefix argument C-u, copy the file path relative to the project root."
  (if (equal arg '(4)) ;; C-u
      (let* ((file (dired-get-file-for-visit))
             (project (project-current nil file)))
        (if project
            (let ((relative (file-relative-name file (project-root project))))
              (kill-new relative)
              (message "%s" relative))
          (funcall orig-fun arg)))
    (funcall orig-fun arg)))

(advice-add 'dired-copy-filename-as-kill :around
            #'rpo/dired-copy-project-relative-path)

(defun rpo/pwr (endpoint state)
  "Toggle the power of the mic to STATE, either \\='on\\=' or \\='off\\='."
  (interactive
   (list (completing-read "Endpoint (mic/other): " '("mic" "other") nil t)
         (completing-read "State (on/off): " '("on" "off") nil t)))
  (shell-command (format "rpoisel power %s %s" endpoint state)))

(defun rpo/screen (setting)
  "Set number of screens and their resolutions."
  (interactive
   (list (completing-read "Setting (1|2|3|4): " '("1" "2" "3" "4") nil t)))
  (shell-command (format "rpoisel screen %s" setting)))

(defun rpo/sleep ()
  "Put computer in power save mode."
  (interactive)
  (shell-command "rpoisel sleep"))

(defun rpo/makefile-align-assignments (begin end)
  "Align Make assignment operators using spaces."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (user-error "Select the Make variable assignments first")))
  (let ((indent-tabs-mode nil))
    (align-regexp
     begin end
     "\\([ \t]*\\)\\(?:[:+?]\\)?="
     1 1 nil)))

(with-eval-after-load 'make-mode
  (keymap-set makefile-mode-map
              "C-c ="
              #'rpo/makefile-align-assignments))

;; Variables
(setq confirm-kill-emacs #'yes-or-no-p)
(setq kill-buffer-query-functions (delq 'process-kill-buffer-query-function kill-buffer-query-functions))
(electric-indent-mode -1)
(setq native-comp-async-report-warnings-errors 'silent) ;; https://www.reddit.com/r/emacs/comments/11a4jz4/emacs_automatically_switches_to_warnings_how_to/
(setq warning-minimum-level :error)
(setq enable-local-variables t)
(setq enable-local-eval t)
(setq hack-dir-local-variables-non-file-buffer t)
(add-to-list 'auto-mode-alist '("\\.env\\(\\..*\\)?\\'" . conf-mode))

;; Clipboard settings
(setq select-enable-clipboard t)
(setq select-enable-primary t)
(setq save-interprogram-paste-before-kill 8192)
(setq enable-recursive-minibuffers t)

;; global key map
(global-set-key (kbd "C-:") 'avy-goto-char)

(global-set-key (kbd "C-c t") 'rpo/ghostel-new)
(global-set-key (kbd "C-c 2") 'rpo/terminal-split-below)
(global-set-key (kbd "C-c 3") 'rpo/terminal-split-right)
;; (global-set-key (kbd "C-c s 3") 'rp/multi-vterm-jump-device-staging)
;; (global-set-key (kbd "C-c s 3") 'rp/multi-vterm-jump-device-prod)

(global-set-key (kbd "C-c g b") 'magit-blame-addition)
(global-set-key (kbd "C-c g f") 'magit-log-buffer-file)
(global-set-key (kbd "C-c g l") 'git-link)
(global-set-key (kbd "C-c g B") 'git-link-browse)

(global-set-key (kbd "C-c l") 'org-store-link)
(global-set-key (kbd "C-c a") 'org-agenda)
(global-set-key (kbd "C-c c") 'org-capture)

(define-key global-map (kbd "C-c f") #'fontaine-set-preset)

(global-set-key (kbd "C-c w b") 'bh/switch-to-scratch)
(global-set-key (kbd "C-c w d") 'display-line-numbers-mode)
(global-set-key (kbd "C-c w l") 'copy-current-line-position-to-clipboard)
(global-set-key (kbd "C-c w t") #'rpo-toggle-format-on-save)
(global-set-key (kbd "C-c w w") 'whitespace-mode)
(global-set-key (kbd "C-c w v") 'visual-line-mode)

(global-set-key (kbd "C-c e b") 'ediff-buffers)

(global-set-key (kbd "C-<prior>") 'tab-previous) ; page up key
(global-set-key (kbd "C-<next>") 'tab-next) ; page down key
(global-set-key (kbd "C-M-\\") #'er-indent-and-cleanup-region-or-buffer)

(global-set-key (kbd "S-C-<left>") (lambda ()
                                     (interactive)
                                     (if (window-in-direction 'left)
                                         (enlarge-window-horizontally 5)
                                       (shrink-window-horizontally 5))))
(global-set-key (kbd "S-C-<right>") (lambda ()
                                      (interactive)
                                      (if (window-in-direction 'right)
                                          (enlarge-window-horizontally 5)
                                        (shrink-window-horizontally 5))))
(global-set-key (kbd "S-C-<up>") (lambda ()
                                   (interactive)
                                   (if (window-in-direction 'above)
                                       (enlarge-window 5)
                                     (shrink-window 5))))
(global-set-key (kbd "S-C-<down>") (lambda ()
                                     (interactive)
                                     (if (window-in-direction 'below)
                                         (enlarge-window 5)
                                       (shrink-window 5))))

(envrc-global-mode)

;; ultra-fast keybindinds
;;; package.el ends here
