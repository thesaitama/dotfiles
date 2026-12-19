;; -*- lexical-binding: nil; -*-
;;; init-fullmacs.el --- thesaitama Emacs configuration

;;  _   _                     _ _
;; | |_| |__   ___  ___  __ _(_) |_ __ _ _ __ ___   __ _
;; | __| '_ \ / _ \/ __|/ _` | | __/ _` | '_ ` _ \ / _` |
;; | |_| | | |  __/\__ \ (_| | | || (_| | | | | | | (_| |
;;  \__|_| |_|\___||___/\__,_|_|\__\__,_|_| |_| |_|\__,_|

;;; Commentary:
;;
;; thesaitama@ init-fullmacs.el
;; full spec Emacs setting
;;

;;; Code:

;; ------------------------------------------------------------------------

(setq initial-scratch-message ";; saitamacs\n")

;; ------------------------------------------------------------------------
;; backage.el

;; M-x list-packages
;; M-x package-list-packages

(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(add-to-list 'package-archives '("gnu" . "https://elpa.gnu.org/packages/") t)
;; (unless package-archive-contents (package-refresh-contents))
(package-initialize)

;; ------------------------------------------------------------------------
;; load basic settings

(load-if-exist "~/dotfiles/elisp/cnf-basics.el")

;; ------------------------------------------------------------------------
;; vertico

(use-package vertico
  :if (locate-library "vertico")
  :ensure t
  :init
  (vertico-mode 1)
  :custom
  (vertico-cycle t)
  (vertico-count 10)
  (setq enable-recursive-minibuffers t)
  (define-key vertico-map "DEL" #'vertico-directory-delete-char)
  (keymap-set vertico-map "C-l" #'vertico-directory-up)
  )

(use-package vertico-directory
  :if (locate-library "vertico-directory")
  :after vertico
  :ensure nil
  :bind (:map vertico-map
              ("RET" . vertico-directory-enter)
              ("DEL" . vertico-directory-delete-char)
              ("M-DEL" . vertico-directory-delete-word))
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy))

(with-eval-after-load 'vertico
  (define-key vertico-map "DEL" #'vertico-directory-delete-char)
  (keymap-set vertico-map "C-l" #'vertico-directory-up)
  (keymap-set vertico-map "M-q" #'vertico-quick-insert)
  (keymap-set vertico-map "C-q" #'vertico-quick-exit)
  (keymap-set vertico-map "M-?" #'minibuffer-completion-help)
  (keymap-set vertico-map "M-RET" #'minibuffer-force-complete-and-exit)
  (keymap-set vertico-map "M-TAB" #'minibuffer-complete)

  (setq read-extended-command-predicate #'command-completion-default-include-p)

  (set-face-attribute 'vertico-current nil :foreground "#ffffff" :background "#294f6e" :weight 'bold)
  (set-face-attribute 'vertico-group-title nil :foreground "#888888" :slant 'italic)
  (set-face-attribute 'completions-first-difference nil :foreground "#ffb86c" :weight 'bold)
  (set-face-attribute 'completions-common-part nil :foreground "#50fa7b")
  )

;; Emacs minibuffer configurations.
(use-package emacs
  :custom
  ;; Enable context menu. `vertico-multiform-mode' adds a menu in the minibuffer
  ;; to switch display modes.
  (context-menu-mode t)
  ;; Support opening new minibuffers from inside existing minibuffers.
  (enable-recursive-minibuffers t)
  ;; Hide commands in M-x which do not work in the current mode.  Vertico
  ;; commands are hidden in normal buffers. This setting is useful beyond
  ;; Vertico.
  (read-extended-command-predicate #'command-completion-default-include-p)
  ;; Do not allow the cursor in the minibuffer prompt
  (minibuffer-prompt-properties
   '(read-only t cursor-intangible t face minibuffer-prompt)))

;; ------------------------------------------------------------------------
;; consult

(use-package consult
  :if (locate-library "consult")
  :ensure t
  :bind (
         ("C-x b" . consult-buffer)
         ("M-y"   . consult-yank-pop)
         ("M-g g" . consult-goto-line)
         ("M-g i" . consult-imenu)
         ("M-g o" . consult-outline)
         ("M-s l" . consult-line)
         ("M-s r" . consult-ripgrep)
         ("M-s f" . consult-find)
         ("M-s L" . consult-line-multi)
         )
  :init
  (setq register-preview-delay 0.5
        register-preview-function #'consult-register-format)
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)
  :custom
  (autoload 'projectile-project-root "projectile")
  :config
  (advice-add #'register-preview :override #'consult-register-window)
  ;; disable live preview
  ;; (setq consult-preview-key nil)
  ;; (setq consult-preview-key "M-.")
  )

(with-eval-after-load 'consult
  (set-face-attribute 'consult-highlight-match nil :foreground "black" :background "yellow" :weight 'bold)
  )

;; ------------------------------------------------------------------------
;; orderless

(use-package orderless
  :if (locate-library "orderless")
  :ensure t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion))))
  (orderless-matching-styles '(orderless-literal
                               orderless-regexp
                               orderless-initialism)))

(with-eval-after-load 'orderless
  (set-face-attribute 'orderless-match-face-0 nil :foreground "#dd7700" :weight 'bold)
  (set-face-attribute 'orderless-match-face-1 nil :foreground "#005fd7" :weight 'bold)
  (set-face-attribute 'orderless-match-face-2 nil :foreground "#007f3a" :weight 'bold)
  (set-face-attribute 'orderless-match-face-3 nil :foreground "#d700d7" :weight 'bold)
  )

;; ------------------------------------------------------------------------
;; marginalia

(use-package marginalia
  :if (locate-library "marginalia")
  :ensure t
  :bind (:map minibuffer-local-map
              ("M-A" . marginalia-cycle))
  :init
  (marginalia-mode)
  :custom
  (marginalia-align 'right))

;; ------------------------------------------------------------------------
;; embark

(use-package embark
  :if (locate-library "embark")
  :ensure t
  :bind
  (("C-." . embark-act)
   ("C-;" . embark-dwim)
   ;; ("C-h B" . embark-bindings)
   )
  :init
  (setq prefix-help-command #'embark-prefix-help-command)
  :config
  (setq embark-indicators
        '(embark-minimal-indicator
          embark-highlight-indicator
          embark-isearch-highlight-indicator)))

(use-package embark-consult
  :if (locate-library "embark-consult")
  :ensure t
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

;; ------------------------------------------------------------------------
;; smart-mode-line

(use-package smart-mode-line
  :if (locate-library "smart-mode-line")
  :ensure t
  :init
  (setq sml/no-confirm-load-theme t)
  (setq sml/theme 'respectful) ;; 'dark, 'light, 'respectful
  :config
  (sml/setup)
  )

(with-eval-after-load 'smart-mode-line
  (add-hook 'after-save-hook
            (lambda ()
              (let ((orig-fg (face-background 'mode-line)))
                (set-face-background 'mode-line "respectful green")
                (run-with-idle-timer 0.1 nil
                                     (lambda (fg) (set-face-background 'mode-line fg))
                                     orig-fg))))
  )

(use-package diminish
  :if (locate-library "diminish")
  :ensure t)

;; ------------------------------------------------------------------------
;; undo-tree

(use-package undo-tree
  :if (locate-library "undo-tree")
  :ensure t
  :init
  (global-undo-tree-mode)
  :custom
  (undo-tree-history-directory-alist '(("." . "~/.emacs.d/undo-tree/")))
  ;; (undo-tree-visualizer-timestamps t)
  (undo-tree-visualizer-diff t)
  :diminish
  )

(with-eval-after-load 'undo-tree
  (set-face-attribute 'orderless-match-face-0 nil :foreground "#dd7700" :weight 'bold)
  (set-face-attribute 'undo-tree-visualizer-current-face nil :foreground "orange" :weight 'bold)
  (set-face-attribute 'undo-tree-visualizer-active-branch-face nil :foreground "dodger blue" :weight 'bold)
  (set-face-attribute 'undo-tree-visualizer-default-face nil :foreground "dim gray")
  (set-face-attribute 'undo-tree-visualizer-unmodified-face nil :foreground "spring green")
  (set-face-attribute 'undo-tree-visualizer-register-face nil :foreground "gold")
  )

;; ------------------------------------------------------------------------
;; company

(use-package company
  :if (locate-library "company")
  :ensure t
  :after company-statistics
  :bind (("M-<tab>" . company-complete)
         :map company-active-map
         ("M-n" . nil)
         ("M-p" . nil)
         ("C-n" . company-select-next)
         ("C-p" . company-select-previous)
         ("C-s" . company-filter-candidates)
         :map company-search-map
         ("C-n" . company-select-next)
         ("C-p" . company-select-previous))
  :init
  (global-company-mode)
  :config
  (define-key emacs-lisp-mode-map (kbd "C-M-i") nil)
  (global-set-key (kbd "C-M-i") 'company-complete)
  (setq completion-ignore-case t)
  (setq company-idle-delay 0)
  (setq company-minimum-prefix-length 2)
  (setq company-selection-wrap-around t)
  (setq company-tooltip-align-annotations t)
  (setq company-transformers '(company-sort-by-occurrence company-sort-by-backend-importance))
  :diminish
  )

(use-package company-statistics
  :if (locate-library "company-statistics")
  :ensure t
  :init
  (company-statistics-mode))

(use-package company-quickhelp
  :if (locate-library "company-quickhelp")
  :ensure t
  :after company
  :config
  (company-quickhelp-mode 1))

;; ------------------------------------------------------------------------
;; magit

(use-package magit
  :if (locate-library "magit")
  :ensure t
  :bind (("C-x g" . magit-status)
         ("C-x M-g" . magit-dispatch))
  )

;; ------------------------------------------------------------------------
;; dired-preview

(use-package dired-preview
  :if (locate-library "dired-preview")
  :ensure t
  :hook (dired-mode . dired-preview-mode)
  :custom
  (dired-preview-delay 0.7)
  (dired-preview-max-size (* (expt 2 20) 10)) ; upto 10MB
  (dired-preview-ignored-extensions-regexp
   (concat "\\."
           "\\(mkv\\|webm\\|mp4\\|mp3\\|ogg\\|m4a\\|flac\\|wav"
           "\\|gz\\|zst\\|tar\\|xz\\|rar\\|zip\\|iso\\|epub\\)"))
  (dired-preview-display-action-alist
   '((display-buffer-in-side-window)
     (side . right)
     (width . 0.5))))

;; ------------------------------------------------------------------------
;; git-gutter

;; (use-package git-gutter
;;   :hook (prog-mode . git-gutter-mode)
;;   :config
;;   (setq git-gutter:update-interval 0.02)
;;   :diminish
;;   )

;; (use-package git-gutter-fringe
;;   :ensure t)

;; ------------------------------------------------------------------------
;; projectile

(use-package projectile
  :if (locate-library "projectile")
  :ensure t
  :init
  (projectile-mode +1)
  :bind (:map projectile-mode-map
              ("s-p" . projectile-command-map)
              ("C-c p" . projectile-command-map)
              )
  :diminish
  )

;; ------------------------------------------------------------------------
;; flycheck

(use-package flycheck
  :if (locate-library "flycheck")
  :ensure t
  :hook (after-init . global-flycheck-mode)
  :diminish
  )

;; ------------------------------------------------------------------------
;; rainbow-mode

(use-package rainbow-mode
  :if (locate-library "rainbow-mode")
  :ensure t
  :hook (emacs-lisp-mode text-mode lisp-mode web-mode)
  :diminish
  )

;; ------------------------------------------------------------------------
;; highlight-indent-guides

(use-package highlight-indent-guides
  :if (locate-library "highlight-indent-guides")
  :ensure t
  :hook
  ((yaml-mode) . highlight-indent-guides-mode)
  :custom
  (highlight-indent-guides-auto-enabled t)
  (highlight-indent-guides-responsive t)
  (highlight-indent-guides-method 'column)
  :diminish
  )

(with-eval-after-load 'highlight-indent-guides
  (set-face-background 'highlight-indent-guides-odd-face "#222222")
  (set-face-background 'highlight-indent-guides-even-face "#333333")
  (set-face-foreground 'highlight-indent-guides-character-face "#85C1E9")
)

;; ------------------------------------------------------------------------
;; yaml-mode

(use-package yaml-mode
  :if (locate-library "yaml-mode")
  :ensure t
  :mode
  ("\\.yaml\\'" "\\.yml\\'")
  )

;; ------------------------------------------------------------------------
;; markdown-mode

(use-package markdown-mode
  :if (locate-library "markdown-mode")
  :ensure t
  :mode ("\\.md\\'" . markdown-mode)
  :init (setq markdown-command "multimarkdown")
  :bind (:map markdown-mode-map
              ("C-c C-e" . markdown-do))
  :diminish
  )

;; ------------------------------------------------------------------------
;; eglot

(use-package eglot
  :ensure nil
  :hook  (((python-mode python-ts-mode) . eglot-ensure)
          ((typescript-mode typescript-ts-mode  tsx-ts-mode) . eglot-ensure))
  :config
  ;; (add-to-list 'eglot-server-programs '((python-mode python-ts-mode) "basedpyright-langserver" "--stdio"))
  (add-to-list 'eglot-server-programs '(typescript-mode . ("/opt/homebrew/bin/typescript-language-server" "--stdio")))
  :bind (:map eglot-mode-map
              ("C-c r" . eglot-rename)
              ("C-c a" . eglot-code-actions)
              ("C-c d" . eglot-documentation-at-point))
  )

;; ------------------------------------------------------------------------
;; python-mode

;; pipx install 'python-lsp-server[all]'

(use-package python-mode
  :ensure nil
  :hook
  (python-mode . eglot-ensure))

;; ------------------------------------------------------------------------
;; web-mode

(use-package web-mode
  :if (locate-library "web-mode")
  :ensure t
  :mode
  (("\\.phtml\\'" . web-mode)
   ("\\.php\\'" . web-mode)
   ("\\.tpl\\'" . web-mode)
   ("\\.[agj]sp\\'" . web-mode)
   ("\\.as[cp]x\\'" . web-mode)
   ("\\.erb\\'" . web-mode)
   ("\\.mustache\\'" . web-mode)
   ("\\.djhtml\\'" . web-mode)))

;; ------------------------------------------------------------------------
;; typescript-mode

;; brew install nodebrew
;; nodebrew setup
;; nodebrew install-binary stable
;; npm install -g typescript-language-server typescript

(use-package exec-path-from-shell
  :if (locate-library "exec-path-from-shell")
  :ensure t
  :after
  (exec-path-from-shell-initialize)
  )

(use-package typescript-mode
  :if (locate-library "typescript-mode")
  :ensure t
  :config
  (setq typescript-indent-level 2)
  (add-hook 'typescript-mode-hook
          (lambda ()
            (interactive)
            (mmm-mode)
            ))
  )

(with-eval-after-load 'typescript-mode
  '(add-hook 'js-mode-hook #'add-node-modules-path))

(use-package mmm-mode
  :if (locate-library "web-mode")
  :ensure t
  :commands mmm-mode
  :mode (("\\.tsx\\'" . typescript-mode))
  :config
  (setq mmm-global-mode t)
  (setq mmm-submode-decoration-level 0)
  (mmm-add-classes
   '((mmm-jsx-mode
      :submode web-mode
      :face mmm-code-submode-face
      :front "\\(return\s\\|n\s\\|(\n\s*\\)<"
      :front-offset -1
      :back ">\n?\s*)\n}\n"
      :back-offset 1
      )))
  (mmm-add-mode-ext-class 'typescript-mode nil 'mmm-jsx-mode)

  (defun mmm-reapply ()
    (mmm-mode)
    (mmm-mode))

  (add-hook 'after-save-hook
            (lambda ()
              (when (string-match-p "\\.tsx?" buffer-file-name)
                (mmm-reapply)
                )))
  )

;; ------------------------------------------------------------------------
;; php-mode

(defun my-php-mode-setup ()
  "My PHP-mode hook."
  (subword-mode 1)
  (setq show-trailing-whitespace t)

  (setq-local page-delimiter "\\_<\\(class\\|function\\|namespace\\)\\_>.+$")

  (require 'flycheck-phpstan)
  (flycheck-mode t)
  (add-to-list 'flycheck-disabled-checkers 'php-phpmd)
  (add-to-list 'flycheck-disabled-checkers 'php-phpcs))

(use-package php-mode
  :if (locate-library "php-mode")
  :ensure t
  :hook ((php-mode . my-php-mode-setup))
  :custom
  (php-manual-url 'ja)
  (php-mode-coding-style 'psr2)
  (php-mode-template-compatibility nil)
  :config
  (bind-key "[" (smartchr "[]" "array()" "[[]]") php-mode-map)
  (bind-key "]" (smartchr "array " "]" "]]")     php-mode-map)
  ;; (bind-key "C-}" 'cedit-barf php-mode-map)
  ;; (bind-key "C-)" 'cedit-slurp php-mode-map)
  (bind-key "C-c C-c" 'psysh-eval-region         php-mode-map)
  (bind-key "<f6>" 'phpunit-current-project      php-mode-map)
  (bind-key "C-c C--" 'php-current-class php-mode-map)
  (bind-key "C-c C-=" 'php-current-namespace php-mode-map))

;; ------------------------------------------------------------------------
;; bat-mode

(use-package bat-mode
  :if (locate-library "bat-mode")
  :ensure nil
  :mode ("\\.\\(bat\\|cmd\\)\\'" . bat-mode)
  :hook (bat-mode . (lambda ()
                      (setq-local indent-tabs-mode t))))

;; ------------------------------------------------------------------------
;; docker

(use-package docker
  :if (locate-library "docker")
  :ensure t
  :defer t
  )

(use-package dockerfile-mode
  :if (locate-library "dockerfile-mode")
  :ensure t
  :defer t
  )

;; ------------------------------------------------------------------------
;; google-translate

(use-package google-translate
  :if (locate-library "google-translate")
  :ensure t
  :custom
  (google-translate-default-source-language "en")
  (google-translate-default-target-language "ja")
  :bind
  (("C-c t" . google-translate-at-point)
   ("C-c T" . google-translate-query-translate)))

;; ------------------------------------------------------------------------
;; popwin

(use-package popwin
  :if (locate-library "popwin")
  :ensure t
  :config
  (popwin-mode 1)
  (setq popwin:popup-window-position 'bottom)
  (setq popwin:popup-window-height 0.4)
  (setq special-display-function 'popwin:special-display-popup-window)
  ;; (push '(dired-mode :position top) popwin:special-display-config)
  (push '(compilation-mode :noselect t) popwin:special-display-config)
  (push '("*grep*" :noselect t) popwin:special-display-config)
  (push '("\\*e?shell\\*" :regexp t :height 15) popwin:special-display-config)
  (push '("*bash*" :height 15) popwin:special-display-config)
  (push '("*cmd*" :height 15) popwin:special-display-config)
  (push '("*PowerShell*" :height 15) popwin:special-display-config)
  (push '("*compilation*" :height 15) popwin:special-display-config)
  (push '("*quickrun*" :height 15) popwin:special-display-config)
  ;; (push '("*comment-tags*" :height 15) popwin:special-display-config)
  (push '("*Flycheck errors*" :height 15) popwin:special-display-config)
  (push '("*Google Translate*" :height 15) popwin:special-display-config)
  (push '("*Typescript*" :height 15) popwin:special-display-config)
  (push '("*ruby*" :height 15) popwin:special-display-config)
  (push '("*pry*" :height 15) popwin:special-display-config)
  (push '("\\*[Ii]?[Pp]ython.+" :regexp t :height 15) popwin:special-display-config)
  (push '("*SQL*" :height 15) popwin:special-display-config)
  (push '("*Ilist*" :height 15) popwin:special-display-config)
  (push '("*info*" :height 20) popwin:special-display-config)
  (push '("*eww*" :height 20 :noselect t) popwin:special-display-config)
  (push '("*wclock*" :height 7) popwin:special-display-config)
  (push '(" *undo-tree*" :width 0.2 :position right) popwin:special-display-config)
  (push '("\\*docker\\-.+" :regexp t :height 15) popwin:special-display-config)
  (push '("*HTTP Response*" :height 15) popwin:special-display-config)
  (push '("COMMIT_EDITMSG" :height 15) popwin:special-display-config)
  :diminish
  )

;; ------------------------------------------------------------------------
;; os switch

(cond ((equal system-type 'gnu/linux)
       (load-if-exist "~/dotfiles/elisp/cnf-linux.el")
       )
      ((equal system-type 'windows-nt)
       (load-if-exist "~/dotfiles/elisp/cnf-windows-nt.el")
       )
      ((equal system-type 'darwin)
       (load-if-exist "~/dotfiles/elisp/cnf-osx.el")
       )
      )

;; ------------------------------------------------------------------------
;; load other settings

(load-if-exist "~/dotfiles/elisp/cnf-calendar.el")
(load-if-exist "~/dotfiles/elisp/cnf-user.el")

;; ------------------------------------------------------------------------
;; show load time

(add-hook
 'after-init-hook
 (lambda ()
   (message "init time: %.3f sec"
            (float-time (time-subtract after-init-time before-init-time)))))

;; ------------------------------------------------------------------------

(setq initial-scratch-message ";; saitamacs ok\n")

;; ------------------------------------------------------------------------

(provide 'init-fullmacs.el)
;;; init-fullmacs.el ends here
