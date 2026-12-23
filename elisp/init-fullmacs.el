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

;; (setq debug-on-error t);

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
;; exec-path-from-shell

(use-package exec-path-from-shell
  :if (locate-library "exec-path-from-shell")
  :ensure t
  :config
  (exec-path-from-shell-initialize)
  )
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
  :config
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

(use-package vertico-directory
  :if (locate-library "vertico-directory")
  :after vertico
  :ensure nil
  :bind (:map vertico-map
              ("RET" . vertico-directory-enter)
              ("DEL" . vertico-directory-delete-char)
              ("M-DEL" . vertico-directory-delete-word))
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy))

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
  (set-face-attribute 'consult-highlight-match nil :foreground "black" :background "yellow" :weight 'bold)
  ;; consult isearch integration
  (defun my/consult-line-from-isearch ()
    (interactive)
    (let ((query (if isearch-regexp
                     isearch-string
                   (regexp-quote isearch-string))))
      (isearch-exit)
      (consult-line query)))
  (define-key isearch-mode-map (kbd "M-s l") 'my/consult-line-from-isearch)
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
                               orderless-initialism))
  :config
  (set-face-attribute 'orderless-match-face-0 nil :foreground "Gold" :weight 'bold)
  (set-face-attribute 'orderless-match-face-1 nil :foreground "SkyBlue" :weight 'bold)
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
;; avy

(use-package avy
  :if (locate-library "avy")
  :ensure t
  :init (avy-setup-default)
  :config
  (setq avy-timeout-seconds 0.2
        avy-all-windows t
        avy-style 'pre)
  (define-key isearch-mode-map (kbd "M-s a") 'avy-isearch)
  )

;; ------------------------------------------------------------------------
;; centered-cursor-mode

(use-package centered-cursor-mode
  :if (locate-library "centered-cursor-mode")
  :ensure t
  :demand
  :config
  (add-hook 'isearch-mode-hook #'(lambda () (centered-cursor-mode 1)))
  (add-hook 'isearch-mode-end-hook #'(lambda () (centered-cursor-mode -1)))
  )

;; ------------------------------------------------------------------------
;; volatile-highlights

(use-package volatile-highlights
  :if (locate-library "volatile-highlights")
  :ensure t
  :config
  (volatile-highlights-mode t)
  (vhl/define-extension 'undo-tree 'undo-tree-yank 'undo-tree-move)
  (vhl/install-extension 'undo-tree)
  (set-face-attribute 'vhl/default-face nil :background "Gray50")
  :diminish
  )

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
;; rainbow-delimiters

(use-package rainbow-delimiters
  :if (locate-library "rainbow-delimiters")
  :ensure t
  :hook (prog-mode . rainbow-delimiters-mode)
  )

;; ------------------------------------------------------------------------
;; recentf-ext

(use-package recentf-ext
  :if (locate-library "recentf-ext")
  :ensure t
  :after recentf
  )

;; ------------------------------------------------------------------------
;; undo-tree

(use-package undo-tree
  :if (locate-library "undo-tree")
  :ensure t
  :init
  (global-undo-tree-mode)
  :custom
  (undo-tree-history-directory-alist '(("." . "~/.emacs.d/undo-tree/")))
  (undo-tree-visualizer-timestamps t)
  (undo-tree-visualizer-diff t)
  :config
  (set-face-attribute 'undo-tree-visualizer-default-face nil :foreground "Gray80")
  (set-face-attribute 'undo-tree-visualizer-current-face nil :foreground "orange" :weight 'bold)
  (set-face-attribute 'undo-tree-visualizer-active-branch-face nil :foreground "SkyBlue" :weight 'bold)
  (set-face-attribute 'undo-tree-visualizer-default-face nil :foreground "dim gray")
  (set-face-attribute 'undo-tree-visualizer-unmodified-face nil :foreground "spring green")
  (set-face-attribute 'undo-tree-visualizer-register-face nil :foreground "gold")
  (define-key undo-tree-visualizer-mode-map (kbd "RET")
              (lambda ()
                (interactive)
                (undo-tree-visualizer-set)
                (undo-tree-visualizer-quit))
              )
  :diminish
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
;; imenu-list

(use-package imenu-list
  :if (locate-library "imenu-list")
  :ensure t
  :bind (("C-c i" . imenu-list-smart-toggle))
  :config
  (setq imenu-list-auto-update t
        imenu-list-auto-resize t
        imenu-list-focus-after-activation t))

;; ------------------------------------------------------------------------
;; turnip (tmux integration)

(use-package turnip
  :if (locate-library "turnip.el")
  :ensure t
  :config
)

;; ------------------------------------------------------------------------
;; magit

(use-package magit
  :if (locate-library "magit")
  :ensure t
  :bind (("C-x g" . magit-status)
         ("C-x M-g" . magit-dispatch))
  )

;; ------------------------------------------------------------------------
;; git-gutter

(use-package git-gutter
  :if (locate-library "git-gutter")
  :ensure t
  :hook (prog-mode . git-gutter-mode)
  :config
  (setq git-gutter:update-interval 0.02)
  :diminish
  )

;; (use-package git-gutter-fringe
;;   :ensure t)

;; ------------------------------------------------------------------------
;; which-key builtin on v30

(use-package which-key
  :if (locate-library "which-key")
  :init
  (which-key-mode)
  :custom
  (which-key-idle-delay 0.6)
  :diminish
  )

;; ------------------------------------------------------------------------
;; expand-region

(use-package expand-region
  :if (locate-library "expand-region")
  :ensure t
  :custom
  (global-set-key (kbd "M-,") 'er/expand-region)
  (global-set-key (kbd "C-M-,") 'er/contract-region)
  )

;; ------------------------------------------------------------------------
;; expand-region

(use-package dired-rainbow
  :if (locate-library "dired-rainbow")
  :ensure t
  :config
  (dired-rainbow-define
   html "green" ("css" "less" "sass" "scss" "htm" "html" "jhtm" "mht" "eml" "mustache" "xhtml"))
  (dired-rainbow-define
   xml "yellow" ("xml" "xsd" "xsl" "xslt" "wsdl" "bib" "json" "msg" "pgn" "rss" "yaml" "yml" "rdata"))
  (dired-rainbow-define
   document "purple" ("docm" "doc" "docx" "odb" "odt" "pdb" "pdf" "ps" "rtf" "djvu" "epub" "odp" "ppt" "pptx"))
  (dired-rainbow-define
   markdown "yellow" ("org" "etx" "info" "markdown" "md" "mkd" "nfo" "pod" "rst" "tex" "textfile" "txt"))
  (dired-rainbow-define
   image "magenta" ("tiff" "tif" "cdr" "gif" "ico" "jpeg" "jpg" "png" "psd" "eps" "svg"))
  (dired-rainbow-define
   media "dark magenta" ("mp3" "mp4" "MP3" "MP4" "avi" "mpg" "flv" "ogg" "mkv" "mov" "wav"))
  (dired-rainbow-define
   compressed "BriteMagenta" ("7z" "zip" "bz2" "tgz" "txz" "gz" "xz" "z" "Z" "rar" "xz" "tar"))
  (dired-rainbow-define
   compiled "DarkGreen" ("asm" "cl" "lisp" "el" "c" "h" "c++" "h++" "hpp" "hxx" "cpp" "go" "java"))
  (dired-rainbow-define
   interpreted "BriteGeen" ("py" "ipynb" "rb" "pl" "t" "msql" "sql" "r" "js" "ts"))
  (dired-rainbow-define shell "magenta" ("awk" "bash" "bat" "sed" "sh" "zsh" "vim"))
  (dired-rainbow-define-chmod executable-unix "Green" "-.*x.*")
  (dired-rainbow-define log (:inherit default :italic t) ".*\\.log")
  )

;; ------------------------------------------------------------------------
;; dired-collapse

(use-package dired-collapse
  :if (locate-library "dired-collapse")
  :ensure t
  :hook (dired-mode . dired-collapse-mode)
  )

;; ------------------------------------------------------------------------
;; dired-subtree

(use-package dired-subtree
  :if (locate-library "dired-subtree")
  :ensure t
  :custom
  (defun dired-subtree-up-dwim (&optional arg)
    "Traval parent directory."
    (interactive "p")
    (or (dired-subtree-up arg)
        (dired-up-directory)))
  (define-key dired-mode-map (kbd "i") 'dired-subtree-insert)
  (define-key dired-mode-map (kbd "TAB") 'dired-subtree-remove)
  (define-key dired-mode-map (kbd "^") 'dired-subtree-up-dwim)
  )

;; ------------------------------------------------------------------------
;; dired-preview

(use-package dired-preview
  :if (locate-library "dired-preview")
  :ensure t
  :hook (dired-mode . dired-preview-mode)
  :custom
  (dired-preview-delay 2.0)
  (dired-preview-max-size (* (expt 2 20) 5)) ; upto 5MB
  (dired-preview-ignored-extensions-regexp
   (concat "\\."
           "\\(mkv\\|webm\\|mp4\\|mp3\\|ogg\\|m4a\\|flac\\|wav"
           "\\|gz\\|zst\\|tar\\|xz\\|rar\\|zip\\|iso\\|epub\\)"))
  (dired-preview-enable-local-variables nil)
  (dired-preview-display-action-alist
   '((display-buffer-in-side-window)
     (side . right)
     (width . 0.5)))
  :diminish
  )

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
;; anzu

(use-package anzu
  :if (locate-library "anzu")
  :ensure t
  :init
  (global-anzu-mode +1)
  :config
  (setq anzu-mode-lighter ""
        anzu-deactivate-region t
        anzu-search-threshold 1000
        anzu-replace-threshold 50
        anzu-replace-to-string-separator " => ")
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
  :config
  (set-face-background 'highlight-indent-guides-odd-face "Gray50")
  (set-face-background 'highlight-indent-guides-even-face "Gray40")
  (set-face-foreground 'highlight-indent-guides-character-face "#85C1E9")
  :diminish
  )

;; ------------------------------------------------------------------------
;; beacon

(use-package beacon
  :if (locate-library "beacon")
  :ensure t
  :config
  (beacon-mode 1)
  (setq beacon-color "Gray25"))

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
   ("C-c T" . google-translate-query-translate))
  )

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
(load-if-exist "~/dotfiles/elisp/cnf-program.el")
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
