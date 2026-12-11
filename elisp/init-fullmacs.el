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


;; ------------------------------------------------------------------------
;; for compatibility

;; ------------------------------------------------------------------------

(setq initial-scratch-message ";; saitamacs\n")

;; ------------------------------------------------------------------------
;; backage.el

;; M-x list-packages
;; M-x package-list-packages

;; ------------------------------------------------------------------------
;; load basic settings

(load-if-exist "~/dotfiles/elisp/cnf-basics.el")

;; ------------------------------------------------------------------------
;; vertico

(use-package vertico
  :ensure t
  :init
  (vertico-mode 1)
  :custom
  (vertico-cycle t)
  (vertico-count 7))

(with-eval-after-load 'vertico
  (set-face-attribute 'vertico-current nil
                      :foreground "#ffffff" :background "#294f6e"
                      :weight 'bold)
  (set-face-attribute 'vertico-group-title nil
                      :foreground "#888888"
                      :slant 'italic)
  (set-face-attribute 'completions-first-difference nil
                    :foreground "#ffb86c"
                    :weight 'bold)
  (set-face-attribute 'completions-common-part nil
                    :foreground "#50fa7b")
  )

;; ------------------------------------------------------------------------
;; consult

(use-package consult
  :ensure t
  :bind (
         ("C-x b" . consult-buffer)
         ("M-y"   . consult-yank-pop)
         ("M-g g" . consult-goto-line)
         ("M-g M-g" . consult-goto-line)
         ("M-g i" . consult-imenu)
         ("M-g o" . consult-outline)
         ("M-s l" . consult-line)
         ("M-s r" . consult-ripgrep)
         ("M-s f" . consult-find))
  :init
  (setq register-preview-delay 0.5
        register-preview-function #'consult-register-format)
  :config
  (advice-add #'register-preview :override #'consult-register-window)
  ;; disable live preview
  ;; (setq consult-preview-key nil)
  ;; (setq consult-preview-key "M-.")
  )

;; ------------------------------------------------------------------------
;; orderless

(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion))))
  (orderless-matching-styles '(orderless-literal
                               orderless-regexp
                               orderless-initialism)))

;; ------------------------------------------------------------------------
;; marginalia

(use-package marginalia
  :ensure t
  :bind (:map minibuffer-local-map
              ("M-A" . marginalia-cycle))
  :init
  (marginalia-mode 1)
  :custom
  (marginalia-align 'right))

;; ------------------------------------------------------------------------
;; embark

(use-package embark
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
  :ensure t
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

;; ------------------------------------------------------------------------
;; undo-tree

(use-package magit
  :ensure t
  :bind (("C-x g" . magit-status)
         ("C-x M-g" . magit-dispatch)))

;; ------------------------------------------------------------------------
;; undo-tree

(use-package undo-tree
  :ensure t
  :init
  (global-undo-tree-mode)
  :custom
  (undo-tree-history-directory-alist '(("." . "~/.emacs.d/undo-tree/")))
  ;; (undo-tree-visualizer-timestamps t)
  (undo-tree-visualizer-diff t)
  )

;; ------------------------------------------------------------------------
;; popwin

(use-package popwin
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
  )

(provide 'init-fullmacs.el)
;;; init-fullmacs.el ends here
