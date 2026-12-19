;;; cnf-program.el --- thesaitama Emacs configuration

;;; Commentary:
;;
;; This file is part of thesaitama Emacs configuration

;;; Code:

;; ------------------------------------------------------------------------
;; elisp-mode

;; (defun setup-lisp-mode ()
;;   "Setup lisp-mode."
;;   (flyspell-prog-mode)
;;   )
;; (add-hook 'emacs-lisp-mode-hook #'setup-lisp-mode)
;; (add-hook 'lisp-mode-hook #'setup-lisp-mode)

;; ------------------------------------------------------------------------
;; editorconfig-mode

;; (editorconfig-mode 1)
;; (set-variable 'editorconfig-get-properties-function
;;               'editorconfig-core-get-properties-hash)

;; if you need editorconfig executable
;; > sudo port install readline editorconfig-core-c
;; (setq edconf-exec-path "/opt/local/bin/editorconfig")

;; ------------------------------------------------------------------------
;; webservers

;; (add-to-list 'auto-mode-alist '("/nginx/sites-\\(?:available\\|enabled\\)/" . nginx-mode))

;; ------------------------------------------------------------------------
;; eldoc-mode

;; (add-hook 'eval-expression-minibuffer-setup-hook 'eldoc-mode)

;; ------------------------------------------------------------------------
;; debugger

(add-hook 'gdb-mode-hook #'(lambda () (gud-tooltip-mode t)))
(defvar gdb-many-windows t)
(defvar gdb-use-separate-io-buffer t)
(defvar gud-tooltip-echo-area nil)
(defvar gdb-command-name "ggdb")

;; install on macOS need codesign
;; > codesign -s gdb-cert /opt/local/bin/ggdb
;;
;; basic usage
;; 1. compile with -g option
;; > gcc -g -o test test.c
;; 2. run gdb
;; > ggdb -i=mi test

;; ------------------------------------------------------------------------
;; cc-mode (built-in)

(setq auto-mode-alist
      (append
       '(("\\.c$" . c-mode)
         ("\\.h$" . c-mode)
         ("\\.c\\+\\+$" . c++-mode)
         ("\\.cpp$". c++-mode)
         ("\\.cc$" . c++-mode)
         ("\\.hh$" . c++-mode))
       auto-mode-alist))
(add-hook 'c-mode-common-hook
 #'(lambda ()
    (c-set-style "gnu")
    (c-set-offset 'case-label 2)
    (setq c-tab-always-indent t)
    (setq compilation-window-height 8)
    (define-key c-mode-map "\C-cd" 'gdb)
    (define-key c-mode-map "\C-cc" 'compile)
    ))

;; ------------------------------------------------------------------------
;; flycheck

(use-package flycheck
  :if (locate-library "flycheck")
  :ensure t
  :hook (after-init . global-flycheck-mode)
  :diminish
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
;; nxml-mode

;; (eval-after-load 'nxml-mode
;;   '(progn
;;      (when (require 'auto-complete-nxml nil t))
;;      ))
;; (add-to-list 'auto-mode-alist '("web\\.config$" . nxml-mode))

;; ------------------------------------------------------------------------
;; toml-mode

;; (add-to-list 'auto-mode-alist '("Pipfile$" . toml-mode))
;; (add-to-list 'auto-mode-alist '("\\.flake8$" . toml-mode))

;; ------------------------------------------------------------------------

(provide 'cnf-program.el)
;;; cnf-program.el ends here
