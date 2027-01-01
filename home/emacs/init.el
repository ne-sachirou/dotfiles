;;; init.el --- init.el  -*- lexical-binding: t; -*-

;;; Commentary:
;; packages は Nix(home-manager の programs.emacs.extraPackages)が供給する。
;; package.el / straight は使はない。home/emacs/default.nix と對にして編輯する事。

;;; Code:

(setq custom-file (locate-user-emacs-file "custom.el"))
(setq js-indent-level 2 js-switch-indent-offset 2)
(setq ruby-insert-encoding-magic-comment nil)
(setq safe-local-variable-values '((hcl-indent-level . 2) (evil-shift-width . 2)))

(require 'use-package)
(setq use-package-always-ensure nil)

(when window-system
  (setq frame-resize-pixelwise t)
  (setq initial-frame-alist
        '((width . 242)
          (height . 80)
          (left . 40)
          (top . 40)))
  (setq default-frame-alist initial-frame-alist))

;; (setq visible-bell t)
(setq ring-bell-function 'ignore)

(setq auto-save-file-name-transforms
      `((".*" ,temporary-file-directory t)))
(setq backup-directory-alist `((".*" . ,temporary-file-directory)))

(setq-default indent-tabs-mode nil)

(savehist-mode 1)

;; file 保存前に行末尾空白を消す
;; EditorConfig で充分では?
; (defvar delete-trailing-whitespece-before-save t)
; (make-variable-buffer-local 'delete-trailing-whitespece-before-save)
; (advice-add
;  'delete-trailing-whitespace
;  :before-while (lambda () delete-trailing-whitespece-before-save))
; (add-hook 'before-save-hook 'delete-trailing-whitespace)
; (add-hook
;  'markdown-mode-hook
;  '(lambda ()
;     (set
;      (make-local-variable
;       'delete-trailing-whitespece-before-save)
;      nil)))
; (add-hook
;  'yaml-mode-hook
;  '(lambda ()
;     (set
;      (make-local-variable
;       'delete-trailing-whitespece-before-save)
;      nil)))

(add-to-list 'auto-mode-alist '("\\.t\\'" . perl-mode))

; (require 'linum)
; (global-linum-mode 1)
(global-display-line-numbers-mode)


;; package を設定する

;; package を install して設定する

(use-package ag)

(use-package cider :hook clojure-mode)

(use-package
 clojure-ts-mode
 :custom (clojure-ts-ensure-grammars nil)
 :mode (("\\.clj\\'" . clojure-ts-mode)
        ("\\.cljs\\'" . clojure-ts-mode)
        ("\\.cljc\\'" . clojure-ts-mode)
        ("\\.clje\\'" . clojure-ts-mode))
 :hook ((clojure-ts-mode . eglot-ensure)
        (clojure-ts-mode . smartparens-mode)
        (clojure-ts-mode . subword-mode)))

(use-package company :hook ((after-init . global-company-mode)))

(use-package company-terraform :init (company-terraform-init))

(use-package consult

  :bind
  (("C-c k" . consult-ripgrep)
   :map minibuffer-local-map
   ("C-r" . consult-history)))

; (use-package copilot
;
;   :hook (prog-mode . copilot-mode)
;   :bind (:map copilot-completion-map
;               ("<tab>" . copilot-accept-completion)
;               ("TAB" . copilot-accept-completion)
;               ("C-<tab>" . copilot-accept-completion-by-word)
;               ("C-TAB" . copilot-accept-completion-by-word)
;               ("C-n" . copilot-next-completion)
;               ("C-p" . copilot-previous-completion)))

(use-package
 csv-mode
 :init (add-to-list 'auto-mode-alist '("\\.csv\\'" . csv-mode)))

(use-package
  embark

  :bind
  (("C-." . embark-act)   ;; 候補上でアクション選択
   ("C-;" . embark-dwim)  ;; 文脈でだいたい良いアクション
   ("C-h B" . embark-bindings)))

(use-package
 dockerfile-ts-mode
 :ensure nil
 :mode (("\\(?:Dockerfile\\|dockerfile\\|Containerfile\\|containerfile\\)\\(?:\\..*\\)?\\'"
         . dockerfile-ts-mode)))

(use-package
 typescript-ts-mode
 :ensure nil
 :mode (("\\.ts\\'" . typescript-ts-mode)
        ("\\.tsx\\'" . tsx-ts-mode))
 :hook ((typescript-ts-mode . eglot-ensure)
        (tsx-ts-mode . eglot-ensure)))

(use-package company-web :init (require 'company-web-html))

; (use-package dap-mode
; :init
;   (dap-mode 1)
;   (dap-ui-mode 1)
;   (dap-tooltip-mode 1)
;   (tooltip-mode 1)
;   (dap-ui-controls-mode 1))

;; 指定したマイナーモードを表示しない(diminish篇) - Qiita https://qiita.com/tadsan/items/c859c5c04724cbda75fc
(defmacro safe-diminish (file mode &optional new-name)
  "https://github.com/larstvei/dot-emacs/blob/master/init.org"
  `(with-eval-after-load ,file
     (diminish ,mode ,new-name)))
(use-package
 diminish
 :config
 (safe-diminish "company" 'company-mode)
 (safe-diminish "editorconfig" 'editorconfig-mode)
 (safe-diminish "eldoc" 'eldoc-mode)
 (safe-diminish "flycheck" 'flycheck-mode)
 (safe-diminish "osx-clipboard" 'osx-clipboard-mode)
 (safe-diminish "smartparens" 'smartparens-mode)
 (safe-diminish "undo-tree" 'undo-tree-mode))

(use-package
 doom-themes
 :config
 (setq
  doom-themes-enable-bold t
  doom-themes-enable-italic t)
 (load-theme 'doom-molokai t))

(use-package editorconfig

  :config
  (editorconfig-mode 1))

(use-package eglot)

(use-package elscreen)

(use-package erlang)

(use-package erlang-ts
 :mode (("\\.erl\\'" . erlang-ts-mode)
        ("\\.hrl\\'" . erlang-ts-mode)
        ("\\.xrl\\'" . erlang-ts-mode)
        ("\\.yrl\\'" . erlang-ts-mode)))

(defun disable-evil-in-minibuffer ()
  "minibuffer で Evil の keymap を無效にする。
   On Emacs 31, when using Evil in minibuffers, the first state is `normal-mode` · Issue #2034 · emacs-evil/evil https://github.com/emacs-evil/evil/issues/2034"
  (when (bound-and-true-p evil-local-mode)
    (evil-local-mode -1)))

(use-package
 evil
 :init (setq evil-want-minibuffer nil)
 :config
 (evil-mode 1)
 (add-hook 'minibuffer-setup-hook #'disable-evil-in-minibuffer t))

(use-package evil-indent-textobject)

(use-package evil-leader :config (global-evil-leader-mode))

(use-package evil-matchit :config (global-evil-matchit-mode 1))

(use-package
 evil-smartparens
 :init
 ; Slurp Barf · Clojure development with Spacemacs & Cider https://practicalli.github.io/spacemacs/structured-editing/lisp-state-slurp-barf.html
 (evil-leader/set-key
  "kb"
  'sp-forward-barf-sexp
  "kB"
  'sp-backward-barf-sexp
  "ks"
  'sp-forward-slurp-sexp
  "kS"
  'sp-backward-slurp-sexp)
 :hook (smartparens-enabled . evil-smartparens-mode))

(use-package evil-surround :config (global-evil-surround-mode 1))

(use-package evil-tabs :config (global-evil-tabs-mode t))

(use-package flycheck :init (global-flycheck-mode))

(use-package github-browse-file)

(use-package
 go-ts-mode
 :ensure nil
 :mode "\\.go\\'"
 :hook
 ((go-ts-mode . eglot-ensure)
  (go-ts-mode . company-mode)
  (go-ts-mode
   .
   (lambda ()
     (add-hook 'before-save-hook #'gofmt nil t)))))

(use-package transient)
(use-package magit)

(use-package marginalia

  :init
  (marginalia-mode 1))

(use-package markdown-ts-mode
 :ensure nil
 :mode (("\\.md\\'" . markdown-ts-mode)
        ("\\.markdown\\'" . markdown-ts-mode)))

(use-package
 nix-mode
 :init
 (add-hook 'nix-ts-mode-hook 'eglot-ensure))

(use-package
 nix-ts-mode
 :mode "\\.nix\\'")

(use-package
 nixpkgs-fmt
 :init (add-hook 'nix-ts-mode-hook 'nixpkgs-fmt-on-save-mode))

(use-package orderless

  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles basic partial-completion)))))

; fold - Vim日本語ドキュメント https://vim-jp.org/vimdoc-ja/fold.html
(use-package
 origami
 :config (global-origami-mode t)
 :bind
 (:map
  evil-normal-state-map
  ("za" . origami-toggle-node)
  ("zA" . origami-recursively-toggle-node)
  ("zc" . origami-close-node)
  ("zC" . origami-close-node-recursively)
  ("zo" . origami-open-node)
  ("zO" . origami-open-node-recursively)
  ("zv" . origami-show-node)
  ("zr" . origami-open-all-nodes)
  ("zm" . origami-close-all-nodes)
  ("zR" . origami-reset)))

(use-package osx-clipboard :config (osx-clipboard-mode +1))

; See ~/.emacs-live.el
; (el-get-bundle 'overtone-emacs-live
;  :type http-zip
;  :url "https://github.com/overtone/emacs-live/archive/master.zip"
;  ;; NOTE: git submodule update に失敗する
;  ;; :type github
;  ;; :pkgname "overtone/emacs-live"
;  :build
;  (let*
;      ((username "my")
;       (src-dir
;        (substitute-in-file-name
;         "$HOME/.emacs.d/el-get/overtone-emacs-live/packs/template/user-template-pack/"))
;       (dest-dir
;        (substitute-in-file-name
;         (concat "$HOME/.live-packs/" username "-pack"))))
;    `(("mkdir" "-p" ,(eval dest-dir))
;      ("cp" "-R" ,(eval src-dir) ,(eval dest-dir)))))

(defun enable-prettier-only-js ()
  "Enable `prettier-js-mode' only for .js/.jsx files in web-mode."
  (when buffer-file-name
    (when (string-match-p "\\.[jt]sx?\\'" buffer-file-name)
      (add-node-modules-path)
      (prettier-js-mode +1))))
(use-package
 prettier-js
 :init (add-hook 'js2-mode-hook 'prettier-js-mode)
 (eval-after-load
     'web-mode (add-hook 'web-mode-hook #'enable-prettier-only-js)))

(use-package
 projectile
 :init (projectile-mode +1)
 :bind
 (("C-x C-f" . projectile-find-file)
  (:map
   projectile-mode-map
   ("s-p" . projectile-command-map)
   ("C-c p" . projectile-command-map))))

; (use-package proof-general
;   :streight (:host github :repo "ProofGeneral/PG"))
; (el-get-bundle 'proof-general)
; (el-get-bundle 'proof-general
;  :description "A generic Emacs interface for interactive proof assistants."
;  :type github
;  :pkgname "ProofGeneral/PG"
;  :build
;  `(("make" "clean")
;    ("make" ,(concat "EMACS=" el-get-emacs) "compile"))
;  :info "doc"
;  :autoloads "generic/proof-site.el"
;  :website "http://proofgeneral.inf.ed.ac.uk/")

(use-package
 quickrun
 :config
 (quickrun-add-command
  "clojure/babashka"
  '((:command . "bb") (:exec . "%c %s"))
  :default "clojure"))

(use-package
 rust-mode
 :init (setq rust-format-on-save t)
 :config
 (add-hook 'rust-ts-mode-hook
           (lambda ()
             (add-hook 'before-save-hook #'rust-before-save-method nil t)
             (add-hook 'after-save-hook #'rust-after-save-method nil t))))

(use-package rust-ts-mode
 :ensure nil
 :mode "\\.rs\\'")

(use-package
 smartparens
 :config
 ;(smartparens-global-mode t)
 (smartparens-strict-mode t)
 :hook emacs-lisp-mode)

(use-package
 svelte-ts-mode
 :mode "\\.svelte\\'"
 :init
 (setq treesit-extra-load-path
       (cons (expand-file-name "tree-sitter" user-emacs-directory)
             treesit-extra-load-path)))

(use-package terraform-mode)

(use-package vertico

  :init
  (vertico-mode 1))

(use-package vimrc-mode)

(use-package yaml-ts-mode
 :ensure nil
 :mode (("\\.yaml\\'" . yaml-ts-mode)
        ("\\.yml\\'" . yaml-ts-mode)))

(use-package
 web-mode
 :mode (("\\.eta\\'" . web-mode))
 :config (setq web-mode-engines-alist '(("ejs" . "\\.eta\\'"))))


;;; init.el ends here
