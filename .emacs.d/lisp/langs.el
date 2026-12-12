(require 'treesit nil t)

;;; tree sitter
;; M-x treesit-install-language-grammar, and then type the language name
(setq treesit-language-source-alist
      '(
        (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "v0.23.2" "typescript/src")
        (tsx        "https://github.com/tree-sitter/tree-sitter-typescript" "v0.23.2" "tsx/src")
        (javascript "https://github.com/tree-sitter/tree-sitter-javascript" "v0.21.0" "src")
        ))

(add-to-list 'auto-mode-alist '("\\.ts\\'" . typescript-ts-mode))
(add-to-list 'auto-mode-alist '("\\.tsx\\'" . tsx-ts-mode))
(add-to-list 'auto-mode-alist '("\\.js\\'" . js-ts-mode))

(add-to-list 'auto-mode-alist '("\\.qrc\\'" . nxml-mode))

(add-to-list 'auto-mode-alist '("\\Makefile.win\\'" . makefile-gmake-mode))
(add-to-list 'auto-mode-alist '("\\.theme\\'" . sh-mode))

;; simpc mode
(require 'simpc-mode)
;; (add-to-list 'auto-mode-alist '("\\.[hc]\\(pp\\)?\\'" . simpc-mode))
(setq major-mode-remap-alist
      '((c-mode . c-ts-mode)
        (c++-mode . c++-ts-mode)
        (c-or-c++-mode . c-or-c++-ts-mode)))
; stop shitty ass eglot's backend indentation
(with-eval-after-load 'eglot
  (add-to-list 'eglot-ignored-server-capabilities :documentFormattingProvider)
  (add-to-list 'eglot-ignored-server-capabilities :documentRangeFormattingProvider)
  (add-to-list 'eglot-ignored-server-capabilities :documentOnTypeFormattingProvider))

;; fasm mode
(require 'fasm-mode)

(defun astyle-buffer ()
  (interactive)
  (let ((line (line-number-at-pos))
        (col  (current-column)))
    (call-process-region
     (point-min)
     (point-max)
     "astyle"
     t
     (current-buffer)
     nil
     "--style=kr"
     "--indent=spaces=2")
    (goto-char (point-min))
    (forward-line (1- line))
    (move-to-column col)))

;;; indent / tabs
(setq-default indent-tabs-mode nil)
(setq-default tab-width 2)
(setq-default standard-indent 2)
(setq sentence-end-double-space nil)

(add-hook 'prog-mode-hook
          (lambda ()
            (setq-local whitespace-style
                  '(face tabs spaces tab-mark space-mark))
            (whitespace-mode 1)
            (setq indent-tabs-mode nil)))

;; since makefiles require proper tabs, we provide it
(defun use-proper-tabs-hook ()
  (setq indent-tabs-mode t))
(add-hook 'makefile-mode-hook #'use-proper-tabs-hook)

;; normal modes indents
(setq c-basic-offset 2)
(setq c-default-style "linux")
(setq sh-indentation 2)
(setq css-indent-offset 2)
(setq sgml-basic-offset 2)
(setq rust-indent-offset 2)
(setq js-indent-level 2)

;; treesitter modes indents
(setq js-ts-mode-indent-offset 2)
(setq typescript-ts-mode-indent-offset 2)
(setq tsx-ts-mode-indent-offset 2)

;; special comment style hook
(defun my-comment-style-hook ()
  "Comment or uncomment a region with proper comments"
  (cond
   ;; C, C++, Java etc
   ((or (eq major-mode 'c-mode)
        (eq major-mode 'c-ts-mode)
        (eq major-mode 'c++-mode)
        (eq major-mode 'c++-ts-mode)
        (eq major-mode 'rust-mode)
        (eq major-mode 'java-mode)
        (eq major-mode 'js-ts-mode)
        (eq major-mode 'typescript-ts-mode))
    (setq comment-start "// "
          comment-end ""
          comment-style 'plain))
   ;; SQL
   ((or (eq major-mode 'sql-mode))
    (setq comment-start "-- ")
    (setq comment-end "")
    (setq comment-style 'plain))
   ;; Python
   ((eq major-mode 'python-mode)
    (setq comment-start "# "
          comment-end ""
          comment-style 'plain))))

;; add hooks for comment
(add-hook 'c-mode-hook 'my-comment-style-hook)
(add-hook 'c-ts-mode-hook 'my-comment-style-hook)
(add-hook 'c++-mode-hook 'my-comment-style-hook)
(add-hook 'c++-ts-mode-hook 'my-comment-style-hook)
(add-hook 'rust-mode-hook 'my-comment-style-hook)
(add-hook 'java-mode-hook 'my-comment-style-hook)
(add-hook 'js-ts-mode-hook 'my-comment-style-hook)
(add-hook 'typescript-ts-mode-hook 'my-comment-style-hook)
(add-hook 'python-mode-hook 'my-comment-style-hook)
(add-hook 'sql-mode-hook 'my-comment-style-hook)

;; enable auto revert for these languages:
(add-hook 'c-mode-hook #'auto-revert-mode)
(add-hook 'c++-mode-hook #'auto-revert-mode)
(add-hook 'sql-mode-hook #'auto-revert-mode)
(add-hook 'python-mode-hook #'auto-revert-mode)

(add-hook 'markdown-mode-hook (lambda () (eldoc-mode -1)))

;;; ts/js linter/autocomplete
(use-package flycheck
  :ensure t
  :hook ((js-ts-mode . flycheck-mode)
         (typescript-ts-mode . flycheck-mode)
         (tsx-ts-mode . flycheck-mode)))
(global-set-key (kbd "C-x !") 'flymake-goto-next-error)

; eglot
(use-package eglot
  :ensure t)

(remove-hook 'prog-mode-hook #'eglot-ensure)
(add-hook 'js-ts-mode-hook 'eglot-ensure)
(add-hook 'typescript-ts-mode-hook 'eglot-ensure)
(add-hook 'tsx-ts-mode-hook 'eglot-ensure)
(add-hook 'html-mode-hook 'eglot-ensure)

;; other files (helpers/configs) major mode packages
(use-package toml-mode ;; .toml
  :ensure t)

(use-package dotenv-mode ;; .env or .env.*
  :mode "\\.env\\.*\\'"
  :config
  (font-lock-add-keywords
   'dotenv-mode
   '(("^\\([A-Z_]+\\)=" 1 font-lock-variable-name-face))))

(use-package git-modes ;; gitignore, gitconfig, gitattributes
  :ensure t)

(use-package origami
  :hook (nxml-mode . origami-mode)
  :bind (:map origami-mode-map
              ("C-c o :" . origami-toggle-node)
              ("C-c o a" . origami-open-all-nodes)
              ("C-c o z" . origami-close-all-nodes)))
