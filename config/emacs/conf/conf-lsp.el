;;; -*- lexical-binding: t; -*-

;; brew install llvm
;;clangd https://clangd.llvm.org/installation.html
;; ln -s ~/myproject/compile_commands.json ~/myproject-build/
;; (add-to-list 'eglot-server-programs '((c++-mode c-mode) "/usr/local/opt/llvm/bin/clangd"))
;; (setq flymake-show-diagnostics-at-end-of-line t)
;; (setq eglot-confirm-server-edits nil)
(setq eglot-autoshutdown t)
(setq eglot-sync-connect 0)
(setq eglot-extend-to-xref t)
(setq eglot-events-buffer-config (list :size 0 :format 'full))
;; :documentHighlightProvider 禁用高亮光标下的单词
(setq eglot-ignored-server-capabilities '(:documentHighlightProvider))
(defun vmacs-eglot-organize-imports ()
  (when (eglot-managed-p)
    (condition-case nil
        (if (fboundp 'refactor-organize-imports)
            ;; Emacs >= 32: eglot's obsolete `eglot-code-actions' shim
            ;; drops the action kind when BEG is nil, popping up a menu
            ;; of all actions on every save.
            (refactor-organize-imports (point-min) (point-max))
          ;; Emacs 31 and older.
          (eglot-code-actions (point-min) (point-max) "source.organizeImports" t))
      ;; Quietly skip when there is nothing to organize.
      (error nil))))
(autoload 'dape-breakpoint-toggle "dape" "" t)
(add-hook 'prog-mode-hook 'subword-mode)
(with-eval-after-load 'copilot
  (define-key copilot-completion-map (kbd "C-p") 'copilot-previous-completion)
  (define-key copilot-completion-map (kbd "C-n") 'copilot-next-completion)
  (define-key copilot-completion-map (kbd "C-o") 'copilot-accept-completion))

(defun vmacs-lsp-hook()
  ;; (copilot-mode)
  (which-function-mode)
  (when (eglot-managed-p)
    (eldoc-mode)
    (hs-minor-mode 1)
    ;; The depth of -10 places this before eglot's willSave notification,
    ;; so that that notification reports the actual contents that will be saved.
    (add-hook 'before-save-hook #'vmacs-eglot-organize-imports -9 t)
    (add-hook 'before-save-hook #'eglot-format-buffer -10 t)
    (local-set-key (kbd "C-c C-c") 'dape-breakpoint-toggle)
    (local-set-key (kbd "C-c C-e") 'dape-eval)
    (local-set-key (kbd "C-c C-f") 'dape-continue)
    ;; (local-set-key (kbd "C-<return>") (cape-capf-interactive #'copilot-complete))
    (defvar-keymap eglot-g-map
      :parent helixel-goto-map
      "=" #'eglot-format
      "R" #'eglot-rename
      "x" #'xref-find-references
      "a" #'xref-find-apropos
      "c" #'eglot-find-declaration
      "i" #'eglot-find-implementation
      "D" #'eglot-find-typeDefinition
      "n" #'flymake-goto-next-error
      "p" #'flymake-goto-prev-error
      "l" #'flymake-show-project-diagnostics
      "S" #'eglot-reconnect
      "h" #'eglot-code-actions)
    (helixel-define-key 'normal (kbd "=") #'eglot-format major-mode)
    (helixel-define-key 'normal "g" eglot-g-map major-mode)
    )

  ;; (add-hook 'completion-at-point-functions 'codeium-completion-at-point -10 t)
  ;; (add-hook 'completion-at-point-functions
  ;;            (cape-capf-super #'eglot-completion-at-point #'codeium-completion-at-point   ) -100 t )
  )
(add-hook 'eglot-managed-mode-hook #'vmacs-lsp-hook)

(dolist (mod '(python-mode-hook c++-mode-hook go-ts-mode-hook rust-ts-mode-hook c-mode-hook vue-mode-hook typescript-ts-mode-hook ))
  (add-hook mod #'eglot-ensure))


(with-eval-after-load 'xref
  (setq xref-search-program 'ripgrep)     ;project-find-regexp
  (when (functionp 'xref-show-definitions-completing-read)
    (setq xref-show-definitions-function #'xref-show-definitions-completing-read)
    (setq xref-show-xrefs-function #'xref-show-definitions-completing-read)))




(provide 'conf-lsp)
