;;; conf-term.el  -*- lexical-binding: t; -*-

;;; Code:

;; (package-vc-install '(ghostel :url "https://github.com/dakra/ghostel.git" :branch "main"))
;; (package-vc-install '(herdrel :url "https://github.com/ChyuWei/herdrel.git" :branch "main"))

(setq-default term-prompt-regexp "^[^#$%>\n]*[#$%>] *") ;默认 regex 相当于没定义，term-bol 无法正常中转到开头处
(setq ghostel-enable-osc52 t)
(setq ghostel-ignore-cursor-change t)
(setq ghostel-copy-mode-auto-load-scrollback t)

(with-eval-after-load 'ghostel
  (define-key  ghostel-mode-map (kbd "C-s-v") #'ghostel-yank)
  (define-key  ghostel-mode-map (kbd "C-c C-f") #'ghostel-char-mode)
  (with-eval-after-load 'herdrel
    (helixel-define-key 'insert (kbd "C-t") herdrel-command-map 'ghostel-mode)
    (helixel-define-key 'normal (kbd "C-t") herdrel-command-map 'ghostel-mode))

  (define-key  ghostel-mode-map (kbd "C-s-<return>") #'ghostel-char-mode)
  (define-key  ghostel-char-mode-map (kbd "C-s-<return>") #'ghostel-semi-char-mode)
  (helixel-define-key 'insert (kbd "C-s-v") #'ghostel-yank 'ghostel-mode)
  (helixel-define-key 'normal (kbd "C-s-v") #'ghostel-yank 'ghostel-mode)
  ;; (add-hook 'helixel-normal-state-hook 'vmacs-ghostel-enable-copy)
  ;; (add-hook 'helixel-insert-state-hook 'vmacs-ghostel-disable-copy)
  ;; (add-hook 'ghostel-mode-hook #'helixel-ghostel-mode)
  )


(when (require 'herdrel nil t)
  (setopt herdrel-machine-tramp-alist
          '(("apmprod" . "/ssh:apmprod:")
            ("ljmacjxf"    . "/ssh:@ljmacjxf:")))
  (setq herdrel-agents-columns
        '((pin . 2) (status . 2) (program . 5 )
          (name . 10) (group . 10)
          (address . 12) (status-duration . 4)   (title . 40) cwd))
  (setopt herdrel-vt-osc52-agents '("fx"))
  (setq herdrel-agent-command "fx")
  (setq herdrel-rpc-log-size 0)
  (setq herdrel-kill-buffer-on-exit t)
  (setq herdrel-vt-buffer-name-format "*%s*")
  (setq herdrel-vt-buffer-name-fields '(name program  cwd-name ))
  (herdrel-notify-mode 1)
  (keymap-global-set "C-c a" herdrel-command-map)
  (define-key  herdrel-command-map (kbd "c") #'herdrel-project-run)
  (define-key  herdrel-command-map (kbd "a") #'herdrel-project-run-agent))
(provide 'conf-term)

;; Local Variables:
;; coding: utf-8
;; End:

;;; conf-term.el ends here.
