;;; conf-term.el  -*- lexical-binding: t; -*-

;;; Code:

;; (package-vc-install '(ghostel :url "https://github.com/dakra/ghostel.git" :branch "main"))
;; (package-vc-install '(herdrel :url "https://github.com/ChyuWei/herdrel.git" :branch "main"))

(setq-default term-prompt-regexp "^[^#$%>\n]*[#$%>] *") ;默认 regex 相当于没定义，term-bol 无法正常中转到开头处
(setq ghostel-enable-osc52 t)
(setq ghostel-ignore-cursor-change t)
(setq ghostel-copy-mode-auto-load-scrollback t)

(defun ghostel-send-esc()
  (interactive)
  (ghostel--send-encoded "escape" ""))

(with-eval-after-load 'ghostel
  (define-key  ghostel-mode-map (kbd "C-s-v") #'ghostel-yank)
  (define-key  ghostel-mode-map (kbd "C-c C-f") #'ghostel-char-mode)
  (define-key  ghostel-mode-map (kbd "<f17>") #'ghostel-send-esc)
  (define-key  ghostel-mode-map (kbd "<Launch8>") #'ghostel-send-esc)
  (with-eval-after-load 'herdrel
    (helixel-define-key 'insert (kbd "C-t") herdrel-command-map 'ghostel-mode)
    (helixel-define-key 'normal (kbd "C-t") herdrel-command-map 'ghostel-mode))

  (define-key  ghostel-mode-map (kbd "C-s-<return>") #'ghostel-char-mode)
  (define-key  ghostel-char-mode-map (kbd "C-s-<return>") #'ghostel-semi-char-mode)
  (helixel-define-key 'insert (kbd "C-s-v") #'ghostel-yank 'ghostel-mode)
  (helixel-define-key 'normal (kbd "C-s-v") #'ghostel-yank 'ghostel-mode)
  ;; (add-hook 'helixel-normal-state-hook 'vmacs-ghostel-enable-copy)
  ;; (add-hook 'helixel-insert-state-hook 'vmacs-ghostel-disable-copy)
  (add-hook 'ghostel-mode-hook #'helixel-ghostel-mode)
  )


(defun my-herdrel-tail (width)
  "Return a formatter keeping the WIDTH-column tail of a path.
Truncation goes right-to-left: leading segments are dropped and a
leading \"…\" is prepended, so the most specific segment survives."
  (lambda (str)
    (let* ((total (string-width str))
           (ell "…")
           (room (- width (string-width ell))))
      (if (<= total width)
          str
        (concat ell (truncate-string-to-width str total (- total room)))))))

(defun my-mobile-labels (_action _address labels)
  (when-let* ((group (plist-get labels :herdrel.group)))
    (setq labels (plist-put labels :herdr.space group)))
  (when-let* ((name (plist-get labels :herdrel.name)))
    (setq labels (plist-put labels :herdr.tab name)))
  ;; (setq labels (plist-put labels :where "space / 1"))
  labels)

(setq herdrel-label-filter-function #'my-mobile-labels)

(when (require 'herdrel nil t)
  (setq herdrel-agents-default-sort 'group)
  (setopt herdrel-machine-tramp-alist
          `(("apmprod" . ,(concat "/" tramp-default-method ":apmprod:"))
            ("ljmacjxf"    . ,(concat "/" tramp-default-method ":ljmacjxf:"))))

  (setq herdrel-agents-columns
        `((pin  1) status  program
          name (group  10)
          address status-duration
          title
          (cwd    30 30 ,(my-herdrel-tail 30))))
  (setq herdrel-switch-columns herdrel-agents-columns)
  (setq herdrel-vt-attach-history 5000)

  (setopt herdrel-vt-osc52-agents '("goose" "fx" "codex"))
  (setq herdrel-agent-command  '("codex" "--no-daemon"))
  (setq herdrel-auto-reconnect t)
  (setq herdrel-rpc-log-size 0)
  (setq herdrel-kill-buffer-on-exit t)
  (setq herdrel-vt-buffer-name-format "*%s*")
  (setq herdrel-vt-buffer-name-fields '(program name  cwd-name address))
  (herdrel-notify-mode 1)
  (keymap-global-set "C-c a" herdrel-command-map)
  (keymap-global-set "C-c p" #'herdrel-project-list)
  (keymap-global-set "C-c <tab>" #'herdrel-list)
  (keymap-set herdrel-command-map "b" #'herdrel-project-switch)
  (keymap-set herdrel-command-map "C-i" #'herdrel-list)
  (keymap-set herdrel-command-map "<tab>" #'herdrel-list)
  (keymap-set herdrel-agents-mode-map "o" #'herdrel-chat-open)
  (keymap-set herdrel-agents-mode-map "v" #'herdrel-observe)
  (require 'lazy-herdrel)
  (herdrel--install-keys)
  )
(provide 'conf-term)

;; Local Variables:
;; coding: utf-8
;; End:

;;; conf-term.el ends here.
