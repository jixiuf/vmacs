;;; conf-term.el  -*- lexical-binding: t; -*-

;;; Code:

;; (package-vc-install '(ghostel :url "https://github.com/dakra/ghostel.git" :branch "main"))
;; (package-vc-install '(herdrel :url "https://github.com/ChyuWei/herdrel.git" :branch "main"))
;;
(when (require 'herdrel nil t)
  (keymap-global-set "C-c a" herdrel-command-map))

(setq-default term-prompt-regexp "^[^#$%>\n]*[#$%>] *") ;默认 regex 相当于没定义，term-bol 无法正常中转到开头处
(setq ghostel-enable-osc52 t)
(setq ghostel-ignore-cursor-change t)
(setq ghostel-copy-mode-auto-load-scrollback t)

(with-eval-after-load 'ghostel
  (define-key  ghostel-mode-map (kbd "C-s-v") #'ghostel-yank)
  (define-key  ghostel-mode-map (kbd "C-c C-f") #'ghostel-char-mode)
  (helixel-define-key 'insert (kbd "C-t") #'herdrel-run 'ghostel-mode)
  (helixel-define-key 'normal (kbd "C-t") #'herdrel-run 'ghostel-mode)

  (define-key  ghostel-mode-map (kbd "C-s-<return>") #'ghostel-char-mode)
  (define-key  ghostel-char-mode-map (kbd "C-s-<return>") #'ghostel-semi-char-mode)
  (helixel-define-key 'insert (kbd "C-s-v") #'ghostel-yank 'ghostel-mode)
  (helixel-define-key 'normal (kbd "C-s-v") #'ghostel-yank 'ghostel-mode)
  ;; (add-hook 'helixel-normal-state-hook 'vmacs-ghostel-enable-copy)
  ;; (add-hook 'helixel-insert-state-hook 'vmacs-ghostel-disable-copy)
  (add-hook 'ghostel-mode-hook #'helixel-ghostel-mode))

(provide 'conf-term)

;; Local Variables:
;; coding: utf-8
;; End:

;;; conf-term.el ends here.
