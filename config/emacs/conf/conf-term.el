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

  ;; Herdrel cuts an overlong cell from its right, which drops the most
  ;; specific part of a path.  Shorten here first so the tail survives, and
  ;; leave padding to Herdrel: cells padded here would not match a column
  ;; that Herdrel shrinks below its declared width.
  (defun my-herdrel-last-columns (text columns)
    "Return at most COLUMNS display columns from the end of TEXT."
    (let ((chars (reverse (string-to-list text)))
          (used 0)
          (out nil))
      (while (and chars (<= (+ used (char-width (car chars))) columns))
        (setq used (+ used (char-width (car chars))))
        (push (car chars) out)
        (setq chars (cdr chars)))
      (apply #'string out)))
  (defun my-herdrel-tail (width)
    "Return a formatter that keeps the end of a value within WIDTH.
WIDTH counts display columns, not characters, so wide CJK titles and
ASCII paths both fit.  Cells are not padded here: Herdrel pads every
column but the last, and its own truncation then never fires."
    (lambda (text)
      (let ((text (or text ""))
            (keep (- width (string-width "…"))))
        (if (<= (string-width text) width)
            text
          (concat "…" (my-herdrel-last-columns text keep))))))
  (setq herdrel-agents-columns
        `((pin  1) status  program
          name (group  10)
          address status-duration
          (cwd   28 28 ,(my-herdrel-tail 28))
          title))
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
