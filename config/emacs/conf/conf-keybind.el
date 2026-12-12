;;; -*- lexical-binding: t; -*-
(setq widen-automatically nil)         ;for goto-line

 ;; (when (file-directory-p "~/repos/ghostel/")
 ;;   (add-to-list 'load-path "~/repos/ghostel/"))
(autoload 'ghostel "ghostel" "" t)
(autoload 'ghostel-other "ghostel" "" t)
(autoload 'ghostel-latest "conf-term" "" t)
(autoload 'ghostel-bury-buffer "conf-term" "" t)
(declare-function herdrel-run "herdrel-ui" (&optional machine))
(declare-function herdrel-attach "herdrel-ui" (address &optional resumed))
;; Every terminal is a Herdr Core terminal now (see conf-term.el): a plain
;; `ghostel' buffer is a local PTY that dies with Emacs, and
;; `ghostel-other'/`ghostel-new' only made more of them.
(global-set-key (kbd "C-s-<return>") #'herdrel-run)
(global-set-key (kbd "C-s-M-<return>") #'herdrel-attach)
(global-set-key (kbd "C-s-M-d") #'ghostel-latest)
(global-set-key (kbd "C-s-M-o") #'ghostel-latest)
(global-set-key (kbd "C-s-M-t") #'herdrel-run) ;xremapC-t ->
(global-set-key (kbd "C-s-M-w") #'ghostel-bury-buffer)


;; (global-set-key (kbd "C-c s") #'save-all)
(global-set-key (kbd "M-s s") #'save-all)


(with-eval-after-load 'smerge-mode  (define-key goto-map "v" smerge-basic-map))
(autoload #'viper-ex  "viper" t)

;; (global-set-key (kbd "C-c n") #'xref-go-back)
;; (with-eval-after-load 'xref
;;   ;; for clean up second-selection set by vmacs-meow-grab-set-mark
;;   (add-hook 'xref-after-jump-hook #'meow--cancel-second-selection))
;; (vmacs-leader "," #'pop-global-mark)
;; (advice-add 'pop-global-mark :before #'deactivate-mark)

(setq shell-command-buffer-name "*Messages*")
(setq shell-command-default-error-buffer "*Messages*")
(setq shell-command-dont-erase-buffer nil)
(global-set-key (kbd "C-1")   (lambda()
                                (interactive)
                                (let ((shell-file-name "zsh")
                                      (shell-command-switch "-ic"))
                                  (cond
                                   ((eq major-mode 'dired-mode)
                                    (call-interactively 'dired-do-shell-command))
                                   (t
                                    (if current-prefix-arg
                                        (if (equal current-prefix-arg '(16))
                                            (emamux:send-command)
                                          (setq current-prefix-arg nil)
                                          (emamux:send-command))
                                      (if (region-active-p)
                                          (shell-command-on-region (region-beginning) (region-end)
                                                                   (read-shell-command "Shell command on region: ")
                                                                   t t)
                                        (call-interactively 'shell-command))))))))



  (autoload 'minibuffer-keyboard-quit "delsel" "" t nil)
(defun vmacs-bury-boring-windows ()
  (when (active-minibuffer-window)
    (select-window (active-minibuffer-window))
    (minibuffer-keyboard-quit))
  (bury-boring-windows))

(advice-add 'keyboard-quit :before #'vmacs-bury-boring-windows)

;; (global-set-key (kbd "C-;") #'vmacs-meow-iedit)
(global-set-key (kbd "C-;") #'query-replace-iedit-mode)
;; (global-set-key (kbd "C-;") #'vmacs-repeat)




;; (global-set-key  (kbd "s-a") 'evil-mark-whole-buffer) ;mac Cmd+a
;; (global-set-key  (kbd "s-t") 'shell-toggle-cd) ;mac Cmd+a
;; (global-set-key  (kbd "s-s") 'evil-write-all)
(global-set-key  (kbd "s-z") 'undo)
(global-set-key  (kbd "C-\\") 'hippie-expand)
(global-set-key  (kbd "s-1") 'delete-other-windows)
(global-set-key  (kbd "s-C-1") 'delete-other-windows) ;hyper-1
(global-set-key  (kbd "s-C-2") 'vmacs-split-window-vertically) ;hyper-2
(global-set-key  (kbd "s-2") 'vmacs-split-window-vertically)
(global-set-key  (kbd "s-C-3") 'vmacs-split-window-horizontally) ;hyper-2
(global-set-key  (kbd "s-3") 'vmacs-split-window-horizontally)
(with-eval-after-load 'cus-edit (define-key custom-mode-map "n" nil))
(global-set-key (kbd "s-C-i")  'project-find-file)
(global-set-key (kbd "s-i")  'project-find-file)
(global-set-key (kbd "C-c i")  'project-or-external-find-file)
(global-set-key (kbd "s-I")  'project-or-external-find-file)
(global-set-key [S-insert] 'mouse-yank-primary)

;; (global-set-key  (kbd "s-C-u") 'vmacs-prev-buffer)
;; (global-set-key  (kbd "s-u") 'vmacs-prev-buffer)
(global-set-key  (kbd "s-C-u") 'vmacs-undo-kill-buffer)
(global-set-key  (kbd "C-c u") 'vmacs-undo-kill-buffer)
(global-set-key  (kbd "C-c wm") 'gnus)

(global-set-key (kbd "C-x k") 'kill-current-buffer)
(global-set-key (kbd "s-w") 'vmacs-kill-buffer-dwim)
(global-set-key (kbd "C-x K") 'vmacs-kill-buffer-dwim)
(global-set-key (kbd "C-c C-v") 'save-buffers-kill-emacs)
(global-set-key (kbd "s-C-w") 'vmacs-kill-buffer-dwim)
(global-set-key (kbd "M-o") 'toggle-camelize)
(setq golden-ratio-scroll-highlight-flag nil)
(autoload 'golden-ratio-scroll-screen-up "golden-ratio-scroll-screen" "" t)
(autoload 'golden-ratio-scroll-screen-down "golden-ratio-scroll-screen" "" t)
(global-set-key [remap scroll-up-command] 'golden-ratio-scroll-screen-up) ;C-v
;; (global-set-key "\C-u" 'gold-ratio-scroll-screen-up)
(global-set-key [remap scroll-down-command] 'golden-ratio-scroll-screen-down) ;M-v
;; (global-set-key  (kbd "C-2") 'meow-set-mark)
(global-set-key  (kbd "C-2") 'set-mark-command)
;; (global-set-key  (kbd "C-3") 'rectangle-mark-mode)
;; (global-set-key  (kbd "C-4") 'vmacs-meow-grab)
(global-set-key  (kbd "C-M-d") 'backward-kill-sexp)
(global-set-key (kbd "C-c C-k") 'compile-dwim-compile)
(global-set-key (kbd "C-s-r") 'compile-dwim-run)
(global-set-key  (kbd "s-r") 'compile-dwim-run)
(global-set-key (kbd "C-c C-r") 'compile-dwim-run)
(global-set-key (kbd "C-c r") 'compile-dwim-run) ;space r
;; (global-set-key  (kbd "M-,") 'scroll-other-window-down)
;; (global-set-key  (kbd "M-.") 'scroll-other-window)
(global-set-key  (kbd "M-w") 'vmacs-kill-ring-save)
(global-set-key  (kbd "C-d") 'vmacs-delete-char)


(global-set-key (kbd "C-c t") 'org-agenda)   ;列出 todo list 等
(global-set-key (kbd "C-c b") 'mode-line-other-buffer)
(global-set-key  (kbd "C-c f g") #'vmacs-ai)
(autoload 'herdrel-project-switch "herdrel-extras" "" t)
(autoload 'herdrel-project-run "herdrel-extras" "" t)
(declare-function herdrel-project-toggle-agent "conf-term" ())
;; The agent window of the current project, in Herdr Core now.
(global-set-key (kbd "C-s-s") #'herdrel-project-toggle-agent) ;

(keymap-global-set  "C-c f m" (vmacs-defun switch-to-message
                      (if (equal (buffer-name) "*Messages*")
                          (switch-to-buffer (other-buffer))
                        (switch-to-buffer "*Messages*")
                        (display-line-numbers-mode -1)
                        (setq truncate-lines nil)
                        (goto-char (point-max)))))


(global-set-key (kbd "C-x C-u") #'vundo)
(keymap-global-set  "C-c l" 'ibuffer)
(keymap-global-set "C-c j" 'dired-jump)
(keymap-global-set  "C-c k" 'dired-jump)
(keymap-global-set  "C-c $" 'toggle-truncate-lines)
(keymap-global-set  "C-c w l" #'git-link)
(keymap-global-set "C-c p" 'list-packages)
(defun hel-make-C-i-and-C-m-available ()
  "Make Emacs distinguish `TAB' from `C-i' and `RET' from `C-m'."
  (when (display-graphic-p) ;; do translation only in gui
    ;; (keymap-set input-decode-map "C-m" [C-m])
    (keymap-set input-decode-map "C-i" [C-i])))
;; (single-key-description 'C-i)
;; (key-valid-p "<C-i>")
;; (key-valid-p "C-<i>")

(hel-make-C-i-and-C-m-available)

;; For daemon mode
(add-hook 'after-make-frame-functions
          (defun hel--after-make-frame-hook (frame)
            (with-selected-frame frame
              (hel-make-C-i-and-C-m-available))))


(defun vmacs-tui(&optional f)
  ;; https://github.com/benjaminor/kkp for kitty keyboard protocol
  ;; 支持terminal下使用ctrl-;的协议， alacritty/kitty等支持
  (xterm-mouse-mode 1)
  ;; tmux 下用esc 有延迟，xremap 将esc 映射为f12 
  (define-key key-translation-map (kbd "<f12>") (kbd "<escape>"))
  (setq mouse-wheel-scroll-amount
        '(10 ((shift) . hscroll)
             ((meta) . nil)
             ((control meta) . global-text-scale)
             ((control) . text-scale)))
  
  (require 'clipetty)
  (global-clipetty-mode))
(add-hook 'tty-setup-hook #'vmacs-tui)

(provide 'conf-keybind)

;; Local Variables:
;; coding: utf-8
;; End:

;;; conf-iterm2.el ends here.
