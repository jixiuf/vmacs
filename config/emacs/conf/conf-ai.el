;;; -*- lexical-binding: t; -*-
;; npm install -g @earendil-works/pi-coding-agent
;; (package-vc-install '(pi :url "https://github.com/ananthakumaran/pi.el.git" :branch "master"))
;; eca-start.sh
;; (when (file-exists-p (expand-file-name "~/.emacs.d/eca/eca"))
;;   (setq eca-custom-command '("/usr/local/bin/eca-start.sh")))

;; (with-eval-after-load 'pi
;;   (keymap-set pi-chat-mode-map "C-c C-r" #'pi-resume)
;;   )
;; https://github.com/hsaliak/emagent.git  
(add-to-list 'load-path "~/vmacs/config/emacs/elpa/emagent/emagent-acp-client")
(add-to-list 'load-path "~/vmacs/config/emacs/elpa/emagent/emagent")
(when (require 'emagent nil t)
  (keymap-global-set "C-c a" emagent-command-map)
  (with-eval-after-load 'helixel
    (define-key helixel-goto-map "a" emagent-command-map))
  ;; C-x p a opens the project chat; C-x p p offers "Agent".
  (emagent-project-mode 1)
  (setq emagent-default-agent "rpi agent")
  (add-to-list 'emagent-agents
               '("rpi agent" :command ("rpi" "--acp" "--bypass")
                 :environment ())))



(require 'gptel)
(setq gptel-default-mode 'org-mode)
(setq gptel-display-buffer-action  '(pop-to-buffer-same-window))
(add-hook 'gptel-post-response-functions 'gptel-end-of-response)
(keymap-set gptel-mode-map "C-c C-c" #'vmacs-gptel-send)
(keymap-set gptel-mode-map "C-c C-v" #'gptel-menu)
(keymap-set gptel-mode-map "C-c C-d" #'vmacs-gptel-prompt)
(keymap-set gptel-mode-map "C-c C-f" #'gptel-add-file)
(keymap-set gptel-mode-map "C-c C-b" #'gptel-add)
(keymap-set gptel-mode-map "C-c C-k" #'gptel-context-remove-all)
(with-eval-after-load 'dired
  (keymap-set dired-mode-map "a" #'gptel-add))

(defun vmacs-gptel-send(&optional arg)
  (interactive)
  (gptel--restore-state)
  (gptel-send arg))

(defun vmacs-gptel-prompt(&optional arg)
  (interactive)
  (let* ((keys (mapcar #'car gptel-directives))
         (select (completing-read "Select directive key: " keys)))
    (when select
      (when-let* ((val (alist-get (intern select) gptel-directives)))
        (setq select val))
      (setq-local gptel--system-message select)
      (when gptel-mode
        (gptel-org-set-properties (point-min))
        (when (gptel--get-buffer-bounds)
          (gptel-org--save-state))
        (vmacs-ai-after-chat-insertion-hook)
        ))))

(defun vmacs-ai-after-chat-insertion-hook (&optional beg end)
  (when gptel-mode
    (unless buffer-file-name
      (setq buffer-file-name
            (expand-file-name (format-time-string "%Y%m%d_%H%M%S.ai.txt" (current-time))
                              "~/Documents/jianguo/Daedalus/ai")))
    (write-file buffer-file-name)))

(add-hook 'gptel-post-response-functions #'vmacs-ai-after-chat-insertion-hook)

(provide 'conf-ai)

;; Local Variables:
;; coding: utf-8
;; End:

;;; conf-ai.el ends here.
