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
  (setq emagent-placeholder nil)
  (setq emagent-default-agent "rpi agent")
  (add-to-list 'emagent-agents
               '("rpi agent" :command ("rpi" "--acp" "--bypass")
                 :environment ())))


(provide 'conf-ai)

;; Local Variables:
;; coding: utf-8
;; End:

;;; conf-ai.el ends here.
