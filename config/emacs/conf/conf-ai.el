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
    (require 'emagent-herdr)
  (emagent-herdr-mode 1)
  (with-eval-after-load 'helixel
    (define-key helixel-goto-map "a" emagent-command-map))
  ;; C-x p a opens the project chat; C-x p p offers "Agent".
  (emagent-project-mode 1)
  (setq emagent-placeholder nil)
  ;; (setq emagent-default-agent "Goose")
  (setq emagent-default-agent "fx")
  ;; (setq emagent-default-agent "rpi")
  (setq emagent-permission-policy 'allow)
  ;; (add-to-list 'emagent-agents
  ;;              '("rpi" :command ("rpi" "--acp" "--bypass")
  ;;                :environment ()))
  ;; fx: `fx acp' speaks ACP over stdio.  Add "--ask" to let emagent prompt
  ;; for permissions, or "--full-access" to skip fx's permission checks.
  (add-to-list 'emagent-agents
               '("fx" :command ("fx" "acp")
                 :environment ()))
  ;; goose: local fork with the session leader and attach TUI.  Kept out
  ;; of the default registry because upstream Goose has neither flag yet.
  (let* ((goose-bin "/usr/local/bin/goose")
         (goose-entry (list "Goose"
                            :command (list goose-bin "acp" "--leader")
                            :resume-command (list goose-bin "session" "--resume"
                                                  "--attach" "--session-id")))
         (goose (assoc "Goose" emagent-agents)))
    (if goose
        (setcdr goose (cdr goose-entry))
      (push goose-entry emagent-agents))))

(provide 'conf-ai)

;; Local Variables:
;; coding: utf-8
;; End:

;;; conf-ai.el ends here.
