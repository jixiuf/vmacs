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
  (setq emagent-default-agent "fx")
  (add-to-list 'emagent-agents
               '("rpi" :command ("rpi" "--acp" "--bypass")
                 :environment ()))
  ;; fx: `fx acp' speaks ACP over stdio.  Add "--ask" to let emagent prompt
  ;; for permissions, or "--full-access" to skip fx's permission checks.
  (add-to-list 'emagent-agents
               '("fx" :command ("fx" "acp")
                 :environment ()))
  ;; fx reads its provider key from the environment
  ;; (providers.NAME.auth.env in ~/.fx/settings.json), and a daemon or GUI
  ;; Emacs does not inherit the key that a shell function exports, so fx
  ;; answers `initialize' with -32600 "authentication is unavailable".
  ;; Read it from ~/.authinfo.gpg for the agent process only.
  (defcustom conf-ai-fx-auth-host "api.deepseek.com"
    "Authinfo host that holds the API key for fx's provider."
    :type 'string
    :group 'emagent)

  (defun conf-ai--fx-api-key ()
    "Return the API key of fx's provider from the auth source, or nil."
    (require 'auth-source)
    (when-let* ((entry (car (auth-source-search :host conf-ai-fx-auth-host
                                                :max 1
                                                :require '(:secret))))
                (secret (plist-get entry :secret)))
      (if (functionp secret) (funcall secret) secret)))

  (defun conf-ai--connect-fx-with-key (connect name directory)
    "Call CONNECT for NAME in DIRECTORY, giving fx its API key in the env."
    (let* ((key (and (equal name "fx")
                     (not (getenv "DEEPSEEK_API_KEY"))
                     (conf-ai--fx-api-key)))
           (process-environment
            (if key
                (cons (concat "DEEPSEEK_API_KEY=" key) process-environment)
              process-environment)))
      (funcall connect name directory)))

  (when (fboundp 'emagent--connect)
    (advice-add 'emagent--connect :around #'conf-ai--connect-fx-with-key)))


(provide 'conf-ai)

;; Local Variables:
;; coding: utf-8
;; End:

;;; conf-ai.el ends here.
