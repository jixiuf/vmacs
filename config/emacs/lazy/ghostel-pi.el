;;; ghostel-pi.el --- Run the coding agent of a project in Herdr Core -*- lexical-binding: t; -*-

;;; Commentary:

;; Every project used to get a tmux window through `ghostel-tmux', shown in
;; Emacs, so the agents outlived Emacs.  Herdr Core does the same without
;; tmux: a Core terminal keeps its PTY, its program and its working directory
;; while Emacs is gone, and `herdrel' attaches a buffer to it again later.
;;
;; `herdrel-project-toggle-agent' (conf-term.el) is that toggle now: it finds
;; the live Core terminal of the current project - the terminal started in
;; the project root, which Core groups under the project's name - shows it,
;; attaches it, or starts `vmacs-herdrel-agent-command' in it.  `C-s-s' is
;; bound to it, and `ghostel-pi-project-toggle-chat' below keeps the old name
;; so an old keybinding still lands on the new command.

;;; Code:

(require 'conf-term)

;;;###autoload
(defun ghostel-pi-project-toggle-chat ()
  "Toggle the agent of the current project.
The old tmux window per project was `ghostel-pi''s; the project's Core
terminal is what `herdrel-project-toggle-agent' shows, attaches or starts."
  (interactive)
  (herdrel-project-toggle-agent))

(provide 'ghostel-pi)
;;; ghostel-pi.el ends here
