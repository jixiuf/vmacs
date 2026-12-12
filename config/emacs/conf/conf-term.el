;;; conf-term.el  -*- lexical-binding: t; -*-

;;; Code:

;; (package-vc-install '(ghostel :url "https://github.com/dakra/ghostel.git" :branch "main"))
;; (package-vc-install '(herdrel :url "https://github.com/ChyuWei/herdrel.git" :branch "main"))
;;
;; Terminals used to go through `ghostel-tmux' (a tmux control-mode
;; controller).  They now live in Herdr Core (`hc'): Core owns the PTY and
;; the program and keeps them running after Emacs quits, and `herdrel'
;; attaches one `ghostel-mode' buffer to one Core terminal over a single
;; framed `hc connect' pipe.  tmux is not involved any more: a tmux session
;; became a Core terminal, a tmux window became a Herdr group (the `herdrel'
;; Core document), and "detach" is killing the buffer, which ends the attach
;; stream and leaves the program running.
(when (require 'herdrel nil t)
  (keymap-global-set "C-c a" herdrel-command-map))



(setq-default term-prompt-regexp "^[^#$%>\n]*[#$%>] *") ;默认 regex 相当于没定义，term-bol 无法正常中转到开头处
(setq ghostel-enable-osc52 t)
(setq ghostel-ignore-cursor-change t)
(setq ghostel-copy-mode-auto-load-scrollback t)
(autoload 'herdrel-open-terminal "herdrel-session")
(autoload 'herdrel-create-terminal "herdrel-session")
(autoload 'herdrel-send-text "herdrel-session")
(autoload 'herdrel-refresh-doc "herdrel-session")
(autoload 'herdrel-terminal-set-group "herdrel-session")
(autoload 'herdrel-switch "herdrel-ui")
(autoload 'herdrel-list "herdrel-ui")
(autoload 'herdrel-run "herdrel-ui")
(autoload 'herdrel-next "herdrel-ui")
(autoload 'herdrel-prev "herdrel-ui")
(autoload 'herdrel-project-switch "herdrel-extras")
(autoload 'herdrel-project-run "herdrel-extras")
(autoload 'herdrel-project-list "herdrel-extras")
(autoload 'herdrel-send-region "herdrel-extras")
(autoload 'herdrel-compose "herdrel-extras")
(declare-function herdrel-ensure-connected "herdrel-session")
(declare-function herdrel-state-terminal "herdrel-state")
(declare-function herdrel-state-terminals-list "herdrel-state")
(declare-function herdrel-terminal-cwd "herdrel-session")
(declare-function herdrel-terminal-status-word "herdrel-session")
(defvar herdrel--state)
(defvar herdrel--conn)
(defvar herdrel-vt--address)
(defvar herdrel-vt--channel)
(defvar herdrel-vt--conn)

(defcustom vmacs-herdrel-cd-retry-limit 40
  "How many times a pending `cd' waits for its shell to reach a prompt.
Each attempt comes `vmacs-herdrel-cd-retry-delay' after the previous one,
and only while the terminal is a shell in its main screen; a terminal that
stays busy gives up silently."
  :type 'integer
  :group 'herdrel)

(defcustom vmacs-herdrel-cd-retry-delay 0.5
  "Seconds between two attempts of a pending `cd'."
  :type 'number
  :group 'herdrel)

(defun ghostel-bury-buffer (arg)
  "Bury the whole ghostel tab group and land on the main group.
With a prefix arg, create a new Core shell instead of burying: a plain
`ghostel' buffer is a local PTY that dies with Emacs."
  (interactive "P")
  (if current-prefix-arg
      (call-interactively #'herdrel-run)
    (vmacs-bury-tab-group 'ghostel)))

;;; Auto cd for `ghostel-latest'

(defcustom vmacs-ghostel-latest-cd t
  "Non-nil means `ghostel-latest' cds its terminal to the calling directory.
The `cd' is sent only when the terminal's foreground program is a shell
sitting at an empty prompt, see `vmacs-ghostel-shell-programs': an agent
such as octet, or any other program, keeps its own directory."
  :type 'boolean
  :group 'herdrel)

(defcustom vmacs-ghostel-shell-programs
  '("sh" "bash" "zsh" "fish" "nu" "nushell" "dash" "ash" "ksh" "mksh"
    "pdksh" "oksh" "yash" "tcsh" "csh" "elvish" "xonsh" "osh" "oil" "ysh")
  "Program names that count as a shell for `vmacs-ghostel-latest-cd'.
The foreground program of a terminal is compared against these, so a
REPL, a pager or an agent is never sent a `cd'."
  :type '(repeat string)
  :group 'herdrel)

(defcustom vmacs-ghostel-empty-prompt-regexp
  "\\`[^[:cntrl:]]*[$%#>❯→λ❱»][ \u00a0]*\\'"
  "Regexp matching a terminal row that holds a prompt and nothing typed after it.
Consulted when the shell marks no OSC 133 prompt: a shell that Core starts
as the terminal's own program reports no prompt marks, only commands that
source a shell integration do."
  :type 'regexp
  :group 'herdrel)

(defun vmacs-ghostel--shell-p (program)
  "Return non-nil when PROGRAM names one of `vmacs-ghostel-shell-programs'."
  (and program
       (stringp program)
       (member (string-remove-prefix "-" (file-name-nondirectory program))
               vmacs-ghostel-shell-programs)))

(defun vmacs-herdrel--record ()
  "Return this buffer's Core terminal record, or nil when it has none.
A `ghostel-mode' buffer that `herdrel' did not attach, such as a plain
`ghostel' buffer, has no record: Core owns no PTY for it."
  (when (and (derived-mode-p 'ghostel-mode)
             (bound-and-true-p herdrel-vt--address)
             (bound-and-true-p herdrel--state))
    (herdrel-state-terminal herdrel--state herdrel-vt--address)))

(defun vmacs-herdrel--argv-program (argv)
  "Return the program of an argv vector, or nil."
  (and (vectorp argv) (> (length argv) 0) (aref argv 0)))

(defun vmacs-herdrel--pty-p (rec)
  "Return non-nil when Core gave terminal REC a PTY of its own.
A terminal started with a command line (`:line') runs that line through
`sh -c' without a PTY, and the `sh' Core names there is the wrapper, not
the program the user sees: such a terminal takes no `cd'."
  (let ((argv (plist-get rec :argv)))
    (not (and (vectorp argv)
              (> (length argv) 2)
              (equal (aref argv 0) "sh")
              (equal (aref argv 1) "-c")))))

(defun vmacs-herdrel--terminal-info ()
  "Return this terminal's plist as `vmacs-herdrel--terminal-state' builds it."
  (when-let* ((rec (vmacs-herdrel--record)))
    (let ((fg (plist-get rec :foreground))
          (argv (plist-get rec :argv)))
      (list :foreground (or (plist-get fg :name)
                            (vmacs-herdrel--argv-program (plist-get fg :argv)))
            :directory (herdrel-terminal-cwd rec)
            :shell (vmacs-herdrel--argv-program argv)
            :pty (vmacs-herdrel--pty-p rec)
            :status (herdrel-terminal-status-word rec)
            :live (equal (plist-get rec :state) "live")))))

(defun vmacs-herdrel--terminal-state ()
  "Return a plist describing this terminal's own and foreground program.
The keys are :foreground, what it runs now, :directory, its working
directory, :shell, the program the terminal itself runs, :pty, whether
Core gave it a PTY, :status, Core's OSC 7501 status word, and :live.
All of them come from Core's terminal record: a terminal on another
machine has no local pid to ask."
  (vmacs-herdrel--terminal-info))

(defun vmacs-ghostel--terminal-state ()
  "Return this terminal's state, see `vmacs-herdrel--terminal-state'."
  (vmacs-herdrel--terminal-state))

(defun vmacs-ghostel--prompt-p ()
  "Return non-nil when this terminal waits at a prompt with nothing typed.
A shell that sources Core's shell integration marks its command start with
OSC 133, which ghostel turns into `ghostel-input-start-point'; a row that
ends with `vmacs-ghostel-empty-prompt-regexp' stands in when it does not.
This reads the screen, not Core's report: the `cd' is sent through
`ghostel-send-string', which takes the same view of the terminal."
  (and ghostel--cursor-char-pos
       (or (eq ghostel--cursor-char-pos (ghostel-input-start-point))
           (let ((row (save-excursion
                        (goto-char ghostel--cursor-char-pos)
                        (buffer-substring-no-properties
                         (line-beginning-position) (line-end-position)))))
             (unless (string-empty-p (string-trim row))
               (and (string-match-p vmacs-ghostel-empty-prompt-regexp row) t))))))

(defun vmacs-herdrel--command-running-p (state)
  "Return non-nil when STATE says a command runs in the terminal.
Core's OSC 7501 status answers while an agent works.  A shell says
nothing there, and Core keeps reporting the program it started as the
shell even after another program takes the terminal over, so a shell
terminal is judged by its screen instead, as `ghostel' does for its own
PTY: a prompt row that belongs to the running output, a command between
OSC 133 marks, or input already typed."
  (or (equal (plist-get state :status) "working")
      (and (fboundp 'ghostel-command-running-p)
           (ghostel-command-running-p)
           t)
      (not (vmacs-ghostel--prompt-p))))

;;; A `cd' that waits for the prompt

(defvar-local vmacs-herdrel--pending-cd nil
  "A `cd' this terminal still owes, as a plist with :directory and :tries.
Set when the terminal cannot take the `cd' yet - Core has not attached it
here, or its shell is still starting or busy - and sent by
`vmacs-herdrel--cd-attempt-now' from a timer once it can.")

(defvar-local vmacs-herdrel--cd-timer nil
  "Timer of the pending `cd' of this terminal.")

(defun vmacs-herdrel--cd-on-detach (buffer _reason)
  "Drop the `cd' BUFFER owes once its attach stream ends.
The terminal is not in this Emacs after that, and the directory it owed
would become a `cd' nobody asked for the next time it is shown."
  (vmacs-herdrel-cd-cancel buffer))

(add-hook 'herdrel-vt-close-hook #'vmacs-herdrel--cd-on-detach)

(defun vmacs-herdrel--live-buffer-p (buffer)
  "Return non-nil when BUFFER is a live terminal of the active Core session."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (and (derived-mode-p 'ghostel-mode)
              (bound-and-true-p herdrel-vt--channel)
              (eq (bound-and-true-p herdrel-vt--conn) herdrel--conn)))))

(defun vmacs-herdrel--cd-attempt-now (buffer directory)
  "Send `cd DIRECTORY' to terminal BUFFER now when it can take one.
Return non-nil when sent.  A terminal whose program is not a shell takes
none: an agent keeps its own directory."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and ghostel--term (not (ghostel-alt-screen-p)))
        (let* ((state (vmacs-herdrel--terminal-state))
               (foreground (plist-get state :foreground))
               (here (plist-get state :directory)))
          (cond
           ((and here (file-equal-p here directory)) t) ;already there
           ((and (vmacs-ghostel--shell-p (or (plist-get state :shell) foreground))
                 (not (vmacs-herdrel--command-running-p state))
                 (vmacs-ghostel--prompt-p))
            (when (memq ghostel--input-mode '(copy emacs))
              (ghostel-readonly-exit))
            (ghostel-send-string
             (concat "cd " (shell-quote-argument (file-local-name directory))))
            (ghostel-send-key "return")
            t)
           ((not (plist-get state :pty))
            (message "Herdrel: %s runs a command line, not a shell"
                     (buffer-name))
            t)
           ((not (vmacs-ghostel--shell-p
                  (or (plist-get state :shell) foreground)))
            (message "Herdrel: %s runs %s, not a shell"
                     (buffer-name) (or foreground "another program"))
            t)))))))

(defun vmacs-herdrel-cd-cancel (buffer)
  "Forget the `cd' terminal BUFFER still owes, if any."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (timerp vmacs-herdrel--cd-timer)
        (cancel-timer vmacs-herdrel--cd-timer))
      (setq vmacs-herdrel--cd-timer nil
            vmacs-herdrel--pending-cd nil))))

(defun vmacs-herdrel--cd-tick (buffer)
  "Make one attempt at the `cd' BUFFER owes, then stop or wait again."
  (setq vmacs-herdrel--cd-timer nil)
  (when (and (buffer-live-p buffer) vmacs-herdrel--pending-cd)
    (let* ((pending vmacs-herdrel--pending-cd)
           (directory (plist-get pending :directory))
           (tries (1+ (or (plist-get pending :tries) 0))))
      (if (or (vmacs-herdrel--cd-attempt-now buffer directory)
              (>= tries vmacs-herdrel-cd-retry-limit)
              (not (vmacs-herdrel--live-buffer-p buffer)))
          (setq vmacs-herdrel--pending-cd nil)
        (setf (plist-get pending :tries) tries
              vmacs-herdrel--pending-cd pending)
        (setq vmacs-herdrel--cd-timer
              (run-at-time vmacs-herdrel-cd-retry-delay nil
                           #'vmacs-herdrel--cd-tick buffer))))))

(defun vmacs-herdrel--cd-schedule (buffer directory)
  "Send DIRECTORY to terminal BUFFER, waiting for it when it cannot take it.
An attached promptable shell takes the `cd' at once; otherwise - the
terminal is not in this Emacs yet, or its shell is still starting - the
`cd' waits for the next prompt, see `vmacs-herdrel--pending-cd'."
  (if (and (vmacs-herdrel--live-buffer-p buffer)
           (vmacs-herdrel--cd-attempt-now buffer directory))
      (vmacs-herdrel-cd-cancel buffer)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (setq vmacs-herdrel--pending-cd
              (list :directory directory :tries 0))
        (unless (timerp vmacs-herdrel--cd-timer)
          (setq vmacs-herdrel--cd-timer
                (run-at-time vmacs-herdrel-cd-retry-delay nil
                             #'vmacs-herdrel--cd-tick buffer)))))))

(defun vmacs-ghostel-cd (buffer directory)
  "Send a `cd' to DIRECTORY to terminal BUFFER, once it sits at a shell prompt.
Does nothing unless the terminal's foreground program is a shell from
`vmacs-ghostel-shell-programs', so an agent's or another program's
directory stays what it is.  A shell that is not promptable yet - still
starting, printing, or busy finishing a command - takes no `cd' now; it
takes it at the next prompt instead, see `vmacs-herdrel--cd-schedule'."
  (when (and vmacs-ghostel-latest-cd
             directory
             (not (file-remote-p directory))
             (buffer-live-p buffer))
    (vmacs-herdrel--cd-schedule buffer (expand-file-name directory))))

(defun vmacs-herdrel--shell-buffer-p (&optional buffer)
  "Return non-nil when BUFFER is a terminal whose own program is a shell.
The terminal keeps that program while a command from it runs, so the
buffer stays the shell terminal of its window even while it is busy."
  (with-current-buffer (or buffer (current-buffer))
    (when (and (derived-mode-p 'ghostel-mode) (vmacs-herdrel--record))
      (let ((state (vmacs-herdrel--terminal-state)))
        (or (vmacs-ghostel--shell-p (plist-get state :shell))
            (vmacs-ghostel--shell-p (plist-get state :foreground)))))))

(defun vmacs-ghostel--shell-buffer-p (&optional buffer)
  "Return non-nil when BUFFER is a shell terminal, see the herdrel version."
  (vmacs-herdrel--shell-buffer-p buffer))

(defun vmacs-herdrel--origin-directory ()
  "Return the directory the current buffer stands for, to `cd' elsewhere.
In a terminal that is where its program is, not the buffer's
`default-directory'."
  (if (vmacs-herdrel--record)
      (or (plist-get (vmacs-herdrel--terminal-state) :directory)
          default-directory)
    default-directory))

(defun vmacs-ghostel--origin-directory ()
  "Return the directory the current buffer stands for, see the herdrel version."
  (vmacs-herdrel--origin-directory))

;;; The `ghostel' tab group: which buffer belongs to it

(defun vmacs-ghostel--buffer-p (&optional buffer)
  "Return non-nil when BUFFER is a terminal of the group `ghostel'.
That is any `ghostel-mode' buffer: a Herdr Core terminal that `herdrel'
attached here, or a plain `ghostel' buffer's terminal.  The overview
buffers (`*herdrel-agents*', `*herdrel-machines*') are not terminals and
stay in the main group."
  (let ((buffer (or buffer (current-buffer))))
    (and (buffer-live-p buffer)
         (with-current-buffer buffer
           (derived-mode-p 'ghostel-mode)))))

(defun vmacs-herdrel-switch-session (session)
  "Attach a Core terminal, prompting for it when SESSION names none.
The old `vmacs-ghostel-switch-session' offered tmux sessions across
machines; Core has one list, and `herdrel-switch' prompts with the
terminals of every machine this Emacs reaches."
  (interactive (list nil))
  (if session
      (herdrel-open-terminal session)
    (call-interactively #'herdrel-switch)))

(defvar vmacs-ghostel-terminal-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "s") #'vmacs-herdrel-switch-session)
    (define-key map (kbd "n") #'herdrel-next)
    (define-key map (kbd "p") #'herdrel-prev)
    (define-key map (kbd "l") #'herdrel-list)
    (define-key map (kbd "d") #'ghostel-bury-buffer)
    map)
  "Terminal keys for `ghostel-mode', the jobs `ghostel-tmux-prefix-map' did.
`s' switches to another terminal (the old `C-t s'), `n'/`p' cycle through
live ones, `l' lists them all and `d' buries the group.")

(defcustom vmacs-ghostel-terminal-prefix "C-s-M-h"
  "Prefix key in `ghostel-mode' for `vmacs-ghostel-terminal-map'.
Set it to nil to keep the terminal's own keys untouched."
  :type '(choice (const :tag "No prefix" nil) string)
  :group 'herdrel)

;;; Commands `ghostel-tmux' provided, on Core terminals

(defun ghostel-latest ()
  "Switch to a terminal: the shell one that stands in a window already, or
the last one used, attaching it when no terminal is in Emacs.  With
`vmacs-ghostel-latest-cd', the terminal is first sent a `cd' to the
directory this command ran in, unless it holds a command, a full screen
program or typed input; a terminal that cannot take it yet - still
starting, or not attached here - takes it at its next prompt."
  (interactive)
  (let* ((directory (vmacs-herdrel--origin-directory))
         (shown (seq-filter (lambda (b)
                              (with-current-buffer b
                                (and (derived-mode-p 'ghostel-mode)
                                     (bound-and-true-p herdrel-vt--address)
                                     (bound-and-true-p herdrel-vt--channel))))
                            (buffer-list)))
         (target (or (seq-find #'vmacs-herdrel--shell-buffer-p shown)
                     (car shown)
                     (let ((live (and (herdrel-connected-p)
                                      (herdrel-state-terminals-list
                                       herdrel--state t))))
                       (when-let* ((rec (or (seq-find
                                             (lambda (rec)
                                               (vmacs-ghostel--shell-p
                                                (vmacs-herdrel--argv-program
                                                 (plist-get rec :argv))))
                                             live)
                                            (car live))))
                         (herdrel--live-buffer (plist-get rec :address)))))))
    (if target
        (progn
          (vmacs-ghostel-cd target directory)
          (pop-to-buffer target (append display-buffer--same-window-action
                                        '((category . comint)))))
      (let ((address (herdrel-read-terminal "Terminal: " t)))
        (vmacs-herdrel--attach-terminal address directory)))))

(defun vmacs-herdrel--attach-terminal (address directory)
  "Attach ADDRESS in the selected window and send DIRECTORY to it.
A terminal that is not promptable yet takes the `cd' at its next prompt.
DIRECTORY must be a local one: a remote machine's shell takes its own
paths, and a local path means nothing to it."
  (let ((buffer (herdrel-open-terminal
                 address
                 :display-action (append display-buffer--same-window-action
                                         '((category . comint))))))
    (vmacs-ghostel-cd buffer directory)
    buffer))

(defcustom vmacs-herdrel-agent-command nil
  "Command `herdrel-project-toggle-agent' starts a project's agent with.
It runs in the project root, in a new Core terminal grouped under the
project name.  Nil asks for the command instead of starting a shell."
  :type '(choice (const :tag "Ask" nil) string)
  :group 'herdrel)

(defun vmacs-herdrel--agent-project ()
  "Return the current project's root directory and name, or signal.
That is `project.el''s project of the buffer the command ran in."
  (let* ((proj (or (project-current t)
                   (user-error "Herdrel: not inside a `project.el' project")))
         (root (expand-file-name (project-root proj))))
    (cons root (replace-regexp-in-string
                "[^[:alnum:]_-]" "-" (project-name proj) t t))))

(defun vmacs-herdrel--agent-terminals (root)
  "Return the live Core terminals whose working directory is inside ROOT.
They are what the old tmux agent windows were: a terminal per project,
grouped under the project's name."
  (when (herdrel-connected-p)
    (seq-filter
     (lambda (rec)
       (let ((cwd (herdrel-terminal-cwd rec)))
         (and (not (herdrel-address-machine (plist-get rec :address)))
              (stringp cwd)
              (file-in-directory-p cwd root))))
     (herdrel-state-terminals-list herdrel--state t))))

(defun vmacs-herdrel--agent-pane ()
  "Return the buffer of the project's agent, the terminal of its group, or nil."
  (when-let* ((project (vmacs-herdrel--agent-project))
              (rec (car (vmacs-herdrel--agent-terminals (car project)))))
    (herdrel--live-buffer (plist-get rec :address))))

(defun herdrel-project-toggle-agent ()
  "Toggle the agent of the current project.
Every project keeps its agent in a Herdr Core terminal of its own,
grouped under the project name and started in the project root with
`vmacs-herdrel-agent-command'.  From a buffer of the ghostel tab group,
the group is buried whole.  From elsewhere, the project's agent is
switched to when it stands in a window already, attached when Core has
it, and started when it does not.  This replaces `ghostel-pi''s tmux
window per project."
  (interactive)
  (if (memq (vmacs-tab-line-buffer-group) '(ghostel))
      (vmacs-bury-tab-group 'ghostel)
    (let* ((project (vmacs-herdrel--agent-project))
           (root (car project))
           (name (cdr project))
           (terminal (car (vmacs-herdrel--agent-terminals root))))
      (cond
       ((null terminal)
        (let ((line (or vmacs-herdrel-agent-command
                        (read-string (format "Command in %s: " name)))))
          (herdrel-create-terminal :cwd root :line line :name name :group name)))
       ((herdrel--live-buffer (plist-get terminal :address))
        (pop-to-buffer (herdrel--live-buffer (plist-get terminal :address))
                       (append display-buffer--same-window-action
                               '((category . comint)))))
       (t (vmacs-herdrel--attach-terminal
           (plist-get terminal :address) root))))))

(defun ghostel-reset-cursor-point ()
  "Move Emacs point to the terminal cursor position.
`ghostel--cursor-pos' holds the viewport-relative (COL . ROW), so
the row must be offset by the scrollback line count."
  (when (and ghostel--term ghostel--term-rows)
    (let ((pos ghostel--cursor-pos))
      (when pos
        (let ((scrollback (max 0 (- (count-lines (point-min) (point-max))
                                    ghostel--term-rows))))
          (goto-char (point-min))
          (forward-line (+ scrollback (cdr pos)))
          (move-to-column (car pos)))))))

(with-eval-after-load 'ghostel
  (define-key  ghostel-mode-map (kbd "C-s-v") #'ghostel-yank)
  (define-key  ghostel-mode-map (kbd "C-c C-f") #'ghostel-char-mode)
  (define-key  ghostel-mode-map (kbd "C-s-M-d") #'ghostel-bury-buffer)

  (define-key  ghostel-mode-map (kbd "C-s-<return>") #'ghostel-char-mode)
  (define-key  ghostel-char-mode-map (kbd "C-s-<return>") #'ghostel-semi-char-mode)
  (when vmacs-ghostel-terminal-prefix
    (define-key ghostel-mode-map (kbd vmacs-ghostel-terminal-prefix)
                vmacs-ghostel-terminal-map))
  (helixel-define-key 'insert (kbd "C-s-v") #'ghostel-yank 'ghostel-mode)
  (helixel-define-key 'normal (kbd "C-s-v") #'ghostel-yank 'ghostel-mode)
  ;; (add-hook 'helixel-normal-state-hook 'vmacs-ghostel-enable-copy)
  ;; (add-hook 'helixel-insert-state-hook 'vmacs-ghostel-disable-copy)
  (add-hook 'ghostel-mode-hook #'helixel-ghostel-mode)
  )

(provide 'conf-term)

;; Local Variables:
;; coding: utf-8
;; End:

;;; conf-term.el ends here.
