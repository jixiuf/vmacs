;;; lazy-term.el --- Two terminal "apps" on Herdr Core -*- lexical-binding: t; -*-

;;; Commentary:

;; Two apps, each with its own set of buffers, switched as a whole:
;;
;;   app 1  terminals - every shell of the machine, as a terminal emulator
;;   app 2  agents    - every agent of the machine, as an agent dashboard
;;
;; Only one app is in Emacs at a time.  Showing an app opens a buffer for
;; every terminal it holds, so the tab line lists them all and `C-,` /
;; `C-.` walk from one to the next; hiding it closes those buffers.  Core
;; keeps every program running throughout, so switching back attaches the
;; same terminals again - just as switching away from a GUI terminal leaves
;; it running.
;;
;; `lazy-term-toggle-terminal' and `lazy-term-toggle-agents' do show and
;; hide at once: called while their app is on screen they hide it, called
;; from anywhere else they show it.  That is the only difference between
;; them and `lazy-term-show-terminal' &c., which always do one thing.
;;
;; Which terminal is shown first: a buffer already on screen, then one of
;; the current `project.el' project, then the rest.  Nothing is ever typed
;; into a terminal - no `cd', no keys.
;;
;; A remote (TRAMP) directory limits both apps to that machine, matched
;; through `herdrel-machine-tramp-alist'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'project)
(require 'herdrel)

(defcustom lazy-term-shell-programs
  '("sh" "bash" "zsh" "fish" "nu" "nushell" "dash" "ash" "ksh" "mksh"
    "pdksh" "oksh" "yash" "tcsh" "csh" "elvish" "xonsh" "osh" "oil" "ysh")
  "Program names that count as a shell.
A terminal Core gave one of these, still in the foreground, belongs to the
terminal app; a terminal whose foreground is something else is an agent's."
  :type '(repeat string)
  :group 'lazy-term)

(defcustom lazy-term-agent-command nil
  "Command a new project agent starts with.
Used when `lazy-term-show-agents' - or its toggle with a prefix argument -
has to start an agent.  Nil takes `vmacs-herdrel-agent-command' from
`conf-term'; when both are nil the command is asked for in the minibuffer."
  :type '(choice (const :tag "Use conf-term's value" nil) string)
  :group 'lazy-term)

(defun lazy-term--agent-command ()
  "Return the command a new project agent starts with, or nil.
`lazy-term-agent-command' wins, then the `vmacs-herdrel-agent-command'
that `conf-term' defines, so both settings keep working."
  (or (and (stringp lazy-term-agent-command)
           (not (string-empty-p lazy-term-agent-command))
           lazy-term-agent-command)
      (and (boundp 'vmacs-herdrel-agent-command)
           (stringp vmacs-herdrel-agent-command)
           (not (string-empty-p vmacs-herdrel-agent-command))
           vmacs-herdrel-agent-command)))

(defvar lazy-term--opening nil
  "Non-nil while `lazy-term' is opening an app's buffers.
Opening one buffer must not start opening the rest again.")

;;; Which terminals belong to which app

(defun lazy-term-shell-program-p (program)
  "Return non-nil when PROGRAM names a shell from `lazy-term-shell-programs'."
  (and (stringp program)
       (member (string-remove-prefix "-" (file-name-nondirectory program))
               lazy-term-shell-programs)))

(defun lazy-term--machine ()
  "Return the Core machine the current buffer works on, nil for this host.
A TRAMP directory is resolved through `herdrel-machine-tramp-alist', the
map `herdrel' uses to build TRAMP paths; a prefix the map does not know
falls back to the TRAMP host name, which is what Core names it by."
  (when (and (stringp default-directory)
             (file-remote-p default-directory))
    (or (car (rassoc (string-remove-suffix "/" default-directory)
                     herdrel-machine-tramp-alist))
        (car (seq-find (lambda (entry)
                         (string-prefix-p (cdr entry) default-directory))
                       herdrel-machine-tramp-alist))
        (file-remote-p default-directory 'host))))

(defun lazy-term--on-machine-p (record machine)
  "Return non-nil when RECORD runs on MACHINE.
MACHINE nil is this host, and only a terminal without a machine prefix
belongs to it; another machine's terminals never answer."
  (equal (herdrel-address-machine (plist-get record :address)) machine))

(defun lazy-term--records (kind)
  "Return the live terminals of this buffer's machine that KIND names.
KIND is `shell' for the terminal app and `agent' for the agent app.
`herdrel-ui-ordered-terminals' answers `(RECORD . DEPTH)' pairs in
Herdr's order, so the record is the car of each."
  (let ((machine (lazy-term--machine)))
    (seq-filter (lambda (record)
                  (and (equal (plist-get record :state) "live")
                       (not (member (plist-get record :reason)
                                    '("signaled" "spawn_pending")))
                       (lazy-term--on-machine-p record machine)
                       (eq (lazy-term--terminal-kind record) kind)))
                (mapcar #'car (herdrel-ui-ordered-terminals t)))))

(defun lazy-term--terminal-kind (record)
  "Return `shell' when RECORD is a shell terminal, `agent' otherwise.
Core started a shell, and either nothing has run in it yet or its
foreground is still that shell.  An agent reports an OSC 7501 status, or
names a program that is not a shell as its foreground."
  (let ((argv (plist-get record :argv))
        (foreground (plist-get (plist-get record :foreground) :name))
        (status (plist-get record :status)))
    (if (and (vectorp argv) (> (length argv) 0)
             (lazy-term-shell-program-p (aref argv 0))
             (or (null foreground)
                 (lazy-term-shell-program-p foreground))
             (null status))
        'shell
      'agent)))

;;; The buffers of an app

(defvar-local lazy-term--kind nil
  "The app this terminal buffer was opened for: `shell' or `agent'.
Only a fallback: the Core record decides while the terminal is listed.")

(defun lazy-term--buffer-kind (buffer)
  "Return the app BUFFER belongs to, `shell' or `agent'.
The Core record answers while the terminal is listed; otherwise the kind
the buffer was opened for does."
  (with-current-buffer buffer
    (if-let* ((address (bound-and-true-p herdrel-vt--address))
              (record (and herdrel--state
                           (herdrel-state-terminal herdrel--state address))))
        (lazy-term--terminal-kind record)
      (or lazy-term--kind 'shell))))

(defun lazy-term--app-buffers (kind)
  "Return the terminal buffers of this Emacs that belong to app KIND."
  (seq-filter (lambda (buffer)
                (and (with-current-buffer buffer
                       (and (derived-mode-p 'ghostel-mode)
                            (bound-and-true-p herdrel-vt--address)))
                     (eq (lazy-term--buffer-kind buffer) kind)))
              (buffer-list)))

;;; Showing an app

(defun lazy-term--buffer-for (record kind)
  "Return RECORD's buffer, attaching it to KIND's app when missing."
  (or (herdrel--live-buffer (plist-get record :address))
      (let* ((lazy-term--opening t)
             (buffer (herdrel-open-terminal (plist-get record :address))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (setq lazy-term--kind kind)))
        buffer)))

(defvar lazy-term--caller-directory nil
  "The `default-directory' the last command ran in.
Reading it at entry keeps the project choice about where the command was
typed, not about the terminal buffer a previous command displayed.")

(defun lazy-term--project-root ()
  "Return the `project.el' root of the directory the command ran in, or nil."
  (ignore-errors
    (herdrel-project-root (or lazy-term--caller-directory default-directory))))

(defun lazy-term--project-root-of (dir)
  "Return the `project.el' root DIR belongs to, or nil.
A nested git repository has its own root, so a terminal running in it is
not a terminal of the outer project."
  (ignore-errors (herdrel-project-root dir)))

(defun lazy-term--in-project-p (record root)
  "Return non-nil when RECORD works in project ROOT.
The terminal's own project must be ROOT, not merely a directory inside
it: `~/vmacs/config/emacs/elpa/herdrel' is its own git project, so its
terminals belong to that project, not to `~/vmacs'."
  (let ((cwd (herdrel-terminal-cwd record)))
    (and root (stringp cwd)
         (when-let* ((own (lazy-term--project-root-of cwd)))
           (string= (file-name-as-directory (expand-file-name own))
                    (file-name-as-directory (expand-file-name root)))))))

(defun lazy-term--target-record (records)
  "Return the terminal of RECORDS to put on screen.
Inside a project, only that project's terminal qualifies, and nil is
returned when it has none - the caller then starts one, so every project
gets its own agent instead of borrowing another project's.  Outside a
project, the buffer on screen wins, then the first."
  (let ((root (lazy-term--project-root)))
    (if root
        (seq-find (lambda (record) (lazy-term--in-project-p record root))
                  records)
      (or (seq-find (lambda (record)
                      (eq (herdrel--live-buffer (plist-get record :address))
                          (current-buffer)))
                    records)
          (car records)))))

(defun lazy-term--show (kind &optional force-new)
  "Show app KIND, closing the other app's buffers and attaching all its own.
KIND is `shell' for the terminal app and `agent' for the agent app.  Every
terminal of the app on this machine gets a buffer, which is what puts them
all in the tab line, so `C-,` and `C-.` switch among them like tabs of one
application.  The buffer of the current project's terminal - or the one on
screen already - is the one displayed.  With FORCE-NEW, a new terminal of
KIND is started and shown instead of reusing one.  Returns that buffer."
  ;; Connect first: a fresh Emacs, or one that just reconnected, has no
  ;; session yet, and the apps are useless without one.  This is what
  ;; herdrel's own commands do before touching `herdrel--state'.
  (herdrel-ensure-connected)
  (unless (herdrel-connected-p)
    (user-error "Lazy-term: could not connect to Herdr Core"))
  (let* ((records (lazy-term--records kind))
         ;; Inside a project with no terminal of this app, none is a target:
         ;; one gets started, so each project keeps its own agent.
         (target (unless force-new (lazy-term--target-record records))))
    ;; The other app goes first, so both are never on screen together, and
    ;; Herdr's overviews go too: only this app's buffers may reach the tab line.
    (unless lazy-term--opening
      (lazy-term--hide (if (eq kind 'shell) 'agent 'shell))
      (lazy-term--kill-overviews)
      (dolist (record records)
        (lazy-term--buffer-for record kind)))
    (cond
     ;; FORCE-NEW: one more terminal of this app, shown.
     (force-new
      (if lazy-term--opening
          nil
        (let ((buffer (lazy-term--create kind)))
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (setq lazy-term--kind kind))
            (pop-to-buffer buffer (append display-buffer--same-window-action
                                          '((category . comint)))))
          buffer)))
     (target
      (let ((buffer (lazy-term--buffer-for target kind)))
        (when (and buffer (not lazy-term--opening))
          (pop-to-buffer buffer (append display-buffer--same-window-action
                                        '((category . comint)))))
        buffer))
     ;; Nothing of this kind on the machine, or none in this project:
     ;; make one rather than borrow another project's.
     (t
      (unless lazy-term--opening
        (lazy-term--create kind))))))

(defun lazy-term--create (kind)
  "Start a terminal of app KIND: a shell here, or the project's agent.
The agent is `herdrel-project-run-agent''s, so it runs
`herdrel-agent-command' in the project root and joins the project's
group without asking for a command.  Returns its buffer."
  (if (eq kind 'shell)
      (cdr (herdrel-create-terminal
            :cwd (lazy-term--create-directory)
            :on (lazy-term--machine)))
    (unless (lazy-term--project-root)
      (user-error "Lazy-term: not inside a `project.el' project"))
    ;; `herdrel-project-run-agent' reads `default-directory' for the project,
    ;; which is the caller's directory, not the terminal buffer shown after.
    (let ((default-directory (or lazy-term--caller-directory default-directory))
          ;; `herdrel-project-run-agent' prompts for a command when
          ;; `current-prefix-arg' is set, and it is set here: our own C-u is
          ;; what asked for a new agent.  Bind it nil so the default command
          ;; runs without a prompt.
          (current-prefix-arg nil)
          ;; It runs `herdrel-agent-command'; this file's setting is what the
          ;; two apps' owner expects, so it wins when it is set.
          (herdrel-agent-command (or (lazy-term--agent-command)
                                     herdrel-agent-command)))
      (cdr (herdrel-project-run-agent)))))

(defun lazy-term--create-directory ()
  "Return the directory a new shell starts in.
That is the directory the command ran in; a remote machine's shell takes
its own path, the TRAMP file name without the remote prefix."
  (let ((dir (or lazy-term--caller-directory default-directory)))
    (if (file-remote-p dir)
        (file-local-name dir)
      dir)))

;;; Hiding an app

(defun lazy-term--kill-overviews ()
  "Kill Herdr's overview buffers: `*herdrel-agents*' and `*herdrel-machines*'.
They list terminals and agents rather than being one, so they belong to
neither app; left alive they sit in the tab line next to the app's own
buffers.  A window showing one moves to another buffer first."
  (dolist (name '("*herdrel-agents*" "*herdrel-machines*"))
    (when-let* ((buffer (get-buffer name)))
      (dolist (window (get-buffer-window-list buffer nil t))
        (with-selected-window window
          (switch-to-buffer (other-buffer buffer t))))
      (ignore-errors (kill-buffer buffer)))))

(defun lazy-term--hide (kind)
  "Close every buffer of app KIND.
The buffers are killed, so the app is really gone from Emacs: no window
shows it and the tab line stops listing it.  Killing a terminal buffer
detaches its attach stream and leaves the Core program running, so the
next `lazy-term-show-*' attaches the same terminal again."
  (dolist (buffer (lazy-term--app-buffers kind))
    (ignore-errors (kill-buffer buffer)))
  (lazy-term--kill-overviews))

;;; Which app the current buffer shows

(defun lazy-term-current-app ()
  "Return the app the current buffer belongs to, or nil.
A terminal buffer belongs to the app it was opened for, and an overview to
`agent'.  Any other buffer belongs to no app, which is what makes the
toggles show their app instead of hiding it."
  (cond
   ((and (derived-mode-p 'ghostel-mode)
         (bound-and-true-p herdrel-vt--address))
    (lazy-term--buffer-kind (current-buffer)))
   ((derived-mode-p 'herdrel-agents-mode) 'agent)
   (t nil)))

;;; Entry points

;;;###autoload
(defun lazy-term-show-terminal (&optional new)
  "Show the terminal app: every shell of this machine, with one shown.
A shell of the current project is shown first, then the one on screen,
then any other; the agents' buffers are closed.  With prefix argument
NEW, a new shell is started there and the existing ones are only listed."
  (interactive "P")
  (let ((lazy-term--caller-directory default-directory))
    (lazy-term--show 'shell new)))

;;;###autoload
(defun lazy-term-hide-terminal ()
  "Hide the terminal app: close every shell buffer of this Emacs.
The Core programs keep running; `lazy-term-show-terminal' attaches them
again."
  (interactive)
  (lazy-term--hide 'shell))

;;;###autoload
(defun lazy-term-show-agents (&optional new)
  "Show the agent app: every agent of this machine, with one shown.
An agent of the current project is shown first - that is what makes each
project land on its own agent - then the one on screen, then any other.
The terminal app's buffers are closed first.  With prefix argument NEW,
`lazy-term-agent-command' is started as a new agent of this project."
  (interactive "P")
  (let ((lazy-term--caller-directory default-directory))
    (lazy-term--show 'agent new)))

;;;###autoload
(defun lazy-term-hide-agents ()
  "Hide the agent app: close every agent buffer of this Emacs.
The Core programs keep running; `lazy-term-show-agents' attaches them
again."
  (interactive)
  (lazy-term--hide 'agent))

;;;###autoload
(defun lazy-term-toggle-terminal (&optional new)
  "Show the terminal app, or hide it when it is the one on screen.
With prefix argument NEW, show it and start a new shell."
  (interactive "P")
  (let ((lazy-term--caller-directory default-directory))
    (if (and (eq (lazy-term-current-app) 'shell) (not new))
        (lazy-term-hide-terminal)
      (lazy-term-show-terminal new))))

;;;###autoload
(defun lazy-term-toggle-agents (&optional new)
  "Show the agent app, or hide it when it is the one on screen.
With prefix argument NEW, show it and start this project's agent anew,
even when the project already has one."
  (interactive "P")
  (let ((lazy-term--caller-directory default-directory))
    (if (and (eq (lazy-term-current-app) 'agent) (not new))
        (lazy-term-hide-agents)
      (lazy-term-show-agents new))))

;;; Names the configuration already uses

(defalias 'ghostel-latest #'lazy-term-toggle-terminal)
(defalias 'lazy-term-agent #'lazy-term-toggle-agents)
(defalias 'herdrel-project-toggle-agent #'lazy-term-toggle-agents)

(provide 'lazy-term)
;;; lazy-term.el ends here
