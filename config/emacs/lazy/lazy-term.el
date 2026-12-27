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
;; A terminal belongs to the agent app once it has reported an OSC 7501
;; status, and to the terminal app until then; the report is remembered
;; after the agent quits, so a terminal never moves between the apps.
;;
;; Which terminal is shown first: a buffer already on screen, else one of
;; the current `project.el' project, else the one used last.  A project
;; must be the terminal's own - a nested git repository is its own
;; project, not part of the one above it.  Nothing is ever typed into a
;; terminal - no `cd', no keys.
;;
;; A remote (TRAMP) directory limits both apps to that machine, matched
;; through `herdrel-machine-tramp-alist'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'project)
(require 'herdrel)
(require 'lazy-herdrel)

(defcustom lazy-term-agent-command nil
  "Command a new project agent starts with.
Used when `lazy-term-show-agents' - or its toggle with a prefix argument -
has to start an agent.  Nil takes `vmacs-herdrel-agent-command' from
`conf-term', and that nil in turn `herdrel-agent-command'.  The command is
never asked for: a new agent is started with what the configuration says."
  :type '(choice (const :tag "Use conf-term's value" nil)
                 (string :tag "Shell command line")
                 (repeat :tag "Program and arguments" string))
  :group 'lazy-term)

(defun lazy-term--agent-command ()
  "Return the command a new project agent starts with, or nil.
`lazy-term-agent-command' wins, then the `vmacs-herdrel-agent-command'
that `conf-term' defines, so both settings keep working."
  (or (and (or (herdrel--nonempty lazy-term-agent-command)
               (and (consp lazy-term-agent-command)
                    (seq-every-p #'stringp lazy-term-agent-command)))
           lazy-term-agent-command)
      (and (boundp 'vmacs-herdrel-agent-command)
           (or (herdrel--nonempty vmacs-herdrel-agent-command)
               (and (consp vmacs-herdrel-agent-command)
                    (seq-every-p #'stringp vmacs-herdrel-agent-command)))
           vmacs-herdrel-agent-command)))

;;; Which terminals belong to which app

(defvar-local lazy-term--kind nil
  "The app this terminal buffer was opened for: `shell' or `agent'.
Answers until the terminal reports a status of its own.")

(defvar lazy-term--caller-directory nil
  "The `default-directory' the last command ran in.
Every choice - project, machine, new terminal's directory - is about where
the command was typed, not about the terminal buffer it displayed.")

(defun lazy-term--origin ()
  "Return the directory the command was invoked from."
  (or lazy-term--caller-directory default-directory))

(defun lazy-term--machine ()
  "Return the Core machine of this command's directory, nil for this host.
A TRAMP directory is resolved through `herdrel-machine-tramp-alist', the
map `herdrel' uses to build TRAMP paths; a prefix the map does not know
falls back to the TRAMP host name, which is what Core names it by."
  (let ((dir (lazy-term--origin)))
    (when (and (stringp dir) (file-remote-p dir))
      (or (car (rassoc (string-remove-suffix "/" dir)
                       herdrel-machine-tramp-alist))
          (car (seq-find (lambda (entry)
                           (string-prefix-p (cdr entry) dir))
                         herdrel-machine-tramp-alist))
          (file-remote-p dir 'host)))))

(defun lazy-term--on-machine-p (record machine)
  "Return non-nil when RECORD runs on MACHINE.
MACHINE nil is this host, and only a terminal without a machine prefix
belongs to it; another machine's terminals never answer."
  (equal (herdrel-address-machine (plist-get record :address)) machine))

(defun lazy-term--records (kind)
  "Return the live terminals of this machine that KIND names.
KIND is `shell' for the terminal app and `agent' for the agent app.
`herdrel-state-terminals-list' answers the snapshot order, and the app
picks the terminal to show itself, so the overview's own ordering - which
exists to nest sub-agents under parents - is not wanted here."
  (let ((machine (lazy-term--machine)))
    ;; The list is already live-only; a terminal that is still spawning or
    ;; already signaled has no screen worth attaching yet.
    (seq-filter
     (lambda (record)
       (and (not (member (plist-get record :reason)
                         '("signaled" "spawn_pending")))
            (lazy-term--on-machine-p record machine)
            (eq (lazy-term--record-kind record) kind)))
     (and herdrel--state
          (herdrel-state-terminals-list herdrel--state t)))))

(defun lazy-term--reported-p (record)
  "Return non-nil when RECORD has ever reported an OSC 7501 status.
Core keeps a terminal's turn counter after clearing the status itself, so
a turn above zero is the record of having reported one."
  (or (plist-get record :status)
      (and (integerp (plist-get record :turn))
           (> (plist-get record :turn) 0))))

(defun lazy-term--shell-argv-p (record)
  "Return non-nil when Core started RECORD as a plain shell.
Two shapes appear: the shell itself (`[\"/bin/zsh\"]'), and a command it
runs for the terminal (`[\"sh\" \"-c\" \"zsh -f\"]').  Only the first is a
shell started for its own sake; anything run through `-c' was a command,
which is what starting an agent looks like before it reports a status."
  (let ((argv (plist-get record :argv)))
    (and (vectorp argv)
         (length> argv 0)
         (not (member "-c" (append argv nil))))))

(defun lazy-term--record-kind (record)
  "Return the app RECORD belongs to: `agent' or `shell'.
What matters is what the terminal ran, not what runs in it right now: an
agent that quits and hands the terminal back to its shell is still the
agent's terminal, so it must not move between the two apps each time its
program starts or stops.  Before its first report - a terminal started a
moment ago - the app its buffer was opened for answers; with no buffer to
ask, the command Core started it with does."
  (cond
   ((lazy-term--reported-p record) 'agent)
   ((when-let* ((buffer (herdrel--live-buffer (plist-get record :address))))
      (buffer-local-value 'lazy-term--kind buffer)))
   ((lazy-term--shell-argv-p record) 'shell)
   (t 'agent)))

(defun lazy-term--buffer-kind (buffer)
  "Return the app BUFFER belongs to, `shell' or `agent'."
  (with-current-buffer buffer
    (if-let* ((address (bound-and-true-p herdrel-vt--address))
              (record (and herdrel--state
                           (herdrel-state-terminal herdrel--state address))))
        (lazy-term--record-kind record)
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
      (let ((buffer (herdrel-open-terminal (plist-get record :address))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (setq lazy-term--kind kind)))
        buffer)))

(defun lazy-term--project-root ()
  "Return the `project.el' root of the directory the command ran in, or nil."
  (ignore-errors (herdrel-project-root (lazy-term--origin))))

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
  (when root
    (let* ((cwd (herdrel-terminal-cwd record))
           (machine (herdrel-address-machine (plist-get record :address)))
           (dir (if (and machine (stringp cwd) (not (file-remote-p cwd)))
                    (or (herdrel-tramp-path machine cwd) cwd)
                  cwd))
           (own (and (stringp dir) (lazy-term--project-root-of dir)))
           (root (file-name-as-directory (expand-file-name root))))
      (or (and own
               (string= (file-name-as-directory (expand-file-name own))
                        root))
          ;; The terminal can store a bare remote cwd while project.el
          ;; knows the project through its TRAMP path.  Fall back to a
          ;; directory-prefix check only when project.el cannot identify
          ;; the terminal's own project.
          (and (not own) (stringp cwd)
               (let ((local-root (if machine
                                     (or (file-remote-p root 'localname)
                                         root)
                                   root)))
                 (and (stringp local-root)
                      (string-prefix-p
                       (file-name-as-directory (expand-file-name local-root))
                       (file-name-as-directory (expand-file-name cwd))))))
          ;; New terminals carry the inferred project group even when their
          ;; working directory cannot be resolved to a local project.
          (and (not own)
               (when-let* ((group (herdrel-terminal-group record)))
                 (and (not (string-empty-p group))
                      (string= group
                               (file-name-nondirectory
                                (directory-file-name root))))))))))

(defun lazy-term--most-recent (records)
  "Return the record of RECORDS that has seen the most activity.
Core counts a terminal's turns as it runs, so the highest count is the
one the owner used last, which is the one to bring back."
  (seq-reduce (lambda (best record)
                (if (> (or (plist-get record :turn) 0)
                       (or (plist-get best :turn) 0))
                    record
                  best))
              (cdr records) (car records)))

(defun lazy-term--target-record (records)
  "Return the terminal of RECORDS to put on screen.
Inside a project, only that project's terminal qualifies, and nil is
returned when it has none - the caller then starts one, so every project
gets its own agent instead of borrowing another project's.  Otherwise the
buffer on screen wins, then the one used last."
  (let* ((root (lazy-term--project-root))
         (candidates (if root
                         (seq-filter (lambda (record)
                                       (lazy-term--in-project-p record root))
                                     records)
                       records)))
    (when candidates
      (or (seq-find (lambda (record)
                      (eq (herdrel--live-buffer (plist-get record :address))
                          (current-buffer)))
                    candidates)
          (lazy-term--most-recent candidates)))))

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
    ;; The other app goes first, so both are never on screen together;
    ;; `lazy-term--hide' takes Herdr's overviews with it, so only this app's
    ;; buffers may reach the tab line.
    (lazy-term--hide (if (eq kind 'shell) 'agent 'shell))
    (dolist (record records)
      (lazy-term--buffer-for record kind))
    (cond
     ;; FORCE-NEW: one more terminal of this app, shown.
     (force-new
      (let ((buffer (lazy-term--create kind)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (setq lazy-term--kind kind))
          (pop-to-buffer buffer (append display-buffer--same-window-action
                                        '((category . comint)))))
        buffer))
     (target
      (let ((buffer (lazy-term--buffer-for target kind)))
        (when buffer
          (pop-to-buffer buffer (append display-buffer--same-window-action
                                        '((category . comint)))))
        buffer))
     ;; Nothing of this kind on the machine, or none in this project:
     ;; make one rather than borrow another project's.
     (t
      (let ((buffer (lazy-term--create kind)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (setq lazy-term--kind kind)))
        buffer)))))

(defun lazy-term--create (kind)
  "Start a terminal of app KIND: a shell here, or the project's agent.
Delegate machine, directory, command and group inference to
`herdrel-run-dwim' with lazy-term's recorded origin values.  The agent
runs `herdrel-agent-command' (or `lazy-term--agent-command') in the
project root and joins the project's group.  Returns its buffer."
  (if (eq kind 'shell)
      (cdr (herdrel-run-dwim
            :machine (lazy-term--machine)
            :cwd (lazy-term--create-directory)
            :line nil))
    (let* ((machine (lazy-term--machine))
           ;; (root (lazy-term--project-root))
           (command (herdrel--agent-command-line
                     (or (lazy-term--agent-command)
                         (and (boundp 'herdrel-agent-command)
                              herdrel-agent-command)
                         ""))))
      (cdr (herdrel-run-dwim
            :machine machine
            ;; A remote directory has no local `project.el' project: start
            ;; the agent there, in the caller's directory.
            :cwd (lazy-term--create-directory)
            :line command)))))

(defun lazy-term--create-directory ()
  "Return the directory a new shell starts in.
That is the directory the command ran in; a remote machine's shell takes
its own path, the TRAMP file name without the remote prefix."
  (let ((dir (lazy-term--origin)))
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

(defun lazy-term--read-directory (prompt)
  "Read the directory a new terminal starts in, prompting with PROMPT.
The directory the command was invoked from is the default, so an
unmodified answer starts the new terminal right here.  The answer
becomes the command's origin: machine, project and starting directory
all follow the one chosen."
  (expand-file-name
   (read-directory-name prompt (lazy-term--origin) nil t)))

;;;###autoload
(defun lazy-term-show-terminal (&optional new)
  "Show the terminal app: every shell of this machine, with one shown.
A shell of the current project is shown first, then the one on screen,
then any other; the agents' buffers are closed.  With prefix argument
NEW, ask which directory to start a shell in - the one the command runs
in is the default - and start a new shell there."
  (interactive "P")
  (let ((lazy-term--caller-directory
         (if new
             (lazy-term--read-directory "New shell directory: ")
           default-directory)))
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
ask which directory to start an agent in - the one the command runs in
is the default - then start that project's agent anew, even when the
project already has one."
  (interactive "P")
  (let ((lazy-term--caller-directory
         (if new
             (lazy-term--read-directory "New agent directory: ")
           default-directory)))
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
With prefix argument NEW, ask which directory to start a shell in - the
one the command runs in is the default - and start a new shell there."
  (interactive "P")
  (if (and (eq (lazy-term-current-app) 'shell) (not new))
      (lazy-term-hide-terminal)
    (lazy-term-show-terminal new)))

;;;###autoload
(defun lazy-term-toggle-agents (&optional new)
  "Show the agent app, or hide it when it is the one on screen.
With prefix argument NEW, ask which directory to start an agent in - the
one the command runs in is the default - then start that project's agent
anew, even when the project already has one."
  (interactive "P")
  (if (and (eq (lazy-term-current-app) 'agent) (not new))
      (lazy-term-hide-agents)
    (lazy-term-show-agents new)))

;;; Names the configuration already uses


(provide 'lazy-term)
;;; lazy-term.el ends here
