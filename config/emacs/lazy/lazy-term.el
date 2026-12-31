;;; lazy-term.el --- Two terminal "apps" on Herdr Core -*- lexical-binding: t; -*-

;;; Commentary:

;; Two apps, each with its own set of buffers, switched as a whole:
;;
;;   app 1  terminals - every shell, as a terminal emulator
;;   app 2  agents    - every agent, as an agent dashboard
;;
;; Only one app is in Emacs at a time.  Showing an app opens a buffer for
;; every terminal it holds, so the tab line lists them all and `C-,` /
;; `C-.` walk from one to the next; hiding it closes those buffers.  Core
;; keeps every program running throughout, so switching back attaches the
;; same terminals again - just as switching away from a GUI terminal leaves
;; it running.
;;
;; `lazy-term-toggle-terminal' and `lazy-term-toggle-agents' hide their app
;; when it is already on screen; otherwise they switch to its most recently
;; used terminal.  They only create one when called with a prefix argument.
;;
;; A terminal belongs to the agent app once it has reported an OSC 7501
;; status, and to the terminal app until then; the report is remembered
;; after the agent quits, so a terminal never moves between the apps.
;;
;; Nothing is ever typed into a terminal - no `cd', no keys.

;;; Code:

(require 'seq)
(require 'herdrel)
(require 'lazy-herdrel)

(defcustom lazy-term-agent-command nil
  "Command a new project agent starts with.
Used when `lazy-term-show-agents' - or its toggle with a prefix argument -
has to start an agent.  Nil uses `herdrel-agent-command'.  The command is
never asked for: a new agent is started with what the configuration says."
  :type '(choice (const :tag "Use herdrel-agent-command" nil)
                 (string :tag "Shell command line")
                 (repeat :tag "Program and arguments" string))
  :group 'lazy-term)

(defun lazy-term--agent-command ()
  "Return the command a new project agent starts with, or nil.
Return `lazy-term-agent-command' when it is a valid command."
  (when (or (herdrel--nonempty lazy-term-agent-command)
            (and (consp lazy-term-agent-command)
                 (seq-every-p #'stringp lazy-term-agent-command)))
    lazy-term-agent-command))

;;; Which terminals belong to which app

(defvar-local lazy-term--kind nil
  "The app this terminal buffer was opened for: `shell' or `agent'.
Answers until the terminal reports a status of its own.")

(defvar-local lazy-term--switch-origin nil
  "Context of the buffer that switched to this terminal.
The value is a plist with `:machine', `:cwd', and optional `:project'.")

(defvar lazy-term--caller-directory nil
  "The `default-directory' the last command ran in.
Every choice - project, machine, new terminal's directory - is about where
the command was typed, not about the terminal buffer it displayed.")

(defvar lazy-term--last-address nil
  "Alist of app kind to its most recently selected terminal address.")

(defvar lazy-term--return-app nil
  "Alist of app kind to the app its toggle should return to.")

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

(defun lazy-term--buffer-context ()
  "Return the current buffer's machine, cwd and project as a plist.
Prefer a Herdrel terminal's cached record.  Otherwise derive both values
from `default-directory', stripping a TRAMP prefix from the Core cwd."
  (let* ((address (bound-and-true-p herdrel-vt--address))
         (record (and address herdrel--state
                      (herdrel-state-terminal herdrel--state address)))
         (dir (and (stringp default-directory) default-directory))
         (machine (if address
                      (herdrel-address-machine address)
                    (let ((lazy-term--caller-directory dir))
                      (lazy-term--machine))))
         (cwd (or (and record (herdrel-terminal-cwd record))
                  (and dir (if (file-remote-p dir)
                               (file-local-name dir)
                             (expand-file-name dir)))))
         (project-dir (and cwd (herdrel--project-directory machine cwd)))
         (project (car-safe (and project-dir
                                 (herdrel--project project-dir)))))
    (when (herdrel--nonempty cwd)
      (list :machine machine :cwd cwd
            :project (and project (herdrel--localname project))))))

(defun lazy-term--record-context (record)
  "Return RECORD's normalized machine, cwd and project context."
  (let* ((address (plist-get record :address))
         (machine (herdrel-address-machine address))
         (cwd (herdrel-terminal-cwd record))
         (dir (and cwd (herdrel--project-directory machine cwd)))
         (project (car-safe (and dir (herdrel--project dir)))))
    (list :machine machine :cwd cwd
          :project (and project (herdrel--localname project)))))

(defun lazy-term--same-origin-p (context origin)
  "Return non-nil when CONTEXT and ORIGIN identify the same workspace.
Match projects by machine and project root.  When ORIGIN has no project,
match its cwd exactly instead."
  (and (equal (plist-get context :machine) (plist-get origin :machine))
       (if-let* ((project (plist-get origin :project)))
           (herdrel--same-directory-p (plist-get context :project) project)
         (herdrel--same-directory-p (plist-get context :cwd)
                                    (plist-get origin :cwd)))))

(defun lazy-term--start-origin-agent (origin)
  "Start and show an agent as if invoked from ORIGIN's buffer."
  (let* ((machine (plist-get origin :machine))
         (cwd (plist-get origin :cwd))
         (dir (herdrel--project-directory machine cwd))
         (project (and dir (herdrel--project dir)))
         (root (car-safe project))
         (agent-dir (if (and root
                             (not (herdrel--agent-keeps-current-directory-p
                                   root)))
                        (herdrel--localname root)
                      cwd))
         (command (herdrel--agent-command-line
                   (or (lazy-term--agent-command)
                       herdrel-agent-command
                       "")))
         (buffer (cdr (herdrel-run-dwim :machine machine
                                        :cwd agent-dir
                                        :line command))))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (setq lazy-term--kind 'agent
              lazy-term--switch-origin origin))
      (pop-to-buffer buffer
                     (append display-buffer--same-window-action
                             '((category . comint)))))
    buffer))

(defun lazy-term--agent-to-switch-origin (origin)
  "Switch to an agent matching ORIGIN, or start one when none matches.
When the current agent already matches, start another agent as if the
command had run in the origin buffer."
  (let* ((address (bound-and-true-p herdrel-vt--address))
         (current (and address herdrel--state
                       (herdrel-state-terminal herdrel--state address)))
         (matches (seq-filter
                   (lambda (record)
                     (lazy-term--same-origin-p
                      (lazy-term--record-context record) origin))
                   (lazy-term--records 'agent))))
    (if (and current
             (lazy-term--same-origin-p
              (lazy-term--record-context current) origin))
        (lazy-term--start-origin-agent origin)
      (if-let* ((record (and matches (lazy-term--most-recent matches)))
                (buffer (lazy-term--buffer-for record 'agent)))
          (progn
            (with-current-buffer buffer
              (setq lazy-term--switch-origin origin))
            (pop-to-buffer buffer
                           (append display-buffer--same-window-action
                                   '((category . comint))))
            buffer)
        (lazy-term--start-origin-agent origin)))))

(defun lazy-term-cd-to-switch-origin ()
  "Return to the directory saved by the last terminal toggle.
In a shell, send `cd' when its machine matches the origin; otherwise start
a shell on the origin machine.  In an agent, switch to an existing agent
for the origin machine and project (or cwd outside projects).  Start a new
origin agent when none matches or the current agent already matches."
  (interactive)
  (unless (derived-mode-p 'ghostel-mode)
    (user-error "Not in a Ghostel terminal"))
  (let* ((origin lazy-term--switch-origin)
         (cwd (plist-get origin :cwd))
         (source-machine (plist-get origin :machine))
         (terminal-machine
          (and (bound-and-true-p herdrel-vt--address)
               (herdrel-address-machine herdrel-vt--address))))
    (unless (herdrel--nonempty cwd)
      (user-error "No switch-origin directory recorded for this terminal"))
    (if (eq (lazy-term--buffer-kind (current-buffer)) 'agent)
        (lazy-term--agent-to-switch-origin origin)
      (if (equal source-machine terminal-machine)
        (progn
          (ghostel-send-string
           (concat "cd "
                   (ghostel-quote-file-name cwd (ghostel--quoting-shell))))
          (ghostel-send-key "return"))
      (let ((buffer
             (cdr (herdrel-run-dwim :machine source-machine
                                    :cwd cwd
                                    :line nil))))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (setq lazy-term--kind 'shell
                  lazy-term--switch-origin origin))
          (pop-to-buffer buffer
                         (append display-buffer--same-window-action
                                 '((category . comint)))))
        buffer)))))

(defun lazy-term--records (kind)
  "Return all live terminals that KIND names.
KIND is `shell' for the terminal app and `agent' for the agent app.
`herdrel-state-terminals-list' answers the snapshot order, and the app
picks the terminal to show itself, so the overview's own ordering - which
exists to nest sub-agents under parents - is not wanted here."
  ;; The list is already live-only; a terminal that is still spawning or
  ;; already signaled has no screen worth attaching yet.
  (seq-filter
   (lambda (record)
     (and (not (member (plist-get record :reason)
                       '("signaled" "spawn_pending")))
          (eq (lazy-term--record-kind record) kind)))
   (and herdrel--state
        (herdrel-state-terminals-list herdrel--state t))))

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

(defun lazy-term--most-recent (records)
  "Return the record of RECORDS that has seen the most activity.
Prefer Emacs's buffer recency, then the address remembered before the app
was hidden.  Fall back to Core's turn counter for terminals not yet opened
in this Emacs."
  (let ((by-address (make-hash-table :test #'equal)))
    (dolist (record records)
      (puthash (plist-get record :address) record by-address))
    (or (seq-some
         (lambda (buffer)
           (when-let* ((address
                        (buffer-local-value 'herdrel-vt--address buffer)))
             (gethash address by-address)))
         (buffer-list))
        (seq-some (lambda (entry)
                    (gethash (cdr entry) by-address))
                  lazy-term--last-address)
        (seq-reduce (lambda (best record)
                      (if (> (or (plist-get record :turn) 0)
                             (or (plist-get best :turn) 0))
                          record
                        best))
                    (cdr records) (car records)))))

(defun lazy-term--show (kind &optional force-new)
  "Show app KIND, closing the other app's buffers and attaching all its own.
KIND is `shell' for the terminal app and `agent' for the agent app.  Every
terminal of the app gets a buffer, which puts them all in the tab line, so
`C-,` and `C-.` switch among them like tabs of one application.  The most
recently used terminal is displayed.  With FORCE-NEW,
a new terminal of KIND is started and shown instead of reusing one.  Without
one, an empty app stays empty.  Returns the displayed buffer."
  ;; Connect first: a fresh Emacs, or one that just reconnected, has no
  ;; session yet, and the apps are useless without one.  This is what
  ;; herdrel's own commands do before touching `herdrel--state'.
  (herdrel-ensure-connected)
  (unless (herdrel-connected-p)
    (user-error "Lazy-term: could not connect to Herdr Core"))
  (let* ((records (lazy-term--records kind))
         (target (and (not force-new) records
                      (lazy-term--most-recent records))))
    ;; With no target, leave the current app alone.  Creation is explicit.
    (when (or force-new target)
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
       (t nil)))))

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
           (command (herdrel--agent-command-line
                     (or (lazy-term--agent-command)
                         herdrel-agent-command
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
  (let ((buffers (lazy-term--app-buffers kind)))
    (when-let* ((buffer (seq-find #'buffer-live-p buffers))
                (address (buffer-local-value 'herdrel-vt--address buffer)))
      (setf (alist-get kind lazy-term--last-address) address))
    (dolist (buffer buffers)
      (ignore-errors (kill-buffer buffer))))
  (lazy-term--kill-overviews))

;;; Which app the current buffer shows

(defun lazy-term-current-app ()
  "Return the app the current buffer belongs to, or nil.
A Herdrel terminal belongs to its inferred app, and the Agents overview
belongs to `agent'.  Other buffers belong to neither app."
  (cond
   ((and (derived-mode-p 'ghostel-mode)
         (bound-and-true-p herdrel-vt--address))
    (lazy-term--buffer-kind (current-buffer)))
   ((derived-mode-p 'herdrel-agents-mode) 'agent)
   (t nil)))

;;; Entry points

(defun lazy-term--read-directory (kind prompt)
  "Read the directory for a new terminal of KIND, prompting with PROMPT.
Use lazy-herdrel's shell or agent directory policy for the default.  The
answer becomes the command's origin, so machine, group and starting
directory all follow the directory the user accepts or chooses."
  (let* ((origin (lazy-term--origin))
         (default-directory origin)
         (policy (if (eq kind 'agent) 'agent 'current))
         (default (herdrel--dwim-default-directory policy origin)))
    (expand-file-name (read-directory-name prompt default nil t))))

;;;###autoload
(defun lazy-term-show-terminal (&optional new)
  "Show all shells, displaying the most recently used one.
The agents' buffers are closed.  If no shell exists, do not create one.
With prefix argument NEW, ask which directory to start a shell in - the
current directory is the default - and start a new shell there."
  (interactive "P")
  (let ((lazy-term--caller-directory
         (if new
             (lazy-term--read-directory 'shell "New shell directory: ")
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
  "Show all agents, displaying the most recently used one.
The terminal app's buffers are closed first.  If no agent exists, do not
create one.  With prefix argument NEW, ask which directory to start an
agent in.  Its project root is the default, except configured projects
that keep the current directory.  Then start that project's agent anew,
even when the project already has one."
  (interactive "P")
  (let ((lazy-term--caller-directory
         (if new
             (lazy-term--read-directory 'agent "New agent directory: ")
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
  "Hide the shell app when shown, otherwise switch to its latest shell.
If no shell exists, do nothing instead of creating one.
With prefix argument NEW, ask which directory to start a shell in - the
current directory is the default - and start a new shell there."
  (interactive "P")
  (let ((current (lazy-term-current-app))
        (origin (lazy-term--buffer-context)))
    (if (and (not new) (eq current 'shell))
        (let ((return (alist-get 'shell lazy-term--return-app)))
          (setq lazy-term--return-app
                (assq-delete-all 'shell lazy-term--return-app))
          (lazy-term-hide-terminal)
          (when (eq return 'agent)
            (lazy-term-show-agents)))
      (when (and (not new) (eq current 'agent))
        (setq lazy-term--return-app
              (assq-delete-all 'shell lazy-term--return-app)))
      (let ((buffer (lazy-term-show-terminal new)))
        (when (and origin (buffer-live-p buffer))
          (with-current-buffer buffer
            (setq lazy-term--switch-origin origin)))
        (when (and buffer (not new) (eq current 'agent))
          (setf (alist-get 'shell lazy-term--return-app) 'agent))
        buffer))))

;;;###autoload
(defun lazy-term-toggle-agents (&optional new)
  "Hide the agent app when shown, otherwise switch to its latest agent.
If no agent exists, do nothing instead of creating one.
With prefix argument NEW, ask which directory to start an agent in - the
project root is the default unless configured to keep the current directory.
Then start that project's agent anew, even when it already has one."
  (interactive "P")
  (let ((current (lazy-term-current-app))
        (origin (lazy-term--buffer-context)))
    (if (and (not new) (eq current 'agent))
        (let ((return (alist-get 'agent lazy-term--return-app)))
          (setq lazy-term--return-app
                (assq-delete-all 'agent lazy-term--return-app))
          (lazy-term-hide-agents)
          (when (eq return 'shell)
            (lazy-term-show-terminal)))
      (when (and (not new) (eq current 'shell))
        (setq lazy-term--return-app
              (assq-delete-all 'agent lazy-term--return-app)))
      (let ((buffer (lazy-term-show-agents new)))
        (when (and origin (buffer-live-p buffer))
          (with-current-buffer buffer
            (setq lazy-term--switch-origin origin)))
        (when (and buffer (not new) (eq current 'shell))
          (setf (alist-get 'agent lazy-term--return-app) 'shell))
        buffer))))

;;; Names the configuration already uses

(with-eval-after-load 'ghostel
  (keymap-set ghostel-mode-map "M-s-<return>"
              #'lazy-term-cd-to-switch-origin))

(provide 'lazy-term)
;;; lazy-term.el ends here
