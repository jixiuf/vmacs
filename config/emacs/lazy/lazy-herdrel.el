;;; lazy-herdrel.el --- dwim launch commands for herdrel -*- lexical-binding: t; -*-

;;; Commentary:

;; Two launch commands for herdrel that infer everything instead of asking:
;;
;;   `herdrel-run-terminal-dwim'  start a shell (bound to n in the overviews)
;;   `herdrel-run-agent-dwim'     start `herdrel-agent-command' (bound to N)
;;
;; Machine and directory come from the current buffer, the TRAMP mapping or
;; the overview row at point.  Shells keep the current directory; agents use
;; the `project.el' root unless that project is configured otherwise.
;; The logical group defaults to the project name, else the directory name,
;; so a terminal started in ~/repos/herdr-android belongs to group
;; `herdr-android'.  With one prefix argument (`C-u') they prompt only for
;; the working directory; with `C-u C-u' they prompt for all four values
;; (machine, group, directory, command) like `herdrel-run'.
;;
;; These are carried here because upstream declined to auto-group by
;; directory (ChyuWei/herdrel#10) yet the directory-as-group is what makes
;; the overview and other Herdr clients line up.  The patch against the
;; package is kept in lazy-herdrel.diff alongside this file.

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'herdrel)

(defcustom herdrel-agent-project-root-exceptions '("~")
  "Project roots where DWIM agents should keep the current directory.
Each entry is a local or TRAMP directory naming a project root.  Agents in
other projects start at the project root.  This option does not affect
`herdrel-run-terminal-dwim', which always keeps the current directory."
  :type '(repeat directory)
  :group 'herdrel)

(defun herdrel--directory-name (dir)
  "Return the base name of DIR, or nil when it has none."
  (when (herdrel--nonempty dir)
    (herdrel--nonempty
     (file-name-nondirectory (directory-file-name dir)))))

(defun herdrel--localname (dir)
  "Return DIR without its TRAMP prefix when present."
  (if (and (stringp dir) (file-remote-p dir))
      (or (file-remote-p dir 'localname) dir)
    dir))

(defun herdrel--project (dir)
  "Return (ROOT . NAME) for the project containing DIR, or nil."
  (when (herdrel--nonempty dir)
    (condition-case nil
        (when-let* ((root (herdrel-project-root dir)))
          (cons root (or (herdrel-project-name root)
                         (herdrel--directory-name root))))
      (error nil))))

(defun herdrel--project-directory (machine cwd)
  "Return the Emacs directory for CWD on MACHINE, or nil if unmapped."
  (when (herdrel--nonempty cwd)
    (if (and (stringp machine) (herdrel--nonempty machine))
        (herdrel-tramp-path machine cwd)
      cwd)))

(defun herdrel--directory-group (dir)
  "Return the project or directory name to use as DIR's group."
  (when (herdrel--nonempty dir)
    (let* ((local (herdrel--localname dir))
           (proj (herdrel--project dir)))
      (or (and proj (cdr proj))
          (herdrel--directory-name local)))))

(defun herdrel--same-directory-p (a b)
  "Return non-nil when directory names A and B denote the same path."
  (and (herdrel--nonempty a)
       (herdrel--nonempty b)
       (equal (file-name-as-directory (expand-file-name a))
              (file-name-as-directory (expand-file-name b)))))

(defun herdrel--agent-keeps-current-directory-p (root)
  "Return non-nil when agents in project ROOT should keep their directory."
  (and root
       (cl-some (lambda (entry)
                  (herdrel--same-directory-p root entry))
                herdrel-agent-project-root-exceptions)))

(defun herdrel--location-context (machine cwd)
  "Return normalized launch context for CWD on MACHINE.
The result contains `:machine', `:cwd', `:project' and `:group'.  Remote
cwd and project values use Core paths without their TRAMP prefix."
  (let* ((machine (herdrel--nonempty machine))
         (cwd (herdrel--nonempty (herdrel--localname cwd)))
         (dir (and cwd (herdrel--project-directory machine cwd)))
         (project (and dir (herdrel--project dir)))
         (root (and project (herdrel--localname (car project)))))
    (list :machine machine
          :cwd cwd
          :project root
          :group (or (cdr-safe project)
                     (herdrel--directory-name cwd)))))

(defun herdrel--context-cwd (context policy)
  "Return CONTEXT's Core cwd under directory POLICY.
POLICY is `current' for the recorded cwd or `agent' for the project root,
except projects in `herdrel-agent-project-root-exceptions'."
  (let* ((machine (plist-get context :machine))
         (cwd (plist-get context :cwd))
         (root (plist-get context :project))
         (emacs-root (and root (herdrel--project-directory machine root))))
    (if (and (eq policy 'agent) root
             (not (herdrel--agent-keeps-current-directory-p emacs-root)))
        root
      cwd)))

(defun herdrel--dwim-tramp-directory (machine path)
  "Return a TRAMP directory for PATH on MACHINE, or nil if unmapped."
  (when-let* ((prefix (and (stringp machine)
                           (herdrel-tramp-prefix machine))))
    (when (and (stringp prefix) (not (string-empty-p prefix)))
      (let ((prefix (string-remove-suffix "/" prefix))
            (path (herdrel--nonempty path)))
        (file-name-as-directory
         (cond
          ((and path (string-prefix-p "~" path))
           (concat prefix path))
          (path
           (concat prefix (if (string-prefix-p "/" path)
                              path
                            (concat "/" path))))
          (t (concat prefix "~/"))))))))

(defun herdrel--dwim-read-cwd (machine default-cwd)
  "Read a working directory for MACHINE with completion when possible.
Use TRAMP completion for a mapped remote machine and return the path
without its TRAMP prefix.  DEFAULT-CWD seeds local and mapped remote
prompts when the selected machine matches the inferred context."
  (let ((tramp (and (stringp machine)
                    (herdrel--dwim-tramp-directory machine default-cwd))))
    (cond
     ((and (stringp machine) tramp)
      (let ((chosen (read-directory-name
                     (format "Working directory on %s: " machine)
                     tramp nil t)))
        (when (and (herdrel--nonempty chosen)
                   (not (file-remote-p chosen))
                   (not (file-name-absolute-p chosen)))
          (setq chosen (expand-file-name chosen tramp)))
        (when (herdrel--nonempty chosen)
          (herdrel--nonempty
           (if (file-remote-p chosen)
               (file-remote-p chosen 'localname)
             chosen)))))
     ((stringp machine)
      (herdrel-read-directory machine))
     (t
      (let* ((base (or (and (stringp default-cwd)
                            (not (file-remote-p default-cwd))
                            default-cwd)
                       (and (not (file-remote-p default-directory))
                            default-directory)
                       (expand-file-name "~/")))
             (dir (file-name-as-directory (expand-file-name base))))
        (herdrel--nonempty
         (read-directory-name "Working directory: " dir nil t)))))))

(defun herdrel--dwim-region-draft ()
  "Return a draft for the active region, or nil.
When the region spans more than 15 lines in a file buffer, emit only a
file and line-range reference instead of the full code block."
  (when (use-region-p)
    (let* ((beg (region-beginning))
           (end (region-end))
           (l1 (line-number-at-pos beg))
           (l2 (line-number-at-pos
                (if (and (> end beg) (eq (char-before end) ?\n))
                    (1- end)
                  end))))
      (concat
       (if (and buffer-file-name (> (1+ (- l2 l1)) 15))
           (let* ((file buffer-file-name)
                  (root (when-let* ((p (ignore-errors (project-current nil))))
                          (project-root p)))
                  (label (cond ((and root (file-in-directory-p file root))
                                (file-relative-name file root))
                               (t (abbreviate-file-name file)))))
             (format "`%s:L%d%s`" label l1
                     (if (= l1 l2) "" (format "-L%d" l2))))
         (herdrel-format-region-context beg end))
       "\n\n"))))

(defun herdrel--dwim-open-draft (result draft)
  "Open `herdrel-compose' for the new terminal in RESULT with DRAFT."
  (let ((address (car-safe result)))
    (when (and draft (stringp address))
      (herdrel-compose address draft))))

(defun herdrel--context ()
  "Return inferred launch defaults as a plist.
The keys are :machine, :cwd and :group.  Overview rows supply their own
machine and directory.  Project buffers use their project name as the
group, and other buffers use their directory base name."
  (herdrel-ensure-connected)
  (let* ((agents (derived-mode-p 'herdrel-agents-mode))
         (machines (derived-mode-p 'herdrel-machines-mode))
         (overview (or agents machines))
         (row-address (and agents (herdrel-terminal-at-point)))
         (vt-address (and (not overview) (herdrel-current-terminal)))
         (address (or row-address vt-address))
         (record (and address (car (herdrel-terminals :address address))))
         machine cwd group fallback-group)
    (when (and agents (not herdrel--state))
      (user-error "Herdrel terminal state is unavailable"))
    (cond
     (machines
      (let ((target (herdrel-machine-at-point)))
        (unless target (user-error "Select a machine row"))
        (setq machine (and (stringp target) target))))
     (agents
      (if row-address
          (setq machine (herdrel-address-machine row-address)
                cwd (herdrel--nonempty
                     (and record (herdrel-terminal-field record 'cwd))))
        (let ((target (herdrel-machine-at-point)))
          (setq machine (and (stringp target) target))))
      (unless cwd
        (setq fallback-group (herdrel--nonempty (herdrel-group-at-point)))))
     (t
      (let ((resolved (when herdrel-run-inherit-machine
                        (herdrel-current-machine))))
        (when (and herdrel-run-inherit-machine
                   (null resolved)
                   (file-remote-p default-directory))
          (user-error "No unique machine for %s; use C-u C-u to choose"
                      (file-remote-p default-directory)))
        (unless (eq resolved 'local)
          (setq machine resolved))
        (if (and vt-address herdrel-run-inherit-machine)
            (setq cwd (herdrel-current-directory))
          (let ((dir (if (and (file-remote-p default-directory)
                              (not herdrel-run-inherit-machine))
                         (expand-file-name "~/")
                       default-directory)))
            (setq cwd (herdrel--localname dir)))))))
    (unless group
      (setq group (or fallback-group
                      ;; Headings and blank rows in the Agents overview have
                      ;; no terminal cwd.  Keep the overview buffer's origin
                      ;; as the final launch-group fallback.
                      (herdrel--directory-group default-directory))))
    (let ((context (herdrel--location-context machine cwd)))
      (plist-put context :group
                 (herdrel--nonempty
                  (or group fallback-group (plist-get context :group)))))))

(defun herdrel--dwim-default-directory (policy &optional fallback)
  "Return the Emacs default directory inferred under POLICY.
POLICY is `current' for a shell or `agent' for an agent.  Convert a remote
Core cwd back to its TRAMP path when possible.  Use FALLBACK, or the current
`default-directory', when no usable directory can be inferred."
  (let* ((context (condition-case nil
                      (herdrel--context)
                    (user-error nil)))
         (dir (herdrel--project-directory
               (plist-get context :machine)
               (herdrel--context-cwd context policy))))
    (file-name-as-directory
     (expand-file-name (or (herdrel--nonempty dir)
                           (herdrel--nonempty fallback)
                           default-directory)))))

(defun herdrel--all-args-prefix-p ()
  "Return non-nil when the prefix argument asks for all launch prompts.
A single `C-u' prompts only for the working directory; `C-u C-u' and
larger numeric prefixes prompt for all four launch arguments."
  (and current-prefix-arg
       (>= (prefix-numeric-value current-prefix-arg) 16)))

(defun herdrel--read-cwd-args (&optional policy)
  "Prompt for the working directory using inferred launch defaults.
POLICY is `current' by default; `agent' applies the agent root policy.
Return a keyword plist with the inferred `:machine' and the chosen
`:cwd' so the caller does not need to re-read the context."
  (let* ((context (condition-case nil
                      (herdrel--context)
                    (user-error nil)))
         (machine (plist-get context :machine))
         (default-cwd (herdrel--context-cwd context (or policy 'current))))
    (herdrel--dismiss-popup-frame)
    (list :machine machine
          :cwd (herdrel--dwim-read-cwd machine default-cwd))))

(defun herdrel--read-all-args (&optional policy)
  "Prompt for all four launch arguments in order.
POLICY controls the inferred directory default as in
`herdrel--read-cwd-args'.
Return (MACHINE GROUP CWD LINE).  Use inferred context values as the
default directory when the chosen machine matches the context."
  (herdrel-ensure-connected)
  (let* ((context (condition-case nil
                      (herdrel--context)
                    (user-error nil)))
         (context-machine (plist-get context :machine))
         (context-cwd (herdrel--context-cwd context (or policy 'current))))
    (herdrel--dismiss-popup-frame)
    (let* ((machine (herdrel-read-machine))
           (group (herdrel-read-group "Group (optional): "))
           (default-cwd (and (equal (or machine "") (or context-machine ""))
                             context-cwd))
           (cwd (herdrel--dwim-read-cwd machine default-cwd))
           (line (herdrel-read-command machine)))
      (list machine group cwd line))))

(defun herdrel-run-terminal-at (context)
  "Start a shell using normalized location CONTEXT.
CONTEXT is produced by `herdrel--location-context'."
  (herdrel-run-dwim
   :machine (plist-get context :machine)
   :group (plist-get context :group)
   :cwd (herdrel--context-cwd context 'current)
   :line nil))

(defun herdrel-run-agent-at (context &optional command)
  "Start an agent using normalized location CONTEXT.
Apply the project-root exception policy in one place.  COMMAND overrides
`herdrel-agent-command' when non-nil."
  (herdrel-run-dwim
   :machine (plist-get context :machine)
   :group (plist-get context :group)
   :cwd (herdrel--context-cwd context 'agent)
   :line (herdrel--agent-command-line
          (or command herdrel-agent-command ""))))

;;;###autoload
(defun herdrel-run-dwim (&rest args)
  "Start a terminal with inferred launch defaults and optional overrides.
ARGS is either a keyword plist accepting `:machine', `:group', `:cwd',
`:line' and `:draft', or the positional MACHINE GROUP CWD LINE list
used by `herdrel-run'.  Omitted values come from the current buffer or
selected row.  The directory stays at the inferred cwd; the group uses
the project name or the directory name.  Explicit nil in keyword
form overrides a field.  When `:draft' is non-nil, open a compose buffer
prefilled with that text after launching.  With `C-u', prompt only for
the working directory; with `C-u C-u', prompt for all four values."
  (interactive
   (cond
    ((herdrel--all-args-prefix-p)
     (herdrel--read-all-args))
    (current-prefix-arg
     (herdrel--read-cwd-args))
    (t nil)))
  (let (machine group cwd line draft machine-p group-p cwd-p line-p)
    (cond
     ((or (null args) (keywordp (car args)))
      (when (cl-oddp (length args))
        (user-error "Odd number of launch keyword arguments"))
      (cl-loop for (key value) on args by #'cddr
               do (pcase key
                    (:machine (setq machine value machine-p t))
                    (:group (setq group value group-p t))
                    (:cwd (setq cwd value cwd-p t))
                    (:line (setq line value line-p t))
                    (:draft (setq draft value))
                    (_ (user-error "Unknown launch keyword %s" key)))))
     (t
      (when (> (length args) 4)
        (user-error "Too many launch arguments"))
      (setq machine (nth 0 args) group (nth 1 args)
            cwd (nth 2 args) line (nth 3 args)
            machine-p (not (null (nth 0 args)))
            group-p (not (null (nth 1 args)))
            cwd-p (not (null (nth 2 args)))
            line-p (>= (length args) 4))))
    (let* ((overview (or (derived-mode-p 'herdrel-agents-mode)
                         (derived-mode-p 'herdrel-machines-mode)))
           (need-context (or (not machine-p) (not cwd-p)))
           (context (when need-context (herdrel--context)))
           (context-machine (plist-get context :machine)))
      (when (and overview need-context)
        (herdrel--dismiss-popup-frame))
      (when machine-p
        (setq machine (herdrel--nonempty machine)))
      (unless machine-p
        (setq machine context-machine))
      (when (and machine-p (not cwd-p)
                 (not (equal (or machine "") (or context-machine ""))))
        (setq cwd-p t
              cwd nil))
      (unless cwd-p
        (setq cwd (plist-get context :cwd)))
      (when (and cwd (stringp cwd) (not (herdrel--nonempty cwd)))
        (setq cwd nil))
      (unless group-p
        (if (or (and cwd-p (null cwd)) (and machine-p (null cwd)))
            (setq group nil)
          (setq group (plist-get context :group))))
      (when (and cwd-p (herdrel--nonempty cwd) (not group-p))
        (let* ((local (herdrel--localname cwd))
               (dir (herdrel--project-directory machine local))
               (proj (and dir (herdrel--project dir))))
          (setq group (or (and proj (cdr proj))
                          (herdrel--directory-name local)))))
      (unless line-p
        (setq line nil))
      (let ((result (herdrel-run machine group cwd line)))
        (herdrel--dwim-open-draft result draft)
        result))))

;;;###autoload
(defun herdrel-run-terminal-dwim ()
  "Start a terminal using inferred defaults without prompting.
Infer the machine and directory from the current buffer or selected
overview row.  Keep the current directory, use the project name or
directory name as the logical group, and start the default shell.  With
`C-u', prompt only for the working directory; with `C-u C-u', prompt for
machine, group, directory and command."
  (interactive)
  (cond
   ((herdrel--all-args-prefix-p)
    (apply #'herdrel-run (herdrel--read-all-args 'current)))
   (current-prefix-arg
    (apply #'herdrel-run-dwim (herdrel--read-cwd-args 'current)))
   (t
    (herdrel-run-terminal-at (herdrel--context)))))

;;;###autoload
(defun herdrel-run-agent-dwim (&optional draft)
  "Start `herdrel-agent-command' using inferred defaults.
Infer the machine and group like `herdrel-run-terminal-dwim', but start
at the project root unless it is in
`herdrel-agent-project-root-exceptions'.
When the region is active or DRAFT is non-nil, launch the agent and
open `herdrel-compose' prefilled with the formatted region or DRAFT.
With `C-u', prompt only for the working directory while keeping the
default agent; with `C-u C-u', prompt for machine, group, directory and
command instead."
  (interactive (list (herdrel--dwim-region-draft)))
  (cond
   ((herdrel--all-args-prefix-p)
    (let ((result (apply #'herdrel-run (herdrel--read-all-args 'agent))))
      (herdrel--dwim-open-draft result draft)
      result))
   (t
    (let ((agent-line (herdrel--agent-command-line
                       (or herdrel-agent-command ""))))
      (if current-prefix-arg
          (apply #'herdrel-run-dwim
                 (append (herdrel--read-cwd-args 'agent)
                         (list :line agent-line :draft draft)))
        (let ((result (herdrel-run-agent-at (herdrel--context))))
          (herdrel--dwim-open-draft result draft)
          result))))))

;;;###autoload
(defun herdrel--install-keys ()
  "Bind `n' and `N' in the overviews to the dwim launchers."
  (dolist (map (list herdrel-agents-mode-map herdrel-machines-mode-map))
    (keymap-set map "T" #'herdrel-run-template) ;old T
    (keymap-set map "t" #'herdrel-run-terminal-dwim)
    (keymap-set map "TAB" #'herdrel-ui--agents-toggle-all)
    (keymap-set map "<tab>" #'herdrel-ui--agents-toggle-all)
    (keymap-set map "a" #'herdrel-run-agent-dwim))
  (keymap-set herdrel-command-map "T" #'herdrel-run-template) ;old t
  (keymap-set herdrel-command-map "t" #'herdrel-run-terminal-dwim)
  (keymap-set herdrel-command-map "a" #'herdrel-run-agent-dwim))

;;;###autoload (with-eval-after-load 'herdrel-ui (herdrel--install-keys))

(provide 'lazy-herdrel)
;;; lazy-herdrel.el ends here
