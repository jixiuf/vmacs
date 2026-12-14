;;; lazy-herdrel.el --- dwim launch commands for herdrel -*- lexical-binding: t; -*-

;;; Commentary:

;; Two launch commands for herdrel that infer everything instead of asking:
;;
;;   `herdrel-run-terminal-dwim'  start a shell (bound to n in the overviews)
;;   `herdrel-run-agent-dwim'     start `herdrel-agent-command' (bound to N)
;;
;; Machine and directory come from the current buffer, the TRAMP mapping or
;; the overview row at point; the directory prefers the `project.el' root.
;; The logical group defaults to the project name, else the directory name,
;; so a terminal started in ~/repos/herdr-android belongs to group
;; `herdr-android'.  With a prefix argument they prompt for all four values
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

(defun herdrel--context ()
  "Return inferred launch defaults as a plist.
The keys are :machine, :cwd and :group.  Overview rows supply their own
machine and directory, project roots supply the working directory and
group, and other buffers use their directory base name as the group."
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
          (user-error "No unique machine for %s; use C-u to choose"
                      (file-remote-p default-directory)))
        (unless (eq resolved 'local)
          (setq machine resolved))
        (if (and vt-address herdrel-run-inherit-machine)
            (setq cwd (herdrel-current-directory))
          (let* ((dir (if (and (file-remote-p default-directory)
                               (not herdrel-run-inherit-machine))
                          (expand-file-name "~/")
                        default-directory))
                 (proj (herdrel--project dir)))
            (if proj
                (setq cwd (herdrel--localname (car proj))
                      group (cdr proj))
              (setq cwd (herdrel--localname dir))))))))
    (when (and cwd (not group))
      (let* ((dir (herdrel--project-directory machine cwd))
             (proj (and dir (herdrel--project dir))))
        (setq group (or (and proj (cdr proj))
                        (herdrel--directory-name cwd)))))
    (unless group
      (setq group fallback-group))
    (list :machine machine :cwd cwd :group (herdrel--nonempty group))))

(defun herdrel--read-all-args ()
  "Prompt for all four launch arguments in order.
Return (MACHINE GROUP CWD LINE).  Use inferred context values as the
default directory when the chosen machine matches the context."
  (herdrel-ensure-connected)
  (let* ((context (condition-case nil
                      (herdrel--context)
                    (user-error nil)))
         (context-machine (plist-get context :machine))
         (context-cwd (plist-get context :cwd)))
    (herdrel--dismiss-popup-frame)
    (let* ((machine (herdrel-read-machine))
           (group (herdrel-read-group "Group (optional): "))
           (default-cwd (and (equal (or machine "") (or context-machine ""))
                             context-cwd))
           (cwd (if (stringp machine)
                    (herdrel-read-directory machine)
                  (let ((base (or (and (stringp default-cwd)
                                       (not (file-remote-p default-cwd))
                                       default-cwd)
                                  (and (not (file-remote-p default-directory))
                                       default-directory)
                                  (expand-file-name "~/"))))
                    (herdrel--nonempty
                     (read-directory-name "Working directory: "
                                          (file-name-as-directory
                                           (expand-file-name base))
                                          nil t)))))
           (line (herdrel-read-command machine)))
      (list machine group cwd line))))

;;;###autoload
(defun herdrel-run-dwim (&rest args)
  "Start a terminal with inferred launch defaults and optional overrides.
ARGS is either a keyword plist accepting `:machine', `:group', `:cwd'
and `:line', or the positional MACHINE GROUP CWD LINE list used by
`herdrel-run'.  Omitted values come from the current buffer or selected
row.  The directory prefers the `project.el' root; the group uses the
project name or the directory name.  Explicit nil in keyword form
overrides a field.  With a prefix argument, prompt for all four values."
  (interactive
   (when current-prefix-arg
     (herdrel--read-all-args)))
  (let (machine group cwd line machine-p group-p cwd-p line-p)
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
      (herdrel-run machine group cwd line))))

;;;###autoload
(defun herdrel-run-terminal-dwim ()
  "Start a terminal using inferred defaults without prompting.
Infer the machine and directory from the current buffer or selected
overview row.  Use the project name or directory name as the logical
group and start the default shell.  With a prefix argument, prompt for
machine, group, directory and command."
  (interactive)
  (if current-prefix-arg
      (apply #'herdrel-run (herdrel--read-all-args))
    (herdrel-run-dwim)))

;;;###autoload
(defun herdrel-run-agent-dwim ()
  "Start `herdrel-agent-command' using inferred defaults.
Infer machine, directory and group like `herdrel-run-terminal-dwim'.
With a prefix argument, prompt for machine, group, directory and
command instead of using the default agent."
  (interactive)
  (if current-prefix-arg
      (apply #'herdrel-run (herdrel--read-all-args))
    (herdrel-run-dwim :line (or (and (boundp 'herdrel-agent-command)
                                     (stringp herdrel-agent-command)
                                     herdrel-agent-command)
                                ""))))

;;;###autoload
(defun herdrel--install-keys ()
  "Bind `n' and `N' in the overviews to the dwim launchers."
  (dolist (map (list herdrel-agents-mode-map herdrel-machines-mode-map))
    (keymap-set map "T" #'herdrel-run-template) ;old T
    (keymap-set map "t" #'herdrel-run-terminal-dwim)
    (keymap-set map "a" #'herdrel-run-agent-dwim))
  (keymap-set herdrel-command-map "T" #'herdrel-run-template) ;old t
  (keymap-set herdrel-command-map "t" #'herdrel-run-terminal-dwim)
  (keymap-set herdrel-command-map "a" #'herdrel-run-agent-dwim))

;;;###autoload (with-eval-after-load 'herdrel-ui (herdrel--install-keys))

(provide 'lazy-herdrel)
;;; lazy-herdrel.el ends here
