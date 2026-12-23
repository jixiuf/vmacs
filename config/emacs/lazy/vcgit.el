;;; vcgit.el --- VC Git extensions for vc-dir  -*- lexical-binding: t; -*-

;; This package enhances `vc-dir' for Git repositories with Magit-like features:
;; - Unpulled commit log shown inline (inserted into buffer header)
;; - Recent branch commit log shown inline (inserted into buffer header)
;; - Uses Emacs 31's built-in outgoing (unpushed) count
;; - TODO/FIXME search displayed in the footer (`vcgit-show-todos')
;; - outline-minor-mode for folding sections

;; Requirements: Emacs 31+
;;
;; Usage:
;;   (with-eval-after-load 'vc-dir (vcgit-global-minor-mode 1))

;;; Code:

;; Declare functions to avoid byte-compiler warnings, without
;; triggering eager macro-expansion cycles.  vc-dir is guaranteed
;; to be loaded before vcgit.el (via `with-eval-after-load').
(eval-when-compile
  (declare-function vc-git--branch-remotes "vc-git")
  (declare-function vc-git-working-branch "vc-git")
  (declare-function vc-git-expanded-log-entry "vc-git")
  (declare-function log-view-toggle-entry-display "log-view")
  (declare-function ewoc-get-hf "ewoc")
  (declare-function ewoc-set-hf "ewoc" (ewoc header footer))
  (declare-function outline-next-visible-heading "outline")
  (declare-function outline-previous-visible-heading "outline"))

;;; Customization

(defgroup vcgit nil
  "VC Git extension."
  :group 'vc)

(defcustom vcgit-log-commit-count 12
  "How many recent commits to show in Unpulled/Recent headers."
  :group 'vcgit
  :type 'number)

(defcustom vcgit-outline-regexp
  "\\(^ +.+/$\\)\\|\\(^[^* \t\n].*:$\\)\\|\\(Stash\\)"
  "Regexp for `outline-regexp' in `vc-dir-mode' buffers."
  :group 'vcgit
  :type 'string)

(defcustom vcgit-outline-level2-regexp
  "\\(?:^ +.+?/.+/\\)\\|\\(?:^[^:]+::\\)"
  "Regexp for level-2 outline headings in `vc-dir-mode'."
  :group 'vcgit
  :type 'string)

(defcustom vcgit-show-todos nil
  "Whether to search TODO/FIXME items and show them in the vc-dir footer.
Requires `rg' (ripgrep).  Set to nil to skip the search entirely;
a `vc-dir-refresh' then clears any previously shown section."
  :group 'vcgit
  :type 'boolean)

(defface vcgit-todo-face
  '((t (:foreground "Red" :box (:line-width 2 :color "grey75"
                                :style released-button)
        :height 1.2 :inherit default)))
  "Face used to highlight TODO/FIXME in the vc-dir footer."
  :group 'vcgit)


;;; Git utility functions

(defun vcgit--tracking-branch (&optional branch)
  "Return the upstream tracking branch (e.g. \"origin/main\"), or nil.
Uses the built-in `vc-git--branch-remotes'."
  (cdr (assq 'upstream (vc-git--branch-remotes branch))))

(defun vcgit--branch-remote (branch)
  "Return the remote name for BRANCH (e.g. \"origin\"), or nil.
Looks up the upstream via `vc-git--branch-remotes' and extracts
the remote portion."
  (when-let* ((upstream (vcgit--tracking-branch branch)))
    (car (split-string upstream "/"))))


;;; Outline

(defun vcgit--outline-level ()
  "Return outline level (1 or 2) for the current match."
  (if (string-match-p vcgit-outline-level2-regexp (match-string 0))
      2 1))

(defun vcgit--goto-stage ()
  "Move point to the staging area header."
  (goto-char (point-min))
  (when (re-search-forward "^[ ]+./$" nil t)
    (goto-char (point-at-bol))))


;;; Header log insertion
;;
;; Unlike overlay `after-string' (which is virtual text the cursor
;; can't reach), we insert commit logs as actual buffer text by
;; appending to the ewoc header string.  This way the cursor can move
;; into the log area and keyboard bindings (RET, etc.) work.

(defun vcgit--append-to-header (text)
  "Append TEXT after the vc-dir ewoc header text.
Inserts directly into the buffer without using `ewoc-set-hf',
so existing overlays on the header (like the Outgoing count) are preserved."
  (save-excursion
    (goto-char (point-min))
    (let* ((header-len (length (car (ewoc-get-hf vc-ewoc))))
           (pos (+ (point) header-len))
           (inhibit-read-only t))
      (goto-char pos)
      (insert text))))

(defun vcgit--format-log-section (title count body keymap)
  "Format a log section with TITLE, COUNT, BODY, and KEYMAP.
The BODY string already has font-lock faces from the temp buffer;
we add keymap and mouse-face on top without overwriting them."
  (add-text-properties 0 (length body)
                       `(keymap ,keymap)
                       body)
  (concat
   (propertize (if count
                   (format "%s(%d):" title count)
                 (format "%s:" title))
               'face 'vc-dir-header)
   "\n"
   body
   "\n"))

(defvar-local vcgit--refresh-gen 0
  "Generation counter, incremented on each deferred refresh.
Async processes capture the value at spawn time; their sentinels
drop the result unless it still matches.  This prevents sections
inserted twice when a refresh (which erases and rebuilds the
buffer) lands while a previous refresh's git log is still running.");;

(defun vcgit--gen-current-p (buf gen)
  "Return non-nil if GEN is still the current refresh generation of BUF."
  (and (buffer-live-p buf)
       (eq (buffer-local-value 'vcgit--refresh-gen buf) gen)))

(defun vcgit--run-git-log (buf args vcdir-buf section-title count-p gen)
  "Run `git log' with ARGS into BUF, then insert result into VCDIR-BUF.
Uses `start-file-process' so that for remote (Tramp) vc-dir buffers
`git' runs on the remote host.  GEN is the refresh generation at
spawn time; the result is discarded if VCDIR-BUF has been refreshed
since."
  (let ((default-directory (with-current-buffer vcdir-buf
                             default-directory))
        (process-connection-type nil)   ; pipe, not pty (no pager)
        ;; Bound before spawning so any error path can refer to it.
        (proc nil))
    (with-current-buffer buf
      (condition-case err
          (progn
            (setq proc (apply #'start-file-process "vcgit-log" buf
                              "git" "--no-pager" "log" "--no-color"
                              "--graph"
                              "--decorate"
                              "--date=short"
                              (format "--pretty=tformat:%s"
                                      (car vc-git-root-log-format))
                              "--abbrev-commit"
                              "-n" (number-to-string vcgit-log-commit-count)
                              args))
            (set-process-query-on-exit-flag proc nil)
            (set-process-sentinel
             proc
             (lambda (proc _event)
               ;; A sentinel can also fire on non-termination events
               ;; (e.g. a Tramp connection change) while the process is
               ;; still live; act only once it is really gone.
               (when (not (process-live-p proc))
                 (vcgit--log-finish buf vcdir-buf section-title count-p gen)))))
        (error
         ;; `start-file-process' failed; BUF was created by the caller,
         ;; so it has to be killed here to avoid leaking a hidden buffer.
         (message "vcgit: git log start-process failed: %S" err)
         (kill-buffer buf))))))

(defun vcgit--log-finish (buf vcdir-buf section-title count-p gen)
  "Insert the git log output in BUF into VCDIR-BUF.
SECTION-TITLE, COUNT-P and GEN are as in `vcgit--run-git-log'.  BUF
is killed afterwards; the result is skipped when VCDIR-BUF has been
refreshed since GEN was captured."
  (condition-case err
      (unwind-protect
          (with-demoted-errors "vcgit: %S"
            (when (vcgit--gen-current-p vcdir-buf gen)
              (with-current-buffer buf
                ;; Apply faces manually using the regex and specs from
                ;; `vc-git-root-log-format'. Each spec is (GROUP FACE ...).
                (let ((re (nth 1 vc-git-root-log-format))
                      (specs (nth 2 vc-git-root-log-format)))
                  (goto-char (point-min))
                  (while (re-search-forward re nil t)
                    (dolist (spec specs)
                      (let ((grp (car spec))
                            (face (eval (nth 1 spec) t)))
                        (when (and grp face (facep face)
                                   (match-beginning grp))
                          (put-text-property
                           (match-beginning grp)
                           (match-end grp)
                           'face face))))))
                (let ((total (count-lines (point-min) (point-max))))
                  (unless (zerop total)
                    (let* ((shown (min vcgit-log-commit-count total))
                           (body (buffer-substring
                                  (point-min)
                                  (save-excursion
                                    (goto-char (point-min))
                                    (line-end-position shown)))))
                      (with-current-buffer vcdir-buf
                        (vcgit--append-to-header
                         (vcgit--format-log-section
                          section-title
                          (and count-p shown)
                          body
                          log-view-mode-map)))))))))
        (when (buffer-live-p buf)
          (kill-buffer buf)))
    (quit (message "vcgit: git log interrupted: %S" err))))

(defun vcgit--async-unpulled (gen)
  "Start async computation of the unpulled commit log for generation GEN."
  (when-let* ((tracking (vcgit--tracking-branch)))
    (vcgit--run-git-log
     (generate-new-buffer " *vcgit-unpulled*" t)
     (list (format "HEAD..%s" tracking))
     (current-buffer)
     "Unpulled" t gen)))

(defun vcgit--async-recent (gen)
  "Start async computation of the recent branch commit log for generation GEN."
  (when-let* ((branch (vc-git-working-branch)))
    (vcgit--run-git-log
     (generate-new-buffer " *vcgit-recent*" t)
     (list branch)
     (current-buffer)
     (format "Recent(%s)" branch) nil gen)))


;;; TODO footer

(defvar-keymap vcgit-todo-map
  "RET" #'vcgit-todo-open-file-at-line)

(defun vcgit-todo-open-file-at-line ()
  "Open the TODO file at the reported line number.
The buffer format mirrors `rg --line-number' output after
`vcgit--todo-finish' processing:
  - File header lines end with `::' (e.g., \"src/foo.el::\")
  - Match lines have the form \"LINENUM:TODO: message\"
We extract the line number from the current line and search
backward for the nearest `::' header to get the file path."
  (interactive)
  (let ((line (string-trim (thing-at-point 'line t))))
    ;; Skip file/dir header lines (they end with ::).
    (unless (string-suffix-p "::" line)
      (let (filepath linenum)
        ;; Extract line number from current line: "42:TODO: message" -> 42.
        (when (string-match "\\`\\([0-9]+\\):" line)
          (setq linenum (string-to-number (match-string 1 line))))
        ;; Walk backward to find the nearest file header line.
        (save-excursion
          (goto-char (point-at-bol))
          (when (re-search-backward "^\\(.+\\)::$" nil t)
            (setq filepath (match-string 1))))
        (when (and filepath linenum (> linenum 0))
          (find-file (expand-file-name filepath default-directory))
          (goto-char (point-min))
          (forward-line (1- linenum)))))))

(defvar-local vcgit--todo-section nil
  "Exact string this package appended to the ewoc footer, or nil.
The section lives in the ewoc footer itself, so `vc-dir-refresh',
which calls `vc-dir--set-header' with RESET-FOOTER, removes it for
free: `ewoc--refresh-node' deletes the whole [footer, point-max)
region.  That is the same mechanism that keeps the Unpulled/Recent
sections (inserted right after the header) from accumulating, so no
bookkeeping of our own is needed.  This string only exists so that a
re-run can strip its own previous copy instead of appending twice.")

(defun vcgit--todo-set (text)
  "Install TODO section TEXT at the head of this buffer's ewoc footer.
TEXT nil or empty only removes the previous section.  Any other
footer content (e.g. the `vc-dir-process-output-limit' button) is
preserved and kept after the section.  Does nothing unless the
current buffer still looks like a Git vc-dir buffer."
  (when (and (eq (bound-and-true-p vc-dir-backend) 'Git)
             (bound-and-true-p vc-ewoc))
    (let* ((footer (cdr (ewoc-get-hf vc-ewoc)))
           (base (if (and vcgit--todo-section
                          (string-prefix-p vcgit--todo-section footer))
                     (substring footer (length vcgit--todo-section))
                   footer))
           (section (if (and text (> (length text) 0))
                        (concat "\n"
                                (propertize "TODOs:" 'face 'vc-dir-header)
                                "\n" text)
                      ""))
           (inhibit-read-only t))
      (setq vcgit--todo-section (and (> (length section) 0) section))
      (ewoc-set-hf vc-ewoc nil (concat section base)))))

(defun vcgit--todo-finish (buf curbuf)
  "Process TODO rg output in BUF and install it into CURBUF's footer."
  (when (and (buffer-live-p buf) (buffer-live-p curbuf))
    (with-current-buffer buf
      (condition-case nil
          (progn
            (require 'compile)
            (font-lock-add-keywords
             nil
             '(("\\<\\([0-9]+\\):" 1 'compilation-line-number prepend)
               ("^\\([^:]+\\)::$" 1 'compilation-info prepend)
               ("\\<\\(FIXME\\|TODO\\|Todo\\|HACK\\|todo\\):" 1
                'vcgit-todo-face prepend)))
            (goto-char (point-min))
            (while (re-search-forward "^\\([^:]+?\\)$" nil t)
              (replace-match "\\&::"))
            (font-lock-ensure)
            (let* ((total (count-lines (point-min) (point-max)))
                   (lines (min 500 total))
                   (results (if (> total 0)
                                (buffer-substring
                                 (point-min)
                                 (save-excursion
                                   (goto-char (point-min))
                                   (line-end-position lines)))
                              "")))
              (with-current-buffer curbuf
                (vcgit--todo-set
                 (if (> (length results) 0)
                     (propertize results 'keymap vcgit-todo-map)
                   ""))
                (vcgit--goto-stage))))
        (error (message "vcgit: todo output processing error"))))))

(defun vcgit-dir--todo (gen)
  "Search for TODO/FIXME items and display them in the vc-dir footer.
No-op when `vcgit-show-todos' is nil.  Uses `start-file-process' so
remote (Tramp) directories run `rg' on the remote host (the trailing
t in `executable-find' asks for a remote search).  Skips when `rg'
is unavailable there.  GEN is the refresh generation at spawn time;
the result is dropped if the vc-dir buffer has been refreshed since."
  (when vcgit-show-todos
    (if (executable-find "rg" t)
        (let* ((default-directory (expand-file-name default-directory))
               ;; Fresh hidden buffer per run: `start-file-process' reuses
               ;; an existing buffer without erasing it, so a fixed name
               ;; would accumulate output across refreshes.
               (buf (generate-new-buffer " *vc-todo*"))
               (curbuf (current-buffer))
               ;; Bound before spawning so the handler below can always
               ;; refer to it: if `start-file-process' itself signals,
               ;; `proc' would otherwise be an unbound lexical variable
               ;; and the handler would fail with `void-variable proc'.
               (proc nil))
          (condition-case err
              (progn
                (setq proc (start-file-process "vc-todo" buf
                                               "rg" "--line-number"
                                               "--max-filesize=1M"
                                               "-g" "!*.git*"
                                               "TODO:|FIXME:" "."))
                (set-process-query-on-exit-flag proc nil)
                (set-process-sentinel
                 proc
                 (lambda (proc _ev)
                   ;; A sentinel can also fire on non-termination events
                   ;; (e.g. a Tramp connection change) while rg is still
                   ;; running; act only once the process is really gone.
                   ;; `process-live-p' covers exit/signal/closed/failed,
                   ;; unlike a hand-written status list.
                   (when (not (process-live-p proc))
                     (when (vcgit--gen-current-p curbuf gen)
                       (vcgit--todo-finish (process-buffer proc) curbuf))
                     (let ((kill-buffer-query-functions nil))
                       (when (buffer-live-p (process-buffer proc))
                         (kill-buffer (process-buffer proc))))))))
            (error
             (message "vcgit: todo start-process failed: %S" err)
             (let ((kill-buffer-query-functions nil))
               (when (process-live-p proc)
                 (delete-process proc))
               (when (buffer-live-p buf)
                 (kill-buffer buf))))))
      (message "vcgit: skip TODO search (no rg available)"))))


;;; Outline setup

(defun vcgit--setup-outline ()
  "Configure outline-minor-mode for `vc-dir-mode'."
  (setq-local outline-regexp vcgit-outline-regexp)
  (setq-local outline-level #'vcgit--outline-level)
  (setq outline-minor-mode-cycle t)
  (setq outline-minor-mode-cycle-filter 'bolp)
  (setq outline-minor-mode-use-buttons 'in-margins)
  (outline-minor-mode))

(defun vcgit--setup-log-view ()
  "Set up log-view variables so keybindings work on header log text.
When `log-view-mode-map' commands (like \[log-view-diff]) run
in the vc-dir buffer, they need these variables to locate the
VC backend and fileset."
  (require 'log-view)
  (setq-local log-view-vc-backend vc-dir-backend)
  (setq-local log-view-vc-fileset (list default-directory))
  (setq-local log-view-file-re regexp-unmatchable)
  (setq-local log-view-per-file-logs nil)
  ;; Match short-format commit lines (e.g., "abc123f Author: msg").
  (setq-local log-view-message-re (cadr vc-git-root-log-format))
  ;; Enable expanding/collapsing short log entries via RET.
  (require 'vc-git)
  (setq-local log-view-expanded-log-entry-function
              #'vc-git-expanded-log-entry))


;;; Refresh hook

(defconst vcgit--tramp-retry-delay 1.0
  "Seconds to wait before (re)trying vcgit Tramp operations.
Used when the Tramp connection is still locked, e.g. vc-git's
dir-status callback chain is still running on it.")

(defun vcgit--tramp-busy-p ()
  "Return non-nil when the Tramp connection for `default-directory'
is locked and a synchronous Tramp call would re-enter it.
Synchronous re-entry signals `Forbidden reentrant call of Tramp',
which kills the connection and cascades into `Wrong type argument:
stringp nil' from `tramp-signal-hook-function'."
  (when-let* ((remote (file-remote-p default-directory))
              (proc (ignore-errors
                      (tramp-get-connection-process
                       (tramp-dissect-file-name default-directory)))))
    (tramp-get-connection-property proc "locked")))

(defvar-local vcgit--refresh-timer nil
  "Pending deferred-refresh timer of this vc-dir buffer, or nil.
Kept so a new refresh can cancel a still-pending one; otherwise
two stacked timers each spawn their own git log and both sentinels
append their section, duplicating Recent/Unpulled/TODOs.");;

(defun vcgit--dir-refresh ()
  "Run after each vc-dir refresh to insert async log sections.

`vc-dir-refresh-hook' runs inside the vc-git dir-status process
sentinel (`vc-exec-after').  For remote (Tramp) vc-dir buffers that
sentinel executes while the Tramp connection may still be locked, so
any synchronous Tramp call from here (`vc-git-working-branch',
`vc-git--branch-remotes', `executable-find') would signal
`Forbidden reentrant call of Tramp' and corrupt the connection.
Defer the actual work with a timer so it runs after the Tramp
callback has unwound; `vcgit--dir-refresh-deferred' additionally
retries while the connection is still locked.

A still-pending timer from a previous refresh is cancelled first,
so rapid successive refreshes only schedule one deferred run."
  (when (eq vc-dir-backend 'Git)
    (when vcgit--refresh-timer
      (cancel-timer vcgit--refresh-timer))
    (setq vcgit--refresh-timer
          (run-at-time vcgit--tramp-retry-delay nil
                       #'vcgit--dir-refresh-deferred (current-buffer)))))

(defun vcgit--dir-refresh-deferred (buf &optional retries)
  "Insert async log/todo sections for vc-dir buffer BUF.
Runs from a timer, outside any Tramp callback; see
`vcgit--dir-refresh'.  No-ops when BUF is dead, no longer a Git
vc-dir buffer, or vcgit has been disabled in the meantime.  When
the Tramp connection is still locked, reschedules itself (up to 10
times) instead of re-entering Tramp."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (setq vcgit--refresh-timer nil)
      (when (and (eq vc-dir-backend 'Git)
                 (bound-and-true-p vcgit-minor-mode))
        (if (vcgit--tramp-busy-p)
            (if (< (or retries 0) 10)
                (setq vcgit--refresh-timer
                      (run-at-time vcgit--tramp-retry-delay nil
                                   #'vcgit--dir-refresh-deferred
                                   buf (1+ (or retries 0))))
              (message "vcgit: Tramp still busy, skipping async sections"))
          ;; New generation: results from async processes spawned by
          ;; older refreshes are now stale and will be dropped.
          (setq vcgit--refresh-gen (1+ vcgit--refresh-gen))
          (let ((gen vcgit--refresh-gen))
            (dolist (spawn (list #'vcgit--async-unpulled
                                 #'vcgit--async-recent
                                 #'vcgit-dir--todo))
              ;; Each section spawns independently: a failure in one
              ;; (e.g. a dying Tramp connection) must not skip the rest.
              (condition-case err
                  (funcall spawn gen)
                (error (message "vcgit: %S failed: %S" spawn err))
                (quit (message "vcgit: %S interrupted" spawn))))))))))

;;; vc-git dir-status callback workaround
;;
;; `vc-git-after-dir-status-stage' runs inside the dir-status process
;; sentinel/filter; on Tramp that context can hold the main connection
;; locked while a *synchronous* call (`vc-git--empty-db-p' ->
;; `git rev-parse --verify HEAD') re-enters it.  That signals
;; "Forbidden reentrant call of Tramp", kills the connection and
;; cascades into "Wrong type argument: stringp nil".  Detect the lock
;; and skip the synchronous call, assuming a non-empty repository so
;; the next stage stays `diff-index'.
(defun vcgit--empty-db-p-around (orig-fun)
  "Call ORIG-FUN unless the Tramp connection is locked."
  (if (vcgit--tramp-busy-p)
      nil
    (funcall orig-fun)))

(defun vcgit--enable-vc-git-workaround ()
  "Install the Tramp workaround for vc-git's dir-status callback."
  (advice-add 'vc-git--empty-db-p :around #'vcgit--empty-db-p-around))

(defun vcgit--disable-vc-git-workaround ()
  "Remove the Tramp workaround for vc-git's dir-status callback."
  (advice-remove 'vc-git--empty-db-p #'vcgit--empty-db-p-around))


;;; RET dispatch for log and TODO sections
;;
;; The log text has `log-view-mode-map' as a `keymap' text property and
;; the TODO text has `vcgit-todo-map'.  We also install an :around advice
;; on `vc-dir-find-file' as a belt-and-suspenders: if the text-property
;; keymaps work (they should per `keymap' char-property priority in the
;; key-lookup order), they handle RET directly.  If not, the advice
;; inspects point and dispatches to the right command.  Everything else
;; (stash, file entries, directories) falls through to the original
;; `vc-dir-find-file'.

(defun vcgit--on-log-line-p ()
  "Return non-nil if point is on a log-entry line inserted by vcgit.
Checks for the `log-view-mode-map' keymap text property, which is
set only on the Unpulled/Recent commit log sections."
  (or (eq (get-char-property (point) 'keymap) log-view-mode-map)
      (eq (get-text-property (point) 'log-view-comment) t)))

(defun vcgit--on-todo-line-p ()
  "Return non-nil if point is on a TODO/FIXME result line.
Checks for the `vcgit-todo-map' keymap text property, which is
set only on the TODO search results."
  (eq (get-char-property (point) 'keymap) vcgit-todo-map))

(defvar-keymap vcgit-minor-mode-map)

(defun vcgit--find-file-advice (orig-fun &rest args)
  "Around-advice for `vc-dir-find-file'.
When `vcgit-minor-mode' is active in a Git vc-dir buffer, intercepts
RET on log and TODO lines.  Otherwise delegates to ORIG-FUN (which
handles stash, file entries, etc. correctly)."
  (if (and (bound-and-true-p vcgit-minor-mode)
           (eq vc-dir-backend 'Git))
      (cond
       ((vcgit--on-log-line-p) (log-view-toggle-entry-display))
       ((vcgit--on-todo-line-p) (vcgit-todo-open-file-at-line))
       (t (apply orig-fun args)))
    (apply orig-fun args)))

(define-minor-mode vcgit-minor-mode
  "Minor mode for vcgit enhancements in `vc-dir-mode'.
Managed by `vcgit-global-minor-mode' — not intended for direct use."
  :keymap vcgit-minor-mode-map)

;;; Minor mode

(defun vcgit--vc-dir-setup ()
  "Setup vcgit enhancements in the current `vc-dir' buffer."
  (when (eq vc-dir-backend 'Git)
    (condition-case nil
        (progn
          (vcgit--setup-outline)
          (vcgit--setup-log-view)
          (vcgit-minor-mode 1)
          (add-hook 'vc-dir-refresh-hook #'vcgit--dir-refresh nil t))
      (error (message "vcgit: setup error")))))

;;;###autoload
(define-minor-mode vcgit-global-minor-mode
  "Global minor mode for Git-specific enhancements in `vc-dir' buffers.

Adds unpulled/recent commit logs, TODO search, and outline-minor-mode.
Uses Emacs 31's built-in outgoing revision count.

Enable once in your config:
  (with-eval-after-load 'vc-dir (vcgit-global-minor-mode 1))"
  :global t
  :lighter nil
  (if vcgit-global-minor-mode
      (progn
        (with-eval-after-load 'vc-dir
          (define-key vc-dir-mode-map (kbd "M-n")
                      #'outline-next-visible-heading)
          (define-key vc-dir-mode-map (kbd "M-p")
                      #'outline-previous-visible-heading)
          (define-key vc-dir-mode-map (kbd "C-i") #'vc-diff))
        (with-eval-after-load 'log-view
          (define-key log-view-mode-map (kbd "C-i") #'log-view-diff))
        (with-eval-after-load 'vc-git
          (when vcgit-global-minor-mode
            (vcgit--enable-vc-git-workaround)))
        (advice-add 'vc-dir-find-file :around #'vcgit--find-file-advice)
        (add-hook 'vc-dir-mode-hook #'vcgit--vc-dir-setup))
    (vcgit--disable-vc-git-workaround)
    (advice-remove 'vc-dir-find-file #'vcgit--find-file-advice)
    (remove-hook 'vc-dir-mode-hook #'vcgit--vc-dir-setup)
    ;; Clean up refresh hooks and minor mode from existing vc-dir buffers.
    (dolist (buf (buffer-list))
      (when (buffer-local-value 'vc-dir-backend buf)
        (with-current-buffer buf
          (when vcgit--refresh-timer
            (cancel-timer vcgit--refresh-timer)
            (setq vcgit--refresh-timer nil))
          (remove-hook 'vc-dir-refresh-hook #'vcgit--dir-refresh t)
          (vcgit-minor-mode -1))))))

(provide 'vcgit)

;; Local Variables:
;; coding: utf-8
;; End:

;;; vcgit.el ends here.
