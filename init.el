; -*- lexical-binding: t; -*-

(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name
	"straight/repos/straight.el/bootstrap.el" user-emacs-directory))
      (bootstrap-version 5))
  (unless
      (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously "https://raw.githubusercontent.com/raxod502/straight.el/develop/install.el"
                                    'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

(require 'package)

(setq package-archives '(("gnu" . "https://elpa.gnu.org/packages/")
			 ("nongnu" . "https://elpa.nongnu.org/nongnu/")
			 ("melpa" . "https://melpa.org/packages/")))

;; Activate installed autoloads without parsing the package archive indexes.
;; Installation/update commands initialize and refresh metadata when needed.
(if (fboundp 'package-activate-all)
    (package-activate-all)
  (package-initialize))

(unless (package-installed-p 'use-package)
  (unless package-archive-contents
    (package-refresh-contents))
  (package-install 'use-package))

(require 'use-package)
(setq use-package-always-ensure t)

(setq evil-want-keybinding nil)
(setq package-enable-at-startup nil)

(use-package auto-package-update
  :commands (auto-package-update-now auto-package-update-maybe
				     auto-package-update-at-time)
  :custom
  (auto-package-update-hide-results t)
  (auto-package-update-delete-old-versions t))

(defun my/display-startup-time ()
  (message "Emacs loaded in %s with %d garbage collections."
           (format "%.2f seconds"
                   (float-time
                    (time-subtract after-init-time before-init-time)))
           gcs-done))

(add-hook 'emacs-startup-hook #'my/display-startup-time)

(let
    ((paths
      '(
        "/Applications/Maple 2022"
        "/Applications/Racket v8.7/bin"
        "/bin"
        "/Library/TeX/texbin"
        "/opt/homebrew/bin"
        "/opt/homebrew/sbin"
        "/opt/local/bin"
        "/opt/local/sbin"
        "/opt/X11/bin"
        "/sbin"
        "/System/Cryptexes/App/usr/bin"
        "/usr/bin"
        "/usr/local/bin"
        "/usr/local/MacGPG2/bin"
        "/usr/local/opt/cyrus-sasl/sbin"
        "/usr/local/opt/llvm/bin"
        "/usr/sbin"
        "/Users/typesarespaces/.cargo/bin"
        "/Users/typesarespaces/.config/emacs/bin"
        "/Users/typesarespaces/.config/tmux/scripts"
        "/Users/typesarespaces/.gem/ruby/2.7.0/bin"
        "/Users/typesarespaces/.ghcup/bin"
        "/Users/typesarespaces/.local/bin"
        "/Users/typesarespaces/.local/scripts"
        "/Users/typesarespaces/.local/share/pnpm"
        "/Users/typesarespaces/.oh-my-zsh/custom/plugins/forgit/bin"
        "/Users/typesarespaces/.opam/4.07.0/bin"
        "/Users/typesarespaces/.opam/system/bin"
        )))
  (setenv "PATH" (mapconcat 'identity paths ":"))
  (setq exec-path (append paths (list "." exec-directory))))

(use-package desktop
  :config
  (defvar workflow-dir "~/.config/jose-emacs/workflows/")
  (setq desktop-save-frames nil
        desktop-restore-frames nil)
  ;; Keep the dashboard across workflow switches: it is the buffer for new
  ;; tabs, and perspective.el refuses to kill the last buffer of a perspective.
  (add-to-list 'desktop-clear-preserve-buffers "\\*dashboard\\*")
  ;; Native compilation stalls if its log buffer dies while jobs are running.
  (add-to-list 'desktop-clear-preserve-buffers "\\*Async-native-compile-log\\*")
  ;; Kept outside workflow-dir, which is tracked by git.
  (defvar my/last-session-file
    (expand-file-name "var/last-session" user-emacs-directory)
    "File recording the last loaded workflow, restored at startup.")
  (defvar my/session-autosave t
    "Non-nil to save the loaded workflow automatically.
Saves then happen when idle, when the last frame closes, and on exit.")
  (defvar my/session-autosave-interval 300
    "Idle seconds before the loaded workflow is saved again, or nil.")

  (defun my/session-names ()
    "Return the names of the saved workflows."
    (when (file-directory-p workflow-dir)
      (mapcar #'file-name-nondirectory
              (seq-filter #'file-directory-p
                          (directory-files workflow-dir t
                                           directory-files-no-dot-files-regexp)))))

  (defun my/last-session ()
    "Return the workflow name recorded in `my/last-session-file', or nil."
    (when (file-readable-p my/last-session-file)
      (with-temp-buffer
        (insert-file-contents my/last-session-file)
        (let ((name (string-trim (buffer-string))))
          (unless (string-empty-p name) name)))))

  (defun my/remember-session (name)
    "Record NAME as the workflow to restore at startup."
    (make-directory (file-name-directory my/last-session-file) t)
    (let ((inhibit-message t))
      (write-region name nil my/last-session-file)))

  (defun my/check-new-session-name (name)
    "Signal an error unless NAME can name a new workflow."
    (when (or (string-empty-p name)
              (member name '("." ".."))
              (string-match-p "/" name))
      (user-error "Invalid workflow name %S" name))
    (when (file-exists-p (expand-file-name name workflow-dir))
      (user-error "Workflow %s already exists" name)))

  (defun my/workflow-buffers ()
    "Return buffers which must be closed before replacing a workflow."
    (seq-filter
     (lambda (buffer)
       (let ((name (buffer-name buffer)))
         (and (not (string-prefix-p " " name))
              (not (seq-some
                    (lambda (regexp)
                      (string-match-p (concat "\\`\\(?:" regexp "\\)\\'") name))
                    desktop-clear-preserve-buffers)))))
     (buffer-list)))

  (defun my/session-owner (dir)
    "Return the live Emacs owner of DIR, ignoring abandoned locks."
    (let ((owner (desktop-owner dir)))
      (when (and owner
                 (or (= owner (emacs-pid))
                     (desktop--emacs-pid-running-p owner)))
        owner)))

  (defun my/read-session-desktop (dir)
    "Restore every buffer in DIR before restoring its tab layouts.
Desktop files decide eager versus lazy loading when they are saved, so
handle both entry points, including files saved by older configurations."
    (let ((create (symbol-function 'desktop-create-buffer)))
      (cl-letf (((symbol-function 'desktop-append-buffer-args) create))
        (desktop-read dir))))

  (defun my/validate-session-tabs (tabs)
    "Reject malformed TABS before closing the current workflow."
    (unless (or (null tabs)
                (and (listp tabs) (cl-every #'stringp tabs))
                (and (eq (car-safe tabs) :version)
                     (eq (plist-get tabs :version) 2)
                     (consp (plist-get tabs :tabs))
                     (integerp (plist-get tabs :selected))
                     (<= 1 (plist-get tabs :selected)
                         (length (plist-get tabs :tabs)))
                     (cl-every (lambda (tab)
                                 (and (or (null (plist-get tab :name))
                                          (stringp (plist-get tab :name)))
                                      (consp (plist-get tab :state))))
                               (plist-get tabs :tabs))))
      (user-error "Invalid saved workflow tabs")))

  (defun my/session-tab-state (tab)
    "Capture TAB with the current names of its live buffers."
    (let ((config (alist-get 'wc tab))
          (point-marker (alist-get 'wc-point tab)))
      (cond
       ((eq (car tab) 'current-tab)
        (window-state-get (frame-root-window) t))
       ((and (window-configuration-p config)
             (eq (window-configuration-frame config) (selected-frame)))
        (save-excursion
          (save-window-excursion
            (set-window-configuration config nil t)
            (when (and (markerp point-marker)
                       (eq (marker-buffer point-marker) (window-buffer)))
              (set-window-point (selected-window) point-marker))
            (window-state-get (frame-root-window) t))))
       ;; Cloned or deserialized tabs can have only a portable window state.
       (t (alist-get 'ws tab)))))

  (defun my-save-session (name)
    "Save the current workflow's desktop and tab window layouts under NAME."
    (interactive
     (list (completing-read
            "Session name: "
            (my/session-names)
            nil nil)))
    ;; Finish a queue left by an older configuration before taking a snapshot.
    (when desktop-buffer-args-list (desktop-lazy-complete))
    (when (or (string-empty-p name) (member name '("." ".."))
              (string-match-p "/" name))
      (user-error "Invalid workflow name %S" name))
    (let* ((dir (file-name-as-directory (expand-file-name name workflow-dir)))
           (previous-dir desktop-dirname)
           (tab-file (expand-file-name "tabs.el" dir))
           (desktop-file (expand-file-name desktop-base-file-name dir))
           (owner (my/session-owner dir))
           (tabs (tab-bar-tabs))
           (selected (1+ (seq-position tabs (assq 'current-tab tabs)))))
      (when (and owner (/= owner (emacs-pid)))
        (user-error "Workflow %s is locked by Emacs process %s" name owner))
      (when (and (file-exists-p desktop-file)
                 (not (equal dir desktop-dirname))
                 (not (yes-or-no-p
                       (format "Overwrite workflow %s with the current one? " name))))
        (user-error "Workflow %s was not saved" name))
      (let ((snapshot
             (mapcar (lambda (tab)
                       (list :name (and (alist-get 'explicit-name tab)
                                        (alist-get 'name tab))
                             :state (my/session-tab-state tab)))
                     tabs)))
        (make-directory dir t)
        ;; Retain the lock while this workflow is loaded.  Preserve the modtime
        ;; of the loaded desktop so concurrent edits cause a conflict, not data loss.
        (unless (equal dir desktop-dirname)
          (setq desktop-file-modtime (file-attribute-modification-time
                                      (file-attributes desktop-file))))
        (when (and (not owner) (desktop-owner dir))
          (desktop-release-lock dir))
        (desktop-save dir)
        (when (and previous-dir (not (equal previous-dir dir))
                   (equal (desktop-owner previous-dir) (emacs-pid)))
          (desktop-release-lock previous-dir))
        (with-temp-file tab-file
          (let ((print-length nil)
                (print-level nil))
            (prin1 (list :version 2 :selected selected :tabs snapshot)
                   (current-buffer))))
        (my/remember-session name))))

  (defun my/read-session (prompt &optional exclude)
    "Read the name of a saved workflow with PROMPT, omitting EXCLUDE."
    (completing-read prompt (remove exclude (my/session-names)) nil t))

  (defun my/current-session ()
    "Return the name of the loaded workflow, or nil if none is loaded.
This runs on every mode-line update, so it compares strings only."
    (when (and desktop-dirname
               (string= (file-name-directory
                         (directory-file-name desktop-dirname))
                        (file-name-as-directory
                         (expand-file-name workflow-dir))))
      (file-name-nondirectory (directory-file-name desktop-dirname))))

  (defun my/save-current-session ()
    "Save the loaded workflow, if any."
    (if-let* ((current (my/current-session)))
        (my-save-session current)
      (message "No workflow loaded; nothing saved")))

  (defun my/clear-session ()
    "Close the current workflow's buffers and tabs and release its lock.
Abort if any workflow buffer remains modified or refuses to close.  Once
buffers start closing the workflow is detached even if closing fails, so
a later save cannot overwrite it with the buffers that survived.
Desktop locks owned by other Emacs processes are never removed."
    (save-some-buffers)
    (when (seq-some (lambda (buffer)
                      (and (buffer-file-name buffer)
                           (buffer-modified-p buffer)))
                    (my/workflow-buffers))
      (user-error "Save modified workflow buffers before switching"))
    ;; Every perspective needs a preserved buffer: otherwise its last file
    ;; refuses to close, even when another perspective contains the dashboard.
    (when (bound-and-true-p persp-mode)
      (let ((current (persp-current-name))
            (dashboard (get-buffer-create "*dashboard*")))
        (unwind-protect
            (dolist (name (persp-names))
              (persp-switch name 'norecord)
              (persp-add-buffer dashboard))
          (persp-switch current 'norecord))))
    (let ((buffers (my/workflow-buffers)))
      (unwind-protect
          (progn
            ;; Also drop globals that desktop saves but does not clear by default.
            (let ((desktop-globals-to-clear
                   (append '(register-alist tags-file-name tags-table-list
					    file-name-history)
                           desktop-globals-to-clear)))
              (desktop-clear))
            (when-let* ((alive (seq-filter #'buffer-live-p buffers)))
              (user-error "Buffer(s) refused to close: %s; workflow was not replaced"
                          (mapconcat #'buffer-name alive ", "))))
        ;; Release only our own previous lock using the desktop API.
        (when (and desktop-dirname
                   (equal (desktop-owner desktop-dirname) (emacs-pid)))
          (desktop-release-lock desktop-dirname))
        (setq desktop-dirname nil)))
    (tab-bar-close-other-tabs))

  (defun my-load-session (name)
    "Replace the current workflow with the saved desktop and tabs of NAME.
Abort if any workflow buffer remains modified or refuses to close.
Desktop locks owned by other Emacs processes are never removed."
    (interactive (list (my/read-session "Session: ")))
    (let* ((dir (file-name-as-directory (expand-file-name name workflow-dir)))
           (tab-file (expand-file-name "tabs.el" dir))
           (owner (my/session-owner dir))
           (tabs (when (file-exists-p tab-file)
                   (with-temp-buffer
                     (insert-file-contents tab-file)
                     (read (current-buffer))))))
      ;; Validate before changing the current buffers or tabs.
      (my/validate-session-tabs tabs)
      (unless (file-exists-p (expand-file-name desktop-base-file-name dir))
        (user-error "No desktop saved for workflow %s" name))
      (when (and owner (/= owner (emacs-pid)))
        (user-error "Workflow %s is locked by Emacs process %s" name owner))
      (my/clear-session)
      ;; desktop-read otherwise skips a desktop already owned by this process.
      (when (equal (desktop-owner dir) (emacs-pid))
        (desktop-release-lock dir))
      ;; `check-pid' accepts abandoned locks, while refusing a live owner.
      ;; Detach a failed restoration so a later save cannot overwrite it.
      (condition-case err
          (progn
            (let ((desktop-load-locked-desktop 'check-pid))
              (unless (my/read-session-desktop dir)
                (user-error "Workflow %s could not be loaded" name)))
            (if (eq (car tabs) :version)
                (progn
                  (let ((first t))
                    (dolist (tab (plist-get tabs :tabs))
                      (unless first (tab-bar-new-tab))
                      (setq first nil)
                      (when (plist-get tab :state)
                        (window-state-put (plist-get tab :state)
                                          (frame-root-window) 'safe))
                      ;; An empty name clears one left by the previous workflow.
                      (tab-bar-rename-tab (or (plist-get tab :name) ""))))
                  (tab-bar-select-tab (or (plist-get tabs :selected) 1)))
              ;; Older tabs.el files contain buffer names rather than window states.
              (let ((first t))
                (dolist (tab tabs)
                  (when (get-buffer tab)
                    (unless first (tab-bar-new-tab))
                    (setq first nil)
                    (switch-to-buffer tab)))))
            (my/remember-session name))
        (error
         (desktop-lazy-abort)
         (when (equal (desktop-owner dir) (emacs-pid))
           (desktop-release-lock dir))
         (setq desktop-dirname nil)
         (signal (car err) (cdr err))))))

  (defun my-change-session (name)
    "Save the current workflow, then replace it with the saved workflow NAME.
Nothing is saved when no workflow is loaded."
    (interactive
     (list (my/read-session "Change to session: " (my/current-session))))
    (my/save-current-session)
    (my-load-session name))

  (defvar my/session-counter 0
    "Number used by the last automatically named workflow.")

  (defun my/next-session-name ()
    "Return an unused workflow name of the form session-N."
    (let (name)
      (while (file-exists-p
              (expand-file-name
               (setq name (format "session-%d" (cl-incf my/session-counter)))
               workflow-dir)))
      name))

  (defun my/blank-session ()
    "Start an unnamed blank workspace without saving a workflow."
    (my/clear-session)
    (get-scratch-buffer-create)
    (delete-other-windows)
    (switch-to-buffer (or (get-buffer "*dashboard*") "*scratch*"))
    ;; An empty name restores the tab's automatic name.
    (tab-bar-rename-tab ""))

  (defun my-new-session (&optional name discard)
    "Save the current workflow, then start a blank one named NAME.
The blank workflow has one tab showing the dashboard, plus *scratch*.
When NAME is nil or empty, use the next unused name session-N.
When DISCARD is non-nil, close the current workflow without saving it."
    (interactive
     (list (read-string "New session name (empty for automatic): ")))
    (let ((name (if (or (null name) (string-empty-p name))
                    (my/next-session-name)
                  name)))
      (my/check-new-session-name name)
      (unless discard
        (my/save-current-session))
      (my/blank-session)
      (my-save-session name)
      (message "Started workflow %s" name)))

  (defun my-delete-session (name)
    "Delete the saved workflow NAME after confirmation.
When NAME is the loaded workflow, first switch to a new automatically
named blank workflow, without saving the one being deleted."
    (interactive (list (my/read-session "Delete session: ")))
    (let* ((dir (file-name-as-directory (expand-file-name name workflow-dir)))
           (owner (my/session-owner dir)))
      ;; An empty or relative name would expand to workflow-dir itself.
      (unless (member name (my/session-names))
        (user-error "No workflow named %s" name))
      (when (and owner (/= owner (emacs-pid)))
        (user-error "Workflow %s is locked by Emacs process %s" name owner))
      (unless (yes-or-no-p (format "Delete workflow %s? " name))
        (user-error "Workflow %s was not deleted" name))
      (when (equal name (my/current-session))
        (my-new-session nil t))
      (delete-directory dir t t)
      (message "Deleted workflow %s" name)))

  (defun my-rename-session (name new-name)
    "Rename the saved workflow NAME to NEW-NAME.
Renaming the loaded workflow keeps it loaded under NEW-NAME."
    (interactive
     (let ((name (my/read-session "Rename session: ")))
       (list name (read-string (format "Rename %s to: " name)))))
    (let* ((dir (file-name-as-directory (expand-file-name name workflow-dir)))
           (new-dir (file-name-as-directory
                     (expand-file-name new-name workflow-dir)))
           (owner (my/session-owner dir)))
      (unless (member name (my/session-names))
        (user-error "No workflow named %s" name))
      (my/check-new-session-name new-name)
      (when (and owner (/= owner (emacs-pid)))
        (user-error "Workflow %s is locked by Emacs process %s" name owner))
      (when (equal name (my/last-session))
        (my/remember-session new-name))
      ;; Move our own lock with the directory.
      (when owner
        (desktop-release-lock dir))
      (rename-file (directory-file-name dir) (directory-file-name new-dir))
      (when owner
        (desktop-claim-lock new-dir))
      (when (equal name (my/current-session))
        (setq desktop-dirname new-dir))
      (force-mode-line-update t)
      (message "Renamed workflow %s to %s" name new-name)))

  (defun my/session-frame-p (&optional frame)
    "Return non-nil if FRAME is a real frame that can hold a workflow.
A daemon's hidden initial frame has no layout worth saving or restoring."
    (not (equal (terminal-name (frame-terminal frame)) "initial_terminal")))

  (defun my/autosave-session ()
    "Save the loaded workflow quietly; errors are only logged.
Skip a workflow with no file buffers left, so buffers closed by accident
never replace its saved desktop; `my/save-current-session' still saves it."
    (when (and (my/current-session)
               (my/session-frame-p)
               (not (active-minibuffer-window)))
      (let ((inhibit-message t))
        (if (not (or desktop-buffer-args-list
                     (seq-some #'buffer-file-name (buffer-list))))
            (message "Workflow %s has no file buffers; autosave skipped"
                     (my/current-session))
          (with-demoted-errors "Workflow autosave failed: %S"
            (my/save-current-session))))))

  (defun my/autosave-session-from-last-frame (frame)
    "Save the workflow from FRAME when it is the last real frame.
With a daemon, closing the last client frame is the effective quit,
and `kill-emacs-hook' later runs with only the hidden frame left."
    (when (and (my/session-frame-p frame)
               (not (seq-some (lambda (other)
                                (and (not (eq other frame))
                                     (my/session-frame-p other)))
                              (frame-list))))
      (with-selected-frame frame
        (my/autosave-session))))

  (defvar my/start-new-session (getenv "EMACS_NEW_SESSION")
    "Non-nil to start an unnamed workspace instead of restoring the last workflow.
Set from EMACS_NEW_SESSION, which the `rej' shell function exports.")
  ;; Keep processes started from Emacs from inheriting the request.
  (setenv "EMACS_NEW_SESSION" nil)

  (defun my/restore-last-session ()
    "Load the workflow recorded in `my/last-session-file', if it exists.
When `my/start-new-session' is non-nil, start an unsaved workspace instead.
Skip it in batch Emacs, in a daemon's hidden frame, or when files are open."
    (when-let* (((not noninteractive))
                ((my/session-frame-p))
                ((not (seq-some #'buffer-file-name (buffer-list)))))
      (if my/start-new-session
          (progn
            (my/blank-session)
            (setq my/start-new-session nil))
        (when-let* ((name (my/last-session))
                    ((member name (my/session-names))))
          (condition-case err
              (my-load-session name)
            (user-error
             (message "Workflow %s was not restored: %s" name (cadr err))))))))

  (defun my/restore-last-session-in-first-frame ()
    "Restore the last workflow once, in a daemon's first client frame."
    (remove-hook 'server-after-make-frame-hook
                 #'my/restore-last-session-in-first-frame)
    (my/restore-last-session))

  (if (daemonp)
      (add-hook 'server-after-make-frame-hook
                #'my/restore-last-session-in-first-frame)
    ;; Run late so the dashboard and command-line files already exist.
    (add-hook 'emacs-startup-hook #'my/restore-last-session 90))
  (when my/session-autosave
    (add-hook 'kill-emacs-hook #'my/autosave-session)
    (add-hook 'delete-frame-functions #'my/autosave-session-from-last-frame)
    (when my/session-autosave-interval
      (run-with-idle-timer my/session-autosave-interval t
                           #'my/autosave-session))))

;; early-init.el disables GC during startup; restore a moderate threshold.
(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold (* 64 1024 1024))))

(when (not (version< emacs-version "26.3"))
  (use-package no-littering))

(when (not (version< emacs-version "26.3"))
  (setq auto-save-file-name-transforms
        `((".*" ,(no-littering-expand-var-file-name "auto-save/") t))))

(defvar my/frame-transparency '(100 . 100))

(setq inhibit-startup-message t)

(scroll-bar-mode -1)               ;; Disable visible scrollbar
(setq mouse-wheel-tilt-scroll t)    ;; Scroll horizontally with trackpad/tilt wheel
(tool-bar-mode -1)                 ;; Disable the toolbar
(tooltip-mode -1)                  ;; Disable tooltips
(set-fringe-mode 10)               ;; Give some breathing room
(setq whitespace-line-column 250)

(menu-bar-mode -1)                 ;; Disable the menu bar
(setq make-backup-files nil)
(winner-mode 1)                    ;; Enable winner mode
(setq winner-dont-bind-my-keys t)

(defun toggle-window-split ()
  (interactive)
  (if (= (count-windows) 2)
      (let* ((this-win-buffer (window-buffer))
             (next-win-buffer (window-buffer (next-window)))
             (this-win-edges (window-edges (selected-window)))
             (next-win-edges (window-edges (next-window)))
             (this-win-2nd (not (and (<= (car this-win-edges)
                                         (car next-win-edges))
                                     (<= (cadr this-win-edges)
                                         (cadr next-win-edges)))))
             (splitter
              (if (= (car this-win-edges)
                     (car (window-edges (next-window))))
                  'split-window-horizontally
                'split-window-vertically)))
        (delete-other-windows)
        (let ((first-win (selected-window)))
          (funcall splitter)
          (if this-win-2nd (other-window 1))
          (set-window-buffer (selected-window) this-win-buffer)
          (set-window-buffer (next-window) next-win-buffer)
          (select-window first-win)
          (if this-win-2nd (other-window 1))))))


(require 'server)

(defun my/load-org-protocol-for-client (_process files &rest _)
  "Install Org URL handling before the first client file request."
  (when files
    (require 'org-protocol)
    (advice-remove 'server-execute #'my/load-org-protocol-for-client)))

;; Org used to load during init, installing its protocol handler eagerly.
;; A client request must install that handler before server-visit-files runs.
(advice-add 'server-execute :before #'my/load-org-protocol-for-client)

(unless (daemonp)
  (setq server-name "jose")
  (unless (server-running-p)
    (server-start)))

(setq process-connection-type nil) ;; Use pipes
(setq history-length 25)
(savehist-mode 1)
(save-place-mode 1)
(setq use-dialog-box nil)

(setq ring-bell-function 'ignore)
(setq confirm-kill-emacs #'y-or-n-p)

(column-number-mode)
(setq-default display-line-numbers-type 'visual)
(when (not (version< emacs-version "26.3"))
  (global-display-line-numbers-mode t))

(set-frame-parameter (selected-frame) 'alpha my/frame-transparency)
(add-to-list 'default-frame-alist `(alpha . ,my/frame-transparency))
(set-frame-parameter (selected-frame) 'fullscreen 'maximized)
(add-to-list 'default-frame-alist '(fullscreen . maximized))

(dolist (mode '(term-mode-hook
                shell-mode-hook
                vterm-mode-hook
                mu4e-headers-mode-hook
                mu4e-view-mode-hook
                mu4e-main-mode-hook
                mu4e-org-mode-hook
                mu4e-compose-mode-hook
                pdf-view-mode-hook
                treemacs-mode-hook
                eshell-mode-hook))
  (add-hook mode (lambda () (display-line-numbers-mode 0))))

(add-to-list 'auto-mode-alist '("\\.dat\\'" . text-mode))
(add-to-list 'auto-mode-alist '("\\.dat-s\\'" . text-mode))

(defvar
  dashboard-logo-path
  "~/Pictures/Wallpapers/figures/480px-EmacsIcon.svg.png")

(use-package all-the-icons
  :defer t)

(when (not (version< emacs-version "26.1"))
  (use-package dashboard
    :ensure t
    :config
    (setq dashboard-set-heading-icons t)
    (setq dashboard-set-file-icons t)
    (setq dashboard-set-navigator t)
    (setq dashboard-banner-logo-title "Welcome to Emacs!")
    (when (file-exists-p dashboard-logo-path)
      (setq dashboard-startup-banner dashboard-logo-path))
    (setq dashboard-items '((recents  . 10)
                            (bookmarks . 10)))
    (dashboard-setup-startup-hook)))

(setq initial-buffer-choice (lambda () (get-buffer-create "*dashboard*")))

(use-package tab-bar
  :init
  (tab-bar-mode 1)
  :config
  (setq tab-bar-show 1)                      ;; hide bar if <= 1 tabs open
  (setq tab-bar-new-tab-choice "*dashboard*");; buffer to show in new tabs
  (setq tab-bar-tab-hints t)                 ;; show tab numbers
  (setq tab-bar-new-tab-to 'rightmost)       ;; defines where to create a new tab

  (defun my/tab-bar-tab-name-file ()
    "Name the tab after the selected window's file, or its buffer name."
    (let ((buffer (window-buffer (minibuffer-selected-window))))
      (if-let* ((file (buffer-file-name buffer)))
          (file-name-nondirectory file)
        (buffer-name buffer))))
  ;; Tabs renamed explicitly keep their name; this only sets the default.
  (setq tab-bar-tab-name-function #'my/tab-bar-tab-name-file)

  (set-face-attribute 'tab-bar nil
                      :background "#282828"
                      :foreground "gray60" :distant-foreground "gray50"
                      :height 1.0 :box nil)
  (set-face-attribute 'tab-bar-tab nil
                      :background "#B8BB26"
                      :foreground "black" :distant-foreground "gray60"
                      :height 1.0 :box nil)
  (set-face-attribute 'tab-bar-tab-inactive nil
                      :background "#282828"
                      :foreground "white" :distant-foreground "gray50"
                      :height 1.0 :box nil)

  (set-face-attribute 'tab-line nil ;; background behind tabs
                      :background "gray40"
                      :foreground "gray60" :distant-foreground "gray50"
                      :height 1.0 :box nil)

  (defun tab-duplicate-next ()
    (interactive)
    (let* (
           (tabs (tab-bar-tabs))
           (orig-index
            (cl-position (tab-bar--current-tab) tabs :test #'equal)))
      (tab-duplicate)
      (tab-bar-move-tab-to (+ orig-index 1))
      (tab-next)))

  (defun my-tab-new-left ()
    "Create a new tab immediately to the right of the current tab."
    (interactive)
    (let ((tab-bar-new-tab-to 'left))
      (tab-bar-new-tab)))

  (defun my-tab-new-right ()
    "Create a new tab immediately to the right of the current tab."
    (interactive)
    (let ((tab-bar-new-tab-to 'right))
      (tab-bar-new-tab)))

  (defun my-tab-new-rightmost ()
    "Create a new tab at the rightmost end of the tab bar."
    (interactive)
    (let ((tab-bar-new-tab-to 'rightmost))
      (tab-bar-new-tab))))

(defun frame-font-setup
    (&rest ...)
  (unless (assoc 'font default-frame-alist)
    (let* ((font-family (catch 'break
                          (dolist (font-family
                                   '("JetBrains Mono"
                                     "Fira Code"
                                     "Hack"
                                     "Consolas"))
                            (when (member font-family (font-family-list))
                              (throw 'break font-family)))))
           (font (when font-family (format "%s-18" font-family))))
      (when font
        (add-to-list 'default-frame-alist (cons 'font font))
        (set-frame-font font t t)))))

(add-hook 'focus-in-hook #'frame-font-setup)

(use-package ligature
  :config
  (ligature-set-ligatures
   'prog-mode
   '("!=" "!==" "==" "===" "=>" "->" "<-"
     "<=" ">=" "&&" "||" "::" ":="))
  (global-ligature-mode 1))

(defun change-font-size (size)
  (interactive "n")
  (set-face-attribute 'default nil :height size))

(defvar toggle-zoom-pane--configuration nil)

(defun toggle-zoom-pane ()
  (interactive)
  (if toggle-zoom-pane--configuration
      (progn
        (setq mode-line-misc-info "")
        (set-window-configuration toggle-zoom-pane--configuration)
        (setq toggle-zoom-pane--configuration nil))
    (setq toggle-zoom-pane--configuration
          (current-window-configuration))
    (progn
      (setq mode-line-misc-info "[\ueb81]")
      (delete-other-windows))))

(define-key (current-global-map) (kbd "C-w") nil)
(define-key (current-global-map) (kbd "C-w z") 'toggle-zoom-pane)

(global-set-key (kbd "<escape>") 'keyboard-escape-quit)
(global-set-key [(control x) (k)] 'kill-buffer)

(global-unset-key (kbd "C-SPC"))
(global-unset-key (kbd "C-@"))
(global-unset-key (kbd "C-x o"))

(global-set-key (kbd "C-x o") 'ace-window)
(global-set-key (kbd "C-c l") 'my/org-store-link-with-tilde)

(when (eq system-type 'darwin) ;; mac specific settings
  (setq mac-option-modifier 'super)
  (setq mac-command-modifier 'meta))

(use-package general
  :after evil
  :config
  (general-create-definer my/leader-keys
    :keymaps '(normal insert visual emacs)
    :prefix "SPC"
    :global-prefix "C-SPC")

  (my/leader-keys
    "a" '(:ignore t :which-key "(a)vy")
    "ac" '(avy-goto-char :which-key "(c)haracter")
    "aw" '(avy-goto-word-0 :which-key "(w)ord")
    "b" '(:ignore t :which-key "(b)ookmark")
    "bs" '(bookmark-set :which-key "bookmark (s)et")
    "bj" '(consult-bookmark :which-key "bookmark (j)ump")
    "bd" '(bookmark-delete :which-key "bookmark (d)elete")
    "e" '(:ignore t :which-key "(e)dit buffer")
    "ec"  '(evilnc-comment-or-uncomment-lines :which-key "(c)omment line")
    "ef"  '(fill-paragraph :which-key "(f)ill paragraph")
    "ei"  '((lambda () (interactive)
              (indent-region (point-min) (point-max)))
            :which-key "(i)ndent buffer")
    "ey" '(simpleclip-copy :which-key "clipboard (y)ank")
    "es" '(insert-snake :which-key "insert (s)nake")
    "ep" '(simpleclip-paste :which-key "clipboard (p)aste")
    "f" '(hydra-jump-files/body :which-key "edit (f)iles")
    "j" '(:ignore t :which-key "sessions")
    "js" '(my-save-session :which-key "Save session")
    "jl" '(my-load-session :which-key "Load session")
    "jc" '(my-change-session :which-key "Change session")
    "jn" '(my-new-session :which-key "New session")
    "jd" '(my-delete-session :which-key "Delete session")
    "jr" '(my-rename-session :which-key "Rename session")
    "s"  '(shell-command :which-key "(s)hell command")
    "S"  '(async-shell-command :which-key "async (S)hell command")
    "t"  '(:ignore t :which-key "(t)oggles/(t)abs")
    "1" '(tab-bar-select-tab 1 :which-key "Move to tab 1")
    "2" '(tab-bar-select-tab 2 :which-key "Move to tab 2")
    "3" '(tab-bar-select-tab 3 :which-key "Move to tab 3")
    "4" '(tab-bar-select-tab 4 :which-key "Move to tab 4")
    "5" '(tab-bar-select-tab 5 :which-key "Move to tab 5")
    "6" '(tab-bar-select-tab 6 :which-key "Move to tab 6")
    "7" '(tab-bar-select-tab 7 :which-key "Move to tab 7")
    "8" '(tab-bar-select-tab 8 :which-key "Move to tab 8")
    "9" '(tab-bar-select-tab 9 :which-key "Move to tab 9")
    "tt" '(load-theme :which-key "choose (t)heme")
    "ts" '(tab-switch :which-key "(s)witch tab")
    "td" '(tab-duplicate-next :which-key "tab (d)uplicate")
    "tn" '(my-tab-new-rightmost :which-key "(n)ew tab")
    "tl" '(my-tab-new-left :which-key "new tab (l)eft")
    "tN" '(my-tab-new-right :which-key "new tab (r)ight")
    "tc" '(tab-close :which-key "(c)lose tab")
    "tR" '(tab-rename :which-key "(R)ename tab")
    "g" '(magit-status :which-key "Ma(g)it status")
    "d" '(dired-jump :which-key "(d)ired jump")
    "m" '(mu4e :which-key "(m)u4e")
    "w" '(:ignore t :which-key "(w)indows related")
    "wz" '(toggle-zoom-pane :which-key "Zoom toggle")
    "wu" '(winner-undo :which-key "Winner (u)ndo")
    "wr" '(winner-redo :which-key "Winner (r)edo")))

(use-package better-jumper
  :after (evil)
  :custom
  (better-jumper-use-evil-jump-advice t)

  :config
  (better-jumper-mode +1)
  (evil-define-motion better-jumper-toggle (count)
    (let ((pnt (point)))
      (better-jumper-jump-backward 1)
      (better-jumper-set-jump pnt)))

  (defun my-jump-advice (oldfun &rest args)
    (let ((old-pos (point)))
      (apply oldfun args)
      (when
          (>
           (abs
            (-
             (line-number-at-pos old-pos)
             (line-number-at-pos (point))))
           1)
        (better-jumper-set-jump old-pos)))))
(with-eval-after-load 'evil-maps
  (define-key evil-motion-state-map
              (kbd "C-u") 'better-jumper-jump-forward)
  (define-key evil-motion-state-map
              (kbd "C-o") 'better-jumper-jump-backward))

;; jump scenarios
(advice-add 'evil-next-line :around #'my-jump-advice)
(advice-add 'evil-previous-line :around #'my-jump-advice)
(advice-add 'evil-goto-definition :around #'my-jump-advice)
(advice-add 'evil-goto-mark  :around #'my-jump-advice)

(use-package diminish)

(use-package evil
  :after (diminish)
  :init
  (setq evil-want-integration t)
  (setq evil-want-keybinding nil)
  (setq evil-want-C-u-scroll t)
  :config
  (evil-mode 1)
  (define-key evil-insert-state-map (kbd "C-g")
              'evil-normal-state)
  (define-key evil-insert-state-map (kbd "C-h")
              'evil-delete-backward-char-and-join)
  (evil-global-set-key 'motion "j" 'evil-next-visual-line)
  (evil-global-set-key 'motion "k" 'evil-previous-visual-line)
  (defun evil-keyboard-quit ()
    "Keyboard quit and force normal state."
    (interactive)
    (and evil-mode (evil-force-normal-state))
    (keyboard-quit))
  (define-key evil-normal-state-map   (kbd "C-g") #'evil-keyboard-quit)
  (define-key evil-motion-state-map   (kbd "C-g") #'evil-keyboard-quit)
  (define-key evil-insert-state-map   (kbd "C-g") #'evil-keyboard-quit)
  (define-key evil-window-map         (kbd "C-g") #'evil-keyboard-quit)
  (define-key evil-operator-state-map (kbd "C-g") #'evil-keyboard-quit)

  (evil-set-initial-state 'messages-buffer-mode 'normal)
  (evil-set-initial-state 'dashboard-mode 'normal))

(when (not (version< emacs-version "26.3"))
  (use-package evil-collection
    :after evil
    :config
    (evil-collection-init)
    (setq forge-add-default-bindings nil)))

(use-package evil-numbers
  :after evil
  :config
  (define-key evil-normal-state-map (kbd "C-c +") 'evil-numbers/inc-at-pt)
  (define-key evil-normal-state-map (kbd "C-c -") 'evil-numbers/dec-at-pt))

(use-package evil-matchit
  :after evil
  :config
  (global-evil-matchit-mode 1))

(defun wrap-region-custom (beg end prefix suffix)
  (interactive "r\nsPrefix: \nsSuffix: ")
  (save-excursion
    (goto-char end)
    (insert suffix)
    (goto-char beg)
    (insert prefix)))

(defun wrap-region-fixed (beg end)
  "Wrap the active region with a fixed prefix and suffix."
  (interactive "r")
  (let ((prefix "{\\color{orange} ")
        (suffix "}"))
    (save-excursion
      (goto-char end)
      (insert suffix)
      (goto-char beg)
      (insert prefix))))

(define-key evil-visual-state-map (kbd "C-c w") 'wrap-region-fixed)

(use-package command-log-mode
  :commands command-log-mode)

(use-package doom-themes
  :init (load-theme 'doom-gruvbox t))

(use-package anzu)

(use-package evil-anzu
  :after evil
  :config (global-anzu-mode 1)
  (setq anzu-minimum-input-length 4))

(when (not (version< emacs-version "26.3"))
  (use-package doom-modeline
    :config
    ;; Name of the workflow loaded by the session manager.
    (doom-modeline-def-segment session-name
      (when-let* ((name (and (fboundp 'my/current-session)
                             (my/current-session))))
        (let* ((face (doom-modeline-face 'doom-modeline-persp-name))
               (icon (doom-modeline-icon 'mdicon "nf-md-briefcase" "" ""
                                         :face face)))
          (concat " "
                  (unless (string-empty-p icon) (concat icon " "))
                  (propertize name 'face face)
                  " "))))
    ;; Left: what is being edited.  Right: where point is, then the
    ;; workspace and tooling context, ending with the major mode.
    (doom-modeline-def-modeline 'main
      '(bar modals buffer-info matches selection-info)
      '(buffer-position word-count misc-info session-name persp-name
			vcs check lsp major-mode))
    (doom-modeline-mode 1)
    (setq mode-line-right-align-edge 'right-fringe)
    :custom (
             (doom-modeline-height 15)
             ;; The tab bar already shows the tab name.
             (doom-modeline-workspace-name nil)
             (doom-modeline-enable-word-count t)
             (doom-modeline-continuous-word-count-modes
              '(markdown-mode gfm-mode org-mode text-mode)))))

(use-package which-key
  :defer 0
  :diminish which-key-mode
  :config
  (which-key-mode)
  (setq which-key-idle-delay 1)
  (setq which-key-idle-secondary-delay 0.05))

(use-package flx
  :defer t)

(when (not (version< emacs-version "27.1"))
  (use-package marginalia
    :bind (("M-A" . marginalia-cycle)
           :map minibuffer-local-map
           ("M-A" . marginalia-cycle))
    :init
    (marginalia-mode)))

(when (not (version< emacs-version "26.1"))
  (use-package embark
    :ensure t
    :bind
    (
     ("C-c C-." . embark-act)         ;; pick some comfortable binding
     ("C-;" . embark-dwim)        ;; good alternative: M-.
     ("C-h B" . embark-bindings) ;; alternative for `describe-bindings'
     :map embark-file-map
     ("t" . find-file-other-tab))
    :init
    (setq prefix-help-command #'embark-prefix-help-command)
    :config
    (add-to-list 'marginalia-prompt-categories '("tab by name" . tab))
    (require 'embark)
    (add-to-list 'display-buffer-alist
                 '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                   nil
                   (window-parameters (mode-line-format . none))))
    (keymap-set
     embark-file-map
     "t" #'(lambda ()
             (interactive)
             (call-interactively #'find-file-other-tab)))))

(when (not (version< emacs-version "27.1"))
  (use-package embark-consult
    :ensure t ;; only need to install it, embark loads it after consult if found
    :after (embark consult)
    :demand t
    :hook
    (embark-collect-mode . consult-preview-at-point-mode)
    :init
    (with-eval-after-load 'embark
      (require 'embark-consult))))

(when (not (version< emacs-version "27.1"))
  (use-package vertico
    :bind (:map vertico-map
                ("RET" . vertico-directory-enter)
                ("C-<return>" . vertico-exit-input)
                ("DEL" . vertico-directory-delete-char)
                ("C-h" . vertico-directory-delete-word))
    :init
    (vertico-mode)
    (vertico-multiform-mode)))

(when (not (version< emacs-version "26.1"))
  (use-package orderless
    :demand t
    :init
    ;; Configure a custom style dispatcher (see the Consult wiki)
    ;; (setq orderless-style-dispatchers '(+orderless-dispatch)
    ;;       orderless-component-separator #'orderless-escapable-split-on-space)
    (setq completion-styles '(basic substring partial-completion orderless)
          completion-category-defaults nil
          completion-category-overrides '((file (styles partial-completion))))
    :config
    (setq orderless-matching-styles '(orderless-flex))))

(when (not (version< emacs-version "26.3"))
  (use-package consult
    :after (vertico perspective)
    ;; Replace bindings. Lazily loaded due by `use-package'.
    :bind (;; C-x bindings (ctl-x-map)
           ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
           ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
           ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
           ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
           ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer
           ;; Custom M-# bindings for fast register access
           ("M-#" . consult-register-load)
           ("M-'" . consult-register-store)          ;; orig. abbrev-prefix-mark (unrelated)
           ("C-M-#" . consult-register)
           ;; Other custom bindings
           ("M-y" . consult-yank-pop)                ;; orig. yank-pop
           ("<help> a" . consult-apropos)            ;; orig. apropos-command
           ;; M-g bindings (goto-map)
           ("M-g e" . consult-compile-error)
           ("M-g f" . consult-flymake)               ;; Alternative: consult-flycheck
           ("M-g g" . consult-goto-line)             ;; orig. goto-line
           ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
           ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
           ("M-g m" . consult-mark)
           ("M-g k" . consult-global-mark)
           ("M-g i" . consult-imenu)
           ("M-g I" . consult-imenu-multi)
           ;; M-s bindings (search-map)
           ("M-s G" . consult-git-grep)
           ("M-s r" . consult-ripgrep)
           ("M-s L" . consult-line-multi)
           ("M-s m" . consult-multi-occur)
           ("M-s k" . consult-keep-lines)
           ("M-s u" . consult-focus-lines)
           ;; C-c bindings
           ("C-c C-b" . consult-buffer)                ;; orig. switch-to-buffer
           ("C-s"     . consult-line)
           ("C-c C-f" . consult-find)
           ("C-c D" . consult-locate)
           ("C-c h" . consult-history)
           ("C-c m" . consult-mode-command)
           ("C-c k" . consult-kmacro)
           ("C-c C-g" . consult-grep)
           ;; Isearch integration
           ("M-s e" . consult-isearch-history)
           :map isearch-mode-map
           ("M-e" . consult-isearch-history)         ;; orig. isearch-edit-string
           ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
           ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
           ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch
           ;; Minibuffer history
           :map minibuffer-local-map
           ("M-s" . consult-history)                 ;; orig. next-matching-history-element
           ("M-r" . consult-history))                ;; orig. previous-matching-history-element

    :hook (completion-list-mode . consult-preview-at-point-mode)

    ;; The :init configuration is always executed (Not lazy)
    :init
    ;; preview for `consult-register', `consult-register-load',
    ;; `consult-register-store' and the Emacs built-ins.
    (setq register-preview-delay 0.5
          register-preview-function #'consult-register-format)

    (advice-add #'register-preview :override #'consult-register-window)

    ;; Use Consult to select xref locations with preview
    (setq xref-show-xrefs-function #'consult-xref
          xref-show-definitions-function #'consult-xref)

    ;; Configure other variables and modes in the :config section,
    ;; after lazily loading the package.
    :config
    ;; Use Perspective's filtered buffers instead of the global buffer list.
    (setq consult-buffer-sources
          (delq 'consult--source-buffer consult-buffer-sources))
    (add-to-list 'consult-buffer-sources persp-consult-source)
    (setq extra-buffer-sources
          '(:name     "Extra"
                      :narrow   ?m
                      :category buffer
                      :state    consult--buffer-state
                      :items
                      ("*Messages*"
                       "*scratch*")))
    (add-to-list 'consult-buffer-sources extra-buffer-sources)
    (setq consult-project-root-function (lambda () (project-root (project-current))))
    ;; Optionally configure preview. The default value
    ;; is 'any, such that any key triggers the preview.
    ;; (setq consult-preview-key 'any)
    ;; (setq consult-preview-key (kbd "M-."))
    ;; (setq consult-preview-key (list (kbd "<S-down>") (kbd
    ;;"<S-up>")))
    ;; For some commands and buffer sources it is useful to
    ;; configure the
    ;; :preview-key on a per-command basis using the
    ;;`consult-customize' macro.
    (consult-customize
     consult-theme
     :preview-key '(:debounce 0.2 any)
     consult-ripgrep consult-git-grep consult-grep
     consult-bookmark consult-recent-file consult-xref
     consult--source-bookmark consult--source-recent-file
     consult--source-project-recent-file)

    ;; Optionally configure the narrowing key.
    ;; Both < and C-+ work reasonably well.
    (setq consult-narrow-key "<") ;; (kbd "C-+")
    ))

(defun consult-grep-current-dir ()
  "Call `consult-grep' for the current buffer (a single file)."
  (interactive)
  (let ((consult-project-function (lambda (x) "./")))
    (consult-grep)))

(defun consult-find-current-dir ()
  "Call `consult-find' for the current buffer (a single file)."
  (interactive)
  (let ((consult-project-function (lambda (x) "./")))
    (consult-find)))

(use-package helpful
  :commands (helpful-callable helpful-variable helpful-command helpful-key)
  :bind
  ([remap describe-function] . helpful-callable)
  ([remap describe-command] . helpful-command)
  ([remap describe-variable] . helpful-variable)
  ([remap describe-key] . helpful-key))

(use-package hydra
  :defer t)

(defhydra hydra-jump-files (:exit t)
  "jump to files"
  ("a" (find-file "~/Documents/Org-Files/20260423173343-main_agenda.org")
   "Main Agenda")
  ("e" (find-file
        (expand-file-name "config.org" user-emacs-directory))
   "Emacs config"))

(defhydra hydra-text-scale (:timeout 4)
  "scale text"
  ("k" text-scale-increase "in")
  ("j" text-scale-decrease "out")
  ("c" change-font-size "change font size" :exit t)
  ("q" nil "finished" :exit t))

(my/leader-keys
  "tf" '(hydra-text-scale/body :which-key "change (f)ont size"))

(use-package zoom
  :defer t
  :config
  (setq zoom-size '(0.618 . 0.618)))

(defun my/org-font-setup ()
  ;; Replace list hyphen with dot
  (font-lock-add-keywords 'org-mode
                          '(("^ *\\([-]\\) "
                             (0 (prog1 () (compose-region (match-beginning 1) (match-end 1) "•"))))))

  ;; Set faces for heading levels
  (dolist (face '((org-level-1 . 1.2)
                  (org-level-2 . 1.1)
                  (org-level-3 . 1.05)
                  (org-level-4 . 1.0)
                  (org-level-5 . 1.1)
                  (org-level-6 . 1.1)
                  (org-level-7 . 1.1)
                  (org-level-8 . 1.1)))
    (set-face-attribute (car face) nil :font "JetBrains Mono" :weight 'regular :height (cdr face)))

  (set-face-attribute 'org-block nil    :foreground nil :inherit 'fixed-pitch)
  (set-face-attribute 'org-table nil    :inherit 'fixed-pitch)
  (set-face-attribute 'org-formula nil  :inherit 'fixed-pitch)
  (set-face-attribute 'org-code nil     :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-table nil    :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-verbatim nil :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-special-keyword nil :inherit '(font-lock-comment-face fixed-pitch))
  (set-face-attribute 'org-meta-line nil :inherit '(font-lock-comment-face fixed-pitch))
  (set-face-attribute 'org-checkbox nil  :inherit 'fixed-pitch)
  (when (not (version< emacs-version "26.3"))
    (set-face-attribute 'line-number nil :inherit 'fixed-pitch))
  (when (not (version< emacs-version "26.3"))
    (set-face-attribute 'line-number-current-line nil :inherit 'fixed-pitch)))

(with-eval-after-load 'org
  (when (not (version< (org-version) "9.2"))
    ;; This is needed as of Org 9.2
    (require 'org-tempo)

    (add-to-list 'org-structure-template-alist '("sh" . "src shell"))
    (add-to-list 'org-structure-template-alist '("el" . "src emacs-lisp"))
    (add-to-list 'org-structure-template-alist '("py" . "src python"))
    ;; Jupyter blocks need a session; blocks sharing one share a kernel.
    (add-to-list 'org-structure-template-alist
                 '("jp" . "src jupyter-python :session py"))
    (add-to-list 'org-structure-template-alist
                 '("ma" . "src jupyter-Wolfram-Language :session wl"))))

(with-eval-after-load 'org
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((emacs-lisp . t)
     (python . t)
     (gnuplot . t)))

  (push '("conf-unix" . conf-unix) org-src-lang-modes)

  ;; ob-jupyter runs `jupyter' to list kernels when it loads, so load it
  ;; when the first jupyter-* block runs rather than with Org.
  (dolist (lang '(("jupyter-python" . python)
                  ("jupyter-Wolfram-Language" . wolfram)))
    (add-to-list 'org-src-lang-modes lang))

  (defun my/load-ob-jupyter (&optional _arg info &rest _)
    "Load `ob-jupyter' before the first jupyter-* block INFO runs."
    (when (string-prefix-p
           "jupyter" (car (or info (org-babel-get-src-block-info t))))
      (advice-remove 'org-babel-execute-src-block #'my/load-ob-jupyter)
      (org-babel-do-load-languages
       'org-babel-load-languages
       (append org-babel-load-languages '((jupyter . t))))
      ;; ob-jupyter sets up Org buffers from `org-mode-hook', which already
      ;; ran in the open ones: define jupyter-LANG and enable its keys.
      (org-babel-jupyter-make-local-aliases)
      (dolist (buffer (buffer-list))
        (with-current-buffer buffer
          (when (derived-mode-p 'org-mode)
            (jupyter-org-interaction-mode 1))))))

  (advice-add 'org-babel-execute-src-block :before #'my/load-ob-jupyter))

(defun my/org-breadcrumbs ()
  "Show the Org heading hierarchy at point in the window header."
  (save-excursion
    (save-restriction
      (widen)
      (let ((path (unless (org-before-first-heading-p)
                    (org-get-outline-path t))))
        (if path
            (concat " " (org-format-outline-path
                         path (max 1 (1- (window-body-width))) nil " › "))
          " ")))))

(defun my/org-mode-setup ()
  (org-indent-mode)
  (variable-pitch-mode 1)
  (visual-line-mode 1)
  (setq-local header-line-format '((:eval (my/org-breadcrumbs)))))

(defun my/org-store-link-with-tilde ()
  "Store a file link using ~ instead of /home/username."
  (interactive)
  (let ((default-directory (substitute-in-file-name "$HOME/")))
    (call-interactively 'org-store-link)))

(defun my/org-uncheck-all ()
  "Uncheck all Org-mode checkboxes in the current buffer."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward "\\[X\\]" nil t)
      (replace-match "[ ]"))))

(use-package org
  :commands (org-capture org-agenda)
  :hook (org-mode . my/org-mode-setup)
  :config
  (setq org-file-apps
        '((auto-mode . emacs)
          (directory . emacs)
          ("\\.mm\\'" . default)
          ("\\.x?html?\\'" . default)
          ("\\.pdf\\'" . "open -a sioyek %s")
          ("\\.nb?\\'" . "open -a Mathematica %s")))

  (setq org-ellipsis "⇓")
  (setq org-hierarchical-todo-statistics nil)

  (setq
   org-agenda-files
   (mapcar
    #'(lambda (x) (concat "~/Documents/Org-Files/" x))
    '(
      "20260423173343-main_agenda.org"
      "20260423174506-current_work.org"
      "20231115200616-qm_seminar.org"
      "20260423174626-algebraic_combinatorics_seminar.org"
      "20260428165951-saturated_quadratic_module.org"
      "20260428165645-monogenic_quadratic_module_certificates.org"
      "20260511204944-general_case_univariate_quadratic_modules.org"
      "20260626124850-pavithra_prabhakar_postdoc_discussion.org"
      "20260819135302-postdoc_tasks.org"
	      "20261208123210-rajesh_mentorship.org"
      "20261116084413-postdoc_paper_reviews.org"
      "20260721081408-quantum_research.org"
      "20260930165052-uwaterloo_seminar.org"
      "20261008091120-quantumspeedup_project.org"
      "20261023184453-learning_automata_switch_linear_systems.org"
      "20260724112641-todolater.org"
      )))

  (defun org-archive-file ()
    "Move the current Org file to the archive directory."
    (interactive)
    (let* ((archive-dir (expand-file-name "~/Documents/Org-Files/archive/"))
           (file (buffer-file-name)))
      (unless file
  	(user-error "Current buffer is not visiting a file"))
      (make-directory archive-dir t)
      (rename-visited-file
       (expand-file-name (file-name-nondirectory file) archive-dir))))

  (setq org-agenda-start-with-log-mode t)
  (setq org-agenda-window-setup 'current-window)
  (setq org-indirect-buffer-display 'current-window)
  (setq org-log-done 'time)
  (setq org-log-into-drawer t)

  (require 'org-habit)
  (require 'org-protocol)
  (add-to-list 'org-modules 'org-habit)
  (setq org-habit-graph-column 60)

  (setq org-todo-keywords
        '((sequence "EXTERNAL" "|")
          (sequence "GOAL" "|" "OK" "IDEA" "OBSERVATION")
          (sequence "TODO" "|" "MOVED" "DONE(c)" "CANC(k@)")
          (sequence "EMAIL" "|")))

  ;; Save Org buffers after refiling!
  (advice-add 'org-refile :after 'org-save-all-org-buffers)

  ;; Use find-file instead of file-find-other-window
  (setf (cdr (assoc 'file org-link-frame-setup)) 'find-file)

  (setq org-tag-alist
        '((:startgroup)
          ("seminar" . ?s)
          (:endgroup)
          ("review" . ?r)
          ("interesting" . ?i)
          ("now" . ?n)))

  (setq org-capture-templates
        `(
          ("e" "Email Capture")
          ;; TODO Update this
          ;; ("ea" "Main Agenda" entry
          ;;  (file+olp agenda-mail "EMAIL")
          ;;  "** TODO Check this email %a"
          ;;  :immediate-finish t)
          ))

  (define-key org-mode-map (kbd "C-c d")
              (lambda () (interactive) (org-todo "DONE")))
  (define-key org-mode-map (kbd "C-c t")
              (lambda () (interactive) (org-todo "TODO")))
  (define-key org-mode-map (kbd "C-c k")
              (lambda () (interactive) (org-todo "CANC")))
  (define-key org-mode-map (kbd "C-c i")
              (lambda () (interactive) (org-todo "IDEA")))
  (define-key org-mode-map (kbd "C-c o")
              (lambda () (interactive) (org-todo "OK")))
  (define-key org-mode-map (kbd "C-c C-<return>")
              'org-insert-heading-respect-content)
  (define-key org-mode-map (kbd "C-c C-<SPC>")
              'org-insert-subheading)
  (define-key org-mode-map (kbd "C-c <return>")
              'org-meta-return)
  (define-key org-mode-map (kbd "C-c s")
              (lambda () (interactive) (org-sort-buffer)))

  (my/org-font-setup))

(my/leader-keys
  "o" '(:ignore t :which-key "(o)rg")
  "oa" '(org-agenda nil :which-key "org-(a)genda")
  "oc" '(org-capture nil :which-key "org-(c)apture")
  "ou" '(my/org-uncheck-all nil :which-key "(u)nchek boxes")
  "ot" '(:ignore t :which-key "org-(t)able")
  "otd" '(org-table-blank-field nil :which-key "(d)elete cell")
  )

(use-package org-mime
  :ensure t
  :defer t)

(defun org-sort-buffer ()
  "Sort all entries in the current buffer, recursively."
  (interactive)
  (mark-whole-buffer)
  (org-sort-entries nil ?o)
  (org-map-entries (lambda ()
                     (condition-case x
                         (org-sort-entries nil ?o)
                       (user-error)))))

(use-package evil-org
  :ensure t
  :after org
  :hook (org-mode . (lambda () evil-org-mode))
  :config
  (require 'evil-org-agenda)
  (evil-org-agenda-set-keys))

(unless (boundp 'org-latex-classes)
  (setq org-latex-classes nil))

(add-to-list 'org-latex-classes
             '("myarticle"
               "\\documentclass{article}
                  [NO-DEFAULT-PACKAGES]
                 \\usepackage{symbols}"
               ("\\section{%s}" . "\\section*{%s}")
               ("\\subsection{%s}" . "\\subsection*{%s}")
               ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
               ("\\paragraph{%s}" . "\\paragraph*{%s}")
               ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))

(add-to-list 'org-latex-classes
             '("myreport"
               "\\documentclass[peerreview]{IEEEtran}
                  [NO-DEFAULT-PACKAGES]
                 \\usepackage{symbols}"
               ("\\section{%s}" . "\\section*{%s}")
               ("\\subsection{%s}" . "\\subsection*{%s}")
               ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
               ("\\paragraph{%s}" . "\\paragraph*{%s}")
               ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))

(use-package org-download
  :after org)

(use-package org-roam
  :init
  (setq org-roam-v2-ack t)
  :custom
  (org-roam-directory "~/Documents/Org-Files")

  (org-roam-completion-everywhere t)
  (org-roam-capture-templates
   '(("d" "default" plain
      "%?"
      :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org" "#+TITLE: ${title}\n")
      :unnarrowed t)
     ("l" "lecture" plain
      (file "~/Documents/Org-Files/Templates/lecture.org")
      :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org" "#+TITLE: ${title}\n#+DATE: %U\n")
      :unnarrowed t)
     ("m" "meeting" plain
      (file "~/Documents/Org-Files/Templates/meeting.org")
      :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org" "#+TITLE: ${title}\n#+DATE: %U\n")
      :unnarrowed t)))
  :bind (("C-x n f" . org-roam-node-find)
         ("C-x n i" . org-roam-node-insert)
         :map org-mode-map
         ("C-M-i" . completion-at-point)
         ("C-<return>" . vertico-exit-input))
  :config
  (org-roam-setup))

(use-package ox-reveal
  :after ox)

(use-package org-bullets
  :hook (org-mode . org-bullets-mode)
  :custom
  (org-bullets-bullet-list '("◉" "○" "●" "○" "●" "○" "●")))

(defun fill-buffer ()
  (interactive)
  (save-excursion
    (save-restriction
      (widen)
      (fill-region (point-min) (point-max)))))

(defun my/org-mode-visual-fill ()
  (olivetti-mode 1)
  (visual-line-mode 1))

(use-package olivetti
  :hook ((org-mode . my/org-mode-visual-fill)
         (markdown-mode . my/org-mode-visual-fill)
         (TeX-mode . my/org-mode-visual-fill)
         (latex-mode . my/org-mode-visual-fill)
         (LaTeX-mode . my/org-mode-visual-fill)
         (mu4e-main-mode . my/org-mode-visual-fill))
  :custom
  (olivetti-style 'fancy)
  (olivetti-margin-width 5)
  (olivetti-body-width 85))

(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(olivetti-fringe ((t :background "#242424"))))

;; (custom-set-faces
;;  '(olivetti-fringe ((t :background unspecified))))
(defun custom-olivetti-mode-on-hook ()
  (setq-local flycheck-indication-mode 'left-margin))

(defun custom-olivetti-mode-off-hook ()
  (kill-local-variable 'flycheck-indication-mode))

(add-hook 'olivetti-mode-on-hook 'custom-olivetti-mode-on-hook)
(add-hook 'olivetti-mode-off-hook 'custom-olivetti-mode-off-hook)

(defun my/org-babel-tangle-config ()
  (when (string-equal (file-name-directory (buffer-file-name))
                      (expand-file-name user-emacs-directory))
    (let ((org-confirm-babel-evaluate nil))
      (org-babel-tangle))))

(add-hook 'org-mode-hook (lambda () (add-hook 'after-save-hook #'my/org-babel-tangle-config)))

(use-package projectile
  :after orderless
  :diminish projectile-mode
  :config (projectile-mode)
  :bind-keymap
  ("C-c p" . projectile-command-map)
  :init
  ;; NOTE: Set this to the folder where you keep your Git repos!
  (setq projectile-project-search-path
	'("~/Documents/Projects"))
  (setq projectile-switch-project-action #'projectile-dired))

(use-package yasnippet
  :config
  (setq yas-snippet-dirs `(,(expand-file-name "snippets" user-emacs-directory)))
  (setq yas-key-syntaxes '(yas-longest-key-from-whitespace "w_.()" "w_." "w_" "w"))
  (define-key yas-minor-mode-map (kbd "C-g") 'evil-normal-state)
  (define-key yas-keymap (kbd "C-g") 'evil-normal-state)
  (yas-global-mode 1))

(use-package yasnippet-snippets)

(load
 (expand-file-name "snippets/yasnippet-scripts.el" user-emacs-directory))

(defun restart-yasnippet ()
  (interactive)
  (add-hook 'post-command-hook #'my-yas-try-expanding-auto-snippets))

(defun my/org-yas-condition ()
  "Disable YASnippet expansion inside Org source blocks."
  (not (org-in-src-block-p)))

(defun my/yasnippet-capf (&optional interactive)
  "Offer snippet completions only when buffer conditions allow expansion."
  (when (yas--require-template-specific-condition-p)
    (yasnippet-capf interactive)))

(add-hook 'org-mode-hook
          (lambda ()
            (setq-local yas-buffer-local-condition
                        '(my/org-yas-condition))))

(use-package perspective
  :ensure t
  :bind (("C-x k" . persp-kill-buffer*)
         ("C-x C-b" . consult-buffer))
  :custom
  (persp-mode-prefix-key (kbd "M-p"))
  :init
  (persp-mode))

(use-package avy
  :config
  (setq avy-all-windows 'all-frames)
  (global-set-key (kbd "C-:") 'avy-goto-char))

(defun my/lsp-mode-setup ()
  (setq lsp-headerline-breadcrumb-segments '(path-up-to-project file symbols))
  (lsp-headerline-breadcrumb-mode))

(when (not (version< emacs-version "26.1"))
  (use-package lsp-mode
    :commands (lsp lsp-deferred)
    :hook (lsp-mode . my/lsp-mode-setup)
    :init
    (setq lsp-keymap-prefix "C-l")
    (setq read-process-output-max (* 1024 1024))
    :config
    (setq lsp-completion-provider :none)
    (defun corfu-lsp-setup ()
      (setq-local completion-styles '(orderless)
                  completion-category-defaults nil))
    (add-hook 'lsp-mode-hook #'corfu-lsp-setup)
    (lsp-enable-which-key-integration t)))

(when (not (version< emacs-version "26.1"))
  (use-package lsp-ui
    :hook (lsp-mode . lsp-ui-mode)
    :custom
    (lsp-ui-doc-position 'bottom)))

(when (fboundp 'module-load)
  (use-package tree-sitter
    :commands (treesit-install-language-grammar nf/treesit-install-all-languages)
    :hook ((latex-mode python-mode rustic-mode) . tree-sitter-hl-mode)
    :init
    (setq treesit-language-source-alist
          '((latex . ("https://github.com/latex-lsp/tree-sitter-latex"))))
    :config
    (add-to-list 'tree-sitter-major-mode-language-alist
                 '(rustic-mode . rust))
    (add-to-list 'tree-sitter-major-mode-language-alist
                 '(TeX-mode . latex))
    (add-to-list 'tree-sitter-major-mode-language-alist
                 '(LaTeX-mode . latex))
    (add-to-list 'tree-sitter-major-mode-language-alist
                 '(latex-mode . latex))
    (add-to-list 'tree-sitter-major-mode-language-alist
                 '(bibtex-mode . bibtex))
    (add-to-list 'tree-sitter-major-mode-language-alist
                 '(org-mode . org))
    (add-to-list 'tree-sitter-major-mode-language-alist
                 '(c-mode . c))
    (add-to-list 'tree-sitter-major-mode-language-alist
                 '(cpp-mode . cpp))
    (add-to-list 'tree-sitter-major-mode-language-alist
                 '(python-mode . python))
    (add-to-list 'tree-sitter-major-mode-language-alist
                 '(typescript-mode . typescript))
    (defun nf/treesit-install-all-languages ()
      "Install all languages specified by `treesit-language-source-alist'."
      (interactive)
      (let ((languages (mapcar 'car treesit-language-source-alist)))
        (dolist (lang languages)
          (treesit-install-language-grammar lang)
          (message "`%s' parser was installed." lang)

          (sit-for 0.75))))))

(when (fboundp 'module-load)
  (use-package tree-sitter-langs
    :after tree-sitter))

(when (not (version< emacs-version "26.1"))
  (use-package treemacs
    :bind
    (:map global-map
          ([f4] . treemacs)
          ([f5] . treemacs-select-window))
    :config
    (setq treemacs-is-never-other-window t)))

(when (not (version< emacs-version "26.1"))
  (use-package treemacs-evil
    :after treemacs evil))

(when (not (version< emacs-version "26.1"))
  (use-package lsp-treemacs
    :after lsp))

;; (when (not (version< emacs-version "26.1"))
;;   (use-package dap-mode
;;                                         ;; :custom
;;                                         ;; (lsp-enable-dap-auto-configure nil)
;;                                         ;; :config
;;                                         ;; (dap-ui-mode 1)
;;     :commands dap-debug
;;     :config
;;                                         ;; Set up Node debugging
;;     (require 'dap-node)
;;     (dap-node-setup) ;; Automatically installs Node debug adapter if needed

;;                                         ;; Bind `C-c l d` to `dap-hydra` for easy access
;;     (general-define-key
;;      :keymaps 'lsp-mode-map
;;      :prefix lsp-keymap-prefix
;;      "d" '(dap-hydra t :wk "debugger"))))

(use-package typescript-mode
  :mode "\\.ts\\'"
  :hook (typescript-mode . lsp-deferred)
  :config
  (setq typescript-indent-level 2))

(use-package rustic
  :defer t)

(add-hook 'c-mode-hook 'lsp)
(add-hook 'c++-mode-hook 'lsp)

;;(setq LaTeX-mode-map latex-mode-map)

(add-hook 'TeX-mode-hook 'outline-minor-mode)
(add-hook 'LaTeX-mode-hook 'outline-minor-mode)
(add-hook 'latex-mode-hook 'outline-minor-mode)

(add-hook 'TeX-mode-hook 'lsp)
(add-hook 'LaTeX-mode-hook 'lsp)
(add-hook 'latex-mode-hook 'lsp)

(add-hook 'TeX-mode-hook 'turn-on-reftex)
(add-hook 'LaTeX-mode-hook 'turn-on-reftex)
(add-hook 'latex-mode-hook 'turn-on-reftex)

(add-hook 'TeX-mode-hook #'auto-fill-mode)
(add-hook 'LaTeX-mode-hook #'auto-fill-mode)
(add-hook 'latex-mode-hook #'auto-fill-mode)
(setq-default fill-column 80)

(add-hook 'TeX-mode-hook #'display-fill-column-indicator-mode)
(add-hook 'LaTeX-mode-hook #'display-fill-column-indicator-mode)
(add-hook 'latex-mode-hook #'display-fill-column-indicator-mode)

(when (not (version< emacs-version "26.1"))
  (use-package lsp-latex
    :bind (:map lsp-mode-map
                ("C-l w r" . lsp-workspace-restart)
                ("C-l w b" . lsp-latex-build))
    :config
    ;; (setq lsp-completion-provider :none)
    ;; (setq auto-complete-mode -1)
    (setq
     lsp-latex-build-executable "latexmk"
     lsp-latex-build-args
     '("-pdf"
       "-interaction=nonstopmode"
       "-file-line-error"
       "-halt-on-error"
       "-synctex=1"
       "-cd"
       "%f")
     ;; Disable with M-x set-variable while running make watch; re-enable after.
     lsp-latex-build-on-save t
     lsp-latex-build-forward-search-after nil
     lsp-latex-forward-search-executable
     "/Applications/Skim.app/Contents/SharedSupport/displayline"
     lsp-latex-forward-search-args '("-r" "%l" "%p" "%f"))))

(defun get-bibtex-from-doi (doi)
  "Get a BibTeX entry from the DOI"
  (interactive "MDOI: ")
  (let ((url-mime-accept-string "text/bibliography;style=bibtex"))
    (with-current-buffer
        (url-retrieve-synchronously
         (format "http://dx.doi.org/%s"
                 (replace-regexp-in-string "http://dx.doi.org/" "" doi)))
      (switch-to-buffer (current-buffer))
      (goto-char (point-max))
      (setq bibtex-entry
            (buffer-substring
             (string-match "@" (buffer-string))
             (point)))
      (kill-buffer (current-buffer))))
  (insert (decode-coding-string bibtex-entry 'utf-8))
  (bibtex-fill-entry))

(when (not (version< emacs-version "26.3"))
  (use-package tex
    :defer t
    :ensure auctex
    :config
    (setq compilation-scroll-output t)
    (setq TeX-auto-save t)
    (setq TeX-parse-self t)
    (setq-default TeX-master nil)
    (setq reftex-plug-into-AUCTeX t)
    (setq reftex-insert-label-flags (list t nil))
    (setq reftex-ref-macro-prompt nil)
    (setq font-latex-fontify-script nil)))

(with-eval-after-load 'latex
  (define-key LaTeX-mode-map [f9] #'compile))

(add-to-list 'auto-mode-alist '("\\.tex\\'" . LaTeX-mode))

;;(use-package outline-magic)

;;(evil-define-key 'normal
;;  outline-minor-mode-map (kbd "<tab>") 'outline-toggle-children)
;;(evil-define-key 'normal
;;  outline-minor-mode-map (kbd "<S-tab>") 'outline-cycle)

(my/leader-keys
  "l" '(:ignore t :which-key "(l)atex related")
  "lr" '((lambda () (interactive)
           (reftex-view-crossref))
         :which-key "Goto xref (r)erence")
  "lp" '((lambda () (interactive)
           (yasnippet/goto-parent-file))
         :which-key "Goto (p)arent")
  "lF" '((lambda () (interactive)
           (LaTeX-fill-buffer nil))
         :which-key "Latex (F)ill buffer")
  "lf" '((lambda () (interactive)
           (lsp-latex-forward-search))
         :which-key "Latex (f)orward search"))

(use-package consult-reftex
  :after consult
  :straight
  (:type git
         :host github
         :repo "karthink/consult-reftex"))

(when (not (version< emacs-version "27.1"))
  (use-package citar
    :bind (("C-c b" . citar-insert-citation)
           :map minibuffer-local-map
           ("M-b" . citar-insert-preset))
    :custom
    (citar-bibliography
     '("~/Documents/My-Library/references.bib"))))

(use-package typst-mode
  :mode "\\.typ\\'"
  :straight
  (:type git
         :host github
         :repo "Ziqi-Yang/typst-mode.el"))

(use-package python-mode
  :ensure t
  :hook (python-mode . lsp-deferred)
  :custom
  (python-shell-interpreter "python3")
  ;; (dap-python-executable "python3")
  ;; (dap-python-debugger 'debugpy)
  :config
  ;; (require 'dap-python)
  (setq python-indent-offset 2)
  (setq python-indent 2)
  (add-hook 'python-mode-hook
            (function (lambda ()
                        (setq indent-tabs-mode nil
                              tab-width 2)))))

(use-package pyvenv
  :after python-mode
  :config
  (pyvenv-mode 1))

(use-package jupyter
  :defer t
  :init
  (defun my/jupyter-locate-python (locate)
    "Return the Python that runs the local `jupyter' command.
Homebrew's python3 can be newer than the Python Jupyter is installed in,
and LOCATE finds that python3 first.  Remote directories use LOCATE."
    (or (and (not (file-remote-p default-directory))
             (when-let* ((jupyter (executable-find "jupyter")))
               (with-temp-buffer
                 (insert-file-contents jupyter nil 0 256)
                 (and (looking-at "#!\\(/\\S-+\\)") (match-string 1)))))
        (funcall locate)))
  (with-eval-after-load 'jupyter-env
    (advice-add 'jupyter-locate-python :around #'my/jupyter-locate-python))
  (defun my/jupyter-repl-ret ()
    "Copy the code of the earlier cell at point into the prompt.
At the prompt, or outside a cell's code, call `jupyter-repl-ret'."
    (interactive)
    (if (and (jupyter-repl-cell-line-p) (jupyter-repl-cell-finalized-p))
        (let ((code (substring-no-properties (jupyter-repl-cell-code))))
          (goto-char (point-max))
          (jupyter-repl-replace-cell-code code)
          (goto-char (point-max)))
      (jupyter-repl-ret)))
  ;; Evil's normal state shadows the REPL's RET with `evil-ret'.
  (with-eval-after-load 'jupyter-repl
    (evil-define-key 'normal jupyter-repl-mode-map
      (kbd "RET") #'my/jupyter-repl-ret)
    (evil-set-initial-state 'jupyter-repl-mode 'insert)))

(use-package maplev
  :straight (maplev :type git
                    :host github
                    :repo "JoeRiel/maplev")
  :mode (("\\.mpl\\'" . maplev-mode)
         ("\\.mm\\'" . maplev-mode)))

(use-package wolfram-mode
  :mode ("\\.m\\'" "\\.wl\\'")
  :config
  (setq wolfram-program "/usr/local/bin/MathKernel")
  (setq wolfram-path "~/.Mathematica"))

(use-package toml-mode
  :defer t)

(setq scheme-program-name "racket")
(setq auto-mode-alist
      (cons '("\\.rkt\\'" . scheme-mode)
            auto-mode-alist))

(defun run-scheme2 ()
  "Run scheme-program-name and disable geiser-mode."
  (interactive)
  (split-window-right)
  (geiser-mode -1)
  (windmove-right)
  (run-scheme scheme-program-name))

(defun run-scheme3 ()
  "Run scheme-program-name and disable geiser-mode."
  (interactive)
  (split-window-right)
  (windmove-right)
  (run-scheme scheme-program-name))

(use-package haskell-mode
  :mode "\\.hs\\'"
  ;;:hook (haskell-mode . lsp-deferred)
  :config
  (setq haskell-program-name "/usr/bin/ghci")
  (add-hook 'haskell-mode-hook 'turn-on-haskell-doc-mode)
  ;; Choose indentation mode (the latter requires haskell-mode >= 2.5):
  (add-hook 'haskell-mode-hook 'turn-on-haskell-indent)
  ;; (add-hook 'haskell-mode-hook 'turn-on-haskell-indentation)
  )
(use-package lsp-haskell
  :after lsp-mode)

(use-package parinfer
  :disabled
  :hook ((clojure-mode . parinfer-mode)
         (emacs-lisp-mode . parinfer-mode)
         (common-lisp-mode . parinfer-mode)
         (scheme-mode . parinfer-mode)
         (lisp-mode . parinfer-mode))
  :config
  (setq parinfer-extensions
        '(defaults       ;; should be included.
          pretty-parens  ;; different paren styles for different modes.
          evil           ;; If you use Evil.
          smart-tab      ;; C-b & C-f jump positions and smart shift with tab & S-tab.
          smart-yank)))  ;; Yank behavior depend on mode.

(my/leader-keys
  "tp" 'parinfer-toggle-mode)

(use-package websocket
  :defer t)

(use-package typst-preview
  :commands (typst-preview-mode typst-preview-start)
  :init
  ;; start preview automatically when typst-preview-mode is activated
  (setq typst-preview-autostart t)
  ;; open browser automatically when typst-preview-start is run
  (setq typst-preview-open-browser-automatically t)

  :custom
  ;; this is the default option; other options are `eaf-browser' or `xwidget'.
  (typst-preview-browser "default")
  ;; invert colors depending on system theme
  (typst-preview-invert-colors "auto")
  ;; path to tinymist binary (relative or absolute)
  (typst-preview-executable "tinymist")
  ;; enable partial rendering
  (typst-preview-partial-rendering t)

  :config
  (define-key typst-preview-mode-map (kbd "C-c C-j") 'typst-preview-send-position))

(use-package corfu
  :after orderless
  ;; Optional customizations
  :general
  (:keymaps 'corfu-map
            :states 'insert
            "C-n" #'corfu-next
            "C-p" #'corfu-previous
            "<return>" #'corfu-insert
            "M-d" #'corfu-show-documentation
            "M-l" #'corfu-show-location)
  :custom
  (corfu-cycle t)                ;; Enable cycling for `corfu-next/previous'
  (corfu-auto t)                 ;; Enable auto completion
  (corfu-separator ?\s)          ;; Orderless field separator
  ;; (corfu-quit-at-boundary nil)
  ;; Never quit at completion boundary
  ;; (corfu-quit-no-match nil)
  ;; Never quit, even if there is no match
  ;; (corfu-preview-current nil)
  ;; Disable current candidate preview
  ;; (corfu-preselect 'prompt)
  ;; Preselect the prompt
  ;; (corfu-on-exact-match nil)
  ;; Configure handling of exact matches
  (corfu-min-width 80)
  (corfu-max-width corfu-min-width)
  (corfu-scroll-margin 5)        ;; Use scroll margin
  (corfu-auto-delay 1)
  (corfu-auto-prefix 3)
  ;; (completion-styles '(basic))

  ;; Enable Corfu only for certain modes.
  ;; :hook ((prog-mode . corfu-mode)
  ;;        (shell-mode . corfu-mode)
  ;;        (eshell-mode . corfu-mode))

  ;; Recommended: Enable Corfu globally.
  ;; This is recommended since Dabbrev can be used
  ;; globally (M-/).
  ;; See also `global-corfu-modes'.
  :config
  (setq corfu-popupinfo-delay '(2.0 . 1.0))
  :init
  (global-corfu-mode)
  (corfu-popupinfo-mode))

(use-package kind-icon
  :after corfu
  :custom
  (kind-icon-use-icons nil)
  ;; Have background color be the same as `corfu' face
  ;; background
  (kind-icon-default-face 'corfu-default)
  ;; Use midpoint color between foreground and background
  ;; colors
  ;; ("blended")?
  (kind-icon-blend-background nil)
  (kind-icon-blend-frac 0.08)

  ;; NOTE 2022-02-05: `kind-icon' depends `svg-lib' which creates a cache
  ;; directory that defaults to the `user-emacs-directory'. Here, I change that
  ;; directory to a location appropriate to `no-littering' conventions, a
  ;; package which moves directories of other packages to sane locations.
  (svg-lib-icons-dir (no-littering-expand-var-file-name "svg-lib/cache/")) ;; Change cache dir
  :config
  (add-to-list 'corfu-margin-formatters #'kind-icon-margin-formatter) ; Enable `kind-icon'

  ;; Add hook to reset cache so the icon colors match my theme
  ;; NOTE 2022-02-05: This is a hook which resets the cache whenever I switch
  ;; the theme using my custom defined command for switching themes. If I don't
  ;; do this, then the backgound color will remain the same, meaning it will not
  ;; match the background color corresponding to the current theme. Important
  ;; since I have a light theme and dark theme I switch between. This has no
  ;; function unless you use something similar
  (add-hook 'kb/themes-hooks #'(lambda () (interactive) (kind-icon-reset-cache))))

(use-package cape
  ;; Bind dedicated completion commands
  ;; Alternative prefix keys: C-c p, M-p, M-+, ...
  ;;:bind (("C-c p p" . completion-at-point) ;; capf
  ;;       ("C-c p t" . complete-tag)        ;; etags
  ;;       ("C-c p d" . cape-dabbrev)        ;; or
  ;; dabbrev-completion
  ;;       ("C-c p h" . cape-history)
  ;;       ("C-c p f" . cape-file)
  ;;       ("C-c p k" . cape-keyword)
  ;;       ("C-c p s" . cape-elisp-symbol)
  ;;       ("C-c p e" . cape-elisp-block)
  ;;       ("C-c p a" . cape-abbrev)
  ;;       ("C-c p l" . cape-line)
  ;;       ("C-c p w" . cape-dict)
  ;;       ("C-c p :" . cape-emoji)
  ;;       ("C-c p \\" . cape-tex)
  ;;       ("C-c p _" . cape-tex)
  ;;       ("C-c p ^" . cape-tex)
  ;;       ("C-c p &" . cape-sgml)
  ;;       ("C-c p r" . cape-rfc1345))
  :init
  ;; Add to the global default value of
  ;; `completion-at-point-functions' which is
  ;; used by `completion-at-point'.  The order of the functions
  ;; matters, the
  ;; first function returning a result wins.  Note that the list
  ;; of buffer-local
  ;; completion functions takes precedence over the global list.
  (add-to-list 'completion-at-point-functions #'cape-dabbrev)
  (add-to-list 'completion-at-point-functions #'cape-file)
  ;; (add-to-list 'completion-at-point-functions
  ;; #'cape-elisp-block)
  ;; (add-to-list 'completion-at-point-functions #'cape-history)
  ;; (add-to-list 'completion-at-point-functions #'cape-keyword)
  ;; (add-to-list 'completion-at-point-functions #'cape-tex)
  ;; (add-to-list 'completion-at-point-functions #'cape-sgml)
  ;; (add-to-list 'completion-at-point-functions #'cape-rfc1345)
  ;; (add-to-list 'completion-at-point-functions #'cape-abbrev)
  ;; (add-to-list 'completion-at-point-functions #'cape-dict)
  ;; (add-to-list 'completion-at-point-functions
  ;; #'cape-elisp-symbol)
  ;; (add-to-list 'completion-at-point-functions #'cape-line)
  )

(use-package yasnippet-capf
  :after cape
  :config
  (add-to-list 'completion-at-point-functions #'my/yasnippet-capf)
  (setq yasnippet-capf-lookup-by 'name))

(when (not (version< emacs-version "26.3"))
  (use-package magit
    :commands magit-status
    :custom
    (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)))

(when (not (version< emacs-version "26.3"))
  (use-package forge
    :after magit))

(use-package evil-nerd-commenter
  :after evil
  :bind ("M-/" . evilnc-comment-or-uncomment-lines))

(when (not (version< emacs-version "26.3"))
  (use-package rainbow-mode
    :defer t))

(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

(use-package fzf
  :defer t
  :bind
  ;; Don't forget to set keybinds!
  :config
  (setq fzf/args "-x --color bw --print-query --margin=1,0 --no-hscroll"
        fzf/executable "fzf"
        fzf/git-grep-args "-i --line-number %s"
        ;; command used for `fzf-grep-*` functions
        ;; example usage for ripgrep:
        ;; fzf/grep-command "rg --no-heading -nH"
        fzf/grep-command "grep -nrH"
        ;; If nil, the fzf buffer will appear at the top of the window
        fzf/position-bottom t
        fzf/window-height 15))

(use-package gptel
  :defer t
  :straight
  (:type git
         :host github
         :repo "karthink/gptel")
  :config
  (setq gptel-backend
        (gptel-make-ollama "Ollama"
          :host "localhost:11434"
          :stream t
          :models '("gemma4:e2b")))
  (setq gptel-model "gemma4:e2b")
  ;; (setq gptel-api-key
  ;;       (lambda ()
  ;;         (string-trim
  ;;          (shell-command-to-string
  ;;           "pass show openai"))))
  )

(use-package codex
  :vc (:url "https://github.com/benthamite/codex")
  :bind-keymap
  ("C-c x" . codex-command-map))

(defun claude-grammar-check ()
  "Ask Claude to proofread the current file and list the issues in *compilation*."
  (interactive)
  (unless buffer-file-name (user-error "Buffer is not visiting a file"))
  (save-buffer)
  (let* ((file (file-relative-name buffer-file-name))
         (prompt
          (concat
           "The text on stdin is the file " file ", with line numbers prefixed. "
           "Proofread it for grammar, spelling, punctuation and awkward phrasing. "
           "Ignore markup and commands (LaTeX, Org, Markdown, code). "
           "For each problem print exactly one line:\n"
           file ":LINE: \"ORIGINAL\" -> \"SUGGESTION\" (short reason)\n"
           "Print nothing else.")))
    (compile (format "nl -ba %s | claude -p %s"
                     (shell-quote-argument file)
                     (shell-quote-argument prompt)))))

(use-package term
  :commands term
  :config
  (setq explicit-shell-file-name "zsh")
  (setq term-prompt-regexp "^[^#$%>\n]*[#$%>] *"))

(use-package eterm-256color
  :hook (term-mode . eterm-256color-mode))

(when (eq system-type 'windows-nt)
  (setq explicit-shell-file-name "powershell.exe")
  (setq explicit-powershell.exe-args '()))

(defun my/configure-eshell ()
  ;; Save command history when commands are entered
  (add-hook 'eshell-pre-command-hook 'eshell-save-some-history)

  ;; Truncate buffer for performance
  (add-to-list 'eshell-output-filter-functions 'eshell-truncate-buffer)

  ;; Bind some useful keys for evil-mode
  (evil-define-key
    '(normal insert visual) eshell-mode-map (kbd "C-r") 'counsel-esh-history)
  (evil-define-key
    '(normal insert visual) eshell-mode-map (kbd "<home>") 'eshell-bol)
  (evil-normalize-keymaps)

  (setq eshell-history-size         10000
        eshell-buffer-maximum-lines 10000
        eshell-hist-ignoredups t
        eshell-scroll-to-bottom-on-input t))

(use-package eshell-git-prompt
  :after eshell)

(use-package eshell
  :hook (eshell-first-time-mode . my/configure-eshell)
  :config

  (with-eval-after-load 'esh-opt
    (setq eshell-destroy-buffer-when-process-dies t)
    (setq eshell-visual-commands '("htop" "zsh" "vim")))

  (eshell-git-prompt-use-theme 'powerline))

(use-package vterm
  :commands vterm
  :config
  (setq term-prompt-regexp "^[^#$%>\n]*[#$%>] *")
  (setq vterm-shell "zsh")
  (setq vterm-max-scrollback 10000))

(defun linkify (msg)
  "Returns an org-link"
  (interactive "sDescription: ")
  (insert
   (concat "[[file:"
           (abbreviate-file-name (buffer-file-name))
           "]["
           (if (equal msg "") (buffer-name) msg)
           "]]")))

(defun snakify (input)
  (replace-regexp-in-string
   " "
   "_"
   (downcase input)))

(defun insert-snake ()
  (interactive)
  (insert (snakify (car kill-ring))))

(defun reftexify ()
  (interactive)
  (shell-command "~/.local/scripts/reftexify"))

(defun quicktex (name type)
  (interactive
   (list
    (read-string "Project name: ")
    (read-string "Project type: ")))
  (shell-command (concat "~/.local/bin/quicktex " name " " type)))

(defun fractify ()
  "Choose a file from the current directory (default: current buffer)
and apply the fractify.sh command to it.
The file name is passed as a shell-quoted argument."
  (interactive)
  (let* ((dir default-directory)
         (default (when buffer-file-name
                    (file-name-nondirectory buffer-file-name)))
         (file (read-file-name
                "File: "
                dir
                default
                t)))
    (unless (file-regular-p file)
      (user-error "Not a regular file1: %s" file))
    (shell-command
     (format "%s %s"
             "~/.local/scripts/fractify.sh"
             (shell-quote-argument (expand-file-name file))))))

(use-package dired
  :ensure nil
  :commands (dired dired-jump evil)
  :bind (("C-x C-j" . dired-jump))
  :custom ((dired-listing-switches "-agho --group-directories-first"))
  :config
  (setq dired-guess-shell-alist-user '(("\\.nb?\\'" "open -a Mathematica")
                                       ("\\.pdf\\'" "open -a sioyek")))
  (when (not (version< emacs-version "26.3"))
    (evil-collection-define-key 'normal 'dired-mode-map
      "h" 'dired-single-up-directory
      "l" 'dired-single-buffer)))

(put 'dired-find-alternate-file 'disabled nil)

(add-hook 'dired-mode-hook #'dired-hide-details-mode)

(setq insert-directory-program "gls" dired-use-ls-dired t)
(setq dired-listing-switches "-al --group-directories-first")

(use-package dired-single
  :commands (dired dired-jump)
  :straight
  (:type git
         :host github
         :repo "emacsattic/dired-single"))

(when (not (version< emacs-version "26.1"))
  (use-package all-the-icons-dired
    :hook (dired-mode . all-the-icons-dired-mode)))

(use-package dired-open
  :commands (dired dired-jump)
  :config
  ;; Doesn't work as expected!
  ;; (add-to-list 'dired-open-functions #'dired-open-xdg t)
  (setq dired-open-extensions '(("png" . "feh")
                                ("mkv" . "mpv"))))

(use-package dired-hide-dotfiles
  :hook (dired-mode . dired-hide-dotfiles-mode)
  :config
  (evil-collection-define-key 'normal 'dired-mode-map
    "H" 'dired-hide-dotfiles-mode))

(use-package hide-mode-line
  :defer t)

(defun my/presentation-setup ()
  (setq text-scale-mode-amount 3)
  (hide-mode-line-mode 1)
  (org-display-inline-images)
  (text-scale-mode 1))

(defun my/presentation-end ()
  (hide-mode-line-mode 0)
  (text-scale-mode 0)
  (my/org-mode-setup)
  (my/org-mode-visual-fill))

(use-package org-tree-slide
  :hook ((org-tree-slide-play . my/presentation-setup)
         (org-tree-slide-stop . my/presentation-end))
  :custom
  (org-tree-slide-slide-in-effect t)
  (org-tree-slide-activate-message "Presentation started!")
  (org-tree-slide-deactivate-message "Presentation finished!")
  (org-tree-slide-header t)
  (org-tree-slide-breadcrumbs " // ")
  (org-image-actual-width nil))

(my/leader-keys
  "p" '(:ignore t :which-key "(p)resentation")
  "pp" '(org-tree-slide-move-previous-tree :which-key "Previous slide")
  "pn" '(org-tree-slide-move-next-tree  :which-key "Next slide"))

(use-package simpleclip
  :config
  (simpleclip-mode 1))

(use-package markdown-preview-eww
  :commands markdown-preview-eww)

(use-package sqlite3
  :defer t)

(defvar my/mu4e-path "/opt/homebrew/share/emacs/site-lisp/mu/mu4e/")

(when (file-exists-p (concat my/mu4e-path "mu4e.el"))
  (use-package mu4e
    :ensure nil
    :load-path (lambda () (expand-file-name my/mu4e-path))
    :commands mu4e
    :defer 20 ;; Wait until 20 seconds after startup
    :init
    (setq mu4e-mu-binary "/opt/homebrew/bin/mu")
    :config
    (require 'mu4e)
    (require 'mu4e-org)

    (setq mu4e-change-filenames-when-moving t)

    ;; SMTP settings
    (setq sendmail-program "/opt/homebrew/bin/msmtp"
          message-sendmail-f-is-evil t
          message-sendmail-extra-arguments '("--read-envelope-from")
          send-mail-function 'smtpmail-send-it
          message-send-mail-function 'message-send-mail-with-sendmail)

    (setq smtpmail-debug-info t)
    (setq starttls-use-gnutls t)

    (setq mu4e-update-interval 600)
    (setq mu4e-get-mail-command "mbsync -a")
    (setq mu4e-root-maildir "~/Mail")

    ;; Just plain text
    (with-eval-after-load "mm-decode"
      (add-to-list 'mm-discouraged-alternatives "text/html")
      (add-to-list 'mm-discouraged-alternatives "text/richtext"))

    (defun jcs-view-in-eww (msg)
      (eww-browse-url (concat "file://" (mu4e~write-body-to-html msg))))
    (add-to-list 'mu4e-view-actions '("Eww view" . jcs-view-in-eww) t)

    (setq mu4e-contexts
          (list

           (make-mu4e-context
            :name "Gmail"
            :match-func
            (lambda (msg)
              (when msg
                (string-prefix-p
		 "/gmail" (mu4e-message-field msg :maildir))))
            :vars '((user-mail-address  . "jcastellanos34@gmail.com")
                    (user-full-name     . "Jose Abel Castellanos Joo")
                    (mu4e-drafts-folder . "/gmail/[Gmail]/Drafts")
                    (mu4e-sent-folder   . "/gmail/[Gmail]/Sent Mail")
                    (mu4e-refile-folder . "/gmail/[Gmail]/All Mail")
                    (mu4e-trash-folder  . "/gmail/[Gmail]/Trash")
                    (smtpmail-smtp-server . "smtp.gmail.com")
                    (smtpmail-smtp-service . 587)
                    (smtpmail-debug-info . t)
                    (smtpmail-stream-type . starttls)))

           (make-mu4e-context
            :name "gmail 2"
            :match-func
            (lambda (msg)
              (when msg
                (string-prefix-p
		 "/gmail" (mu4e-message-field msg :maildir))))
            :vars '((user-mail-address  . "jcastellanosjoo@gmail.com")
                    (user-full-name     . "Jose Abel Castellanos Joo")
                    (mu4e-drafts-folder . "/gmail2/[Gmail]/Drafts")
                    (mu4e-sent-folder   . "/gmail2/[Gmail]/Sent Mail")
                    (mu4e-refile-folder . "/gmail2/[Gmail]/All Mail")
                    (mu4e-trash-folder  . "/gmail2/[Gmail]/Trash")
                    (smtpmail-smtp-server . "smtp.gmail.com")
                    (smtpmail-smtp-service . 587)
                    (smtpmail-debug-info . t)
                    (smtpmail-stream-type . starttls)))
           ))

    (setq mu4e-context-policy 'pick-first)

    (setq mu4e-maildir-shortcuts
          '(("/gmail/INBOX" . ?i)
            ("/gmail/[Gmail]/Sent Mail"  . ?s)
            ("/gmail/[Gmail]/Trash" . ?t)
            ("/gmail2/INBOX" . ?I)
            ("/gmail2/[Gmail]/Sent Mail"  . ?S)
            ("/gmail2/[Gmail]/Trash" . ?T)
            ))
    ;; UX settings
    (setq mu4e-use-fancy-chars t)
    (setq mu4e-attachment-dir  "~/tosend")
    (setq mu4e-headers-show-threads nil)
    (setq mu4e-confirm-quit nil)
    (setq mu4e-headers-results-limit -1)
    (setq mu4e-compose-signature "Best,\nJose")
    (setq message-citation-line-format "On %d %b %Y at %R, %f wrote:\n")
    (setq message-citation-line-function
          'message-insert-formatted-citation-line)
    (setq mu4e-headers-fields '((:flags . 5)
                                (:human-date . 12)
                                (:from . 22)
                                (:subject)))
    ;; Display
    (setq
     mu4e-view-show-addresses t
     mu4e-view-show-images t
     mu4e-view-image-max-width 800
     mu4e-hide-index-messages t)
    (with-eval-after-load 'mu4e
      (load
       (expand-file-name
        "scripts/mu4e-view-save-all-attachments.el"
        user-emacs-directory)))))

(use-package jinx
  :defer t
  :init
  (setenv "PKG_CONFIG_PATH"
          (concat "/opt/homebrew/opt/glib/lib/pkgconfig/:"
                  (getenv "PKG_CONFIG_PATH")))
  (add-to-list 'vertico-multiform-categories
               '(jinx grid (vertico-grid-annotate . 20)))
  (vertico-multiform-mode 1))

(use-package atomic-chrome
  :config
  (setq atomic-chrome-buffer-open-style 'full)
  (setq atomic-chrome-url-major-mode-alist
        '(("github\\.com" . poly-markdown+r-mode)
          ;; Use the same AUCTeX mode as local .tex files.
          ("\\`\\(?:https?://\\)?\\(?:[[:alnum:]-]+\\.\\)*overleaf\\.com\\(?::[0-9]+\\)?\\(?:[/?#]\\|\\'\\)"
           . LaTeX-mode)))
  (atomic-chrome-start-server))

(use-package try
  :defer t)

(use-package zoxide
  :defer t)

(use-package lorem-ipsum
  :defer t)

(use-package chess
  :defer t)

(use-package gnuplot
  :defer t)

(use-package pdf-tools
  :defer t
  ;; Installs pdf-tools on the first PDF opened, not at startup.
  :init
  (pdf-loader-install :no-query)
  :config
  ;; Vertical wheel/two-finger scrolling advances pages at their edges.
  (setq-default pdf-view-continuous t)

  (defun my/pdf-view-mouse-zoom (event)
    "Zoom the PDF under the mouse with Ctrl+wheel EVENT."
    (interactive "@e")
    (call-interactively
     (if (memq (event-basic-type event) '(wheel-up mouse-4))
         #'pdf-view-enlarge
       #'pdf-view-shrink)))

  (defun my/pdf-view-mouse-horizontal-scroll (event)
    "Scroll the PDF horizontally using mouse wheel EVENT."
    (interactive "@e")
    (if (memq (event-basic-type event)
              '(wheel-up mouse-4 wheel-right mouse-7))
        (image-scroll-right 4)
      (image-scroll-left 4)))

  (defun my/pdf-view-scroll-left (&optional count)
    "Move the PDF viewport left by 20 columns, repeated COUNT times."
    (interactive "p")
    (image-backward-hscroll (* 20 (or count 1))))

  (defun my/pdf-view-scroll-right (&optional count)
    "Move the PDF viewport right by 20 columns, repeated COUNT times."
    (interactive "p")
    (image-forward-hscroll (* 20 (or count 1))))

  ;; Use a visible step: the built-in commands move just one column.
  (define-key pdf-view-mode-map [left] #'my/pdf-view-scroll-left)
  (define-key pdf-view-mode-map [right] #'my/pdf-view-scroll-right)
  (with-eval-after-load 'evil
    (evil-define-key* '(normal motion) pdf-view-mode-map
      [left] #'my/pdf-view-scroll-left
      [right] #'my/pdf-view-scroll-right))

  ;; Bind both modern wheel events and older mouse-4/mouse-5 events.
  (dolist (key '("<C-wheel-up>" "<C-wheel-down>"
                 "<C-mouse-4>" "<C-mouse-5>"))
    (define-key pdf-view-mode-map (kbd key) #'my/pdf-view-mouse-zoom))
  ;; Shift + vertical wheel scrolls horizontally.  Also handle native
  ;; horizontal trackpad gestures, including shifted events on macOS.
  (dolist (key '("<S-wheel-up>" "<S-wheel-down>"
                 "<S-mouse-4>" "<S-mouse-5>"
                 "<wheel-left>" "<wheel-right>" "<mouse-6>" "<mouse-7>"
                 "<S-wheel-left>" "<S-wheel-right>"
                 "<S-mouse-6>" "<S-mouse-7>"))
    (define-key pdf-view-mode-map (kbd key)
                #'my/pdf-view-mouse-horizontal-scroll)))

(use-package org-noter
  :defer t
  :init
  ;; Only load the PDF backend; skip nov (epub) and djvu modules.
  (setq org-noter-supported-modes (quote (doc-view-mode pdf-view-mode))))

(use-package zotxt
  ;; Defined in :config below; calling it loads zotxt.
  :commands zotero-export-bibtex-at-point
  :config

  (defun zotero-export-bibtex-at-point ()
    "Export the Zotero item whose link is at or around point as BibTeX."
    (interactive)
    (let* ((pattern "zotero://select/items/[0-9]+_\\([A-Z0-9]+\\)")
           (start (line-beginning-position))
           (end (line-end-position))
           (url nil)
           (item-key nil))

      ;; Search the current line for a Zotero link containing point.
      (save-excursion
        (goto-char start)
        (while (and (not url)
                    (re-search-forward pattern end t))
          (when (and (<= (match-beginning 0) (point))
                     (>= (match-end 0) (point)))
            (setq url (match-string 0)
                  item-key (match-string 1)))))

      ;; If point isn't inside the URL itself, search for the
      ;; Zotero link on the current line.
      (unless item-key
        (save-excursion
          (goto-char start)
          (when (re-search-forward pattern end t)
            (setq url (match-string 0)
                  item-key (match-string 1)))))

      (if item-key
          (let ((bibtex
                 (string-trim
                  (shell-command-to-string
                   (format
                    "curl -s 'http://localhost:23119/api/users/0/items/%s?format=bibtex'"
                    item-key)))))
            (if (string-empty-p bibtex)
                (user-error "Zotero returned no BibTeX for %s" item-key)
              (kill-new bibtex)
              (message "BibTeX for %s copied to clipboard" item-key)))
        (user-error "No Zotero link found on this line"))))
  )

(use-package org-zotxt
  :ensure nil                         ; Provided by the zotxt package.
  :after org
  :commands (org-zotxt-insert-reference-link org-zotxt-open-attachment)
  :hook (org-mode . org-zotxt-mode)
  :custom
  (org-zotxt-link-description-style :title)
  :config
  (defun my/org-zotxt-title-deferred (original item)
    "Fetch ITEM's title asynchronously, or call ORIGINAL for other styles."
    ;; Bypass zotxt-key-to-title's synchronous helper, which fails with
    ;; a deferred type error in the installed zotxt build.
    (if (eq org-zotxt-link-description-style :title)
        (deferred:nextc
         (zotxt--request-deferred
          (format "%s/items" zotxt-url-base)
          :params `(("key" . ,(plist-get item :key)) ("format" . "full"))
          :parser #'zotxt--json-read)
         (apply-partially
          (lambda (item response)
            (let ((data (elt (request-response-data response) 0)))
              (plist-put (copy-tree item) :title
                         (or (cdr (assq 'title-short data))
                             (cdr (assq 'title data))))))
          item))
      (funcall original item)))
  (advice-add 'org-zotxt-get-item-link-text-deferred :around
              #'my/org-zotxt-title-deferred))

(defun my/org-zotxt-open-at-point ()
  "Open the attachment of the Zotero link at point via `org-zotxt'.
Meant for `org-open-at-point-functions': return non-nil when point
is on a zotero link so `org-open-at-point' stops there."
  (let ((ct (org-element-context)))
    (when (and (eq (org-element-type ct) 'link)
               (string= (org-element-property :type ct) "zotero"))
      (require 'org-zotxt)
      (org-zotxt-open-attachment current-prefix-arg)
      t)))

(with-eval-after-load 'org
  (add-hook 'org-open-at-point-functions #'my/org-zotxt-open-at-point))

(my/leader-keys
  "z" '(:ignore t :which-key "(z)otero related")
  "zz" '(org-zotxt-mode :which-key "enable (z)otxt")
  "zi" '(org-zotxt-insert-reference-link :which-key "(i)nsert zotero entry")
  "zo" '(org-zotxt-open-attachment :which-key "(o)pen zotero entry")
  "zr" '(zotero-export-bibtex-at-point :which-key "get bibtex (r)eference to clipboard"))
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(org-agenda-files
   '("~/Documents/Org-Files/20260520164631-weight_control.org"
     "/Users/typesarespaces/Documents/Org-Files/20260423173343-main_agenda.org"
     "/Users/typesarespaces/Documents/Org-Files/20260423174506-current_work.org"
     "/Users/typesarespaces/Documents/Org-Files/20231115200616-qm_seminar.org"
     "/Users/typesarespaces/Documents/Org-Files/20260423174626-algebraic_combinatorics_seminar.org"
     "/Users/typesarespaces/Documents/Org-Files/20260428165951-saturated_quadratic_module.org"
     "/Users/typesarespaces/Documents/Org-Files/20260428165645-monogenic_quadratic_module_certificates.org"
     "/Users/typesarespaces/Documents/Org-Files/20260511204944-general_case_univariate_quadratic_modules.org"
     "/Users/typesarespaces/Documents/Org-Files/20260626124850-pavithra_prabhakar_postdoc_discussion.org"
     "/Users/typesarespaces/Documents/Org-Files/20260819135302-postdoc_tasks.org"
     "/Users/typesarespaces/Documents/Org-Files/20261208123210-rajesh_mentorship.org"
     "/Users/typesarespaces/Documents/Org-Files/20261116084413-postdoc_paper_reviews.org"
     "/Users/typesarespaces/Documents/Org-Files/20260721081408-quantum_research.org"
     "/Users/typesarespaces/Documents/Org-Files/20260930165052-uwaterloo_seminar.org"
     "/Users/typesarespaces/Documents/Org-Files/20261008091120-quantumspeedup_project.org"
     "/Users/typesarespaces/Documents/Org-Files/20261023184453-learning_automata_switch_linear_systems.org"
     "/Users/typesarespaces/Documents/Org-Files/20260724112641-todolater.org")))
