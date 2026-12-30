;;; init.el --- My init file. -*- lexical-binding: t; -*-

;;; Commentary:

;; Kevin Depue (2025)
;; https://github.com/wusticality

;;; Code:

;; TODO: Figure out mark history ring.
;; TODO: Experiment with project.el.
;; TODO: Explore restclient.el alternatives.

;;
;; variables
;;

(defvar is-mac (eq system-type 'darwin)
  "Non-nil if Emacs is running on mac.")

(defvar is-gnu (eq system-type 'gnu/linux)
  "Non-nil if Emacs is running on gnu.")

(defvar my-completion-engine 'ivy
  "Which completion engine to use.")

(defvar use-ivy (eq my-completion-engine 'ivy)
  "Non-nil if we are using ivy.")

(defvar use-vertico (eq my-completion-engine 'vertico)
  "Non-nil if we are using vertico.")

;;
;; straight
;;

(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name
        "straight/repos/straight.el/bootstrap.el"
        (or (bound-and-true-p straight-base-dir)
            user-emacs-directory)))
      (bootstrap-version 7))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

;;
;; use-package
;;

(straight-use-package 'use-package)

(use-package straight
  :config
  (progn
    ;; Always use straight to install packages.
    (setq straight-use-package-by-default t)))

;;
;; libraries
;;

;; The string library.
(use-package s
  :demand t)

;; The file library.
(use-package f
  :demand t)

;; The list library.
(use-package dash
  :demand t)

;;
;; customize
;;

(use-package emacs
  :straight (:type built-in)
  :init
  (progn
    ;; Confine customize settings to their own file.
    (setq custom-file (f-join user-emacs-directory "custom.el"))

    ;; Load customizations if they exist.
    (when (f-exists? custom-file)
      (load custom-file))))

;;
;; defaults
;;

(use-package emacs
  :straight (:type built-in)
  :init
  (progn
    ;; I don't ever want to see this.
    (if (fboundp 'menu-bar-mode) (menu-bar-mode -1))
    (if (fboundp 'tool-bar-mode) (tool-bar-mode -1))
    (if (fboundp 'scroll-bar-mode) (scroll-bar-mode -1))
    (if (fboundp 'fringe-mode) (fringe-mode 0))

    ;; Remove the internal border (the couple-pixel stripe between
    ;; the OS frame edge and the first window). Apply to both new
    ;; frames and the current one.
    (add-to-list 'default-frame-alist '(internal-border-width . 0))
    (set-frame-parameter nil 'internal-border-width 0)

    ;; Suppress menu/tool bars on every new frame (TTY frames spawned
    ;; via emacsclient -t otherwise inherit a menu bar from the
    ;; daemon's frame defaults).
    (add-to-list 'default-frame-alist '(menu-bar-lines . 0))
    (add-to-list 'default-frame-alist '(tool-bar-lines . 0))

    ;; Defensive: any newly-created frame (daemon + emacsclient + GUI
    ;; frame creation can flip global menu-bar-mode back on under
    ;; macOS) gets its menu/tool bars zeroed out at creation time.
    (defun my/zero-tty-bars (&rest _)
      "Force menu/tool bars off on every TTY frame."
      (dolist (frame (frame-list))
        (unless (display-graphic-p frame)
          (set-frame-parameter frame 'menu-bar-lines 0)
          (set-frame-parameter frame 'tool-bar-lines 0))))

    ;; my/zero-tty-bars takes (&rest _), so it accepts the frame arg directly -
    ;; no wrapper lambda needed (a named fn also keeps the hook idempotent on
    ;; reload, where a fresh lambda would stack a new copy each F12).
    (add-hook 'after-make-frame-functions #'my/zero-tty-bars)

    ;; emacs-plus's GUI frame creation flips menu-bar-mode back on
    ;; globally; the TTY frame inherits the menu bar after that.
    ;; Re-zero TTY frames whenever frame focus changes.
    (when (boundp 'after-focus-change-function)
      (add-function :after after-focus-change-function #'my/zero-tty-bars))

    ;; Belt-and-suspenders: any explicit (menu-bar-mode 1) call —
    ;; from anywhere — gets followed by re-zeroing TTY frames.
    (advice-add 'menu-bar-mode :after #'my/zero-tty-bars)

    ;; Move as far as possible when scrolling.
    (setq  scroll-error-top-bottom t)

    ;; Optimize redisplay under fast key-repeat. Without these,
    ;; holding C-n/C-p jumps and skips lines because pixel-precise
    ;; vscroll, font cache compaction, and per-keystroke
    ;; fontification can't keep up with a fast input queue.
    (setq auto-window-vscroll nil)
    (setq fast-but-imprecise-scrolling t)
    (setq redisplay-skip-fontification-on-input t)
    (setq inhibit-compacting-font-caches t)

    ;; No splash screen / startup message.
    (setq inhibit-splash-screen t)
    (setq inhibit-startup-message t)

    (defun display-startup-echo-area-message ()
      "Clear the minibuffer on startup please."
      (message ""))

    ;; Make the scratch buffer empty.
    (setq initial-scratch-message "")

    ;; Highlight the line that point is on.
    (global-hl-line-mode t)

    ;; Suppress hl-line while a region is active so the selection is
    ;; the only dark band visible — region and hl-line share the same
    ;; color, and otherwise hl-line leaks past the selection edges.
    (setq hl-line-range-function
          (lambda ()
            (unless (use-region-p)
              (cons (line-beginning-position) (line-beginning-position 2)))))

    ;; Answering 'y' or 'n' will do.
    (defalias 'yes-or-no-p 'y-or-n-p)

    ;; Use utf-8 encoding please.
    (prefer-coding-system 'utf-8)
    (set-language-environment "UTF-8")
    (set-default-coding-systems 'utf-8)
    (set-terminal-coding-system 'utf-8)
    (set-keyboard-coding-system 'utf-8)
    (set-selection-coding-system 'utf-8)
    (setq locale-coding-system 'utf-8)

    ;; Always show line and column numbers.
    (setq line-number-mode t)
    (setq column-number-mode t)

    ;; Add vertical space between lines.
    (setq-default line-spacing 2)

    ;; Subword mode is the cat's meow.
    (global-subword-mode 1)

    ;; Shoot for an 80 character width.
    (setq-default fill-column 80)

    ;; Use a sane tab width please.
    (setq-default tab-width 4)

    ;; Use spaces for indentation.
    (setq-default indent-tabs-mode nil)

    ;; Reuse existing splits; never auto-split.
    (setq display-buffer-base-action
          '((display-buffer-reuse-window display-buffer-use-some-window)))
    (setq split-height-threshold nil)
    (setq split-width-threshold nil)

    ;; Save minibuffer history.
    (savehist-mode 1)
    (setq history-length 1000)

    ;; Decrease minibuffer echo time.
    (setq echo-keystrokes 0.1)

    ;; If inserting text, replace active region.
    (delete-selection-mode 1)

    ;; If loading code from a byte-compiled elc
    ;; file, prefer raw code from an el file if
    ;; it is newer.
    (setq load-prefer-newer t)

    ;; If we open a help buffer in
    ;; any way, navigate to it.
    (setq help-window-select t)

    ;; Show matching delimiters instantly, and also
    ;; light them up when point is inside the pair.
    (setq show-paren-delay 0)
    (setq show-paren-when-point-inside-paren t)
    (show-paren-mode 1)

    ;; Don't blink the cursor.
    (blink-cursor-mode -1)

    ;; Don't use a visual bell.
    (setq ring-bell-function 'ignore)

    ;; Cursor types.
    (setq-default cursor-type 'box)
    (setq-default cursor-in-non-selected-windows nil)

    ;; Remove trailing whitespace on save.
    (add-hook 'before-save-hook 'delete-trailing-whitespace)

    ;; Don't save credentials to ~/.authinfo!
    (setq auth-source-save-behavior nil)

    ;; Turn on electric pair mode.
    (electric-pair-mode 1)

    ;; Make vertical dividers more visually pleasing.
    (window-divider-mode)

    ;; Keep the warnings buffer from opening.
    ;; I don't like being interrupted by it.
    (setq display-buffer-alist
          '(("^\\*Warnings\\*$"
             (display-buffer-no-window)
             (allow-no-window . t))))

    ;; All focus to follow the mouse.
    (setq mouse-autoselect-window t)

    ;; Disable GUI tooltip popups; help-echo still
    ;; renders in the echo area, matching TTY behavior.
    (tooltip-mode -1)

    ;; y-or-n-p leaves "Kill frame? (y or n) n" sitting in the echo area
    ;; after you answer. Clear it so the minibuffer goes back to empty.
    (defun my/confirm (prompt)
      "Ask PROMPT with `y-or-n-p', then clear the echo area."
      (prog1 (y-or-n-p prompt)
        (message nil)))

    ;; C-x C-c is one slip from C-x C-s, so confirm it - once. What it
    ;; destroys varies: on a client frame with others open it closes just
    ;; that frame, but a last-frame-standing nowait client (and any
    ;; standalone emacs -nw) falls through to save-buffers-kill-emacs.
    ;; That inner call would consult `confirm-kill-emacs' and ask a
    ;; second time, so bind it off for the duration and ask here only.
    (defun my/kill-terminal-quits-p ()
      "Non-nil if `save-buffers-kill-terminal' would exit Emacs outright."
      (let ((client (frame-parameter nil 'client)))
        (or (null client)
            (and (eq client 'nowait) (null (cdr (frame-list)))))))

    (defun my/confirm-kill-terminal (orig &rest args)
      "Confirm once, then apply ORIG to ARGS without a second prompt.
On a client frame let ORIG run, since it knows how to detach the client.
On a standalone Emacs defer to `my/close-frame-or-quit', so C-x C-c
closes one of several frames instead of taking the whole process down -
matching what Cmd-Q does."
      (if (frame-parameter nil 'client)
          (when (my/confirm "Kill frame? ")
            (let ((confirm-kill-emacs nil))
              (apply orig args)))
        (my/close-frame-or-quit)))

    (advice-add 'save-buffers-kill-terminal :around
                #'my/confirm-kill-terminal)

    ;; Cmd-Q would otherwise run save-buffers-kill-emacs and take the
    ;; daemon with it - every frame, every buffer, the whole session. A
    ;; GUI frame has no client process of its own (emacsclient -n exits
    ;; immediately), so the window belongs to the daemon and quitting it
    ;; is all Cmd-Q can mean by default. Rebind it to the macOS meaning
    ;; instead: close this window, leave the session running. Quitting
    ;; for real is M-x kill-emacs, or my/quit-emacs to be asked first.
    (defun my/quit-emacs ()
      "Ask, then quit Emacs and any daemon behind it."
      (interactive)
      (when (my/confirm "Kill Emacs? ")
        (save-buffers-kill-emacs)))

    ;; Cmd-Q and Cmd-W both mean "close this window" on macOS, but
    ;; delete-frame errors on the last frame ("Attempt to delete the sole
    ;; visible or iconified frame"), which is what a standalone GUI Emacs
    ;; always is. Fall through to quitting there. Under a daemon the
    ;; hidden F1 frame keeps frame-list non-singular, so closing the last
    ;; GUI frame still just closes it and the session survives.
    (defun my/close-frame-or-quit ()
      "Close this frame, or quit Emacs when it is the only one."
      (interactive)
      (if (cdr (frame-list))
          (when (my/confirm "Kill frame? ")
            (delete-frame))
        (when (my/confirm "Kill Emacs? ")
          (save-buffers-kill-emacs))))

    (when is-mac
      (global-set-key (kbd "s-q") #'my/close-frame-or-quit)
      (global-set-key (kbd "s-w") #'my/close-frame-or-quit))

    ;; Cmd-W, C-x 5 0 and the window close button all run delete-frame,
    ;; which C-x C-c's guard never sees. Ask there too - but only when
    ;; the user actually invoked it: delete-frame-functions has real
    ;; subscribers (company-box, server, frame-local) and packages delete
    ;; frames programmatically, which must not be interrupted. Frames
    ;; deleted as part of save-buffers-kill-terminal carry that as
    ;; `this-command', so they do not double-prompt either.
    (defun my/confirm-delete-frame (orig &rest args)
      "Confirm interactive frame deletion before applying ORIG to ARGS."
      (if (and (memq this-command '(delete-frame handle-delete-frame))
               (not (my/confirm "Kill frame? ")))
          (message "Cancelled.")
        (apply orig args)))

    (advice-add 'delete-frame :around #'my/confirm-delete-frame)))

;;
;; global keybindings
;;

(use-package emacs
  :straight (:type built-in)
  :init
  (progn
    ;; Bind C-M-h to M-<backspace>.
    (define-key key-translation-map [?\C-\M-h] [?\C-\M-?])

    ;; This keybinding is annoying as hell.
    (global-unset-key (kbd "C-x C-b"))

    ;; Reserved for tmux's capture-mode toggle. bind-key* installs
    ;; this in `override-global-mode-map' so it beats minor-mode
    ;; bindings (paredit, hydra, etc.) that might otherwise grab C-;.
    (bind-key* "C-;" #'ignore)

    ;; Bind other-frame to a useful hotkey.
    (global-set-key (kbd "C-c o") 'other-frame)

    (defun reload-emacs ()
      "Reload your init.el file."
      (interactive)
      (load user-init-file))

    (global-set-key (kbd "<f12>") 'reload-emacs)

    (defun indent-buffer ()
      (interactive)
      (save-excursion
        (indent-region (point-min) (point-max) nil)))

    ;; Hotkey to indent a buffer.
    (global-set-key (kbd "C-c i") 'indent-buffer)

    (defun rotate-buffers ()
      "Rotate buffers clockwise in the current frame."
      (interactive)
      (let* ((windows (window-list))
             (num-windows (length windows)))
        (when (> num-windows 1)
          ;; Store the current buffer and point position.
          (let ((current-buffer (current-buffer))
                (current-point (point))
                (buffers (mapcar #'window-buffer windows)))

            ;; Rotate the buffers
            (dotimes (i num-windows)
              (let* ((current-window (nth i windows))
                     (next-buffer (nth (mod (- i 1) num-windows) buffers)))
                (set-window-buffer current-window next-buffer)))

            ;; Move point to the corresponding window with the same buffer.
            (let ((new-window (get-buffer-window current-buffer)))
              (when new-window
                (select-window new-window)
                (goto-char current-point)))))))

    ;; Hotkey to rotate buffers in the current frame.
    (global-set-key (kbd "C-c y") 'rotate-buffers)))

;;
;; clipboard
;;

(use-package emacs
  :straight (:type built-in)
  :init
  (progn
    ;; Bridge emacs's kill-ring with the macOS clipboard for TTY
    ;; frames. GUI emacs handles this natively via the window system;
    ;; in a terminal frame we shell out to pbcopy/pbpaste so M-w
    ;; (kill-ring-save) writes to the system clipboard and C-y
    ;; (yank) pulls from it. Setting these globally is harmless for
    ;; GUI frames since they use different code paths.
    (when (and is-mac
               (executable-find "pbcopy")
               (executable-find "pbpaste"))
      (setq interprogram-cut-function
            (lambda (text)
              (with-temp-buffer
                (insert text)
                (call-process-region (point-min) (point-max) "pbcopy"))))
      (setq interprogram-paste-function
            (lambda ()
              (with-temp-buffer
                (call-process "pbpaste" nil t nil)
                (buffer-string)))))))

;;
;; backups
;;

(use-package emacs
  :straight (:type built-in)
  :init
  (progn
    ;; Never create backup files.
    (setq make-backup-files nil)

    ;; Inhibit backups for all files.
    (setq backup-inhibited t)

    ;; Disable versioned backups.
    (setq version-control nil)))

;;
;; autorevert
;;

(use-package emacs
  :straight (:type built-in)
  :init
  (progn
    ;; Lower the auto revert interval.
    (setq auto-revert-interval 1)

    ;; Auto revert dired buffers.
    (setq global-auto-revert-non-file-buffers t)

    ;; Suppress revert messages.
    (setq auto-revert-verbose nil)

    ;; Auto revert everywhere.
    (global-auto-revert-mode 1)))

;;
;; autosave
;;

(use-package emacs
  :straight (:type built-in)
  :init
  (progn
    (let ((auto-save-dir (f-join user-emacs-directory "auto-saves/")))
      ;; Create the auto save directory if it doesn't exist.
      (unless (f-exists? auto-save-dir)
        (f-mkdir-full-path auto-save-dir))

      ;; Put all auto save files in one place.
      (setq auto-save-file-name-transforms
            `((".*" ,auto-save-dir t)))

      ;; Put all auto save metadata in one place.
      (setq auto-save-list-file-prefix (f-join auto-save-dir "saves-")))

    ;; Never use lockfiles.
    (setq create-lockfiles nil)

    ;; Auto save after 10 seconds.
    (setq auto-save-timeout 10)

    ;; Auto save after 200 characters.
    (setq auto-save-interval 200)))

;;
;; font
;;

(use-package emacs
  :straight (:type built-in)
  :init
  (progn
    (when is-mac
      (custom-set-faces
       '(default ((t (:height 145 :width normal :family "BlexMono Nerd Font Mono"))))))

    (when is-gnu
      (custom-set-faces
       `(default ((t (:height 116 :width normal :family "BlexMono Nerd Font Mono"))))))))

;;
;; nerd-icons
;;

(use-package nerd-icons
  :demand t
  :config
  (progn
    (setq nerd-icons-font-family "Symbols Nerd Font Mono")))

;;
;; modeline
;;

(use-package emacs
  :straight (:type built-in)
  :init
  (progn
    (defface wusticality-modeline-modified    '((t)) "Modified indicator.")
    (defface wusticality-modeline-buffer-name '((t)) "Buffer name.")
    (defface wusticality-modeline-position    '((t)) "Buffer % position.")
    (defface wusticality-modeline-line-column '((t)) "Line/column.")
    (defface wusticality-modeline-major-mode  '((t)) "Major mode.")
    (defface wusticality-modeline-git-icon    '((t)) "Git branch icon.")
    (defface wusticality-modeline-git-branch  '((t)) "Git branch name.")
    (defface wusticality-modeline-view-mode   '((t)) "Vterm copy-mode (VIEW) indicator.")
    (defface wusticality-modeline-lsp-ready   '((t)) "LSP server initialized and idle.")
    (defface wusticality-modeline-lsp-busy    '((t)) "LSP server starting or working.")
    (defface wusticality-modeline-lsp-error   '((t)) "LSP server dead or detached.")

    (defun wusticality-modeline-lsp ()
      "Return a (TEXT . FACE) LSP status pair, or nil when lsp-mode is off.
Distinguishes: no workspace attached (server dead), waiting on the
initialize handshake, busy with server-reported work (e.g. indexing),
and initialized + idle."
      (when (bound-and-true-p lsp-mode)
        (let* ((workspaces (lsp-workspaces))
               (progress (and workspaces (s-trim (or (lsp--progress-status) "")))))
          (cond
           ((null workspaces)
            (cons "off" 'wusticality-modeline-lsp-error))
           ((seq-some (lambda (workspace)
                        (eq (lsp--workspace-status workspace) 'starting))
                      workspaces)
            (cons "loading" 'wusticality-modeline-lsp-busy))
           ((not (s-blank? progress))
            (cons (s-truncate 32 progress) 'wusticality-modeline-lsp-busy))
           (t
            (cons "ready" 'wusticality-modeline-lsp-ready))))))

    (defun wusticality-modeline-icon (icon-fn icon face &optional height)
      "Return a propertized nerd-icons ICON via ICON-FN inheriting FACE.
Optional HEIGHT defaults to 0.85."
      (when (featurep 'nerd-icons)
        (funcall icon-fn icon :face face :v-adjust 0.2 :height (or height 0.85))))

    (setq-default
     mode-line-format
     '(;; Modified indicator.
       (:eval (propertize "%* " 'face 'wusticality-modeline-modified))

       ;; Buffer name.
       (:eval (propertize "%b " 'face 'wusticality-modeline-buffer-name))

       ;; Percentage through the buffer.
       (:eval (propertize (concat
                           (format "%s"
                                   (if (<= (point-max) 1)
                                       0
                                     (round
                                      (* 100.0
                                         (/ (float (1- (point)))
                                            (float (1- (point-max))))))))
                           "%% ")
                          'face 'wusticality-modeline-position))

       ;; Line and column.
       (:eval (propertize "(%l, %c) " 'face 'wusticality-modeline-line-column))

       ;; Major mode.
       (:eval (concat
               (wusticality-modeline-icon #'nerd-icons-faicon
                                          "nf-fa-gear"
                                          'wusticality-modeline-major-mode
                                          0.75)
               " "
               (propertize
                (format "%s " (s-trim (s-downcase (format "%s" major-mode))))
                'face 'wusticality-modeline-major-mode)))

       ;; Git branch, if any.
       (:eval (when vc-mode
                (concat
                 (wusticality-modeline-icon #'nerd-icons-devicon
                                            "nf-dev-git_branch"
                                            'wusticality-modeline-git-icon)
                 " "
                 (propertize (concat (car (vc-git-branches)) " ")
                             'face 'wusticality-modeline-git-branch))))

       ;; LSP status, shown only in lsp-managed buffers.
       (:eval (when-let* ((state (wusticality-modeline-lsp)))
                (concat
                 (wusticality-modeline-icon #'nerd-icons-octicon
                                            "nf-oct-server"
                                            (cdr state))
                 " "
                 (propertize (concat (car state) " ") 'face (cdr state)))))

       ;; vterm copy-mode indicator, shown only while active.
       (:eval (when (bound-and-true-p vterm-copy-mode)
                (propertize "VIEW " 'face 'wusticality-modeline-view-mode)))))))

;;
;; header-line
;;

(use-package emacs
  :straight (:type built-in)
  :init
  (progn
    (defface wusticality-header-modified '((t)) "Header modified indicator.")
    (defface wusticality-header-file     '((t)) "Header file path.")

    (defun wusticality-header-truncate-path (path budget)
      "Truncate PATH from the left at component boundaries to fit BUDGET columns.
Preserves the leading `~/' or `/' root marker, with `.../' between the
marker and the kept suffix to signal omitted intermediate components.
Falls back to the bare filename if even that won't fit alongside the
marker."
      (if (<= (length path) budget)
          path
        (let* ((home-rooted (string-prefix-p "~/" path))
               (abs-rooted (and (not home-rooted) (string-prefix-p "/" path)))
               (prefix (cond (home-rooted "~/.../")
                             (abs-rooted "/.../")
                             (t ".../")))
               (rest (cond (home-rooted (substring path 2))
                           (abs-rooted (substring path 1))
                           (t path)))
               (components (split-string rest "/"))
               (avail (- budget (length prefix)))
               (kept '())
               (used 0)
               (done nil))
          (dolist (comp (reverse components))
            (unless done
              (let* ((sep (if kept 1 0))
                     (cost (+ (length comp) sep)))
                (if (<= (+ used cost) avail)
                    (progn (push comp kept)
                           (setq used (+ used cost)))
                  (setq done t)))))
          (if kept
              (concat prefix (mapconcat #'identity kept "/"))
            (or (car (last components)) path)))))

    (defun wusticality-enable-header-line ()
      "Configure `header-line-format' for file-backed buffers."
      (when buffer-file-name
        (setq header-line-format
              '(;; Modified indicator.
                (:eval (propertize "%* " 'face 'wusticality-header-modified))

                ;; File path, abbreviated to ~ if under home, then
                ;; truncated from the left to fit window width.
                (:eval (propertize
                        (wusticality-header-truncate-path
                         (abbreviate-file-name buffer-file-name)
                         (- (window-width) 4))
                        'face 'wusticality-header-file))))))

    (add-hook 'find-file-hook #'wusticality-enable-header-line)))

;;
;; theme
;;

(use-package emacs
  :straight (:type built-in)
  :init
  (progn
    ;; Setup our theme path.
    (setq custom-theme-directory (f-join user-emacs-directory "themes"))

    ;; Load our theme.
    (load-theme 'wusticality t)

    ;; Re-apply the theme once everything has loaded. The first load
    ;; above runs before most use-package forms, so packages whose
    ;; faces the theme targets (auto-dim-other-buffers, dirvish, ivy,
    ;; swiper, ...) haven't defined their defface specs yet and the
    ;; theme has nothing to bind to. emacs-startup-hook runs strictly
    ;; after after-init-hook so all :demand t packages are guaranteed
    ;; loaded; an idle-timer fallback covers any deferred loads.
    (defun wusticality--reload-theme ()
      (load-theme 'wusticality t))
    (defun wusticality--reload-theme-deferred ()
      (load-theme 'wusticality t)
      (run-with-idle-timer 0.1 nil #'wusticality--reload-theme))
    (add-hook 'emacs-startup-hook #'wusticality--reload-theme-deferred)))

;;
;; projects
;;

(use-package project
  :straight (:type built-in)
  :config
  (progn
    ;; Don't hijack the C-x p prefix.
    (define-key global-map (kbd "C-x p") nil)))

;;
;; uniquify
;;

(use-package emacs
  :straight (:type built-in)
  :init
  (progn
    ;; Customize the look of duplicate values.
    (setq uniquify-buffer-name-style 'post-forward uniquify-separator ":")))

;;
;; ivy
;;

(use-package ivy
  :demand t
  :if use-ivy)

(use-package counsel
  :demand t
  :if use-ivy
  :after ivy
  :bind
  (("C-s" . swiper-isearch)
   ("C-r" . swiper-isearch-backward)
   ("M-x" . counsel-M-x)
   ("C-c n" . counsel-M-x)
   ("C-c b" . counsel-recentf)
   ("C-x C-f" . counsel-find-file)
   ("M-y" . counsel-yank-pop)
   ("C-h f" . counsel-describe-function)
   ("C-h v" . counsel-describe-variable)
   ("C-x b" . counsel-switch-buffer)
   ("C-h a" . counsel-apropos)
   ("C-h b" . counsel-descbinds)
   ("M-i" . swiper)
   ("C-c M-i" . counsel-git-grep)
   ("C-x p" . my-counsel-git))
  :init
  ;; Show the count format.
  (setq ivy-count-format "(%d/%d) ")

  ;; Make highlight extend all the way to the right.
  (setq ivy-format-function 'ivy-format-function-line)

  ;; Theme-side faces for the recolored match in the selected
  ;; swiper candidate (see custom format function below).
  (defface wusticality-ivy-selected-match
    '((t))
    "Face for matches inside the selected swiper candidate.")

  ;; Increase the height.
  (setq ivy-height 18)

  ;; Always stay the same height.
  (setq ivy-fixed-height-minibuffer t)

  ;; Visually separate things in the kill ring.
  (setq counsel-yank-pop-separator
        (concat "\n" (make-string 24 ?-) "\n"))

  ;; Ignore order in completing read.
  (setq ivy-re-builders-alist
        '((t . ivy--regex-ignore-order)))
  :config

  ;; Make C-r go to previous match in swiper instead of history search.
  (define-key swiper-map (kbd "C-r") #'ivy-previous-line)

  ;; Suspend hl-line during swiper sessions. Without this, the
  ;; original cursor line keeps its hl-line band while swiper
  ;; previews a different line, leaving two highlighted lines.
  (defun wusticality--swiper-without-hl-line (orig-fn &rest args)
    (let ((was-on global-hl-line-mode))
      (when was-on
        (global-hl-line-mode -1)
        (global-hl-line-unhighlight-all))
      (unwind-protect (apply orig-fn args)
        (when was-on (global-hl-line-mode 1)))))
  (advice-add 'swiper :around #'wusticality--swiper-without-hl-line)
  (advice-add 'swiper-isearch :around #'wusticality--swiper-without-hl-line)
  (advice-add 'swiper-isearch-backward :around #'wusticality--swiper-without-hl-line)

  ;; Skip the swiper-line-face line marker when there's no input
  ;; yet, so the original cursor line isn't highlighted before the
  ;; user types anything. Once a query is entered, normal preview
  ;; behavior resumes.
  (defun wusticality--swiper-skip-empty-line-overlay (&rest _)
    (not (string-empty-p (or ivy-text ""))))
  (advice-add 'swiper--add-line-overlay :before-while
              #'wusticality--swiper-skip-empty-line-overlay)

  ;; For backward swiper-isearch, point lands at match-beginning.
  ;; swiper--add-overlays only paints the orange "current" face when
  ;; (= (match-end 0) pt), so backward never gets the highlight.
  ;; After the action runs, nudge point to match-end and rebuild
  ;; overlays so backward looks the same as forward.
  (defun wusticality--swiper-isearch-backward-fixup (orig-fn x)
    (let ((result (funcall orig-fn x)))
      (ignore-errors
        (when (and (bound-and-true-p swiper--isearch-backward)
                   (not (eq ivy-exit 'done))
                   ivy-regex)
          (with-ivy-window
            (save-match-data
              (let ((re (ivy-re-to-str ivy-regex)))
                (when (and (stringp re) (looking-at re))
                  (goto-char (match-end 0))
                  (swiper--cleanup)
                  (swiper--delayed-add-overlays)))))))
      result))
  (advice-add 'swiper-isearch-action :around
              #'wusticality--swiper-isearch-backward-fixup)

  ;; Custom ivy format function for swiper that re-paints match
  ;; spans in the selected candidate using
  ;; `wusticality-ivy-selected-match', so the selected line's match
  ;; pops orange instead of blending into purple under
  ;; `ivy-current-match'.
  (defun wusticality-ivy-format-line (cands)
    (ivy--format-function-generic
     (lambda (str)
       (let* ((s (concat str "\n"))
              (len (length s))
              (pos 0)
              (match-faces '(ivy-minibuffer-match-face-1
                             ivy-minibuffer-match-face-2
                             ivy-minibuffer-match-face-3
                             ivy-minibuffer-match-face-4))
              (spans nil))
         ;; Collect match spans up front, before ivy--add-face mutates
         ;; the face structure into a blended cons form.
         (while (< pos len)
           (let* ((next (or (next-single-property-change pos 'face s) len))
                  (face (get-text-property pos 'face s)))
             (when (or (memq face match-faces)
                       (and (listp face) (seq-intersection face match-faces)))
               (push (cons pos next) spans))
             (setq pos next)))
         (ivy--add-face s 'ivy-current-match)
         (dolist (span spans)
           (put-text-property (car span) (cdr span) 'face
                              'wusticality-ivy-selected-match s))
         s))
     (lambda (str) (concat str "\n"))
     cands
     ""))
  (setf (alist-get t ivy-format-functions-alist)
        #'wusticality-ivy-format-line)

  ;; counsel-yank-pop ships its own :format-fn — point it at ours so
  ;; kill-ring matches get the same purple/orange treatment as
  ;; everywhere else. We drop the dashed separator and just rely on
  ;; the standard line-by-line layout.
  (ivy-configure 'counsel-yank-pop
    :format-fn #'wusticality-ivy-format-line)

  ;; For dynamic collections (counsel-git-grep, counsel-rg, ...) ivy
  ;; sets `ivy--old-re' to nil, so `ivy--highlight-ignore-order'
  ;; (our re-builder's highlighter) skips painting matches in
  ;; candidates. Fall back to deriving the regex list from ivy-text
  ;; for the duration of the call so grep candidates get the same
  ;; purple/orange match treatment as static collections.
  ;; Workaround for an ivy 0.15.1 bug: when `completing-read' is
  ;; passed a *function* as REQUIRE-MATCH (a per-input validator,
  ;; legal per the `completing-read' spec — magit uses it to reject
  ;; branch names that conflict with existing branches), ivy.el
  ;; line 756 does `(funcall require-match)' with zero args instead
  ;; of passing the candidate. Magit's 1-arg lambda then errors
  ;; with `Wrong number of arguments: (1 . 1), 0' on RET.
  ;;
  ;; Drop the function-form require-match before it reaches ivy.
  ;; The user loses magit's pre-RET validation but git itself still
  ;; rejects bad refnames, so the worst case is a deferred error.
  (defun wusticality--ivy-strip-fn-require-match (orig-fn prompt collection
                                                          &optional predicate
                                                          require-match
                                                          &rest rest)
    (apply orig-fn prompt collection predicate
           (and (not (functionp require-match)) require-match)
           rest))
  (advice-add 'ivy-completing-read :around
              #'wusticality--ivy-strip-fn-require-match)

  (defun wusticality--ivy-highlight-fallback (orig-fn str)
    (let ((ivy--old-re
           (if (consp ivy--old-re)
               ivy--old-re
             (when (and (stringp ivy-text)
                        (> (length ivy-text) 0))
               (mapcar (lambda (s) (cons s t))
                       (split-string ivy-text " " t))))))
      (funcall orig-fn str)))
  (advice-add 'ivy--highlight-ignore-order :around
              #'wusticality--ivy-highlight-fallback)

  (defun my-counsel-git ()
    "Find a file in a git project.
With C-u, pick from known projects. With C-u C-u, pick a directory."
    (interactive)
    (let ((default-directory
           (cond
            ((equal current-prefix-arg '(16))
             (read-directory-name "repo: "))
            ((equal current-prefix-arg '(4))
             (ivy-read "repo: " (project-known-project-roots)))
            (t default-directory)))
          (current-prefix-arg nil))
      (call-interactively #'counsel-git)))

  ;; Enable everywhere.
  (ivy-mode 1))

(use-package ivy-rich
  :demand t
  :if use-ivy
  :after ivy
  :config
  (ivy-rich-mode 1)

  ;; Columns for switch-buffer.
  (ivy-rich-set-columns
   'ivy-switch-buffer
   '((ivy-switch-buffer-transformer (:width 0.3))
     (ivy-rich-switch-buffer-path (:width 0.35 :face font-lock-comment-face))
     (ivy-rich-switch-buffer-indicators (:width 0.04 :face font-lock-builtin-face :align right))
     (ivy-rich-switch-buffer-size (:width 0.04 :face font-lock-comment-face))
     (ivy-rich-switch-buffer-major-mode (:width 0.12 :face font-lock-type-face))
     (ivy-rich-switch-buffer-project (:width 0.12 :face font-lock-string-face))))

  ;; Highlight the entire line in the minibuffer. Use our custom
  ;; format function (defined in the counsel block) so the selected
  ;; candidate's match still pops orange instead of being dimmed by
  ;; ivy-current-match's bg blend.
  (setcdr (assoc t ivy-format-functions-alist) #'wusticality-ivy-format-line))

(use-package ivy-hydra
  :demand t
  :if use-ivy
  :after (ivy hydra))

(use-package lsp-ivy
  :demand t
  :if use-ivy
  :after ivy)

;;
;; vertico
;;

(use-package vertico
  :demand t
  :if use-vertico
  :init
  (progn
    ;; Show more candidates.
    (setq vertico-count 18)

    ;; Never resize.
    (setq vertico-resize nil)

    ;; Enable everywhere.
    (vertico-mode))
  :config
  (progn
    (defun my-find-file-bindings ()
      "Add ivy-like keybindings for find-file in vertico."
      (when (and (or (eq this-command 'find-file)
                     (eq this-command 'magit-status))
                 (boundp 'vertico-map)
                 (minibufferp))
        (define-key vertico-map (kbd "C-j") #'vertico-directory-enter)
        (define-key vertico-map (kbd "DEL") #'vertico-directory-up)))

    ;; Install the keybindings.
    (add-hook 'minibuffer-setup-hook #'my-find-file-bindings)))

;;
;; orderless
;;

(use-package orderless
  :demand t
  :if use-vertico
  :after vertico
  :init
  (setq completion-styles '(orderless)))

;;
;; consult
;;

;; (defun my-git-root ()
;;   "Find the git repository root for the current buffer."
;;   (or (locate-dominating-file default-directory ".git")
;;       default-directory))

;; (defun consult-git ()
;;   "List all files in a git repository."
;;   (interactive)
;;   (let ((dir (my-git-root))
;;         (files (split-string
;;                 (shell-command-to-string
;;                  "git ls-files -z --full-name --")
;;                 "\0")))
;;     (consult--read
;;      (consult--process-collection
;;       (consult--git-builder)
;;       :transform (lambda (x) (string-remove-prefix "./" x)))
;;      :prompt "Git files: "
;;      :require-match t
;;      :category 'file
;;      :state (consult--file-preview)
;;      :sort nil)
;;     ))

(use-package consult
  :demand t
  :if use-vertico
  :after vertico
  :bind (("C-c n" . execute-extended-command)
         ("C-x b" . consult-buffer)
         ("M-y" . consult-yank-pop)
         ("M-i" . consult-line)
         ("C-c M-i" . consult-git-grep)))

;;
;; marginalia
;;

(use-package marginalia
  :demand t
  :if use-vertico
  :after vertico
  :init
  (marginalia-mode))

;;
;; hydra
;;

(use-package hydra
  :demand t)

;;
;; text-mode
;;

(use-package emacs
  :straight (:type built-in)
  :init
  (progn
    ;; Wrap words in text mode please.
    (add-hook 'text-mode-hook 'turn-on-visual-line-mode)))

;;
;; org-mode
;;

(use-package emacs
  :straight (:type built-in)
  :init
  (progn
    ;; The style. Named (not a lambda) so F12 reload redefines it in place
    ;; rather than stacking another copy on the hook.
    (defun my/org-mode-setup ()
      "Set up org buffers: auto-fill, and show only the rightmost stars."
      (turn-on-auto-fill)
      (org-indent-mode))
    (add-hook 'org-mode-hook #'my/org-mode-setup)))

;;
;; latex
;;

(use-package emacs
  :straight (:type built-in)
  :init
  (progn
    ;; Only use one '%' in comments, please. Named so reload stays idempotent.
    (defun my/latex-mode-setup ()
      "Use a single % to start LaTeX comments."
      (setq-local comment-add 0))
    (add-hook 'latex-mode-hook #'my/latex-mode-setup)))

;;
;; yasnippet
;;

(use-package yasnippet
  :demand t)

;;
;; company
;;

;; This mode enables make-
;; believe intellisense.
(use-package company
  :demand t
  :init
  (progn
    ;; No delay please.
    (setq company-idle-delay 0)

    ;; Start completing after a single character.
    (setq company-minimum-prefix-length 1)

    ;; Align fields in completions.
    (setq company-tooltip-align-annotations t)

    ;; Turn company on globally.
    (add-hook 'after-init-hook 'global-company-mode)))

;;
;; company-box
;;

(use-package company-box
  :demand t
  :hook (company-mode . company-box-mode))

;;
;; magit
;;

;; The best git interface ever.
(use-package magit
  :demand t
  :bind (("C-x g" . my-magit-status))
  :init
  (progn
    ;; Turn these off, they're ugly.
    (setq magit-section-visibility-indicators nil)

    ;; Show all untracked files in directories.
    (setq magit-status-show-untracked-files 'all))
  :config
  (progn
    ;; Use more diff context in Magit without changing Git's global config.
    (unless (member "diff.context=16" magit-git-global-arguments)
      (setq magit-git-global-arguments
            (append magit-git-global-arguments '("-c" "diff.context=16"))))

    ;; Open revisions and stashes in the current window by default.
    ;; Open the status buffer in the current window and select it.
    ;; If a magit-status buffer is already visible somewhere, jump to
    ;; that window instead of opening a duplicate.
    (setq magit-display-buffer-function
          (lambda (buffer)
            (or (and (eq (buffer-local-value 'major-mode buffer)
                         'magit-status-mode)
                     (get-buffer-window buffer))
                (and (memq (buffer-local-value 'major-mode buffer)
                           '(magit-revision-mode magit-stash-mode))
                     (display-buffer-same-window buffer nil))
                (magit-display-buffer-same-window-except-diff-v1 buffer))))

    (defun my-magit-show-commit (other-window)
      "Show the commit here, or in another window with a prefix argument."
      (interactive "P")
      (let ((magit-display-buffer-function
             (if other-window
                 (lambda (buffer)
                   (display-buffer buffer '(display-buffer-pop-up-window
                                            (inhibit-same-window . t))))
               (lambda (buffer)
                 (display-buffer-same-window buffer nil))))
            (current-prefix-arg nil))
        (call-interactively #'magit-show-commit)))

    (define-key magit-commit-section-map [remap magit-visit-thing]
                #'my-magit-show-commit)

    (defun my-magit-show-stash (other-window)
      "Show the stash here, or in another window with a prefix argument."
      (interactive "P")
      (let ((magit-display-buffer-function
             (if other-window
                 (lambda (buffer)
                   (display-buffer buffer '(display-buffer-pop-up-window
                                            (inhibit-same-window . t))))
               (lambda (buffer)
                 (display-buffer-same-window buffer nil))))
            (current-prefix-arg nil))
        (call-interactively #'magit-stash-show)))

    (define-key magit-stash-section-map [remap magit-visit-thing]
                #'my-magit-show-stash)

    (defun my-magit-collapse-sections ()
      "Show lists with files collapsed and their nested hunks expanded."
      ;; Status and stashes nest files inside groups, unlike revisions.
      ;; Expand nested sections before hiding their parents, so opening
      ;; a file reveals its diff without having to open each hunk.
      (cond
       ((derived-mode-p 'magit-status-mode 'magit-stash-mode)
        (magit-section-show-level-4-all)
        (magit-section-show-level-2-all))
       ((derived-mode-p 'magit-revision-mode)
        (magit-section-show-level-3-all)
        (magit-section-show-level-1-all))))

    (defvar-local my-magit-collapsed-for nil
      "The revision this buffer's sections were last collapsed for.")

    (defun my-magit-maybe-collapse-sections ()
      "Collapse sections on first display, a new revision, or `magit-refresh'.
Other refreshes, like staging a hunk, keep what you expanded."
      (let ((key (list magit-buffer-revision)))
        (when (or (not (equal my-magit-collapsed-for key))
                  (eq this-command 'magit-refresh))
          (setq my-magit-collapsed-for key)
          (my-magit-collapse-sections))))

    (add-hook 'magit-refresh-buffer-hook #'my-magit-maybe-collapse-sections)

    (defun my-magit-status ()
      "Open magit status. With C-u, pick from known repos. With C-u C-u, browse."
      (interactive)
      (cond
       ((equal current-prefix-arg '(16))
        (magit-status (read-directory-name "repo: ")))
       ((equal current-prefix-arg '(4))
        (magit-status (ivy-read "repo: " (project-known-project-roots))))
       (t
        (call-interactively 'magit-status)))
      (my-magit-collapse-sections))))

;;
;; lsp-mode
;;

(use-package lsp-mode
  :demand t
  :after yasnippet
  :hook ((lsp-mode . lsp-enable-which-key-integration)
         (lsp-mode . yas-minor-mode))
  :bind-keymap ("C-c k" . lsp-command-map)
  :bind (("C-c M-." . xref-find-definitions-other-window)
         ("M-RET" . lsp-execute-code-action)
         ("<f2>" . lsp-rename))
  :commands (lsp lsp-deferred)
  :init
  (progn
    ;; Set the which-key prefix.
    (setq lsp-keymap-prefix "C-c k")

    ;; Use the correct completion provider.
    (setq lsp-completion-provider :capf)

    ;; Reduce the idle delay.
    (setq lsp-idle-delay 0.0)

    ;; Increase the amount of data emacs reads from the process.
    (setq read-process-output-max (* 1024 1024))

    ;; Turn off file watching for now.
    (setq lsp-enable-file-watchers nil)

    ;; Disable lsp logging.
    (setq lsp-log-io nil)

    ;; Keep progress messages without the hourglass glyph.
    (setq lsp-progress-prefix "")

    ;; We use our own header, so don't use lsp's.
    (setq lsp-headerline-breadcrumb-enable nil)

    ;; Turn on highlighting please.
    (setq lsp-semantic-tokens-enable t)

    ;; Don't enable code lens.
    (setq lsp-lens-enable nil))
  :config
  (progn
    ;; Clear lsp symbol highlights when entering the minibuffer, so swiper /
    ;; counsel / isearch matches aren't muddled by the same purple. lsp's idle
    ;; hook can't re-add them during a minibuffer session (it requires the
    ;; source buffer to be current - see lsp--on-idle), so this one-shot clear
    ;; holds for the whole search; lsp re-highlights on idle once the session
    ;; ends (completed or cancelled). Built-in remove-overlays, no advice.
    (defun my/lsp-clear-highlights-for-search ()
      "Clear lsp symbol highlights in the buffer the minibuffer was entered from."
      (when-let* ((buf (window-buffer (minibuffer-selected-window))))
        (with-current-buffer buf
          (remove-overlays nil nil 'lsp-highlight t))))
    (add-hook 'minibuffer-setup-hook #'my/lsp-clear-highlights-for-search)))

;;
;; jump hydra
;;

(defhydra hydra-jump
  (:columns 3 :exit t)
  "jump"

  ;; LSP.
  ("r" lsp-find-references "references")
  ("i" lsp-find-implementation "implementation")
  ("s" lsp-ivy-workspace-symbol "workspace symbol")

  ;; Project.
  ("g" counsel-git-grep "git grep")
  ("f" counsel-git "git file")

  ;; Cancel.
  ("q" nil "quit" :exit t))

(global-set-key (kbd "C-c j") 'hydra-jump/body)

;;
;; treesit
;;

(use-package treesit
  :straight (:type built-in)
  :init
  (progn
    ;; Set the treesit grammars we care about.
    (setq
     treesit-language-source-alist
     '((rust "https://github.com/tree-sitter/tree-sitter-rust")
       (toml "https://github.com/tree-sitter/tree-sitter-toml")
       (glsl "https://github.com/tree-sitter-grammars/tree-sitter-glsl")
       (go "https://github.com/tree-sitter/tree-sitter-go")
       (gomod "https://github.com/camdencheek/tree-sitter-go-mod")
       (bash "https://github.com/tree-sitter/tree-sitter-bash")
       (c "https://github.com/tree-sitter/tree-sitter-c")
       (cpp "https://github.com/tree-sitter/tree-sitter-cpp")
       (json "https://github.com/tree-sitter/tree-sitter-json")
       (html "https://github.com/tree-sitter/tree-sitter-html")
       (javascript "https://github.com/tree-sitter/tree-sitter-javascript")
       (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
       (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
       (css "https://github.com/tree-sitter/tree-sitter-css")
       (yaml "https://github.com/ikatyang/tree-sitter-yaml")
       (lua "https://github.com/tree-sitter-grammars/tree-sitter-lua")
       (c-sharp "https://github.com/tree-sitter/tree-sitter-c-sharp")
       (dockerfile "https://github.com/camdencheek/tree-sitter-dockerfile")
       (python "https://github.com/tree-sitter/tree-sitter-python")
       (java "https://github.com/tree-sitter/tree-sitter-java")

       ;; (elisp "https://github.com/Wilfred/tree-sitter-elisp")
       ;; (markdown "https://github.com/ikatyang/tree-sitter-markdown")
       ;; (regex "https://github.com/tree-sitter/tree-sitter-regex")
       ;; (make "https://github.com/alemuller/tree-sitter-make")
       ;; (haskell "https://github.com/tree-sitter/tree-sitter-haskell")
       ;; (cmake "https://github.com/uyha/tree-sitter-cmake")
       ))

    ;; We need to remap a few major modes. For shell scripts and c / c++,
    ;; let emacs figure out what kind of file it is, then simply remap.
    ;; Also remap all other old modes to the new typescript ones.
    (setq
     major-mode-remap-alist
     '((sh-mode . bash-ts-mode)
       (c-mode . c-ts-mode)
       (c++-mode . c++-ts-mode)
       (html-mode . html-ts-mode)
       (mhtml-mode . html-ts-mode)
       (js-mode . js-ts-mode)
       (css-mode . css-ts-mode)
       (csharp-mode . csharp-ts-mode)
       (python-mode . python-ts-mode)
       (java-mode . java-ts-mode)
       (glsl-mode . glsl-ts-mode)
       ))

    ;; cmake-ts-mode

    )
  :config
  (progn
    (defun treesit-install-all-missing-grammars ()
      "Install all missing treesit grammars."
      (interactive)
      (dolist (grammar treesit-language-source-alist)
        (unless (treesit-language-available-p (car grammar))
          (treesit-install-language-grammar (car grammar)))))

    (defun treesit-reinstall-all-grammars ()
      "Reinstall all treesit grammers."
      (interactive)
      (dolist (grammar treesit-language-source-alist)
        (treesit-install-language-grammar (car grammar))))

    ;; On startup, only install missing grammars.
    (treesit-install-all-missing-grammars)))

;;
;; flycheck
;;

(use-package flycheck
  :demand t
  :init (global-flycheck-mode))

;; TODO: Fix this!

;;
;; c / c++
;;

;; ;; Open header files in c++ mode.
;; (add-to-list 'auto-mode-alist '("\\.h\\'" . c++-mode))

;; ;; Style defaults.
;; (setq-default c-basic-offset 4)

;; ;; The style.
;; (add-hook
;;  'c-mode-common-hook
;;  (lambda ()
;;    (c-set-style "k&r")
;;    (setq tab-width 4)
;;    (setq indent-tabs-mode nil)
;;    (setq c-basic-offset 4)
;;    (c-set-offset 'inline-open '0)
;;    (c-set-offset 'case-label '4)
;;    (electric-pair-mode 1)))

;;
;; multiple-cursors
;;

(use-package multiple-cursors
  :demand t
  :config
  (progn
    ;; The hydra.
    (defhydra hydra-multiple-cursors
      (:columns 3)
      "multiple-cursors"

      ;; mc/mark-pop
      ;; mc/mmlte--up
      ("l" mc/edit-lines "edit-lines" :exit t)
      ;; mc/mmlte--left
      ;; mc/mmlte--down
      ;; mc/mmlte--right
      ;; mc/sort-regions
      ;; mc/mark-all-dwim
      ;; mc/cycle-forward
      ;; mc/keyboard-quit
      ;; mc/cycle-backward
      ;; mc/vertical-align
      ;; mc/insert-letters
      ;; mc/repeat-command
      ;; mc/insert-numbers
      ;; mc/reverse-regions
      ;; mc/mark-next-lines
      ;; mc/edit-ends-of-lines
      ("a" mc/mark-all-like-this "mark-all-like-this" :exit t)
      ("r" mc/mark-all-in-region "mark-all-in-region" :exit t)
      ;; mc/mark-sgml-tag-pair
      ;; mc/mark-previous-lines
      ("n" mc/mark-next-like-this "mark-next-like-this")
      ;; mc/add-cursor-on-click
      ("M-n" mc/unmark-next-like-this "unmark-next-like-this")
      ;; mc/toggle-cursor-on-click
      ("N" mc/skip-to-next-like-this "skip-to-next-like-this")
      ;; mc/mark-all-like-this-dwim
      ("p" mc/mark-previous-like-this "mark-previous-like-this")
      ;; mc/mark-all-words-like-this
      ;; mc/mark-next-word-like-this
      ;; mc/mark-next-like-this-word
      ;; mc/edit-beginnings-of-lines
      ;; mc/vertical-align-with-space
      ("M-p" mc/unmark-previous-like-this "unmark-previous-like-this")
      ("R" mc/mark-all-in-region-regexp "mark-all-in-region-regexp" :exit t)
      ("P" mc/skip-to-previous-like-this "skip-to-previous-like-this")
      ;; mc/mark-all-symbols-like-this
      ;; mc/mark-next-symbol-like-this
      ;; mc/mark-next-like-this-symbol
      ;; mc/mark-all-like-this-in-defun
      ;; mc/mark-previous-word-like-this
      ;; mc/mark-previous-like-this-word
      ;; mc/mark-more-like-this-extended
      ;; mc/mark-previous-symbol-like-this
      ;; mc/mark-previous-like-this-symbol
      ;; mc/mark-all-words-like-this-in-defun
      ;; mc/mark-all-symbols-like-this-in-defun

      ;; Cancel.
      ("q" nil "quit" :exit t))

    ;; This should always be bound.
    (global-set-key (kbd "C-c l") 'hydra-multiple-cursors/body)))

;;
;; expand-region
;;

(use-package expand-region
  :demand t
  :config
  (progn
    ;; The hydra.
    (defhydra hydra-marking
      (:columns 3)
      "marking"

      ;; Words.
      ("w" er/mark-word "mark-word")

      ;; Symbols.
      ("m" er/mark-symbol "mark-symbol")
      ("M" er/mark-symbol-with-prefix "mark-symbol-with-prefix")

      ;; Accessors.
      ("a" er/mark-next-accessor "mark-next-accessor")

      ;; Invocations (method calls).
      ("i" er/mark-method-call "mark-method-call")

      ;; Comments.
      ("c" er/mark-comment "mark-comment")

      ;; Strings.
      ("<" er/mark-inside-quotes "mark-inside-quotes")
      (">" er/mark-outside-quotes "mark-outside-quotes")

      ;; Delimiters.
      ("(" er/mark-outside-pairs "mark-outside-pairs")
      (")" er/mark-inside-pairs "mark-inside-pairs")

      ;; Special.
      ("u" er/mark-url "mark-url")
      ("e" er/mark-email "mark-email")

      ;; Functions.
      ("d" er/mark-defun "mark-defun")

      ;; Expand / contract / reset region.
      ("k" er/expand-region "expand-region")
      ("j" er/contract-region "contract-region")
      ("0" er/reset-region "reset-region")

      ;; Cancel.
      ("q" nil "quit" :exit t))

    ;; This should always be bound.
    (global-set-key (kbd "C-c m") 'hydra-marking/body)))

(defun er/reset-region ()
  "Reset any marked region."
  (interactive)
  (er/contract-region 0))

;;
;; dired-x
;;

(use-package dired-x
  :straight (:type built-in)
  :after dired
  :config
  (progn
    ;; When opening multiple files, open them in
    ;; the background, not in new windows please.
    (define-key dired-mode-map (kbd "F")
                #'(lambda () (interactive)
                    (dired-do-find-marked-files t)))))

;;
;; dirvish
;;

(use-package dirvish
  :demand t
  :bind (("C-c SPC" . dirvish-side-toggle-no-focus)
         ("C-c C-SPC" . dirvish-side))
  :init
  (progn
    ;; Sidebar width.
    (setq dirvish-side-width 35)

    ;; Auto-expand the sidebar to reveal the current file.
    (setq dirvish-side-auto-expand t)

    ;; What columns to show in the sidebar. Experiment with these later.
    ;; - vc-state
    ;; - nerd-icons
    ;; - collapse
    ;; - file-size
    ;; - file-time
    ;; - file-modes
    ;; - file-user
    ;; - file-group
    ;; - subtree-state
    ;; - symlink-target
    ;; - git-msg
    (setq dirvish-side-attributes
          '(vc-state nerd-icons collapse))

    ;; Don't pad the mode-line with a taller-than-text bar image;
    ;; let it use the natural text height so it matches the other
    ;; windows' mode-lines.
    (setq dirvish-mode-line-bar-image-width nil))
  :config
  (progn
    ;; Apply dirvish rendering ONLY inside side sessions. Vanilla
    ;; dired (M-x dired, C-x d) stays completely untouched.
    ;;
    ;; dirvish-override-dired-mode is the usual way to globally swap
    ;; dired for dirvish, but it adds ~7 advices and reshapes every
    ;; dired buffer. For a sidebar-only workflow we just need the
    ;; dired-noselect :around advice, conditionally gated on the
    ;; caller already being inside a 'side session (which means the
    ;; current buffer has :dv prop set to a side dv).
    (define-advice dired-noselect
        (:around (fn &rest args) dirvish-side-only)
      (if (and (fboundp 'dirvish-curr)
               (dirvish-curr)
               (eq (dv-type (dirvish-curr)) 'side))
          (apply #'dirvish-dired-noselect-a fn args)
        (apply fn args)))

    ;; Sidebar auto-follows the current file (buffer-list-update-hook).
    (dirvish-side-follow-mode 1)

    ;; Toggle sidebar visibility WITHOUT stealing focus.
    ;;
    ;; dirvish-side itself is a cycle (hide if focused, focus if
    ;; visible-unfocused, show if hidden) — not a pure toggle. This
    ;; wrapper makes it: hidden -> show-no-focus, visible -> hide.
    (defun dirvish-side-toggle-no-focus ()
      "Toggle `dirvish-side' visibility without stealing focus."
      (interactive)
      (if-let* ((win (dirvish-side--session-visible-p)))
          (delete-window win)
        (save-selected-window (dirvish-side))))

    ;; Make RET in the SIDEBAR toggle subtree on directories and open
    ;; files through the side session's file handler (which routes to
    ;; the main window). Default dired behavior replaces the buffer
    ;; in place, which is wrong for a persistent sidebar.
    ;;
    ;; Regular dired/dirvish buffers (e.g. M-x dired) fall through to
    ;; the default dired-find-file.
    (defun dirvish-side-ret ()
      "RET handler: sidebar-aware, otherwise default dired-find-file."
      (interactive)
      (let ((dv (dirvish-curr)))
        (if (and dv (eq (dv-type dv) 'side))
            (when-let* ((entry (dired-get-filename nil t)))
              (if (file-directory-p entry)
                  (dirvish-subtree-toggle)
                (dirvish--find-entry 'find-file entry)))
          (call-interactively #'dired-find-file))))
    (define-key dirvish-mode-map (kbd "RET") #'dirvish-side-ret)

    ;; Re-root the sidebar on project switch.
    ;;
    ;; By default dirvish-side--auto-jump navigates to the deepest
    ;; existing prefix of the target file in `dired-subdir-alist',
    ;; which means: if the sidebar is rooted at ~/ and you open a
    ;; file in ~/repos/loyalty/..., the sidebar stays rooted at ~
    ;; and just moves into the subdir. The "Project:" header still
    ;; reads the sidebar's root, so it looks wrong and you can't
    ;; see the repo top-level.
    ;;
    ;; This advice runs before auto-jump: if the sidebar's root
    ;; differs from the current file's VC root, replace the side
    ;; session's dired buffer with one rooted at the file's VC
    ;; root. The original auto-jump then navigates+expands normally
    ;; against the fresh root.
    (define-advice dirvish-side--auto-jump
        (:before () reroot-on-project-change)
      (when-let* ((file buffer-file-name)
                  (file-root (dirvish--vc-root-dir))
                  (win (dirvish-side--session-visible-p))
                  (sidebar-root
                   (with-current-buffer (window-buffer win)
                     (expand-file-name default-directory))))
        (unless (string= (expand-file-name file-root) sidebar-root)
          (with-selected-window win
            (let (buffer-list-update-hook
                  window-buffer-change-functions)
              (dirvish--find-entry 'find-alternate-file file-root))))))))

;;
;; rainbow-delimiters
;;

(use-package rainbow-delimiters
  :demand t)

;; Turn this on for Emacs lisp.
(add-hook 'emacs-lisp-mode-hook 'rainbow-delimiters-mode)

;;
;; paredit
;;

(use-package paredit
  :demand t
  :init
  (progn
    ;; Turn it on for all lisp modes.
    (add-hook 'emacs-lisp-mode-hook 'paredit-mode)
    (add-hook 'clojure-mode-hook 'paredit-mode)
    (add-hook 'clojurescript-mode-hook 'paredit-mode)
    (add-hook 'clojurec-mode-hook 'paredit-mode)
    (add-hook 'cider-repl-mode-hook 'paredit-mode))
  :config
  (progn
    ;; Paredit hijacks C-j in lisp-interaction-mode, so fix that.
    (define-key lisp-interaction-mode-map [remap paredit-C-j] #'eval-print-last-sexp)

    ;; The hydra.
    (defhydra hydra-paredit
      (:columns 3)
      "paredit"

      ;; Forward / backward.
      ("f" paredit-forward "forward")
      ("b" paredit-backward "backward")

      ;; Down / up.
      ("d" paredit-forward-down "forward-down")
      ("u" paredit-backward-up "backward-up")

      ;; Down / up (backwards).
      ("D" paredit-backward-down "backward-down")
      ("U" paredit-forward-up "forward-up")

      ;; Next / previous.
      ("n" paredit-next-sexp "next-sexp")
      ("p" paredit-previous-sexp "previous-sexp")

      ;; Beginning / end.
      ("a" paredit-beginning-sexp "beginning-sexp")
      ("e" paredit-end-sexp "end-sexp")

      ;; Slurping / barfing.
      ("(" paredit-backward-slurp-sexp "backward-slurp-sexp")
      (")" paredit-forward-slurp-sexp "forward-slurp-sexp")
      (">" paredit-backward-barf-sexp "backward-barf-sexp")
      ("<" paredit-forward-barf-sexp "forward-barf-sexp")

      ;; Wrapping.
      ("w(" paredit-wrap-round "wrap-round")
      ("w[" paredit-wrap-square "wrap-square")
      ("w{" paredit-wrap-curly "wrap-curly")
      ("w<" paredit-wrap-angled "wrap-angled")
      ("w\"" paredit-meta-doublequote "meta-doublequote")

      ;; Splicing.
      ("ss" paredit-splice-sexp "splice-sexp")
      ("sf" paredit-splice-sexp-killing-forward "splice-sexp-killing-forward")
      ("sb" paredit-splice-sexp-killing-backward "splice-sexp-killing-backward")

      ;; Split / join.
      ("S" paredit-split-sexp "split-sexp")
      ("J" paredit-join-sexps "join-sexps")

      ;; Raise.
      ("r" paredit-raise-sexp "raise-sexp")

      ;; Convolute.
      ("c" paredit-convolute-sexp "convolute-sexp")

      ;; Reindent.
      ("i" paredit-reindent-defun "reindent-defun")

      ;; Comment.
      (";" paredit-comment-dwim "comment-dwim")

      ;; Transpose forward / backward.
      ("M-n" paxedit-transpose-forward "transpose-forward")
      ("M-p" paxedit-transpose-backward "transpose-backward")

      ;; Cancel.
      ("q" nil "quit" :exit t))

    ;; Don't pollute the C-c keymap.
    (define-key paredit-mode-map (kbd "C-c C-M-l") nil)

    ;; Bind when paredit is active.
    (define-key paredit-mode-map (kbd "C-c )") 'hydra-paredit/body)))

(defun inside-sexp-p ()
  "Return non-nil if point is on a sexp."
  (let ((b (bounds-of-thing-at-point 'sexp)))
    (and b (>= (point) (car b)) (< (point) (cdr b)))))

(defun paredit-next-sexp ()
  "Navigate to the beginning of the next sexp."
  (interactive)
  (when (inside-sexp-p)
    (paredit-forward))
  (paredit-forward)
  (paredit-backward))

(defun paredit-previous-sexp ()
  "Navigate to the beginning of the previous sexp."
  (interactive)
  (paredit-backward))

(defun paredit-beginning-sexp ()
  "Navigate to the beginning of the current sexp."
  (interactive)
  (paredit-backward-up)
  (paredit-forward-down))

(defun paredit-end-sexp ()
  "Navigate to the end of the current sexp."
  (interactive)
  (paredit-forward-up)
  (paredit-backward-down))

;;
;; paxedit
;;

(use-package paxedit
  :demand t
  :init
  (progn
    ;; Turn it on for all lisp modes.
    (add-hook 'emacs-lisp-mode-hook 'paxedit-mode)
    (add-hook 'clojure-mode-hook 'paxedit-mode)
    (add-hook 'clojurescript-mode-hook 'paxedit-mode)
    (add-hook 'clojurec-mode-hook 'paxedit-mode)
    (add-hook 'cider-repl-mode-hook 'paxedit-mode)))

;;
;; ace-window
;;

(use-package ace-window
  :demand t
  :bind (("M-o" . ace-window))
  :init
  (progn
    (setq aw-dispatch-always t)))

;;
;; avy
;;

(use-package avy
  :demand t)

;;
;; rainbow-mode
;;

(use-package rainbow-mode
  :demand t
  :config
  (progn
    ;; Only style hex colors please.
    (setq rainbow-ansi-colors nil)
    (setq rainbow-latex-colors nil)
    (setq rainbow-html-colors nil)
    (setq rainbow-x-colors nil)))

;;
;; selected-window highlight
;;

;; Tint the currently-selected window with `wusticality-selected-window'
;; while every other window stays at the theme's default background.
;; Uses Emacs 27's `:filtered' face spec so rendering is truly
;; per-window: the same buffer shown in two windows can render with
;; different backgrounds depending on which one is selected.
;;
;; Mechanism:
;;   1. Each buffer carries a face-remap on `default' whose `:filtered'
;;      clause says "when the displaying window has parameter
;;      `my-selected' set, inherit from `wusticality-selected-window'."
;;   2. On real selection changes we update window parameters so only
;;      the freshly-selected window has `my-selected' = t.
;;
;; We hook `window-selection-change-functions' instead of
;; `buffer-list-update-hook' because the latter fires on every buffer
;; mutation - including transient `(with-selected-window W ...)' calls
;; from packages like dirvish-follow, completion previews, ivy, etc. -
;; and would flip the highlight to the wrong window.

(use-package emacs
  :straight (:type built-in)
  :init
  (progn
    ;; tmux sets TERM=tmux-256color, which Emacs doesn't recognize as
    ;; xterm-family - so terminal/xterm.el never runs and focus
    ;; reporting (CSI ?1004h) is never enabled. Alias it so the xterm
    ;; init runs. Requires `set -g focus-events on' in tmux.conf.
    (add-to-list 'term-file-aliases '("tmux-256color" . "xterm-256color"))

    (defface wusticality-selected-window
      '((t))
      "Background applied to the currently selected window.
Styled by the wusticality theme.")

    (defun my/lit-selected-apply ()
      "Install the selected-window face remap in the current buffer."
      (face-remap-add-relative
       'default
       '(:filtered (:window my-selected t)
                   (:inherit wusticality-selected-window))))

    (defun my/lit-selected-update (&optional frame)
      "Mark only the selected window of FRAME with the `my-selected' param."
      (dolist (win (window-list frame))
        (set-window-parameter win 'my-selected nil))
      (set-window-parameter (selected-window) 'my-selected t))

    ;; Apply the remap to new buffers as they get a major mode.
    (add-hook 'after-change-major-mode-hook #'my/lit-selected-apply)

    ;; Apply to all existing buffers once init is done.
    (defun my/lit-selected-init ()
      "Install the selected-window remap in all buffers, then mark the selection."
      (dolist (buf (buffer-list))
        (with-current-buffer buf (my/lit-selected-apply)))
      (my/lit-selected-update))
    (add-hook 'after-init-hook #'my/lit-selected-init)

    ;; Update window parameter on real selection changes. The hook passes the
    ;; frame, which my/lit-selected-update accepts as its optional arg - so it
    ;; goes on directly (named -> idempotent on reload, no wrapper lambda).
    (add-hook 'window-selection-change-functions #'my/lit-selected-update)

    (defun my/lit-selected-clear-all ()
      "Drop the `my-selected' parameter from every window."
      (dolist (frame (frame-list))
        (dolist (win (window-list frame))
          (set-window-parameter win 'my-selected nil))))

    ;; Force-enable xterm focus event reporting on every TTY frame and
    ;; map the response sequences. We bind them to synthetic keys
    ;; (rather than calling handlers from input-decode-map directly)
    ;; so they flow through the command loop and trigger redisplay.
    (defun my/tty-enable-focus-events (&optional frame)
      (let ((frame (or frame (selected-frame))))
        (when (and (frame-live-p frame)
                   (not (display-graphic-p frame))
                   (getenv "TMUX"))
          (with-selected-frame frame
            (send-string-to-terminal "\e[?1004h"))
          (define-key input-decode-map "\e[I" [my-focus-in])
          (define-key input-decode-map "\e[O" [my-focus-out]))))
    (add-hook 'tty-setup-hook #'my/tty-enable-focus-events)
    (add-hook 'after-make-frame-functions #'my/tty-enable-focus-events)
    (my/tty-enable-focus-events)

    (defun my/handle-tty-focus-in ()
      (interactive)
      (my/lit-selected-update))
    (defun my/handle-tty-focus-out ()
      (interactive)
      (my/lit-selected-clear-all))
    (global-set-key [my-focus-in]  #'my/handle-tty-focus-in)
    (global-set-key [my-focus-out] #'my/handle-tty-focus-out)))

;;
;; vterm
;;

(use-package vterm
  :ensure t
  :custom-face
  (vterm-color-black   ((t (:foreground "#282c34" :background "#282c34"))))
  (vterm-color-red     ((t (:foreground "#ef596f" :background "#ef596f"))))
  (vterm-color-green   ((t (:foreground "#89ca78" :background "#89ca78"))))
  (vterm-color-yellow  ((t (:foreground "#e5c07b" :background "#e5c07b"))))
  (vterm-color-blue    ((t (:foreground "#61afef" :background "#61afef"))))
  (vterm-color-magenta ((t (:foreground "#d55fde" :background "#d55fde"))))
  (vterm-color-cyan    ((t (:foreground "#2bbac5" :background "#2bbac5"))))
  (vterm-color-white   ((t (:foreground "#abb2bf" :background "#abb2bf"))))
  :config
  ;; Claude Code's fullscreen renderer sends incremental frame diffs and
  ;; relies on DEC mode 2026 (synchronized output), which libvterm lacks -
  ;; without it, mid-frame snapshots show as transient tearing (<= one
  ;; vterm-timer-delay). The env var below forces a full-screen repaint every
  ;; frame, which fixes tearing but costs a whole-canvas vterm rewrite per
  ;; KEYSTROKE (heavy typing lag, modeline position flapping). The historical
  ;; *persistent* corruption came from vterm's resize bookkeeping bugs, fixed
  ;; upstream (module rebuilt 2026-07-06) - so diffs + transient flicker
  ;; should be acceptable. Re-enable only if persistent corruption returns:
  ;; (add-to-list 'vterm-environment "CLAUDE_CODE_ALT_SCREEN_FULL_REPAINT=1")

  ;; Shift+Enter inserts a newline in TUIs like Claude Code. The key reaches
  ;; Emacs differently depending on the frame: in terminal Emacs Alacritty sends
  ;; ESC CR for Shift+Return, decoded as M-RET; in GUI Emacs the key arrives
  ;; directly as <S-return>. Bind both to forward the raw ESC CR (Meta+Return)
  ;; to the child. (Without this, M-RET would hit the global lsp-execute-code-
  ;; action binding instead of reaching the terminal.)
  (defun wusticality-vterm-meta-return ()
    "Send Meta+Return (ESC CR) to the vterm child - a newline in TUIs like Claude."
    (interactive)
    (process-send-string vterm--process "\e\r"))
  (define-key vterm-mode-map (kbd "M-RET") #'wusticality-vterm-meta-return)
  (define-key vterm-mode-map (kbd "<S-return>") #'wusticality-vterm-meta-return)

  ;; Interrupt TUIs with C-g. In terminal Emacs a lone Esc is the Meta prefix
  ;; (same byte), so it never reaches the child - you can't ESC out of Claude
  ;; Code's prompt or interrupt it. Send Escape via C-g instead, which is
  ;; unambiguous. In vterm-copy-mode, restore C-g to `keyboard-quit' so it
  ;; cancels selections normally (that map doesn't bind C-g, so without this it
  ;; would fall through to the send-escape binding).
  (define-key vterm-mode-map (kbd "C-g") #'vterm-send-escape)
  (define-key vterm-copy-mode-map (kbd "C-g") #'keyboard-quit)

  ;; Shorter binding for copy mode, replacing vterm's default C-c C-t. Stays in
  ;; the safe C-c prefix; bound in both maps so the same key toggles it on and
  ;; off. Mnemonic matches tmux's `t'.
  (define-key vterm-mode-map (kbd "C-c C-t") nil)
  (define-key vterm-copy-mode-map (kbd "C-c C-t") nil)
  (define-key vterm-mode-map (kbd "C-c t") #'vterm-copy-mode)
  (define-key vterm-copy-mode-map (kbd "C-c t") #'vterm-copy-mode)

  ;; Emacs-style paging inside fullscreen TUIs (Claude Code). The TUI owns the
  ;; viewport, so "scrolling" means sending it keys: PgUp/PgDn page (and pause
  ;; Claude's auto-follow), Ctrl+Home/Ctrl+End jump to start/end (End also
  ;; resumes auto-follow). Map the familiar Emacs motions onto those sends.
  ;; Costs the raw C-v / M-v / M-< / M-> bytes to shell programs (rarely
  ;; missed; readline's M-< / M-> history jumps are the casualty).
  (defun wusticality-vterm-page-down ()
    "Send PgDn to the terminal (page forward in fullscreen TUIs)."
    (interactive)
    (vterm-send-key "<next>"))
  (defun wusticality-vterm-page-up ()
    "Send PgUp to the terminal (page back; pauses TUI auto-follow)."
    (interactive)
    (vterm-send-key "<prior>"))
  (defun wusticality-vterm-goto-top ()
    "Send Ctrl+Home to the terminal (jump to conversation start)."
    (interactive)
    (vterm-send-key "<home>" nil nil t))
  (defun wusticality-vterm-goto-bottom ()
    "Send Ctrl+End to the terminal (jump to bottom, resume auto-follow)."
    (interactive)
    (vterm-send-key "<end>" nil nil t))
  (define-key vterm-mode-map (kbd "C-v") #'wusticality-vterm-page-down)
  (define-key vterm-mode-map (kbd "M-v") #'wusticality-vterm-page-up)
  (define-key vterm-mode-map (kbd "M-<") #'wusticality-vterm-goto-top)
  (define-key vterm-mode-map (kbd "M->") #'wusticality-vterm-goto-bottom)

  ;; Create a new named vterm. vterm treats a string arg as the new buffer
  ;; name (via generate-new-buffer, so a repeated name gets <2> etc.).
  ;; C-c ; echoes the tmux terminal prefix C-;: plain bytes (TTY-safe) and
  ;; reachable inside vterm too, where C-c is an Emacs-handled exception.
  (defun my/vterm-new (name)
    "Create a new vterm buffer named NAME."
    (interactive "snew vterm: ")
    (vterm name))
  (global-set-key (kbd "C-c ;") #'my/vterm-new)

  ;; Per-buffer vterm display setup for full-screen TUIs like Claude Code.
  ;; Named (not a lambda) so reloading init.el via F12 redefines it in place
  ;; instead of stacking another copy on vterm-mode-hook.
  (defun wusticality-vterm--setup ()
    "Per-buffer vterm display fixes."

    ;; Kill per-keystroke line flicker: vterm repaints the current (prompt) line
    ;; every keystroke and global-hl-line-mode paints a full-width background on
    ;; it, so in both GUI and terminal Emacs the whole line flashes. Exempt vterm
    ;; from the global highlight (the highlighter honors a buffer-local nil).
    (setq-local global-hl-line-mode nil)

    ;; Claude's prompt puts a non-breaking space (U+00A0) after the > arrow.
    ;; Emacs's nobreak-space face (cyan + underline) would show it as a stray
    ;; blue underline; remap to default so it renders blank like a real terminal.
    (face-remap-add-relative 'nobreak-space :inherit 'default)
    (face-remap-add-relative 'nobreak-hyphen :inherit 'default))
  (add-hook 'vterm-mode-hook #'wusticality-vterm--setup)

  ;; Show hl-line only while in vterm-copy-mode (VIEW), to locate point. Normal
  ;; vterm keeps it off (see wusticality-vterm--setup) to avoid per-keystroke
  ;; flicker; in copy-mode the output is frozen and you navigate like a buffer,
  ;; so it's safe and useful. This buffer-local hl-line-mode is independent of
  ;; the global-hl-line-mode we disable above.
  (defun wusticality-vterm--copy-mode-hl-line ()
    "Enable hl-line in vterm-copy-mode, disable it otherwise."
    (hl-line-mode (if (bound-and-true-p vterm-copy-mode) 1 -1)))
  (add-hook 'vterm-copy-mode-hook #'wusticality-vterm--copy-mode-hl-line)

  ;; Let the selected-window dimming reach vterm. vterm bakes the default
  ;; background into each cell as an explicit color (vterm--get-color returns
  ;; (face-background 'default) for index -1), which ignores the per-window
  ;; `:filtered' remap on `default' that dims the selected window. Returning
  ;; nil for the default background instead leaves those cells referencing the
  ;; `default' face, so the dimming applies per-window like everywhere else.
  (defun wusticality-vterm--transparent-default-bg (orig index &rest args)
    "Don't bake the default background; let cells inherit the `default' face."
    (if (and (= index -1)
             (not (member :foreground args))
             (not (member :inverse-video args))
             (not (member :underline args)))
        nil
      (apply orig index args)))
  (advice-add 'vterm--get-color :around #'wusticality-vterm--transparent-default-bg))

;;
;; agent-shell
;;

(use-package agent-shell
  :demand t
  :init
  (progn
    ;; Use a compact text header.
    (setq agent-shell-header-style 'text)

    ;; Hide the welcome banner.
    (setq agent-shell-show-welcome-message nil)

    ;; Show the full conversation when restoring a session.
    (setq agent-shell-session-restore-verbosity 'full)

    ;; Don't automatically insert context.
    (setq agent-shell-context-sources nil)

    ;; Start Claude sessions with Opus 5.5.
    (setq agent-shell-anthropic-default-model-id "claude-opus-5-5")

    ;; Use Auto permissions for new Claude sessions.
    (setq agent-shell-anthropic-default-session-mode-id "auto")

    ;; Use Auto review for new Codex sessions.
    (setq agent-shell-openai-default-session-mode-id "agent")

    ;; Syntax highlight code blocks.
    (setq agent-shell-highlight-blocks t)

    ;; Draw top and bottom table borders (local renderer extension).
    (setq agent-shell-markdown-table-outer-borders t)

    ;; Use a brain icon for thoughts.
    (setq agent-shell-thought-process-icon (nerd-icons-mdicon "nf-md-brain")))
  :config
  (progn
    ;; Startup output is present when agent-shell runs its mode hook.
    (defun my/agent-shell-trim-leading-blank-lines ()
      "Remove blank lines before the first agent-shell section."
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char (point-min))
          (let ((start (point)))
            (skip-chars-forward "\n")
            (delete-region start (point))))))
    (add-hook 'agent-shell-mode-hook #'my/agent-shell-trim-leading-blank-lines)

    ;; Add top and bottom borders to rendered tables, built from the
    ;; header separator row so the column junctions line up.
    (defun my/agent-shell-table-outer-borders (rendered)
      "Wrap RENDERED table text in top and bottom border lines."
      (if-let* (((bound-and-true-p agent-shell-markdown-table-outer-borders))
                (separator (seq-find (lambda (line) (string-prefix-p "├" line))
                                     (split-string rendered "\n"))))
          (cl-flet ((border (left middle right)
                      (propertize
                       (concat (mapcar (lambda (char)
                                         (pcase char
                                           (?├ left)
                                           (?┼ middle)
                                           (?┤ right)
                                           (_ char)))
                                       separator))
                       'face 'agent-shell-markdown-table-border)))
            (concat (border ?┌ ?┬ ?┐) "\n" rendered "\n" (border ?└ ?┴ ?┘)))
        rendered))
    (advice-add 'agent-shell-markdown--render-table-source
                :filter-return #'my/agent-shell-table-outer-borders)

    ;; Use tree-sitter modes for fenced code blocks. The renderer appends
    ;; -mode to these prefixes and does not use major-mode-remap-alist.
    (dolist (mapping '(("rust" . "rust-ts")
                       ("toml" . "toml-ts")
                       ("go" . "go-ts")
                       ("json" . "json-ts")
                       ("javascript" . "js-ts")
                       ("js" . "js-ts")
                       ("typescript" . "typescript-ts")
                       ("tsx" . "tsx-ts")
                       ("yaml" . "yaml-ts")
                       ("lua" . "lua-ts")
                       ("dockerfile" . "dockerfile-ts")
                       ("bash" . "bash-ts")
                       ("sh" . "bash-ts")
                       ("c" . "c-ts")
                       ("css" . "css-ts")
                       ("csharp" . "csharp-ts")
                       ("python" . "python-ts")
                       ("java" . "java-ts")))
      (add-to-list 'agent-shell-markdown-language-mapping mapping))))

;;
;; rust-ts-mode
;;

(use-package rust-ts-mode
  :straight (:type built-in)
  :mode ("\\.rs\\'")
  :hook (rust-ts-mode . lsp-deferred)
  :config
  (progn
    ;; Setup new rust buffers. Named (not a lambda) so F12 reload redefines it
    ;; in place instead of stacking another copy on the hook.
    (defun my/rust-ts-mode-setup ()
      "Configure new Rust buffers."

      ;; Truncate lines.
      (setq truncate-lines t)

      ;; Prevent lsp-mode from making edits before saving.
      (setq-local lsp-before-save-edits nil)

      ;; Let's organize imports and format on save.
      (add-hook 'before-save-hook 'lsp-organize-imports t t)
      (add-hook 'before-save-hook 'lsp-format-buffer t t)

      ;; Use the nightly toolchain for formatting.
      (setq-local lsp-rust-analyzer-rustfmt-extra-args '["+nightly"])

      ;; Set the maximum syntax highlighting level.
      (setq-local treesit-font-lock-level 4)

      ;; Recompute the active syntax highlighting features.
      (treesit-font-lock-recompute-features))
    (add-hook 'rust-ts-mode-hook #'my/rust-ts-mode-setup)))

;;
;; toml-ts-mode
;;

(use-package toml-ts-mode
  :straight (:type built-in)
  :mode ("\\.toml\\'"))

;;
;; go-ts-mode
;;

(use-package go-ts-mode
  :straight (:type built-in)
  :mode ("\\.go\\'")
  :hook(go-ts-mode . lsp-deferred)
  :config
  (progn
    ;; Use the correct tab width please.
    (setq go-ts-mode-indent-offset tab-width)

    ;; Setup new go buffers. Named so F12 reload stays idempotent.
    (defun my/go-ts-mode-setup ()
      "Configure new Go buffers."

      ;; Truncate lines.
      (setq truncate-lines t)

      ;; Golang uses tabs, not spaces.
      (setq-local indent-tabs-mode t)

      ;; Prevent lsp-mode from making edits before saving.
      (setq-local lsp-before-save-edits nil)

      ;; Let's organize imports and format on save.
      (add-hook 'before-save-hook 'lsp-organize-imports t t)
      (add-hook 'before-save-hook 'lsp-format-buffer t t)

      ;; Set the maximum syntax highlighting level.
      (setq-local treesit-font-lock-level 4)

      ;; Recompute the active syntax highlighting features.
      (treesit-font-lock-recompute-features))
    (add-hook 'go-ts-mode-hook #'my/go-ts-mode-setup)))

;;
;; go-mod-ts-mode
;;

(use-package go-mod-ts-mode
  :straight (:type built-in)
  :mode ("go\\.mod\\'"
         "go\\.sum\\'"
         "go\\.work\\'"))

;;
;; json-ts-mode
;;

(use-package json-ts-mode
  :straight (:type built-in)
  :mode "\\.json\\'")

;;
;; js-ts-mode
;;

(use-package js-ts-mode
  :straight (:type built-in)
  :mode ("\\.js\\'"
         "\\.jsx\\'"))

;;
;; typescript-ts-mode
;;

(use-package typescript-ts-mode
  :straight (:type built-in)
  :mode "\\.ts\\'")

;;
;; tsx-ts-mode
;;

(use-package tsx-ts-mode
  :straight (:type built-in)
  :mode "\\.tsx\\'")

;;
;; yaml-ts-mode
;;

(use-package yaml-ts-mode
  :straight (:type built-in)
  :mode ("\\.yml\\'"
         "\\.yaml\\'"))

;;
;; lua-ts-mode
;;

(use-package lua-ts-mode
  :straight (:type built-in)
  :mode "\\.lua\\'")

;;
;; dockerfile-ts-mode
;;

(use-package dockerfile-ts-mode
  :straight (:type built-in)
  :mode ("Dockerfile\\'"
         "Dockerfile\\..*\\'"
         "\\.dockerfile\\'"
         "\\.Dockerfile\\'"))

;;
;; glsl-mode
;;

(use-package glsl-mode
  :mode ("\\.vert\\'"
         "\\.frag\\'"
         "\\.geom\\'"
         "\\.comp\\'"
         "\\.tesc\\'"
         "\\.tese\\'"
         "\\.glsl\\'"))

;;
;; protobuf-mode
;;

(use-package protobuf-mode
  :mode "\\.proto")

;;
;; markdown-mode
;;

(use-package markdown-mode
  :mode "\\.md\\'"
  :hook (markdown-mode . turn-on-auto-fill))

;;
;; haskell-mode
;;

(use-package haskell-mode
  :mode "\\.hs\\'")

;;
;; mise
;;

(use-package mise
  :config
  (progn
    (global-mise-mode)))

;;
;; hl-todo
;;

(use-package hl-todo
  :hook (prog-mode . hl-todo-mode)
  :config
  (setq hl-todo-keyword-faces
        '(("TODO" . hl-todo)
          ("NOTE" . hl-todo)
          ("FIXME" . hl-todo))))

;;
;; erc
;;

(use-package erc
  :straight (:type built-in)
  :init
  (progn
    ;; Fill chat messages based on window width.
    (make-variable-buffer-local 'erc-fill-column)
    ;; Named so F12 reload doesn't stack copies on this global hook. (The inner
    ;; lambda is a walk-windows callback, not a hook, so it never stacked.)
    (defun my/erc-update-fill-column ()
      "Set `erc-fill-column' from each ERC window's width."
      (save-excursion
        (walk-windows
         (lambda (w)
           (let ((buffer (window-buffer w)))
             (set-buffer buffer)
             (when (eq major-mode 'erc-mode)
               (setq erc-fill-column (- (window-width w) 2))))))))
    (add-hook 'window-configuration-change-hook #'my/erc-update-fill-column)

    ;; Let's ignore the notice prefix.
    (setq erc-notice-prefix nil)

    ;; Don't rename used nicknames.
    (setq erc-try-new-nick-p nil)

    ;; Don't leak our name.
    (setq erc-user-full-name nil)

    ;; Don't leak your username.
    (setq erc-email-userid "user")

    ;; Don't leak your system name.
    (setq erc-system-name "emacs")

    ;; Always show timestamps.
    (setq erc-timestamp-only-if-changed-flag nil)

    ;; Show timestamps on the left.
    (setq erc-insert-timestamp-function 'erc-insert-timestamp-left)

    ;; Make the format non-military.
    (setq erc-timestamp-format "%I:%M ")

    ;; Add an indention prefix.
    (setq erc-fill-prefix "    + ")

    ;; Automatically join a few channels.
    (setq erc-autojoin-channels-alist
          '(("libera.chat" "#emacs")))

    ;; Stop annoying keybindings.
    (setq erc-track-enable-keybindings nil)

    ;; Don't bring newly-created erc buffers to the foreground.
    (setq erc-join-buffer 'bury)

    ;; Let's use a sane prompt please.
    (setq erc-prompt (lambda () (concat "[" (buffer-name) "]")))))

(defun chat ()
  "Start an erc session."
  (interactive)
  (let ((erc-file "~/.erc.el"))
    (if (f-exists? erc-file)
        (load erc-file)
      (error "No ~/.erc.el file found"))
    (unless (and (boundp 'erc-nick)(boundp 'erc-pass))
      (error "No erc-nick or erc-pass bound in ~/.erc.el"))
    (erc :server "irc.libera.chat"
         :port 6667
         :nick erc-nick
         :password erc-pass)))

;;
;; I'm unsure about these packages!
;;

;;
;; clang-format
;;

;; (defun my-clang-format-buffer ()
;;   "Reformat buffer if .clang-format exists in the projectile root."
;;   (when (f-exists? (expand-file-name ".clang-format" (projectile-project-root)))
;;     (clang-format-buffer)))

;; (let ((path "~/bin/clang-format.el"))
;;   (when (f-exists? path)
;;     ;; Load the package.
;;     (load path)

;;     ;; Format on save for c / c++.
;;     (-map
;;      (lambda (x)
;;        (add-hook x (lambda () (add-hook 'before-save-hook #'my-clang-format-buffer nil 'local))))
;;      '(c-mode-hook c++-mode-hook))))

;;
;; wgrep
;;

;; ;; Makes grep buffers editable.
;; (use-package wgrep
;;   :init
;;   (progn
;;     ;; Save modified buffers when you exit.
;;     (setq wgrep-auto-save-buffer t)))

;;
;; dap-mode
;;

;; (use-package dap-mode
;;   :demand t
;;   :after lsp-mode
;;   :init
;;   (progn
;;     ;; Control debug output.
;;     ;; (setq dap-print-io t)

;;     ;; Control which features are enabled.
;;     (setq dap-auto-configure-features
;;           '(sessions locals breakpoints controls tooltip)))
;;   :config
;;   (progn
;;     ;; Apply our settings above.
;;     (dap-auto-configure-mode)

;;     ;; Requirethe codelldb debugger.
;;     (require 'dap-codelldb)

;;     ;; TODO: Set this correctly per OS!

;;     ;; Require the lldb debugger.
;;     (setq dap-codelldb-debug-program "/usr/bin/codelldb")))

(provide 'init)

;;; init.el ends here
