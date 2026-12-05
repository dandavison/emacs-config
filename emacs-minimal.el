;; -*- lexical-binding: t -*-

;; Conveniences / Annoyances
(setq
 use-short-answers t
 compilation-ask-about-save nil
 kill-read-only-ok t
 make-backup-files nil
 auto-save-default nil
 auto-save-list-file-prefix nil
 create-lockfiles nil
 ring-bell-function (lambda nil nil)
 save-silently t
 vc-follow-symlinks t
 mac-command-modifier 'super
 mac-option-modifier 'meta)
(dolist (cmd '(downcase-region upcase-region narrow-to-region list-timers dired-find-alternate-file))
  (put cmd 'disabled nil))

;; Never ask for confirmation. Unsaved edits are discarded without warning.
(setq
 confirm-kill-processes nil
 confirm-nonexistent-file-or-buffer nil
 large-file-warning-threshold nil
 enable-local-variables :safe ; apply safe file-local variables, ignore the rest without asking
 dired-deletion-confirmer (lambda (&rest _) t)
 dired-recursive-deletes 'always
 dired-recursive-copies 'always
 dired-clean-confirm-killing-deleted-buffers nil
 dired-confirm-shell-command nil)
(setq kill-buffer-query-functions
      (delq 'process-kill-buffer-query-function kill-buffer-query-functions))
(advice-add 'revert-buffer :filter-args
            (lambda (args) (list (car args) t (nth 2 args))))
;; kill-buffer--possibly-save is internal, so this may break in a future Emacs.
(advice-add 'kill-buffer--possibly-save :override (lambda (_buffer) t))
(keymap-global-set "C-x C-c" #'kill-emacs)

;; The file on disk always wins over the buffer.
;; global-auto-revert-mode reloads a buffer when the OS (kqueue on macOS) reports that its file
;; changed. It normally skips buffers with unsaved edits; the stale function below makes it
;; reload those too, discarding the edits. If you start editing a buffer whose file changed
;; before it has been reloaded, the keystroke is dropped and the buffer is reloaded, instead of
;; Emacs asking what to do. A buffer whose file was deleted is left as it is.
;; There is no polling, so idle Emacs uses no CPU, except that auto-revert polls every 5s for
;; the file of a buffer whose file was deleted. Dired buffers do not update live; they refresh
;; when you revisit them.
(setq auto-revert-verbose nil
      auto-revert-avoid-polling t
      global-auto-revert-non-file-buffers nil
      dired-auto-revert-buffer t)
(setq-default buffer-stale-function
              (lambda (&optional _noconfirm)
                (and buffer-file-name
                     (file-exists-p buffer-file-name)
                     (not (verify-visited-file-modtime)))))
(global-auto-revert-mode 1)
;; Watch a file as soon as it is opened. Otherwise the watch is added on the next pass of
;; auto-revert's timer, up to `auto-revert-interval' (5s) later, and changes before then are missed.
(add-hook 'find-file-hook (lambda () (auto-revert-buffer (current-buffer))) 90)
;; After a change event auto-revert waits this long before reloading. The default is 2.5s.
;; This is an internal constant, so this may break in a future Emacs.
(with-eval-after-load 'autorevert (setq auto-revert--lockout-interval 0.1))
;; Git and many editors replace a file rather than writing into it. The watch is on the old
;; file, so it stops, and auto-revert falls back to polling every 5s until the next timer pass.
;; Instead, watch the new file and reload immediately, retrying for up to 1s while the file
;; does not exist yet. If it still does not exist, auto-revert polls for it every 5s.
(defun dan/auto-revert-rewatch (buffer tries)
  (when (and (buffer-live-p buffer) (buffer-file-name buffer))
    (if (file-exists-p (buffer-file-name buffer))
        (auto-revert-buffer buffer)
      (when (> tries 0)
        (run-with-timer 0.1 nil #'dan/auto-revert-rewatch buffer (1- tries))))))
(advice-add 'auto-revert-notify-handler :after
            (lambda (event)
              (when (eq (nth 1 event) 'stopped)
                (dolist (buffer (buffer-list))
                  (when (equal (buffer-file-name buffer) (nth 2 event))
                    (dan/auto-revert-rewatch buffer 10))))))
(advice-add 'ask-user-about-supersession-threat :override
            (lambda (_filename)
              (run-at-time 0 nil (lambda (buffer)
                                   (with-current-buffer buffer (revert-buffer t t t)))
                           (current-buffer))
              (signal 'file-supersession (list "File changed on disk; reloading"))))

;; Editing defaults
(add-hook 'before-save-hook #'delete-trailing-whitespace)
(setq-default indent-tabs-mode nil
              tab-width 4)
(setq
 inhibit-startup-message t
 initial-scratch-message nil
 sentence-end-double-space nil
 uniquify-min-dir-content 1
 compilation-read-command nil)

;; Appearance
;; Terminal emacs does not detect the terminal background (it assumes dark), so
;; use the mode last set by `theme'. A running emacs does not follow a later switch.
(let ((mode-file (expand-file-name "~/devenv/dotfiles/theme-current")))
  (when (file-readable-p mode-file)
    (setq frame-background-mode
          (intern (string-trim (with-temp-buffer
                                 (insert-file-contents mode-file)
                                 (buffer-string)))))
    (mapc #'frame-set-background-mode (frame-list))))
(blink-cursor-mode -1)
(set-face-background 'fringe (face-background 'default))
(menu-bar-mode -1)
(tool-bar-mode -1)
(setq-default fill-column 100)

;; Terminal
;; Terminal emacs ignores the mouse unless it asks the terminal for mouse events.
(xterm-mouse-mode 1)
;; macOS Cmd keys. Alacritty sends Cmd-<key> as ESC ~ <key> (see
;; dotfiles/alacritty/alacritty.toml), decoded here as s-<key>, as GUI emacs
;; sees Cmd. Emacs only decodes ESC ~ <key> if ESC ~ is not itself bound, so M-~
;; (not-modified) is unbound. Cmd-V needs no binding: Alacritty pastes as a
;; bracketed paste. test-terminal-keys checks these.
(global-unset-key (kbd "M-~"))
(dolist (key (string-to-list "afgGsxzZ"))
  (define-key input-decode-map (string ?\e ?~ key)
              (vector (event-convert-list (list 'super key)))))
(global-set-key (kbd "s-a") #'mark-whole-buffer)
(global-set-key (kbd "s-f") #'isearch-forward)
(global-set-key (kbd "s-g") #'isearch-repeat-forward)
(global-set-key (kbd "s-G") #'isearch-repeat-backward)
(global-set-key (kbd "s-s") #'save-buffer)
(global-set-key (kbd "s-x") #'dan/cut)
(global-set-key (kbd "s-z") #'undo)
(global-set-key (kbd "s-Z") #'undo-redo)
(define-key isearch-mode-map (kbd "s-f") #'isearch-repeat-forward)
(define-key isearch-mode-map (kbd "s-g") #'isearch-repeat-forward)
(define-key isearch-mode-map (kbd "s-G") #'isearch-repeat-backward)
;; Cmd-C arrives as C-] (abort-recursive-edit by default) when Alacritty has no
;; selection of its own, so a real C-] also copies.
(global-set-key (kbd "C-]") #'dan/copy)

(defun dan/copy ()
  "Copy the region; do nothing when there is no active region."
  (interactive)
  (when (use-region-p)
    (kill-ring-save (region-beginning) (region-end))))

(defun dan/cut ()
  "Cut the region; do nothing when there is no active region."
  (interactive)
  (when (use-region-p)
    (kill-region (region-beginning) (region-end))))

;; Share the kill ring with the macOS clipboard. pbcopy rather than OSC 52,
;; because tmux's default `set-clipboard external` ignores OSC 52 from programs.
(setq interprogram-cut-function
      (lambda (text)
        (let* ((process-connection-type nil)
               (proc (start-process "pbcopy" nil "pbcopy")))
          (process-send-string proc text)
          (process-send-eof proc)))
      interprogram-paste-function
      (lambda ()
        (let ((text (shell-command-to-string "pbpaste")))
          (unless (or (string-empty-p text) (equal text (car kill-ring)))
            text))))

;; Tree-sitter
;; Grammars are installed into ~/.emacs.d/tree-sitter by bin/emacs-install-treesit-grammars.
;; Emacs ships pinned grammar sources for its own *-ts-mode files; proto is added here.
;; Python and shell use the regex-based python-mode and sh-mode, which need no grammar.
(with-eval-after-load 'treesit
  (add-to-list 'treesit-language-source-alist
               '(proto "https://github.com/coder3101/tree-sitter-proto"
                       :commit "68a898a1715f1b0fce0d21ae6d1f4e24c60fcb2c")))
;; Emacs 31 ships markdown-ts-mode without an autoload.
(autoload 'markdown-ts-mode "markdown-ts-mode" nil t)
(add-to-list 'auto-mode-alist '("\\.md\\'" . markdown-ts-mode))
;; markdown-ts-mode binds M-<left>/M-<right> to promote/demote; keep them moving by word.
(with-eval-after-load 'markdown-ts-mode
  (keymap-unset markdown-ts-mode-map "M-<left>" t)
  (keymap-unset markdown-ts-mode-map "M-<right>" t))
(add-to-list 'auto-mode-alist '("/go\\.mod\\'" . go-mod-ts-mode))

;; protobuf-ts-mode.el (MELPA, 2023) is installed by hand into ~/.emacs.d/lisp;
;; nothing in this repo installs it. Loaded on first visit to a .proto file.
(add-to-list 'load-path (expand-file-name "~/.emacs.d/lisp"))
(autoload 'protobuf-ts-mode "protobuf-ts-mode" nil t)
(add-to-list 'auto-mode-alist '("\\.proto\\'" . protobuf-ts-mode))

;; Git config
;; Emacs recognizes gitconfig and .gitconfig but not included files such as delta.gitconfig.
(add-to-list 'auto-mode-alist '("\\.gitconfig\\'" . conf-mode))

;; Full screen
(setq ns-use-native-fullscreen nil)
(run-with-timer 1 nil 'toggle-frame-fullscreen)

;; Recent files
;; Append each visited file's path to the log that tide's `f-tide recent' reads,
;; most recent last; micro appends to the same log. The log grows without bound.
(defun dan/record-recent-file ()
  (write-region (concat buffer-file-name "\n") nil
                (expand-file-name "~/.config/micro/recent-files") 'append 'silent))
(add-hook 'find-file-hook #'dan/record-recent-file)

;; Fuzzy completion in vertical lists for files, buffers, commands etc.
(fido-vertical-mode 1)

;; Modes
;; Scripts with a `#!/usr/bin/env -S uv run --script' line are Python.
(add-to-list 'interpreter-mode-alist '("uv" . python-mode))

;; Projects
;; Treat a git submodule as its own project rather than part of the parent repo.
(setq project-vc-merge-submodules nil)
(defun dan/find-file-dwim (arg)
  "Fuzzy-find a file in the current project, or find a file normally outside one.
With a prefix argument, find a file normally."
  (interactive "P")
  (if (and (not arg) (project-current))
      (project-find-file)
    (call-interactively #'find-file)))

;; Keys
(keymap-global-set "C-x C-f" #'dan/find-file-dwim)

;; Alacritty sends Cmd-F, Cmd-G and Cmd-Shift-G as ESC ~ f, ESC ~ g and ESC ~ G, which Emacs
;; reads as M-~ followed by the letter. Same as micro: find, find next, find previous.
(defvar-keymap dan/cmd-map
  "f" #'isearch-forward
  "g" #'isearch-repeat-forward
  "G" #'isearch-repeat-backward)
(keymap-global-set "M-~" dan/cmd-map)
(defvar-keymap dan/cmd-isearch-map
  "f" #'isearch-repeat-forward
  "g" #'isearch-repeat-forward
  "G" #'isearch-repeat-backward)
(with-eval-after-load 'isearch
  (keymap-set isearch-mode-map "M-~" dan/cmd-isearch-map))
(keymap-global-set "C-x d" #'dired-jump)
(keymap-global-set "M-RET" #'delete-other-windows)
(setq dired-kill-when-opening-new-dired-buffer t)
(with-eval-after-load 'dired
  (keymap-set dired-mode-map "q" (lambda () (interactive) (quit-window t)))
  (keymap-set dired-mode-map "<left>" #'dired-up-directory)
  (keymap-set dired-mode-map "<right>" #'dired-find-file))
