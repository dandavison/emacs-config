;; -*- lexical-binding: t -*-

;; Conveniences / Annoyances
(fset 'yes-or-no-p 'y-or-n-p)
(setq
 make-backup-files nil
 create-lockfiles nil
 ring-bell-function (lambda nil nil)
 save-silently t
 vc-follow-symlinks t
 mac-command-modifier 'super
 mac-option-modifier 'meta)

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

;; Terminal
;; Terminal emacs ignores the mouse unless it asks the terminal for mouse events.
(xterm-mouse-mode 1)
;; Alacritty sends Cmd-S as ESC ~ s (see dotfiles/alacritty/alacritty.toml).
;; Emacs only decodes that sequence if ESC ~ is not itself bound, so M-~
;; (not-modified) is unbound. Other Cmd keys arrive as ESC ~ <key>: emacs beeps
;; and inserts <key>.
(global-unset-key (kbd "M-~"))
(define-key input-decode-map "\e~s" [?\s-s])
(global-set-key [?\s-s] #'save-buffer)

;; Protobuf
;; protobuf-ts-mode.el (MELPA, 2023) and the tree-sitter-proto grammar are
;; installed by hand into ~/.emacs.d; nothing in this repo installs them.
;; Loaded on first visit to a .proto file.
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
