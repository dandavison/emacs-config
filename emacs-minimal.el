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
(blink-cursor-mode -1)
(set-face-background 'fringe (face-background 'default))
(tool-bar-mode -1)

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
