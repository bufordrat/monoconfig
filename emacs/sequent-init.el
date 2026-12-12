;; bitmap font stuff for sequent
(defconst matt-default-font "Bok Montecarlo 12")
(add-to-list 'default-frame-alist (cons 'font matt-default-font))
(set-face-font 'default matt-default-font)

;; font toggling for sequent
(defvar matt-embiggened-yet nil)
(defun embiggen ()
  "set font for Emacs when menu-set-font can't see it"
  (interactive)
  (if matt-embiggened-yet
      (set-face-font 'default matt-default-font)
    (set-face-font 'default "Misc Fixed 20"))
  (setq matt-embiggened-yet (not matt-embiggened-yet)))
(global-set-key (kbd "<f10>") 'embiggen)

;; load pdf tools
(pdf-loader-install)

;; dired icons & doom modeline
(require 'nerd-icons)
(require 'nerd-icons-dired)
(setopt doom-modeline-hud t)
(setopt doom-modeline-window-width-limit 50)

;; meta key
(setopt x-super-keysym 'meta)

;; agda
(with-demoted-errors "%S"
  (load-file (let ((coding-system-for-read 'utf-8))
               (shell-command-to-string "agda-mode locate"))))

;; setopts
(setopt org-file-apps
   '((auto-mode . emacs)
     (directory . emacs)
     ("\\.mm\\'" . default)
     ("\\.x?html?\\'" . "firefox %s")
     ("\\.pdf\\'" . default)))
(setopt shell-file-name "/usr/bin/zsh")
(setopt x-super-keysym 'meta)
(setopt browse-url-secondary-browser-function 'browse-url-firefox)

;; new mail notification
(setq display-time-use-mail-icon nil
      display-time-mail-string "\N{OPEN MAILBOX WITH RAISED FLAG}"
      display-time-mail-directory (expand-file-name ".maildir/local_mail/new"))
(setq message-send-mail-function 'message-send-mail-with-sendmail)

;; xclip
(xclip-mode 1)

;; fire up a dired buffer visiting monoconfig
(dired "~/stuff/github/monoconfig")

;; have shr ignore html's font and color
(use-package shr
  :ensure nil
  :custom
  (shr-use-colors nil)
  (shr-use-fonts nil))

;; mu4e
(use-package mu4e
  :ensure nil
  :commands (mu4e mu4e-update-mail-and-index)
  :custom
  (mu4e-get-mail-command "flock -n /tmp/mbsync-uchicago.lock mbsync uchicago")
  (mu4e-update-interval 300)
  (mu4e-change-filenames-when-moving t)
  (mu4e-drafts-folder "/Drafts")
  (mu4e-sent-folder "/Sent Items")
  (mu4e-refile-folder "/Archive")
  (mu4e-trash-folder "/Deleted Items")
  (mu4e-sent-messages-behavior 'delete)
  (mu4e-view-prefer-plain-text t)
  (mu4e-search-sort-field :date)
  (mu4e-search-threads nil)
  (mu4e-search-results-limit -1)
  (mu4e-read-option-use-builtin nil)
  (mu4e-completing-read-function 'completing-read)
  (mu4e-search-include-related nil))

;; use mu4e's enhancement to message mode
(setq mail-user-agent 'mu4e-user-agent)
