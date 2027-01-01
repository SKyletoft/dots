;;; setup.el --- Stuff that used to live in init.el before I decided to make that just imports  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

;; Functions

(defun my/layout ()
  "Return $LAYOUT if set, otherwise `system-name'.
Lets you load another machine's config with e.g. LAYOUT=medusa emacs."
  (let ((layout (getenv "LAYOUT")))
    (if (and layout (not (string-empty-p layout))) layout (system-name))))

(defun scale-for-medea (value)
  "Scale VALUE by 2 on hosts other than medusa."
  (if (string-equal (my/layout) "medusa") value (* 2 value)))

(defun my/nuke-all-buffers ()
  "Kill all buffers, then restore a single window."
  (interactive)
  (mapc #'kill-buffer (buffer-list))
  (delete-other-windows))

(defun my/show-trailing-whitespace ()
  "Highlight trailing whitespace in editable code buffers only.
Skips `special-mode' (magit, dired, help, ...) and
`compilation-mode' (including `ghostel-compile-view-mode')."
  (unless (derived-mode-p 'special-mode 'compilation-mode)
    (setq-local show-trailing-whitespace t)))
(add-hook 'prog-mode-hook #'my/show-trailing-whitespace)

(defun my/flyspell-prog-mode ()
  "Enable `flyspell-prog-mode' except in non-editable buffers."
  (unless (derived-mode-p 'special-mode 'compilation-mode)
    (flyspell-prog-mode)))

;; Variables

(setq frame-resize-pixelwise t
      ring-bell-function 'ignore
      use-dialog-box nil
      scroll-margin 1
      scroll-step 1
      scroll-conservatively 10000
      scroll-preserve-screen-position 1
      mouse-wheel-scroll-amount '(1 ((shift) . 2))
      mouse-wheel-progressive-speed nil
      mouse-wheel-follow-mouse t
      initial-scratch-message ""
      auth-sources '("~/.authinfo")
      xref-search-program 'ripgrep
      global-auto-revert-non-file-buffers t
      safe-local-variable-values '((compile-command . t)))
(xterm-mouse-mode 1)
(add-hook 'prog-mode-hook 'auto-revert-mode)
(put 'downcase-region 'disabled nil)
; (add-to-list 'warning-suppress-log-types '(defvaralias))
; (add-to-list 'warning-suppress-types '(defvaralias))

(defalias 'yes-or-no-p 'y-or-n-p)

;; Load packages

(use-package buffer-terminator
  :ensure t
  :custom
  (buffer-terminator-verbose nil)
  (buffer-terminator-inactivity-timeout (* 30 60)) ; 30 minutes
  (buffer-terminator-interval (* 10 60)) ; 10 minutes
  :config
  (buffer-terminator-mode 1))

(use-package editorconfig)
(editorconfig-mode 1)

(use-package doom-modeline
  :custom
  (doom-modeline-height (scale-for-medea 27))
  (doom-modeline-position-line-format '("%l:%c")))

(use-package direnv
  :config
  (setq direnv-always-show-summary t)
  (direnv-mode))

(use-package yasnippet-snippets
  :defer 2)
(use-package yasnippet
  :defer 1
  :config
  (yas-global-mode 1))
(add-hook 'snippet-mode-hook (lambda () (remove-hook before-save-hook whitespace-cleanup t)))

(use-package ivy)
(ivy-mode)

(use-package ivy-posframe
  :custom
  (ivy-posframe-parameters
   '((left-fringe . 8)
     (right-fringe . 8))))
(ivy-posframe-mode 1)

(use-package corfu
  :ensure t
  :custom
  (corfu-auto t)
  (corfu-auto-prefix 1)
  (corfu-cycle t)
  :bind (:map corfu-map
              ("C-n" . corfu-next)
              ("C-p" . corfu-previous)
              ("<escape>" . corfu-quit)
              ("<return>" . corfu-insert)
              ("M-d" . corfu-show-documentation)
              ("M-l" . corfu-show-location))
  :init
  (global-corfu-mode))

(use-package whitespace
  :hook (before-save . whitespace-cleanup))

(use-package which-key
  :config
  (setq which-key-idle-delay 0.5))
(which-key-mode)

(use-package diff-hl)
(global-diff-hl-mode 1)
(diff-hl-flydiff-mode 1)

(use-package ghostel)
(use-package ghostel-compile)

(use-package tramp
  :config
  (setq tramp-remote-path (append tramp-remote-path
                                  '(tramp-own-remote-path))))

(use-package magit
  :config
  ; Restore old magit behaviour
  (with-eval-after-load 'magit-pull
    (transient-replace-suffix 'magit-pull "-r"
      '("-r" "Rebase local commits" "--rebase"))))
(use-package forge
  :after magit evil
  :hook
  (forge-pullreq-mode . (lambda () (evil-emacs-state))))

;; GDB/GUD-GDB
(setq gdb-debuginfod-enable-setting nil)

(use-package ispell
  :config
  (require 'dictionary-path)
  (setq ispell-dictionary "en_GB"))

(use-package flyspell
  :hook ((text-mode . flyspell-mode)
         (prog-mode . my/flyspell-prog-mode)))

(use-package indent-bars
  :config
  (setq indent-bars-treesit-support t))

(provide 'setup)
;;; setup.el ends here.
