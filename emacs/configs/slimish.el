;;; slimish.el --- Shortcuts to quickly and easily copy code to a repl  -*- lexical-binding: t -*-
;;; Commentary:
;;; Depends on ghostel.
;;; Code:

(require 'ghostel)
(require 'ghostel-compile)

(defconst my/slime-repl-buffer "paste-ghostel")

(defconst my/ghci-buffer "ghci")

(defun my/slime-live-buffer-p (name)
  "Return non-nil when NAME names a live ghostel terminal."
  (let ((buffer (get-buffer name)))
    (and buffer
         (with-current-buffer buffer
           (and (derived-mode-p 'ghostel-mode)
                (process-live-p ghostel--process))))))

(defun my/slime-repl (name)
  "Show a live ghostel buffer NAME, creating it in a right-hand split if needed."
  (unless (my/slime-live-buffer-p name)
    (when (get-buffer name)
      (kill-buffer name))
    (split-window-horizontally)
    (windmove-right)
    (let ((ghostel-buffer-name name))
      (ghostel)))
  (let ((buffer (get-buffer name)))
    (unless (eq (current-buffer) buffer)
      (switch-to-buffer buffer))
    buffer))

(defun send-to-ghostel ()
  "Paste the kill ring into the repl session.
If no repl exists it just runs `ghostel-recompile' instead."
  (if (not (my/slime-live-buffer-p my/slime-repl-buffer))
      (ghostel-recompile)
    (let ((origin (current-buffer)))
      (switch-to-buffer my/slime-repl-buffer)
      (ghostel-yank)
      (ghostel-send-key "return")
      (ghostel-send-key "return")
      (switch-to-buffer origin))))

(defun slime-n ()
  "Copy the current paragraph and send it to the repl."
  (interactive)
  (save-mark-and-excursion
    (copy-paragraph)
    (send-to-ghostel)))

(defun slime-buf ()
  "Copy the whole buffer and send it to the repl."
  (interactive)
  (kill-ring-save (point-min) (point-max))
  (send-to-ghostel))

(defun slime-v ()
  "Copy the current selection and send it to the repl."
  (interactive)
  (kill-ring-save (region-beginning) (region-end))
  (send-to-ghostel))

(defun ghci ()
  "Spawn a ghci terminal in a buffer named ghci.
If currently in haskell-ts-mode, load the current file."
  (interactive)
  (let ((file-name (buffer-file-name))
        (is-haskell (derived-mode-p 'haskell-ts-mode)))
    (unless (my/slime-live-buffer-p my/ghci-buffer)
      (my/slime-repl my/ghci-buffer)
      (ghostel-send-string "ghci -XGHC2021 -XLambdaCase ")
      (when is-haskell
        (ghostel-send-string file-name))
      (ghostel-send-key "return")
      (ghostel-send-key "l" "ctrl"))
    (unless (eq (current-buffer) (get-buffer my/ghci-buffer))
      (switch-to-buffer my/ghci-buffer))
    (evil-force-normal-state)))

(defun python-repl ()
  "Spawn a Python repl and import the current module."
  (interactive)
  (let ((is-python (derived-mode-p 'python-ts-mode)))
    (my/slime-repl my/slime-repl-buffer)
    (ghostel-send-string "python3 ")
    (ghostel-send-key "return")
    (when (and is-python buffer-file-name)
      (ghostel-send-string (concat "from "
                                   (file-name-base buffer-file-name)
                                   " import *")))
    (ghostel-send-key "return")
    (evil-force-normal-state)))

(defun copy-paragraph ()
  "Mark and copy the current paragraph."
  (backward-paragraph)
  (let ((start (point)))
    (forward-paragraph)
    (let ((end (point)))
      (kill-ring-save start end))))

(defun send-to-ghci ()
  "Paste the kill ring into the ghci session wrapped in :{ :}.
If the ghci buffer doesn't exist it runs `ghostel-recompile' instead."
  (if (not (my/slime-live-buffer-p my/ghci-buffer))
      (ghostel-recompile)
    (let ((origin (current-buffer)))
      (switch-to-buffer my/ghci-buffer)
      (ghostel-send-string ":{\n")
      (ghostel-yank)
      (ghostel-send-key "return")
      (ghostel-send-string ":}")
      (ghostel-send-key "return")
      (switch-to-buffer origin))))

(defun hs-slime-n ()
  "Copy the current paragraph and send it to ghci."
  (interactive)
  (save-mark-and-excursion
    (copy-paragraph)
    (send-to-ghci)))

(defun hs-slime-v ()
  "Copy the current selection and send it to ghci."
  (interactive)
  (kill-ring-save (region-beginning) (region-end))
  (send-to-ghci))

(defun kill-ghci ()
  "Kill the ghci terminal buffer, if it exists."
  (interactive)
  (when (get-buffer my/ghci-buffer)
    (kill-buffer my/ghci-buffer)))

(defun hs-reload ()
  "Reload the current file in ghci."
  (interactive)
  (save-mark-and-excursion
    (let ((origin (current-buffer)))
      (switch-to-buffer my/ghci-buffer)
      (ghostel-send-string ":r")
      (ghostel-send-key "return")
      (switch-to-buffer origin))))

(defun hs-run ()
  "Reload the file in ghci and run `main`."
  (interactive)
  (save-mark-and-excursion
    (let ((origin (current-buffer)))
      (switch-to-buffer my/ghci-buffer)
      (ghostel-send-string ":r")
      (ghostel-send-key "return")
      (ghostel-send-string "main")
      (ghostel-send-key "return")
      (switch-to-buffer origin))))

(provide 'slimish)
;;; slimish.el ends here.
