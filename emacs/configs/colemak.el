;;; colemak.el --- My keymap on my colemak keyboard  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:


(defun colemak-keymap ()
  (interactive)

  ;; Emacs stuff
  (global-set-key (kbd "<f11>") 'toggle-frame-fullscreen)
  (global-set-key (kbd "C-M-o") 'evil-force-normal-state)
  (define-key evil-emacs-state-map (kbd "C-M-i") 'evil-force-normal-state)
  (define-key evil-normal-state-map (kbd "C-M-i") 'evil-emacs-state)
  (define-key evil-normal-state-map (kbd "z x") 'execute-extended-command)
  (global-set-key (kbd "C-S-p") 'treemacs)
  (evil-define-key '(normal visual motion) 'global
    (kbd "C-d") (lambda () (interactive) (ghostel '-))
    (kbd "C-+") 'text-scale-increase
    (kbd "C--") 'text-scale-decrease
    (kbd "M-c") 'run-command)
  (evil-define-key 'normal 'global
    (kbd "M-q")   'revert-buffer-quick
    (kbd "SPC m") 'magit
    (kbd "SPC n") 'magit-blame
    (kbd "SPC v") 'hs-toggle-hiding
    (kbd "ö")     'evil-ex
    (kbd "Ö")     'eval-expression
    (kbd "C-n")   'scratch-buffer
    (kbd "SPC l") 'ghostel-recompile
    (kbd "SPC L") 'ghostel-compile
    (kbd "<mouse-8>") 'evil-jump-backward
    (kbd "<mouse-9>") 'evil-jump-forward)

  (evil-define-key 'operator 'global
    (kbd "u") evil-inner-text-objects-map
    (kbd "y") evil-outer-text-objects-map)
  (evil-define-key 'visual 'global
    (kbd "u") evil-inner-text-objects-map
    (kbd "y") evil-outer-text-objects-map)

  (evil-define-key '(normal visual motion) 'global
    (kbd "⊸") 'whitespace-mode
    (kbd "r") 'evil-backward-char
    (kbd "t") 'evil-forward-char
    (kbd "f") 'evil-previous-visual-line
    (kbd "s") 'evil-next-visual-line)

  (evil-define-key '(normal motion) 'global
    (kbd "T") 'evil-forward-word-begin)
  (evil-define-key 'visual 'global
    (kbd "T") 'evil-forward-word-end)
  (evil-define-key '(normal visual motion) 'global
    (kbd "F") 'evil-backward-paragraph
    (kbd "S") 'evil-forward-paragraph
    (kbd "M-f") 'up-five
    (kbd "M-s") 'down-five
    (kbd "R") 'evil-backward-word-begin)

  (evil-define-key '(normal visual motion) 'global
    (kbd "C-f") 'evil-jump-item
    (kbd "C-s") 'evil-jump-paragraph)
  (evil-define-key 'normal 'global
    (kbd "p") 'evil-replace
    (kbd "P") 'evil-enter-replace-state)

  (evil-define-key '(normal visual motion) 'global
    (kbd "n") 'evil-insert
    (kbd "l") 'evil-open-below
    (kbd "L") 'evil-open-above
    (kbd "e") 'evil-yank
    (kbd "i") 'evil-delete)
  (evil-define-key '(normal motion) 'global
    (kbd "o")   'evil-paste-after
    (kbd "M-v") 'evil-visual-block)
  (evil-define-key 'visual 'global
    (kbd "o") 'evil-visual-paste)

  (evil-define-key '(normal motion) 'global
    (kbd "<tab>")         'my/indent-line  ; For gui
    [?\t]                 'my/indent-line) ; For terminal use
  (evil-define-key '(normal motion insert emacs) 'global
    (kbd "<backtab>")     'my/outdent-line
    (kbd "<iso-lefttab>") 'my/outdent-line)
  (evil-define-key 'visual 'global
    (kbd "<tab>")         'my/indent-region
    [?\t]                 'my/indent-region
    (kbd "<backtab>")     'my/outdent-region
    (kbd "<iso-lefttab>") 'my/outdent-region)

  (evil-define-key '(normal visual) 'global
    (kbd "A") 'align-regexp)

  (evil-define-key 'visual 'global
    (kbd "\"") 'wrap-in-quotes
    (kbd "'") 'wrap-in-apostrophes
    (kbd "`") 'wrap-in-ticks
    (kbd "(") 'wrap-in-parentheses
    (kbd "{") 'wrap-in-curlies
    (kbd "[") 'wrap-in-squares
    (kbd "<") 'wrap-in-angles
    (kbd "$") 'wrap-in-dollar)

  (evil-define-key 'visual 'global
    (kbd "SPC u") 'comment-or-uncomment-region)
  (evil-define-key 'normal 'global
    (kbd "SPC u") 'comment-or-uncomment-line)

  ;; Find
  (evil-define-key 'normal 'global
    (kbd "SPC P")   'project-switch-project
    (kbd "SPC p")   'project-find-file
    (kbd "M-p")     'find-file
    (kbd "SPC SPC") 'project-find-regexp)

  ;; Undo and redo
  (evil-define-key '(normal motion insert) 'global
    (kbd "C-q")   'evil-undo
    (kbd "C-S-q") 'evil-redo)

  (evil-define-key '(normal motion) 'global
    (kbd "C-r") 'evil-insert-line
    (kbd "C-t") 'evil-append-line
    (kbd "I")   'evil-delete-line
    (kbd "u")   nil
    (kbd "&")   nil)

  (evil-define-key '(normal motion emacs) 'global
    (kbd "C-p")   'split-window-horizontally
    (kbd "C-w")   'split-window-vertically
    (kbd "C-S-f") 'evil-window-up
    (kbd "C-S-s") 'evil-window-down
    (kbd "C-S-r") 'evil-window-left
    (kbd "C-S-t") 'evil-window-right
    (kbd "M-F")   'evil-window-decrease-height
    (kbd "M-S")   'evil-window-increase-height
    (kbd "M-T")   'evil-window-increase-width
    (kbd "M-R")   'evil-window-decrease-width)
  (evil-define-key 'normal 'global
    (kbd "SPC g") 'transpose-with-treemacs
    (kbd "SPC G") 'my/toggle-left-margin)

  (evil-define-key 'normal 'global
    (kbd "SPC b") 'widen)
  (evil-define-key 'visual 'global
    (kbd "SPC b") 'narrow-to-region)

  (evil-define-key '(normal motion emacs) 'global
    (kbd "C-<tab>")         'next-buffer
    [C-?\t]                 'next-buffer
    (kbd "C-<backtab>")     'previous-buffer
    (kbd "C-<iso-lefttab>") 'previous-buffer)
  (evil-define-key '(normal visual) 'global
    (kbd "SPC TAB")   'get-buffer-list
    (kbd "SPC <tab>") 'get-buffer-list)

  (evil-define-key '(normal motion) 'global
    (kbd "-") 'evil-search-forward
    (kbd "_") 'evil-search-backward
    (kbd "m") 'evil-search-next
    (kbd "M") 'evil-search-prev)

  ;; Completion-buffer
  (define-key minibuffer-local-map (kbd "C-p") #'minibuffer-previous-completion)
  (define-key minibuffer-local-map (kbd "C-n") #'minibuffer-next-completion)
  (define-key completion-in-region-mode-map (kbd "C-p") #'minibuffer-previous-completion)
  (define-key completion-in-region-mode-map (kbd "C-n") #'minibuffer-next-completion)

  (evil-define-key 'normal 'global
    (kbd "SPC q") 'evil-quit
    (kbd "SPC Q") 'evil-save-modified-and-close
    (kbd "SPC w") 'save-buffer
    (kbd "SPC f") 'save-buffer)

  (evil-define-key '(normal motion) evil-command-window-mode-map
    (kbd "C-g") 'evil-quit)

  ;; Default language with lsp-mode bindings
  (defmacro lang-with-lsp (map)
    `(progn (evil-define-key 'visual ,map
              (kbd "SPC o") 'indent-region
              (kbd "SPC O") 'lsp-format-region)
            (evil-define-key 'normal ,map
              (kbd "SPC o") 'indent-according-to-mode
              (kbd "SPC O") 'lsp-format-buffer)
            (evil-define-key '(normal visual) ,map
              (kbd "SPC e")   'lsp-ui-doc-glance
              (kbd "SPC E")   'lsp-describe-thing-at-point
              (kbd "SPC i")   'xref-find-definitions
              (kbd "SPC I")   'lsp-goto-type-definition
              (kbd "SPC n")   'lsp-execute-code-action
              (kbd "SPC t")   'lsp-inlay-hints-mode
              (kbd "SPC v")   'gud-break
              (kbd "SPC y")   'lsp-treemacs-errors-list
              (kbd "SPC Y")   'lsp-treemacs-errors-list--refresh
              (kbd "<f2>")    'lsp-rename
              (kbd "<f5>")    'dap-debug
              (kbd "SPC M-n") 'flycheck-next-error
              (kbd "SPC M-p") 'flycheck-previous-error)))

  (lang-with-lsp js-mode-map)
  (lang-with-lsp js-ts-mode-map)
  (lang-with-lsp html-ts-mode-map)
  (lang-with-lsp css-ts-mode-map)
  (lang-with-lsp json-ts-mode-map)
  (lang-with-lsp typescript-mode-map)
  (lang-with-lsp typescript-ts-mode-map)
  (lang-with-lsp pest-mode-map)
  (lang-with-lsp csharp-ts-mode-map)
  (lang-with-lsp nix-ts-mode-map)
  (lang-with-lsp futhark-mode-map)
  (lang-with-lsp c-mode-map)
  (lang-with-lsp c++-mode-map)
  (lang-with-lsp c-ts-mode-map)
  (lang-with-lsp c++-ts-mode-map)
  (lang-with-lsp java-ts-mode-map)
  (lang-with-lsp kotlin-mode-map)
  (lang-with-lsp tuareg-mode-map)
  (lang-with-lsp haskell-mode-map)
  (lang-with-lsp haskell-ts-mode-map)
  (lang-with-lsp rustic-mode-map)
  (lang-with-lsp rust-ts-mode-map)
  (lang-with-lsp erlang-mode-map)
  (lang-with-lsp python-ts-mode-map)
  (lang-with-lsp dafny-mode-map)
  (lang-with-lsp glsl-mode-map)
  (lang-with-lsp bash-ts-mode-map)
  (lang-with-lsp sh-mode-map)
  (lang-with-lsp roc-ts-mode-map)
  (lang-with-lsp swift-ts-mode-map)
  (lang-with-lsp go-ts-mode-map)
  (lang-with-lsp typst-ts-mode-map)
  (lang-with-lsp lua-ts-mode-map)
  (lang-with-lsp elixir-ts-mode-map)
  (lang-with-lsp prolog-mode-map)

  (evil-define-key 'normal markdown-mode-map
    (kbd "SPC n") 'ispell-word
    (kbd "SPC N") 'ispell
    (kbd "SPC o") (kbd "vypgq"))
  (evil-define-key 'visual markdown-mode-map
    (kbd "SPC n") 'ispell-region
    (kbd "SPC o") (kbd "gq"))
  (evil-define-key 'normal latex-mode-map
    (kbd "SPC n") 'ispell-word
    (kbd "SPC N") 'ispell
    (kbd "SPC o") (kbd "vypgq"))
  (evil-define-key 'visual latex-mode-map
    (kbd "SPC n") 'ispell-region
    (kbd "SPC o") (kbd "gq"))
  (evil-define-key 'normal typst-ts-mode-map
    (kbd "SPC n") 'ispell-word
    (kbd "SPC N") 'ispell
    (kbd "SPC o") (kbd "vypgq"))
  (evil-define-key 'visual typst-ts-mode-map
    (kbd "SPC n") 'ispell-region
    (kbd "SPC o") (kbd "gq"))

  (evil-define-key 'visual haskell-mode-map
    (kbd "SPC l") 'hs-slime-v)
  (evil-define-key 'normal haskell-mode-map
    (kbd "SPC t") 'lsp-lens-mode
    (kbd "SPC l") 'hs-slime-n
    (kbd "<f5>")  'ghci)
  (evil-define-key 'visual haskell-ts-mode-map
    (kbd "SPC l") 'hs-slime-v)
  (evil-define-key 'normal haskell-ts-mode-map
    (kbd "SPC t") 'lsp-lens-mode
    (kbd "SPC l") 'hs-slime-n
    (kbd "<f5>")  'ghci)

  (evil-define-key 'normal rust-ts-mode-map
    (kbd "SPC U") 'my/toggle-debug)

  (evil-define-key 'visual python-ts-mode-map
    (kbd "SPC l") 'slime-v)
  (evil-define-key 'normal python-ts-mode-map
    (kbd "SPC l") 'slime-n
    (kbd "<f5>")  'python-repl)

  (evil-define-key 'normal idris-mode-map
    (kbd "SPC o") 'indent-according-to-mode
    (kbd "SPC O") 'save-and-stylish-hindent-buffer)
  (evil-define-key 'visual idris-mode-map
    (kbd "SPC o") 'indent-region
    (kbd "SPC O") 'save-and-stylish-hindent-buffer)
  (evil-define-key '(normal visual) idris-mode-map
    (kbd "SPC l")   'idris-load-file
    (kbd "SPC e")   'idris-type-at-point
    (kbd "SPC i")   'idris-goto-location
    (kbd "SPC n r") 'idris-refine
    (kbd "SPC n p") 'idris-proof-search
    (kbd "SPC n t") 'idris-type-search
    (kbd "SPC n c") 'idris-case-dwim
    (kbd "SPC n l") 'idris-make-lemma
    (kbd "SPC n m") 'idris-add-missing
    (kbd "SPC n g") 'idris-generate-def
    (kbd "SPC h")   'toggle-hole
    (kbd "SPC M-n") 'idris-next-error
    (kbd "SPC M-p") 'idris-previous-error)

  (evil-define-key '(normal motion insert emacs) agda2-mode-map
    (kbd "<backtab>")       'my/outdent-line
    (kbd "<iso-lefttab>")   'my/outdent-line
    (kbd "S-<iso-lefttab>") 'my/outdent-line)
  (evil-define-key 'visual agda2-mode-map
    (kbd "<backtab>")       'my/outdent-region
    (kbd "<iso-lefttab>")   'my/outdent-region
    (kbd "S-<iso-lefttab>") 'my/outdent-region)
  (evil-define-key 'normal agda2-mode-map
    (kbd "SPC o") 'indent-according-to-mode)
  (evil-define-key 'visual agda2-mode-map
    (kbd "SPC o") 'indent-region)
  (evil-define-key '(normal visual) agda2-mode-map
    (kbd "SPC l")   'agda2-load
    (kbd "SPC L")   'agda2-compile
    (kbd "SPC e")   'agda2-infer-type-maybe-toplevel
    (kbd "SPC i")   'agda2-goto-definition-keyboard
    (kbd "SPC n r") 'agda2-refine
    (kbd "SPC n s") 'agda2-solve-maybe-all
    (kbd "SPC n a") 'agda2-mimer-maybe-all
    (kbd "SPC n c") 'agda2-make-case
    (kbd "SPC n e") 'agda2-compute-normalised-maybe-toplevel
    (kbd "SPC n g") 'agda2-give
    (kbd "SPC n ,") 'agda2-goal-and-context
    (kbd "SPC M-n") 'agda2-next-goal
    (kbd "SPC M-p") 'agda2-previous-goal)

  (evil-define-key 'normal rustic-mode-map
    (kbd "SPC O") 'rustic-format-buffer)
  (evil-define-key 'visual rustic-mode-map
    (kbd "SPC O") 'rustic-format-buffer)
  (evil-define-key '(normal visual) rustic-mode-map
    (kbd "SPC l")  'rustic-cargo-run
    (kbd "<f4>")   'rustic-popup
    (kbd "<f5>")   'rust-compile-and-dap
    (kbd "C-<f5>") 'rustic-cargo-build
    (kbd "M-<f5>") 'rustic-cargo-test)

  (evil-define-key 'normal conf-toml-mode-map
    (kbd "<f5>")   'rust-compile-and-dap
    (kbd "C-<f5>") 'rustic-cargo-build
    (kbd "M-<f5>") 'rustic-cargo-test)

  (evil-define-key 'normal emacs-lisp-mode-map
    (kbd "SPC o") 'indent-according-to-mode
    (kbd "SPC l") 'eval-buffer)
  (evil-define-key 'visual emacs-lisp-mode-map
    (kbd "SPC o") 'indent-region
    (kbd "SPC l") 'eval-region)

  (evil-define-key '(normal visual) lisp-mode-shared-map
    (kbd "SPC e") 'describe-symbol
    (kbd "SPC i") 'xref-goto-xref
    (kbd "SPC t") 'paredit-forward-slurp-sexp
    (kbd "SPC T") 'paredit-forward-barf-sexp
    (kbd "SPC a") 'paredit-backward-slurp-sexp
    (kbd "SPC A") 'paredit-backward-barf-sexp)

  (evil-define-key 'normal scheme-mode-map
    (kbd "SPC o") 'indent-according-to-mode
    (kbd "SPC l") 'slime-n
    (kbd "SPC L") 'slime-buf)
  (evil-define-key 'visual scheme-mode-map
    (kbd "SPC o") 'indent-region
    (kbd "SPC l") 'slime-v)

  (evil-define-key 'normal bash-ts-mode-map
    (kbd "SPC l") (lambda () (interactive)
                    (save-buffer)
                    (shell-command (concat "bash" (buffer-file-name)))
                    (revert-buffer t t t)))
  (evil-define-key 'visual bash-ts-mode-map
    (kbd "SPC l") (lambda () (interactive)
                    (shell-command (string-trim (buffer-substring (region-beginning) (region-end))))))
  (evil-define-key 'normal sh-mode-map
    (kbd "SPC l") (lambda () (interactive)
                    (save-buffer)
                    (shell-command (concat "bash" (buffer-file-name)))
                    (revert-buffer t t t)))
  (evil-define-key 'visual sh-mode-map
    (kbd "SPC l") (lambda () (interactive)
                    (shell-command (string-trim (buffer-substring (region-beginning) (region-end))))))

  (evil-define-key 'normal makefile-gmake-mode-map
    (kbd "SPC o") 'indent-according-to-mode)
  (evil-define-key 'visual makefile-gmake-mode-map
    (kbd "SPC o") 'indent-region)

  (evil-define-key 'normal c-mode-map
    (kbd "SPC O") 'save-and-clang-format-buffer
    (kbd "<f5>")  'gdb)
  (evil-define-key 'normal c++-mode-map
    (kbd "SPC O") 'save-and-clang-format-buffer
    (kbd "<f5>")  'gdb)
  (evil-define-key 'normal c-ts-mode-map
    (kbd "SPC O") 'save-and-clang-format-buffer
    (kbd "<f5>")  'gdb)
  (evil-define-key 'normal c++-ts-mode-map
    (kbd "SPC O") 'save-and-clang-format-buffer
    (kbd "<f5>")  'gdb)
  (evil-define-key 'normal ispc-ts-mode-map
    (kbd "SPC O") 'save-and-clang-format-buffer)

  (evil-define-key 'visual cpp2-mode-map
    (kbd "SPC o")  'indent-region)
  (evil-define-key 'normal cpp2-mode-map
    (kbd "SPC o")  'indent-according-to-mode
    (kbd "SPC O")  'my/indent-buffer)
  (evil-define-key '(normal visual) cpp2-mode-map
    (kbd "SPC v")  'gud-break)

  (evil-define-key 'normal nix-ts-mode-map
    (kbd "SPC O")  'my/indent-buffer)

  (evil-define-key 'normal java-ts-mode-map
    (kbd "SPC O") 'save-and-clang-format-buffer
    (kbd "<f5>")  'jdb)

  (evil-define-key 'normal kotlin-mode-map
    (kbd "SPC O") 'save-and-clang-format-buffer
    (kbd "<f5>")  'jdb)

  (evil-define-key 'normal js-mode-map
    (kbd "SPC O") 'save-and-clang-format-buffer)

  (evil-define-key 'normal tuareg-mode-map
    (kbd "SPC O") 'ocamlformat)

  (evil-define-key 'normal swift-ts-mode-map
    (kbd "SPC O") 'save-and-swift-format-buffer)

  (evil-define-key '(insert replace) dyalog-mode-map
    (kbd "C-r")   apl-keymap)

  (evil-define-key 'normal gud-mode-map
    (kbd "SPC t") 'gud-step
    (kbd "n")     'gud-step
    (kbd "SPC s") 'gud-next
    (kbd "e")     'gud-next
    (kbd "SPC r") 'gud-stepi
    (kbd "i")     'gud-stepi
    (kbd "SPC p") 'gud-cont
    (kbd "SPC f") 'gud-finish
    (kbd "SPC w") 'gdb-many-windows
    (kbd "SPC q") (lambda ()
                    (interactive)
                    (gdb-many-windows -1)
                    (evil-quit)))

  (evil-define-key 'insert ghostel-mode-map
    (kbd "C-V")      'ghostel-yank
    (kbd "<delete>") 'ghostel-send-delete
    (kbd "C-g")      'ghostel--self-insert
    (kbd "C-a")      'ghostel--self-insert
    (kbd "C-d")      'ghostel--self-insert
    [?\t]            'ghostel--send-event
    (kbd "<tab>")    'ghostel--send-event)
  (evil-define-key '(normal emacs) ghostel-mode-map
    (kbd "SPC r") (lambda () (interactive) (ghostel-send-string "direnv reload\n"))
    (kbd "C-S-F") 'windmove-up
    (kbd "C-S-S") 'windmove-down
    (kbd "C-S-R") 'windmove-left
    (kbd "C-S-T") 'windmove-right
    (kbd "C-S-V") 'ghostel-yank
    (kbd "C-v")   'ghostel-yank)
  ;; (evil-define-key 'normal vterm-mode-map
  ;;   (kbd "SPC l") 'vt-reload)

  (evil-define-key 'motion compilation-mode-map
    (kbd "SPC m") 'magit
    (kbd "SPC v") 'hs-toggle-hiding
    (kbd "ö")     'evil-ex
    (kbd "Ö")     'eval-expression
    (kbd "SPC c") 'kill-compilation)
  (evil-define-key 'visual compilation-mode-map
    (kbd "SPC l") 'enable-ansi-in-shell-output)

  (evil-define-key 'normal treemacs-mode-map
    (kbd "SPC")      'treemacs-TAB-action
    (kbd "C-<tab>")  'treemacs-switch-workspace
    (kbd "x")        'treemacs-delete-file
    (kbd "<delete>") 'treemacs-delete-file
    (kbd "r")        nil
    (kbd "t")        nil
    (kbd "q")        'evil-quit)

  (evil-define-key '(normal emacs motion) Buffer-menu-mode-map
    (kbd "<return>") 'Buffer-menu-this-window
    (kbd "C-n") 'nuke-all-buffers)

  (evil-define-key 'normal pdf-view-mode-map
    (kbd "SPC g") 'pdf-view-goto-page
    (kbd "SPC G") 'pdf-view-goto-label
    (kbd "f")     'pdf-view-previous-page-command
    (kbd "r")     'pdf-view-previous-page-command
    (kbd "s")     'pdf-view-next-page-command
    (kbd "t")     'pdf-view-next-page-command)

  (evil-define-key '(normal visual) 'global
    (kbd "SPC j") 'agent-shell
    (kbd "SPC J") 'agent-shell-new-shell)
  (evil-define-key 'normal agent-shell-mode-map
    (kbd "<tab>") 'agent-shell-cycle-session-mode
    (kbd "SPC n") 'agent-shell-set-session-model
    (kbd "SPC N") 'agent-shell-set-session-thought-level
    (kbd "SPC c") 'agent-shell-interrupt)

  (evil-define-key 'normal forge-issue-mode-map
    (kbd "n")     'forge-create-post
    (kbd "F")     'forge-pull-this-topic
    (kbd "<tab>") 'magit-section-toggle
    (kbd "q")     'magit-mode-bury-buffer))

(provide 'colemak)
;;; colemak.el ends here
