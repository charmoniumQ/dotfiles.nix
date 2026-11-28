;;; ...  -*- lexical-binding: t -*-
;;; init.el --- Summary:
;;; Commentary:

;;; Code:

; https://github.com/doomemacs/doomemacs/blob/master/docs/modules.org
; https://docs.doomemacs.org/latest/#/modules
(doom!
 :checkers
 (syntax +childframe)
 (spell +aspell)
 grammar

 :completion
 (company +childframe)
 (helm +fuzzy +childframe +icons)
 ;(ivy +childframe +fuzzy +icons +prescient)

 :editor
 fold
 ;;(format +onsave)
 ;; TODO: Nix doom doesn't like parinfer
 parinfer
 snippets
 word-wrap

 :emacs
 (dired +icons)
 electric
 ibuffer
 tramp
 undo
 vc

 :lang
 (cc +lsp +tree-sitter)
 (clojure +lsp +tree-sitter)
 data
 (emacs-lisp +tree-sitter)
 ;ess
 ;(haskell +lsp)
 (json +lsp +tree-sitter)
 (java +lsp +tree-sitter)
 (javascript +lsp +tree-sitter)
 (latex +latexmk +cdlatex +fold +lsp +tree-sitter)
 (markdown +grip +tree-sitter)
 (nix +tree-sitter)
 (org -noter +pretty)
 (plantuml +tree-sitter)
 (python +lsp +poetry -pyenv +tree-sitter)
 ;(racket +lsp)
 (rust +lsp +tree-sitter)
 (rest)
 (sh +lsp +tree-sitter)
 (yaml +lsp +tree-sitter)
 (web +tree-sitter)
 (yaml +tree-sitter)

 :os
 tty

 :term
 vterm

 :tools
 tree-sitter
 direnv
 (docker +lsp
  editorconfig)
 ; TODO[use]: figure out how to use ein
 ein
 (eval +overlay)
 ; https://www.reddit.com/r/emacs/comments/tqi0zc/lspmode_vs_eglot/
 ; TODO[use]: figure out how to use python LSP in nix devshells
 (lsp +eglot)
 (magit +forge)
 ; TODO: learn how to use magit +forge https://magit.vc/manual/forge.html#Getting-Started
 make
 pdf
 ; TODO[use]: Figure out how to use Taskrunner for Just
 ; Do I need to contribute my helm-compile-nix-target?
 taskrunner
 ; TODO[use]: Figure out how to use ssh-deploy
 upload

 :ui
 doom
 dashboard
 (emoji +unicode +github)
 hl-todo
 indent-guides
 ; TODO[use]: Figure out why True/False/str ligatures don't work for me
 (ligatures +fira +extra)
 modeline
 nav-flash
 ;neotree
 ophints
 (popup +all +defaults)
 ;tabs
 ;treemacs
 unicode
 vc-gutter
 (window-select +switch-window)
 ;workspaces
 ;zen
 vi-tilde-fringe

 :config
 (default +bindings +smartparens))


(provide 'init)
;;; init.el ends here
;; Local Variables:
;; byte-compile-warnings: (not free-vars unresolved)
;; End:
