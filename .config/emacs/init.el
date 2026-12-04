;; -*- lexical-binding: t; -*-

;; Set up package.el to work with MELPA
(require 'package)
(add-to-list 'package-archives
             '("melpa" . "https://melpa.org/packages/"))
(package-initialize)
;; We only run (package-refresh-contents) on first install each time
;; https://github.com/xxks-kkk/.emacs.d/commit/bf07269fe82a7e23896a330a9799cb1bb7543d53
(defun my-package-install-refresh-contents (&rest args)
 (package-refresh-contents)
 (advice-remove 'package-install 'my-package-install-refresh-contents))
(advice-add 'package-install :before 'my-package-install-refresh-contents)

;; Disable editing of init.el
(use-package emacs
  :config
  (load custom-file 'noerror)
  :custom
  (disabled-command-function nil)
  (custom-file "~/.emacs.d/emacs-custom.el")
  )

;; Fix lag on PGTK backend (until fixed?)
(use-package emacs
  :config
  (when (display-graphic-p)
    (when (boundp 'pgtk-wait-for-event-timeout)
      (setq pgtk-wait-for-event-timeout 0.001
            pgtk-use-im-context nil)))
)

;; Get paths from shell
(use-package exec-path-from-shell
  :ensure t
  :config
  ;; Preserve Nix profile paths in Emacs
  (when (memq window-system '(x pgtk wayland ns mac))
    (exec-path-from-shell-initialize)))

;; general
(use-package general
  :ensure t
  :config
  (defconst my-leader "<SPC>")
  (general-create-definer my-leader-def
    :prefix my-leader)

  (general-auto-unbind-keys)
  (general-evil-setup)

  ;; "kj" leaves insert state
  (general-imap "k"
                (general-key-dispatch 'self-insert-command
                  :name my-kj-self-insert-command
                  :timeout 0.10
                  "j" 'evil-normal-state))
  )

;; Startup
(use-package emacs
  :custom
  ;; Reduce *Message* noise at startup. An empty scratch buffer (or the
  ;; dashboard) is more than enough, and faster to display.
  (inhibit-startup-screen t)
  (initial-buffer-choice t)
  (inhibit-startup-buffer-menu t)

  ;; Shave seconds off startup time by starting the scratch buffer in
  ;; `fundamental-mode'
  (initial-major-mode 'fundamental-mode)
  (initial-scratch-message nil)
  )

;; GUI
(use-package emacs
  :general
  ;; Commands
  (my-leader-def
   :states '(normal visual)
   :keymaps 'override
   "<SPC>" #'execute-extended-command)
  (my-leader-def
   :states 'normal
   :keymaps 'override
    ;; Search
    "s"  '("search" . (keymap))
    "sc" #'evil-ex-nohighlight
    ;; View
    "t"  '("toggle" . (keymap))
    "tw" #'whitespace-mode
    ;; Cleanup
    "xdw" #'whitespace-cleanup
    ;; Files
    "f"  '("file" . (keymap))
    "ff" #'find-file
    "fr" #'recentf
    "b"  '("buffer" . (keymap))
    "bb" #'switch-to-buffer
    "bd" #'evil-delete-buffer
    "bs" #'scratch-buffer
    ;; Help
    "h"  '("help" . (keymap))
    "hdk" #'describe-key
    "hdf" #'describe-function
    "hdv" #'describe-variable
    "hdm" #'describe-mode
    ;; Applications
    "g"  '("version-control" . (keymap))
    "gs" #'magit
    "a"  '("applications" . (keymap))
    "e"  '("email" . (keymap))
    "aem" #'mu4e
    "ar"  '("readers" . (keymap))
    "are" #'elfeed
    ;; Orgroam
    "ao"  '("org-roam" . (keymap))
    "aorl" #'org-roam-buffer-toggle
    "aorf" #'org-roam-node-find
    "aorg" #'org-roam-graph
    "aori" #'org-roam-node-insert
    "aorc" #'org-roam-capture
    "aort" #'org-roam-tag-add
    "aorj" #'org-roam-dailies-capture-today
    ;; Insert
    "i"  '("insert" . (keymap))
    ;; Restart
    "q"  '("quit-restart" . (keymap))
    "qr" #'restart-emacs
    ;; Check parentheses
    "j"  '("jump" . (keymap))
    "j(" #'check-parens
    ;; Mode
    "m"  '("mode" . (keymap))
  )
  ;; Search
  :config
  ;; Dabbrev
  (require 'dabbrev)
  ;; Original size
  ;; Hide menu and scrollbar
  (menu-bar-mode -1)
  (scroll-bar-mode -1)
  (tool-bar-mode -1)

  ;; Show line numbers
  (global-display-line-numbers-mode 1)

  ;; Mode line
  (column-number-mode 1)
  (size-indication-mode 1)

  ;; Highlight current line
  (global-hl-line-mode 1)

  ;; Don't blink the cursor
  (blink-cursor-mode -1)

  ;; Enable smart parentheses
  (electric-pair-mode 1)

  ;; Enable which-key
  (which-key-mode 1)

  ;; Allow for recursive minibuffers
  (setq enable-recursive-minibuffers t)
  (minibuffer-depth-indicate-mode 1)

  ;; Ask for y/n instead of yes/no
  (fset 'yes-or-no-p 'y-or-n-p)

  ;; Font
  (add-to-list 'default-frame-alist
               '(font . "Iosevka Term Slab Compressed-11:weight=light:width=normal"))

  ;; Automatically revert buffers.
  (global-auto-revert-mode 1)
  :custom
  (frame-resize-pixelwise t "Original size in pixels.")
  (dabbrev-upcase-means-case-search t "Case sensitive completion.")
  (dabbrev-case-replace nil "Keep candidates' original case (cape-dabbrev/M-/).")
  (dabbrev-case-distinction nil "Offer every case variant (LaTeX and latex).")
  :custom
  ;; Pixel scroll mode
  (pixel-scroll-mode t)

  ;; Any size resizing, not just character
  (frame-resize-pixelwise t)
  (window-resize-pixelwise t)

  ;; Don't change frame size when resizing things
  (frame-inhibit-implied-resize t)

  ;; Try to fit mode line by reducing spaces
  (mode-line-compact 'long)
  )

;; Packages
(use-package emacs
  :custom
  ;; Autosuggest updates
  (package-autosuggest-mode t)
  )

;; Scratch options
(use-package emacs
  :custom
  (initial-scratch-message nil "No message in buffer.")
  )

;; Messaging
(use-package emacs
  :custom
  (native-comp-async-report-warnings-errors 'silent)
  )

;; Recent files
(use-package recentf
  :ensure t
  :init
  (setopt recentf-save-file (expand-file-name "~/.emacs.d/.cache/recentf"))
  (setopt recentf-max-saved-items 10000)
  (setopt recentf-max-menu-items 5000)

  (recentf-mode 1)
  :custom
  (remote-file-name-access-timeout 5 "Give up after 5 seconds checking for remote")

  ;; Cleanup the recent files list and synchronize it every 60 seconds.
  (recentf-auto-cleanup 60)

  ;; Save every five minutes
  (run-at-time "5 min" 300 'recentf-save-list)

  ;; Enables Emacs to remember the last location within a file upon reopening.
  (save-place-file (expand-file-name "saveplace" user-emacs-directory))
  (save-place-limit 600)
  )

;; Recent files syncing so no overwriting
(use-package sync-recentf
  :ensure t
  )

;; Backups
(use-package emacs
  :config
  (defun force-backup-of-buffer ()
  ;; Make a special "per session" backup at the first save of each
  ;; emacs session.
  (when (not buffer-backed-up)
    ;; Override the default parameters for per-session backups.
    (let ((backup-directory-alist '(("" . "~/.backup/per-session")))
    (kept-new-versions 3))
      (backup-buffer)))
  ;; Make a "per save" backup on each save.  The first save results in
  ;; both a per-session and a per-save backup, to keep the numbering
  ;; of per-save backups consistent.
  (let ((buffer-backed-up nil))
    (backup-buffer)))

  (add-hook 'before-save-hook  'force-backup-of-buffer)
  :custom
  ;; Backups
  (make-backup-files t "Make backup files.")
  (version-control t "Use version numbers for backups.")
  (kept-new-versions 10 "Number of newest versions to keep.")
  (kept-old-versions 0 "Number of oldest versions to keep.")
  (delete-old-versions t "Don't ask to delete excess backup versions.")
  (backup-by-copying t "Copy all files, don't rename them.")
  (vc-make-backup-files t "Make backup files for vc.")
  ;; Default and per-save backups go here:
  (backup-directory-alist '(("" . "~/.backup/per-save")) "Where to save backups.")
  (auto-save-no-message t "No auto save message.")
  )

;; Repeats
(use-package emacs
  :config
  ;; Enable repeat mode for repeated execution
  (repeat-mode 1)
  )

;; Windows
(use-package emacs
  :custom
  ;; Prefer splitting to the right unless there is too little room.
  (split-width-threshold 79)
  (split-height-threshold nil)
  )

;; Warnings
;; (use-package emacs
;;   :custom
;;   ;; Hide warnings when ready
;;   ; (warning-minimum-level :emergency "Warning level")
;;   )

;; Tabs
(use-package emacs
  :config
  ;; Conflicts with tab-always-indent
  ;; (define-key global-map (kbd "TAB") 'tab-to-tab-stop)
  :custom
  ;; Tab and indent width. Use spaces instead of tabs.
  (indent-tabs-mode nil "No tabs.")
  (tab-width 2 "Tab width 2.")
  (standard-indent 2 "Indents at 2.")
  (evil-shift-width 2 "Tab widths at 2 in evil.")
  (tab-stop-list (number-sequence 2 120 2) "Tab widths at 2.")
  (tab-always-indent 'complete)
  (python-indent-offset 2)
  )

;; Authentication
(use-package emacs
  :custom
  ;; Change auth order.
  (auth-sources '("~/.authinfo.gpg" "~/.authinfo" "~/.netrc") "Order for auth files."))

;; Load evil
(use-package evil
  :ensure t ;; install the evil package if not installed
  :init ;; tweak evil's configuration before loading it
  ;; j and k respect visual vs physical lines
  (setopt evil-respect-visual-line-mode t)
  (global-visual-line-mode 1)
  :config ;; tweak evil after loading it
  (evil-mode 1)

  ;;;; Evil keys
  ;; (evil-set-leader 'normal (kbd "<SPC>"))  ;; sets the leader
  :custom
  ;; Required before evil and evil-collection
  (evil-want-keybinding nil "Required before evil.")
  (evil-want-integration t "Required before evil.")
  (evil-search-module 'evil-search "Use evil search.")
  (evil-ex-complete-emacs-commands nil "Ex evil.")
  (evil-vsplit-window-right t "Where to split window right.")
  (evil-split-window-below t "Where to split window below.")
  (evil-shift-round nil "How shift works in evil.")
  (evil-want-C-u-scroll t "Scrolling in evil.")
  (evil-undo-system 'undo-fu "Evil's undo system.")
  (sentence-end-double-space nil "No double space at end of sentence.")

  )

(use-package evil-surround
  :ensure t
  :after evil
  :config
  (global-evil-surround-mode 1))

(use-package evil-collection
  :ensure t
  :after evil
  :config
  (evil-collection-init)
  :custom
  ;; Required before evil and evil-collection
  (evil-want-keybinding nil "Required before evil-collection.")
  (evil-want-integration t "Required before evil-collection.")
  (evil-collection-binding-overrides
        '((repl-submit  :state insert)
          (repl-newline :state normal)))
  )

;; "kj" leaves insert state; "k" is shown immediately, not after the delay
;; (use-package evil-escape
;;   :ensure t
;;   :after evil
;;   :config
;;   (evil-escape-mode 1)
;;   ;; Drop the stale completion preview while waiting to see if "j" follows,
;;   ;; else it shows in front of the already inserted "k"
;;   (add-hook 'pre-command-hook
;;             (lambda () (when (and (bound-and-true-p completion-preview-active-mode)
;;                                   (evil-escape-p))
;;                          (completion-preview-active-mode -1)))
;;             -50)
;;   :custom
;;   (evil-escape-key-sequence "kj" "Evil escape sequence.")
;;   (evil-escape-delay 0.25 "More delay between key presses.")
;;   ;; Only in insert state (not visual state or the minibuffer)
;;   (evil-escape-inhibit-functions (list (lambda () (not (evil-insert-state-p)))))
;;   )

;; For commenting lines
(use-package evil-commentary
  :ensure t
  :after evil
  :config
  (evil-commentary-mode 1)
  )

;; Gruvbox theme
(use-package gruvbox-theme
  :ensure t
  :config
  (load-theme 'gruvbox-dark-medium t))

;; Parentheses
(use-package emacs
  :custom
  (show-paren-when-point-in-periphery t)
  (show-paren-when-point-inside-paren t)
  (show-paren-context-when-offscreen 'child-frame)
  )

;; Undo
(use-package undo-fu
  :ensure t
  :config
  ;; Limits to remember
  (setq undo-limit (* 10 160000)
        undo-strong-limit (* 10 240000)
        undo-outer-limit (* 10 24000000))
  )

(use-package undo-fu-session
  :ensure t
  :config
  (undo-fu-session-global-mode 1)
  )

;; More info in completions
(use-package marginalia
  ;; Bind `marginalia-cycle' locally in the minibuffer.  To make the binding
  ;; available in the *Completions* buffer, add it to the
  ;; `completion-list-mode-map'.
  :ensure t
  :defer t
  :bind (:map minibuffer-local-map
         ("C-A" . marginalia-cycle))
  ;; The :init section is always executed.
  :init
  ;; Marginalia must be activated in the :init section of use-package such that
  ;; the mode gets enabled right away. Note that this forces loading the
  ;; package.
  (marginalia-mode 1))

;; Character movement
(use-package avy
  :ensure t
  :defer t
  :general
  (my-leader-def
    :states 'normal
    :keymaps 'override
    "jj" #'avy-goto-char-2
    "jw" #'avy-goto-word-0
    "jl" #'avy-goto-line
  )
  :config
  )

;; Window movement
(use-package ace-window
  :ensure t
  :defer t
  :general
  (my-leader-def
    :states 'normal
    :keymaps 'override
    "w"  '("window" . (keymap))
    "ww" #'ace-window
    "w?" #'aw-show-dispatch-help
    "wM" #'ace-swap-window
    "wo" #'delete-other-windows
    "w=" #'balance-windows
    "wv" #'evil-window-vsplit
    "wn" #'evil-window-new
    "wh" #'evil-window-left
    "wj" #'evil-window-down
    "wk" #'evil-window-up
    "wl" #'evil-window-right
    "wH" #'evil-window-move-far-left
    "wJ" #'evil-window-move-very-bottom
    "wK" #'evil-window-move-very-top
    "wL" #'evil-window-move-far-right
    "wp"  '("popup" . (keymap))
    "wpm" (lambda () (interactive)(switch-to-buffer "*Messages*"))
  )
  :config
  ;; Windows
  (winner-mode 1)
  :custom
  ;; Always dispatch
  (aw-dispatch-always t "Always dispatch.")
  ;; Use homerow instead of numbers
  (aw-keys '(?a ?s ?d ?f ?g ?h ?j ?k ?l) "Use homerow instead of numbers.")
  ;; Always show homerow IDs
  (ace-window-display-mode 1 "Always show window IDs.")
  )

;; Magit
(use-package magit
  :vc (:url "https://github.com/magit/magit"
       :rev "v4.4.2") ; Replace with the specific version tag or commit hash :ensure t
  :ensure t
  :defer t
  :after transient
  :config
  )

;; Not working
;; Forge
(use-package forge
  ;; :vc (:url "https://github.com/magit/forge"
  ;;      :rev "v0.6.4") ; Replace with the specific version tag or commit hash :ensure t
  :ensure t
  :after magit)

;; Latex
(use-package auctex
  :ensure t
  :defer t
  :functions TeX-command-run-all
  :general
  (my-leader-def
    :states 'normal
    "mb" (lambda ()
            "Save the buffer and run `TeX-command-run-all`."
            (interactive)
            (save-buffer)
            (TeX-command-run-all nil))
   )
  :config
  (with-eval-after-load "tex"
    (add-to-list 'TeX-view-program-selection '(output-pdf "Okular"))
    (add-to-list 'TeX-view-program-selection '(output-pdf "Evince"))
  )
  :custom
  ;; If you want to make AUCTeX aware of style files and multifile documents
  ;; right away, insert the following in your init file
  (TeX-auto-save t)
  (TeX-parse-self t)
  (TeX-master nil)
  (TeX-engine 'luatex)
  (TeX-command-extra-options "-shell-escape")
  ;; (TeX-view-program-list '(("Evince" "evince --page-index=%(outpage) %o")))
  (TeX-source-correlate-start-server nil)  ; Don't ask for automatically
                                           ; starting server for syncing page
                                           ; number
  :hook
  (LaTeX-mode . turn-on-reftex)   ; with AUCTeX LaTeX mode
  (latex-mode . turn-on-reftex)  ; With emacs
  ;; Jump to location in page
  (LaTeX-mode . TeX-source-correlate-mode)  ; Jump to place in pdf file
  )

;; Language server for LaTeX: completion with documentation for commands and
;; citation keys.  Pin texlab (Emacs's default tries digestif first, which
;; does not complete citation keys).
(use-package eglot
  :hook (LaTeX-mode . eglot-ensure)
  :config
  (add-to-list 'eglot-server-programs '(latex-mode . ("texlab")))
  ;; Let the other completion sources (e.g. cape-dabbrev for prose words)
  ;; run when the server has no match.
  (advice-add 'eglot-completion-at-point :around #'cape-wrap-nonexclusive)
  :custom
  ;; No inline inlay hints (texlab's are the label caption after \ref/\zcref
  ;; and the label number after \label); the caption still shows in the Corfu
  ;; popup and via Eldoc.
  (eglot-ignored-server-capabilities '(:inlayHintProvider))
  )

;; Pdfs
(use-package emacs
  :functions pdf-loader-install
  :config
  ;; Load when needed
  (pdf-loader-install)

  ;; pdf-tools no line numbers
  ;; https://www.reddit.com/r/emacs/comments/sy1n1f/globallinummode_1_causing_issues_with_pdf_viewing/
  (defun my-turn-off-line-numbers ()
    "Disable line numbering in the current buffer."
    (display-line-numbers-mode -1))
  (add-hook 'pdf-view-mode-hook 'my-turn-off-line-numbers)

  ;; pdf-tools keybindings.
  (defun add-pdf-view-keys ()
    (define-key pdf-view-mode-map [mouse-2] 'pdf-annot-add-highlight-markup-annotation)
    )
  (add-hook 'pdf-view-mode-hook 'add-pdf-view-keys)
  )

;; Mail
(use-package org-msg
  :ensure t
  :defer t
  )

(use-package mu4e
  :ensure t
  :defer t
  :config
  (load-file "~/Nextcloud/emacs/mail.el")
  )

;; Icons for mu4e
(use-package mu4e-marker-icons
  :ensure t
  :init (mu4e-marker-icons-mode 1))

;; Spell checking
(use-package emacs
  :config
  (add-hook 'text-mode-hook 'flyspell-mode)
  (add-hook 'prog-mode-hook 'flyspell-prog-mode)
  :custom
  (ispell-dictionary "en_CA")
  ;; Fix completion by flyspell waiting on an idle timer instead of sit-for
  (flyspell-delay-use-timer t)
  )

;; Restarting emacs
(use-package restart-emacs
  :ensure t
  :custom
  ;; Remember frames
  (restart-emacs-restore-frames t)
  )

;; Smooth scrolling
(use-package emacs
  :custom
  (scroll-conservatively 101)
  )

;; For frequency of completions
(use-package subr-x)
(use-package cl-lib)
(use-package savehist
  :ensure t
  :config
  (savehist-mode 1)

  (customize-set-variable 'savehist-additional-variables (append savehist-additional-variables 
      '(kill-ring                        ; clipboard
        register-alist                   ; macros
        mark-ring global-mark-ring       ; marks
        search-ring regexp-search-ring)) ; searches
  )
  :custom
  (history-length 10000)
  (savehist-save-minibuffer-history t)  ;; Default
  )

;; Enable Corfu completion UI
;; See the Corfu README for more configuration tips.
(use-package corfu
  :ensure t
  :defer t
  :functions
  corfu-popupinfo-mode
  corfu-history-mode
  :init
  (global-corfu-mode)
  :config
  ;; Enter does not trigger corfu
  (keymap-set corfu-map "RET" nil)
  ;; Show popup information
  (corfu-popupinfo-mode 1)
  ;; Close an open popup when leaving insert state (e.g. via "kj").  Not the
  ;; normal-state entry hook: that also runs in Corfu's new popup buffer.
  (add-hook 'evil-insert-state-exit-hook #'corfu-quit)
  :custom
  (corfu-auto t)
  (corfu-auto-delay 0.2)
  (corfu-auto-prefix 1)
  ;; Defaults plus evil's backspace, like completion-preview-commands
  (corfu-auto-commands '("self-insert-command\\'" "delete-backward-char\\'"
                         "\\`backward-delete-char" evil-delete-backward-char-and-join
                         c-electric-colon c-electric-lt-gt c-electric-slash
                         c-scope-operator))
  (corfu-popupinfo-delay '(0.2 . 1.0))
  ;; Always select row 1, so the completion preview always has a candidate
  ;; to show and TAB inserts it.
  (corfu-preselect 'first)
  )

;; Add extensions
(use-package cape
  :ensure t
  :defer t
  ;; Bind prefix keymap providing all Cape commands under a mnemonic key.
  ;; Press C-c p ? to for help.
  :bind ("C-c p" . cape-prefix-map) ;; Alternative key: M-<tab>, M-p, M-+
  ;; Alternatively bind Cape commands individually.
  ;; :bind (("C-c p d" . cape-dabbrev)
  ;;        ("C-c p h" . cape-history)
  ;;        ("C-c p f" . cape-file)
  ;;        ...)
  :init
  ;; Add to the global default value of `completion-at-point-functions' which is
  ;; used by `completion-at-point'.  The order of the functions matters, the
  ;; first function returning a result wins.  Note that the list of buffer-local
  ;; completion functions takes precedence over the global list.
  
  ;; Never offer the word already typed (completion-preview skips it too).
  ;; Corfu keeps the words found when its popup opened, so after "th" it would
  ;; still list "the" once you've typed "the", and put it first.
  (add-hook 'completion-at-point-functions
            (cape-capf-predicate #'cape-dabbrev
                                 (lambda (word) (not (string-equal-ignore-case word (thing-at-point 'symbol t))))))

  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-elisp-block)
  ;; (add-hook 'completion-at-point-functions #'cape-tex) ;; Enters quail which ;; messes up everything
  ;; (add-hook 'completion-at-point-functions #'cape-dict)
  ;; (add-hook 'completion-at-point-functions #'cape-history)
  ;; ...
  :custom
  (text-mode-ispell-word-completion nil)
  (cape-dict-file (substitute-in-file-name "$WORDLIST"))
)

;; Orderless sorting
(use-package orderless
  :ensure t
  :defer t
  :custom
  (completion-styles '(orderless basic) "Completion style.")
  ;; For TRAMP etc.  The sort makes completion-preview match Corfu's order
  ;; (pcomplete in eshell otherwise sorts newest-file-first for the preview).
  (completion-category-overrides
   '((file (styles orderless partial-completion)
           (cycle-sort-function . prescient-completion-sort)))))

(use-package vertico
  :ensure t
  :init (vertico-mode 1)
  :config
  ; Completions keymaps
  (keymap-set vertico-map "C-j" #'vertico-next)
  (keymap-set vertico-map "C-k" #'vertico-previous)
  )

(use-package vertico-prescient :ensure t :after vertico
  :custom
  (vertico-prescient-enable-filtering nil)   ; keep orderless
  :config
  (vertico-prescient-mode 1)
  )

(use-package corfu-prescient :ensure t :after corfu
  :custom
  (corfu-prescient-enable-filtering nil)
  ;; Sort by prescient even when the capf has its own sort (cape-history etc.)
  (corfu-prescient-override-sorting t)
  :config
  (corfu-prescient-mode 1)
  )

(use-package prescient :ensure t
  :config
  (prescient-persist-mode 1)
  )

;; Tabs
(use-package emacs
  :general
  (my-leader-def
    :states 'normal
    :keymaps 'override
    "l"  '("tabs" . (keymap))
    "ll" #'tab-bar-switch-to-tab
    "ld" #'tab-bar-close-tab
    "ln" #'tab-bar-switch-to-next-tab
    "lp" #'tab-bar-switch-to-prev-tab
  )
  :config
  )

;; Line breaking
(use-package emacs
  :general
  (my-leader-def
    :states 'normal
    :keymaps 'override
    "tf" #'display-fill-column-indicator-mode
  )
  :config
  (auto-fill-mode 1)
  (defun turn-on-auto-fill-mode ()
    (auto-fill-mode 1))
  :custom
  (fill-column 80)
  (global-display-fill-column-indicator-mode 1)

  ;; Continue wrapped lines at whitespace rather than breaking in the
  ;; middle of a word.
  (word-wrap t)
  :hook
  (text-mode . turn-on-auto-fill-mode)
  (prog-mode . turn-on-auto-fill-mode)
  )

;; Unfill paragraphs
(use-package unfill
  :ensure t
  :defer t
  )

;; Recent file sorting
(use-package emacs
  :custom-face
  ;; Add visual enhancements
  (completion-preview ((t :inherit shadow :slant italic)))
  (completion-preview-exact ((t :underline "#00aa00" :inherit completion-preview-common)))
  (completion-preview-highlight ((t :inherit highlight :weight bold)))
  :config
  (global-completion-preview-mode 1)
  (setq completion-preview-sort-function #'prescient-completion-sort)
  ;; When to trigger completion-preview-mode
  (add-to-list 'completion-preview-commands 'org-self-insert-command)
  (add-to-list 'completion-preview-commands 'org-delete-backward-char)
  (add-to-list 'completion-preview-commands 'evil-delete-backward-char-and-join)
  (add-to-list 'completion-preview-commands 'my-kj-self-insert-command)
  ;; Optional: disable preview when doing certain operations
  (add-hook 'before-save-hook #'completion-preview-hide)

  (defun my-completion-preview-remember ()
    "Tell prescient about the candidate just inserted from the preview."
    (prescient-remember (thing-at-point 'symbol t)))
  (advice-add 'completion-preview-insert :after #'my-completion-preview-remember)

  ;; Keep the preview in step with Corfu (orderless + prescient).
  (load-file "~/Nextcloud/emacs/completion/completion.el")
  :custom
  ;; https://www.johnsigman.com/projects/emacs_config/
  (completion-preview-minimum-symbol-length 1)    ;; Like corfu-auto-prefix
  (completion-preview-exact-match-only nil)       ;; Show multiple matches, not just exact
  (completion-preview-idle-delay 0.0)             ;; No delay, like corfu-auto-delay
  (completion-pcm-leading-wildcard t)
  (completion-preview-message-format "Completion %i of %n")  ;; Nice cycling message
  )

;; Embark for "right-click" context for minibuffer
(use-package embark
  :ensure t
  :general
  (general-define-key
    :keymaps 'override
    "C-." #'embark-act
    "C-;" #'embark-dwim
    "C-h B" #'embark-bindings ;; alternative for `describe-bindings'
  )
  :init
  ;; Remove icomplete-forward-completions binding
  (define-key global-map (kbd "C-.") nil)

  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)

  ;; Show the Embark target at point via Eldoc. You may adjust the
  ;; Eldoc strategy, if you want to see the documentation from
  ;; multiple providers. Beware that using this can be a little
  ;; jarring since the message shown in the minibuffer can be more
  ;; than one line, causing the modeline to move up and down:
  (add-hook 'eldoc-documentation-functions #'embark-eldoc-first-target)
  (setq eldoc-documentation-strategy #'eldoc-documentation-compose-eagerly)

  ;; Add Embark to the mouse context menu. Also enable `context-menu-mode'.
  (context-menu-mode 1)
  (add-hook 'context-menu-functions #'embark-context-menu 100)
  :config
  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none))))
  )

;; Ediff options
(use-package emacs
  :custom
  (ediff-window-setup-function #'ediff-setup-windows-plain)
  (ediff-split-window-function #'split-window-horizontally)
  )

;; Mouse options
(use-package emacs
  :custom
  ;; Mouse drag and drop
  (mouse-drag-and-drop-region t)
  (mouse-drag-and-drop-region-cross-program t)

  ;; Middle mouse paste
  (mouse-yank-at-point t)
  )

;; Tiny for expansions
(use-package tiny
  :ensure t
  :defer t
  )

;; Flymake
(use-package flymake
  :ensure t
  :defer t
  :config
  (flymake-mode 1))

;; Eshell
(use-package eshell
  :ensure nil
  :functions apply-function-to-all-mode
  :general
    (:keymaps 'override "C-a" 'eshell-new)
  :config
  ;; New eshell each time.
  (defun eshell-new ()
    (interactive)
    (eshell 'N) ; Forces new session.
    )
  ;; (define-key global-map (kbd "C-a") 'eshell-new)
  ;; Remove eshell window on exit.
  (defun eshell-remove-on-exit ()
    (when (not (one-window-p))
      (delete-window)))
  ;; Apply function to all eshell buffers.
  (defun apply-function-to-all-mode (f mode)
    "Apply function in all buffers in a certain mode."
    (interactive)
    (dolist ($buf (buffer-list))
      (with-current-buffer $buf
        (when (equal major-mode mode)
          (funcall f)
          ))))
  ;; Read eshell history in all eshell buffers.
  (defun reload-all-eshell-history ()
    "Read eshell history in all eshell buffers."
    (interactive)
    (apply-function-to-all-mode 'eshell-read-history 'eshell-mode))
  ;; Add to history every time after command is sent.
  (add-hook 'eshell-post-command-hook 'eshell-write-history t)
  (add-hook 'eshell-post-command-hook 'reload-all-eshell-history t)

  (advice-add 'eshell-life-is-too-much :after 'eshell-remove-on-exit)
                                        ; Some aliases.
  (defalias 'eshell/open 'find-file)
  (defalias 'eshell/f 'find-file)
  (defalias 'eshell/F 'find-file-other-window)
  (defalias 'eshell/x 'eshell/exit)
  (defalias 'eshell/R 'R)
  :custom
  (multi-term-program "fish")
  (shell-file-name "bash")
  (explicit-shell-file-name "bash")
  (eshell-history-size 10000)
  )

;; Icons
;; Make sure to run M-x all-the-icons-install-fonts
(use-package all-the-icons
  :ensure t
  :defer t
  :if (display-graphic-p)
  )

;; dired
(use-package emacs
  :custom
  (dired-mouse-drag-files t)

  ;; Auto refresh dired when revisiting
  (dired-auto-revert-buffer t)

  ;; Show current directory with commands
  (shell-command-prompt-show-cwd t)

  ;; For human readable sizes
  (dired-listing-switches "-alh")
  )

;; Dired+
(use-package dired+
  :vc (:url "https://github.com/emacsmirror/dired-plus"
           :rev :newest)
  :init
  (progn
    ;; Details toggling is bound to "(" in `dired-mode' by default
    (setq diredp-hide-details-initially-flag nil))
  :custom
  (diredp-toggle-find-file-reuse-dir 1)
)

;; Icons in dired
(use-package all-the-icons-dired
  :ensure t
  :defer t
  :hook dired-mode
  )

;; Writeroom mode for centered text
(use-package writeroom-mode
  :ensure t
  :defer t
  :init
  (global-writeroom-mode 1)
  :custom
  (writeroom-width 100)
  (writeroom-mode-line t)
  (writeroom-fullscreen-effect nil)
  (writeroom-maximize-window nil)
  (writeroom-major-modes '(text-mode prog-mode))
  )

(use-package plantuml-mode
  :ensure t
  :defer t
  :custom
  (plantuml-executable-path "plantuml")
  (plantuml-default-exec-mode 'executable)
  (plantuml-exec-mode 'executable)
  )

;; ;; Recover leader in built-in modes
;; (use-package emacs
;;   :config
;;   (defun my/dired-mode-bindings ()
;;     (keymap-set dired-mode-map "<SPC>" nil))

;;   (add-hook 'dired-mode-hook #'my/dired-mode-bindings)
;;   )

;; Recover leader in ediff
(use-package emacs
  :config
  (defun my/ediff-mode-bindings ()
    (keymap-set ediff-mode-map "<SPC>" nil))

  (add-hook 'ediff-startup-hook 'my/ediff-mode-bindings)
  )

;; Org noter
(use-package org-noter
  :ensure t
  :defer t
  :config
  ;; Org-noter keybindings.
  (defun add-org-noter-keys ()
    (define-key org-noter-doc-mode-map [C-mouse-2] 'org-noter-insert-precise-note)
    )
  (add-hook 'org-noter-doc-mode-hook 'add-org-noter-keys)
  )

;; Org-reveal export
(use-package org-re-reveal
  :ensure t
  :defer t
  :custom
  (org-re-reveal-root "https://cdn.jsdelivr.net/npm/reveal.js@5.2.0/")
  (org-re-reveal-revealjs-version "4")
  (org-re-reveal-init-script (string-join '("hash: true"
               "hashOneBasedIndex: true"
               "respondToHashChanges: true"
               "fragmentInURL: true"
               "touch: true")
                   ", "))
  (org-re-reveal-theme "beige")
  (org-re-reveal-transition "fade")
  (org-re-reveal-transition-speed "fast")
  (org-re-reveal-title-slide 'auto)
  (org-re-reveal-progress t)
  (org-re-reveal-center   t)
  (org-re-reveal-control  t)
  (org-re-reveal-keyboard t)
  (org-re-reveal-width  1920)
  (org-re-reveal-height 1080)
  )

;; Modes

;; Org mode
(use-package org
  :ensure t
  :defer t
  :preface
  (defun org-table-insert-cell-push-down ()
    "Insert an empty cell at point, shifting this cell and those below it down."
    (interactive)
    (org-table-check-inside-data-field)
    (let* ((col (org-table-current-column))
           (line (org-table-current-line))
           (last (seq-count #'listp (org-table-to-lisp))))
      (org-table-goto-line last)
      (org-table-insert-row t)
      (cl-loop for i from (1+ last) above line
               do (org-table-put i col (org-table-get (1- i) col)))
      (org-table-put line col "" t)
      (org-table-goto-line line)
      (org-table-goto-column col)))

  ;; ox-odt only declares this variable file-locally, so the async
  ;; export script (lexical-binding) binds it lexically and fails with
  ;; "void-variable hfy-user-sheet-assoc".  Make it globally special,
  ;; but leave it unbound so standalone htmlfontify keeps no stale styles.
  (defvar hfy-user-sheet-assoc nil)
  (makunbound 'hfy-user-sheet-assoc)
  :general
  (my-leader-def
   :states '(normal visual)
     ;; Export binding
    "me"  '("export" . (keymap))
    "mee" #'org-export-dispatch
    ;; Toggle link display
    "tl" #'org-toggle-link-display
    ;; Insert tag
    "it" #'org-set-tags-command
    ;; Insert empty table cell, shifting column down
    "ir" #'org-table-insert-cell-push-down
  )
  (:states 'normal
   :keymaps 'org-mode-map
      ;; Keybinding for moving lists or subtrees
      "M-k" #'org-metaup
      "M-j" #'org-metadown
      "M-S-L" #'org-shiftmetaright
      "M-S-H" #'org-shiftmetaleft
      ;; Keybinding for enter
      "<RET>" #'org-return
  )
  :config
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((emacs-lisp . t)
     (R . t)
     (ditaa . t)
     (dot . t)
     (gnuplot . t)
     (haskell . t)
     (latex . t)
     (plantuml . t)
     (python . t)
     (shell . t)
     )
   )
  ;; Library of babel location.
  (org-babel-lob-ingest "~/git_repos/dotfiles/emacs/.library_of_babel.org")
  ;; Where the agenda files are located (all files in Nextcloud).
  (with-eval-after-load 'org-agenda
    (setq-default
     org-agenda-files
     (append (directory-files-recursively "~/Nextcloud/org/calendars/" "\\.org$")
             (directory-files-recursively "~/Nextcloud/org/general/" "\\.org$")
             (directory-files-recursively "~/Nextcloud/org/org-roam/" "\\.org$")
             (directory-files-recursively "~/OneDrive/work/" "\\.org$")
             (directory-files-recursively "~/Nextcloud/life/" "\\.org$")
             )
     )
                                      ; Remove unwanted folders.
    (setq-default org-agenda-files
                  (cl-remove-if '(lambda (x)
                                   (string-match
                                    (concat "^" (regexp-quote (expand-file-name
                                                               "~/OneDrive/work/website/")))
                                    x))
                                org-agenda-files)
                  )
    )

  ;; Allow more lines to be emphasized with org (If you want multiple lines for
  ;; inline underline, bold, etc.).
  (setcar (nthcdr 4 org-emphasis-regexp-components) 20)
  (custom-set-variables `(org-emphasis-alist ',org-emphasis-alist))
  (org-element--set-regexps)

  ;; Disable C-a in org (need it for eshell).
  (define-key org-mode-map (kbd "C-a") nil)

  ;; Start zotxt link.
  ;(add-hook 'org-mode-hook 'org-zotxt-mode)

  ;; Allow <s etc.
  (add-to-list 'org-modules 'org-tempo)

  ;; Allow PDF files to be shown in org.
  (add-to-list 'image-type-file-name-regexps '("\\.pdf\\'" . imagemagick))
  (add-to-list 'image-file-name-extensions "pdf")
  (add-to-list 'org-babel-default-header-args '(:eval . "never-export"))
  (add-to-list 'org-babel-default-inline-header-args '(:eval . "never-export"))
  (add-to-list 'org-babel-default-lob-header-args '(:eval . "never-export"))

  ;; Delete a cell and move column.
  (defun org-table-collapse-cell ()
  (interactive)
  (save-excursion ;; Save point
    (org-table-blank-field) ;; Blank the cell
    (while (progn ;; Swap blank cell with a cell under it until the blank is at the bottom.
         (org-table--move-cell 'down)
         (org-table-align)
         (org-table-check-inside-data-field))))
    (org-table-next-field))

  ;; wrap reftex-citation with local variables for markdown format
  (defun markdown-reftex-citation ()
    (interactive)
    (let ((reftex-cite-format markdown-cite-format)
          (reftex-cite-key-separator "; @"))
      (reftex-citation)))

  ;; bind modified reftex-citation to C-c[, without enabling reftex-mode
  ;; https://www.gnu.org/software/auctex/manual/reftex/Citations-Outside-LaTeX.html#SEC31
  (add-hook
   'markdown-mode-hook
   (lambda ()
     (define-key markdown-mode-map "\C-c[" 'markdown-reftex-citation)))

  ;; Org table keybindings.
  (define-key org-mode-map (kbd "M-C-k") nil)
  (define-key org-mode-map (kbd "M-C-j") nil)
  (define-key org-mode-map (kbd "M-C-h") nil)
  (define-key org-mode-map (kbd "M-C-l") nil)
  (define-key org-mode-map (kbd "M-C-k") #'org-table-move-cell-up)
  (define-key org-mode-map (kbd "M-C-j") #'org-table-move-cell-down)
  (define-key org-mode-map (kbd "M-C-h") #'org-table-move-cell-left)
  (define-key org-mode-map (kbd "M-C-l") #'org-table-move-cell-right)

  ;; Org-noter keybindings.
  (defun add-org-noter-keys ()
    (define-key org-noter-doc-mode-map [C-mouse-2] 'org-noter-insert-precise-note)
    )
  (add-hook 'org-noter-doc-mode-hook 'add-org-noter-keys)

  ;; pdf-tools keybindings.
  (defun add-pdf-view-keys ()
    (define-key pdf-view-mode-map [mouse-2] 'pdf-annot-add-highlight-markup-annotation)
    )
  (add-hook 'pdf-view-mode-hook 'add-pdf-view-keys)
  ;; Open fitting height first
  (add-hook 'pdf-view-mode-hook 'pdf-view-fit-height-to-window)

  ;; For beamer.
                                      ; Custom environments.
  ;; Not in `org-beamer-mode-hook': async export never enables that mode.
  (with-eval-after-load 'ox-beamer
    (add-to-list 'org-beamer-environments-extra
                 '("tcolorboxenv" "T" "\\begin{tcolorbox}[%O,title=%h]" "\\end{tcolorbox}"))
    (add-to-list 'org-beamer-environments-extra
                 '("tcolorboxnotitleenv" "X" "\\begin{tcolorbox}[%O]" "\\end{tcolorbox}"))
    (add-to-list 'org-beamer-environments-extra
                 '("adjustwidth_wide" "w" "\\begin{adjustwidth}{-3em}{-3em}" "\\end{adjustwidth}"))
    (add-to-list 'org-beamer-environments-extra
                 '("footnote" "O" "\\begin{textblock*}{\\textwidth}(5mm, 85mm)\\tiny" "\\end{textblock*}")))
                                      ; Beamer grid backend.
  (load-file "/home/gw/git_repos/dotfiles/emacs/ox-beamer-grid.el")
  :custom
  (org-export-backends '( ascii
                          beamer
                          html
                          icalendar
                          latex
                          man
                          md
                          twbs
                          re-reveal
                          odt
                          org
                          texinfo
                          ) "Languages.")

  ;; Root org directory.
  (org-directory "~/Nextcloud/org" "Root org directory.")
  (org-archive-location (concat org-directory "/archive.org::") "Archive directory.")

  (org-default-notes-file (concat org-directory "/notes.org") "Where the notes are located.")
  ;; Ignore #+STARTUP when org-agenda searches through files.
  (org-agenda-inhibit-startup t)

  ;; Ignore archives in agenda.
  (org-agenda-archives-mode nil)

  ;; Org refile options, from https://www.reddit.com/r/emacs/comments/4366f9/how_do_orgrefiletargets_work/
  (org-refile-targets '((nil :maxlevel . 9)
                             (org-agenda-files :maxlevel . 9)))
  (org-outline-path-complete-in-steps nil)         ; Refile in a single go
  (org-refile-use-outline-path t)                  ; Show full paths for refiling

  ;; Command for python.
  (org-babel-python-command "python3")

  ;; Options for pandoc
  (org-pandoc-options-for-docx '((reference-doc . "~/Nextcloud/pandoc/reference.docx")))

  ;; Markdown citations (https://gist.github.com/kleinschmidt/5ab0d3c423a7ee013a2c01b3919b009a)
  ;; reftex in markdown mode
  (reftex-default-bibliography '("~/Nextcloud/papers/global.bib"))

  ;; define markdown citation formats
  (markdown-cite-format
        '(
          (?\C-m . "[@%l]")
          (?p . "[@%l]")
          (?t . "@%l")
          )
        )
  ;; Bibliography in org.
  (org-ref-default-bibliography '("~/Nextcloud/papers/global.bib"))
  (org-ref-pdf-directory "~/Nextcloud/papers/")
  (org-ref-bibliography-notes "~/Nextcloud/papers/notes.org") ; For \autocite instead of cite:
  (org-ref-default-citation-link "autocite")

  ;; Start in org-indent-mode.
  ;; (add-hook 'org-mode-hook 'org-indent-mode)
  ;; Don't show images by default.
  (org-startup-with-inline-images nil)

  (imagemagick-types-inhibit (remove 'PDF imagemagick-types-inhibit))

  ;; Log times with TODOs.
  (org-log-done 'time)

  ;; Make image width 1/3 the size of the display.
  (org-image-actual-width nil)

  ;; No table of contents by default.
  (org-export-with-toc nil)

  ;; No section numbering by default.
  (org-export-with-section-numbers nil)

  ;; Smart quotation exports.
  (org-export-with-smart-quotes t)

  ;; Asynchronous exporting.
  ;; This line no longer needed apparently.
  ;; (org-export-async-init-file (expand-file-name "~/.emacs.d/org-export-init.el"))
  (org-export-async-init-file nil)
  (org-export-in-background t)

  ;; Do not change indentation in src blocks.
  (org-src-preserve-indentation t)

  ;; Don't indent based on header.
  (org-adapt-indentation nil)

  ;;; For specific files types.

  ;; Latex command.
  ;; Works with xelatex too with #+LATEX_COMPILER: xelatex
  (org-latex-compiler "lualatex")
  (org-latex-pdf-process (list "latexmk -pdflatex='%latex -shell-escape -interaction nonstopmode' -pdf -output-directory=%o %f"))

  ;; Latex allow utf8.
  (org-latex-inputenc-alist '(("utf8")))
  (org-list-allow-alphabetical t)

  ;; Set the path for ditaa.
  (org-ditaa-jar-path "/usr/bin/ditaa")

  ;; Plantuml.
  (org-plantuml-exec-mode 'plantuml)

  ;; Org letters.
  ;; No fold marks on the side.
  (org-koma-letter-use-foldmarks nil)

  ;; RETURN will follow links in org-mode files
  (org-return-follows-link t)
  )

;; Org roam
(use-package org-roam
  :ensure t
  :defer t
  :custom
  (org-roam-node-display-template (concat "${title:*} " (propertize "${tags:10}" 'face 'org-tag)))
  (org-roam-directory (file-truename "~/Nextcloud/org/org-roam"))
  (org-roam-db-location (file-truename "~/Nextcloud/org/org-roam/org-roam.db"))
  :config
  ;; If you're using a vertical completion framework, you might want a more informative completion interface
  (org-roam-db-autosync-mode 1)
  )

;; Org download
(use-package org-download
  :ensure t
  :defer t
  :after org
  :general
  (my-leader-def
    :states 'normal
    :keymaps 'override
    "id" #'org-download-screenshot
  )
  :custom
  ;; Automatic image download directory.
  (org-download-image-dir "~/OneDrive/work/img/downloads" "Automatic image download directory.")
  ;; Image yank command
  ;; (org-download-screenshot-method "import %s" "Image yank command.")
  (org-download-screenshot-method "grim -g \"$(slurp)\" %s" "Image yank command.")

  (org-download-display-inline-images nil "Don't show inline images automatically in buffer.")

  (org-download-abbreviate-filename-function 'expand-file-name "Make sure download paths are absolute.")

  (org-download-image-attr-list '("#+attr_latex: :options [keepaspectratio, height=0.8\\textheight, width=0.8\\linewidth]") "Insert width automatically.")
  :hook 
  (dired-mode . org-download-enable)
  (org-mode . org-download-enable)
  )

;; Org gcal
(use-package org-gcal
  :ensure t
  :defer t
  :config
  (load-file "~/Nextcloud/emacs/calendar_gcal.el.gpg")
  )

;; Dired
(use-package dired
  :ensure nil  ;; built-in
  :defer t
  :general
  (:states 'normal
   :keymaps 'dired-mode-map
   "C-c <RET> C-a" #'gnus-dired-attach
  )
  :custom
  (dired-dwim-target t) ; Propose a target for intelligent moving or copying.
  )

;; Snippets
(use-package yasnippet
  :ensure t
  :general
  (my-leader-def
    :states '(normal visual)
    :keymaps 'override
    "ihh" #'expand-yasnippet-hlfix
    "ihi" #'expand-yasnippet-hlfixinline
    "itt" #'expand-yasnippet-todo
    "iti" #'expand-yasnippet-todoinline
    "is" #'yas-insert-snippet
  )
  :config
  ;; For key bindings
  ;; https://emacs.stackexchange.com/questions/12552/how-bind-keys-to-a-specific-snippet-in-yasnippet-folder
  (defun expand-yasnippet-hlfix ()
    "Expand the yasnippet named `hlfix'."
    (interactive)
    (yas-expand-snippet (yas-lookup-snippet "hlfix")))
  (defun expand-yasnippet-hlfixinline ()
    "Expand the yasnippet named `hlfixinline'."
    (interactive)
    (yas-expand-snippet (yas-lookup-snippet "hlfixinline")))
  (defun expand-yasnippet-todo ()
    "Expand the yasnippet named `todo'."
    (interactive)
    (yas-expand-snippet (yas-lookup-snippet "todo")))
  (defun expand-yasnippet-todoinline ()
    "Expand the yasnippet named `todoinline'."
    (interactive)
    (yas-expand-snippet (yas-lookup-snippet "todoinline")))

  ;; Needed to actually load the snippets
  (yas-recompile-all)
  (yas-reload-all)
  (yas-global-mode 1)
  :custom
  (yas-snippet-dirs '("~/git_repos/dotfiles/emacs/snippets/" "~/Nextcloud/emacs/snippets/"))
  (auto-completion-private-snippets-directory yas-snippet-dirs)
  ;; Don't auto indent.
  (yas-indent-line "fixed")
  )

;; Elfeed-Org
(use-package elfeed-org
  :ensure t
  :defer t
  :custom
  (rmh-elfeed-org-files (list "~/Nextcloud/emacs/feeds/pubmed.org"))
  )

;; Elfeed
(use-package elfeed
  :ensure t
  :init
  ;; Must load before elfeed
  (elfeed-org)
  :config
  ;; Run 30 seconds after startup and keep doing it every hour
  ;; (add-hook 'emacs-startup-hook (lambda () (run-at-time 30 3600 'elfeed-update))) 
  (run-at-time 30 3600 #'elfeed-update) 
  :custom
  (elfeed-search-title-min-width 160)
  (elfeed-search-title-max-width 160)
  )

;; Elfeed-Score
(use-package elfeed-score
  :ensure t
  :defer t
  :after elfeed
  :config
  (elfeed-score-enable)
  (define-key elfeed-search-mode-map "=" elfeed-score-map)
  :custom
  (elfeed-score-serde-score-file "~/Nextcloud/emacs/feeds/elfeed-scoring.el")
  )

;; GPTel
(use-package gptel
  :ensure t
  :defer t
  :general
  (my-leader-def
    :states '(normal visual)
    :keymaps 'override
    "aar" #'gptel-rewrite
    "aas" #'gptel-send
  )
  :custom
  (gptel-model 'gemini-flash-latest)
  :config
  (setq gptel-backend (gptel-make-gemini "Gemini"
                        :key (auth-source-pick-first-password :host "generativelanguage.googleapis.com")
                        :stream t))
  (gptel-highlight-mode 1)
  )

;; agent-shell
(use-package agent-shell
  :ensure t
  :defer t
  :config
  (load-file "~/Nextcloud/emacs/agent.el")
  (agent-shell-antigravity-bootstrap)
  )

;; For agent-shell permission menu
(use-package agent-shell-permission-transient
  :vc (:url "https://github.com/Jamie-Cui/agent-shell-permission-transient"
       :rev "main")
  :ensure t
  :after agent-shell
  :bind (:map agent-shell-mode-map
              ("C-c C-p" . agent-shell-permission-transient-menu))
  :config
  (agent-shell-permission-transient-mode +1)
  :custom
  ;; More information
  (agent-shell-permission-transient-summary-width 1000)
  )

;; org-ql
(use-package org-ql
  :ensure t
  :defer t
  )

;; Startup profiler
(use-package esup
  :ensure t
  :defer t
  :custom
  (esup-depth 0)
  )

;; File types

;; For nix files
(use-package nix-mode
  :ensure t
  :defer t
  :mode "\\.nix\\'")

;; For yaml files
(use-package yaml-mode
  :ensure t
  :defer t
  :mode ("\\.yml\\'" "\\.yaml\\'"))

;; For markdown files
(use-package markdown-mode
  :ensure t
  :defer t
  :mode ("README\\.md\\'" . gfm-mode)
  :init (setq markdown-command "multimarkdown")
  :bind (:map markdown-mode-map
         ("C-c C-e" . markdown-do)))

;; Powershell files
(use-package powershell
  :ensure t
  :defer t)
