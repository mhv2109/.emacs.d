;;; init.el --- Emacs configuration -*- lexical-binding: t; -*-

;;; Commentary:
;; This is my Emacs configuration file.

;;; Code:

(setq max-lisp-eval-depth 10000) ;; This is covering up a deeper problem, but hasn't been an issue on my hardware. Blame our Java dependency management.

;; Keep Custom out of this file. Anything that calls `customize-save-variable'
;; -- M-x customize, but also package.el maintaining `package-selected-packages'
;; -- rewrites its block in place, which means it would otherwise churn this
;; version-controlled file. custom.el is machine state and is gitignored;
;; settings meant to be durable belong in init.el explicitly.
;; Set before `package-initialize', which writes package-selected-packages.
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))

(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(add-to-list 'package-archives '("melpa-stable" . "https://stable.melpa.org/packages/") t)
(add-to-list 'package-archives '("gnu"   . "https://elpa.gnu.org/packages/"))

;; Precompute all package autoloads into a single byte-compiled file rather
;; than walking every elpa/ subdirectory at startup. Run
;; M-x package-quickstart-refresh after installing or removing packages.
(setq package-quickstart t)

;; Load and activate emacs packages. Do this first so that the
;; packages are loaded before you start trying to modify them.
;; This also sets the load path.
(package-initialize)

;; Download the ELPA archive description if needed.
;; This informs Emacs about the latest versions of all packages, and
;; makes them available for download.
(when (not package-archive-contents)
  (package-refresh-contents))

;; use-package is used to both configure and install packages
(unless (package-installed-p 'use-package)
  (package-refresh-contents)
  (package-install 'use-package))

;; Settings that used to live in the Custom block above, kept here deliberately
;; so they stay under version control. `package-selected-packages' and
;; `package-vc-selected-packages' were intentionally *not* carried over: both are
;; machine state that package.el rewrites, and the vc recipe is already declared
;; on the `flymake-golangci' use-package form below.
(setq auth-source-save-behavior nil
      ;; native-comp warnings are noise; this is the targeted version of the
      ;; blanket `warning-minimum-level' suppression further down.
      warning-suppress-log-types '((comp)))

;;
;; Package customizations
;;

;; bootstrap use-package: https://github.com/jwiegley/use-package
(require 'use-package)
(use-package use-package-ensure
  :config (setq use-package-always-ensure t) ;; always ensure packages are installed
  )

;; automatically update packages
(use-package auto-package-update)

;; On OS X, an Emacs instance started from the graphical user
;; interface will have a different environment than a shell in a
;; terminal window, because OS X does not run a shell during the
;; login. Obviously this will lead to unexpected results when
;; calling external utilities like make from Emacs.
;; This library works around this problem by copying important
;; environment variables from the user's shell.
;; https://github.com/purcell/exec-path-from-shell
(use-package exec-path-from-shell
  :if (or (memq window-system '(mac ns x)) (daemonp))
  :custom
  ;; Login shell only. The default includes -i, which sources interactive fish
  ;; config on every startup for no benefit here.
  (exec-path-from-shell-arguments '("-l"))
  :config (exec-path-from-shell-initialize))

;; Garbage Collector Magic Hack: https://github.com/emacsmirror/gcmh
(use-package gcmh
  :config (gcmh-mode 1))

;;
;; UI
;;

(set-face-attribute 'default nil :height 140) ;; set font to 14pt

(use-package doom-themes ;; Themes from doomacs: https://github.com/doomemacs/themes
  :config
  (load-theme 'doom-solarized-light t))

;; Syntax highlighting, built-in
(use-package flymake
  :ensure nil
  ;; NOTE: prog-mode only -- there is no flymake backend for org/markdown/text here,
  ;; so hooking text-mode only costs time (notably when org-agenda opens every file
  ;; in `org-agenda-files').
  :hook (prog-mode . flymake-mode))

;; autocomplete using corfu-mode: https://github.com/minad/corfu
(use-package corfu
  :custom
  (corfu-cycle t)
  ;; (corfu-auto t)
  ;; (corfu-auto-delay 0.1)
  ;; (corfu-auto-prefix 1)
  ;; (corfu-popupinfo-delay '(0.5 . 0.5))
  (corfu-quit-no-match t)
  (corfu-on-exact-match 'quit)
  (corfu-quit-at-boundary t)
  (corfu-preselect 'prompt)
  (tab-always-indent 'complete)
  :bind
  (:map corfu-map
        ("TAB" . corfu-next)
        ([tab] . corfu-next)
        ("S-TAB" . corfu-previous)
        ([backtab] . corfu-previous)
        ("ESC" . corfu-quit)
        ([escape] . corfu-quit))
  :init
  (global-corfu-mode)
  ;; explicitly off: conflicts with eldoc-box (see below). A nil argument would
  ;; *toggle* the mode on, so disable with -1.
  (corfu-popupinfo-mode -1))

;; Display eldoc in a childframe: https://github.com/casouri/eldoc-box
(use-package eldoc-box
  :custom
  (eldoc-box-max-pixel-height 350)
  :hook
  ;; use for all prog-mode
  (prog-mode . (lambda ()
                 ;; eldoc-box-hover-at-point-mode conflicts with corfu popupinfo
                 ;; eldoc-box-hover-mode is up and out of the way
                 (eldoc-box-hover-mode t))))

;; https://github.com/editorconfig/editorconfig-emacs/
(use-package editorconfig
  :config
  (editorconfig-mode 1))

;; search w/ ripgrep: https://rgel.readthedocs.io/en/latest/index.html
(use-package rg
  :commands (rg rg-menu rg-dwim rg-literal rg-project))

;; minibuffer autocomplete config
;; https://github.com/abo-abo/swiper
;; https://writequit.org/denver-emacs/presentations/2017-04-11-ivy.html
(use-package ivy
  :config
  (ivy-mode 1)
  (setq ivy-display-style 'fancy
        ivy-use-virtual-buffers t
        ivy-wrap t)
  ;; enable swiper
  (global-set-key (kbd "C-s") 'swiper-isearch)
  (global-set-key (kbd "C-S-s") 'swiper-isearch-thing-at-point)
  (global-set-key (kbd "M-C-s") 'swiper-all)
  (global-set-key (kbd "C-r") 'swiper-isearch-backward)
  (global-set-key (kbd "M-%") 'swiper-query-replace)
  (global-set-key (kbd "M-C-%") 'swiper-all-query-replace))

(use-package counsel
  :config
  (counsel-mode 1))

;; Additional docs in minibuffer: https://github.com/minad/marginalia
(use-package marginalia
  :config
  (marginalia-mode))

;; Like right-click context menu for emacs: https://github.com/oantolin/embark
(use-package embark
  :bind
  (("C-." . embark-act)
   ("C-;" . embark-dwim)
   ("C-h B" . embark-bindings))
  :config
  ;; see: https://github.com/oantolin/embark/wiki/Additional-Configuration#use-which-key-like-a-key-menu-prompt
  ;; FRAGILE: depends on which-key private API (`which-key--show-keymap',
  ;; `which-key--hide-popup-ignore-command'). Check this block first if embark
  ;; or which-key breaks after an upgrade.
  (defun embark-which-key-indicator ()
    "An embark indicator that displays keymaps using which-key.
The which-key help message will show the type and value of the
current target followed by an ellipsis if there are further
targets."
    (lambda (&optional keymap targets prefix)
      (if (null keymap)
          (which-key--hide-popup-ignore-command)
        (which-key--show-keymap
         (if (eq (plist-get (car targets) :type) 'embark-become)
             "Become"
           (format "Act on %s '%s'%s"
                   (plist-get (car targets) :type)
                   (embark--truncate-target (plist-get (car targets) :target))
                   (if (cdr targets) "…" "")))
         (if prefix
             (pcase (lookup-key keymap prefix 'accept-default)
               ((and (pred keymapp) km) km)
               (_ (key-binding prefix 'accept-default)))
           keymap)
         nil nil t (lambda (binding)
                     (not (string-suffix-p "-argument" (cdr binding))))))))

  (setq embark-indicators
        '(embark-which-key-indicator
          embark-highlight-indicator
          embark-isearch-highlight-indicator))

  (defun embark-hide-which-key-indicator (fn &rest args)
    "Hide the which-key indicator when using the completing-read prompter.
FN is applied to ARGS with `embark-which-key-indicator' removed."
    (which-key--hide-popup-ignore-command)
    (let ((embark-indicators
           (remq #'embark-which-key-indicator embark-indicators)))
      (apply fn args)))

  (advice-add #'embark-completing-read-prompter
              :around #'embark-hide-which-key-indicator))

(use-package embark-consult
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

;; Overrides Emacs' default mechanism for making buffer names unique, from:
;; https://git.sr.ht/~technomancy/better-defaults
;; uniquify is preloaded, so no use-package wrapper is needed.
(setq uniquify-buffer-name-style 'forward)

;; Highlight key combos for incomplete commands: https://github.com/justbur/emacs-which-key
(use-package which-key
  :config
  (which-key-mode))

;; Faster fuzzy completion: https://github.com/axelf4/hotfuzz
(use-package hotfuzz
  :config
  (setq completion-styles '(hotfuzz)
        completion-ignore-case t))

;; libghostty-backed terminal: https://github.com/dakra/ghostel
;; The first `M-x ghostel' offers to download a prebuilt native module.
(use-package ghostel
  :commands (ghostel ghostel-other)
  :bind (:map ghostel-semi-char-mode-map
         ("C-s" . consult-line)))

;; Consult pickers for ghostel buffers, with previews:
;; https://github.com/dakra/ghostel/tree/main/extensions/consult-ghostel
(use-package consult-ghostel
  :config (consult-ghostel-mode)
  :bind (("C-x m" . consult-ghostel)
         :map project-prefix-map
         ("m" . consult-ghostel-project)
         :map ghostel-semi-char-mode-map
         ("C-c h" . consult-ghostel-history)))

;; smoother scrolling: https://github.com/jdtsmith/ultra-scroll
(use-package ultra-scroll
  :config (ultra-scroll-mode 1))

;; file tree explorer: https://github.com/Alexander-Miller/treemacs
;; NOTE: the three *-mode entries are mode calls in `:config', not `:custom'.
;; `customize-set-variable' on a minor-mode symbol loads the file defining it,
;; which defeated the `:bind' deferral (treemacs-follow-mode alone was ~0.12s).
(use-package treemacs
  :custom
  (treemacs-file-event-delay 500)
  (imenu-auto-rescan t)
  :bind
  (:map global-map
        ("C-c t t" . treemacs)
        ("C-c t M-t" . treemacs-find-tag))
  :config
  ;; (treemacs-follow-mode 1)
  (treemacs-tag-follow-mode 1)
  (treemacs-filewatch-mode 1)
  (treemacs-project-follow-mode 1)
  (setq treemacs-tag-follow-delay 1.0
        treemacs-tag-follow-cleanup t)

  ;; eglot's imenu index holds integer positions, but treemacs' tag
  ;; follow sorts with `marker-position' and signals
  ;; (wrong-type-argument markerp N).  Convert integers to markers.
  (defun treemacs-imenu-positions-to-markers (fn file &rest args)
    "Call FN on FILE and ARGS, turning integer imenu positions into markers."
    (let ((index (apply fn file args))
          (buf (get-file-buffer file)))
      ;; `copy-marker' binds to the current buffer, which here is not
      ;; necessarily the file's, so make BUF current explicitly.
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (named-let walk ((items index))
            (dolist (item items)
              (when (consp item)
                (cond
                 ((imenu--subalist-p item) (walk (cdr item)))
                 ((integerp (cdr item))
                  (setcdr item (copy-marker (cdr item))))))))))
      index))
  (advice-add 'treemacs--get-imenu-index :around
              #'treemacs-imenu-positions-to-markers))

;;
;; Git
;;

;; Git integration
;; NOTE: `:bind' is what makes this deferred. Without an autoload-generating
;; keyword, use-package loaded magit at startup and `forge' followed it via
;; `:after' -- together ~1.4s, plus emacsql/closql, for something not needed
;; until the first git command.
(use-package magit
  :bind (("C-x g" . magit-status)
         ("C-x M-g" . magit-dispatch))
  :config
  (setq magit-display-buffer-function 'magit-display-buffer-same-window-except-diff-v1) ;; open magit buffer in same window: https://magit.vc/manual/magit/Switching-Buffers.html#index-magit_002ddisplay_002dbuffer_002dfunction
  )

;; Git forge (GitHub) integration: https://magit.vc/manual/forge/
(use-package forge
  :after magit)

;; Show PR comments in buffer: https://github.com/gkfabs/tether
(use-package tether
  :after (magit forge)
  :vc (:url "https://github.com/gkfabs/tether.git" :rev :newest)
  :hook (after-init . global-tether-mode)
  ;; Don't put a prefix map in the command position of :bind: for a
  ;; deferred package use-package generates (autoload #'tether-prefix-map
  ;; "tether" nil t) guarded by fboundp -- nil for defvar-keymaps, so
  ;; pressing the key autoloads tether.elc and errors with "failed to
  ;; define function tether-prefix-map". Bind the keymap object after load.
  :config
  (define-key tether-mode-map (kbd "C-c t") tether-prefix-map))

;; GitHub Permalink at Point (what I was using github.el for):
;; NOTE: `:commands', not `:after magit' -- these are useful without magit
;; loaded, and magit itself is deferred now.
(use-package git-link
  :commands (git-link git-link-commit git-link-homepage))

;; Handle diff3 in the editor. Enable only for files that actually contain
;; conflict markers rather than every prog-mode buffer.
(use-package smerge-mode
  :ensure nil ;; built-in
  ;; :init, not :config -- the hook fires before smerge-mode itself is loaded,
  ;; so the function has to exist at startup. `smerge-mode' is autoloaded.
  :init
  (defun smerge-mode-if-conflicted ()
    "Enable `smerge-mode' if the buffer contains conflict markers."
    (save-excursion
      (goto-char (point-min))
      (when (re-search-forward "^<<<<<<< " nil t)
        (smerge-mode 1))))
  :hook (find-file . smerge-mode-if-conflicted))

;;
;; Major+minor modes
;;

;; spellchecking
;; NOTE: the feature is `flyspell'; `flyspell-mode' and `flyspell-prog-mode' are
;; commands, not features, so they must not be used as `use-package' names.
;; NOTE: the hooks are guarded on `buffer-file-name'. Without the guard,
;; `*scratch*' (lisp-interaction-mode, hence prog-mode) turned flyspell on during
;; startup, which spawns an ispell subprocess before the first frame is drawn.
;; Spellchecking a non-file buffer was never the intent anyway.
(use-package flyspell
  :ensure nil
  :defer t
  :custom
  (flyspell-issue-message-flag nil) ;; allegedly improves performance
  :preface
  (defun flyspell-mode-if-file ()
    "Enable `flyspell-mode' when the buffer is visiting a file."
    (when buffer-file-name (flyspell-mode 1)))
  (defun flyspell-prog-mode-if-file ()
    "Enable `flyspell-prog-mode' when the buffer is visiting a file."
    (when buffer-file-name (flyspell-prog-mode)))
  :config
  (define-key flyspell-mouse-map [down-mouse-3] #'flyspell-correct-word)
  (define-key flyspell-mouse-map [mouse-3] #'undefined)
  :hook
  ((text-mode . flyspell-mode-if-file)   ;; spellcheck prose
   (prog-mode . flyspell-prog-mode-if-file))) ;; spellcheck comments and strings only

;; Hook the minor mode into editing buffers rather than using yas-global-mode,
;; which loads all of yasnippet at startup. Same practical coverage -- org-mode
;; derives from text-mode -- without the eager load.
(use-package yasnippet
  :hook ((prog-mode text-mode) . yas-minor-mode))

;; major mode for working with YAML files: https://github.com/yoshiki/yaml-mode
;; NOTE: every language mode below uses `:mode'/`:interpreter' rather than
;; `:config' + `add-to-list'. Same file associations, but the package only loads
;; when a matching file is opened instead of at startup.
(use-package yaml-mode
  :mode ("\\.ya?ml\\'" "\\.yml\\'")
  :hook (yaml-mode . (lambda () (setq tab-width 2 standard-indent 2))))

;; major mode for Rust: https://github.com/rust-lang/rust-mode
;; With `rust-mode-treesitter-derive' set, this package derives `rust-mode'
;; from the built-in `rust-ts-mode' (needs the rust grammar, see AGENTS.md), so
;; .rs files get treesitter fontification plus the package extras (cargo compile
;; commands, rust-rustfmt).  The default is nil (derive from `prog-mode').
(use-package rust-mode
  :mode "\\.rs\\'"
  ;; Read when rust-mode.el loads to pick the parent mode, so it must be set
  ;; before the load: :init, not :custom/:config.
  :init (setq rust-mode-treesitter-derive t)
  :hook (rust-mode . (lambda () (setq tab-width 4 standard-indent 4))))

;; major mode for working with Golang: https://github.com/dominikh/go-mode.el
(use-package go-mode
  :mode "\\.go\\'")

;; quickly run Go unit tests:
(use-package gotest
  :after go-mode)

;; integrate flymake and golangci-lint: https://github.com/storvik/flymake-golangci
(use-package flymake-golangci
  :after go-mode
  :vc (:url "https://github.com/storvik/flymake-golangci.git" :rev :newest)
  :hook ((eglot-managed-mode . (lambda ()
                                 (when (derived-mode-p '(go-mode go-ts-mode))
                                   (flymake-golangci-load-backend)))) ;; using flymake-golangci with eglot
         ((go-mode go-ts-mode) . flymake-golangci-load-backend) ;; using flymake-golangci with go-mode
         ))

;; major mode for typescript: https://github.com/emacs-typescript/typescript.el
(use-package typescript-mode
  :mode "\\.ts\\'")

(use-package dockerfile-mode ;; Syntax highlighting for Dockerfiles: https://github.com/spotify/dockerfile-mode
  ;; matches Dockerfile, Dockerfile.dev, path/to/Dockerfile, *.dockerfile
  :mode ("\\.dockerfile\\'" "\\(?:\\`\\|/\\)Dockerfile\\(?:\\.[^/]*\\)?\\'"))

(use-package fish-mode ;; https://github.com/wwwjfy/emacs-fish
  :mode "\\.fish\\'"
  :interpreter "fish")

(use-package paredit ;; Lisp programming conveniences: http://paredit.org/
  :hook ((emacs-lisp-mode lisp-mode lisp-interaction-mode clojure-mode cider-repl-mode) . paredit-mode))

(use-package rainbow-delimiters ;; Make reading nested parens easier: https://github.com/Fanael/rainbow-delimiters
  :hook ((prog-mode) . rainbow-delimiters-mode))

(use-package terraform-mode ;; Major mode for Hashicorp Terraform: https://github.com/hcl-emacs/terraform-mode
  :mode ("\\.tf\\'" "\\.tfvars\\'"))

;; protobuf support
(use-package protobuf-mode
  :mode "\\.proto\\'")

;; customize built-in python.el
(use-package python
  :ensure nil
  :defer t
  :custom
  (python-indent-offset 4)
  ;; NOTE: `:preface', not `:config' -- `pyvenv' below and M-x both need this
  ;; function to exist before python.el is loaded, and python.el is deferred now.
  :preface
  (defun set-python-shell-interpreter-ipython ()
    "Point `python-shell-interpreter' at ipython, with autoloads, if available."
    (interactive)
    (when-let ((found (locate-file "ipython" (reverse exec-path) exec-suffixes 1))) ;; don't use `executable-find' because I want to use local ipython bin first
      (setq python-shell-interpreter found
            python-shell-interpreter-args (concat "--no-confirm-exit --simple-prompt --InteractiveShell.display_page=True --InteractiveShell.autosuggestions_provider=None -i " user-emacs-directory "autoload.ipy"))))
  :init
  ;; only sets variables, so it is safe (and cheap) to run before python loads
  (set-python-shell-interpreter-ipython)
  :config
  ;; open python shell in same window
  (add-to-list 'display-buffer-alist
               '((lambda (buffer-name action)
                   (string-match-p "*Python*" buffer-name))
                 (display-buffer-same-window))))

(use-package pyvenv
  :after python
  :config
  ;; update python shell to use project-local ipython
  (add-to-list 'pyvenv-post-activate-hooks #'set-python-shell-interpreter-ipython))

(use-package pyvenv-auto
  :after pyvenv)

;; markdown-mode: https://jblevins.org/projects/markdown-mode/
(use-package markdown-mode
  :mode ("README\\.md\\'" . gfm-mode)
  :init
  (if-let ((found (executable-find "pandoc")))
      ;; No -s: markdown-mode only adds `markdown-xhtml-header-content' to
      ;; fragments, not to standalone documents.
      (setq markdown-command (list found "--quiet" "--from=gfm" "--to=html5"
                                   "--syntax-highlighting=none"))
    (message "'pandoc' not found, markdown rendering not available."))
  ;; Render ```mermaid fences in the browser preview. Pinned to an exact version
  ;; with an SRI hash (mermaid's ESM build lazy-loads chunks, which SRI cannot
  ;; cover, so this uses the single-file build). To upgrade, re-hash the file:
  ;;   curl -fsS https://cdn.jsdelivr.net/npm/mermaid@VER/dist/mermaid.min.js \
  ;;     | openssl dgst -sha384 -binary | openssl base64 -A
  ;; pandoc emits <pre class="mermaid"><code>, cmark <pre><code class="language-mermaid">;
  ;; mermaid needs the diagram source as the text of the <pre> itself.
  (setq markdown-xhtml-header-content "
<script src=\"https://cdn.jsdelivr.net/npm/mermaid@12.3.0/dist/mermaid.min.js\"
        integrity=\"sha384-HHW54r639fK42Ip0coGF3mz8oSiGn0eEoWNTLs75X7H63pLSDBa0Tqs0RwGmLlXE\"
        crossorigin=\"anonymous\"></script>
<script>
document.addEventListener('DOMContentLoaded', () => {
  document.querySelectorAll('pre.mermaid > code, pre > code.language-mermaid').forEach((code) => {
    const pre = code.parentElement;
    pre.className = 'mermaid';
    pre.textContent = code.textContent;
  });
  mermaid.initialize({ startOnLoad: false, theme: 'default' });
  mermaid.run();
});
</script>
"))

;; lua editing: https://github.com/immerrr/lua-mode
(use-package lua-mode
  :mode "\\.lua\\'"
  :interpreter "lua")

;; Mermaid diagrams: https://github.com/abrochard/mermaid-mode
(use-package mermaid-mode
  :mode ("\\.mmd\\'" "\\.mermaid\\'"))

;;
;; Org mode
;;

;; Org mode: https://orgmode.org/
(use-package org
  ;; NOTE: `:preface', not `:config' -- `:hook' below references this function, and
  ;; use-package would otherwise generate an autoload for it pointing at `org.el',
  ;; where it does not live.
  :preface
  (defun org-align-tables-on-save ()
    "Arrange for org tables in the current buffer to be realigned before each save.
Installs a buffer-local `before-save-hook'; a global one would run
`org-table-map-tables' in every buffer of every mode on every save."
    (add-hook 'before-save-hook
              (lambda () (org-table-map-tables #'org-table-align t))
              nil t))
  :init
  ;; NOTE: both of these must be set before org loads -- org consults them at
  ;; load time. The defaults are expensive: `ol-gnus' drags in the whole Gnus
  ;; tree (~0.8s) for link types I don't use, and the default export backends
  ;; pull `ox-odt' and `ox-icalendar'. `ox-md' is kept because it is explicitly
  ;; configured below, and it derives from `ox-html', so html stays too.
  ;; `ol-eww' is deliberately absent: it requires `eww', which requires `mm-url',
  ;; which drags in Gnus (~0.5s on the first org file opened). It is loaded from
  ;; `:config' below once eww is actually in use instead.
  (setq org-modules '(ol-docview ol-info ol-doi)
        org-export-backends '(ascii html latex md))
  (setq org-todo-keywords '("TODO" "IN PROGRESS" "|" "DONE" "DEFERRED" "DELEGATED") ;; Update TODO states
        org-log-done t
        org-preview-latex-default-process 'dvisvgm
        org-confirm-babel-evaluate nil
        org-src-tab-acts-natively nil
        org-startup-with-inline-images t
        org-attach-use-inheritance t
        ;; NOTE: `showall', not org 9.8's default `showeverything' -- both open files
        ;; fully expanded, but `showeverything' also skips `:VISIBILITY:' properties,
        ;; so the meeting-prep `* Run Log' headings would not start folded.
        org-startup-folded 'showall)
  :config
  ;; org link support for EWW buffers, without paying for eww/Gnus up front.
  ;; Runs immediately if eww is already loaded, otherwise on first eww use.
  (with-eval-after-load 'eww (require 'ol-eww))
  ;; setup org-agenda
  ;; NOTE: recurse only under an explicit set of roots. Org re-expands every
  ;; directory entry on each call to `org-agenda-files' and agenda generation calls
  ;; it repeatedly, so entry count matters; walking all of `org-directory' produced
  ;; ~220 entries, 186 of them under `data/' (the org-attach store, which holds no
  ;; TODOs). Roots must be recursed rather than listed flat -- `areas/' nests
  ;; per-person and per-meeting subdirectories two deep. `data/', `archived/' and
  ;; dot-directories are excluded by never being roots. A new top-level directory
  ;; must be added to `agenda-roots' by hand.
  (let* ((org-dir (file-truename org-directory))
         (agenda-roots '("projects" "areas" "dailies" "resources")))
    (setq org-agenda-files
          (cons org-dir
                (mapcan
                 (lambda (root)
                   (let ((dir (expand-file-name root org-dir)))
                     (when (file-directory-p dir)
                       (cons dir
                             (seq-filter #'file-directory-p
                                         (directory-files-recursively dir "" t))))))
                 agenda-roots))))
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((python . t)
     (shell . t)
     (go . t)
     (mermaid . t)))
  ;; make bolded text appear red
  (add-to-list 'org-emphasis-alist
               '("*" (:foreground "red")))
  ;; make underlined text appear orange
  (add-to-list 'org-emphasis-alist
               '("_" (:foreground "orange")))
  ;; make italic text appear green
  (add-to-list 'org-emphasis-alist
               '("/" (:foreground "green")))
  ;; configure attachment directory (absolute)
  (setq org-attach-id-dir (concat (file-truename org-directory) "/data/"))
  ;; configure archival (absolute)
  (setq org-archive-location (concat (file-truename org-directory) "/archived/%s::"))
  ;; open org in ~/org directory in same window
  ;; NOTE: guard on `buffer-file-name' -- a buffer named *.org need not be
  ;; visiting a file (indirect and export buffers), and `string-match-p' on nil
  ;; signals. Compare with `file-in-directory-p' against the resolved path
  ;; rather than matching org-directory as a regexp; ~/org is a symlink.
  (add-to-list 'display-buffer-alist
               '((lambda (buffer-name _action)
                   (when-let* (((string-match-p "\\.org\\'" buffer-name))
                               (buffer (get-buffer buffer-name))
                               (file (buffer-file-name buffer)))
                     (file-in-directory-p file (file-truename org-directory))))
                 (display-buffer-same-window)))
  ;; display org-agenda in same window vs. closing others+splitting
  (add-to-list 'display-buffer-alist
               '("\\*Agenda Commands\\*" (display-buffer-same-window)))
  (add-to-list 'display-buffer-alist
               '("\\*Org Agenda\\*" (display-buffer-same-window)))
  (add-to-list 'display-buffer-alist
               '("\\*Org Select\\*" (display-buffer-same-window)))
  (add-to-list 'display-buffer-alist
               '("Calendar" (display-buffer-same-window))) ;; not technically org, but I usually use it w/ org
  :hook
  ;; disable electric-indent-mode for org (annoying with lists
  (org-mode . (lambda ()
                (electric-indent-local-mode -1)))
  ;; auto-format all tables on save
  (org-mode . org-align-tables-on-save))

(use-package ox-md ;; markdown backend for org-mode
  :after org
  :ensure nil)

(use-package ob-go ;; org-babel support for Go: https://github.com/pope/ob-go
  :after org)

;; Mermaid diagrams in org-mode: https://github.com/arnm/ob-mermaid
(use-package ob-mermaid
  :after org)

;; retrieve web pages as org files: https://github.com/alphapapa/org-web-tools
;; NOTE: `:commands', not `:after org' -- this package pulls in `eww'/`shr' and
;; (transitively) Gnus, so loading it with org made every org file open pay for
;; it. The org-roam "w" capture template requires it on demand instead.
(use-package org-web-tools
  :commands (org-web-tools-insert-link-for-url
             org-web-tools-insert-web-page-as-entry
             org-web-tools-read-url-as-org
             org-web-tools-convert-links-to-page-entries)
  :custom
  (org-web-tools-pandoc-sleep-time 5.0)) ;; 25x longer than default

;; org-roam: https://www.orgroam.com/
;; NOTE: `:defer t' + `:bind', not `:after (org org-web-tools)'. With org itself
;; deferred, `:after' meant the C-c n bindings below did not exist until
;; something else happened to load org first. org-roam requires org on load, and
;; the "w" capture template's `org-web-tools--url-as-readable-org' is required
;; explicitly in `:config' since it is not autoloaded.
(use-package org-roam
  :defer t
  :init
  ;; NOTE: `org-roam-directory' is set in `:config', not here -- `org-directory'
  ;; is defined by org.el, which is no longer loaded when this `:init' runs.
  (setq org-roam-file-exclude-regexp '("data/" "archived/" "#recycle/" "docs/superpowers/fixtures/") ;; exclude special directories and skill-test fixtures
        org-roam-dailies-directory "dailies/"
        org-roam-completion-everywhere t ;; automatically autocomplete links for notes
        ;; Templates include a top-level heading so we can attach files using org-attach, which doesn't seem to work without a heading
        org-roam-capture-templates '(("d" "default" plain "* ${title}\n%?"
                                      :target (file+head "${directory}/${slug}.org"
                                                         "#+title: ${title}\n")
                                      :unnarrowed t
                                      :empty-lines 1)
                                     ("p" "project" plain "* ${title}\n%?"
                                      :target (file+head "projects/${slug}.org"
                                                         "#+title: ${title}\n#+filetags: :projects:\n")
                                      :unnarrowed t
                                      :empty-lines 1)
                                     ("a" "area" plain "* ${title}\n%?"
                                      :target (file+head "areas/${slug}.org"
                                                         "#+title: ${title}\n#+filetags: :areas:\n")
                                      :unnarrowed t
                                      :empty-lines 1)
                                     ("r" "resource" plain "* ${title}\n%?"
                                      :target (file+head "resources/${slug}.org"
                                                         "#+title: ${title}\n#+filetags: :resources\n")
                                      :unnarrowed t
                                      :empty-lines 1)
                                     ("b" "book (resource)" plain "* ${title}\n%?"
                                      :target (file+head "resources/${slug}.org"
                                                         "#+title: ${title}\n#+author: ${author}\n#+edition: ${edition}\n#+publisher: ${publisher}\n#+year: ${year}\n#+created: %U\n#+filetags: :book:resources:\n")
                                      :unnarrowed t
                                      :empty-lines 1)
                                     ;; NOTE: `require' inline -- `org-web-tools'
                                     ;; is deferred and this is a private
                                     ;; function, so it has no autoload.
                                     ("w" "website (resource, capture page)" plain "%(progn (require 'org-web-tools) (org-web-tools--url-as-readable-org \"${ref}\"))"
                                      :target (file+head "resources/${slug}.org"
                                                         "#+title: ${title}\n#+filetags: :website:resources:\n")
                                      :unnarrowed t
                                      :empty-lines 1)
                                     ("l" "website (resource, link only)" plain "* ${title}\n\nLink: ${ref}\n%?"
                                      :target (file+head "resources/${slug}.org"
                                                         "#+title: ${title}\n#+filetags: :website:resources:\n")
                                      :unnarrowed t
                                      :empty-lines 1)
                                     ;; Recipe template: prompts interactively for
                                     ;; servings/prep/cook via the ${...} fill-ins,
                                     ;; skeleton with Ingredients/Instructions.
                                     ("R" "recipe (resource)" plain "* ${title}\n%?\n** Ingredients\n- [ ] \n** Instructions\n1. "
                                      :target (file+head "resources/${slug}.org"
                                                         "#+title: ${title}\n#+servings: ${servings}\n#+prep_time: ${prep time}\n#+cook_time: ${cook time}\n#+created: %U\n#+filetags: :recipe:resources:\n")
                                      :unnarrowed t
                                      :empty-lines 1)
                                     ("i" "person (area)" plain "* ${title}\n%?"
                                      :target (file+head "areas/${slug}.org"
                                                         "#+title: ${title}\n#+company: ${company}\n#+filetags: :person:areas:\n")
                                      :unnarrowed t
                                      :empty-lines 1)))
  :config
  ;; file-truename required since ~/org is often a symlink. Set before
  ;; `org-roam-db-autosync-mode', which reads it.
  (setq org-roam-directory (file-truename org-directory))
  (require 'org-roam-dailies) ;; Ensure the keymap is available
  (org-roam-db-autosync-mode)

  ;; add #+filetags: to org-node-find
  (setq org-roam-node-display-template
        (concat (propertize "${tags} " 'face 'org-tag)
                "${title}"))

  ;; open capture buffers in same window
  (add-to-list 'display-buffer-alist
             '((lambda (buffer-name action)
                 (and (string-prefix-p "CAPTURE-" buffer-name)
                      (string-match-p "\\.org\\'" buffer-name)))
               (display-buffer-same-window)))

  :bind
  (("C-c n l" . org-roam-buffer-toggle)
   ("C-c n f" . org-roam-node-find)
   ("C-c n i" . org-roam-node-insert)
   :map org-mode-map
   ("C-M-i"    . completion-at-point))
  :bind-keymap
  ("C-c n d" . org-roam-dailies-map))

;; Read EPUB from emacs: https://depp.brause.cc/nov.el/
;; NOTE: `:mode', not `:config' + `auto-mode-alist'. nov requires `org' at load
;; time, so an eagerly loaded nov was the single most expensive thing in startup
;; (~1.2s, most of it org and org's module chain). The display rule needs no
;; nov symbols, so it is set unconditionally below.
(use-package nov
  :mode ("\\.epub\\'" . nov-mode))

;; open ebook in same window
(add-to-list 'display-buffer-alist
             '("\\.\\(epub\\|pdf\\|mobi\\|azw3\\|djvu\\)\\'"
               (display-buffer-same-window)))

;; Highlight and annotate text and org files: https://github.com/nobiot/org-remark
;; NOTE: split into two forms deliberately. `org-remark-global-tracking' requires
;; nothing, while `org-remark' itself requires `org' and `org-id'. Only the
;; tracking half is loaded at startup: its `find-file-hook' entry
;; (`org-remark-auto-on') requires `org-remark' on demand, the first time a file
;; that actually has marginal notes is opened. The previous `:hook after-init'
;; forced the whole thing -- and org with it -- on every startup.
(use-package org-remark-global-tracking
  :ensure org-remark
  :custom
  (org-remark-notes-file-name #'org-remark-notes-file-name-function) ;; since my ~/org is a flat structure with a lot of files, keep notes separate
  :config
  ;; automatically enable org-remark when a file with notes is opened
  (org-remark-global-tracking-mode +1))

(use-package org-remark
  :defer t
  :bind
  (("C-c m m" . org-remark-mark)
   ("C-c m l" . org-remark-mark-line)
   :map org-remark-mode-map
   ("C-c m o" . org-remark-open)
   ("C-c m ]" . org-remark-view-next)
   ("C-c m [" . org-remark-view-prev)
   ("C-c m r" . org-remark-remove)
   ("C-c m d" . org-remark-delete))
  :config
  ;; add magenta highlighter
  (org-remark-create "magenta-highlighter"
                     '(:background "dark magenta")
                     '(CATEGORY "important")))

;; Extensions for Info-mode, EWW, and NOV.el (EPUB) respectively. Each is
;; `:after' its host mode, so none of them load until that mode is used.
(use-package org-remark-info :ensure org-remark :after info :config (org-remark-info-mode +1))
(use-package org-remark-eww  :ensure org-remark :after eww  :config (org-remark-eww-mode +1))
(use-package org-remark-nov  :ensure org-remark :after nov  :config (org-remark-nov-mode +1))

;;
;; LSP: eglot+dape
;;

(use-package eglot
  :ensure nil
  :defer t ;; loaded by the `prog-mode' hook below
  :custom
  ;; (eglot-events-buffer-size 0)          ;; disable eglot events buffer
  (eldoc-echo-area-prefer-doc-buffer t) ;; prefer eldoc buffer, if visible
  ;; NOTE: `:preface' -- `dape' expands this macro in its own `:config', so it
  ;; has to exist whether or not eglot itself has loaded yet, and the hook
  ;; function has to be autoload-free for `:hook' to keep eglot deferred.
  :preface
  (defun eglot-ensure-if-file ()
    "Start eglot for the current buffer if it is visiting a file.
Guarded because `*scratch*' is `lisp-interaction-mode', hence prog-mode:
an unguarded `eglot-ensure' there loaded eglot (and dape via `:after')
during startup to look up a server for a buffer that has no file."
    (when buffer-file-name (eglot-ensure)))
  (defmacro add-server-program-if-found (exec append &rest forms)
    "Add FORMS to `eglot-server-programs' when EXEC is on `exec-path'.

FORMS is evaluated with `command' anaphorically bound to the absolute
path of EXEC, so it can be spliced into the server invocation.  If
APPEND is non-nil the entry goes to the end of the list, otherwise the
front.  Does nothing but log when EXEC is not found."
    `(if-let* ((command (locate-file ,exec exec-path exec-suffixes 1)))
         (add-to-list
          'eglot-server-programs
          ,@forms ,append)
       (message "Not adding to eglot-server-programs, %s not found" ,exec)))
  :config
  ;; NOTE: these calls stay in `:config', not `:preface'. use-package wraps
  ;; `:preface' in `eval-and-compile', which macro-expands the body eagerly at
  ;; load time -- before `eglot-server-programs' exists.
  (add-server-program-if-found "autotools-language-server" t
                               `((makefile-mode makefile-bsdmake-mode) ,command))
  (add-server-program-if-found "sql-language-server" t
                               `((sql-mode) ,command "up" "--method" "stdio"))
  ;; Rust: eglot ships ((rust-ts-mode rust-mode) "rust-analyzer") built-in;
  ;; nothing to register.  eglot-ensure-if-file below covers .rs files once
  ;; rust-analyzer is on `exec-path' (inherited from the login shell PATH).
  :hook
  ;; prog-mode only: no server is configured for org or markdown, so including
  ;; them just ran a failing server lookup on every file opened.
  (prog-mode . eglot-ensure-if-file)
  (before-save . (lambda ()
                   ;; autoformatting only behaves well for certain modes
                   ;; TODO: having trouble configuring typescript-language-server
                   (when (seq-contains-p '(go-mode
                                           go-ts-mode
                                           rust-mode
                                           rust-ts-mode
                                           terraform-mode
                                           terraform-ts-mode) major-mode)
                     (let ((jsonrpc-default-request-timeout 5))
                       (condition-case nil
                           (eglot-code-action-organize-imports 1)
                         (error nil))
                       (condition-case nil
                           (eglot-format-buffer)
                         (error nil)))))))

;; Debug Adapter Protocol: https://github.com/svaante/dape
(use-package dape
  :after eglot
  :config
  ;; kubebuilder tests take a little bit to start
  (setq dape-request-timeout 30)
  ;; Debug Go file under point
  (add-to-list 'dape-configs
               `(dlv-current-file
                 modes (go-mode go-ts-mode)
                 ensure dape-ensure-command
                 fn dape-config-autoport
                 command "dlv"
                 command-args ("dap" "--listen" "127.0.0.1::autoport")
                 command-cwd ,(lambda () (file-name-directory (buffer-file-name)))
                 port :autoport
                 :type "debug"
                 :request "launch"
                 :mode "debug"
                 :program ,(lambda () (buffer-file-name))))
  ;; Run Go unit test under point: https://github.com/svaante/dape/wiki#go---dlv
  (add-to-list 'dape-configs
               `(dlv-unit-test
                 modes (go-mode go-ts-mode)
                 ensure dape-ensure-command
                 fn dape-config-autoport
                 command "dlv"
                 command-args ("dap" "--listen" "127.0.0.1::autoport")
                 command-cwd dape-cwd-fn
                 port :autoport
                 :type "debug"
                 :request "launch"
                 :mode (lambda () (if (string-suffix-p "_test.go"   (buffer-name)) "test" "debug"))
                 :cwd dape-cwd-fn
                 :program (lambda () (if (string-suffix-p "_test.go"   (buffer-name))
                                         (concat "./" (file-relative-name default-directory (funcall dape-cwd-fn)))
                                       (funcall dape-cwd-fn)))
                 :args (lambda ()
                         (require 'which-func)
                         (if (string-suffix-p "_test.go"   (buffer-name))
                             (when-let* ((test-name (which-function))
                                         (test-regexp (concat "^" test-name "$")))
                               (if test-name `["-test.run" ,test-regexp]
                                 (error "No test selected")))
                           []))))
  ;; Run Jest unit tests in buffer: https://github.com/svaante/dape/wiki#debug-jest-unit-test
  ;; I skip all the extra 'ensure' steps.
  (add-to-list 'dape-configs
               `(jest
                 modes (js-mode js-ts-mode typescript-mode typescript-ts-mode)
                 ensure dape-ensure-command
                 command (lambda ()
                           (if (string-suffix-p ".ts" (buffer-name))
                               "ts-node"
                             "node"))
                 command-cwd dape-command-cwd
                 command-args (,(expand-file-name
                                 (file-name-concat dape-adapter-dir
                                                   "js-debug"
                                                   "src"
                                                   "dapDebugServer.js"))
                               :autoport)
                 port :autoport
                 fn dape-config-autoport
                 :type "pwa-node"
                 :cwd dape-cwd
                 :program "node_modules/.bin/jest"
                 :args (lambda ()
                         (let ((file (dape-buffer-default)))
                           (if file
                               `["--runInBand" "--no-coverage" ,file]
                             (user-error "No file found"))))
                 :sourceMapRenames t
                 :pauseForSourceMap nil
                 :autoAttachChildProcesses t
                 :console "internalConsole"
                 :outputCapture "std"
                 :killBehavior "forceful"))
  ;; Java debugging: https://github.com/svaante/dape?tab=readme-ov-file#java---jdtls-with-java-debug-server-plugin
  ;; Also adding Lombok here, although not related to dape
  ;; See:
  ;; - https://github.com/joaotavora/eglot/discussions/888#discussioncomment-2384693
  ;; - https://github.com/joaotavora/eglot/discussions/868
  ;; - https://github.com/eclipse-jdtls/eclipse.jdt.ls?tab=readme-ov-file#running-from-command-line-with-wrapper-script
  (add-server-program-if-found "jdtls" nil
                               `((java-mode java-ts-mode) .
                                 (,command ,(concat "--jvm-arg=-javaagent:" (expand-file-name (file-name-concat dape-adapter-dir "lombok.jar")))
                                           :initializationOptions
                                           (:bundles [,(expand-file-name (file-name-concat dape-adapter-dir "com.microsoft.java.debug.plugin-0.52.0.jar"))])))))

;;
;; AI
;;

;; Integrate with AI Agents via ACP
;; https://agentclientprotocol.com/get-started/introduction
;; NOTE: the command variables are set in `:config', not `:custom'.
;; `customize-set-variable' loads the file that defines the defcustom, so
;; `:custom' here pulled all of agent-shell (~0.65s) into every startup.
;; `:commands' keeps it deferred until an agent is actually started.
(use-package agent-shell
  :commands (agent-shell
             agent-shell-toggle
             agent-shell-github-start-copilot
             agent-shell-cursor-start-agent)
  :custom
  (agent-shell-context-sources nil) ;; no automatic DWIM context (inserting stuff into the agent-shell buffer, very annoying)
  :config
  (setq agent-shell-github-acp-command '("copilot" "--acp" "--allow-all-tools")
        agent-shell-cursor-acp-command '("agent" "acp" "--yolo" "--trust")
        agent-shell-agent-configs #'my/agent-shell-agent-configs
        agent-shell-session-restore-verbosity 'full)
  :hook (agent-shell-mode . (lambda ()
                              (require 'server)
                              (unless (server-running-p)
                                (server-start)))))

;; Claude Code profiles: each `~/.claude-NAME' directory is a separate account,
;; offered in `M-x agent-shell' next to the stock "Claude" entry (which keeps
;; `CLAUDE_CONFIG_DIR' unset, i.e. `~/.claude'). The profile is baked into the
;; entry's `:client-maker', which agent-shell keeps in the shell's state, so
;; `agent-shell-restart' stays on the same account. Never set the variable to ""
;; or to `~/.claude' (macOS keys the Keychain credential to its value).
(defvar agent-shell-anthropic-claude-environment)
(declare-function agent-shell-default-agent-config-makers "agent-shell")
(declare-function agent-shell-anthropic-make-claude-code-config "agent-shell-anthropic")
(declare-function agent-shell-anthropic-make-claude-client "agent-shell-anthropic")

(defvar my/claude-profile-ignored '("server-commander" "worktrees")
  "Names of `~/.claude-NAME' directories that are not Claude Code profiles.")

(defun my/claude-profile-dirs ()
  "Return an alist of (NAME . ABSOLUTE-DIR) for each `~/.claude-NAME' directory."
  (let (result)
    (dolist (path (directory-files (expand-file-name "~") t "\\`\\.claude-.+\\'"))
      (let ((name (substring (file-name-nondirectory path) (length ".claude-"))))
        (when (and (file-directory-p path)
                   (not (member name my/claude-profile-ignored)))
          (push (cons name path) result))))
    (sort result (lambda (a b) (string< (car a) (car b))))))

(defun my/claude-profile-config (name dir)
  "Return the Claude Code agent config for profile NAME.\nDIR is the absolute `CLAUDE_CONFIG_DIR' for it."
  (let ((label (format "Claude (%s)" name)))
    (map-insert
     (map-insert
      (map-insert (agent-shell-anthropic-make-claude-code-config)
                  :identifier (intern (concat "claude-code-" name)))
      :mode-line-name label)
     :client-maker
     (lambda (buffer)
       (let ((agent-shell-anthropic-claude-environment
              (append agent-shell-anthropic-claude-environment
                      (list (concat "CLAUDE_CONFIG_DIR=" dir)))))
         (agent-shell-anthropic-make-claude-client :buffer buffer))))))

(defun my/agent-shell-agent-configs ()
  "Return the default agent configs plus one Claude entry per profile.
Called by agent-shell on every access, so new profile directories show up
without restarting Emacs."
  (mapcan (lambda (maker)
            (cons maker
                  (when (eq maker #'agent-shell-anthropic-make-claude-code-config)
                    (mapcar (lambda (profile)
                              (let ((name (car profile)) (dir (cdr profile)))
                                (lambda () (my/claude-profile-config name dir))))
                            (my/claude-profile-dirs)))))
          (agent-shell-default-agent-config-makers)))

;; Search, browse, and resume agent-shell transcripts: https://github.com/mrx-xo/agent-recall
;; NOTE: `:hook', not `:config' -- keeps agent-recall deferred until an
;; agent-shell buffer's major mode actually activates, matching how agent-shell
;; itself stays out of startup.
(use-package agent-recall
  :hook (agent-shell-mode . agent-recall-track-sessions)
  :config
  ;; scan the whole home directory for `.agent-shell/transcripts/' dirs, not
  ;; just a fixed set of project roots. Slower to index, but matches intent.
  (setq agent-recall-search-paths '("~"))
  ;; counsel-rg gives live-filtering search, but needs ripgrep on PATH; fall
  ;; back to the dependency-free default otherwise.
  (when (executable-find "rg")
    (setq agent-recall-search-function 'counsel-rg)))

;; Prefix map for agent-shell commands under `C-c a'. The workspace and sidebar
;; READMEs bind into `agent-shell-command-map', but the installed agent-shell
;; does not define it, so it is defined here (before the `:bind' forms below,
;; which need the map to exist).
(defvar-keymap agent-shell-command-map
  :doc "Prefix map for agent-shell commands.")
(global-set-key (kbd "C-c a") agent-shell-command-map)

;; Send just "file:LINE[-LINE]" to the agent, unlike `agent-shell-send-region',
;; which also sends a preview of the text. Uses agent-shell internals.
(declare-function agent-shell--shell-buffer "agent-shell")
(declare-function agent-shell--read-shell-buffer "agent-shell")
(declare-function agent-shell--make-file-link "agent-shell")
(declare-function agent-shell--can-insert-into-prompt-p "agent-shell")
(declare-function agent-shell--prompt-queue-read "agent-shell")
(declare-function agent-shell-prompt-queue "agent-shell")
(declare-function agent-shell-insert "agent-shell")
(declare-function agent-shell-cwd "agent-shell")

(defun agent-shell-send-lines (&optional pick-shell)
  "Send the file name and line(s) at point to `agent-shell'.
Sends the active region's lines, or the current line.  Only the
reference is sent; the agent reads the lines itself.

When PICK-SHELL is non-nil, prompt for which shell buffer to use."
  (interactive)
  (require 'agent-shell)
  (let* ((file (or (buffer-file-name) (user-error "Buffer is not visiting a file")))
         (shell-buffer (or (when pick-shell
                             (agent-shell--read-shell-buffer
                              :prompt "Send lines to shell: "))
                           (agent-shell--shell-buffer)))
         (cwd (with-current-buffer shell-buffer (agent-shell-cwd)))
         (beg (if (use-region-p) (region-beginning) (point)))
         (end (if (use-region-p) (region-end) (point)))
         (line-start (line-number-at-pos beg t))
         ;; A region ending at the start of a line doesn't include that line.
         (line-end (line-number-at-pos
                    (if (and (> end beg) (save-excursion (goto-char end) (bolp)))
                        (1- end)
                      end)
                    t))
         (name (if (file-in-directory-p file cwd) (file-relative-name file cwd) file))
         (text (agent-shell--make-file-link
                :label (if (= line-start line-end)
                           (format "%s:%d" name line-start)
                         (format "%s:%d-%d" name line-start line-end))
                :file file
                :line-start line-start
                :line-end line-end
                :hint "open file")))
    (deactivate-mark)
    (if (agent-shell--can-insert-into-prompt-p :shell-buffer shell-buffer)
        (agent-shell-insert :text text :shell-buffer shell-buffer)
      (with-current-buffer shell-buffer
        (agent-shell-prompt-queue
         (agent-shell--prompt-queue-read :initial (concat text "\n\n")))))))

(defun agent-shell-send-lines-to ()
  "Like `agent-shell-send-lines' but prompt for which shell to use."
  (interactive)
  (agent-shell-send-lines t))

(keymap-set agent-shell-command-map "l" #'agent-shell-send-lines)
(keymap-set agent-shell-command-map "L" #'agent-shell-send-lines-to)
(keymap-set agent-shell-command-map "f" #'agent-shell-send-file)
(keymap-set agent-shell-command-map "F" #'agent-shell-send-file-to)
(keymap-set agent-shell-command-map "r" #'agent-shell-restart)

;; Dedicated tab-bar workspace for agent-shell buffers: https://github.com/gveres/agent-shell-workspace
;; NOTE: not on MELPA, so installed via `:vc'. `:bind' keeps it out of startup
;; until the key is pressed.
;; Same incompatibility as the sidebar below: `agent-shell-workspace--buffer-config'
;; calls `map-elt' on each `agent-shell-agent-configs' entry, which are now maker
;; functions. Its refresh timer then signals `cl-no-applicable-method' repeatedly.
(use-package agent-shell-workspace
  :vc (:url "https://github.com/gveres/agent-shell-workspace.git" :rev :newest)
  :bind (:map agent-shell-command-map
              ("w" . agent-shell-workspace-toggle))
  :config
  (define-advice agent-shell-workspace--buffer-config
      (:around (orig-fn &rest args) resolve-config-makers)
    (let ((agent-shell-agent-configs (agent-shell--resolved-agent-configs)))
      (apply orig-fn args)))
  ;; `agent-shell-buffers' includes agent-shell-sidebar buffers, and the workspace
  ;; shows the first one in the sole window of the new tab. The sidebar sets
  ;; `window-size-fixed' to `width' buffer-locally, so `split-window' fails and
  ;; `display-buffer-in-side-window' silently returns nil: no workspace sidebar.
  ;; Clear it on the main window's buffer first (the sidebar re-applies it itself
  ;; when it is next shown). Also reduce the tab to its main window, since
  ;; pressing `C-c a w' from a sidebar side window would otherwise leave that
  ;; dedicated window as the only one (`no-delete-other-windows').
  (define-advice agent-shell-workspace-sidebar-open
      (:before (&rest _) unfix-main-window-width)
    (with-current-buffer (window-buffer (window-main-window))
      (kill-local-variable 'window-size-fixed)))
  ;; The width variable only takes columns, so derive it from the frame. The
  ;; default is 12% of it, clamped to 28-44 columns; a manual resize is
  ;; remembered as a fraction of the frame and used instead (for this session).
  ;; It is applied when the sidebar opens and whenever the frame *width*
  ;; changes, because Emacs otherwise rescales the side window proportionally
  ;; (a monitor change left it far too wide). Any other size change is taken to
  ;; be a manual resize. That needs the `window-preserved-size' that the
  ;; workspace sets (`preserve-size') cleared, since Emacs refuses to resize a
  ;; window that has one.
  (defvar my/agent-shell-workspace-sidebar-fraction nil
    "Sidebar width as a fraction of the frame width, from the last manual resize.
Nil means use the default share.")
  (defun my/agent-shell-workspace-sidebar-window (frame)
    "Return the workspace sidebar window on FRAME, with its size pin cleared."
    (when-let* ((buf (get-buffer agent-shell-workspace-sidebar-buffer-name))
                (win (get-buffer-window buf frame)))
      (set-window-parameter win 'window-preserved-size nil)
      win))
  (defun my/agent-shell-workspace-fit-sidebar (&optional frame force)
    "Size the workspace sidebar for FRAME (default: selected).
When FRAME's width is unchanged since the last fit, treat a differing sidebar
width as a manual resize and remember it, unless FORCE, which always refits."
    (let* ((frame (or frame (selected-frame)))
           (win (my/agent-shell-workspace-sidebar-window frame))
           (fitted (frame-parameter frame 'my/agent-shell-workspace-fitted-width))
           (applied (frame-parameter frame 'my/agent-shell-workspace-applied-width)))
      (if (and win (not force) (eql fitted (frame-width frame)))
          (unless (eql applied (window-total-width win))
            (setq my/agent-shell-workspace-sidebar-fraction
                  (/ (float (window-total-width win)) (frame-width frame)))
            (set-frame-parameter frame 'my/agent-shell-workspace-applied-width
                                 (window-total-width win)))
        (setq agent-shell-workspace-sidebar-width
              (if my/agent-shell-workspace-sidebar-fraction
                  (max 20 (round (* my/agent-shell-workspace-sidebar-fraction
                                    (frame-width frame))))
                (max 28 (min 44 (round (* 0.12 (frame-width frame)))))))
        (set-frame-parameter frame 'my/agent-shell-workspace-fitted-width
                             (frame-width frame))
        (when win
          (let ((delta (- agent-shell-workspace-sidebar-width
                          (window-total-width win))))
            (unless (zerop delta)
              (window-resize win delta t t)))
          (set-frame-parameter frame 'my/agent-shell-workspace-applied-width
                               (window-total-width win))))))
  (define-advice agent-shell-workspace-sidebar-open
      (:around (orig-fn &rest args) fit-width)
    (my/agent-shell-workspace-fit-sidebar nil t)
    (prog1 (apply orig-fn args)
      (when-let* ((win (my/agent-shell-workspace-sidebar-window (selected-frame))))
        (set-frame-parameter nil 'my/agent-shell-workspace-applied-width
                             (window-total-width win)))))
  (add-hook 'window-size-change-functions #'my/agent-shell-workspace-fit-sidebar)
  (define-advice agent-shell-workspace--setup-layout
      (:before (&rest _) reset-to-main-window)
    (let ((ignore-window-parameters t))
      (select-window (window-main-window))
      (delete-other-windows))))

;; modeline status for agent-shell: https://github.com/ultronozm/agent-shell-attention.el
(use-package agent-shell-attention
  :config
  (agent-shell-attention-mode 1))

;; Project-aware side panel for agent-shell: https://github.com/cmacrae/agent-shell-sidebar
;; NOTE: not on MELPA, so installed via `:vc'; `:bind' defers loading.
;; The sidebar predates agent-shell storing `agent-shell-agent-configs' as maker
;; functions and calls `map-elt' on each entry, which signals
;; `cl-no-applicable-method'. Hand it the realized alists instead.
(use-package agent-shell-sidebar
  :vc (:url "https://github.com/cmacrae/agent-shell-sidebar.git" :rev :newest)
  :bind (:map agent-shell-command-map
              ("s" . agent-shell-sidebar-toggle)
              ("S" . agent-shell-sidebar-toggle-focus))
  :config
  (define-advice agent-shell-sidebar--select-config
      (:around (orig-fn &rest args) resolve-config-makers)
    (let ((agent-shell-agent-configs (agent-shell--resolved-agent-configs)))
      (apply orig-fn args))))

;; Speech-to-text with whisper.cpp: https://github.com/natrys/whisper.el
(use-package whisper
  :vc (:url "https://github.com/natrys/whisper.el" :rev :newest)
  :bind (("C-c v v" . whisper-run)
         ("C-c v f" . whisper-file)
         ("C-c v i" . my/whisper-select-audio-device))
  :init
  (defun my/whisper-select-audio-device ()
    "Pick the audio input for `whisper-run'.
On macOS, devices come from ffmpeg's avfoundation list; elsewhere,
from PulseAudio/PipeWire sources via `pactl' (monitors excluded)."
    (interactive)
    (let* ((darwin (eq system-type 'darwin))
           (devices
            (if darwin
                (let (audio devices)
                  (dolist (line (process-lines-ignore-status
                                 "ffmpeg" "-hide_banner" "-f" "avfoundation"
                                 "-list_devices" "true" "-i" ""))
                    (cond ((string-search "AVFoundation audio devices:" line)
                           (setq audio t))
                          ((string-search "AVFoundation video devices:" line)
                           (setq audio nil))
                          ((and audio
                                (string-match
                                 "\\] \\[\\([0-9]+\\)\\] \\(.+?\\)\\(?:  \\[uid:.*\\)?$"
                                 line))
                           (push (cons (match-string 2 line) (match-string 1 line))
                                 devices))))
                  (nreverse devices))
              (let (name devices)
                (dolist (line (process-lines-ignore-status
                               "pactl" "list" "sources"))
                  (cond ((string-match "^[ \t]*Name: \\(.+\\)$" line)
                         (setq name (match-string 1 line)))
                        ((and name
                              (string-match "^[ \t]*Description: \\(.+\\)$" line))
                         (unless (string-suffix-p ".monitor" name)
                           (push (cons (match-string 1 line) name) devices))
                         (setq name nil))))
                (nreverse devices))))
           (choice (cdr (assoc (completing-read "Audio device: " devices nil t)
                               devices))))
      (setq whisper--ffmpeg-input-device
            (if darwin (concat ":" choice) choice))))
  :config
  (setopt whisper-model "large-v3-turbo"
          whisper-language "en"
          whisper-use-threads (max 4 (/ (num-processors) 2))))

;;
;; Misc.
;;

;; RSS Reader: https://github.com/skeeto/elfeed
(use-package elfeed
  :custom
  (url-queue-timeout 30)
  (elfeed-search-title-max-width 120)
  (elfeed-search-filter "@1-days-ago +unread")
  (elfeed-feeds '(("https://aws.amazon.com/about-aws/whats-new/recent/feed/" aws tech firehose)
                  ("https://aws.amazon.com/blogs/aws/feed/" aws tech)
                  ("https://blog.cloudflare.com/rss" cloudflare tech)
                  ("https://www.docker.com/feed/" docker tech)
                  ("https://kubernetes.io/docs/reference/issues-security/official-cve-feed/feed.xml" tech k8s cve)
                  ("https://kubernetes.io/feed.xml" tech k8s)
                  ("https://go.dev/blog/feed.atom" go tech)
                  ("https://cprss.s3.amazonaws.com/golangweekly.com.xml" go tech)
                  ("https://appliedgo.net/index.xml" go tech)
                  ("https://dave.cheney.net/feed" go tech)
                  ("https://eli.thegreenplace.net/feeds/all.atom.xml" go tech)
                  ("https://benhoyt.com/writings/rss.xml" go tech)
                  ("https://crawshaw.io/atom.xml" go tech)
                  ("https://jerf.org/iri/rss.xml" go tech)
                  ("https://www.alexedwards.net/static/feed.rss" go tech)
                  ("https://peps.python.org/peps.rss" python tech)
                  ("https://blog.python.org/feeds/posts/default" python tech)
                  ("https://www.python.org/downloads/feed.rss" python tech)
                  ("https://pythonspeed.com/atom.xml" python tech)
                  ;;("https://feeds.feedblitz.com/baeldung&x=1" java tech)
                  ;;("https://spring.io/blog.atom" java spring tech)
                  ("https://www.ardanlabs.com/blog/index.xml" tech)
                  ("https://engineering.fb.com/feed/" tech)
                  ("https://github.blog/engineering.atom" tech)
                  ("https://blog.janestreet.com/feed.xml" tech)
                  ("https://hacks.mozilla.org/feed/" tech)
                  ("https://netflixtechblog.com/feed" tech)
                  ;;("https://open.nytimes.com/feed" tech)
                  ;;("https://blogs.nvidia.com/blog/category/generative-ai/feed/" ai tech)
                  ("https://slack.engineering/rss" tech)
                  ("https://engineering.atspotify.com/feed" tech)
                  ("https://stackoverflow.blog/feed" tech)
                  ("https://news.ycombinator.com/rss" tech firehose)
                  ("https://feeds.feedburner.com/TheHackersNews" tech firehose)
                  ("https://feed.infoq.com/" tech)
                  ("https://huggingface.co/blog/feed.xml" tech ai)
                  ;;("https://techcrunch.com/feed/" news tech)
                  ;;("https://www.localfirstnews.com/rss/" tech)
                  ("https://wiredream.com/atom.xml" tech)
                  ("https://passo.uno/posts/index.xml" tech writing)
                  ("https://simonwillison.net/atom/everything/" tech ai)
                  ("https://qntm.org/rss.php" tech)
                  ("http://research.swtch.com/feed.atom" go tech)
                  ;;("https://mastodon.sdf.org/@beejjorgensen.rss" tech)
                  ("https://magazine.sebastianraschka.com/feed" tech ai)
                  ("https://www.allthingsdistributed.com/atom.xml" tech)
                  ("https://www.gilesthomas.com/feed/rss.xml" tech ai python)
                  ("https://sethmlarson.dev/feed" tech python)
                  ("https://commandcenter.blogspot.com/feeds/posts/default?alt=rss" tech go)
                  ("https://rachelbythebay.com/w/atom.xml" tech)
                  ("https://www.masteringemacs.org/feed" tech emacs)
                  ("https://nullprogram.com/feed/" tech)
                  ("https://queue.acm.org/rss/feeds/queuecontent.xml" tech)
                  ("https://www.seangoedecke.com/rss.xml" tech)
                  ("https://funcall.blogspot.com/feeds/posts/default" tech lisp)
                  ("https://blog.christianposta.com/feed.xml" tech)
                  ("https://lobste.rs/rss" tech firehose)
                  ("https://bubbles.town/feed" tech firehose)
                  ("https://antirez.com/rss" tech)
                  ("https://github.blog/feed/" tech github)
                  ("https://brianchambers.substack.com/feed" tech cfa)
                  ("https://developer.mozilla.org/en-US/blog/rss.xml" tech web)
                  ("https://lowendbox.com/feed/" tech)
                  ("https://kagifeedback.org/atom/t/release-notes" tech kagi)
                  ("https://blog.kagi.com/rss.xml" tech kagi)
                  ("https://inside.java/feed.xml" java tech)
                  ("https://feeds.feedburner.com/martinkl" tech)
                  ("https://www.jeffgeerling.com/blog.xml" tech)
                  ("https://www.drehmflight.com/blog-feed.xml" tech drones)
                  ("https://fedoramagazine.org/feed/" tech fedora)
                  ("https://ai.fedoraproject.org/feed/" tech ai fedora)
                  ("https://boristane.com/rss.xml" tech)
                  ("https://www.jamesshore.com/v2/feed" tech)
                  ("https://www.pcloadletter.dev/feed/feed.xml" tech)
                  ("https://jmmv.dev/feed.xml" tech)
                  ("https://thoughtspile.github.io/atom.xml" tech)
                  ("https://blog.lawrencejones.dev/feed.xml" tech)
                  ("https://stanbright.com/feed.xml" tech)
                  ("https://seanvoisen.com/feed.xml" tech)
                  ("https://norikitech.com/rss.xml" tech)
                  ("https://mitchellh.com/feed.xml" tech)
                  ("https://lmno.lol/alvaro/feed" tech emacs)
                  ("https://chriskiehl.com/rss.xml" tech java)
                  ("https://serce.me/feed.xml" tech)
                  ("https://claytonwramsey.com/blog/rss.xml" tech)
                  ("https://endler.dev/rss.xml" tech)
                  ("https://blog.miguelgrinberg.com/feed" tech python)
                  ("https://thisdavej.com/index.xml" tech python rust)
                  ("https://lukasrotermund.de/index.xml" tech)
                  ("https://technicalwriting.dev/rss.xml" tech writing)
                  ("https://notes.billmill.org/blog.atom.xml" tech)
                  ("https://www.jefago.com/feed/atom.xml" tech management)
                  ("https://staysaasy.com/feed.xml" tech management)
                  ("https://shkspr.mobi/blog/feed/atom" tech management)
                  ("https://www.bleepingcomputer.com/feed/" tech)
                  ("https://daniel.haxx.se/blog/feed/" tech)
                  ("https://www.wheresyoured.at/rss/" tech)
                  ("https://www.lighthousenewsletter.com/feed" tech ai)
                  ("https://lethain.com/feeds.xml" tech management)
                  ("https://abcnews.go.com/abcnews/topstories" news firehose)
                  ("https://feeds.bbci.co.uk/news/world/rss.xml" news world firehose)
                  ("https://moxie.foxnews.com/google-publisher/latest.xml" news firehose)
                  ("https://www.wcnc.com/feeds/syndication/rss/news" news clt firehose)
                  ("https://news.kagi.com/world.xml" news world firehose)
                  ("https://news.kagi.com/usa.xml" news usa firehose)
                  ("https://news.kagi.com/business.xml" news business firehose)
                  ("https://news.kagi.com/tech.xml" news tech firehose)
                  ("https://news.kagi.com/science.xml" news science firehose)))
  :config
  ;; function to open entries in another window: https://github.com/skeeto/elfeed/pull/383/commits/9c15ba2549f31a484953964e33114d7833348569
  (defun elfeed-entry-other-window ()
    "In elfeed-search mode, open elfeed entry in the other window
if other window is present, else sensibly splits the frame if
there is only a single window and opens the elfeed entry in the
other window."

    (interactive)
    (if (get-buffer "*elfeed-search*")
        (progn
	      (split-window-sensibly (selected-window))
	      (switch-to-buffer-other-window "*elfeed-search*")
	      (call-interactively #'elfeed-search-show-entry)
	      (other-window 1)
	      (forward-line))
      (message "Start elfeed first!")))
  :bind
  (("C-c r" . elfeed)
   :map elfeed-search-mode-map
   ("o" . elfeed-entry-other-window)))

;;
;; Window and buffer management
;;

;; quickly cycle buffers
(global-set-key (kbd "M-[") 'previous-buffer)
(global-set-key (kbd "M-]") 'next-buffer)

;; quickly swap between windows
(windmove-default-keybindings)
(setq windmove-wrap-around nil)

;; See "Recommended Settings": https://www.masteringemacs.org/article/demystifying-emacs-window-manager
(setq switch-to-buffer-in-dedicated-window 'pop
      switch-to-buffer-obey-display-actions t)

;;
;; Other customizations
;;

(defun copy-buffer-file-path ()
  "Copy the current buffer's file path to the kill ring."
  (interactive)
  (if-let* ((filename (buffer-file-name))
            (filename-absolute (expand-file-name filename)))
      (progn
        (kill-new filename-absolute)
        (message "Copied to kill ring: %s" filename-absolute))
    (message "Buffer is not visiting a file")))

(defun copy-project-path ()
  "Copy the current project's root directory to the kill ring."
  (interactive)
  (if-let* ((current (project-current))
            (project-root-absolute (expand-file-name (project-root current))))
      (progn
        (kill-new project-root-absolute)
        (message "Project root copied to kill ring: %s" project-root-absolute))
    (message "Not in a project")))

;; configure TRAMP: https://www.gnu.org/software/tramp/
(use-package tramp
  :ensure nil ;; included with Emacs
  :defer t ;; autoloaded by the remote file name handler
  :config
  ;; Add remote path to TRAMP path
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path))

;; Disable startup splash screen
(setq inhibit-splash-screen t
      inhibit-startup-message t)

;; enable line wrap
(global-visual-line-mode t)

;; show line numbers
(global-display-line-numbers-mode t)

;; show column numbers in status bar
(setq column-number-mode t)

;; add closing brackets & parens
(electric-pair-mode t)

;; add ruler
(setq display-fill-column-indicator-column 80) ;; default
(add-hook 'java-mode-hook (lambda () (setq-local display-fill-column-indicator-column 100))) ;; java
(add-hook 'prog-mode-hook #'display-fill-column-indicator-mode)

;; Treat snake_case as one word
(global-superword-mode 1)

;; Load secrets with Emacs' built-in GPG support
;; See: https://www.masteringemacs.org/article/keeping-secrets-in-emacs-gnupg-auth-sources

(defun load-if-exists (f)
  "Load file F if it exists.  F is expanded to an absolute path."
  (when-let* ((expanded (expand-file-name f))
              (exists (file-exists-p expanded)))
	(load-file expanded)))

;; early-init.el nils out `file-name-handler-alist' for the duration of startup;
;; decrypting this file needs the epa handler back, and `emacs-startup-hook' has
;; not run yet at this point. Rebind rather than depend on load order.
(let ((file-name-handler-alist (if (boundp 'early-init--file-name-handler-alist)
                                   early-init--file-name-handler-alist
                                 file-name-handler-alist)))
  (load-if-exists "~/.emacs.d/secrets.el.gpg"))

;; Load Custom's own settings (see `custom-file' at the top of this file).
;; Loaded late so anything set explicitly in init.el wins.
(load-if-exists custom-file)

;; Auto-refresh dired on file change
(add-hook 'dired-mode-hook 'auto-revert-mode)

;; quickly swap from horizontal to vertical split & vice-versa
;; copied from here: https://stackoverflow.com/questions/14881020/emacs-shortcut-to-switch-from-a-horizontal-split-to-a-vertical-split-in-one-move
;; adapted to work with treemacs
(defun toggle-window-split ()
  (interactive)
  (let* ((content-windows
          (seq-remove (lambda (w)
                        (and (fboundp 'treemacs-is-treemacs-window?)
                             (treemacs-is-treemacs-window? w)))
                      (window-list)))
         (n (length content-windows)))
    (when (= n 2)
      (let* ((this-win (if (memq (selected-window) content-windows)
                           (selected-window)
                           (car content-windows)))
             (other-win (car (seq-remove (lambda (w) (eq w this-win)) content-windows)))
             (this-buf (window-buffer this-win))
             (other-buf (window-buffer other-win))
             (this-edges (window-edges this-win))
             (other-edges (window-edges other-win))
             (this-is-2nd (not (and (<= (car this-edges) (car other-edges))
                                    (<= (cadr this-edges) (cadr other-edges)))))
             (splitter (if (= (car this-edges) (car other-edges))
                           'split-window-horizontally
                           'split-window-vertically)))
        (delete-window other-win)
        (select-window this-win)
        (let ((new-win (funcall splitter)))
          (if this-is-2nd
              (progn
                (set-window-buffer this-win other-buf)
                (set-window-buffer new-win this-buf)
                (select-window new-win))
              (set-window-buffer this-win this-buf)
              (set-window-buffer new-win other-buf)
              (select-window this-win)))))))

(global-set-key (kbd "C-x |") 'toggle-window-split)

;; allow undo + redo of window layout changes with C-c <left> and C-c <right>
(winner-mode 1)

;; undelete frames with M-x undelete-frame
(undelete-frame-mode 1)

;; remember window configurations used in every tab
(tab-bar-history-mode 1)

;; General "improved" defaults from: https://git.sr.ht/~technomancy/better-defaults
;; See also: https://idiomdrottning.org/bad-emacs-defaults (I don't agree with _everything_ there)
(unless (memq window-system '(mac ns)) ;; Disable menu bar on everything but mac
  (menu-bar-mode -1))
(when (fboundp 'tool-bar-mode) ;; Disable tool-bar-mode
  (tool-bar-mode -1))
(save-place-mode 1) ;; https://www.emacswiki.org/emacs/SavePlace
(setq-default indent-tabs-mode nil) ;; change tab behavior
(setq-default tab-width 4)
(setq apropos-do-all t
      require-final-newline t
      visible-bell t
      load-prefer-newer t
      backup-by-copying t)

;; Highlight trailing whitespace, but only where it matters. NOTE: this variable
;; becomes buffer-local as soon as it is set, so a plain `setq' here would only
;; ever affect whichever buffer happened to be current while init.el loaded.
;; `delete-trailing-whitespace' on `before-save-hook' does the actual cleanup;
;; this is just the visual cue.
(add-hook 'prog-mode-hook (lambda () (setq show-trailing-whitespace t)))

;; don't litter directory with backups and autosaves
(setq backup-directory-alist `(("." . ,(concat user-emacs-directory "backups")))
      auto-save-file-name-transforms `((".*" ,(concat user-emacs-directory "autosaves/\\1") t))
      delete-old-versions t
      auto-save-interval 20)

;; allow commands in minibuffer
(setq enable-recursive-minibuffers t)

;; persist minibuffer history across restarts (pairs with ivy/counsel)
(savehist-mode 1)

;; repeat the last key of a repeatable command without the prefix,
;; e.g. C-x o o o instead of C-x o C-x o C-x o
(repeat-mode 1)

;; right-click context menus, including flyspell corrections
(context-menu-mode 1)

;; with two dired windows, default copy/move target is the other window
(setq dired-dwim-target t)

;; ~/org is a symlink and org-roam resolves everything through file-truename,
;; so the "follow symlink?" prompt is pure friction
(setq vc-follow-symlinks t)

;; single space ends a sentence; fixes M-a/M-e and fill in prose buffers
(setq sentence-end-double-space nil)

;; Delete trailing whitespace and trailing empty line from files.
(add-hook 'before-save-hook #'delete-trailing-whitespace)

;; Disallow splitting existing windows with SPLIT-WINDOW-SENSIBLY (dired, magit, etc.)
;; See: https://emacs.stackexchange.com/a/15123
(setq split-width-threshold nil
      split-height-threshold nil)

;; horizontal line highlighting
(global-hl-line-mode 1)

;; automatically revert buffers when files on disk change
(global-auto-revert-mode 1)

;; Render PDFs more legibly @ 300dpi
(setq doc-view-resolution 300)

;; Smooth pixel-by-pixel scrolling is owned by `ultra-scroll' (above), which
;; drives `pixel-scroll-precision-mode'. `pixel-scroll-mode' is the older,
;; incompatible implementation -- enabling both made them fight over
;; `mwheel-scroll'. Settings below are still honoured by the precision mode.
(setq pixel-dead-time 0
      pixel-resolution-fine-flag t
      mouse-wheel-scroll-amount '(1)
      mouse-wheel-progressive-speed nil)

;; more gracefully handle files with long lines
(global-so-long-mode 1)

;; Suppress warning *popups*, but still record them in *Warnings* -- a blanket
;; :emergency here previously hid native-comp failures, package load errors and
;; eglot server crashes. Targeted suppression lives with `warning-suppress-log-types'
;; near the top of this file.
(setq warning-minimum-level :error)

;;; init.el ends here
