;; -*- lexical-binding: t; -*-
;; this setups up lexical binding for elisp 

;; setup username
(setq user-full-name "Diego Vila")

;; set font
(set-face-attribute 'default nil
		    :font "iMWritingDuo Nerd Font"
                    :height 240)

;; stop making backup files
(setq make-backup-files nil)

;; take out startup screen
(setq inhibit-startup-message t)

;; silent native comp warnings
(setq native-comp-async-report-warnings-errors 'silent)

;; cause scroll bar, tool bar, and menu to disapear
(scroll-bar-mode -1)
(tool-bar-mode -1)
(menu-bar-mode -1)

;; get ride of word wrapping
(setq-default truncate-lines 1)

;; get ride of the fringes from side of window
(set-fringe-mode 10)      

;; Set up the visible bell, flashes
(setq visible-bell t)

;; show line numbers
(global-display-line-numbers-mode t)

;; show column number in mode line
(column-number-mode)

;; Enable which-key (Built-in for Emacs 30+)
(which-key-mode 1)

;; show directory first and show hidden for dired
(setq dired-listing-switches "-alh --group-directories-first")

;; setup ispell
(setq ispell-program-name "hunspell")
(setenv "LANG" "en_US.UTF-8")
(setq ispell-dictionary "en_US")
(setq ispell-local-dictionary "en_US")

;; windows
(when (eq system-type 'windows-nt)
  (setq ispell-hunspell-dict-paths-alist
        '(("en_US" "C:/Hunspell/en_US.aff"))))


;; setup highlight of line
; (add-hook 'emacs-lisp-mode-hook #'hl-line-mode)
; (add-hook 'elisp-mode-hook #'hl-line-mode)

;; Disable line numbers for some modes
(dolist (mode '(org-mode-hook
		            markdown-mode-hook
                term-mode-hook
                text-mode-hook
                shell-mode-hook
                eshell-mode-hook
                pdf-view-mode-hook))
  (add-hook mode (lambda () (display-line-numbers-mode 0))))

;; Make captures with :srs-type into org-srs items
; (defun my/org-srs-capture-finalize ()
;   (when-let ((type (org-capture-get :srs-type 'local)))
;     (unless org-note-abort
;       (require 'org-srs)
;       (save-excursion
;         (goto-char (org-capture-get :begin-marker 'local))
;         (unless (org-at-heading-p) (outline-next-heading))
;         (org-id-get-create)
;         (org-srs-item-new-interactively type)))))
;
; (add-hook 'org-capture-before-finalize-hook #'my/org-srs-capture-finalize)

;; keybind for eshell
(global-set-key (kbd "C-c e") #'eshell)

;;;; load use-package
(require 'use-package)

;;;; doom-themes
(use-package doom-themes
  :config
  (load-theme 'doom-one t))

;;;; dashboard
(use-package dashboard
  :config
  (dashboard-setup-startup-hook)  
  ;; set heading icons
  (setq dashboard-set-heading-icons t)
  ;; set file icons
  (setq dashboard-set-file-icons t)
  ;; Make emacsclient frames open on the dashboard
  (setq initial-buffer-choice (lambda () (get-buffer-create "*dashboard*"))))

;;;; Setup nerd-icons
(use-package nerd-icons)

;;;; Setup nerd-icons-dired
(use-package nerd-icons-dired
  :hook
  (dired-mode . nerd-icons-dired-mode))

;;;; vertical mini buffer
(use-package vertico
  :ensure t
  :init
  (vertico-mode))


;; add anotations to mini buffer
(use-package marginalia
  :ensure t
  :init
  (marginalia-mode))


;; allow to match keywords out of order to mini-buffer
(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless basic)))

;; Enable recentf to track opened files across sessions
(use-package recentf
  :init
  (recentf-mode 1)
  :custom
  (recentf-max-saved-items 100))

;; enhanced mini-buffers
(use-package consult
  :ensure t
  :bind
  ("C-s"   . consult-line)
  ("C-x b" . consult-buffer)
  ("C-x g" . consult-ripgrep)
  ("C-x f" . consult-find)
  ("C-x C-r" . consult-recent-file)
  ("C-x r l" . consult-bookmark))

;;;; contextual actions for mini-buffer
(use-package embark
  :bind
  ("C-." . embark-act)          ;; action menu for the target
  ("M-." . embark-dwim)         ;; default action for the target
  ("C-h B" . embark-bindings)   ;; search all current keybindings
  :init
  ;; C-h after a prefix key (e.g. C-x C-h) shows a searchable list of its bindings
  (setq prefix-help-command #'embark-prefix-help-command)
  :config
  ;; hide the mode line in Embark Collect buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

;; embark loads this automatically once consult is loaded
(use-package embark-consult
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

;;;; snippets/templates
(use-package tempel
  :bind
  ("M-+" . tempel-complete)
  ("M-*" . tempel-insert)
  :init
  ;; Define templates inline instead of in a separate file
  (setq tempel-template-sources
        (list (lambda ()
                '(fundamental-mode

                  org-mode
                  ;; emacs-lisp
                  (src "#+begin_src " (p "emacs-lisp" language) n> r> n> "#+end_src")
                  ;; typescript
                  (typescript "#+begin_src typescript" n> r> n> "#+end_src")
                  ;; typst
                  (typst "#+begin_src typst" n> r> n> "#+end_src")
                  ;; python
                  (python "#+begin_src python" n> r> n> "#+end_src")))))
  ;; wires Tempel into Emacs's completion-at-point (capf) system for the current buffer
  (defun tempel-setup-capf ()
    (setq-local completion-at-point-functions
                (cons #'tempel-expand
		      completion-at-point-functions)))
  ;; hooks tempel to buffer
  (add-hook 'org-mode-hook 'tempel-setup-capf)
  :config
  ;; Optional: bind next/previous field navigation while a template is active
  (keymap-set tempel-map "M-n" #'tempel-next)
  (keymap-set tempel-map "M-p" #'tempel-previous))

;; add project.el
(use-package project
  :config
  ;; mark as project when encounter .project
  (setq project-vc-extra-root-markers '(".project")))

;;; compliter
(use-package company
  :hook (eglot-managed-mode . company-mode)
  :config
  (setq company-minimum-prefix-length 1
        company-idle-delay 0.1))

;;;; emacs polygot (LSP)
(use-package eglot
  :hook (python-mode . eglot-ensure))

;;;; typst
;; :mode registers the file type here because the package's own autoloads
;; fail (they use define-compilation-mode before compile is loaded)
(use-package typst-ts-mode
  :mode "\\.typ\\'"
  :hook (typst-ts-mode . eglot-ensure))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(typst-ts-mode . ("tinymist"))))

;; formater
(use-package apheleia
  :config
  (apheleia-global-mode +1))


;;; magit
(use-package magit
  :bind
  ("C-c m" . magit))

;;;; markdown
(use-package markdown-mode
  :hook
  (markdown-mode . hl-line-mode))

;;;; org-mode
(use-package org
  :init
  (setq org-directory "~/org/")
  ;; nicer indent for org headlines
  (setq org-startup-indented t)
  ;; when to start showing warnings for deadlines
  (setq org-deadline-warning-days 14)
  ;; where org-agenda can find tasks
  (setq org-agenda-files
        '("~/org/2_areas/todos.org"
          "~/org/1_projects/projects.org"))
  (setq org-capture-templates
        '(
          ;; Inbox
          ("i" "Inbox"
           entry (file+headline "~/org/2_areas/inbox.org" "Inbox")
           "* %?"
           :empty-lines 1)

          ;; Logs
          ("l" "Log Entry"
           entry (file+datetree "~/org/2_areas/logs.org")
           "* %?"
           :empty-lines 0)
          
          ;; todo
          ("t" "Todo item"
           entry (file+headline "~/org/2_areas/todos.org" "Todos")
           "* TODO %?"
           :empty-lines 1)

          ;; projects
          ("p" "Add a Project"
           entry (file+headline "~/org/1_areas/projects.org" "Projects")
           "* TODO %?"
           :empty-lines 1)
          
          ;; spanish
          ("s" "Spanish" 
           entry (file+headline "~/org/2_areas/spanish.org" "Spanish")
           "* %^{English Word or Definition}\n\n%?"
           :srs-type card
           :empty-lines 1)

          ;; vocabulary
          ("v" "Vocabulary" 
           entry (file+headline "~/org/2_areas/vocabulary.org" "Vocabulary")
           "* %^{Definition or Synonym}\n\n%?"
           :srs-type card
           :empty-lines 1)))
  (setq org-capture-bookmark nil) ;; disable bookmark for capture
  (setq org-refile-targets
	'(("~/org/2_areas/inbox.org" :maxlevel . 1)
	  ("~/org/2_areas/todos.org" :maxlevel . 1)
	  ("~/org/1_projects/projects.org" :maxlevel . 1)
    ("~/org/4_archives/archives.org" :regexp . "Todos")
    ("~/org/4_archives/archives.org" :regexp . "Projects")))

  ;; put logs in drawer
  (setq org-log-into-drawer t)

  ;; add timestamp for done
  (setq org-log-done 'time)

  ;; respect content of header when creating a new one
  (setq org-insert-heading-respect-content t)

  ;; don't truncate long lines in org buffers
  (setq org-startup-truncated nil)

  :hook
  ;; soft-wrap lines at word boundaries
  (org-mode . visual-line-mode)

  :config
  ;; setup org source blocks
  (setq org-src-fontify-natively t)
  (setq org-src-tab-acts-natively t)
  (add-to-list 'org-src-lang-modes '("typescript" . typescript))
  (add-to-list 'org-src-lang-modes '("typst" . typst-ts))

  ;; org-babel languages
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((emacs-lisp . t)
     (latex . t)
     (typst . t)))

  :bind 
  ("C-c a" . org-agenda)
  ("C-c c" . org-capture)

  :hook
  (markdown-mode . orgtbl-mode)
  (org-mode . hl-line-mode)
  (org-mode . flyspell-mode))


;;;; org-superstar
(use-package org-superstar
  :init
  (setq org-superstar-headline-bullets-list '("◉" "○" "✸" "☆" "♦"))
  (setq org-hide-leading-stars t)
  :hook
  (org-mode . org-superstar-mode))

;;;; org-kanban boards
(use-package org-kanban
  :bind
  ("C-c k" . org-kanban/shift))

;;;; org-srs (spaced repetition)
(use-package org-srs
  :hook (org-mode . org-srs-embed-overlay-mode)
  :bind (:map org-mode-map
         ("<f5>" . org-srs-review-rate-easy)
         ("<f6>" . org-srs-review-rate-good)
         ("<f7>" . org-srs-review-rate-hard)
         ("<f8>" . org-srs-review-rate-again)))

;;;; for space repetition 
; (use-package org-drill
;   :init
;   ;; fix timestamp issue
;   (setq org-time-stamp-formats '("<%Y-%m-%d %a>" . "<%Y-%m-%d %a %H:%M>")))

;;;; Setup org-roam
(use-package org-roam
  :init
  ;; where roam looks for notes
  (setq org-roam-directory (file-truename "~/org/2_areas/personal-study"))
  (setq org-roam-dailies-directory "~/org/2_areas/journal/")
  :config
  ;; keep the SQLite database in sync automatically
  (org-roam-db-autosync-mode)
  ;; ensure that org-raom-dailies keymap is available
  (require 'org-roam-dailies)
  ;; how to show search results for org-roam-node-find
  (setq org-roam-node-display-template
        (concat "${title:50} "
		(propertize "${tags:*}" 'face 'org-tag)))


  ;; Capture templates (default + bible)
  (setq org-roam-capture-templates
        '(("d" "default" plain
           "%?"
           :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
                              "#+title: ${title}\n")
           :unnarrowed t)
          ("b" "bible" plain
           "%?"
           :if-new (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
                              "#+title: ${title}\n#+filetags: :bible:\n")
           :unnarrowed t)))
  :bind
  ("C-c n i" . org-roam-node-insert)
  ("C-c n c" . org-roam-capture)
  ("C-c n t" . org-roam-tag-add)
  ("C-c n l" . org-roam-buffer-toggle) ;; show org-roam-buffer which shows backlinks to current node
  :bind-keymap
  ("C-c n d" . org-roam-dailies-map))

;;;; graph view of org-roam in the browser
(use-package org-roam-ui
  :after org-roam
  :config
  ;; use the current Emacs theme in the graph
  (setq org-roam-ui-sync-theme t)
  ;; highlight the node for the buffer you're visiting
  (setq org-roam-ui-follow t)
  ;; refresh the graph when you save a note
  (setq org-roam-ui-update-on-save t)
  ;; open the browser when the mode starts
  (setq org-roam-ui-open-on-start t)
  :bind
  ("C-c n g" . org-roam-ui-open))

;;;; integrate consult with roam
(use-package consult-org-roam
  :custom
  ;; Use `ripgrep' for searching with `consult-org-roam-search'
  (consult-org-roam-grep-func #'consult-ripgrep)
  :config
  ;; Activate the minor mode
  (consult-org-roam-mode 1)
  :bind
  ("C-c n f" . consult-org-roam-file-find)
  ("C-c n b" . consult-org-roam-backlinks)
  ("C-c n s" . consult-org-roam-search))

;;;; denote
(use-package denote
  :init
  ;; where notes live (matches your existing org-directory)
  (setq denote-directory (expand-file-name "~/org/3_resources"))
  :config
  ;; save denote automatically
  (setq denote-save-buffers 1)
  ;; (setq denote-file-type 'markdown-yaml)'
  (setq denote-prompts '(title keywords file-type))
  (setq denote-known-keywords '("meta" "tmp" "draft"))
  (setq denote-file-type 'markdown-toml)
  :bind
  ("C-c d d" . denote)
  ("C-c d o" . denote-open-or-create)
  ("C-c d l" . denote-link)
  ("C-c d b" . denote-backlinks)
  :hook
  (dired-mode . denote-dired-mode))

;; consult-denote
(use-package consult-denote
  :config
  (consult-denote-mode 1)
  (setq consult-denote-grep-command #'consult-ripgrep)
  :bind
  ("C-c d f" . consult-denote-find)
  ("C-c d s" . consult-denote-grep))

;;;; pdf-tools
(use-package pdf-tools
  :magic ("%PDF" . pdf-view-mode)
  :config
  (pdf-tools-install :no-query)
  (setq-default pdf-view-display-size 'fit-page))

;;;; gptel (LLM client: OpenRouter by default, local ollama as fallback)
(use-package gptel
  :config
  ;; Local backend: ollama on localhost:11434. Pick it via C-c g m.
  (gptel-make-ollama "Ollama"
    :host "localhost:11434"
    :stream t
    ;; ollama defaults to a 4096-token window, which silently truncates
    ;; buffers added as context; 16k is ~12k words.
    :request-params '(:options (:num_ctx 16384))
    :models '((qwen3.5:4b
               :description "Qwen3.5 4B: best writing (~7.5 tok/s)"
               ;; thinking off: much faster replies on this laptop
               :request-params (:think :json-false))
              (llama3.2:3b
               :description "Llama 3.2 3B: faster replies (~12 tok/s)")
              (hermes3:3b
               :description "Nous Hermes 3 3B (~12.8 tok/s)")))
  ;; Default backend: OpenRouter (cloud).
  ;; The key is read at request time from the Hermes env file in ~/.secrets
  ;; (line: OPENROUTER_API_KEY=sk-or-...), so it never lives in this repo.
  (defun my/openrouter-api-key ()
    (with-temp-buffer
      (insert-file-contents (expand-file-name "~/.secrets/hermes-env"))
      (if (re-search-forward "^OPENROUTER_API_KEY=\\(.+\\)$" nil t)
          (string-trim (match-string 1))
        (user-error "OPENROUTER_API_KEY not found in ~/.secrets/hermes-env"))))
  (setq gptel-model 'z-ai/glm-5.2
        gptel-backend
        (gptel-make-openai "OpenRouter"
          :host "openrouter.ai"
          :endpoint "/api/v1/chat/completions"
          :stream t
          :key #'my/openrouter-api-key
          ;; Prices are USD per 1M tokens, input/output, from OpenRouter on 2026-12-31.
          ;; Writing notes are from a web search on 2026-12-31 (EQ-Bench Creative
          ;; Writing v3, Arena). Evidence is thin; test the models yourself.
          :models '(;; Writing: best supported. Top open-weight model on EQ-Bench CW v3 by Elo (1745.8).
                    (z-ai/glm-5.2
                     :description "GLM-5.2: strongest open-weight writer, 1M ctx, $0.065/$5.20 per 1M in/out")
                    ;; Writing: ~10th in Arena's creative-writing ranking (one blog).
                    (google/gemini-3.8-flash
                     :description "Gemini 3.8 Flash: fast, 1M ctx, $0.825/$4.125 per 1M in/out")
                    ;; Writing: unscored; older V4 trails GLM. Good budget pick for bulk drafts.
                    (deepseek/deepseek-v4.1-flash
                     :description "DeepSeek V4.1 Flash: 1M ctx, $0.13/$0.59 per 1M in/out")
                    ;; Writing: cheap pick; beats much larger models on EQ-Bench CW v3 rubric.
                    (google/gemma-4-31b-it
                     :description "Gemma 4 31B: open-weight, 256k ctx, $0.059/$0.098 per 1M in/out")
                    ;; Writing: second opinion to GLM. Older K2.6 has the top open-weight
                    ;; EQ-Bench CW v3 rubric score (16.67); K3.1 Pro itself unscored.
                    (moonshotai/kimi-k3.1-pro
                     :description "Kimi K3.1 Pro: Moonshot's flagship, 1M ctx, $0.30/$8.00 per 1M in/out"))))
  (setq gptel-default-mode 'org-mode)
  :bind
  ("C-c g g" . gptel)          ; open a chat buffer
  ("C-c g s" . gptel-send)     ; send region / text up to point
  ("C-c g m" . gptel-menu)     ; switch model, options
  ("C-c g r" . gptel-rewrite)  ; rewrite region
  ("C-c g a" . gptel-add))     ; add region/buffer (or dired files) to context

;;;; mcp-server (lets AI agents drive this Emacs over a unix socket)
;; Socket: ~/.emacs.d/emacs-mcp-server.sock (agents.nix points socat at it).
;; Exposes eval-elisp, so anything that can reach the socket can run elisp.
(use-package mcp-server
  :init
  (setq mcp-server-socket-directory (expand-file-name "~/.emacs.d/"))
  :config
  ;; start once the daemon (or a normal emacs) has finished loading init
  (add-hook 'emacs-startup-hook #'mcp-server-start-unix))
