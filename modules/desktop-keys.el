;;; desktop-keys.el --- Keybindings and the Desktop root menu -*- lexical-binding: t; -*-

;;; Commentary:
;; Applies the machinery default bindings, then the user's
;; `my-desktop-keybindings' table on top (same key = user wins).
;; Unknown commands are reported as warnings, never break startup.
;; Also defines `my-desktop-menu', the root transient.

;;; Code:

(require 'transient)
(require 'desktop-config-defs)
(require 'desktop-core)

;; ace-window: swap the current window with any other one on C-x M-o.
;; M-o / C-x o stay the standard window switches; only swapping is
;; added here, and the package is loaded on first use.
(use-package ace-window
  :ensure t
  :defer t
  :commands (ace-swap-window))

;; Workspaces live under the C-c w prefix (perspective-map): press
;; C-c w and which-key lists everything -- s switch/create, r rename,
;; c close, n/p or <right>/<left> cycle, 1..9/0 by position,
;; b switch buffer, o buffers overview, m/u merge/unmerge,
;; C-s/C-l state save/load.
;; Projects live under C-c b: b opens a project workspace, a adds a
;; project, and s exposes the built-in project switch dispatcher.
;; Git lives under C-c g: g Magit status, s/u/a difftastic diff of
;; staged/unstaged/all changes, f diff of one picked changed file,
;; e LLM explainer of the changes (desktop-git-explain), r
;; open-code-review of a branch range or the changes (desktop-ocr).
;; Databricks (dbx-el) lives under C-c d: d menu, x context, j/J jobs,
;; s SQL editor, z Python REPL, D doctor (the package's own keymap,
;; bound only when desktop-dbx is loaded; o opens an ID / URL); f
;; favorite jobs, and * stars the job in job/run pages and job/run lists.
;; Social apps live under the C-c s prefix: b bluesky, h hackernews,
;; l lemmy, r reddit, t telegram.
(defvar my-social-map (make-sparse-keymap)
  "Nested keymap of social apps, bound to C-c s.")

(defvar my-project-map (make-sparse-keymap)
  "Nested keymap of project commands, bound to C-c b.")

(defvar my-git-map (make-sparse-keymap)
  "Nested keymap of Git status and difftastic diffs, bound to C-c g.")

(defvar my-ai-map (make-sparse-keymap)
  "Nested keymap of AI commands, bound to C-c a.
`my-mas-map' is nested under C-c a m.")

(defvar my-mas-map (make-sparse-keymap)
  "Nested keymap of multi-agent runs, bound to C-c a m.
Only bound when the desktop-mas module is loaded.")

(defvar my-podman-map (make-sparse-keymap)
  "Nested keymap of podman helpers, bound to C-c p.
Only bound when the desktop-podman module is loaded.")

(defvar my-lexicon-map (make-sparse-keymap)
  "Nested keymap of lexicon AI text transforms, bound to C-c l.
Only bound when the lexicon module is loaded; the commands come
from the local lexicon-org checkout (see
`my-desktop-lexicon-dir').")

(defvar my-kitsu-map (make-sparse-keymap)
  "Nested keymap of Kitsu tracker commands, bound to C-c K.
Only bound when the kitsu module is loaded
(`my-desktop-enable-kitsu').")

(defvar my-org-map (make-sparse-keymap)
  "Nested keymap of org commands (agenda), bound to C-c o.
`my-pomodoro-map' is nested under C-c o p.")

(defvar my-pomodoro-map (make-sparse-keymap)
  "Nested keymap of pomodoro (pomm) commands, bound to C-c o p.
Only populated when the pomodoro module is loaded.")

;; Roguelike copilot: Super-prefixed commands, active only in game
;; terminal buffers.  The keymap itself is defined by
;; desktop-roguelike.el, which loads before this file.
(defvar my-roguelike-keymap)

;; dbx-el keymaps, extended once the package is loaded.
(defvar dbx-command-map)
(defvar dbx-job-page-mode-map)
(defvar dbx-run-page-mode-map)
(defvar dbx-jobs-list-mode-map)
(defvar dbx-runs-list-mode-map)

(defun my-dsh-menu-dispatch ()
  "Open the ACP agents menu (DSH / Claude / Codex); old DSH web as fallback."
  (interactive)
  (cond
   ((fboundp 'my-dsh-acp-menu)
    (call-interactively #'my-dsh-acp-menu))
   ((fboundp 'my-dsh-menu)
    (call-interactively #'my-dsh-menu))
   (t (user-error "No DSH integration is loaded"))))

(defconst my-desktop--default-keys
  '((global ("C-x b" . persp-switch-to-buffer*) ; buffers of this workspace
            ("C-x k" . persp-kill-buffer*)      ; kill within workspace
            ("C-x M-o" . ace-swap-window)       ; swap windows by ace label
            ("C-c `" . my-sidebar-toggle)       ; treemacs file tree
            ("C-c m" . my-sync-menu)
            ("C-c t" . my-project-terminal)
            ("C-c T" . my-term-project)
            ("C-c M-w" . my-clipboard-copy-image) ; copy image at point
            ;; C-d: удалить выделение, иначе символ вперед.
            ;; `delete-char' (стандартная C-d) игнорирует region;
            ;; `delete-forward-char' работает как <delete>: с активным
            ;; region удаляет выделение, иначе — символ вперед.
            ("C-d" . delete-forward-char))
    (agents ("C-c `" . my-agents-toggle)  ; agent-shells by workspace
            ("C-c ~" . my-sidebar-toggle)) ; the file tree moves here
    (dired ("RET" . my-dired-find-file)) ; videos play in the external player
    (project ("b" . my-project-open)
             ("a" . my-project-add)
             ("s" . project-switch-project))
    (git ("g" . my-git-status)             ; Magit status of the project
         ("s" . my-git-diff-staged)        ; difftastic: index vs HEAD
         ("u" . my-git-diff-unstaged)      ; difftastic: worktree vs index
         ("a" . my-git-diff-all)           ; difftastic: worktree vs HEAD
         ("f" . my-git-diff-file))         ; pick one changed file
    (git-explain ("e" . my-git-explain))   ; LLM explainer, C-c g e
    (ocr ("r" . my-ocr-review))           ; open-code-review, C-c g r
    (social ("b" . my-bluesky)
            ("h" . my-hackernews)
            ("l" . my-lem)
            ("r" . my-reddit)
            ("t" . my-telega))
    (roguelike ("s-d" . my-roguelike-describe-state)
               ("s-o" . my-roguelike-describe-object)
               ("s-a" . my-roguelike-advise)
               ("s-q" . my-roguelike-ask)
               ("s-h" . my-roguelike-explain-last)
               ("s-t" . my-roguelike-story)
               ("s-c" . my-roguelike-chat))
    (ai ("a" . my-ai-chat)            ; open a new chat
        ("d" . my-dsh-menu-dispatch)  ; DSH/Claude/Codex ACP menu: r/o/l/s/k
        ("f" . my-ai-attach-file)     ; attach a file to this chat
        ("h" . my-ai-history-toggle)  ; toggle shared-history indexing
        ("r" . my-ai-session-rename)  ; rename chat (DB title only)
        ("o" . my-ai-session-open)    ; resume by name
        ("g" . gptel-menu)            ; gptel settings menu
        ("l" . my-ai-session-search)  ; search transcripts (grep)
        ("s" . my-ai-session-save)    ; save chat now
        ("z" . my-ai-usage))          ; Z-AI + DeepSeek + Claude usage
    (mas ("o" . my-mas-openspec)      ; openspec: plan, implement, review
         ("a" . my-mas-architecture)  ; design + roast until agreed
         ("i" . my-mas-pair-menu)     ; implementer + reviewer (menu)
         ("s" . my-mas-status)
         ("c" . my-mas-continue)      ; past a gate or a pause
         ("p" . my-mas-pause)         ; after the current turn
         ("k" . my-mas-abort)         ; stop agents + containers
         ("l" . my-mas-layout)        ; agents side by side again
         ("r" . my-mas-open-run)      ; run folder / report
         ("m" . my-mas-menu))         ; transient with all of the above
    (podman ("l" . my-podman-pick-container)) ; RET copies the ID
    (lexicon ("t" . lexicon-org-transform)        ; transform region
             ("p" . lexicon-org-transform-prompt) ; prompt for transform
             ("d" . lexicon-org-download)         ; download model
             ("s" . lexicon-org-status)           ; show status
             ("r" . lexicon-org-remove-last))    ; undo last transform
    (kitsu ("d" . my-kitsu-dashboard)            ; dashboard org file
           ("s" . my-kitsu-search)               ; saved searches org file
           ("t" . my-kitsu-trending))            ; trending: kind x period
    (org ("a" . org-agenda)                      ; agenda dispatcher
         ("t" . org-todo-list)                   ; TODOs from the agenda files
         ("o" . my-orgnote-find-file))           ; pick a file in ~/Orgnote
    (dbx ("f" . my-dbx-favorites))           ; favorite jobs dashboard
    (dbx-page ("*" . my-dbx-favorite-toggle)) ; star the job at point
    (pomodoro ("p" . pomm)                       ; transient UI
              ("s" . pomm-start)                 ; start / resume
              ("S" . pomm-stop)
              ("P" . pomm-pause)
              ("c" . pomm-set-context)           ; task for the period
              ("m" . pomm-mode-line-mode))))     ; timer in the modeline

(defun my-keys--bind (map key command)
  "Bind KEY to COMMAND in MAP, warning about problems."
  (cond
   ((not (fboundp command))
    (my-desktop--warn "key %s: command `%s' not defined"
                      key command))
   (t (define-key map (kbd key) command))))

(defun my-keys--apply-context (context binds)
  "Apply BINDS for CONTEXT (a symbol)."
  (pcase context
    ('global
     (dolist (b binds)
       (my-keys--bind global-map (car b) (cdr b))))
    ('agents
     ;; Bound only when the agents sidebar is loaded; Home has its own
     ;; C-c ` binding (desktop-home.el), so it is replaced there too.
     (when (fboundp 'my-agents-toggle)
       (dolist (b binds)
         (my-keys--bind global-map (car b) (cdr b)))
       (with-eval-after-load 'dashboard
         (dolist (b binds)
           (my-keys--bind dashboard-mode-map (car b) (cdr b))))))
    ('dired
     (with-eval-after-load 'dired
       (dolist (b binds)
         (my-keys--bind dired-mode-map (car b) (cdr b)))))
    ('ghostel
     (with-eval-after-load 'ghostel
       (dolist (b binds)
         (my-keys--bind ghostel-mode-map (car b) (cdr b)))))
    ('project
     (dolist (b binds)
       (my-keys--bind my-project-map (car b) (cdr b))))
    ('git
     (dolist (b binds)
       (my-keys--bind my-git-map (car b) (cdr b))))
    ('git-explain
     ;; Bound only when the explainer module is loaded.
     (when (fboundp 'my-git-explain)
       (dolist (b binds)
         (my-keys--bind my-git-map (car b) (cdr b)))))
    ('ocr
     ;; Bound only when the open-code-review module is loaded.
     (when (fboundp 'my-ocr-review)
       (dolist (b binds)
         (my-keys--bind my-git-map (car b) (cdr b)))))
    ('social
     (dolist (b binds)
       (my-keys--bind my-social-map (car b) (cdr b))))
    ('ai
     (dolist (b binds)
       (my-keys--bind my-ai-map (car b) (cdr b))))
    ('mas
     ;; Bound only when the multi-agent module is loaded.
     (when (fboundp 'my-mas-openspec)
       (dolist (b binds)
         (my-keys--bind my-mas-map (car b) (cdr b)))))
    ('podman
     (when (fboundp 'my-podman-pick-container)
       (dolist (b binds)
         (my-keys--bind my-podman-map (car b) (cdr b)))))
    ('lexicon
     ;; Bound only when the lexicon-org autoloads exist (the module
     ;; is loaded AND the checkout is installed); otherwise skip
     ;; silently -- the module already warned.
     (when (fboundp 'lexicon-org-transform)
       (dolist (b binds)
         (my-keys--bind my-lexicon-map (car b) (cdr b)))))
    ('roguelike
     (dolist (b binds)
       (my-keys--bind my-roguelike-keymap (car b) (cdr b))))
    ('kitsu
     (dolist (b binds)
       (my-keys--bind my-kitsu-map (car b) (cdr b))))
    ('org
     (dolist (b binds)
       (my-keys--bind my-org-map (car b) (cdr b))))
    ('dbx
     ;; Extra keys in dbx-el's C-c d map, once dbx is loaded.
     (when (fboundp 'my-dbx-favorites)
       (with-eval-after-load 'dbx
         (dolist (b binds)
           (my-keys--bind dbx-command-map (car b) (cdr b))))))
    ('dbx-page
     ;; dbx job page, run page, jobs and runs lists.
     (when (fboundp 'my-dbx-favorites)
       (with-eval-after-load 'dbx-jobs
         (dolist (map (list dbx-job-page-mode-map dbx-run-page-mode-map
                            dbx-jobs-list-mode-map dbx-runs-list-mode-map))
           (dolist (b binds)
             (my-keys--bind map (car b) (cdr b)))))))
    ('pomodoro
     ;; Bound only when the pomodoro module is loaded; the C-c o p
     ;; prefix itself is wired in `my-keys-apply'.
     (when (fboundp 'pomm-start)
       (dolist (b binds)
         (my-keys--bind my-pomodoro-map (car b) (cdr b)))))
    (_ (my-desktop--warn "unknown keybinding context %S" context))))

(defun my-keys-apply ()
  "Apply default and user keybindings."
  (dolist (entry my-desktop--default-keys)
    (my-keys--apply-context (car entry) (cdr entry)))
  (define-key global-map (kbd "C-c b") my-project-map)
  (define-key global-map (kbd "C-c g") my-git-map)
  (define-key global-map (kbd "C-c s") my-social-map)
  (define-key global-map (kbd "C-c a") my-ai-map)
  (when (fboundp 'my-mas-openspec)
    (define-key my-ai-map (kbd "m") my-mas-map))
  (when (fboundp 'my-podman-pick-container)
    (define-key global-map (kbd "C-c p") my-podman-map))
  (when (fboundp 'lexicon-org-transform)
    (define-key global-map (kbd "C-c l") my-lexicon-map))
  (when (fboundp 'my-kitsu-dashboard)
    (define-key global-map (kbd "C-c K") my-kitsu-map))
  ;; dbx-el's autoloaded prefix keymap; the package loads on first use.
  (when (fboundp 'dbx-command-map)
    (define-key global-map (kbd "C-c d") 'dbx-command-map))
  (when (fboundp 'org-agenda)
    (define-key global-map (kbd "C-c o") my-org-map)
    (when (fboundp 'pomm-start)
      (define-key my-org-map (kbd "p") my-pomodoro-map)))
  (dolist (entry (append my-desktop-keybindings nil))
    (my-keys--apply-context (car entry) (cdr entry))))

(my-keys-apply)

;; ------------------------------------------------------------------
;; Root menu
;; ------------------------------------------------------------------

(transient-define-prefix my-desktop-menu ()
  "Emacs Desktop root menu."
  [["Workspaces"
    ("g" "Switch workspace" my-ws-switch
     :if (lambda () (fboundp 'my-ws-switch)))
    ("n" "New workspace" my-ws-new
     :if (lambda () (fboundp 'my-ws-new)))
    ("r" "Rename workspace" my-ws-rename-group
     :if (lambda () (fboundp 'my-ws-rename-group)))
    ("d" "Close workspace" my-ws-close
     :if (lambda () (fboundp 'my-ws-close)))
    ("`" "Agents sidebar" my-agents-toggle
     :if (lambda () (fboundp 'my-agents-toggle)))
    ("~" "Files (treemacs)" my-sidebar-toggle
     :if (lambda () (and (fboundp 'my-sidebar-toggle)
                         (fboundp 'my-agents-toggle))))
    ("`" "Files (treemacs)" my-sidebar-toggle
     :if (lambda () (and (fboundp 'my-sidebar-toggle)
                         (not (fboundp 'my-agents-toggle)))))
    ("o" "Buffers overview" my-sidebar-buffers
     :if (lambda () (fboundp 'my-sidebar-buffers)))]
   ["Apps"
    ("t" "New terminal" my-term-new
     :if (lambda () (fboundp 'my-term-new)))
    ("a" "New AI chat" my-ai-chat
     :if (lambda () (fboundp 'my-ai-chat)))
    ("D" "DSH container" my-dsh-open
     :if (lambda () (fboundp 'my-dsh-open)))
    ("A" "DSH ACP agent" my-dsh-acp-open
     :if (lambda () (fboundp 'my-dsh-acp-open)))
    ("M" "Multi-agent run" my-mas-menu
     :if (lambda () (fboundp 'my-mas-menu)))
    ("z" "AI usage" my-ai-usage
     :if (lambda () (fboundp 'my-ai-usage)))
    ("l" "Lexicon transform" lexicon-org-transform
     :if (lambda () (fboundp 'lexicon-org-transform)))
    ("m" "Music library" my-media-music-library
     :if (lambda () (fboundp 'my-media-music-library)))
    ("e" "Elfeed" my-rss-open
     :if (lambda () (fboundp 'my-rss-open)))
    ("L" "Lemmy" my-lem
     :if (lambda () (fboundp 'my-lem)))
    ("B" "Bluesky" my-bluesky
     :if (lambda () (fboundp 'my-bluesky)))
    ("H" "Hacker News" my-hackernews
     :if (lambda () (fboundp 'my-hackernews)))
    ("T" "Telegram" my-telega
     :if (lambda () (fboundp 'my-telega)))
    ("R" "Reddit" my-reddit
     :if (lambda () (fboundp 'my-reddit)))
    ("b" "Databricks" dbx-dispatch
     :if (lambda () (fboundp 'dbx-dispatch)))
    ("K" "Kitsu menu" my-kitsu-menu
     :if (lambda () (fboundp 'my-kitsu-menu)))
    ("o" "Org agenda" org-agenda
     :if (lambda () (fboundp 'org-agenda)))
    ("p" "Pomodoro" pomm
     :if (lambda () (fboundp 'pomm)))]
   ["System"
    ("s" "Sync menu" my-sync-menu
     :if (lambda () (fboundp 'my-sync-menu)))
    ("r" "Reload config" my-desktop-reload-config)]])

;; ------------------------------------------------------------------
;; Reload
;; ------------------------------------------------------------------

(defun my-desktop-reload-config ()
  "Re-read desktop-config.el and re-apply what can be applied live."
  (interactive)
  (let* ((cfg (expand-file-name "desktop-config.el" user-emacs-directory))
         (local (expand-file-name "desktop-config-local.el"
                                  user-emacs-directory)))
    (dolist (f (list cfg local))
      (when (file-exists-p f)
        (condition-case err
            (load f nil t)
          (error (message "[desktop] reload of %s failed: %s"
                          f (error-message-string err))))))
    (my-keys-apply)
    ;; Frame look (font, opacity) applies live too.
    (when (fboundp 'my-desktop--apply-frame-now)
      (my-desktop--apply-frame-now))
    (when (boundp 'my-desktop-mini-window-height)
      (setq max-mini-window-height my-desktop-mini-window-height))
    (message
     "[desktop] config reloaded (frame/package/module-flag changes \
need a daemon restart)")))

(provide 'desktop-keys)
;;; desktop-keys.el ends here
