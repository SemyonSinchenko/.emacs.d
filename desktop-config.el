;;; desktop-config.el --- Desktop settings: the one file you edit -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; This is the SINGLE configuration file of the Emacs Desktop --
;; the equivalent of config.json / settings.yaml in other tools.
;; Everything here is plain `setq'.  No logic, no requires.
;;
;; It is loaded BEFORE any machinery module runs, so your values
;; always win over the defaults defined in
;; modules/desktop-config-defs.el (the full schema with docstrings).
;;
;; After editing: M-x my-desktop-reload-config
;; (keybindings/menu/banner apply live; frame and package settings
;; need a daemon restart).
;;
;; Machine-specific paths/secrets belong to desktop-config-local.el
;; (same format, git-ignored, optional).

;;; Code:

;; ------------------------------------------------------------------
;; 1. Paths
;; ------------------------------------------------------------------

(setq my-desktop-org-dir "~/Org")
(setq my-desktop-orgnote-dir (or (getenv "ORGNOTE_FOLDER") "~/Orgnote"))
;; org-roam notes live in the OrgNote folder; the DB stays out of it
;; (default ~/.emacs.d/org-roam.db), so orgnote-cli never syncs it:
(setq my-desktop-org-roam-dir
      (expand-file-name "org-files/" my-desktop-orgnote-dir))
;; (setq my-desktop-org-roam-db-file "~/.emacs.d/org-roam.db")
(setq my-desktop-org-agenda-files '("~/Org/tasks.org" "~/Org/rec-tasks.org"))
(setq my-desktop-manga-dir "~/Nextcloud/Books/Manga/")
(setq my-desktop-music-dir "~/Nextcloud/Music/")
(setq my-desktop-downloads-dir "~/Downloads")
(setq my-desktop-reading-log-file "~/Org/reading.org")
;; Reader positions survive restarts via save-place; closing a
;; document appends a READ entry to the log file above:
(setq my-desktop-reading-log-auto t)
;; emacs-reader: build once, then point the desktop at it:
;;   git clone https://codeberg.org/MonadicSheep/emacs-reader ~/src/emacs-reader
;;   cd ~/src/emacs-reader && make clean all
(setq my-desktop-reader-dir "~/github/bins/emacs-reader")
;; Personal yasnippet templates, shared with the other configs
;; (e.g. snippets/org-mode/hugofigure):
(setq my-desktop-snippets-dir "~/.emacs.d/snippets")

;; ------------------------------------------------------------------
;; 2. Appearance
;; ------------------------------------------------------------------

(setq my-desktop-theme-flavor 'frappe)
(setq my-desktop-font "Ubuntu Mono-16")   ; "Family-SIZE"; raise SIZE for bigger
(setq my-desktop-frame-opacity 85)      ; <100: wallpaper shows through (lower = clearer)
(setq my-desktop-frame-undecorated t)
(setq my-desktop-frame-maximized t)
(setq my-desktop-show-menubar nil)
;; Max echo-area/minibuffer height: 0.5 = half the frame.  Multi-line
;; reports such as C-c a z (AI usage) need about ten lines.
(setq my-desktop-mini-window-height 0.5)
;; (setq my-desktop-use-icons t)         ; needs a Nerd Font installed
(setq my-desktop-display-time t)
(setq my-desktop-display-battery t)
;; Confirm before C-x C-c:
(setq my-desktop-ask-on-exit t)
;; (setq my-desktop-banner-image "~/Pictures/desktop-banner.png")
(setq my-desktop-banner-title "Desktop")

;; ------------------------------------------------------------------
;; 3. Workspaces (perspective.el) and sidebar (treemacs)
;; ------------------------------------------------------------------

(setq my-desktop-workspaces '("WS 1"))
(setq my-desktop-default-workspace "WS 1")
;; (setq my-desktop-treemacs-root "~/")  ; sidebar root in each workspace
(setq my-desktop-sidebar-autoshow nil) ; file tree: show with C-c ~
(setq my-desktop-sidebar-fraction 6)   ; sidebar = 1/6 of frame width
;; C-c `: sidebar tree of agent-shells by workspace (nil = file tree there).
(setq my-desktop-enable-agents t)
;; (setq my-desktop-agents-signs
;;       '((running . "🟢") (idle . "✓") (blocked . "🟡") (starting . "…")))
;; (setq my-desktop-agents-sign-columns 3) ; raise if an emoji is clipped
;; (setq my-desktop-agents-refresh-seconds 1)
;; Top-bar workspaces widget: fits into the free strip left of the
;; clock; names shorten only when the bar would wrap to 2 lines.
;; (setq my-desktop-tab-workspaces-name-width 12) ; cap every name
;; (setq my-desktop-tab-workspaces-max-width 60)  ; cap the widget

;; ------------------------------------------------------------------
;; 4. Terminal
;; ------------------------------------------------------------------

(setq my-desktop-enable-ghostel t)
;; (setq my-desktop-term-default-dir "~/github")

;; ------------------------------------------------------------------
;; 5. Module flags
;; ------------------------------------------------------------------

(setq my-desktop-enable-media t)
;; Music lives in listen.el (M-x listen = full player menu,
;; M-x my-media-toggle = pause/resume, M-x my-media-music-library =
;; library).  Directory: my-desktop-music-dir.
(setq my-desktop-enable-reader t)
(setq my-desktop-enable-rss t)
(setq my-desktop-enable-elfeed-tube t)
(setq my-desktop-enable-dirvish t)
;; Dired starts with dotfiles hidden; M-x my-dired-toggle-hidden shows them:
(setq my-desktop-dired-hide-dotfiles t)
;; Videos go to mpv: telega video messages and Dired (RET on a video
;; file).  ffplay (telega's default when ffmpeg is installed) garbles
;; the picture for some codecs.  Set to nil for stock behavior.
(setq my-desktop-video-player "flatpak run org.videolan.VLC")
;; (setq my-desktop-video-extensions '("mp4" "mkv" "webm" "m4v" "avi" "mov"))
(setq my-desktop-enable-popper t)
(setq my-desktop-enable-org-roam t)
(setq my-desktop-enable-org-modern t)
;; OrgNote sync of the OrgNote folder through orgnote-cli (C-c n S
;; sync, F force sync, v validate the config, c edit it).  The
;; self-hosted server and its token live in
;; ~/.config/orgnote/config.toml, never in this repo:
;;   [[accounts]]
;;   name = "home"
;;   remoteAddress = "https://notes.example/v1"
;;   token = "<API token from the web app>"
;;   rootFolder = "~/Orgnote"
;;   ignorePatterns = ["*~", "#*#", ".#*", "*.db"]
(setq my-desktop-enable-orgnote t)
;; (setq my-desktop-orgnote-config-file "~/.config/orgnote/config.toml")
;; (setq my-desktop-orgnote-account "home")
;; C-c o o picks a file from `my-desktop-orgnote-dir' (see Paths).
;; Sync 10 s after the last save of a file in the OrgNote folder:
;; (setq my-desktop-orgnote-autosync t)
;; (setq my-desktop-orgnote-autosync-delay 10)
;; (setq my-desktop-orgnote-debug t)
;; Pomodoro (pomm.el) under C-c o p.  GNOME notifications go over
;; D-Bus on every period change, work periods sync org-clock, the
;; bell plays when aplay/afplay is available:
(setq my-desktop-enable-pomodoro t)
;; (setq my-desktop-pomodoro-work-minutes 25)
;; (setq my-desktop-pomodoro-short-break-minutes 5)
;; (setq my-desktop-pomodoro-long-break-minutes 25)
;; (setq my-desktop-pomodoro-periods-per-round 4)
;; (setq my-desktop-pomodoro-notifications nil)
;; (setq my-desktop-pomodoro-org-clock nil)
;; (setq my-desktop-pomodoro-sound nil)
(setq my-desktop-enable-ai t)
;; org-roam notes as a LadybugDB graph for the AI chat: the gptel tools
;; roam_search / roam_node / roam_query are on in every chat (@org-roam
;; adds a system message).  Needs the lbug CLI on PATH:
;; https://github.com/LadybugDB/ladybug/releases
(setq my-desktop-enable-roam-lbug t)
;; (setq my-desktop-roam-lbug-executable "~/.local/bin/lbug")
;; (setq my-desktop-roam-lbug-hub-tags '("umbrella"))
;; Rebuild a stale graph before answering instead of only warning:
;; (setq my-desktop-roam-lbug-sync-on-call t)
;; C-c g e: LLM explainer of uncommitted changes (uses the AI backends).
;; Lockfiles are skipped by default, see my-desktop-git-explain-exclude:
(setq my-desktop-enable-git-explain t)
;; (setq my-desktop-git-explain-model 'deepseek-flash)
;; (setq my-desktop-git-explain-language "Russian")
;; C-c g r: open-code-review (`ocr' in PATH, configured with `ocr config').
;; Menu defaults; nil = the ocr config's provider/model, ocr's own limits:
(setq my-desktop-enable-ocr t)
;; (setq my-desktop-ocr-provider "anthropic")
;; (setq my-desktop-ocr-model "claude-opus-4-6")
;; (setq my-desktop-ocr-concurrency 4)
;; (setq my-desktop-ocr-max-tokens-budget 2000000)
;; (setq my-desktop-ocr-extra-args '("--effort" "high"))
;; (setq my-desktop-ocr-notifications nil) ; no D-Bus notice when done
(setq my-desktop-enable-torrent nil)    ; needs transmission-daemon
(setq my-desktop-enable-telega t)
;; Server options (pick one):
;;   native: install TDLib, then M-x telega-server-build (once)
;;   docker: (setq my-desktop-telega-docker t)   ; needs docker CLI
;; Optional MTProto/SOCKS5 proxy if Telegram needs one:
;; (setq my-desktop-telega-proxies
;;       '((( :server "1.2.3.4" :port 8080 :enable t
;;            :type (:@type "proxyTypeSocks5" :username "u" :password "p")))))
(setq my-desktop-enable-quelpa nil)
(setq my-desktop-enable-apheleia t)     ; format on save in configs, C-x x f
(setq my-desktop-enable-yasnippet t)    ; snippets from my-desktop-snippets-dir
(setq my-desktop-enable-lexicon t)      ; AI text transforms, needs my-desktop-lexicon-dir
(setq my-desktop-enable-kitsu t)        ; kitsu.app tracker: dashboard, search, trending
;; Kitsu credentials live in .kitsuauth (git-ignored), two lines:
;;   user: you@example.com
;;   password: ...
;; (setq my-desktop-kitsu-auth-file "~/.emacs.d/.kitsuauth")

;; ------------------------------------------------------------------
;; 5b. Social feeds
;; ------------------------------------------------------------------

(setq my-desktop-enable-lem t)
;; Your Lemmy instance (find one at https://join-lemmy.org):
(setq my-desktop-lem-instance-url "https://lemmy.ml")
(setq my-desktop-lem-username "sem")
(setq my-desktop-enable-bluesky t)      ; needs ~/.authinfo entry
(setq my-desktop-enable-hackernews t)
(setq my-desktop-enable-reddit t)
;; Reddit needs the browser-gt extension in Firefox/Chrome and a
;; logged-in reddit.com tab; subreddits for the main view:
;; (setq my-desktop-reddit-subs '("emacs" "lisp" "linux"))

;; ------------------------------------------------------------------
;; 6. RSS
;; ------------------------------------------------------------------

(setq my-desktop-elfeed-org-files '("~/Org/feeds.org"))

;; ------------------------------------------------------------------
;; 7. Sync (rclone jobs for the C-c m menu)
;; ------------------------------------------------------------------

(setq my-desktop-sync-jobs
      '((:name "semsync"
               :remote "semdav:/"
               :local "~/Org/"
               ;; refresh the back-sync baseline after every successful
               ;; pull (right then, local == server)
               :on-success my-sync-pull-refresh-baseline
               :args ("--create-empty-src-dirs" "--fast-list" "-v"
                      "--exclude" "elfeed/data/**"))))

;; Back-sync (C-c m b): push the user-facing files back to the remote.
;; The remote stays ground truth for everything else; if the server
;; copy changed since the last exchange, the push is rejected and a
;; diff3/smerge resolution session opens.
(setq my-desktop-backsync-files
      '("inbox-mobile.org" "tasks.org" "rec-tasks.org" "work.org"))

;; ------------------------------------------------------------------
;; 8. Torrent (transmission-daemon RPC)
;; ------------------------------------------------------------------

(setq my-desktop-torrent-host "localhost")
(setq my-desktop-torrent-port 9091)

;; ------------------------------------------------------------------
;; 9. AI assistant (gptel).  API keys come from environment
;;    variables named in :key-env -- never put keys in this file.
;; ------------------------------------------------------------------

(setq my-desktop-ai-backends
      '(;; DeepSeek (native gptel backend, key from the environment):
        (:name "deepseek"
          :type deepseek
          :key-env "DEEPSEEK_API_KEY"
          :models (deepseek-flash)  ; first = default
          :stream t)
        ))
;; Personas: the default ("default") lives in the schema
;; (modules/desktop-config-defs.el) and already describes the
;; assistant's tools (memory, history, files) aggressively.
;; Override here only to change or add personas.

(setq my-desktop-ai-search 'searxng)
(setq my-desktop-ai-searxng-url "http://localhost:7331/search")

;; Per-chat attachments and sqlite-backed state: every chat gets a
;; private folder under ai-attachments/ and a row in ai-chats.db.
;; Attach with C-c a f; toggle shared-history indexing with C-c a h.
(setq my-desktop-ai-db-file
      (expand-file-name "ai-chats.db" user-emacs-directory))
(setq my-desktop-ai-markitdown "markitdown") ; uv tool install "markitdown[all]"
(setq my-desktop-ai-history-default nil)     ; opt in per chat

;; AI usage dashboard (C-c a z): Z-AI coding plan + DeepSeek
;; balance, with Claude subscription limits in a column on the right.
;; Keys come from the environment variables named below; Claude reads
;; the Claude Code login (OAuth token, refreshed whenever claude runs):
(setq my-desktop-ai-zai-api-url "https://api.z.ai")
(setq my-desktop-ai-zai-api-key-env "ZAI_API_KEY")
(setq my-desktop-ai-deepseek-api-url "https://api.deepseek.com")
(setq my-desktop-ai-deepseek-api-key-env "DEEPSEEK_API_KEY")
(setq my-desktop-ai-enable-claude-usage t)
;; Personal account (not the work login in ~/.claude):
(setq my-desktop-ai-claude-credentials-file
      "~/.claude-personal/.credentials.json")
;; A long-lived token from `claude setup-token' wins when this is set:
(setq my-desktop-ai-claude-oauth-token-env "CLAUDE_CODE_OAUTH_TOKEN")

;; ------------------------------------------------------------------
;; 9b. Roguelike copilot
;; ------------------------------------------------------------------

(setq my-desktop-roguelike-games
      '(("NetHack" . (:command "nethack"))
        ;; ("Angband" . (:command "angband"))
        ))
;; (setq my-desktop-roguelike-default-game "NetHack")
;; (setq my-desktop-roguelike-model 'deepseek-v4-flash)

;; ------------------------------------------------------------------
;; 9c. ACP agents in dev containers: DSH (DeepSeek Harness), Claude
;;     Code and Codex.  Needs the launchers on PATH:
;;       ln -s ~/sem-dev-container/bins/run-dsh ~/.local/bin/run-dsh
;;       ln -s ~/sem-dev-container/bins/run-claude ~/.local/bin/run-claude
;;       ln -s ~/sem-dev-container/bins/run-codex ~/.local/bin/run-codex
;;     Codex logs in once: run-codex --exec codex login --device-auth.
;;     C-c a d r asks DSH, Claude or Codex, then opens/focuses that
;;     agent for this perspective through agent-shell (run-dsh /
;;     run-claude / run-codex --acp); a new shell always starts a new
;;     session.  C-c a d o resumes a session by ID, C-c a d l lists
;;     this project's sessions of all harnesses (date | harness | id |
;;     first message), and C-c a d s searches the transcripts with
;;     Consult.  C-c a d k / R / n / f kill, restart, clear or send a
;;     file to an agent (asks which only when several run).  One agent
;;     per project and harness.
;;     Old dsh-emacs web setup is still loaded but not in the menu:
;;     M-x my-dsh-open runs it, M-x my-dsh-kill stops it, and
;;     M-x my-dsh-open-web opens the browser setup page.
;; ------------------------------------------------------------------
(setq my-desktop-enable-dsh t)
(setq my-desktop-enable-dsh-acp t)

;; Default model for new DSH ACP sessions.  The ACP "model" option takes
;; the opaque provider/model pair from DSH's model list, not the bare id:
;;   ["deepseek-official","deepseek-flash"]
(setq my-desktop-dsh-acp-default-config-options
      '(("model" . "[\"deepseek-official\",\"deepseek-flash\"]")))
;; Default ACP config options for new Claude sessions, same shape:
;; (setq my-desktop-claude-acp-default-config-options '(("model" . "...")))
;; Default ACP config options for new Codex sessions, same shape:
;; (setq my-desktop-codex-acp-default-config-options
;;       '(("reasoning_effort" . "high")))

;; "Claude (work)" in the C-c a d r picker: Claude Code on the HOST, no
;; container, with the host login (~/.claude, `claude /login' once) and
;; its MCP servers.  Chat only; multi-agent runs never offer it.
;; (setq my-desktop-claude-work-acp-command '("claude-agent-acp"))
;; Another login dir (the personal one stays with run-claude):
;; (setq my-desktop-claude-work-acp-environment
;;       '("CLAUDE_CONFIG_DIR=/home/sem/.claude"))
;; (setq my-desktop-claude-work-acp-default-config-options
;;       '(("model" . "...")))

;; ------------------------------------------------------------------
;; 9c'. Work items (C-c a d w): one Org file of the branches in flight,
;;     their PRs and agent sessions, with a dashboard.
;;       C-c a d w n  new work for this branch: prefilled capture, write
;;                    a note, C-c C-c files it and starts an agent
;;       C-c a d w w  dashboard: RET resumes the latest session (offers
;;                    git switch), s pick a session, t state, o item,
;;                    a file a session, P PR, G Magit, M done, / project
;;       C-c a d w a  file an existing session under an item
;;     New shells are filed by themselves under the item of the
;;     project's current branch.  The file lives outside ~/Org (the
;;     rclone pull would drop it) and is git-ignored.
;; ------------------------------------------------------------------
(setq my-desktop-enable-work t)
(setq my-desktop-work-file "~/Org/work.org")
;; (setq my-desktop-work-states
;;       '("WIP(w)" "REVIEW(r)" "CHANGES(c)" "WAIT(p)" "|"
;;         "MERGED(m)" "DROPPED(d)"))
;; (setq my-desktop-work-base-branches '("main" "master" "develop"))
;; (setq my-desktop-work-fetch-pr nil) ; no `gh pr view' on new items

;; ------------------------------------------------------------------
;; 9d. Multi-agent runs (C-c a m) and podman (C-c p)
;;     Two agents on one project, side by side, driven by Emacs:
;;       C-c a m o  openspec: the lead drafts the change, the
;;                  implementer implements, the lead verifies + reviews,
;;                  the implementer fixes ... until the lead approves;
;;                  the lead archives.  No commits.
;;       C-c a m a  architecture: the architect designs, the critic
;;                  roasts it against the worktree (read-only), the
;;                  architect fixes or pushes back ... until the critic
;;                  approves.
;;       C-c a m i  implementer + reviewer: a menu (roles, models,
;;                  reviewer mount, rounds; C-c RET starts).  You
;;                  discuss the task with the implementer, C-c a m c
;;                  starts the plan; the reviewer roasts it until it
;;                  approves, the implementer presents it, C-c a m c
;;                  approves (or re-reviews your adjustments); then
;;                  code + review until the reviewer approves.  No
;;                  commits.
;;     o / a ask which agent (Claude, Codex or DSH) plays each role;
;;     defaults: lead/architect = Claude, impl/critic = DSH,
;;     implementer = DSH, reviewer = Claude.
;;       C-c a m s/c/p/k/l/r/m  status, continue, pause, abort, layout,
;;                  run folder/report, menu.
;;     Results go to <project>/.mas/<time>-<flow>/ (ignored through
;;     .git/info/exclude); prompts live in ~/.emacs.d/mas-prompts/.
;;     Needs run-dsh / run-claude / run-codex with --role/--outbox/
;;     --timeout and podman.  C-c p l lists running containers; RET copies the ID.
;; ------------------------------------------------------------------
(setq my-desktop-enable-mas t)
(setq my-desktop-enable-podman t)
;; Safeguard: at most this many review rounds per run.
(setq my-desktop-mas-max-iterations 20)
;; Where a run waits for C-c a m c (after-plan, before-archive):
(setq my-desktop-mas-gates '(after-plan))
;; openspec: every implementer fix round in a new session (nil: one
;; session per run), and how many implementer turns in a row without
;; progress (no new checked task, no code change) before the run pauses
;; (the first ones are retried in a fresh session; nil: no check):
(setq my-desktop-mas-fresh-sessions t)
(setq my-desktop-mas-no-progress-limit 2)
;; Default harness per role (claude, codex or dsh).  C-c a m o / a ask for
;; every role with these as defaults (RET keeps them); a harness may
;; also play both roles:
;; (setq my-desktop-mas-roles
;;       '((openspec (lead . claude) (impl . dsh))
;;         (architecture (architect . claude) (critic . dsh))
;;         (pair (implementer . dsh) (reviewer . claude))))
;; Implementer + reviewer (C-c a m i) menu defaults: review rounds per
;; phase, the reviewer's mount ("overlay": may build/test, writes never
;; reach the project; "ro"), models per role (ACP "model" values; none:
;; the harness default) and model suggestions per harness:
(setq my-desktop-mas-pair-rounds '((plan . 10) (code . 10)))
(setq my-desktop-mas-pair-reviewer-mount "overlay")
;; (setq my-desktop-mas-pair-models '((reviewer . "<model id>")))
;; (setq my-desktop-mas-model-choices
;;       '((dsh "[\"deepseek-official\",\"deepseek-flash\"]")))
;; Run folder name: .mas/<time>-<flow>/, time in this format:
;; (setq my-desktop-mas-run-dir-time-format "%Y-%m-%d-%H-%M-%S")
;; Container lifetime backstop (seconds) and the still-working notice:
;; (setq my-desktop-mas-run-timeout (* 6 60 60))
;; (setq my-desktop-mas-turn-idle-timeout (* 15 60))

;; ------------------------------------------------------------------
;; 9e. Databricks workbench (dbx-el, C-c d)
;;     Installed from GitHub on first start.  Needs the `databricks'
;;     CLI (auth from ~/.databrickscfg); uv for the Python REPL.
;;       C-c d d  menu          C-c d x  select context
;;       C-c d j/J  job / jobs  C-c d r/R  run / active runs
;;       C-c d c/C  clusters    C-c d w/W  warehouses
;;       C-c d s  SQL editor    C-c d h  query history
;;       C-c d p/P  pipelines   C-c d b  bundle menu
;;       C-c d g  graph         C-c d z  Python REPL
;;       C-c d !  watched runs  C-c d D  doctor
;;       C-c d o  open a pasted ID or workspace URL (job, run,
;;                cluster, warehouse, pipeline)
;;       C-c d f  favorite jobs: latest runs of each, RET opens the
;;                job, a adds, k removes, e edits the Org file
;;       *        (job/run page, jobs/runs list) star / unstar
;;     Favorites are per project: .dbx-el.org at the project root,
;;     created on the first star (no file = no favorites).  One heading
;;     per job, properties DBX_JOB_ID + DBX_CONTEXT; notes are fine.
;; ------------------------------------------------------------------
(setq my-desktop-enable-dbx t)
(setq my-desktop-dbx-mode-line t)
;; (setq my-desktop-dbx-favorites-file-name ".dbx-el.org")
(setq my-desktop-dbx-favorites-runs 10)     ; runs shown per favorite
(setq my-desktop-dbx-favorites-refresh 20)  ; seconds, while a run is active
;; Contexts (nil: use the ~/.databrickscfg profiles directly).  Put
;; real cluster / warehouse ids in desktop-config-local.el:
;; (setq my-desktop-dbx-contexts
;;       '((:name "dev" :profile "dev" :cluster "0612-..." :warehouse "1a2b...")
;;         (:name "prod" :profile "prod" :serverless t :warehouse "9f8e..."
;;          :catalog "main" :schema "analytics" :confirm t)))

;; ------------------------------------------------------------------
;; 10. Home tab
;; ------------------------------------------------------------------

;; (setq my-desktop-home-actions
;;       '(("Terminal" . my-term-new)
;;         ("Manga" . my-reader-open-manga)))
;; (setq my-desktop-home-folders
;;       '(("Org" . "~/Org")
;;         ("Downloads" . "~/Downloads")))

;; ------------------------------------------------------------------
;; 11. Extra keybindings (merged over machinery defaults)
;; ------------------------------------------------------------------

;; (setq my-desktop-keybindings
;;       '((global ("C-c z" . my-sidebar-toggle))
;;         (dired  ("C-c e" . my-reader-open-manga))))

;; ------------------------------------------------------------------
;; 12. Config/data editing (desktop-edit) and lexicon
;; ------------------------------------------------------------------

;; JSON/JS/TS indent width (apheleia's prettier follows it too):
;; (setq my-desktop-json-indent-level 2)
;; CSV: alignment width and size limits for auto-align/rainbow colors:
;; (setq my-desktop-csv-align-width 40)
;; (setq my-desktop-csv-align-size-limit (* 10 1024 1024))
;; (setq my-desktop-rainbow-csv-size-limit (* 10 1024 1024))
;; lexicon-org location (AI text transforms, C-c l ...); the module
;; warns and stays off until the checkout exists:
;; (setq my-desktop-lexicon-dir "~/github/Lexicon/emacs")
;; lexicon-cli backend (LEXICON_INFERENCE); nil keeps the tool default:
;; (setq my-desktop-lexicon-inference "bundled")

(provide 'desktop-config)
;;; desktop-config.el ends here
