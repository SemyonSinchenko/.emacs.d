# AGENTS.md - Emacs Configuration Agent Guidelines

This is an Emacs Lisp configuration repository. It contains **three coexisting
configurations**:

1. **IDE config** (`init.el` + `early-init.el`) - the classic modular
   configuration with `modules/core-*`, `modules/tools-*`, `modules/lang-*`.
   Kept lightweight: Eglot, tree-sitter, completion, Projectile, ECA.
   Org/org-roam, AI chat, social, etc. belong to the Desktop only.
2. **Emacs Desktop** (`desktop-init.el` + `desktop-config.el`) - a
   "desktop environment in Emacs": workspaces, terminals, feeds, media,
   AI assistant. All machinery lives in `modules/desktop-*`; all user
   settings live in one file, `desktop-config.el`.
3. **Minimal editor** (`minimal-editor-init.el`) - standalone fast config for
   a daemon + terminal clients (`emacsclient -t`). No LSP/Org stack.

## Project Structure

```
.emacs.d/
├── init.el                  # IDE config entry point (loads core/tools/lang modules)
├── early-init.el            # Pre-package init for the IDE config (frame params, no package auto-activation, Emacs 31 shim)
├── desktop-init.el          # Emacs Desktop entry point (machinery only, no user settings)
├── desktop-config.el        # Emacs Desktop user settings (the ONE file to edit)
├── minimal-editor-init.el   # Minimal daemon/TTY editor config
├── modules/                 # Configuration modules
│   ├── core-package.el      # package.el archives, use-package; activates only `my-ide-packages` (IDE)
│   ├── core-ui.el           # IDE appearance
│   ├── core-keys.el         # IDE global keybindings
│   ├── core-completion.el   # Vertico/Corfu/Orderless (IDE)
│   ├── desktop-config-defs.el # Desktop settings SCHEMA: every my-desktop-* defcustom + default
│   ├── desktop-core.el      # Desktop shared env: chrome, minibuffer, clock/battery, warnings
│   ├── desktop-ui.el        # Desktop theme (Catppuccin) + icons
│   ├── desktop-completion.el # Desktop minibuffer stack (no code completion)
│   ├── desktop-workspaces.el # perspective.el workspaces + per-workspace treemacs sidebar
│   ├── desktop-home.el      # dashboard.el-based Home tab
│   ├── desktop-keys.el      # Desktop keybindings table + root transient menu
│   ├── desktop-term.el      # ghostel terminals
│   ├── desktop-fm.el        # Dired / dirvish file management
│   ├── desktop-project.el   # project.el roots mapped to perspective workspaces
│   ├── desktop-kitsu.el     # Kitsu tracker: org dashboard, search, trending
│   ├── desktop-org.el       # Org + org-roam (Desktop daemon owns the roam DB)
│   ├── desktop-pomodoro.el  # pomm.el pomodoro timer + GNOME dbus notifications
│   ├── desktop-reader.el    # EPUB/CBZ/... reading + reading log
│   ├── desktop-roguelike.el # Roguelike copilot: ghostel game + gptel advisor
│   ├── desktop-media.el     # listen.el (mpv) music
│   ├── desktop-rss.el       # elfeed + elfeed-org
│   ├── desktop-social.el    # Lemmy, Bluesky, Hacker News, Reddit
│   ├── desktop-sync.el      # rclone sync jobs + transient menu
│   ├── desktop-torrent.el   # transmission-daemon RPC UI
│   ├── desktop-comms.el     # Telegram via telega (native or docker TDLib)
│   ├── desktop-ai.el        # gptel assistant; per-chat folders + ai-chats.db state
│   ├── desktop-roam-lbug.el # org-roam LadybugDB graph: always-on gptel roam_* tools
│   ├── desktop-dsh.el       # DSH web launcher + dsh-emacs client (fallback)
│   ├── desktop-dsh-acp.el   # DSH / Claude / Codex ACP agents through agent-shell (default)
│   ├── desktop-mas.el       # Multi-agent runs (C-c a m): openspec, architecture, pair flows
│   ├── desktop-agents.el    # C-c `: sidebar tree of agent-shells by perspective + status
│   ├── desktop-work.el      # C-c a d w: work items (branch, PR, ACP sessions) in one Org file + dashboard
│   ├── desktop-podman.el    # C-c p podman helpers (container picker)
│   ├── desktop-dbx.el       # dbx-el Databricks workbench under C-c d
│   ├── desktop-dbx-favorites.el # favorite jobs dashboard (loads with dbx-jobs)
│   ├── desktop-edit.el      # JSON/YAML/TOML/Markdown/CSV editing + apheleia
│   ├── desktop-git-explain.el # C-c g e: gptel explainer of uncommitted changes
│   ├── desktop-ocr.el       # C-c g r: open-code-review runs, findings inline in a diff
│   ├── desktop-lexicon.el   # lexicon-org AI text transforms
│   ├── lang-lsp.el          # Eglot (LSP), treesit-auto, Flymake, Apheleia
│   ├── lang-prog.el         # Language settings (Python, Java, Scala, Rust, ...)
│   ├── lang-metals-v2.el    # Opt-in Scala Metals v2 (enabled by `my-use-metals-v2')
│   ├── tools-dired.el       # Dired, Magit, terminal, Projectile (IDE)
│   └── tools-ai.el          # ECA (IDE)
├── lisp/                    # Vendored library code (on load-path; currently protobuf-mode.el)
├── mas-prompts/             # Prompt templates of the multi-agent flows (<flow>/<step>.md)
├── tests/                   # ERT tests (desktop-mas, desktop-podman, desktop-ocr, desktop-agents, desktop-work); stubbed, no network
├── custom.el                # Auto-generated by Customize; git-ignored, do not hand-edit
└── desktop-config-local.el  # Optional per-machine overrides; git-ignored
```

## Running the Configurations

```bash
# IDE config
emacs

# Emacs Desktop (the only supported way; do NOT run it as a daemon)
emacs -q -l ~/.emacs.d/desktop-init.el

# Minimal editor daemon
emacs --daemon --load ~/.emacs.d/minimal-editor-init.el
emacsclient -t /path/to/file
```

## Build/Lint/Test Commands

This is an Emacs configuration, not a compiled project. There is no formal
build process.

### Syntax / Load Checks

```bash
# Batch load check of the Desktop (also exercises module requires;
# module failures are isolated and reported as "[desktop]" messages)
emacs --batch -l ~/.emacs.d/desktop-init.el

# Byte-compile a single module to catch syntax/warning issues
emacs --batch -f batch-byte-compile modules/desktop-keys.el

# Basic load check of a single file
emacs --batch --eval "(setq load-path (cons \".\" load-path))" -l file.el --eval "(message \"OK\")"
```

Notes:

- `desktop-config.el` is intentionally never byte-compiled (it is a plain
  `setq` file loaded by `desktop-init.el`).
- `desktop-init.el` header documents the startup order; module load failures
  are non-fatal and collected in `my-desktop--warnings`.

### Inside Emacs

1. Load a file: `M-x load-file RET /path/to/file.el`
2. Evaluate a buffer/region: `M-x eval-buffer` / `M-x eval-region`
3. Reload Desktop settings after editing `desktop-config.el`:
   `M-x my-desktop-reload-config` (keys, menu, frame look apply live;
   package/module-flag changes need a restart)

### Linting and Formatting

The IDE config uses **Flymake** (not Flycheck) for linting and **Apheleia**
for formatting (both in `modules/lang-lsp.el`).

- Flymake: enabled in `prog-mode` buffers.
- Apheleia: format with `C-x x f` (bound in `core-keys.el`); Python uses
  `ruff`. JSON/JS/TS use 2-space indent (`js-indent-level` etc. in
  `lang-lsp.el`); `indent-tabs-mode` is nil by default.

For external linting:

```bash
emacs --batch -f batch-byte-compile file.el
```

### Running a Single Test

ERT tests live in `tests/`; they stub agent-shell, the launchers,
podman and ocr (a fake script in a throwaway Git repo), so they need no
containers or network:

```bash
emacs --batch -L modules -l ert -l tests/desktop-mas-tests.el \
      -f ert-run-tests-batch-and-exit
emacs --batch -L modules -l ert -l tests/desktop-podman-tests.el \
      -f ert-run-tests-batch-and-exit
emacs --batch -L modules -l ert -l tests/desktop-ocr-tests.el \
      -f ert-run-tests-batch-and-exit
emacs --batch -L modules -l ert -l tests/desktop-agents-tests.el \
      -f ert-run-tests-batch-and-exit
emacs --batch -L modules -l ert -l tests/desktop-work-tests.el \
      -f ert-run-tests-batch-and-exit
```

## Code Style Guidelines

### File Header Convention

All `.el` files should have the standard Emacs Lisp header:

```elisp
;;; filename.el --- Short description -*- lexical-binding: t; -*-

;;; Commentary:
;; Longer description of what this file does

;;; Code:

;; ... implementation ...

(provide 'filename)
;;; filename.el ends here
```

### Lexical Binding

Always include `lexical-binding: t` at the top of every file.

### Imports and Dependencies

- Use `require` for built-in features and repo modules; `use-package` for
  external packages (with `:ensure t`).
- The Desktop loads `desktop-config-defs` first in every machinery module:
  `(require 'desktop-config-defs)`.
- Use `declare-function` to suppress unknown function warnings.
- One-off external packages may use `:vc` (see `eca` in `tools-ai.el`).

### Naming Conventions

- User-facing commands/functions: `my-` prefix (`my-ai-chat`, `my-term-new`,
  `my-ws-switch`, `my-sync-menu`).
- Desktop settings variables: `my-desktop-*` (defined ONLY in
  `modules/desktop-config-defs.el`).
- Kebab-case everywhere. Private/internal helpers use `--`:
  `my-desktop--warn`, `my-keys--apply-context`.

### Keybinding Definitions

- IDE: `defvar` + `make-sparse-keymap` (or `defvar-keymap`, Emacs 29+),
  then `keymap-global-set` / `keymap-set`.
- Desktop: add entries to the `my-desktop--default-keys` table in
  `modules/desktop-keys.el` with a context (`global`, `dired`, `ghostel`,
  `social`, `ai`). User overrides from `my-desktop-keybindings` are applied
  on top (same key = user wins).
- Desktop keys already taken (do not shadow them):
  - `C-c w` - workspace prefix (perspective: switch/create/rename/close,
    buffer overview, `g` ghostel buffer picker); `C-x b` / `C-x k` are
    workspace-scoped.
  - `C-c s` - social prefix (b bluesky, h hackernews, l lemmy, r reddit,
    t telegram); `C-c K` - kitsu prefix (d dashboard, s search, t
    trending), bound only when `desktop-kitsu' is loaded;
    `C-c a` - AI prefix (a chat; d ACP agents menu, DSH, Claude or Codex
    [r run/focus (asks the harness, always a new session), o resume
    by session ID, l list project sessions, s search project
    transcripts, k kill, R restart, n clear buffer, f send a file;
    k/R/n/f ask only when both harnesses run; `w` work items, bound
    only when `desktop-work' is loaded: w dashboard, n new work for
    this branch (prefilled capture, C-c C-c files it and starts an
    agent), a attach a session, j jump to an item, f open the file
    `my-desktop-work-file']; one ACP agent per project and harness; f attach file, h history toggle, o open chat,
    r rename chat, l search, s save, g gptel-menu, z AI usage: Z-AI, DeepSeek, Claude;
    `m` nested multi-agent prefix, bound only when `desktop-mas' is
    loaded: o openspec flow, a architecture flow, i implementer +
    reviewer flow (transient menu of roles, models, reviewer mount and
    rounds; C-c RET starts), s status, c continue,
    p pause, k abort, l side-by-side layout, r run folder/report, m menu);
    `C-c l` - lexicon prefix (t transform, p prompt, d download, s status,
    r remove-last), bound only when `desktop-lexicon' is loaded;
    `C-c o` - org prefix (a agenda, t todo list, o fuzzy-pick a file in
    `my-desktop-orgnote-dir', ~/Orgnote; `p` nested pomodoro prefix:
    p transient, s/S/P start/stop/pause, c context, m modeline toggle) with
    the pomodoro sub-keys bound only when `desktop-pomodoro' is loaded.
  - `C-c n` - org-roam / OrgNote prefix (f find node, i insert node;
    S sync, F force sync, v validate config, c edit the orgnote-cli
    config.toml; the OrgNote keys only with `my-desktop-enable-orgnote').
  - `C-c b` - project prefix (`b` list/open a project workspace, `a` add
    a project, `s` built-in project switch dispatcher).
  - `C-c g` - git prefix (`g` Magit status of the project; difftastic
    diffs open maximized over the frame, treemacs too, and `q` restores
    the layout: `s` staged, `u` unstaged, `a` both vs HEAD, `f` pick one
    changed file incl. untracked; see modules/desktop-project.el; `e`
    LLM explainer, all changes or a file checklist, lockfiles skipped by
    default, bound only when `desktop-git-explain' is loaded; `r'
    open-code-review: transient of provider, model, concurrency, token
    budget and FROM...TO (default origin's default branch ... current
    branch) or uncommitted changes, C-c RET starts; the log streams at
    the bottom, then the diff opens maximized with the findings inline
    (fire-and-forget: a desktop notification announces the end, and a
    review that ends while you are in another workspace opens on the
    return to the run's one)
    (n/p, s/S send to the project's ACP agent unsubmitted, w/W copy, g
    rerun, l log, q restore), bound only when `desktop-ocr' is loaded).
    `C-c t` opens a new terminal at the current project perspective's
    root; `C-c T` prompts for a project root.
  - Top level: ``C-c ` `` (agents sidebar: agent-shells by perspective
    with a status sign, RET jumps, TAB folds, bound only when
    `desktop-agents' is loaded, otherwise the treemacs sidebar),
    `C-c ~` (treemacs sidebar, with `desktop-agents'), `C-c m` (sync menu),
    `C-c t` / `C-c T` (terminal), `C-c p` (podman prefix: `l` pick a
    running container, RET copies its ID; bound only when
    `desktop-podman' is loaded),
    `C-c M-w` (copy image at point), `C-c d` (dbx-el Databricks
    prefix `dbx-command-map`: `d` menu, `x` context, `s` SQL, `z`
    REPL, `D` doctor, `o` open ID / URL, plus ours: `f` favorite jobs
    (per project, `.dbx-el.org` at the root, created on the first
    star) and `*` star in dbx job/run pages and job/run lists (keys
    contexts `dbx` / `dbx-page`); bound only when `desktop-dbx' is
    loaded;
    the DSH web session is `M-x my-dsh-open`),
    `C-x x f` (apheleia format,
    bound by desktop-edit.el when `my-desktop-enable-apheleia').
  - `RET` in Dired opens video files (`my-desktop-video-extensions`)
    with `my-desktop-video-player` (default `mpv`), other files use
    `dired-find-file` as usual (see modules/desktop-fm.el).
  - `s-*` - roguelike copilot (Super prefix, bound in
    `my-roguelike-keymap`, active only in game terminal buffers via
    `my-roguelike-mode`; see modules/desktop-roguelike.el).
  - The root transient `my-desktop-menu` has no key binding; run it
    with `M-x my-desktop-menu`.

### Use-package Style

```elisp
(use-package package-name
  :ensure t
  :defer t                    ; Lazy load
  :bind ("C-c k" . command)
  :custom
  (var1 "value1")
  :config
  (setup-function))
```

### Error Handling

- Use `condition-case` for robust error handling; the Desktop reports
  non-fatal problems via `(my-desktop--warn "..." ...)` instead of failing
  startup.
- Use `when-let*` / `if-let*` for cleaner conditional logic.

### Formatting and Documentation

- Use Apheleia (`C-x x f`) and standard Elisp indentation.
- Keep lines under 80 characters when practical.
- Add docstrings to all public functions; comment complex sections in
  Russian or English (be consistent; the repo mixes both).

### Defcustom for User Options

```elisp
(defcustom my-module-setting "default"
  "Description for users."
  :type 'string
  :group 'my-desktop)
```

Important for Desktop settings: `desktop-config.el` is loaded BEFORE modules,
and `defcustom` never overwrites an already-bound variable - that is why user
`setq` values in `desktop-config.el` always win. Never hard-code tunables in
machinery code; add a `defcustom` to `desktop-config-defs.el` and read it.

## Emacs Desktop Conventions

- **Settings flow**: `desktop-config.el` (user, plain `setq`) ->
  `modules/desktop-config-defs.el` (schema with defaults) -> machinery
  modules that only read `my-desktop-*` variables.
- **Secrets and machine paths** belong in `desktop-config-local.el`
  (same format, git-ignored) or in dedicated git-ignored files.
  AI API keys come from environment variables named via `:key-env` in
  `my-desktop-ai-backends`; kitsu.app credentials live in `.kitsuauth`
  (two lines, git-ignored; `desktop-kitsu.el` refuses to run when git
  tracks it) - never put keys in tracked files.
- **Module flags**: `my-desktop-enable-*` booleans gate optional modules.
  `desktop-init.el` loads modules from a fixed ordered list; each entry can
  be `(module . flag-var)`.
- **Startup order** (see `desktop-init.el` header): hygiene -> environment ->
  load-path -> schema -> user config -> package bootstrap -> modules ->
  first frame (`my-desktop-first-frame-hook` for extra per-module setup).
- **First frame**: workspaces are initialized fresh from
  `my-desktop-workspaces` (no session persistence; save/restore is
  postponed - live processes like terminals/mpv cannot be serialized);
  `my-home-open` opens the Home tab; the sidebar is treemacs scoped
  per perspective. Extra per-module setup goes to
  `my-desktop-first-frame-hook`.
- **No server/daemon** for the Desktop: a stale "desktop" server socket broke
  `server-start` on relaunch; do not re-add daemon support.
- Desktop Org paths (`~/Org`, `$ORGNOTE_FOLDER/org-files/`, default
  `~/Orgnote/org-files/`) come from `my-desktop-org-dir` /
  `my-desktop-org-roam-dir`; the org-roam DB
  (`my-desktop-org-roam-db-file`, `~/.emacs.d/org-roam.db`) stays
  outside the OrgNote folder so orgnote-cli never syncs it.
- Work items (desktop-work): one heading per project branch in
  `my-desktop-work-file` (default `~/.emacs.d/work.org`, git-ignored,
  outside `~/Org` because the rclone pull would drop it); the state is
  the TODO keyword (`my-desktop-work-states`), properties :ID:
  :PROJECT: :BRANCH: :PR: :CREATED:, sessions are `acp:HARNESS:ID`
  links under `** Sessions`.  Every non-owned ACP shell is filed on
  `init-finished`: a session already listed stays put, else the
  shell's `my-work-id` item, else the item of the project's current
  branch; the label becomes the first prompt after the first turn.

## Multi-agent Runs (desktop-mas)

- Emacs is the orchestrator: flows are data in `my-mas--flows`
  (steps, roles, verdict transitions); agents only do or judge one step.
  Prompts are templates in `mas-prompts/<flow>/<step>.md` plus the shared
  `mas-prompts/schema.md` (`{{placeholder}}` syntax; an unknown
  placeholder is an error).
- Agents are agent-shell buffers started through
  `my-dsh-acp-start-owned` (owner marker `my-dsh-acp-owner`, ignored by
  the C-c a d commands) with launcher options `--role mas-<role>
  --outbox <run dir> --label sem.mas-run=<id> --name ... --timeout ...`.
- Steps hand off through JSON result files in
  `<project>/.mas/<time>-<flow>/` (`my-desktop-mas-run-dir-time-format`,
  default `2026-11-05-10-16-00`; ignored via `.git/info/exclude`, never
  a tracked file). Container names and labels use the run id
  `<YYYYmmdd-HHMMSS>-<flow>`. A step completes on `turn-complete`
  (`end_turn`) plus a valid result file; one reminder, then the run
  pauses.
- Only the lead escalates (`blocked` pauses the run). The openspec
  implementer may only report `done` (step key `:verdicts`); blockers
  are open findings that the lead's review decides, and it may amend
  `openspec/changes/<change>/` during review (`:may-edit`, exempt from
  the `:tamper` check).
- openspec fix rounds start the implementer in a fresh session and
  container (step key `:fresh`, `my-desktop-mas-fresh-sessions`;
  `my-mas--restart-agent`, names `mas-<id>-<role>-<gen>`, the old
  container is removed by name, never by the run label). The old agent
  goes first: the launchers allow one container per role and project
  (run-dsh exits 2 while the role lock is held), so the new one starts
  only after the old process exited and its container is gone. An
  agent whose process dies pauses the run with its stderr tail;
  C-c a m c restarts it fresh. Implementer
  steps are measured (`:progress`: checked tasks of the flow's `:tasks`
  file, code changes): a turn without progress or a blocking finding
  skips the review and is retried fresh, then the run pauses
  (`my-desktop-mas-no-progress-limit`). The prompts get `{{tasks}}` and
  `{{progress}}`. A pause after `blocked` or no progress offers a fresh
  session on C-c a m c. Each agent writes its own transcript,
  `.agent-shell/transcripts/<id>-<role>[-<gen>].md`.
- No orphan containers: a finished or aborted run kills both agent
  buffers and `podman rm -f`s whatever still carries its label;
  `kill-emacs-hook` does the same synchronously.
- The `pair` flow (C-c a m i): the operator discusses the task with the
  implementer (a `:discuss` step: one prompt, chat turns are ignored,
  C-c a m c ends it), the implementer writes `brief.md` + `plan.md` in
  the run folder, the reviewer (overlay mount: builds and tests, writes
  never reach the project) roasts the plan until it approves; the
  implementer presents it and C-c a m c asks approve / re-review /
  abort; then code + review until the reviewer approves. Steps carry
  `:phase` (plan, code): each phase has its own round count and limit
  (`my-desktop-mas-pair-rounds`, overridable per run in the menu).
  `:approve-clean` critiques may approve only with no open finding,
  minor ones included. Per-role models go to the agents as ACP config
  options (`my-dsh-acp-start-owned :config-options`).
- The `Claude (work)` ACP harness (`:host t` in `my-dsh-acp--harnesses`)
  runs `claude-agent-acp` on the host, no container, with the host
  Claude login (`my-desktop-claude-work-acp-command` / `-environment`).
  It is C-c a d only: `my-dsh-acp--mas-harnesses` drops it from runs and
  `my-dsh-acp-start-owned` refuses it.
- Roles are per run: C-c a m o / a ask which harness plays each role
  (defaults from `my-desktop-mas-roles'); steps, prompts and mounts
  depend on the role only, never on the harness.
- Nothing is ever committed by a run; commits stay the operator's.

## Common Tasks

### Adding a New IDE Module

1. Create `modules/xxx-yyy.el` with the standard header.
2. Add `(require 'xxx-yyy)` to `init.el` in the appropriate order
   (core -> tools -> lang).
3. `elpa/` is shared with the Desktop, and the IDE activates only the
   packages listed in `my-ide-packages` (`modules/core-package.el`)
   plus their dependencies: add every new IDE package there, or it
   will not load on the next start.

### Adding a New Desktop Module

1. Create `modules/desktop-xxx.el`; start it with
   `(require 'desktop-config-defs)` and read only `my-desktop-*` vars.
2. Add `defcustom`s for its settings to `modules/desktop-config-defs.el`.
3. Register it in the module list in `desktop-init.el` (use
   `(desktop-xxx . my-desktop-enable-xxx)` if it is optional), and add the
   flag `my-desktop-enable-xxx` to the schema.
4. Add a default (`setq`) line in `desktop-config.el` and, if needed,
   keybindings in `desktop-keys.el`.

### Adding a Keybinding

- IDE: edit the relevant module (`core-keys.el` for global bindings) using
  `keymap-set` / `global-set-key`.
- Desktop: add to `my-desktop--default-keys` in `modules/desktop-keys.el`
  (or document a user override in `desktop-config.el` via
  `my-desktop-keybindings`).

### Modifying Package Settings

- IDE: find the relevant module (`lang-lsp.el` for LSP/formatting) and edit
  its `:custom` section.
- Desktop: packages are bootstrapped in `desktop-init.el`; versions/flags go
  through `desktop-config.el` settings, not ad-hoc edits.

## System Dependencies

`README.org` lists the core, AI, and language-server tools: `git`,
`ripgrep`, `fd`, `curl`, `sqlite3` (org-roam), `unzip`; AI:
`lexicon-cli`; servers: `ty` + `ruff` (Python), `jdtls` (Java),
`metals` (Scala), `rust-analyzer` (Rust); `multimarkdown` (Markdown).
The Desktop modules additionally use (all optional, degrade gracefully):
`mpv` (music), `rclone` (sync), `transmission-daemon` (torrents),
`docker` (telega TDLib option), `podman` (C-c p, multi-agent runs),
`ocr` (open-code-review, C-c g r; configured with `ocr config`),
`databricks` CLI + `uv` (dbx-el, C-c d),
`lbug` (LadybugDB CLI: org-roam graph tools of the AI chat),
and a SearXNG instance (Desktop AI
web search, see `my-desktop-ai-searxng-url`).

## Files to Leave Alone

- `elpa/`, `quelpa/`, `eln-cache/`, `tree-sitter/`, `jdtls-workspace/` -
  installed packages and caches (git-ignored).
- `custom.el` - generated by Customize (git-ignored).
- `*.elc`, `*~` (backup files), `.cache/`, `ai-sessions/`, `ai-attachments/`,
  `ai-memory.org` (legacy, unused), `ai-chats.db`, `org-roam-lbug/`, `elfeed/`, `telega/`,
  `hackernews/`, `eca/`, `desktop-config-local.el`, `org-roam.db`, `work.org`,
  `.kitsuauth` - state and caches (git-ignored).
- Editor state (git-ignored): `auto-save-list/`, `savefile/`, `persist/`,
  `url/`, `transient/`, `recentf`, `bookmarks`, `projects`,
  `projectile-bookmarks.eld`, `nov-places`, `tramp`, `lem.plstore`,
  `.aider*` history.
- `openspec/` - archived change proposals (a spec-history folder, not
  runtime config); touch only if the task asks for it.

## Additional Resources

- [Emacs Lisp Manual](https://www.gnu.org/software/emacs/manual/html_node/elisp/)
- [Use-package Documentation](https://github.com/jwiegley/use-package)
