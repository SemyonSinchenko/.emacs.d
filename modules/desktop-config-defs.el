;;; desktop-config-defs.el --- Desktop settings schema and defaults -*- lexical-binding: t; -*-

;;; Commentary:
;; Central schema of every user-facing setting of the Emacs Desktop.
;; Machinery (desktop-init.el + modules) NEVER hard-codes tunables:
;; it reads them from here.  `desktop-config.el' (the user file) is
;; loaded BEFORE modules, and `defcustom' never overwrites an
;; already-bound value -- so user settings always win by construction.
;;
;; This file defines defaults only.  Do not put logic here.

;;; Code:

(defgroup my-desktop nil
  "Emacs Desktop: a GUI desktop-shell built on Emacs."
  :group 'environment)

;; ------------------------------------------------------------------
;; 1. Paths
;; ------------------------------------------------------------------

(defcustom my-desktop-org-dir "~/Org"
  "Root directory of Org files (synced via rclone)."
  :type 'directory
  :group 'my-desktop)

(defcustom my-desktop-org-roam-dir "~/Org/org-roam/org-files/"
  "Directory of the org-roam knowledge base."
  :type 'directory
  :group 'my-desktop)

(defcustom my-desktop-org-roam-db-file (locate-user-emacs-file "org-roam.db")
  "SQLite cache of org-roam.  Keep it outside synced note folders
\(`my-desktop-orgnote-dir'): it is rebuilt from the notes anyway."
  :type 'file
  :group 'my-desktop)

(defcustom my-desktop-org-agenda-files nil
  "List of org files with TODOs for the agenda widget.
Nil disables the agenda widget on the Home tab."
  :type '(repeat file)
  :group 'my-desktop)

(defcustom my-desktop-manga-dir nil
  "Directory with manga/comics (CBZ/CBR).  Nil = prompt each time."
  :type '(choice directory (const nil))
  :group 'my-desktop)

(defcustom my-desktop-music-dir nil
  "Directory with the music library.  Nil = prompt each time."
  :type '(choice directory (const nil))
  :group 'my-desktop)

(defcustom my-desktop-downloads-dir "~/Downloads"
  "Default downloads directory."
  :type 'directory
  :group 'my-desktop)

(defcustom my-desktop-ai-attachments-dir
  (expand-file-name "ai-attachments" user-emacs-directory)
  "Parent directory of per-chat attachment folders.
Each chat gets its own subfolder (named after the session id);
the assistant can only read files in the current chat's folder."
  :type 'directory
  :group 'my-desktop)

(defcustom my-desktop-ai-db-file
  (expand-file-name "ai-chats.db" user-emacs-directory)
  "SQLite database holding the assistant's state: session titles
and config, attachments, agent memory and the opt-in full-text
history index.  Requires Emacs built with sqlite support."
  :type 'file
  :group 'my-desktop)

(defcustom my-desktop-ai-markitdown "markitdown"
  "markitdown executable used to convert attached documents
(pdf, docx, xlsx, pptx, ...) to clean markdown text.  Looked up
on PATH, then in ~/.local/bin.  Install with:
uv tool install \"markitdown[all]\""
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-ai-history-default nil
  "Whether new AI chats are indexed into the shared history.
The assistant can search the transcripts of opted-in chats from
any chat.  Toggle per chat with `my-ai-history-toggle'."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-reading-log-file nil
  "Org file receiving reading-log entries.  Nil disables logging."
  :type '(choice file (const nil))
  :group 'my-desktop)

(defcustom my-desktop-reading-log-auto t
  "Append an entry to the reading log automatically when a
document opened in emacs-reader is closed."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-reader-dir nil
  "Directory of a locally built emacs-reader (the folder that
contains reader.el), e.g. \"~/src/emacs-reader\".  When set, it is
added to `load-path' so the reader module can require it.  Build:
clone https://codeberg.org/MonadicSheep/emacs-reader and run
\"make all\" (needs gcc, make, and mupdf >= 1.26 headers)."
  :type '(choice directory (const nil))
  :group 'my-desktop)

(defcustom my-desktop-reader-mode-alist nil
  "Extra `auto-mode-alist' entries for document formats.
Each entry is (REGEX . MODE-SYMBOL); for example a regexp
matching CBZ files mapped to the emacs-reader mode.  Entries
are only applied when the mode exists.  emacs-reader adds its
own associations once it is installed.
Only applied when the mode exists; emacs-reader provides its own
associations once installed."
  :type '(repeat cons)
  :group 'my-desktop)

(defcustom my-desktop-snippets-dir
  (expand-file-name "snippets" user-emacs-directory)
  "Directory with personal yasnippet snippets, shared with the
IDE and minimal editor configs (per-mode subdirectories, e.g.
snippets/org-mode/hugofigure)."
  :type 'directory
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 2. Appearance
;; ------------------------------------------------------------------

(defcustom my-desktop-font nil
  "Default font, e.g. \"JetBrainsMono Nerd Font-11\".  Nil = don't set."
  :type '(choice string (const nil))
  :group 'my-desktop)

(defcustom my-desktop-frame-opacity 96
  "Frame text-background opacity in percent (1-100).
Below 100 the GNOME wallpaper shows through.  100 = opaque."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-frame-undecorated t
  "Create frames without WM decorations (borderless)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-frame-maximized t
  "Maximize frames on creation."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-show-menubar nil
  "Show the menu bar.  Nil hides menu/tool/scroll bars."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-mini-window-height 0.5
  "Maximum height of the minibuffer and echo area.
A float is a fraction of the frame height; an integer is a number
of lines.  Multi-line reports (e.g. the C-c a z usage dashboard)
are cut off when they need more than this."
  :type '(choice (float :tag "Fraction of frame") integer)
  :group 'my-desktop)

(defcustom my-desktop-theme-flavor 'frappe
  "Catppuccin flavor: latte, frappe, macchiato, mocha, or none."
  :type '(choice (const latte) (const frappe) (const macchiato)
                 (const mocha) (const none))
  :group 'my-desktop)

(defcustom my-desktop-use-icons nil
  "Use nerd-icons (requires a Nerd Font installed system-wide)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-display-time t
  "Show clock in the mode line."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-display-battery t
  "Show battery status in the mode line (when a battery exists)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-ask-on-exit t
  "Ask for confirmation before C-x C-c kills Emacs."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-banner-image nil
  "Path to an image (png/jpg/gif) shown on the Home tab.
Nil uses the built-in text banner."
  :type '(choice file (const nil))
  :group 'my-desktop)

(defcustom my-desktop-banner-title "Desktop"
  "Title string shown on the Home tab."
  :type 'string
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 3. Workspaces and session
;; ------------------------------------------------------------------

(defcustom my-desktop-workspaces '("Workspace 1")
  "Ordered list of workspace (perspective) names.
Every session starts fresh with this list; rely on add / delete /
rename (sidebar keys and C-c w ...) to shape it."
  :type '(repeat string)
  :group 'my-desktop)

(defcustom my-desktop-default-workspace "Workspace 1"
  "Name of the workspace the session starts in."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-tab-workspaces-max-width nil
  "Max width in columns of the top-bar workspaces widget.
Nil (the default) gives the widget every free column left of the
clock: workspace names are shortened only when the widget would
otherwise wrap the top bar to a second line."
  :type '(choice integer (const nil))
  :group 'my-desktop)

(defcustom my-desktop-tab-workspaces-name-width nil
  "Max width in columns of one workspace name in the top bar.
Longer names end with an ellipsis.  Nil (the default) keeps full
names while there is room."
  :type '(choice integer (const nil))
  :group 'my-desktop)

(defcustom my-desktop-treemacs-root "~"
  "Root directory the treemacs sidebar offers in every workspace.
It is seeded once per workspace, so the sidebar never asks for a
root project on first show."
  :type 'directory
  :group 'my-desktop)

(defcustom my-desktop-sidebar-autoshow nil
  "Open the treemacs sidebar automatically on the first frame.
When nil (the default), press \"C-c ~\" once to show it (\"C-c `\"
when `my-desktop-enable-agents' is nil); the root project is
seeded either way, so treemacs never asks for one."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-agents t
  "Load desktop-agents: \"C-c `\" shows a sidebar tree of agent-shells.
The treemacs file tree moves to \"C-c ~\"."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-agents-signs
  '((running . "🟢")
    (idle . "✓")
    (blocked . "🟡")
    (starting . "…"))
  "Status signs of the agents sidebar.
`blocked' means the agent waits for a permission or an answer."
  :type '(alist :key-type symbol :value-type string)
  :group 'my-desktop)

(defcustom my-desktop-agents-sign-columns 3
  "Columns reserved for the sign at the right edge of the sidebar.
Raise it if a wide emoji gets clipped by the window edge."
  :type 'natnum
  :group 'my-desktop)

(defcustom my-desktop-agents-refresh-seconds 1
  "Seconds between status checks while the agents sidebar is on.
Applies the next time the sidebar is opened."
  :type 'number
  :group 'my-desktop)

(defcustom my-desktop-sidebar-width nil
  "Fixed sidebar width in columns.  Nil = derive from fraction."
  :type '(choice integer (const nil))
  :group 'my-desktop)

(defcustom my-desktop-sidebar-fraction 6
  "Sidebar takes 1/N of the frame width (used when width is nil)."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-first-frame-hook nil
  "Functions run once on the first frame, after workspaces,
sidebar and Home are set up.  Set in desktop-config-local.el to
open per-machine startup content."
  :type 'hook
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 3b. Git: Magit commits, difftastic diffs
;; ------------------------------------------------------------------

(defcustom my-desktop-magit-inline-diff nil
  "Whether Magit's commit popup starts with `--verbose'.
When nil, the staged diff is not appended to COMMIT_EDITMSG.  The
commit-time diff buffer still shows it, unless it is larger than
`my-desktop-magit-max-diff-size'.  Toggle `-v' in the commit popup
to get an inline diff for one commit."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-magit-max-diff-size (* 2 1024 1024)
  "Maximum size of a diff Magit may handle automatically.
Above this size the inline verbose diff is removed from the commit
message buffer before it is fontified, and the automatic commit-time
diff buffer is suppressed.  Use `C-c C-d' to show the diff on
demand.  Nil disables both guards.  Sizes are compared in characters;
the staged-diff check stops git after one character more than the
limit."
  :type '(choice natnum (const nil))
  :group 'my-desktop)

(defcustom my-desktop-difftastic-executable "difft"
  "Difftastic executable used by the C-c g diff commands.
A command name looked up in `exec-path', or an absolute path."
  :type 'string
  :group 'my-desktop)

;; C-c g e: LLM explainer of uncommitted changes (desktop-git-explain).

(defcustom my-desktop-enable-git-explain t
  "Load desktop-git-explain: `C-c g e' explains uncommitted changes.
Uses the gptel backends of the AI module (`my-desktop-enable-ai')."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-git-explain-backend nil
  "Name of the gptel backend for explainers, from `my-desktop-ai-backends'.
Nil uses the default backend (the first one with a key)."
  :type '(choice string (const nil))
  :group 'my-desktop)

(defcustom my-desktop-git-explain-model nil
  "Model symbol for explainers, e.g. `deepseek-flash'.
Nil uses the backend's default model."
  :type '(choice symbol (const nil))
  :group 'my-desktop)

(defcustom my-desktop-git-explain-budget 400000
  "Maximum size of an explainer request, in characters.
When the change does not fit, full file texts are dropped first,
then the diff falls back from function context to plain context."
  :type 'natnum
  :group 'my-desktop)

(defcustom my-desktop-git-explain-exclude
  '(;; Lockfiles: huge, generated, often committed.
    "uv.lock" "poetry.lock" "Pipfile.lock" "pdm.lock"
    "Cargo.lock"
    "package-lock.json" "npm-shrinkwrap.json" "yarn.lock"
    "pnpm-lock.yaml" "bun.lock" "bun.lockb"
    "go.sum" "Gemfile.lock" "composer.lock" "flake.lock" "mix.lock"
    "pubspec.lock" "Podfile.lock" "Package.resolved" "gradle.lockfile"
    ;; Build output.
    "*.min.js" "*.min.css" "*.map")
  "Glob patterns of changed files the explainer skips by default.
A pattern without a slash matches the file name, one with a slash
the path from the repository root.  Skipped files can still be
marked in the `C-c g e s' checklist."
  :type '(repeat string)
  :group 'my-desktop)

(defcustom my-desktop-git-explain-max-file-size 65536
  "Diff size (characters) above which a file is skipped by default."
  :type 'natnum
  :group 'my-desktop)

(defcustom my-desktop-git-explain-language "English"
  "Language the explainer is written in."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-git-explain-instructions
  '("AGENTS.md" "CLAUDE.md" "REVIEW.md")
  "Project instruction files sent with an explainer, when present."
  :type '(repeat string)
  :group 'my-desktop)

(defcustom my-desktop-git-explain-instructions-max 16000
  "Maximum characters sent from each instruction file."
  :type 'natnum
  :group 'my-desktop)

;; C-c g r: open-code-review runs with inline findings (desktop-ocr).

(defcustom my-desktop-enable-ocr t
  "Load desktop-ocr: `C-c g r' runs open-code-review (ocr).
The commands report a missing `my-desktop-ocr-executable' on use."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-ocr-executable "ocr"
  "open-code-review executable, a name in `exec-path' or a path."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-ocr-config-file "~/.opencodereview/config.json"
  "ocr config file; read only to complete providers and models."
  :type 'file
  :group 'my-desktop)

(defcustom my-desktop-ocr-provider nil
  "Default `--provider' of ocr runs.  Nil uses the ocr config's."
  :type '(choice string (const nil))
  :group 'my-desktop)

(defcustom my-desktop-ocr-model nil
  "Default `--model' of ocr runs.  Nil uses the provider's default."
  :type '(choice string (const nil))
  :group 'my-desktop)

(defcustom my-desktop-ocr-concurrency nil
  "Default `--concurrency' (concurrent subtasks).  Nil: ocr's own (8)."
  :type '(choice natnum (const nil))
  :group 'my-desktop)

(defcustom my-desktop-ocr-max-tokens-budget nil
  "Default `--max-tokens-budget' (total tokens).  Nil: unlimited."
  :type '(choice natnum (const nil))
  :group 'my-desktop)

(defcustom my-desktop-ocr-default-from nil
  "Default base ref of a reviewed range.
Nil uses the remote's default branch (origin/HEAD), else the first
existing of origin/main, origin/master, main, master."
  :type '(choice string (const nil))
  :group 'my-desktop)

(defcustom my-desktop-ocr-extra-args nil
  "Extra arguments of every ocr review, e.g. (\"--effort\" \"high\")."
  :type '(repeat string)
  :group 'my-desktop)

(defcustom my-desktop-ocr-notifications t
  "Send a desktop notification (D-Bus) when an ocr run finishes."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-ocr-comment-width 90
  "Width at which inline ocr findings are filled."
  :type 'natnum
  :group 'my-desktop)

(defcustom my-desktop-ocr-send-preamble
  "Findings of an automated code review (open-code-review, %s).
Check each one against the code: fix the valid ones, and say which
ones you reject and why."
  "Text before findings sent to an ACP agent; %s is the reviewed range."
  :type 'string
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 4. Terminal
;; ------------------------------------------------------------------

(defcustom my-desktop-term-default-dir nil
  "Default directory for new terminals.  Nil = current default."
  :type '(choice directory (const nil))
  :group 'my-desktop)

(defcustom my-desktop-enable-ghostel t
  "Use ghostel (libghostty) terminals.  See M-x ghostel-download-module."
  :type 'boolean
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 5. Module flags (off = module not loaded at all)
;; ------------------------------------------------------------------

(defcustom my-desktop-enable-media t
  "Load the media module (listen.el + mpv)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-reader t
  "Load the reading module (nov.el; emacs-reader when installed)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-rss t
  "Load the RSS module (elfeed + elfeed-org)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-lem t
  "Load the Lemmy client (lem.el).  Set `my-desktop-lem-instance-url'."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-lem-instance-url nil
  "URL of your Lemmy instance, e.g. \"https://lemmy.ml\".
Nil: `lem' asks or errors on first use -- set it in
desktop-config.el."
  :type '(choice string (const nil))
  :group 'my-desktop)

(defcustom my-desktop-lem-username nil
  "Your Lemmy username (optional; skips the username prompt)."
  :type '(choice string (const nil))
  :group 'my-desktop)

(defcustom my-desktop-enable-bluesky t
  "Load the Bluesky client.
Credentials via auth-source: machine bsky.social, login = your
handle, password = an app password."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-hackernews t
  "Load the Hacker News client."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-elfeed-tube t
  "Load elfeed-tube (YouTube integration for elfeed)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-dirvish t
  "Enhance Dired with dirvish (previews, richer UI)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-dired-hide-dotfiles t
  "Hide dotfiles in Dired buffers by default.
Toggle visibility in a Dired buffer with M-x `my-dired-toggle-hidden'."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-dired-omit-files "^\\."
  "Regexp of file names Dired hides when `my-desktop-dired-hide-dotfiles' is on.
By default every name starting with a dot (dotfiles) is hidden."
  :type 'regexp
  :group 'my-desktop)

(defcustom my-desktop-video-player "mpv"
  "Command used to play video files, e.g. \"mpv\" or \"mpv --fs\".
Used by Dired (RET on a video file, see `my-desktop-video-extensions')
and by telega (video messages).  telega's own default prefers ffplay
when ffmpeg is installed, which renders some codecs as a garbled
picture with working sound; \"mpv\" fixes that.  Set to nil to
disable: telega falls back to its own default player and Dired opens
videos in Emacs."
  :type '(choice (const :tag "Disabled (Emacs / telega defaults)" nil)
                 (string :tag "Player command"))
  :group 'my-desktop)

(defcustom my-desktop-video-extensions
  '("mp4" "mkv" "webm" "m4v" "avi" "mov" "mpg" "mpeg" "wmv" "flv" "ogv" "ts")
  "Video file extensions Dired opens with `my-desktop-video-player'."
  :type '(repeat string)
  :group 'my-desktop)

(defcustom my-desktop-enable-popper t
  "Load popper (toggleable popup windows)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-org-roam t
  "Enable org-roam (Desktop daemon becomes the single DB owner)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-orgnote nil
  "Sync the OrgNote folder with an OrgNote server through orgnote-cli.
Needs `orgnote-cli' (npm install -g orgnote-cli) and its accounts in
`my-desktop-orgnote-config-file'."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-orgnote-config-file "~/.config/orgnote/config.toml"
  "orgnote-cli config: TOML `[[accounts]]' tables (name, remoteAddress,
token, rootFolder, ignorePatterns, ...).  Passed to the CLI as
$ORGNOTE_CONFIG_PATH.  It holds the API token: keep it outside the repo."
  :type 'file
  :group 'my-desktop)

(defcustom my-desktop-orgnote-account nil
  "Account name of `my-desktop-orgnote-config-file' to sync.
Nil: the only account, or ask when there are several (autosync then
uses the first one)."
  :type '(choice (const :tag "Ask / first" nil) string)
  :group 'my-desktop)

(defcustom my-desktop-orgnote-dir (or (getenv "ORGNOTE_FOLDER") "~/Orgnote")
  "Folder of the OrgNote notes (orgnote-cli rootFolder), searched by
C-c o o.  Defaults to $ORGNOTE_FOLDER, else ~/Orgnote."
  :type 'directory
  :group 'my-desktop)

(defcustom my-desktop-orgnote-cli "orgnote-cli"
  "orgnote-cli executable."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-orgnote-autosync nil
  "Sync with the OrgNote server after saving a file of the OrgNote folder."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-orgnote-autosync-delay 10
  "Seconds after the last save before the autosync runs.
Saves within the delay are batched into one sync."
  :type 'number
  :group 'my-desktop)

(defcustom my-desktop-orgnote-debug nil
  "Pass --debug to orgnote-cli (output in the *orgnote* buffer)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-roam-lbug nil
  "Load desktop-roam-lbug: a LadybugDB graph snapshot of the org-roam
notes, queried by the AI chat through the always-on gptel tools
roam_search, roam_node and roam_query.  Installs org-roam-lbug from
GitHub (package-vc) on first start.  Needs `my-desktop-enable-org-roam'
and the `lbug' CLI (`my-desktop-roam-lbug-executable')."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-roam-lbug-url
  "https://github.com/SemyonSinchenko/org-roam-ladybug"
  "Git URL org-roam-lbug is installed from."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-roam-lbug-executable "lbug"
  "LadybugDB CLI: a name on PATH or a full path."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-roam-lbug-hub-tags '("umbrella")
  "Org-roam tags of hub notes (Node.is_hub in the graph)."
  :type '(repeat string)
  :group 'my-desktop)

(defcustom my-desktop-roam-lbug-sync-on-call nil
  "Rebuild a stale graph before a tool answers (blocks Emacs for the
build).  Nil: the answer only carries an out-of-sync warning."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-org-modern t
  "Enable org-modern visuals in Org buffers."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-pomodoro t
  "Load the pomodoro module (pomm.el, C-c o p ...)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-reader-install nil
  "Reserved: install emacs-reader automatically (not implemented yet).
Until then: build it yourself, see
https://codeberg.org/MonadicSheep/emacs-reader (needs mupdf >= 1.26)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-torrent nil
  "Load the torrent module (transmission.el + transmission-daemon)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-telega nil
  "Load telega (Telegram client).  Needs a telega-server: either
built locally against TDLib, or run in Docker -- see
`my-desktop-telega-docker'."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-telega-emoji-images nil
  "When non-nil, telega renders emoji as SVG images via librsvg.
Keep nil (default): emoji are shown as plain Unicode text, which
renders correctly through Emacs' font stack.  Set t only if your
librsvg renders telega's emoji SVGs correctly on your machine."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-telega-docker nil
  "When non-nil, telega runs its server in the
zevlg/telega-server Docker container instead of a locally built
one.  Requires the `docker' CLI (podman users: podman-docker)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-telega-proxies nil
  "Optional MTProto proxies for telega, e.g. when Telegram is
blocked.  Each entry is a plist as documented in
`telega-proxies'.  Example:
  (((:server \"1.2.3.4\" :port 8080 :enable t
     :type (:@type \"proxyTypeSocks5\" :username \"u\"
            :password \"p\"))))"
  :type '(repeat plist)
  :group 'my-desktop)

(defcustom my-desktop-enable-ai t
  "Load the gptel-based assistant module."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-quelpa nil
  "Bootstrap quelpa at startup (needed only for git-only packages)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-apheleia t
  "Format code/config buffers with apheleia: automatically in
JSON/YAML/TOML buffers, on demand with C-x x f.  Formatter wiring
mirrors modules/lang-lsp.el (ruff for Python)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-yasnippet t
  "Enable yasnippet in the Desktop, loading the personal snippets
from `my-desktop-snippets-dir' (same templates as the IDE)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-lexicon t
  "Load the lexicon-org module (AI text transforms, C-c l ...).
Needs the local checkout from `my-desktop-lexicon-dir'."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-kitsu t
  "Load the Kitsu tracker module (dashboard, search and trending
in org files).  Credentials come from `my-desktop-kitsu-auth-file'."
  :type 'boolean
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 6. RSS
;; ------------------------------------------------------------------

(defcustom my-desktop-elfeed-org-files '("~/Org/feeds.org")
  "Org files defining elfeed subscriptions (elfeed-org)."
  :type '(repeat file)
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 7. Sync (rclone)
;; ------------------------------------------------------------------

(defcustom my-desktop-sync-jobs
  '((:name "semsync"
           :remote "semdav:/"
           :local "~/Org/"
           :args ("--create-empty-src-dirs" "--fast-list" "-v"
                  "--exclude" "elfeed/data/**")))
  "List of rclone jobs shown in the sync menu.
Each job is a plist:
  :name   label shown in menus
  :remote rclone remote path (source)
  :local  local directory (destination, ~ is expanded)
  :args   list of extra rclone arguments
  :on-success optional function run after a successful non-dry-run
              (the pull job uses `my-sync-pull-refresh-baseline' to
              refresh the back-sync baseline)."
  :type '(repeat plist)
  :group 'my-desktop)

(defcustom my-desktop-backsync-files '("inbox-mobile.org" "tasks.org")
  "Files (relative to `my-desktop-org-dir') pushed back to the remote
by `my-sync-backsync'.  The remote stays ground truth for everything
else; these are the user-facing exceptions.  On a server-side change
the push is rejected and a conflict-resolution session opens."
  :type '(repeat string)
  :group 'my-desktop)

(defcustom my-desktop-backsync-db-file
  (expand-file-name ".cache/org-backsync.db" user-emacs-directory)
  "SQLite database with the back-sync baseline: the server state of
`my-desktop-backsync-files' at the last successful exchange.  Lives
under `.cache/', which is git-ignored."
  :type 'file
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 8. Torrent
;; ------------------------------------------------------------------

(defcustom my-desktop-torrent-host "localhost"
  "Host running the transmission-daemon RPC."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-torrent-port 9091
  "Port of the transmission-daemon RPC."
  :type 'integer
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 9. AI assistant (gptel)
;; ------------------------------------------------------------------

(defcustom my-desktop-ai-backends nil
  "List of AI backends.  The first with a key present wins.
API keys ALWAYS come from environment variables (:key-env) --
never write them into this file.

Each entry is a plist:
  :name     label (e.g. \"openrouter\")
  :type     \'openai (default: any OpenAI-compatible API) or
            \'deepseek (gptel\\='s native backend; host, endpoint and
            model defaults are built in, :host/:endpoint ignored)
  :host     host, e.g. \"openrouter.ai\" (no scheme; :type openai)
  :endpoint optional path, e.g. \"/api/v1/chat/completions\"
  :key-env  name of the environment variable holding the API key
  :models   list of model symbols, first is default (optional for
            :type deepseek)
  :stream   t for streaming (optional)

Examples:
  ((:name \"deepseek\"
           :type deepseek
           :key-env \"DEEPSEEK_API_KEY\"
           :stream t)
   (:name \"openrouter\"
           :host \"openrouter.ai\"
           :endpoint \"/api/v1/chat/completions\"
           :key-env \"OPENROUTER_API_KEY\"
           :models (anthropic/claude-3.5-sonnet)
           :stream t))"
  :type '(repeat plist)
  :group 'my-desktop)

(defcustom my-desktop-ai-directives
  '(("default" .
     "You are the user's desktop assistant with persistent state across chats.

- MEMORY: distilled, durable notes (\"user prefers X\", \"never
  mention Y\").  Check memory_search whenever a user preference or a
  past decision might matter; save durable facts with memory_save.
  Do not save chit-chat.
- HISTORY: raw past conversations the user opted in.  When the user
  refers to earlier discussions (\"as we discussed\", \"that pdf last
  week\"), use history_search, then history_read for details.  Links
  returned there point into other chats: cite them to the user; you
  cannot open other chats' files.
- FILES: this chat has a private attachments folder; it is the only
  filesystem you have.  list_attachments enumerates it,
  read_attachment reads from it.

Memory is distilled, history is raw.  Unsure?  memory_search first,
then history_search."))
  "Alist of personas: NAME . SYSTEM-PROMPT."
  :type '(alist :key-type string :value-type string)
  :group 'my-desktop)

(defcustom my-desktop-enable-reddit t
  "Load the Reddit client (reddigg).  Requires the browser-gt
Emacs package (auto-installed), the browser-gt browser extension,
and a logged-in Reddit session in that browser."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-reddit-subs nil
  "Subreddits shown by reddigg's main view,
e.g. \='(\"emacs\" \"lisp\" \"linux\")."
  :type '(repeat string)
  :group 'my-desktop)

(defcustom my-desktop-ai-sessions-dir
  (expand-file-name "ai-sessions" user-emacs-directory)
  "Directory where gptel chat sessions are persisted as Org
files.  Sessions are saved automatically after every response."
  :type 'directory
  :group 'my-desktop)

(defcustom my-desktop-ai-fetch-limit 10000
  "Characters per paged tool read (web_fetch, history_read).
The tool result states the offset to continue from."
  :type 'natnum
  :group 'my-desktop)

(defcustom my-desktop-ai-search 'none
  "Web-search backend for the assistant: none or searxng."
  :type '(choice (const none) (const searxng))
  :group 'my-desktop)

(defcustom my-desktop-ai-searxng-url nil
  "SearXNG instance URL providing JSON output, e.g.
\"http://localhost:8888/search\".  Required when search is searxng."
  :type '(choice string (const nil))
  :group 'my-desktop)

(defcustom my-desktop-ai-search-limit 5
  "Maximum search results returned to the assistant."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-ai-attachment-max-size (* 2 1024 1024)
  "Maximum file size the assistant may read via its tools."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-ai-zai-api-url "https://api.z.ai"
  "Base URL of the Z-AI monitor API used by the usage dashboard
(`my-ai-usage', C-c a z)."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-ai-zai-api-key-env "ZAI_API_KEY"
  "Environment variable that holds the Z-AI coding-plan API key."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-ai-enable-claude-usage t
  "Show the Claude subscription limits column in `my-ai-usage' (C-c a z)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-ai-claude-usage-url
  "https://api.anthropic.com/api/oauth/usage"
  "Claude subscription usage endpoint (the one behind Claude Code /usage).
Undocumented; it takes the subscription OAuth token, not an API key."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-ai-claude-credentials-file "~/.claude/.credentials.json"
  "Claude Code credentials file holding the subscription OAuth token.
Only read, never written: Claude Code refreshes the token when it runs."
  :type 'file
  :group 'my-desktop)

(defcustom my-desktop-ai-claude-oauth-token-env "CLAUDE_CODE_OAUTH_TOKEN"
  "Environment variable with a Claude OAuth token (e.g. `claude setup-token').
When set, it is used instead of `my-desktop-ai-claude-credentials-file'."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-ai-deepseek-api-url "https://api.deepseek.com"
  "Base URL of the DeepSeek API (account balance, C-c a z)."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-ai-deepseek-api-key-env "DEEPSEEK_API_KEY"
  "Environment variable that holds the DeepSeek API key."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-ai-deepseek-peak-windows '((1 . 4) (6 . 10))
  "DeepSeek peak hours as (START . END) UTC hour ranges.
Half-open: START inclusive, END exclusive.  Monday-Friday only;
weekends and Chinese public holidays are off-peak all day."
  :type '(repeat (cons natnum natnum))
  :group 'my-desktop)

(defcustom my-desktop-ai-deepseek-cn-holidays
  '("2026-01-01" "2026-01-02" "2026-01-03"
    "2026-02-15" "2026-02-16" "2026-02-17" "2026-02-18" "2026-02-19"
    "2026-02-20" "2026-02-21" "2026-02-22" "2026-02-23"
    "2026-04-04" "2026-04-05" "2026-04-06"
    "2026-05-01" "2026-05-02" "2026-05-03" "2026-05-04" "2026-05-05"
    "2026-06-19" "2026-06-20" "2026-06-21"
    "2026-09-25" "2026-09-26" "2026-09-27"
    "2026-10-01" "2026-10-02" "2026-10-03" "2026-10-04" "2026-10-05"
    "2026-10-06" "2026-10-07")
  "Chinese public holidays (ISO dates) that are off-peak all day.
Taken from the State Council 2026 holiday notice; extend the list
when the next year's schedule is published."
  :type '(repeat string)
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 9b. DSH (DeepSeek Harness dev container, see sem-dev-container)
;; ------------------------------------------------------------------

(defcustom my-desktop-enable-dsh nil
  "Load desktop-dsh: start/reconnect DSH containers from the Desktop.
Needs the `run-dsh' launcher (sem-dev-container/bins/run-dsh,
symlinked into ~/.local/bin) and podman/docker."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-dsh-command "run-dsh"
  "Launcher program for the DSH dev container.
Resolved on `exec-path'; set to an absolute path to override."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-dsh-wait-seconds 120
  "Seconds before the still-starting notice for a DSH container.
The first run on a machine initializes the dsh profile (pnpm) and
can take minutes; later starts answer in seconds."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-enable-dsh-acp t
  "Load desktop-dsh-acp: DSH / Claude / Codex ACP agents (agent-shell).
Needs `agent-shell' (installed from MELPA) and the `run-dsh' /
`run-claude' / `run-codex' launchers with `--acp' support
\(sem-dev-container).  A missing launcher only fails its own harness.
The `C-c a d' menu asks which harness to use.  The old dsh-emacs
web integration stays available through `M-x my-dsh-open'."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-dsh-acp-command '("run-dsh" "--acp")
  "Command that starts the DSH ACP server over stdio.
The first element is resolved on `exec-path'; the rest are its
arguments.  run-dsh owns the container, project directory and
environment; do not add a port or token here."
  :type '(repeat string)
  :group 'my-desktop)

(defcustom my-desktop-dsh-acp-default-config-options nil
  "Default ACP config options for new DSH ACP sessions.
An alist of (OPTION . VALUE), for example model or
reasoning_effort.  Passed to agent-shell as the agent config's
default options.

The DSH `model' option expects the opaque provider/model pair from
its model list, as a JSON array string, for example
\"[\\\"deepseek-official\\\",\\\"deepseek-flash\\\"]\"."
  :type '(alist :key-type string :value-type string)
  :group 'my-desktop)

(defcustom my-desktop-claude-acp-command '("run-claude" "--acp")
  "Command that starts the Claude Code ACP server over stdio.
The first element is resolved on `exec-path'; the rest are its
arguments.  run-claude owns the container, project directory,
credentials and environment."
  :type '(repeat string)
  :group 'my-desktop)

(defcustom my-desktop-claude-acp-default-config-options nil
  "Default ACP config options for new Claude ACP sessions.
An alist of (OPTION . VALUE), passed to agent-shell as the agent
config's default options, like
`my-desktop-dsh-acp-default-config-options'."
  :type '(alist :key-type string :value-type string)
  :group 'my-desktop)

(defcustom my-desktop-codex-acp-command '("run-codex" "--acp")
  "Command that starts the Codex ACP server (codex-acp) over stdio.
The first element is resolved on `exec-path'; the rest are its
arguments.  run-codex owns the container, project directory,
credentials (the ChatGPT login in ~/.codex/auth.json) and
environment."
  :type '(repeat string)
  :group 'my-desktop)

(defcustom my-desktop-codex-acp-default-config-options nil
  "Default ACP config options for new Codex ACP sessions.
An alist of (OPTION . VALUE) with the option ids Codex advertises,
for example ((\"reasoning_effort\" . \"high\")), passed to agent-shell
like `my-desktop-dsh-acp-default-config-options'."
  :type '(alist :key-type string :value-type string)
  :group 'my-desktop)

(defcustom my-desktop-claude-work-acp-command '("claude-agent-acp")
  "Command that starts the host Claude Code ACP server over stdio.
The `Claude (work)' harness: no container, the command runs on the
host in the project directory with the host's Claude login (by
default ~/.claude, i.e. the subscription `claude /login' set up on the
host), so MCP servers and tools configured there are available.  The
first element is resolved on `exec-path'."
  :type '(repeat string)
  :group 'my-desktop)

(defcustom my-desktop-claude-work-acp-environment nil
  "Extra environment of the host `Claude (work)' ACP server.
A list of \"NAME=VALUE\" strings put before the inherited Emacs
environment, for example (\"CLAUDE_CONFIG_DIR=/home/me/.claude-work\")
to pick a non-default login.  ANTHROPIC_API_KEY is always emptied, so
the subscription login is used."
  :type '(repeat string)
  :group 'my-desktop)

(defcustom my-desktop-claude-work-acp-default-config-options nil
  "Default ACP config options for new `Claude (work)' sessions.
An alist of (OPTION . VALUE), passed to agent-shell like
`my-desktop-claude-acp-default-config-options'."
  :type '(alist :key-type string :value-type string)
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 9c'. Work items (desktop-work): branches, PRs and their ACP sessions
;; ------------------------------------------------------------------

(defcustom my-desktop-enable-work t
  "Load desktop-work: work items (a branch, its PR and its agent
sessions) in one Org file, with a dashboard; C-c a d w."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-work-file (locate-user-emacs-file "work.org")
  "The Org file of all work items, one heading per project branch.
Not under `my-desktop-org-dir' by default: the rclone pull treats the
remote as ground truth and would drop a local-only file."
  :type 'file
  :group 'my-desktop)

(defcustom my-desktop-work-states
  '("WIP(w)" "REVIEW(r)" "CHANGES(c)" "WAIT(p)" "|" "MERGED(m)"
    "DROPPED(d)")
  "TODO keywords of work items, in `org-todo-keywords' sequence form.
Written as the #+TODO line of a new `my-desktop-work-file'; a new
item gets the first state.  Done states (after \"|\") are hidden in
the dashboard until toggled."
  :type '(repeat string)
  :group 'my-desktop)

(defcustom my-desktop-work-base-branches '("main" "master" "develop")
  "Branches that are no work of their own.
A new work item on one of them offers to create a branch first."
  :type '(repeat string)
  :group 'my-desktop)

(defcustom my-desktop-work-fetch-pr t
  "Look up the branch's pull request with `gh' when creating an item.
Needs the GitHub CLI; without it (or a PR) the :PR: field stays empty."
  :type 'boolean
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 9d. Multi-agent runs (desktop-mas) and podman helpers
;; ------------------------------------------------------------------

(defcustom my-desktop-enable-mas t
  "Load desktop-mas: multi-agent flows (C-c a m) over the ACP agents.
Needs desktop-dsh-acp (agent-shell + the run-dsh / run-claude /
run-codex launchers with --role/--outbox/--timeout support) and podman."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-mas-max-iterations 20
  "Safeguard: the most review rounds one multi-agent run may take.
One iteration is one critique (review or roast) of the work; the
run stops with status `limit' when the next round would exceed it."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-mas-stall-rounds 2
  "Stop a run as `stalled' after this many unchanged critiques.
A critique is unchanged when its open findings (id and title) equal
the previous critique's.  Set to nil to disable the check."
  :type '(choice (const :tag "Off" nil) integer)
  :group 'my-desktop)

(defcustom my-desktop-mas-fresh-sessions t
  "Start every implementer fix round in a new agent session.
A fix round of the openspec flow then begins with no memory of the
earlier rounds: the new agent (in a new container) reads the change,
the review and the uncommitted work from the project and the run
folder.  When nil, the implementer keeps one session for the run."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-mas-no-progress-limit 2
  "Implementer turns in a row without progress before a run pauses.
A turn makes no progress when it checks no new task in tasks.md,
changes no code and reports no blocking finding.  Such a turn skips
the review: the step is retried in a fresh session until this many
turns in a row made no progress, then the run pauses.  Set to nil to
disable the check."
  :type '(choice (const :tag "Off" nil) integer)
  :group 'my-desktop)

(defcustom my-desktop-mas-run-timeout (* 6 60 60)
  "Seconds a multi-agent container may live (podman --timeout).
A backstop: even containers left behind by an Emacs crash are
killed by podman after this time."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-mas-turn-idle-timeout (* 15 60)
  "Seconds an agent may work on one step before you get a notice.
Nothing is killed; the notice repeats every this many seconds."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-mas-gates '(after-plan)
  "Points where a multi-agent run waits for `my-mas-continue'.
Known gates: `after-plan' (openspec: after the specs are drafted)
and `before-archive' (openspec: before the change is archived)."
  :type '(set (const after-plan) (const before-archive))
  :group 'my-desktop)

(defcustom my-desktop-mas-roles
  '((openspec (lead . claude) (impl . dsh))
    (architecture (architect . claude) (critic . dsh))
    (pair (implementer . dsh) (reviewer . claude)))
  "Harness playing each role of each multi-agent flow.
An alist (FLOW (ROLE . HARNESS) ...); HARNESS is `claude', `codex'
or `dsh'."
  :type '(alist :key-type symbol
                :value-type (alist :key-type symbol :value-type symbol))
  :group 'my-desktop)

(defcustom my-desktop-mas-prompts-dir
  (expand-file-name "mas-prompts" user-emacs-directory)
  "Directory of the multi-agent prompt templates (<flow>/<step>.md)."
  :type 'directory
  :group 'my-desktop)

(defcustom my-desktop-mas-run-dir-time-format "%Y-%m-%d-%H-%M-%S"
  "`format-time-string' format of a run folder name.
A run's folder is <project>/.mas/<time>-<flow>/."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-mas-pair-rounds '((plan . 10) (code . 10))
  "Review rounds of the implementer + reviewer flow (C-c a m i), per phase.
`plan': reviews of the plan; `code': reviews of the code.  A phase
stops with status `limit' when the next round would exceed its value.
The C-c a m i menu starts from these values."
  :type '(alist :key-type symbol :value-type integer)
  :group 'my-desktop)

(defcustom my-desktop-mas-pair-reviewer-mount "overlay"
  "Project mount of the reviewer in the implementer + reviewer flow.
\"overlay\": the reviewer may build and run tests, but its writes never
reach the project; \"ro\": read-only.  The C-c a m i menu starts from
this value."
  :type '(choice (const "overlay") (const "ro"))
  :group 'my-desktop)

(defcustom my-desktop-mas-pair-models nil
  "Model per role of the implementer + reviewer flow, as (ROLE . MODEL).
ROLE is `implementer' or `reviewer'; MODEL is the ACP `model' option
value of the role's harness.  A missing role uses the harness default
\(`my-desktop-dsh-acp-default-config-options' and friends).  The
C-c a m i menu starts from these values."
  :type '(alist :key-type symbol :value-type string)
  :group 'my-desktop)

(defcustom my-desktop-mas-model-choices nil
  "Model suggestions per harness for the C-c a m i menu.
An alist (HARNESS MODEL ...); HARNESS is `claude', `codex' or `dsh',
MODEL an ACP `model' option value.  The menu also offers the
harness's default model and accepts any other value; an agent that
does not offer the model reports it and keeps its own."
  :type '(alist :key-type symbol :value-type (repeat string))
  :group 'my-desktop)

(defcustom my-desktop-mas-stop-agents-on-finish t
  "Stop the agents (and their containers) when a run finishes.
When nil, finished runs keep their agent buffers until
`my-mas-abort' (C-c a m k); the transcripts are kept either way."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-enable-podman t
  "Load desktop-podman: the C-c p podman helpers."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-podman-command "podman"
  "Podman executable used by desktop-podman and desktop-mas."
  :type 'string
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; Roguelike copilot (NetHack etc.)
;; ------------------------------------------------------------------

(defcustom my-desktop-enable-roguelike t
  "Load the roguelike copilot (ghostel game + gptel advisor)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-roguelike-games
  '(("NetHack" . (:command "nethack")))
  "Games the roguelike copilot can launch.
Each entry is (NAME . PLIST):
  :command shell command typed into the terminal to start the game
  :dir      optional working directory for the terminal
  :profile  optional copilot profile key (defaults to lowercased
            NAME; profiles are defined in desktop-roguelike.el)

Examples:
  ((\"NetHack\" . (:command \"nethack\"))
   (\"Angband\" . (:command \"angband\" :dir \"~/angband\")))"
  :type '(alist :key-type string :value-type plist)
  :group 'my-desktop)

(defcustom my-desktop-roguelike-default-game nil
  "Default game name for `my-roguelike-start' (nil = prompt)."
  :type '(choice string (const nil))
  :group 'my-desktop)

(defcustom my-desktop-roguelike-log-dir
  (expand-file-name "roguelike" user-emacs-directory)
  "Directory holding roguelike copilot session data (message log,
compaction chunks, state card, stories).  Git-ignored state."
  :type 'directory
  :group 'my-desktop)

(defcustom my-desktop-roguelike-log-chunk-size 100
  "Compact the message log every this many new lines."
  :type 'natnum
  :group 'my-desktop)

(defcustom my-desktop-roguelike-recent-lines 100
  "Raw log lines injected as recent context into advisor questions."
  :type 'natnum
  :group 'my-desktop)

(defcustom my-desktop-roguelike-summary-count 4
  "How many recent compaction summaries to inject into context."
  :type 'natnum
  :group 'my-desktop)

(defcustom my-desktop-roguelike-model nil
  "gptel model (a symbol) used for advisor and compaction
requests.  Nil = the default model of the desktop AI backend."
  :type '(choice symbol (const nil))
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 10. Home tab widgets
;; ------------------------------------------------------------------

(defcustom my-desktop-home-actions
  '(("Terminal" . my-term-new)
    ("AI chat" . my-ai-chat)
    ("Music" . my-media-music-library)
    ("Manga" . my-reader-open-manga)
    ("Elfeed" . my-rss-open)
    ("Torrents" . my-torrent-open))
  "Action buttons on the Home tab: (LABEL . COMMAND).
Commands of disabled modules are skipped automatically."
  :type '(repeat (cons string symbol))
  :group 'my-desktop)

(defcustom my-desktop-home-folders nil
  "Folder shortcuts on the Home tab: (LABEL . DIRECTORY).
Each opens Dired.  Example:
  ((\"Org\" . \"~/Org\") (\"Downloads\" . \"~/Downloads\"))"
  :type '(repeat (cons string string))
  :group 'my-desktop)

(defcustom my-desktop-home-recents 8
  "Number of recent files on the Home tab."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-home-bookmarks 5
  "Number of bookmarks on the Home tab."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-home-projects 5
  "Number of projects on the Home tab."
  :type 'integer
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 11. Extra keybindings (merged over machinery defaults)
;; ------------------------------------------------------------------

(defcustom my-desktop-keybindings nil
  "Extra keybindings applied on top of machinery defaults.
Structure: list of (CONTEXT . ((KEY-STRING . COMMAND) ...)).
CONTEXT is `global', `dired', `ghostel', `project', `social', `ai',
`lexicon', `roguelike', `kitsu', `org', or `pomodoro'.
COMMAND must be an existing command; missing commands are reported
as warnings but never break startup.

Example:
  ((global (\"C-c z\" . my-sidebar-toggle))
    (dired  (\"C-c e\" . my-reader-open-manga)))"
  :type '(repeat cons)
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 12. Config/data editing (desktop-edit) and lexicon
;; ------------------------------------------------------------------

(defcustom my-desktop-json-indent-level 2
  "Indent width for JSON/JS/TS buffers.
Sets `js-indent-level', `json-ts-mode-indent-offset' and
`typescript-ts-mode-indent-offset'; apheleia's prettier invocation
reads the same variables, as in the IDE."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-csv-align-width 40
  "Alignment width passed to `csv-align-max-width' in CSV/TSV buffers."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-csv-align-size-limit (* 10 1024 1024)
  "Auto-align (csv-align-mode) only CSV/TSV buffers smaller than this."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-rainbow-csv-size-limit (* 10 1024 1024)
  "Enable rainbow-csv only in CSV/TSV buffers smaller than this."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-lexicon-dir "~/github/Lexicon/emacs"
  "Directory of the local lexicon-org checkout (the folder that
contains lexicon-org.el).  When it does not exist, the lexicon
module is skipped with a warning.  Set nil to disable explicitly."
  :type '(choice directory (const nil))
  :group 'my-desktop)

(defcustom my-desktop-lexicon-inference "bundled"
  "Value exported as the LEXICON_INFERENCE environment variable
for lexicon-cli.  \"bundled\" forces the local llama.cpp backend;
nil keeps the tool default."
  :type '(choice string (const nil))
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 13. Kitsu tracker (kitsu.app)
;; ------------------------------------------------------------------

(defcustom my-desktop-kitsu-api-base "https://kitsu.io/api"
  "Base URL of the Kitsu API (kitsu.io serves the kitsu.app API)."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-kitsu-auth-file
  (expand-file-name ".kitsuauth" user-emacs-directory)
  "File with kitsu.app credentials, two lines: \"user: ...\" and
\"password: ...\".  It MUST stay git-ignored: the module refuses to
run when git tracks the file and warns when it is not ignored."
  :type 'file
  :group 'my-desktop)

(defcustom my-desktop-kitsu-org-file
  (expand-file-name "kitsu.org" my-desktop-org-dir)
  "Org file of the Kitsu dashboard (one dynamic block per section)."
  :type 'file
  :group 'my-desktop)

(defcustom my-desktop-kitsu-search-file
  (expand-file-name "kitsu-search.org" my-desktop-org-dir)
  "Org file with saved Kitsu searches (kitsu-search dynamic blocks)."
  :type 'file
  :group 'my-desktop)

(defcustom my-desktop-kitsu-trending-file
  (expand-file-name "kitsu-trending.org" my-desktop-org-dir)
  "Org file for Kitsu trending charts (kitsu-trending dynamic block)."
  :type 'file
  :group 'my-desktop)

(defcustom my-desktop-kitsu-dashboard-sections
  '((manga . current) (manga . planned) (manga . completed))
  "Dashboard sections as (KIND . STATUS) pairs in display order.
KIND is manga or anime; STATUS is a Kitsu library status:
current, planned, completed, on_hold, dropped."
  :type '(repeat cons)
  :group 'my-desktop)

(defcustom my-desktop-kitsu-trending-size 50
  "Entry count of the all-time trending chart.
The API pages 20 items at a time, so 50 means 3 requests."
  :type 'integer
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; 14. Pomodoro (pomm.el)
;; ------------------------------------------------------------------

(defcustom my-desktop-pomodoro-work-minutes 25
  "Work period length, minutes."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-pomodoro-short-break-minutes 5
  "Short break length, minutes."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-pomodoro-long-break-minutes 25
  "Long break length, minutes."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-pomodoro-periods-per-round 4
  "Work periods before a long break."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-pomodoro-notifications t
  "Send GNOME notifications (D-Bus) on pomodoro period changes."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-pomodoro-org-clock t
  "Sync org-clock with the pomodoro timer: `org-clock-in-last' when
a work period starts, `org-clock-out' on breaks and stops."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-pomodoro-sound t
  "Play the pomm bell on period switches.  Needs a .wav player
(aplay or afplay); silently stays off when none is found."
  :type 'boolean
  :group 'my-desktop)

;; ------------------------------------------------------------------
;; Databricks workbench (dbx-el, C-c d)
;; ------------------------------------------------------------------

(defcustom my-desktop-enable-dbx nil
  "Load desktop-dbx: the dbx-el Databricks workbench under C-c d.
Installs dbx-el from GitHub (package-vc) on first start.  Needs the
`databricks' CLI (>= 1.25); uv for the Python REPL; Graphviz `dot'
for graphical graphs (optional)."
  :type 'boolean
  :group 'my-desktop)

(defcustom my-desktop-dbx-url "https://github.com/SemyonSinchenko/dbx-el"
  "Git URL dbx-el is installed from."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-dbx-contexts nil
  "Databricks contexts, copied to `dbx-contexts' when non-nil.
A list of plists, e.g.
  ((:name \"dev\" :profile \"dev\" :warehouse \"1a2b...\"))
nil leaves dbx-el to use the profiles in ~/.databrickscfg directly.
Workspace ids belong in desktop-config-local.el."
  :type '(repeat plist)
  :group 'my-desktop)

(defcustom my-desktop-dbx-favorites-file-name ".dbx-el.org"
  "Per-project Org file of favorite Databricks jobs (C-c d f).
Looked up upwards from `default-directory'; created at the project
root on the first star.  No file means no favorites."
  :type 'string
  :group 'my-desktop)

(defcustom my-desktop-dbx-favorites-runs 10
  "Latest runs shown per favorite job (1..25)."
  :type 'integer
  :group 'my-desktop)

(defcustom my-desktop-dbx-favorites-refresh 20
  "Seconds between favorites dashboard refreshes while a run is active.
Each refresh is one CLI call per favorite; when nothing runs the
dashboard uses `dbx-page-refresh-idle' (60 s)."
  :type 'number
  :group 'my-desktop)

(defcustom my-desktop-dbx-mode-line t
  "Show the current dbx context in the mode line (`dbx-mode-line-mode')."
  :type 'boolean
  :group 'my-desktop)

(provide 'desktop-config-defs)
;;; desktop-config-defs.el ends here
