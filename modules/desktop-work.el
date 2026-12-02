;;; desktop-work.el --- Work items: branches, PRs and their ACP sessions -*- lexical-binding: t; -*-

;;; Commentary:
;; One Org file (`my-desktop-work-file') keeps every piece of work in
;; flight, one top-level heading per project branch:
;;
;;   * CHANGES lbug query                                 :emacs_d:
;;   :PROPERTIES:
;;   :ID:       7c1e...
;;   :PROJECT:  ~/.emacs.d/
;;   :BRANCH:   feature/lbug-query
;;   :PR:       https://github.com/.../pull/42
;;   :CREATED:  [2026-12-02 Wed 10:15]
;;   :END:
;;   A free note: what this is, what it waits for.
;;   ** Sessions
;;   - [2026-12-02 Wed 10:16] [[acp:claude:bd5f...][Claude: Add roam_query ...]]
;;
;; The state is the TODO keyword (`my-desktop-work-states'); the note
;; and the state are yours, the rest is filled in:
;;
;; - `my-work-new' (C-c a d w n) reads the branch of the current
;;   project (offering a new one on a base branch) and opens an Org
;;   capture with the heading, properties and PR (`gh') filled in;
;;   C-c C-c files it and starts an agent session for it, C-c C-k
;;   drops both.  When the branch already has an item, it offers a new
;;   session for that item instead.
;; - Every ACP shell of the C-c a d commands is filed once its session
;;   exists: under the item it was started for, else under the item of
;;   the project's current branch.  A session already listed anywhere
;;   (a resume) is left where it is.  The link label becomes the first
;;   prompt after the first turn.
;; - `my-work-attach' (C-c a d w a) files an existing session by hand.
;; - `acp:HARNESS:ID' links resume their session in the item's project.
;;
;; `my-work-list' (C-c a d w w) is the dashboard: state, project,
;; branch, sessions (with the live sign of a running shell), last
;; activity, PR and note.  RET resumes the latest session in the
;; project's workspace; when the project is on another branch it offers
;; `git switch' first (a dirty tree only gets a warning).

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'org)
(require 'org-id)
(require 'tabulated-list)
(require 'transient)
(require 'desktop-config-defs)
(require 'desktop-dsh-acp)

(declare-function agent-shell-buffers "agent-shell" ())
(declare-function agent-shell-session-id "agent-shell" t)
(declare-function agent-shell-subscribe-to "agent-shell" t)
(declare-function my-agents--status "desktop-agents" (buffer))
(declare-function my-project-open "desktop-project" (&optional root))
(declare-function magit-status-setup-buffer "magit-status" (&optional directory))

(defvar org-capture-templates)
(defvar org-note-abort)
(defvar agent-shell--transcript-file)

(defvar-local my-work-id nil
  "ID of the work item this agent-shell buffer belongs to, or nil.")

(defvar-local my-work--needs-title nil
  "Non-nil while this shell's session link still has no title.")

;; ------------------------------------------------------------------
;; Git
;; ------------------------------------------------------------------

(defun my-work--git (root &rest args)
  "Run git ARGS in ROOT; return its trimmed output, or nil on failure."
  (let ((default-directory root))
    (with-temp-buffer
      (when (eq 0 (apply #'process-file "git" nil '(t nil) nil args))
        (string-trim (buffer-string))))))

(defun my-work--branch (root)
  "Return the current branch of ROOT, or nil when detached or no repo."
  (let ((branch (my-work--git root "rev-parse" "--abbrev-ref" "HEAD")))
    (unless (member branch '(nil "" "HEAD"))
      branch)))

(defun my-work--dirty-p (root)
  "Return non-nil when ROOT has uncommitted changes to tracked files."
  (not (string-empty-p
        (or (my-work--git root "status" "--porcelain" "--untracked-files=no")
            ""))))

(defun my-work--pr-url (root branch)
  "Return the URL of BRANCH's pull request in ROOT, or nil.
Only with `my-desktop-work-fetch-pr' and the GitHub CLI."
  (when (and my-desktop-work-fetch-pr (executable-find "gh"))
    (let ((default-directory root))
      (with-temp-buffer
        (when (eq 0 (process-file "gh" nil '(t nil) nil "pr" "view" branch
                                  "--json" "url" "--jq" ".url"))
          (let ((url (string-trim (buffer-string))))
            (unless (string-empty-p url) url)))))))

;; ------------------------------------------------------------------
;; Names
;; ------------------------------------------------------------------

(defun my-work--root (dir)
  "Return DIR as an absolute directory name."
  (file-name-as-directory (expand-file-name dir)))

(defun my-work--same-root-p (a b)
  "Return non-nil when directories A and B are the same."
  (and a b
       (string= (directory-file-name (file-truename (my-work--root a)))
                (directory-file-name (file-truename (my-work--root b))))))

(defun my-work--title-from-branch (branch)
  "Return a heading for BRANCH: its last segment, words spaced.
\"feature/lbug-query\" gives \"lbug query\"."
  (let* ((leaf (car (last (split-string branch "/" t))))
         (words (string-trim
                 (replace-regexp-in-string "[-_.]+" " " (or leaf "")))))
    (if (string-empty-p words) branch words)))

(defun my-work--tag (root)
  "Return an Org tag for project ROOT: its directory name."
  (let ((name (file-name-nondirectory (directory-file-name root))))
    (replace-regexp-in-string "[^[:alnum:]_@#%]" "_"
                              (if (string-empty-p name) "project" name))))

(defun my-work--first-state ()
  "Return the first state keyword of `my-desktop-work-states'."
  (replace-regexp-in-string "(.*\\'" "" (car my-desktop-work-states)))

(defun my-work--nonempty (string)
  "Return STRING trimmed, or nil when it is nil or blank."
  (when string
    (let ((trimmed (string-trim string)))
      (unless (string-empty-p trimmed) trimmed))))

(defun my-work--harness (name)
  "Return the harness symbol of link NAME, or nil when unknown."
  (let ((harness (intern-soft name)))
    (and harness (assq harness my-dsh-acp--harnesses) harness)))

;; ------------------------------------------------------------------
;; The work file
;; ------------------------------------------------------------------

(defun my-work--file ()
  "Return the absolute name of the work file."
  (expand-file-name my-desktop-work-file))

(defun my-work--ensure-file ()
  "Create the work file with its #+TODO header when missing; return it."
  (let ((file (my-work--file)))
    (unless (file-exists-p file)
      (make-directory (file-name-directory file) t)
      (with-temp-file file
        (insert "#+TITLE: Work\n"
                "#+TODO: " (string-join my-desktop-work-states " ") "\n"
                "#+STARTUP: overview\n")))
    file))

(defun my-work--buffer ()
  "Return the buffer visiting the work file."
  (find-file-noselect (my-work--ensure-file)))

(defmacro my-work--with-file (&rest body)
  "Run BODY in the widened work file buffer.
A buffer that had no unsaved changes is saved after BODY changed it;
one with the user's unsaved edits is left for them to save."
  (declare (indent 0) (debug t))
  `(with-current-buffer (my-work--buffer)
     (let ((was-modified (buffer-modified-p)))
       (prog1 (save-excursion
                (save-restriction
                  (widen)
                  ,@body))
         (when (and (not was-modified) (buffer-modified-p))
           (let ((save-silently t))
             (save-buffer)))))))

(defconst my-work--link-regexp
  "\\[\\[acp:\\([^]:]+\\):\\([^]]+\\)\\]\\(?:\\[\\([^]]*\\)\\]\\)?\\]"
  "An `acp:HARNESS:ID' link: group 1 harness, 2 id, 3 label.")

(defun my-work--note ()
  "Return the first body line of the item at point, or nil."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (outline-next-heading) (point)))
          note)
      (org-end-of-meta-data t)
      (while (and (not note) (< (point) end) (not (eobp)))
        (let ((line (string-trim (buffer-substring-no-properties
                                  (line-beginning-position)
                                  (line-end-position)))))
          (if (string-empty-p line)
              (forward-line 1)
            (setq note line))))
      note)))

(defun my-work--sessions-at-point ()
  "Return the session links of the item at point, oldest first.
Each is a plist with :harness, :id and :label."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (org-end-of-subtree t t) (point)))
          sessions)
      (while (re-search-forward my-work--link-regexp end t)
        (when-let* ((harness (my-work--harness (match-string-no-properties 1))))
          (push (list :harness harness
                      :id (match-string-no-properties 2)
                      :label (match-string-no-properties 3))
                sessions)))
      (nreverse sessions))))

(defun my-work--item-at-point ()
  "Return the work item whose heading is at point, or nil.
An item needs :PROJECT: and :BRANCH:; one without an :ID: gets one."
  (let ((project (my-work--nonempty (org-entry-get nil "PROJECT")))
        (branch (my-work--nonempty (org-entry-get nil "BRANCH"))))
    (when (and project branch)
      (list :id (or (my-work--nonempty (org-entry-get nil "ID"))
                    (let ((id (org-id-new)))
                      (org-entry-put nil "ID" id)
                      id))
            :heading (org-get-heading t t t t)
            :state (org-get-todo-state)
            :done (org-entry-is-done-p)
            :project (my-work--root project)
            :branch branch
            :pr (my-work--nonempty (org-entry-get nil "PR"))
            :note (my-work--note)
            :sessions (my-work--sessions-at-point)))))

(defun my-work--items ()
  "Return the work items of the work file, in file order."
  (my-work--with-file
    (delq nil (org-map-entries #'my-work--item-at-point "LEVEL=1"))))

(defun my-work--item-by-id (id)
  "Return the work item with ID, or nil."
  (seq-find (lambda (item) (equal (plist-get item :id) id)) (my-work--items)))

(defun my-work--item-for (root branch &optional items)
  "Return the work item of BRANCH in project ROOT, or nil.
Search ITEMS, by default all of them."
  (seq-find (lambda (item)
              (and (equal (plist-get item :branch) branch)
                   (my-work--same-root-p (plist-get item :project) root)))
            (or items (my-work--items))))

(defun my-work--session-owner (session-id &optional items)
  "Return the work item listing SESSION-ID, or nil.
Search ITEMS, by default all of them."
  (seq-find (lambda (item)
              (seq-some (lambda (session)
                          (equal (plist-get session :id) session-id))
                        (plist-get item :sessions)))
            (or items (my-work--items))))

(defun my-work--goto-item (id)
  "Move point to the heading of item ID in the work file buffer."
  (goto-char (or (org-find-property "ID" id)
                 (user-error "Work: item %s is gone from %s"
                             id (my-work--file)))))

(defun my-work--clean-label (label)
  "Return LABEL usable as an Org link description."
  (string-trim (replace-regexp-in-string
                "\\]" ")" (replace-regexp-in-string "\\[" "(" label))))

(defun my-work--session-line (harness session-id label)
  "Return the Sessions list line of SESSION-ID of HARNESS."
  (format "- %s [[acp:%s:%s][%s]]"
          (format-time-string (org-time-stamp-format t t))
          harness session-id (my-work--clean-label label)))

(defun my-work--insert-session-line (line)
  "Append LINE to the Sessions list of the item at point.
The \"** Sessions\" heading is created on the first session."
  (org-back-to-heading t)
  (let ((end (save-excursion (org-end-of-subtree t t) (point))))
    (if (re-search-forward "^\\*\\* Sessions[ \t]*$" end t)
        (org-end-of-subtree t t)
      (goto-char end)
      (skip-chars-backward " \t\n")
      (end-of-line)
      (insert "\n** Sessions"))
    (skip-chars-backward " \t\n")
    (end-of-line)
    (insert "\n" line)))

(defun my-work--add-session (item-id harness session-id label)
  "File SESSION-ID of HARNESS under item ITEM-ID with LABEL.
Return non-nil when added, nil when the item already lists it."
  (my-work--with-file
    (my-work--goto-item item-id)
    (unless (seq-some (lambda (session)
                        (equal (plist-get session :id) session-id))
                      (my-work--sessions-at-point))
      (my-work--insert-session-line
       (my-work--session-line harness session-id label))
      t)))

(defun my-work--set-session-label (session-id label)
  "Replace the link label of SESSION-ID with LABEL."
  (my-work--with-file
    (goto-char (point-min))
    (when (re-search-forward
           (format "\\[\\[acp:[^]:]+:%s\\]\\[\\([^]]*\\)\\]\\]"
                   (regexp-quote session-id))
           nil t)
      (replace-match (my-work--clean-label label) t t nil 1))))

(defun my-work--placeholder-label (harness)
  "Return the label of a HARNESS session before its first prompt."
  (format "%s: …" (my-dsh-acp--harness-name harness)))

(defun my-work--session-label (harness title)
  "Return the link label of a HARNESS session titled TITLE."
  (format "%s: %s" (my-dsh-acp--harness-name harness) title))

;; ------------------------------------------------------------------
;; Filing shells
;; ------------------------------------------------------------------

(defun my-work--file-shell (buffer harness session-id)
  "File SESSION-ID of HARNESS, running in shell BUFFER, under an item.
A session listed by an item stays there; otherwise it goes to the
shell's `my-work-id' item, else to the item of the project's
current branch.  Return the item, or nil."
  (let* ((items (my-work--items))
         (owner (my-work--session-owner session-id items)))
    (with-current-buffer buffer
      (if owner
          (progn
            (setq my-work-id (plist-get owner :id))
            owner)
        (let* ((root (my-work--root default-directory))
               (item (if my-work-id
                         (seq-find (lambda (item)
                                     (equal (plist-get item :id) my-work-id))
                                   items)
                       (when-let* ((branch (my-work--branch root)))
                         (my-work--item-for root branch items)))))
          (cond
           (item
            (my-work--add-session (plist-get item :id) harness session-id
                                  (my-work--placeholder-label harness))
            (setq my-work-id (plist-get item :id)
                  my-work--needs-title t)
            (message "Work: session filed under \"%s\""
                     (plist-get item :heading))
            item)
           ((seq-some (lambda (item)
                        (my-work--same-root-p (plist-get item :project) root))
                      items)
            (message "Work: this session is in no work item; \
C-c a d w a files it")
            nil)))))))

(defun my-work--on-session (buffer)
  "File the session of shell BUFFER, once it exists."
  (when (buffer-live-p buffer)
    (condition-case err
        (let ((harness (my-dsh-acp--buffer-harness buffer))
              (session-id (agent-shell-session-id :shell-buffer buffer)))
          (when (and harness session-id
                     (not (buffer-local-value 'my-dsh-acp-owner buffer)))
            (my-work--file-shell buffer harness session-id)))
      (error (message "Work: could not file the session: %s"
                      (error-message-string err))))))

(defun my-work--on-turn (buffer)
  "Give BUFFER's session link its title after the first turn."
  (when (and (buffer-live-p buffer)
             (buffer-local-value 'my-work--needs-title buffer))
    (condition-case err
        (with-current-buffer buffer
          (when-let* ((file (bound-and-true-p agent-shell--transcript-file))
                      ((file-exists-p file))
                      (session (my-dsh-acp--parse-transcript-file file))
                      (title (plist-get session :title))
                      ((not (equal title "(no message)"))))
            (setq my-work--needs-title nil)
            (my-work--set-session-label
             (plist-get session :id)
             (my-work--session-label (plist-get session :harness) title))))
      (error (message "Work: could not title the session: %s"
                      (error-message-string err))))))

(defun my-work--watch-shell ()
  "Watch the new agent-shell in the current buffer, for `agent-shell-mode-hook'."
  (let ((buffer (current-buffer)))
    (agent-shell-subscribe-to
     :shell-buffer buffer :event 'init-finished
     :on-event (lambda (_event) (my-work--on-session buffer)))
    (agent-shell-subscribe-to
     :shell-buffer buffer :event 'turn-complete
     :on-event (lambda (_event) (my-work--on-turn buffer)))))

(add-hook 'agent-shell-mode-hook #'my-work--watch-shell)

;; ------------------------------------------------------------------
;; Entering a work item: workspace, branch, session
;; ------------------------------------------------------------------

(defun my-work--enter (item)
  "Switch to ITEM's project workspace with ITEM's branch checked out.
Another branch is switched only on confirmation and with a clean
tree; with uncommitted changes, ask whether to go on anyway."
  (let ((root (plist-get item :project))
        (branch (plist-get item :branch)))
    (unless (file-directory-p root)
      (user-error "Work: project directory does not exist: %s" root))
    (when (and (fboundp 'my-project-open) (bound-and-true-p persp-mode))
      (my-project-open root))
    (let ((current (my-work--branch root)))
      (unless (equal current branch)
        (if (my-work--dirty-p root)
            (unless (yes-or-no-p
                     (format "%s is on %s with uncommitted changes, not on \
%s; go on anyway? "
                             (abbreviate-file-name root)
                             (or current "a detached HEAD") branch))
              (user-error "Work: cancelled"))
          (when (y-or-n-p (format "%s is on %s; switch to %s? "
                                  (abbreviate-file-name root)
                                  (or current "a detached HEAD") branch))
            (unless (my-work--git root "switch" branch)
              (user-error "Work: git switch %s failed in %s"
                          branch root))
            (message "Work: switched %s to %s"
                     (abbreviate-file-name root) branch)))))))

(defun my-work--free-shell (root harness &optional session-id)
  "Make room for a HARNESS session in ROOT (one shell per project).
A live shell of HARNESS in another session than SESSION-ID is killed
on confirmation; a refusal cancels."
  (when-let* ((shell (my-dsh-acp--project-shell root harness))
              ((not (and session-id
                         (equal (ignore-errors
                                  (agent-shell-session-id :shell-buffer shell))
                                session-id)))))
    (unless (yes-or-no-p (format "%s already runs another session here; \
replace it? "
                                 (my-dsh-acp--harness-name harness)))
      (user-error "Work: kept the running %s agent"
                  (my-dsh-acp--harness-name harness)))
    (kill-buffer shell)
    (when (buffer-live-p shell)
      (user-error "Work: the %s agent is still running"
                  (my-dsh-acp--harness-name harness)))))

(defun my-work--start-session (item)
  "Start a new agent session for ITEM in its project."
  (my-work--enter item)
  (let* ((root (plist-get item :project))
         (harness (my-dsh-acp--read-harness "Agent for this work: ")))
    (my-work--free-shell root harness)
    (let ((buffer (my-dsh-acp--start root harness)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (setq my-work-id (plist-get item :id))))
      buffer)))

(defun my-work--resume (item session)
  "Resume SESSION (a plist with :harness and :id) of ITEM."
  (my-work--enter item)
  (let ((root (plist-get item :project))
        (harness (plist-get session :harness))
        (session-id (plist-get session :id)))
    (my-work--free-shell root harness session-id)
    (my-dsh-acp--resume root harness session-id)))

(defun my-work--read-session (item prompt)
  "Read one of ITEM's sessions with PROMPT, newest first."
  (let* ((sessions (reverse (plist-get item :sessions)))
         (choices (mapcar (lambda (session)
                            (cons (format "%s  %s"
                                          (or (plist-get session :label)
                                              (my-dsh-acp--harness-name
                                               (plist-get session :harness)))
                                          (plist-get session :id))
                                  session))
                          sessions))
         (completion-extra-properties '(:display-sort-function identity)))
    (unless sessions
      (user-error "Work: \"%s\" has no sessions yet"
                  (plist-get item :heading)))
    (cdr (assoc (completing-read prompt choices nil t) choices))))

;; ------------------------------------------------------------------
;; acp: links
;; ------------------------------------------------------------------

(defun my-work--follow-link (path _arg)
  "Resume the `acp:HARNESS:ID' session of PATH.
Inside a work item, in its project and branch; elsewhere, in the
current project."
  (unless (string-match "\\`\\([^:]+\\):\\(.+\\)\\'" path)
    (user-error "Work: bad acp link %s" path))
  (let* ((harness (or (my-work--harness (match-string 1 path))
                      (user-error "Work: unknown harness in %s" path)))
         (session (list :harness harness :id (match-string 2 path)))
         (project (my-work--nonempty (org-entry-get nil "PROJECT" t)))
         (branch (my-work--nonempty (org-entry-get nil "BRANCH" t))))
    (if (and project branch)
        (my-work--resume (list :project (my-work--root project)
                               :branch branch)
                         session)
      (my-dsh-acp--resume (my-dsh-acp--project-root) harness
                          (plist-get session :id)))))

(org-link-set-parameters "acp" :follow #'my-work--follow-link)

;; ------------------------------------------------------------------
;; New work: Org capture
;; ------------------------------------------------------------------

(defun my-work--escape (string)
  "Return STRING with org-capture's %-escapes disabled."
  (replace-regexp-in-string "%" "\\\\%" string t t))

(defun my-work--template (id root branch pr)
  "Return the capture template of a new item ID for BRANCH of ROOT."
  (my-work--escape
   (concat
    (format "* %s %s :%s:\n" (my-work--first-state)
            (my-work--title-from-branch branch) (my-work--tag root))
    ":PROPERTIES:\n"
    (format ":ID:       %s\n" id)
    (format ":PROJECT:  %s\n" (abbreviate-file-name root))
    (format ":BRANCH:   %s\n" branch)
    (format ":PR:       %s\n" (or pr ""))
    (format ":CREATED:  %s\n" (format-time-string
                               (org-time-stamp-format t t)))
    ":END:\n")))

(defun my-work--after-capture (id)
  "After the capture of item ID: unless aborted, start its session."
  (unless (bound-and-true-p org-note-abort)
    (with-current-buffer (my-work--buffer)
      (let ((save-silently t))
        (save-buffer)))
    (condition-case err
        (when-let* ((item (my-work--item-by-id id)))
          (my-work--start-session item))
      (user-error (message "%s" (error-message-string err))))))

(defun my-work--capture (root branch)
  "Capture a new work item for BRANCH of ROOT."
  (require 'org-capture)
  (my-work--ensure-file)
  (let* ((id (org-id-new))
         (org-capture-templates
          `(("w" "Work item" entry (file ,(my-work--file))
             ,(concat (my-work--template id root branch
                                         (my-work--pr-url root branch))
                      "%?")
             :empty-lines-before 1
             :after-finalize ,(lambda () (my-work--after-capture id))))))
    (org-capture nil "w")
    (message "Work: write a note; C-c C-c files it and starts a session, \
C-c C-k drops it")))

(defun my-work--read-branch (root)
  "Return the work branch of ROOT; on a base branch, offer a new one."
  (let ((branch (or (my-work--branch root)
                    (user-error "Work: %s is not on a branch"
                                (abbreviate-file-name root)))))
    (if (not (member branch my-desktop-work-base-branches))
        branch
      (let ((new (string-trim
                  (read-string (format "On %s; new branch (empty: stay on \
%s): "
                                       branch branch)))))
        (cond
         ((string-empty-p new) branch)
         ((my-work--git root "switch" "-c" new) new)
         (t (user-error "Work: git switch -c %s failed in %s" new root)))))))

;; ------------------------------------------------------------------
;; Commands
;; ------------------------------------------------------------------

;;;###autoload
(defun my-work-new ()
  "Start work on this project's branch: an item plus an agent session.
Without an item for the branch, open a prefilled capture (C-c C-c
files it and starts the session); with one, offer a new session for
it, or show it."
  (interactive)
  (let* ((root (my-dsh-acp--project-root))
         (_ (unless (my-work--git root "rev-parse" "--git-dir")
              (user-error "Work: %s is not a Git repository"
                          (abbreviate-file-name root))))
         (branch (my-work--read-branch root))
         (item (my-work--item-for root branch)))
    (cond
     ((null item) (my-work--capture root branch))
     ((y-or-n-p (format "\"%s\" exists; start a new agent session for it? "
                        (plist-get item :heading)))
      (my-work--start-session item))
     (t (my-work--visit item)))))

(defun my-work--item-label (item)
  "Return the completion label of ITEM."
  (format "%-9s %-14s %-28s %s"
          (or (plist-get item :state) "")
          (my-work--tag (plist-get item :project))
          (plist-get item :branch)
          (plist-get item :heading)))

(defun my-work--read-item (prompt)
  "Read a work item with PROMPT; open ones first."
  (let* ((items (my-work--items))
         (items (append (seq-remove (lambda (i) (plist-get i :done)) items)
                        (seq-filter (lambda (i) (plist-get i :done)) items)))
         (choices (mapcar (lambda (item) (cons (my-work--item-label item) item))
                          items))
         (completion-extra-properties '(:display-sort-function identity)))
    (unless items
      (user-error "Work: no work items yet; C-c a d w n starts one"))
    (cdr (assoc (completing-read prompt choices nil t) choices))))

(defun my-work--item-around-point ()
  "Return the work item at point in the work file buffer, or nil."
  (when (and (derived-mode-p 'org-mode)
             buffer-file-name
             (file-equal-p buffer-file-name (my-work--file))
             (not (org-before-first-heading-p)))
    (save-excursion
      (org-back-to-heading t)
      (while (org-up-heading-safe))
      (when-let* ((id (my-work--nonempty (org-entry-get nil "ID"))))
        (my-work--item-by-id id)))))

(defun my-work--context-item (prompt)
  "Return the item of the dashboard line or work file entry at point.
Elsewhere, read one with PROMPT."
  (or (and (derived-mode-p 'my-work-list-mode) (my-work--list-item))
      (my-work--item-around-point)
      (my-work--read-item prompt)))

(defun my-work--visit (item)
  "Show ITEM in the work file."
  (pop-to-buffer (my-work--buffer))
  (widen)
  (my-work--goto-item (plist-get item :id))
  (org-fold-show-context)
  (org-fold-show-entry)
  (org-fold-show-children))

;;;###autoload
(defun my-work-jump ()
  "Jump to a work item in the work file."
  (interactive)
  (my-work--visit (my-work--read-item "Work item: ")))

;;;###autoload
(defun my-work-open-file ()
  "Open the work file."
  (interactive)
  (pop-to-buffer (my-work--buffer)))

;;;###autoload
(defun my-work-attach ()
  "File an existing agent session of a work item's project under it.
The item is the one at point (dashboard or work file), else read.
Sessions already listed by an item are not offered."
  (interactive)
  (let* ((item (my-work--context-item "Attach a session to: "))
         (items (my-work--items))
         (root (plist-get item :project))
         (sessions (seq-remove
                    (lambda (session)
                      (my-work--session-owner (plist-get session :id) items))
                    (my-dsh-acp--sessions root)))
         (choices (mapcar (lambda (session)
                            (cons (my-dsh-acp--session-label session) session))
                          sessions))
         (completion-extra-properties '(:display-sort-function identity)))
    (unless sessions
      (user-error "Work: no unfiled sessions in %s"
                  (abbreviate-file-name root)))
    (let ((session (cdr (assoc (completing-read
                                (format "Session for \"%s\": "
                                        (plist-get item :heading))
                                choices nil t)
                               choices))))
      (my-work--add-session (plist-get item :id)
                            (plist-get session :harness)
                            (plist-get session :id)
                            (my-work--session-label
                             (plist-get session :harness)
                             (plist-get session :title)))
      (message "Work: filed %s under \"%s\""
               (plist-get session :id) (plist-get item :heading))
      (my-work--refresh-list))))

;; ------------------------------------------------------------------
;; Dashboard
;; ------------------------------------------------------------------

(defconst my-work--list-buffer "*Work*"
  "Name of the dashboard buffer.")

(defvar-local my-work--list-items nil
  "Items shown in the dashboard: alist of ID to item.")

(defvar-local my-work--list-activity nil
  "Hash table of item ID to the time of its latest session activity.")

(defvar my-work--show-done nil
  "Non-nil: the dashboard also lists items in a done state.")

(defvar my-work--project-filter nil
  "Project root the dashboard is limited to, or nil for all.")

(defun my-work--live-shells ()
  "Return an alist of session ID to live agent-shell buffer."
  (when (featurep 'agent-shell)
    (delq nil
          (mapcar (lambda (buffer)
                    (when-let* ((id (ignore-errors
                                      (agent-shell-session-id
                                       :shell-buffer buffer))))
                      (cons id buffer)))
                  (agent-shell-buffers)))))

(defun my-work--sign (buffer)
  "Return the status sign of live shell BUFFER."
  (if (fboundp 'my-agents--status)
      (or (alist-get (my-agents--status buffer) my-desktop-agents-signs) "●")
    "●"))

(defun my-work--session-times (items)
  "Return a hash table of session ID to last transcript change of ITEMS."
  (let ((times (make-hash-table :test #'equal))
        (roots (seq-uniq (mapcar (lambda (item) (plist-get item :project))
                                 items))))
    (dolist (root roots)
      (when (file-directory-p root)
        (dolist (session (my-dsh-acp--sessions root))
          (when-let* ((file (plist-get session :file))
                      (mtime (file-attribute-modification-time
                              (file-attributes file))))
            (puthash (plist-get session :id) mtime times)))))
    times))

(defun my-work--ago (time)
  "Return TIME as a short age: 5m, 3h, 2d, 4w."
  (if (null time)
      ""
    (let ((seconds (float-time (time-subtract nil time))))
      (cond ((< seconds 3600) (format "%dm" (max 0 (/ seconds 60))))
            ((< seconds 86400) (format "%dh" (/ seconds 3600)))
            ((< seconds (* 14 86400)) (format "%dd" (/ seconds 86400)))
            (t (format "%dw" (/ seconds (* 7 86400))))))))

(defun my-work--pr-label (url)
  "Return a short label of pull request URL: #42."
  (cond ((null url) "")
        ((string-match "/\\([0-9]+\\)/?\\'" url)
         (concat "#" (match-string 1 url)))
        (t "PR")))

(defun my-work--list-entries ()
  "Compute the dashboard entries and their item tables."
  (let* ((items (seq-filter
                 (lambda (item)
                   (and (or my-work--show-done (not (plist-get item :done)))
                        (or (null my-work--project-filter)
                            (my-work--same-root-p (plist-get item :project)
                                                  my-work--project-filter))))
                 (my-work--items)))
         (times (my-work--session-times items))
         (live (my-work--live-shells))
         (activity (make-hash-table :test #'equal)))
    (setq my-work--list-items
          (mapcar (lambda (item) (cons (plist-get item :id) item)) items)
          my-work--list-activity activity)
    (mapcar
     (lambda (item)
       (let* ((sessions (plist-get item :sessions))
              (last (car (sort (delq nil
                                     (mapcar (lambda (session)
                                               (gethash (plist-get session :id)
                                                        times))
                                             sessions))
                               (lambda (a b) (time-less-p b a)))))
              (shell (seq-some (lambda (session)
                                 (alist-get (plist-get session :id) live
                                            nil nil #'equal))
                               sessions)))
         (when last
           (puthash (plist-get item :id) last activity))
         (list (plist-get item :id)
               (vector (propertize (or (plist-get item :state) "")
                                   'face (if (plist-get item :done)
                                             'org-done 'org-todo))
                       (my-work--tag (plist-get item :project))
                       (plist-get item :branch)
                       (concat (if sessions (number-to-string (length sessions))
                                 "-")
                               (if shell (concat " " (my-work--sign shell)) ""))
                       (my-work--ago last)
                       (my-work--pr-label (plist-get item :pr))
                       (or (plist-get item :note) (plist-get item :heading))))))
     items)))

(defun my-work--newer-p (a b)
  "Return non-nil when entry A had session activity after entry B."
  (let ((ta (gethash (car a) my-work--list-activity))
        (tb (gethash (car b) my-work--list-activity)))
    (cond ((and ta tb) (time-less-p tb ta))
          (t (and ta (not tb))))))

(defun my-work--list-refresh-entries ()
  "Refill `tabulated-list-entries' of the dashboard."
  (setq tabulated-list-entries (my-work--list-entries)))

(defvar-keymap my-work-list-mode-map
  :doc "Keymap of the work dashboard."
  :parent tabulated-list-mode-map
  "RET" #'my-work-list-resume
  "s" #'my-work-list-pick-session
  "o" #'my-work-list-visit
  "t" #'my-work-list-set-state
  "n" #'my-work-new
  "a" #'my-work-attach
  "P" #'my-work-list-browse-pr
  "G" #'my-work-list-magit
  "M" #'my-work-list-toggle-done
  "/" #'my-work-list-filter-project)

(define-derived-mode my-work-list-mode tabulated-list-mode "Work"
  "Dashboard of the work items in `my-desktop-work-file'.

\\{my-work-list-mode-map}"
  (setq tabulated-list-format
        [("State" 9 t)
         ("Project" 14 t)
         ("Branch" 28 t)
         ("Sess" 6 nil)
         ("Last" 5 my-work--newer-p)
         ("PR" 6 t)
         ("Note" 0 nil)]
        tabulated-list-padding 1
        tabulated-list-sort-key '("Last" . nil))
  (add-hook 'tabulated-list-revert-hook #'my-work--list-refresh-entries nil t)
  (tabulated-list-init-header))

(defun my-work--list-item ()
  "Return the item of the dashboard line at point, or nil."
  (when-let* ((id (tabulated-list-get-id)))
    (alist-get id my-work--list-items nil nil #'equal)))

(defun my-work--list-item-or-error ()
  "Return the item of the dashboard line at point, or signal."
  (or (my-work--list-item) (user-error "Work: no item on this line")))

(defun my-work--refresh-list ()
  "Refresh the dashboard buffer if it exists."
  (when-let* ((buffer (get-buffer my-work--list-buffer)))
    (with-current-buffer buffer
      (let ((id (tabulated-list-get-id)))
        (revert-buffer)
        (when id
          (goto-char (point-min))
          (while (and (not (eobp)) (not (equal (tabulated-list-get-id) id)))
            (forward-line 1))
          (when (eobp) (goto-char (point-min))))))))

;;;###autoload
(defun my-work-list ()
  "Show the dashboard of work items."
  (interactive)
  (let ((buffer (get-buffer-create my-work--list-buffer)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'my-work-list-mode)
        (my-work-list-mode))
      (revert-buffer))
    (pop-to-buffer-same-window buffer)))

(defun my-work-list-resume ()
  "Resume the latest session of the item at point; none yet: start one."
  (interactive)
  (let ((item (my-work--list-item-or-error)))
    (if-let* ((session (car (last (plist-get item :sessions)))))
        (my-work--resume item session)
      (my-work--start-session item))))

(defun my-work-list-pick-session ()
  "Resume a session of the item at point, or start a new one."
  (interactive)
  (let* ((item (my-work--list-item-or-error))
         (new "+ new session")
         (sessions (reverse (plist-get item :sessions)))
         (choices (append (mapcar (lambda (session)
                                    (cons (format "%s  %s"
                                                  (plist-get session :label)
                                                  (plist-get session :id))
                                          session))
                                  sessions)
                          (list (cons new nil))))
         (completion-extra-properties '(:display-sort-function identity))
         (choice (completing-read "Session: " choices nil t)))
    (if-let* ((session (cdr (assoc choice choices))))
        (my-work--resume item session)
      (my-work--start-session item))))

(defun my-work-list-visit ()
  "Show the item at point in the work file."
  (interactive)
  (my-work--visit (my-work--list-item-or-error)))

(defun my-work-list-set-state ()
  "Set the state (TODO keyword) of the item at point."
  (interactive)
  (let ((item (my-work--list-item-or-error)))
    (my-work--with-file
      (my-work--goto-item (plist-get item :id))
      (org-todo))
    (my-work--refresh-list)))

(defun my-work-list-browse-pr ()
  "Open the pull request of the item at point."
  (interactive)
  (browse-url (or (plist-get (my-work--list-item-or-error) :pr)
                  (user-error "Work: no :PR: on this item"))))

(defun my-work-list-magit ()
  "Open Magit in the project of the item at point."
  (interactive)
  (let ((item (my-work--list-item-or-error)))
    (unless (require 'magit nil t)
      (user-error "Work: Magit is not installed"))
    (magit-status-setup-buffer (plist-get item :project))))

(defun my-work-list-toggle-done ()
  "Show or hide items in a done state."
  (interactive)
  (setq my-work--show-done (not my-work--show-done))
  (revert-buffer)
  (message "Work: %s done items" (if my-work--show-done "showing" "hiding")))

(defun my-work-list-filter-project ()
  "Limit the dashboard to one project; an empty answer shows all."
  (interactive)
  (let* ((roots (seq-uniq (mapcar (lambda (item)
                                    (abbreviate-file-name
                                     (plist-get item :project)))
                                  (my-work--items))))
         (choice (completing-read "Project (empty: all): " roots)))
    (setq my-work--project-filter
          (unless (string-empty-p choice) (my-work--root choice)))
    (revert-buffer)))

;; ------------------------------------------------------------------
;; Menu: C-c a d w
;; ------------------------------------------------------------------

;;;###autoload (autoload 'my-work-menu "desktop-work" nil t)
(transient-define-prefix my-work-menu ()
  "Work items: branches, PRs and their agent sessions."
  [["Work items"
    ("w" "Dashboard" my-work-list)
    ("n" "New work / session for this branch" my-work-new)
    ("a" "Attach a session to an item" my-work-attach)
    ("j" "Jump to an item" my-work-jump)
    ("f" "Open the work file" my-work-open-file)]])

(provide 'desktop-work)
;;; desktop-work.el ends here
