;;; desktop-org.el --- Org / org-roam for the Desktop -*- lexical-binding: t; -*-

;;; Commentary:
;; Migrated from the IDE `tools-org.el'.  The Desktop daemon is the
;; single owner of the org-roam database.

;;; Code:

(require 'desktop-config-defs)
(require 'desktop-core)

(use-package org
  :ensure t
  :custom
  (org-directory (my-desktop--expand my-desktop-org-dir))
  (org-agenda-files (mapcar #'my-desktop--expand
                            (append my-desktop-org-agenda-files nil)))
  :hook
  (org-mode . visual-line-mode)
  :config
  (setq org-startup-indented t)
  (setq org-startup-folded 'content))

(when my-desktop-enable-org-modern
  (use-package org-modern
    :ensure t
    :after org
    :hook (org-mode . org-modern-mode)
    :custom (org-modern-star 'replace)))

(when my-desktop-enable-org-roam
  (use-package org-roam
    :ensure t
    :custom
    (org-roam-directory (file-truename
                         (my-desktop--expand my-desktop-org-roam-dir)))
    (org-roam-db-location (my-desktop--expand my-desktop-org-roam-db-file))
    :bind (("C-c n f" . org-roam-node-find)
           ("C-c n i" . org-roam-node-insert))
    :config
    ;; Fresh machines may not have the directory yet.
    (condition-case nil
        (make-directory org-roam-directory t)
      (error nil))
    (when (and my-desktop-enable-orgnote
               (file-in-directory-p org-roam-db-location
                                    (my-desktop--expand
                                     my-desktop-orgnote-dir)))
      (my-desktop--warn "org-roam DB %s is inside the OrgNote folder"
                        org-roam-db-location))
    (org-roam-db-autosync-mode)))

(defun my-orgnote-find-file ()
  "Open a file from `my-desktop-orgnote-dir', picked by name (fuzzy)."
  (interactive)
  (let* ((dir (file-name-as-directory
               (my-desktop--expand my-desktop-orgnote-dir)))
         (files (and (file-directory-p dir)
                     (mapcar (lambda (f) (file-relative-name f dir))
                             (seq-remove
                              #'backup-file-name-p
                              (directory-files-recursively
                               dir "^[^.#]" nil
                               (lambda (d)
                                 (not (string-prefix-p
                                       "." (file-name-nondirectory d))))))))))
    (unless files
      (user-error "No files in %s" dir))
    ;; flex after orderless: "mtng" still finds meeting-notes.org.
    (let ((completion-styles '(orderless flex basic)))
      (find-file (expand-file-name
                  (completing-read "OrgNote file: " files nil t)
                  dir)))))

;; OrgNote: a thin wrapper over orgnote-cli (orgnote.el on MELPA
;; targets the 2024 CLI: JSON config, `publish', `--accountName').
;; The CLI reads the server and token from its TOML config and only
;; knows `sync' (`--force') and `validate-config'.

(defconst my-orgnote--buffer "*orgnote*"
  "Output buffer of orgnote-cli runs.")

(defvar my-orgnote--process nil
  "The running orgnote-cli process, or nil.")

(defvar my-orgnote--autosync-timer nil
  "Pending autosync timer, or nil.")

(defun my-orgnote--config-file ()
  "Expanded `my-desktop-orgnote-config-file'."
  (my-desktop--expand my-desktop-orgnote-config-file))

(defun my-orgnote--accounts ()
  "Account names of the orgnote-cli config, in file order."
  (let ((file (my-orgnote--config-file))
        names)
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (while (re-search-forward
                "^[ \t]*name[ \t]*=[ \t]*[\"']\\([^\"']+\\)[\"']" nil t)
          (push (match-string 1) names))))
    (nreverse names)))

(defun my-orgnote--account (&optional no-prompt)
  "Account to sync: the configured one, the only one, or a pick.
With NO-PROMPT take the first account instead of asking."
  (or my-desktop-orgnote-account
      (let ((names (my-orgnote--accounts)))
        (if (and (cdr names) (not no-prompt))
            (completing-read "OrgNote account: " names nil t)
          (car names)))))

(defun my-orgnote--revert-buffers ()
  "Revert unmodified buffers whose files the sync changed on disk.
Buffers whose files the sync removed (moved to an archive on the
server, say) are left as they are and reported."
  (let ((dir (my-desktop--expand my-desktop-orgnote-dir))
        gone)
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (when (and buffer-file-name
                   (not (buffer-modified-p))
                   (file-in-directory-p buffer-file-name dir)
                   (not (verify-visited-file-modtime buf)))
          (if (not (file-exists-p buffer-file-name))
              (push (buffer-name) gone)
            (condition-case err
                (revert-buffer t t t)
              (error (message "[orgnote] revert %s: %s"
                              (buffer-name) (error-message-string err))))))))
    (when gone
      (message "[orgnote] removed on the server, still open: %s"
               (string-join (nreverse gone) ", ")))))

(defun my-orgnote--output-error-p (proc)
  "Non-nil when the output of orgnote-cli PROC has an [ERROR] line.
orgnote-cli 0.64 logs unexpected errors and still exits with 0, so the
exit code alone does not tell a failed run."
  (when-let* ((start (process-get proc 'my-orgnote-start))
              (buf (process-buffer proc))
              ((buffer-live-p buf)))
    (with-current-buffer buf
      (save-excursion
        (goto-char start)
        ;; The level tag may be wrapped in ANSI color codes.
        (re-search-forward "\\[\\(?:\e\\[[0-9;]*m\\)*ERROR\\b" nil t)))))

(defun my-orgnote--sentinel (proc _event)
  "Report the end of orgnote-cli PROC; refresh buffers and org-roam."
  (unless (process-live-p proc)
    (setq my-orgnote--process nil)
    (let ((code (process-exit-status proc))
          (what (process-get proc 'my-orgnote-what)))
      (if (and (eq (process-status proc) 'exit) (zerop code)
               (not (my-orgnote--output-error-p proc)))
          (progn
            (when (process-get proc 'my-orgnote-sync)
              (my-orgnote--revert-buffers)
              (when (fboundp 'org-roam-db-sync)
                (org-roam-db-sync)))
            (message "[orgnote] %s done" what))
        (message "[orgnote] %s failed (%s), see %s"
                 what (if (zerop code) "[ERROR] in output"
                        (format "exit %s" code))
                 my-orgnote--buffer)))))

(defun my-orgnote--run (args what &optional sync)
  "Run orgnote-cli with ARGS in the background; WHAT names it.
SYNC non-nil: the run changes notes, so refresh them at the end."
  (unless (executable-find my-desktop-orgnote-cli)
    (user-error "orgnote: %s not found (npm install -g orgnote-cli)"
                my-desktop-orgnote-cli))
  (unless (file-readable-p (my-orgnote--config-file))
    (user-error "orgnote: no config %s (C-c n c creates it)"
                (my-orgnote--config-file)))
  (when (process-live-p my-orgnote--process)
    (user-error "orgnote: a run is already in progress"))
  (let ((process-environment
         (cons (concat "ORGNOTE_CONFIG_PATH=" (my-orgnote--config-file))
               process-environment))
        (buf (get-buffer-create my-orgnote--buffer)))
    (with-current-buffer buf
      (goto-char (point-max))
      (insert (format "\n$ %s %s\n" my-desktop-orgnote-cli
                      (string-join args " "))))
    (setq my-orgnote--process
          (make-process
           :name "orgnote"
           :buffer buf
           :command (append (list my-desktop-orgnote-cli) args
                            (and my-desktop-orgnote-debug '("--debug")))
           :sentinel #'my-orgnote--sentinel))
    (process-put my-orgnote--process 'my-orgnote-what what)
    ;; A position, not a marker: the process filter inserts before
    ;; markers, so a marker at the end would follow the output.
    (process-put my-orgnote--process 'my-orgnote-start
                 (with-current-buffer buf (point-max)))
    (process-put my-orgnote--process 'my-orgnote-sync sync)
    (message "[orgnote] %s..." what)))

(defun my-orgnote--sync-args (account force)
  "orgnote-cli sync arguments for ACCOUNT, with --force when FORCE."
  (append '("sync")
          (and account (list "--account" account))
          (and force '("--force"))))

(defun my-orgnote-sync (&optional force)
  "Sync the OrgNote folder with the server (orgnote-cli sync).
With prefix argument FORCE, clear the CLI's local cache first."
  (interactive "P")
  (my-orgnote--run (my-orgnote--sync-args (my-orgnote--account) force)
                   (if force "force sync" "sync") t))

(defun my-orgnote-force-sync ()
  "Sync with the local cache cleared (orgnote-cli sync --force)."
  (interactive)
  (my-orgnote-sync t))

(defun my-orgnote-validate-config ()
  "Check the orgnote-cli config (orgnote-cli validate-config)."
  (interactive)
  (my-orgnote--run '("validate-config") "validate-config")
  (display-buffer my-orgnote--buffer))

(defun my-orgnote-open-config ()
  "Edit the orgnote-cli config; a new file starts from a template."
  (interactive)
  (let* ((file (my-orgnote--config-file))
         (new (not (file-exists-p file))))
    (find-file file)
    (when new
      (insert (format "[[accounts]]
name = \"home\"
remoteAddress = \"https://notes.example/v1\"
token = \"\"
rootFolder = \"%s\"
ignorePatterns = [\"*~\", \"#*#\", \".#*\", \"*.db\"]
" (abbreviate-file-name
   (directory-file-name (my-desktop--expand my-desktop-orgnote-dir))))))))

(defun my-orgnote--autosync-run ()
  "Timer body of the autosync: sync now, or retry after a running one."
  (setq my-orgnote--autosync-timer nil)
  (if (process-live-p my-orgnote--process)
      (my-orgnote--autosync-schedule)
    (condition-case err
        (my-orgnote--run (my-orgnote--sync-args (my-orgnote--account t) nil)
                         "autosync" t)
      (user-error (message "[orgnote] autosync: %s"
                           (error-message-string err))))))

(defun my-orgnote--autosync-schedule ()
  "(Re)start the autosync timer."
  (when my-orgnote--autosync-timer
    (cancel-timer my-orgnote--autosync-timer))
  (setq my-orgnote--autosync-timer
        (run-with-timer my-desktop-orgnote-autosync-delay nil
                        #'my-orgnote--autosync-run)))

(defun my-orgnote--after-save ()
  "Schedule an autosync when the saved file is in the OrgNote folder."
  (when (and buffer-file-name
             (file-in-directory-p buffer-file-name
                                  (my-desktop--expand my-desktop-orgnote-dir)))
    (my-orgnote--autosync-schedule)))

(define-minor-mode my-orgnote-autosync-mode
  "Sync with the OrgNote server shortly after saving its files."
  :global t
  :group 'my-desktop
  (if my-orgnote-autosync-mode
      (add-hook 'after-save-hook #'my-orgnote--after-save)
    (remove-hook 'after-save-hook #'my-orgnote--after-save)))

(when my-desktop-enable-orgnote
  (keymap-global-set "C-c n S" #'my-orgnote-sync)
  (keymap-global-set "C-c n F" #'my-orgnote-force-sync)
  (keymap-global-set "C-c n v" #'my-orgnote-validate-config)
  (keymap-global-set "C-c n c" #'my-orgnote-open-config)
  (when my-desktop-orgnote-autosync
    (my-orgnote-autosync-mode 1))
  (unless (executable-find my-desktop-orgnote-cli)
    (my-desktop--warn "orgnote: %s not found (npm install -g orgnote-cli)"
                      my-desktop-orgnote-cli)))

(provide 'desktop-org)
;;; desktop-org.el ends here
