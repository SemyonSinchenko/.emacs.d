;;; desktop-roam-lbug.el --- org-roam graph tools for the AI chat -*- lexical-binding: t; -*-

;;; Commentary:
;; org-roam-lbug (https://github.com/SemyonSinchenko/org-roam-ladybug)
;; keeps a read-only LadybugDB snapshot of the org-roam notes and
;; exposes it to gptel as roam_search, roam_node and roam_query.
;;
;; The tools join the always-on allowlist of desktop-ai.el, so every
;; chat (and every restored session) has them; the `@org-roam' preset
;; of the package adds its system message on top.
;;
;; The snapshot is rebuilt asynchronously after org-roam updates its DB
;; (`org-roam-lbug-autosync-mode': file saves and `org-roam-db-sync',
;; which the OrgNote sync already calls), and once on the first load
;; when it does not exist yet.  It lives in ~/.emacs.d/org-roam-lbug/,
;; outside the OrgNote folder; our org-roam.db is never touched.
;;
;; Loaded after desktop-ai: its gptel :config sets `gptel-tools', and
;; after-load forms run in registration order, so ours appends to it.

;;; Code:

(require 'desktop-config-defs)
(require 'desktop-core)

(defvar gptel-tools)
(defvar org-roam-lbug-executable)
(defvar org-roam-lbug-db-file)
(defvar org-roam-lbug-hub-tags)
(defvar org-roam-lbug-tools-sync-on-call)
(declare-function my-desktop--warn "desktop-init")
(declare-function gptel-tool-name "gptel")
(declare-function org-roam-lbug-sync-db "org-roam-lbug")
(declare-function org-roam-lbug-autosync-mode "org-roam-lbug")
(declare-function org-roam-lbug-gptel-register "org-roam-lbug-gptel")

(defun my-roam-lbug--apply-settings ()
  "Copy the `my-desktop-roam-lbug-*' settings to the package."
  (setq org-roam-lbug-executable my-desktop-roam-lbug-executable
        org-roam-lbug-hub-tags my-desktop-roam-lbug-hub-tags
        org-roam-lbug-tools-sync-on-call my-desktop-roam-lbug-sync-on-call))

(defun my-roam-lbug--setup-sync ()
  "Turn on autosync; build the snapshot if there is none yet."
  (require 'org-roam-lbug)
  (my-roam-lbug--apply-settings)
  (org-roam-lbug-autosync-mode 1)
  (unless (file-exists-p org-roam-lbug-db-file)
    (org-roam-lbug-sync-db)))

(defun my-roam-lbug--setup-tools ()
  "Register the graph tools with gptel and enable them by default."
  (require 'org-roam-lbug-gptel)
  (my-roam-lbug--apply-settings)
  (let* ((tools (org-roam-lbug-gptel-register))
         (names (mapcar #'gptel-tool-name tools)))
    (setq-default gptel-tools
                  (append (seq-remove
                           (lambda (tool)
                             (member (gptel-tool-name tool) names))
                           (default-value 'gptel-tools))
                          tools))))

(cond
 ((not my-desktop-enable-org-roam)
  (my-desktop--warn "roam-lbug: needs my-desktop-enable-org-roam"))
 ((not (executable-find my-desktop-roam-lbug-executable))
  (my-desktop--warn "roam-lbug: %s not found (see %s)"
                    my-desktop-roam-lbug-executable
                    "https://github.com/LadybugDB/ladybug/releases"))
 (t
  (unless (locate-library "org-roam-lbug")
    (require 'package-vc)
    (condition-case err
        (package-vc-install `(org-roam-lbug :url ,my-desktop-roam-lbug-url))
      (error (my-desktop--warn "roam-lbug install failed: %s"
                               (error-message-string err)))))
  (when (locate-library "org-roam-lbug")
    (with-eval-after-load 'org-roam
      (condition-case err
          (my-roam-lbug--setup-sync)
        (error (my-desktop--warn "roam-lbug sync setup failed: %s"
                                 (error-message-string err)))))
    (with-eval-after-load 'gptel
      (condition-case err
          (my-roam-lbug--setup-tools)
        (error (my-desktop--warn "roam-lbug gptel tools failed: %s"
                                 (error-message-string err))))))))

(provide 'desktop-roam-lbug)
;;; desktop-roam-lbug.el ends here
