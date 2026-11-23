;;; desktop-agents.el --- Sidebar tree of agent-shells -*- lexical-binding: t; -*-

;;; Commentary:
;; `my-agents-toggle' (C-c `) shows every live agent-shell in a left
;; side window, grouped by perspective, with a status sign per shell:
;;
;;   ▾ emacs-d
;;     ├─ Claude @ .emacs.d     🟢
;;     └─ Codex @ .emacs.d      ✓
;;   ▸ spark (2)                🟡
;;
;; The signs come from `my-desktop-agents-signs'.  A folded perspective
;; shows the most urgent sign of its shells, so a blocked agent stays
;; visible.  A shell that belongs to several perspectives is listed
;; under each; one in no perspective goes to the "(none)" group.
;;
;; Emoji and tree glyphs have font-dependent pixel widths, so columns
;; never rely on them: every column starts at a `:align-to' stretch,
;; and the sign column is measured from the window's right edge.
;;
;; The tree shares the left side slot with the treemacs file tree
;; (C-c ~); opening one closes the other.  perspective.el restores a
;; window layout per workspace, so a switch re-applies the sidebar's
;; on/off state.  The refresh timer runs only while the tree is on and
;; redraws only when something changed.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'desktop-config-defs)

(declare-function agent-shell-buffers "agent-shell" ())
(declare-function agent-shell-initialized-p "agent-shell" t)
(declare-function agent-shell-status "agent-shell" t)
(declare-function hl-line-highlight "hl-line" ())
(declare-function my-desktop--warn "desktop-core" (format-string &rest args))
(declare-function my-project--main-window "desktop-project" ())
(declare-function my-sidebar--visible-p "desktop-workspaces" ())
(declare-function my-sidebar--width-cols "desktop-workspaces" ())
(declare-function my-sidebar-hide "desktop-workspaces" ())
(declare-function persp-current-name "perspective" ())
(declare-function persp-get-buffers "perspective" (&optional persp frame))
(declare-function persp-names "perspective" ())
(declare-function persp-switch "perspective" (name &optional norecord))

(defvar hl-line-mode)
(defvar persp-mode)

(defconst my-agents--buffer-name " *Agents*"
  "Name of the sidebar buffer (hidden from buffer pickers).")

(defconst my-agents--no-perspective "(none)"
  "Group of the shells that belong to no perspective.")

(defconst my-agents--urgency '(blocked running starting idle)
  "Statuses, most urgent first.")

(defconst my-agents--indent 5
  "Column where the name of an agent starts.")

(defconst my-agents--header-indent 2
  "Column where the name of a perspective starts.")

(defvar my-agents--enabled nil
  "Non-nil while the sidebar is on (across perspective switches).")

(defvar my-agents--timer nil
  "Refresh timer, live only while the sidebar is on.")

(defvar my-agents--folded nil
  "Names of the folded perspectives.")

(defvar-local my-agents--signature nil
  "Data of the last redraw; an equal one needs no redraw.")

;; ------------------------------------------------------------------
;; Data
;; ------------------------------------------------------------------

(defun my-agents--status (buffer)
  "Return the status of shell BUFFER: a key of `my-desktop-agents-signs'."
  (condition-case nil
      (if (not (agent-shell-initialized-p :shell-buffer buffer))
          'starting
        (pcase (agent-shell-status :shell-buffer buffer)
          ('busy 'running)
          ('blocked 'blocked)
          (_ 'idle)))
    (error 'starting)))

(defun my-agents--tree ()
  "Return the shells as a list of (GROUP (BUFFER NAME STATUS)...).
Perspectives without shells are left out."
  (when (featurep 'agent-shell)
    (let* ((shells (sort (copy-sequence (agent-shell-buffers))
                         (lambda (a b)
                           (string< (buffer-name a) (buffer-name b)))))
           (entries (mapcar (lambda (buffer)
                              (list buffer (buffer-name buffer)
                                    (my-agents--status buffer)))
                            shells))
           (placed nil)
           (groups
            (when (bound-and-true-p persp-mode)
              (delq nil
                    (mapcar
                     (lambda (name)
                       (let* ((members (persp-get-buffers name))
                              (own (seq-filter
                                    (lambda (entry)
                                      (memq (car entry) members))
                                    entries)))
                         (setq placed (append (mapcar #'car own) placed))
                         (when own (cons name own))))
                     (persp-names)))))
           (rest (seq-remove (lambda (entry) (memq (car entry) placed))
                             entries)))
      (if rest
          (append groups (list (cons my-agents--no-perspective rest)))
        groups))))

(defun my-agents--worst-status (entries)
  "Return the most urgent status among ENTRIES."
  (seq-find (lambda (status)
              (seq-some (lambda (entry) (eq (nth 2 entry) status)) entries))
            my-agents--urgency))

;; ------------------------------------------------------------------
;; Rendering
;; ------------------------------------------------------------------

(defun my-agents--align (column)
  "Return a stretch space ending at COLUMN, whatever precedes it."
  (propertize " " 'display `(space :align-to ,column)))

(defun my-agents--sign (status)
  "Return the sign string of STATUS."
  (let ((sign (or (alist-get status my-desktop-agents-signs) "?")))
    (if (memq status '(idle starting))
        (propertize sign 'face 'shadow)
      sign)))

(defun my-agents--elide (label room)
  "Fit LABEL into ROOM columns, eliding its middle.
The head (harness, role) and the tail (project) both stay visible."
  (let ((width (string-width label)))
    (if (<= width room)
        label
      (let* ((head (/ (* 2 (1- room)) 3))
             (tail (- room 1 head)))
        (concat (truncate-string-to-width label head)
                "…"
                (truncate-string-to-width label width (- width tail)))))))

(defun my-agents--line (mark indent label face status node width)
  "Return one tree line.
MARK is the tree glyph, LABEL (in FACE) starts at column INDENT,
the sign of STATUS (if any) sits in the right column.  NODE is
stored on the line; WIDTH is the window width in columns."
  (let* ((columns my-desktop-agents-sign-columns)
         (room (max 1 (- width indent columns 1))))
    (propertize
     (concat mark
             (my-agents--align indent)
             (propertize (my-agents--elide label room) 'face face)
             (when status
               (concat (my-agents--align `(- right ,columns))
                       (my-agents--sign status))))
     'my-agents-node node
     'mouse-face 'highlight
     'help-echo label)))

(defun my-agents--group-lines (group width)
  "Return the tree lines of GROUP, a (NAME ENTRY...) list."
  (let* ((name (car group))
         (entries (cdr group))
         (folded (member name my-agents--folded))
         (header
          (my-agents--line
           (if folded "▸" "▾") my-agents--header-indent
           (if folded (format "%s (%d)" name (length entries)) name)
           'bold (when folded (my-agents--worst-status entries))
           (list name nil) width)))
    (cons header
          (unless folded
            (cl-loop for (entry . more) on entries
                     collect (my-agents--line
                              (if more "  ├─" "  └─") my-agents--indent
                              (nth 1 entry) 'default (nth 2 entry)
                              (list name (car entry)) width))))))

(defun my-agents--find (node)
  "Return the position of the line holding NODE, or nil."
  (save-excursion
    (goto-char (point-min))
    (cl-loop if (equal (get-text-property (point) 'my-agents-node) node)
             return (point)
             unless (zerop (forward-line 1))
             return nil)))

(defun my-agents--redraw (tree width window)
  "Draw TREE for WIDTH columns, keeping WINDOW's line and scroll."
  (let* ((old-point (window-point window))
         (node (get-text-property old-point 'my-agents-node))
         (line (line-number-at-pos old-point))
         (start-line (line-number-at-pos (window-start window)))
         (inhibit-read-only t))
    (erase-buffer)
    (insert (if tree
                (mapconcat #'identity
                           (mapcan (lambda (group)
                                     (my-agents--group-lines group width))
                                   tree)
                           "\n")
              (propertize "  No running agents" 'face 'shadow)))
    (goto-char (point-min))
    (forward-line (1- start-line))
    (set-window-start window (point) t)
    (goto-char (or (and node (my-agents--find node))
                   (progn (goto-char (point-min))
                          (forward-line (1- line))
                          (line-beginning-position))))
    (set-window-point window (point))
    (when (bound-and-true-p hl-line-mode)
      (hl-line-highlight))))

(defun my-agents--refresh (&optional force)
  "Redraw the visible sidebar when its data changed, or with FORCE."
  (when-let* ((buffer (get-buffer my-agents--buffer-name))
              (window (get-buffer-window buffer)))
    (with-current-buffer buffer
      (let* ((width (window-max-chars-per-line window))
             (tree (my-agents--tree))
             (signature (list width my-agents--folded tree)))
        (when (or force (not (equal signature my-agents--signature)))
          (setq my-agents--signature signature)
          (my-agents--redraw tree width window))))))

;; ------------------------------------------------------------------
;; Window and timer
;; ------------------------------------------------------------------

(defun my-agents--stop-timer ()
  "Cancel the refresh timer."
  (when (timerp my-agents--timer)
    (cancel-timer my-agents--timer))
  (setq my-agents--timer nil))

(defun my-agents--tick ()
  "Timer body: refresh; on an error warn once and stop the timer."
  (condition-case err
      (my-agents--refresh)
    (error
     (my-agents--stop-timer)
     (my-desktop--warn "agents sidebar: %s" (error-message-string err)))))

(defun my-agents--start-timer ()
  "Start the refresh timer unless it is running."
  (unless (timerp my-agents--timer)
    (setq my-agents--timer
          (run-at-time t my-desktop-agents-refresh-seconds
                       #'my-agents--tick))))

(defun my-agents--get-buffer ()
  "Return the sidebar buffer, creating it when needed."
  (let ((buffer (get-buffer-create my-agents--buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'my-agents-mode)
        (my-agents-mode)))
    buffer))

(defun my-agents--display ()
  "Show the sidebar without selecting it; return its window."
  (when (and (featurep 'treemacs) (my-sidebar--visible-p))
    (my-sidebar-hide))
  (let* ((buffer (my-agents--get-buffer))
         (window
          (or (get-buffer-window buffer)
              (display-buffer-in-side-window
               buffer
               `((side . left)
                 (slot . 0)
                 (window-width . ,(my-sidebar--width-cols))
                 (dedicated . t)
                 (preserve-size . (t . nil))
                 (window-parameters . ((no-delete-other-windows . t))))))))
    (my-agents--refresh t)
    window))

(defun my-agents--delete-window ()
  "Delete the sidebar window of the selected frame, if any."
  (when-let* ((buffer (get-buffer my-agents--buffer-name))
              (window (get-buffer-window buffer)))
    (delete-window window)))

(defun my-agents--after-persp-switch ()
  "Re-apply the sidebar's on/off state to the restored layout."
  (if my-agents--enabled
      (my-agents--display)
    (my-agents--delete-window)))

;; ------------------------------------------------------------------
;; Commands
;; ------------------------------------------------------------------

(defun my-agents-show ()
  "Show and select the agents sidebar."
  (interactive)
  (setq my-agents--enabled t)
  (my-agents--start-timer)
  (select-window (my-agents--display)))

(defun my-agents-hide ()
  "Hide the agents sidebar."
  (interactive)
  (setq my-agents--enabled nil)
  (my-agents--stop-timer)
  (my-agents--delete-window))

(defun my-agents-toggle ()
  "Toggle the sidebar tree of agent-shells."
  (interactive)
  (if (and (get-buffer my-agents--buffer-name)
           (get-buffer-window my-agents--buffer-name))
      (my-agents-hide)
    (my-agents-show)))

(defun my-agents-refresh ()
  "Redraw the agents sidebar now."
  (interactive)
  (my-agents--refresh t))

(defun my-agents--node ()
  "Return the (GROUP BUFFER) node of the current line."
  (get-text-property (line-beginning-position) 'my-agents-node))

(defun my-agents-toggle-fold ()
  "Fold or unfold the perspective of the current line."
  (interactive)
  (when-let* ((group (car (my-agents--node))))
    (setq my-agents--folded
          (if (member group my-agents--folded)
              (delete group my-agents--folded)
            (cons group my-agents--folded)))
    (when-let* ((header (my-agents--find (list group nil))))
      (goto-char header))
    (my-agents--refresh t)))

(defun my-agents--show-shell (buffer)
  "Select BUFFER's window, or show it in the main window."
  (if-let* ((window (get-buffer-window buffer)))
      (select-window window)
    (select-window (my-project--main-window))
    (switch-to-buffer buffer)))

(defun my-agents-visit ()
  "Go to the agent of the current line; on a perspective, fold it."
  (interactive)
  (pcase-let ((`(,group ,buffer) (my-agents--node)))
    (cond
     ((null group) nil)
     ((null buffer) (my-agents-toggle-fold))
     ((not (buffer-live-p buffer))
      (my-agents--refresh t)
      (user-error "This agent is gone"))
     (t
      (when (and (bound-and-true-p persp-mode)
                 (member group (persp-names))
                 (not (equal group (persp-current-name))))
        (persp-switch group))
      (my-agents--show-shell buffer)))))

(defun my-agents-mouse-visit (event)
  "Visit the line clicked with mouse EVENT."
  (interactive "e")
  (posn-set-point (event-end event))
  (my-agents-visit))

(defvar-keymap my-agents-mode-map
  :doc "Keymap of the agents sidebar."
  :parent special-mode-map
  "RET" #'my-agents-visit
  "TAB" #'my-agents-toggle-fold
  "<mouse-1>" #'my-agents-mouse-visit
  "n" #'next-line
  "p" #'previous-line
  "g" #'my-agents-refresh
  "q" #'my-agents-hide)

(define-derived-mode my-agents-mode special-mode "Agents"
  "Sidebar tree of the running agent-shells, by perspective."
  (setq-local truncate-lines t
              cursor-type nil
              mode-line-format nil
              header-line-format (propertize " Agents" 'face 'bold))
  (hl-line-mode 1))

(add-hook 'persp-switch-hook #'my-agents--after-persp-switch)
(add-hook 'my-sidebar-before-show-hook #'my-agents-hide)

(provide 'desktop-agents)
;;; desktop-agents.el ends here
