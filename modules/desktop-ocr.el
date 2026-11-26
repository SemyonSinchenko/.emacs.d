;;; desktop-ocr.el --- open-code-review runs with inline findings -*- lexical-binding: t; -*-

;;; Commentary:
;; `C-c g r' opens a transient menu for an open-code-review (`ocr')
;; run of the current project: provider, model, concurrency, token
;; budget and the reviewed changes -- a branch range FROM...TO
;; (merge-base, defaults: the remote's default branch ... the current
;; branch) or the uncommitted work.  Values start from the
;; `my-desktop-ocr-*' settings; provider and model complete from the
;; ocr config file.  C-c RET starts.
;;
;; The run streams its progress into `*ocr-log: <project>*' at the
;; bottom of the frame; the result goes to a temporary JSON file
;; (`--format json --output').  When ocr exits, the log window closes
;; and `*ocr-review: <project>*' opens maximized like the C-c g diffs:
;; the unified diff of the reviewed changes (diff-mode, RET visits the
;; source) with every finding shown inline under its line.  Findings
;; whose lines are not in the diff are listed in the header.
;;
;; In the review: n/p next/previous finding, s sends the findings of
;; the current line to the project's ACP agent (desktop-dsh-acp; not
;; submitted), S sends all of them, w/W copy instead, g reruns with
;; the same settings, l shows the log, q quits (restores the layout).
;; The log buffer has k (abort; twice kills) and v (show the review).
;;
;; Runs are fire-and-forget, one per project: the end is announced by
;; a desktop notification (`my-desktop-ocr-notifications') and in the
;; log.  When the operator is in another perspective (or in the
;; minibuffer) then, the review opens on the return to the run's
;; perspective (or once the minibuffer closes); C-c g r v also shows it.

;;; Code:

(require 'ansi-color)
(require 'cl-lib)
(require 'diff-mode)
(require 'seq)
(require 'subr-x)
(require 'transient)
(require 'desktop-config-defs)
(require 'desktop-core)
(require 'desktop-project)

(declare-function agent-shell-insert "agent-shell" t)
(declare-function notifications-notify "notifications" t)
(declare-function my-dsh-acp--read-running-harness "desktop-dsh-acp"
                  (root prompt))
(declare-function my-dsh-acp--project-shell "desktop-dsh-acp" (root harness))
(declare-function my-dsh-acp--harness-name "desktop-dsh-acp" (harness))

;; ------------------------------------------------------------------
;; Runs
;; ------------------------------------------------------------------

(cl-defstruct (my-ocr-run (:constructor my-ocr-run-create))
  "One ocr run of a project."
  root        ; canonical Git root
  persp       ; perspective the run was started from
  settings    ; resolved plist (:provider :model :concurrency :budget
              ; :mode :from :to)
  diff        ; unified diff of the reviewed changes, taken at start
  output      ; temporary JSON result file
  process
  log         ; log buffer
  start       ; start time
  result      ; parsed JSON result, once finished
  pending)    ; non-nil: the review waits to be shown

(defvar my-ocr--runs (make-hash-table :test #'equal)
  "The latest ocr run per project root.")

(defvar-local my-ocr--root nil
  "Project root of an ocr log or review buffer.")

(defun my-ocr--current-root ()
  "Return the project root for the ocr commands."
  (or my-ocr--root (my-git--root)))

(defun my-ocr--run (root)
  "Return the latest run of ROOT, or nil."
  (gethash root my-ocr--runs))

(defun my-ocr--live-p (run)
  "Return non-nil when RUN's process is still running."
  (and run (process-live-p (my-ocr-run-process run))))

(defun my-ocr--buffer-name (kind root)
  "Return the name of the KIND (log, review) buffer of ROOT."
  (format "*ocr-%s: %s*" kind (my-project--basename root)))

(defun my-ocr--elapsed (run)
  "Return the time since RUN started, as \"1m05s\"."
  (let ((secs (truncate (float-time (time-since (my-ocr-run-start run))))))
    (format "%dm%02ds" (/ secs 60) (% secs 60))))

;; ------------------------------------------------------------------
;; Git
;; ------------------------------------------------------------------

(defun my-ocr--git (root &rest args)
  "Return the output of `git ARGS' in ROOT, whatever its exit code."
  (let ((default-directory root))
    (with-temp-buffer
      (apply #'process-file "git" nil t nil args)
      (buffer-string))))

(defun my-ocr--git-ok (root &rest args)
  "Return non-nil when `git ARGS' exits 0 in ROOT."
  (let ((default-directory root))
    (zerop (apply #'process-file "git" nil nil nil args))))

(defun my-ocr--ref-p (root ref)
  "Return non-nil when REF names a commit in ROOT."
  (my-ocr--git-ok root "rev-parse" "--verify" "--quiet"
                  (concat ref "^{commit}")))

(defun my-ocr--default-from (root)
  "Return the default FROM ref of ROOT: the remote's default branch."
  (or my-desktop-ocr-default-from
      (let ((head (string-trim
                   (my-ocr--git root "symbolic-ref" "--quiet" "--short"
                                "refs/remotes/origin/HEAD"))))
        (unless (string-empty-p head) head))
      (seq-find (lambda (ref) (my-ocr--ref-p root ref))
                '("origin/main" "origin/master" "main" "master"))
      "HEAD"))

(defun my-ocr--default-to (root)
  "Return the default TO ref of ROOT: the current branch, or HEAD."
  (let ((branch (string-trim (my-ocr--git root "branch" "--show-current"))))
    (if (string-empty-p branch) "HEAD" branch)))

(defun my-ocr--refs (root)
  "Return the branch and tag names of ROOT."
  (split-string (my-ocr--git root "for-each-ref" "--format=%(refname:short)"
                             "refs/heads" "refs/remotes" "refs/tags")
                "\n" t))

(defconst my-ocr--diff-args
  '("-c" "core.quotePath=false" "diff" "--no-color" "--no-ext-diff"
    "--src-prefix=a/" "--dst-prefix=b/")
  "Git arguments of the review diffs; prefixes fixed for parsing.")

(defun my-ocr--diff (root settings)
  "Return the unified diff of the changes SETTINGS reviews in ROOT.
A range diff is FROM...TO (the merge-base, as ocr reviews it); the
uncommitted work is the worktree vs HEAD plus the untracked files."
  (if (eq (plist-get settings :mode) 'range)
      (apply #'my-ocr--git root
             (append my-ocr--diff-args
                     (list (format "%s...%s" (plist-get settings :from)
                                   (plist-get settings :to)))))
    (concat
     (apply #'my-ocr--git root (append my-ocr--diff-args '("HEAD")))
     (mapconcat
      (lambda (file)
        (apply #'my-ocr--git root
               (append my-ocr--diff-args
                       (list "--no-index" "--" "/dev/null" file))))
      (split-string (my-ocr--git root "ls-files" "--others"
                                 "--exclude-standard" "-z")
                    "\0" t)
      ""))))

;; ------------------------------------------------------------------
;; ocr config (completion only)
;; ------------------------------------------------------------------

(defun my-ocr--config ()
  "Return the parsed ocr config file as an alist, or nil."
  (let ((file (expand-file-name my-desktop-ocr-config-file)))
    (when (file-readable-p file)
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents file)
            (json-parse-buffer :object-type 'alist :array-type 'list
                               :null-object nil :false-object nil))
        (error nil)))))

(defun my-ocr--config-providers (config)
  "Return the provider entries of CONFIG, an alist (NAME . ENTRY)."
  (mapcar (lambda (entry) (cons (symbol-name (car entry)) (cdr entry)))
          (append (alist-get 'providers config)
                  (alist-get 'custom_providers config))))

(defun my-ocr--config-provider (config)
  "Return the provider CONFIG uses by default, or nil."
  (alist-get 'provider config))

(defun my-ocr--config-models (config provider)
  "Return the models CONFIG lists for PROVIDER."
  (let ((entry (cdr (assoc provider (my-ocr--config-providers config)))))
    (delete-dups
     (delq nil (append (list (alist-get 'model entry))
                       (alist-get 'models entry)
                       (and (equal provider (my-ocr--config-provider config))
                            (list (alist-get 'model config))))))))

(defun my-ocr--config-model (config provider)
  "Return the model ocr uses by default for PROVIDER, or nil."
  (or (and (equal provider (my-ocr--config-provider config))
           (alist-get 'model config))
      (alist-get 'model (cdr (assoc provider
                                    (my-ocr--config-providers config))))))

;; ------------------------------------------------------------------
;; Starting a run
;; ------------------------------------------------------------------

(defun my-ocr--check-executable ()
  "Signal a user error unless the ocr executable is available."
  (unless (executable-find my-desktop-ocr-executable)
    (user-error "open-code-review (%s) not found in PATH"
                my-desktop-ocr-executable)))

(defun my-ocr--command (settings output)
  "Return the ocr command line of SETTINGS writing to OUTPUT."
  (let ((provider (plist-get settings :provider))
        (model (plist-get settings :model))
        (concurrency (plist-get settings :concurrency))
        (budget (plist-get settings :budget)))
    `(,my-desktop-ocr-executable "--color" "never" "review"
      "--format" "json" "--output" ,output
      ,@(when (eq (plist-get settings :mode) 'range)
          (list "--from" (plist-get settings :from)
                "--to" (plist-get settings :to)))
      ,@(when provider (list "--provider" provider))
      ,@(when model (list "--model" model))
      ,@(when concurrency
          (list "--concurrency" (number-to-string concurrency)))
      ,@(when budget
          (list "--max-tokens-budget" (number-to-string budget)))
      ,@my-desktop-ocr-extra-args)))

(defun my-ocr--range-label (settings)
  "Return a label of the changes SETTINGS reviews."
  (if (eq (plist-get settings :mode) 'range)
      (format "%s...%s" (plist-get settings :from) (plist-get settings :to))
    "uncommitted changes"))

(defun my-ocr--display-log (buffer)
  "Show the log BUFFER at the bottom of the frame."
  (display-buffer buffer '((display-buffer-reuse-window
                            display-buffer-at-bottom)
                           (window-height . 0.3))))

(defun my-ocr--start (root settings)
  "Start an ocr run of ROOT with the resolved SETTINGS."
  (my-ocr--check-executable)
  (when (my-ocr--live-p (my-ocr--run root))
    (user-error "ocr is already reviewing %s (C-c g r k aborts)"
                (my-project--basename root)))
  (dolist (ref (and (eq (plist-get settings :mode) 'range)
                    (list (plist-get settings :from)
                          (plist-get settings :to))))
    (unless (my-ocr--ref-p root ref)
      (user-error "ocr: unknown ref %s" ref)))
  (let ((diff (my-ocr--diff root settings)))
    (when (string-empty-p diff)
      (user-error "ocr: no changes in %s" (my-ocr--range-label settings)))
    (let* ((output (make-temp-file "ocr-" nil ".json"))
           (command (my-ocr--command settings output))
           (log (get-buffer-create (my-ocr--buffer-name "log" root)))
           (run (my-ocr-run-create :root root :persp (my-git--persp-name)
                                   :settings settings :diff diff
                                   :output output :log log
                                   :start (current-time))))
      (with-current-buffer log
        (my-ocr-log-mode)
        (setq my-ocr--root root
              default-directory root)
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (propertize
                   (format "$ %s\n\n" (mapconcat #'shell-quote-argument
                                                  command " "))
                   'face 'shadow))))
      (let ((default-directory root))
        (setf (my-ocr-run-process run)
              (make-process :name (format "ocr-%s" (my-project--basename root))
                            :buffer log
                            :command command
                            :connection-type 'pipe
                            :filter #'my-ocr--filter
                            :sentinel #'my-ocr--sentinel)))
      (process-put (my-ocr-run-process run) 'my-ocr-run run)
      (puthash root run my-ocr--runs)
      (my-ocr--display-log log)
      (message "ocr: reviewing %s" (my-ocr--range-label settings)))))

(defun my-ocr--filter (process string)
  "Append STRING to PROCESS's log, following windows at its end."
  (when-let* ((buffer (process-buffer process))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (let* ((mark (process-mark process))
             (following (seq-filter
                         (lambda (window) (= (window-point window) mark))
                         (get-buffer-window-list buffer nil t)))
             (inhibit-read-only t))
        (save-excursion
          (goto-char mark)
          (insert (ansi-color-apply string))
          (set-marker mark (point)))
        (dolist (window following)
          (set-window-point window mark))))))

(defun my-ocr--read-result (file)
  "Return the parsed JSON result in FILE as (RESULT . PROBLEM).
RESULT is nil when there is none; PROBLEM then says why."
  (cond
   ((not (file-readable-p file))
    (cons nil (format "no result file %s" file)))
   ((zerop (file-attribute-size (file-attributes file)))
    (cons nil (format "empty result file %s" file)))
   (t
    (condition-case err
        (with-temp-buffer
          (insert-file-contents file)
          (cons (json-parse-buffer :object-type 'plist :array-type 'list
                                   :null-object nil :false-object nil)
                nil))
      (error (cons nil (format "cannot parse %s: %s"
                               file (error-message-string err))))))))

(defun my-ocr--log-append (run text)
  "Append TEXT to RUN's log buffer."
  (when (buffer-live-p (my-ocr-run-log run))
    (with-current-buffer (my-ocr-run-log run)
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char (point-max))
          (insert text))))))

(defun my-ocr--report (run face format-string &rest args)
  "Report FORMAT-STRING with ARGS: echo area, RUN's log in FACE and,
with `my-desktop-ocr-notifications', a desktop notification.  Runs
are fire-and-forget: the operator is usually elsewhere when they end."
  (let ((text (apply #'format format-string args)))
    (my-ocr--log-append run (propertize (concat text "\n") 'face face))
    (message "%s" text)
    (when (and my-desktop-ocr-notifications (display-graphic-p)
               (require 'notifications nil t))
      (ignore-errors
        (notifications-notify :title "open-code-review"
                              :body (string-remove-prefix "ocr: " text))))))

(defun my-ocr--showable-p (run)
  "Non-nil when RUN's review may take over the frame now."
  (and (not (active-minibuffer-window))
       (equal (my-ocr-run-persp run) (my-git--persp-name))))

(defun my-ocr--show (run)
  "Show RUN's review maximized in place of its log window."
  (setf (my-ocr-run-pending run) nil)
  (dolist (window (get-buffer-window-list (my-ocr-run-log run) nil t))
    (quit-window nil window))
  (my-git--maximize (get-buffer (my-ocr--buffer-name
                                 "review" (my-ocr-run-root run)))))

(defun my-ocr--show-pending ()
  "Show a finished review waiting for the current perspective.
Runs from `persp-switch-hook' and after the minibuffer closes."
  (catch 'shown
    (maphash
     (lambda (root run)
       (when (my-ocr-run-pending run)
         (cond
          ((not (get-buffer (my-ocr--buffer-name "review" root)))
           (setf (my-ocr-run-pending run) nil))
          ((my-ocr--showable-p run)
           (my-ocr--show run)
           (throw 'shown t)))))
     my-ocr--runs)))

(defun my-ocr--after-minibuffer ()
  "Show a pending review once the minibuffer is gone."
  (when (cl-loop for run being the hash-values of my-ocr--runs
                 thereis (my-ocr-run-pending run))
    ;; The exit hook runs while the minibuffer is still active.
    (run-at-time 0 nil #'my-ocr--show-pending)))

(add-hook 'persp-switch-hook #'my-ocr--show-pending)
(add-hook 'minibuffer-exit-hook #'my-ocr--after-minibuffer)

(defun my-ocr--sentinel (process _event)
  "Show the review of PROCESS's run once ocr exits.
When the operator is in another perspective or in the minibuffer,
the review opens on the return to the run's perspective."
  (when (memq (process-status process) '(exit signal))
    (let* ((run (process-get process 'my-ocr-run))
           (code (process-exit-status process))
           (output (my-ocr-run-output run))
           (parsed (my-ocr--read-result output))
           (result (car parsed))
           (name (my-project--basename (my-ocr-run-root run))))
      ;; A result that cannot be read stays on disk for inspection.
      (when result
        (ignore-errors (delete-file output)))
      (setf (my-ocr-run-result run) result)
      (my-ocr--log-append
       run (propertize (format "\n[ocr %s with code %d after %s]\n"
                               (if (eq (process-status process) 'signal)
                                   "killed" "exited")
                               code (my-ocr--elapsed run))
                       'face 'shadow))
      (condition-case err
          (cond
           ((not result)
            (my-ocr--report run 'error "ocr: %s failed (exit %d): %s"
                            name code (cdr parsed))
            (when (my-ocr--showable-p run)
              (my-ocr--display-log (my-ocr-run-log run))))
           ((equal (plist-get result :status) "skipped")
            (my-ocr--report run 'warning "ocr: %s skipped: %s"
                            name (plist-get result :message)))
           (t
            (my-ocr--render run)
            (let ((count (length (plist-get result :comments)))
                  (exit (if (zerop code) ""
                          (format " (exit %d, see the log: l)" code))))
              (if (my-ocr--showable-p run)
                  (progn
                    (my-ocr--show run)
                    (my-ocr--report run 'success "ocr: %s: %d finding(s)%s"
                                    name count exit))
                (setf (my-ocr-run-pending run) t)
                (my-ocr--report
                 run 'success "ocr: %s: %d finding(s)%s; the review opens %s"
                 name count exit
                 (if (equal (my-ocr-run-persp run) (my-git--persp-name))
                     "when the minibuffer closes"
                   (format "in workspace %s (or C-c g r v there)"
                           (my-ocr-run-persp run))))))))
        (error
         (my-ocr--report run 'error "ocr: %s: showing the review failed: %s"
                         name (error-message-string err))
         (when (my-ocr--showable-p run)
           (my-ocr--display-log (my-ocr-run-log run)))))
      (force-mode-line-update t))))

;; ------------------------------------------------------------------
;; Log buffer
;; ------------------------------------------------------------------

(defvar-keymap my-ocr-log-mode-map
  :doc "Keymap of `my-ocr-log-mode'."
  "k" #'my-ocr-abort
  "v" #'my-ocr-show-review)

(define-derived-mode my-ocr-log-mode special-mode "ocr-log"
  "Progress log of an open-code-review run.
\\{my-ocr-log-mode-map}"
  (setq-local mode-line-process
              '(:eval (when-let* ((process (get-buffer-process
                                            (current-buffer))))
                        (format ":%s" (process-status process))))))

;; ------------------------------------------------------------------
;; Review buffer
;; ------------------------------------------------------------------

(defvar-local my-ocr--anchors nil
  "Findings of a review buffer: a list of (MARKER . FINDINGS).
MARKER is the beginning of the line they are shown under; the
findings outside the diff sit at `point-min'.")

(defvar-local my-ocr--review-run nil
  "The run shown in a review buffer.")

(defun my-ocr--index-diff ()
  "Index the unified diff in the current buffer.
Return a hash table from (SIDE PATH LINE) to the beginning of the
diff line, SIDE being `new' or `old'."
  (let ((index (make-hash-table :test #'equal))
        file old new old-left new-left)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (cond
         ((and old-left (or (> old-left 0) (> new-left 0)))
          (pcase (char-after)
            (?\s (puthash (list 'new file new) (point) index)
                 (puthash (list 'old file old) (point) index)
                 (cl-incf new) (cl-incf old)
                 (cl-decf new-left) (cl-decf old-left))
            (?+ (puthash (list 'new file new) (point) index)
                (cl-incf new) (cl-decf new-left))
            (?- (puthash (list 'old file old) (point) index)
                (cl-incf old) (cl-decf old-left))
            ;; "\ No newline at end of file" and the like.
            (_ nil)))
         ((looking-at "@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \
\\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@")
          (setq old (string-to-number (match-string 1))
                old-left (if (match-string 2)
                             (string-to-number (match-string 2)) 1)
                new (string-to-number (match-string 3))
                new-left (if (match-string 4)
                             (string-to-number (match-string 4)) 1)))
         ((looking-at "diff --git ")
          (setq file nil old-left nil))
         ((looking-at "--- \"?a/\\(.*?\\)\"?$")
          (setq file (match-string 1)))
         ((looking-at "\\+\\+\\+ \"?b/\\(.*?\\)\"?$")
          (setq file (match-string 1))))
        (forward-line 1)))
    index))

(defun my-ocr--anchor (index finding)
  "Return the diff position of FINDING in INDEX, or nil.
The end line on the new side wins, then any line of the range on the
new side, then the old side (comments on removed code)."
  (let ((path (plist-get finding :path))
        (start (or (plist-get finding :start_line) 0))
        (end (or (plist-get finding :end_line) 0)))
    (when (> end 0)
      (setq start (if (> start 0) (min start end) end))
      (cl-loop for side in '(new old)
               thereis (cl-loop for line downfrom end to start
                                thereis (gethash (list side path line)
                                                 index))))))

(defun my-ocr--severity-face (severity)
  "Return the face of SEVERITY."
  (pcase severity
    ((or "critical" "high") 'error)
    ("medium" 'warning)
    ("low" 'success)
    (_ 'shadow)))

(defun my-ocr--location (finding)
  "Return \"path:start-end\" of FINDING."
  (let ((start (or (plist-get finding :start_line) 0))
        (end (or (plist-get finding :end_line) 0)))
    (cond ((<= end 0) (plist-get finding :path))
          ((or (<= start 0) (= start end))
           (format "%s:%d" (plist-get finding :path) end))
          (t (format "%s:%d-%d" (plist-get finding :path) start end)))))

(defun my-ocr--title (finding)
  "Return \"SEVERITY · category\" of FINDING, or nil."
  (let ((parts (delq nil (list (when-let* ((s (plist-get finding :severity))
                                           ((not (string-empty-p s))))
                                 (upcase s))
                               (plist-get finding :category)))))
    (and parts (string-join parts " · "))))

(defun my-ocr--lines (text)
  "Split TEXT into lines, trailing blank lines dropped."
  (split-string (string-trim-right (or text "")) "\n"))

(defun my-ocr--wrap (text)
  "Return the lines of TEXT, long ones filled."
  (mapcan (lambda (line)
            (if (> (string-width line) my-desktop-ocr-comment-width)
                (split-string (string-fill line my-desktop-ocr-comment-width)
                              "\n")
              (list line)))
          (my-ocr--lines text)))

(defun my-ocr--format-finding (finding)
  "Return the inline box of FINDING, without a final newline."
  (let* ((bar (propertize "  │ " 'face 'shadow))
         (row (lambda (text &optional face)
                (concat bar (if face (propertize text 'face face) text) "\n")))
         (old (plist-get finding :existing_code))
         (new (plist-get finding :suggestion_code))
         (title (my-ocr--title finding)))
    (concat
     (propertize "  ┌─ " 'face 'shadow)
     (when title
       (concat (propertize title 'face (list 'bold (my-ocr--severity-face
                                                    (plist-get finding
                                                               :severity))))
               (propertize " ─ " 'face 'shadow)))
     (propertize (my-ocr--location finding) 'face 'shadow) "\n"
     (mapconcat row (my-ocr--wrap (plist-get finding :content)) "")
     (when (and new (not (string-empty-p (string-trim new))))
       (concat
        (funcall row "")
        (funcall row "Suggested change:" 'bold)
        (when (and old (not (string-empty-p (string-trim old))))
          (mapconcat (lambda (line) (funcall row (concat "- " line)
                                             'diff-removed))
                     (my-ocr--lines old) ""))
        (mapconcat (lambda (line) (funcall row (concat "+ " line)
                                           'diff-added))
                   (my-ocr--lines new) "")))
     (propertize "  └─" 'face 'shadow))))

(defun my-ocr--header (run unanchored)
  "Return the header text of RUN's review, UNANCHORED findings included."
  (let* ((result (my-ocr-run-result run))
         (summary (plist-get result :summary))
         (llm (plist-get result :llm))
         (warnings (plist-get result :warnings))
         (project-summary (plist-get result :project_summary))
         (key (lambda (k) (propertize k 'face 'help-key-binding))))
    (concat
     (propertize "open-code-review" 'face '(bold font-lock-keyword-face))
     "  " (my-ocr--range-label (my-ocr-run-settings run))
     (when llm
       (format "  ·  %s"
               (string-join (delq nil (list (plist-get llm :provider)
                                            (plist-get llm :model)))
                            " / ")))
     "\n"
     (format "Status: %s" (plist-get result :status))
     (when summary
       (format "  ·  %s files  ·  %s comments  ·  %s tokens  ·  %s"
               (plist-get summary :files_reviewed)
               (plist-get summary :comments)
               (plist-get summary :total_tokens)
               (plist-get summary :elapsed)))
     (when (plist-get summary :budget_exceeded)
       (propertize "  ·  token budget exceeded" 'face 'warning))
     "\n"
     (when-let* ((msg (plist-get result :message)))
       (concat msg "\n"))
     (when warnings
       (concat
        (propertize (format "Warnings (%d):\n" (length warnings))
                    'face 'warning)
        (mapconcat (lambda (warning)
                     (format "  %s: %s\n"
                             (or (plist-get warning :file)
                                 (plist-get warning :type))
                             (plist-get warning :message)))
                   warnings "")))
     (when (and project-summary (not (string-empty-p project-summary)))
       (concat (propertize "Summary:\n" 'face 'bold)
               (mapconcat (lambda (line) (concat "  " line "\n"))
                          (my-ocr--wrap project-summary) "")))
     (when-let* ((session (plist-get result :session_id)))
       (propertize (format "Session: %s\n" session) 'face 'shadow))
     (format "%s/%s finding  %s/%s send to agent  %s/%s copy  \
%s source  %s rerun  %s log  %s quit\n"
             (funcall key "n") (funcall key "p") (funcall key "s")
             (funcall key "S") (funcall key "w") (funcall key "W")
             (funcall key "RET") (funcall key "g") (funcall key "l")
             (funcall key "q"))
     (when unanchored
       (concat
        "\n"
        (propertize (format "Findings outside the diff (%d):\n"
                            (length unanchored))
                    'face 'bold)
        (mapconcat #'my-ocr--format-finding unanchored "\n")
        "\n"))
     (propertize (make-string my-desktop-ocr-comment-width ?─)
                 'face 'shadow)
     "\n")))

(defun my-ocr--annotate (run)
  "Add RUN's findings to the current review buffer as overlays."
  (let ((index (my-ocr--index-diff))
        (lines (make-hash-table :test #'eql))
        unanchored)
    (dolist (finding (plist-get (my-ocr-run-result run) :comments))
      (if-let* ((pos (my-ocr--anchor index finding)))
          (push finding (gethash pos lines))
        (push finding unanchored)))
    (setq unanchored (nreverse unanchored))
    (let ((overlay (make-overlay (point-min) (point-min))))
      (overlay-put overlay 'my-ocr t)
      (overlay-put overlay 'before-string (my-ocr--header run unanchored)))
    (when unanchored
      (push (cons (copy-marker (point-min)) unanchored) my-ocr--anchors))
    (maphash
     (lambda (pos findings)
       (setq findings (nreverse findings))
       (save-excursion
         (goto-char pos)
         (let ((overlay (make-overlay (line-end-position) (line-end-position))))
           (overlay-put overlay 'my-ocr t)
           (overlay-put overlay 'after-string
                        (concat "\n" (mapconcat #'my-ocr--format-finding
                                                findings "\n")))))
       (push (cons (copy-marker pos) findings) my-ocr--anchors))
     lines)
    (setq my-ocr--anchors
          (sort my-ocr--anchors (lambda (a b) (< (car a) (car b)))))))

(defun my-ocr--render (run)
  "Render RUN's review into a fresh review buffer and return it."
  (let* ((root (my-ocr-run-root run))
         (name (my-ocr--buffer-name "review" root)))
    (when-let* ((old (get-buffer name)))
      (kill-buffer old))
    (with-current-buffer (get-buffer-create name)
      (insert (my-ocr-run-diff run))
      (setq default-directory root)
      (my-ocr-review-mode)
      (setq my-ocr--root root
            my-ocr--review-run run)
      (my-ocr--annotate run)
      (goto-char (point-min))
      (current-buffer))))

(defvar-keymap my-ocr-review-mode-map
  :doc "Keymap of `my-ocr-review-mode'.
Also overrides `diff-mode-shared-map', the read-only diff keys."
  :parent (make-composed-keymap diff-mode-shared-map diff-mode-map)
  "n" #'my-ocr-next-finding
  "p" #'my-ocr-previous-finding
  "s" #'my-ocr-send-finding
  "S" #'my-ocr-send-all
  "w" #'my-ocr-copy-finding
  "W" #'my-ocr-copy-all
  "g" #'my-ocr-rerun
  "l" #'my-ocr-show-log
  "q" #'my-ocr-quit)

(define-derived-mode my-ocr-review-mode diff-mode "ocr-review"
  "Diff of an open-code-review run with its findings inline.
\\{my-ocr-review-mode-map}"
  (setq buffer-read-only t
        diff-mode-read-only t)
  ;; diff-mode's read-only keys live in a minor mode map, which beats
  ;; the major mode map: put ours in its place.
  (setq-local minor-mode-overriding-map-alist
              (list (cons 'diff-mode-read-only my-ocr-review-mode-map))))

(defun my-ocr--assert-review ()
  "Signal a user error outside a review buffer."
  (unless (derived-mode-p 'my-ocr-review-mode)
    (user-error "Not in an ocr review buffer")))

(defun my-ocr-next-finding (&optional n)
  "Move to the line of the next finding; with N, the Nth one."
  (interactive "p")
  (my-ocr--assert-review)
  (let ((n (or n 1)))
    (if (< n 0)
        (my-ocr-previous-finding (- n))
      (dotimes (_ n)
        (if-let* ((next (seq-find (lambda (a) (> (car a) (line-end-position)))
                                  my-ocr--anchors)))
            (goto-char (car next))
          (user-error "No more findings"))))))

(defun my-ocr-previous-finding (&optional n)
  "Move to the line of the previous finding; with N, the Nth one."
  (interactive "p")
  (my-ocr--assert-review)
  (dotimes (_ (or n 1))
    (if-let* ((previous (seq-find (lambda (a) (< (car a) (line-beginning-position)))
                                  (reverse my-ocr--anchors))))
        (goto-char (car previous))
      (user-error "No previous finding"))))

(defun my-ocr--findings-at-point ()
  "Return the findings shown under the current line."
  (my-ocr--assert-review)
  (or (cdr (seq-find (lambda (a) (= (car a) (line-beginning-position)))
                     my-ocr--anchors))
      (user-error "No finding on this line (n/p move between findings)")))

(defun my-ocr--all-findings ()
  "Return all findings of the current review buffer."
  (my-ocr--assert-review)
  (or (plist-get (my-ocr-run-result my-ocr--review-run) :comments)
      (user-error "ocr found nothing")))

(defun my-ocr--finding-text (finding)
  "Return FINDING as Markdown for an agent prompt."
  (let ((old (plist-get finding :existing_code))
        (new (plist-get finding :suggestion_code))
        (title (my-ocr--title finding)))
    (concat
     (my-ocr--location finding)
     (when title (format " [%s]" title))
     "\n"
     (string-trim (or (plist-get finding :content) "")) "\n"
     (when (and old (not (string-empty-p (string-trim old))))
       (format "\nExisting code:\n```\n%s\n```\n" (string-trim-right old)))
     (when (and new (not (string-empty-p (string-trim new))))
       (format "\nSuggested code:\n```\n%s\n```\n" (string-trim-right new))))))

(defun my-ocr--prompt (findings)
  "Return the agent prompt of FINDINGS."
  (concat
   (format my-desktop-ocr-send-preamble
           (my-ocr--range-label (my-ocr-run-settings my-ocr--review-run)))
   "\n\n"
   (if (cdr findings)
       (let ((i 0))
         (mapconcat (lambda (finding)
                      (format "%d. %s" (cl-incf i)
                              (my-ocr--finding-text finding)))
                    findings "\n"))
     (my-ocr--finding-text (car findings)))))

(defun my-ocr--send (findings)
  "Insert FINDINGS into the project's ACP agent prompt, not submitted."
  (unless (fboundp 'my-dsh-acp--read-running-harness)
    (user-error "ocr: the ACP agents module (desktop-dsh-acp) is not loaded"))
  (let* ((root my-ocr--root)
         (harness (my-dsh-acp--read-running-harness root "Send findings to: "))
         (shell (my-dsh-acp--project-shell root harness)))
    (unless (buffer-live-p shell)
      (user-error "No %s ACP agent in this perspective"
                  (my-dsh-acp--harness-name harness)))
    (agent-shell-insert :text (my-ocr--prompt findings)
                        :shell-buffer shell :no-focus t)
    (message "ocr: %d finding(s) added to the %s prompt (not submitted)"
             (length findings) (my-dsh-acp--harness-name harness))))

(defun my-ocr-send-finding ()
  "Send the findings of the current line to the project's ACP agent."
  (interactive)
  (my-ocr--send (my-ocr--findings-at-point)))

(defun my-ocr-send-all ()
  "Send all findings to the project's ACP agent."
  (interactive)
  (my-ocr--send (my-ocr--all-findings)))

(defun my-ocr-copy-finding ()
  "Copy the findings of the current line as an agent prompt."
  (interactive)
  (let ((findings (my-ocr--findings-at-point)))
    (kill-new (my-ocr--prompt findings))
    (message "ocr: copied %d finding(s)" (length findings))))

(defun my-ocr-copy-all ()
  "Copy all findings as an agent prompt."
  (interactive)
  (let ((findings (my-ocr--all-findings)))
    (kill-new (my-ocr--prompt findings))
    (message "ocr: copied %d finding(s)" (length findings))))

(defun my-ocr-rerun ()
  "Run ocr again with the settings of this review."
  (interactive)
  (my-ocr--assert-review)
  (let ((run my-ocr--review-run))
    ;; Restore first: the log window goes into the restored layout.
    (my-git--restore-layout)
    (my-ocr--start (my-ocr-run-root run) (my-ocr-run-settings run))))

(defun my-ocr-quit ()
  "Quit the review, restoring the layout it replaced."
  (interactive)
  (unless (my-git--restore-layout)
    (quit-window)))

;; ------------------------------------------------------------------
;; Commands on the latest run
;; ------------------------------------------------------------------

(defun my-ocr-show-log ()
  "Show the log of the project's latest ocr run."
  (interactive)
  (let ((run (my-ocr--run (my-ocr--current-root))))
    (unless (and run (buffer-live-p (my-ocr-run-log run)))
      (user-error "No ocr log for this project"))
    (my-ocr--display-log (my-ocr-run-log run))))

(defun my-ocr-show-review ()
  "Show the review of the project's latest finished ocr run."
  (interactive)
  (let ((buffer (get-buffer (my-ocr--buffer-name
                             "review" (my-ocr--current-root)))))
    (unless buffer
      (user-error "No ocr review for this project yet"))
    (when-let* ((run (my-ocr--run (my-ocr--current-root))))
      (setf (my-ocr-run-pending run) nil))
    (my-git--maximize buffer)))

(defun my-ocr-abort ()
  "Abort the project's running ocr review; a second call kills it."
  (interactive)
  (let* ((run (my-ocr--run (my-ocr--current-root)))
         (process (and run (my-ocr-run-process run))))
    (unless (my-ocr--live-p run)
      (user-error "No running ocr review for this project"))
    (if (process-get process 'my-ocr-interrupted)
        (delete-process process)
      (process-put process 'my-ocr-interrupted t)
      (interrupt-process process)
      (message "ocr: interrupted (again to kill)"))))

;; ------------------------------------------------------------------
;; Menu: C-c g r
;; ------------------------------------------------------------------

(defvar my-ocr--settings nil
  "Settings of the next run, edited in `my-ocr-menu'.
A plist (:provider :model :concurrency :budget :mode :from :to); nil
:from / :to use the project defaults.  Kept for the session (D
resets it); :from / :to reset when the project changes.")

(defvar my-ocr--menu-root nil
  "Project root `my-ocr-menu' was opened for.")

(defvar my-ocr--menu-defaults nil
  "Default refs of `my-ocr--menu-root', a plist (:from :to).")

(defvar my-ocr--menu-config nil
  "ocr config read when `my-ocr-menu' was opened.")

(defun my-ocr--defaults ()
  "Return the run settings from the user configuration."
  (list :provider my-desktop-ocr-provider
        :model my-desktop-ocr-model
        :concurrency my-desktop-ocr-concurrency
        :budget my-desktop-ocr-max-tokens-budget
        :mode 'range :from nil :to nil))

(defun my-ocr--get (key)
  "Return setting KEY of the next run."
  (unless my-ocr--settings
    (setq my-ocr--settings (my-ocr--defaults)))
  (plist-get my-ocr--settings key))

(defun my-ocr--put (key value)
  "Set setting KEY of the next run to VALUE."
  (my-ocr--get key)
  (setq my-ocr--settings (plist-put my-ocr--settings key value)))

(defun my-ocr--describe (label value fallback)
  "Menu line LABEL with VALUE, or FALLBACK dimmed when VALUE is nil."
  (format "%-12s %s" label
          (if value
              (propertize (format "%s" value) 'face 'transient-value)
            (propertize fallback 'face 'transient-inactive-value))))

(defun my-ocr--provider ()
  "Return the provider the next run uses, or nil if unknown."
  (or (my-ocr--get :provider)
      (my-ocr--config-provider my-ocr--menu-config)))

(defun my-ocr--read-optional (prompt candidates history)
  "Read a string with PROMPT, completing CANDIDATES; nil when empty."
  (let ((value (string-trim (completing-read prompt candidates nil nil nil
                                             history))))
    (unless (string-empty-p value) value)))

(defvar my-ocr--provider-history nil)
(defvar my-ocr--model-history nil)
(defvar my-ocr--ref-history nil)

(defun my-ocr-set-provider ()
  "Set the provider of the next run (empty: the ocr config's)."
  (interactive)
  (let ((provider (my-ocr--read-optional
                   "ocr provider (empty = ocr config): "
                   (mapcar #'car (my-ocr--config-providers
                                  my-ocr--menu-config))
                   'my-ocr--provider-history)))
    (unless (equal provider (my-ocr--get :provider))
      (my-ocr--put :provider provider)
      ;; The model belongs to the provider.
      (my-ocr--put :model nil))))

(defun my-ocr-set-model ()
  "Set the model of the next run (empty: the provider's default)."
  (interactive)
  (my-ocr--put :model
               (my-ocr--read-optional
                "ocr model (empty = default): "
                (my-ocr--config-models my-ocr--menu-config (my-ocr--provider))
                'my-ocr--model-history)))

(defun my-ocr-set-concurrency ()
  "Set the concurrency of the next run (0: ocr's default)."
  (interactive)
  (let ((n (read-number "Concurrent subtasks (0 = ocr default): "
                        (or (my-ocr--get :concurrency) 0))))
    (my-ocr--put :concurrency (and (> n 0) n))))

(defun my-ocr-set-budget ()
  "Set the total token budget of the next run (0: unlimited)."
  (interactive)
  (let ((n (read-number "Max tokens budget (0 = unlimited): "
                        (or (my-ocr--get :budget) 0))))
    (my-ocr--put :budget (and (> n 0) n))))

(defun my-ocr-toggle-mode ()
  "Switch the next run between a branch range and uncommitted changes."
  (interactive)
  (my-ocr--put :mode (if (eq (my-ocr--get :mode) 'range) 'workspace 'range)))

(defun my-ocr--read-ref (prompt key)
  "Read the ref of setting KEY with PROMPT; empty restores the default."
  (my-ocr--put key (my-ocr--read-optional
                    (format "%s (empty = %s): " prompt
                            (plist-get my-ocr--menu-defaults key))
                    (my-ocr--refs my-ocr--menu-root)
                    'my-ocr--ref-history)))

(defun my-ocr-set-from ()
  "Set the base ref of the reviewed range."
  (interactive)
  (my-ocr--read-ref "From" :from))

(defun my-ocr-set-to ()
  "Set the tip ref of the reviewed range."
  (interactive)
  (my-ocr--read-ref "To" :to))

(defun my-ocr-reset ()
  "Reset the next run's settings to the configured defaults."
  (interactive)
  (setq my-ocr--settings (my-ocr--defaults)))

(defun my-ocr--describe-ref (label key)
  "Menu line LABEL of the ref setting KEY."
  (if (eq (my-ocr--get :mode) 'range)
      (my-ocr--describe label (my-ocr--get key)
                        (format "%s (default)"
                                (plist-get my-ocr--menu-defaults key)))
    (my-ocr--describe label nil "(not used)")))

(defun my-ocr--resolved-settings ()
  "Return the next run's settings with the default refs filled in."
  (let ((settings (copy-sequence my-ocr--settings)))
    (dolist (key '(:from :to) settings)
      (unless (plist-get settings key)
        (setq settings (plist-put settings key (plist-get my-ocr--menu-defaults
                                                          key)))))))

(defun my-ocr-start ()
  "Start an ocr run with the settings of `my-ocr-menu'."
  (interactive)
  (my-ocr--start my-ocr--menu-root (my-ocr--resolved-settings)))

(defun my-ocr--menu-title ()
  "Title of `my-ocr-menu'."
  (let ((run (my-ocr--run my-ocr--menu-root)))
    (concat "open-code-review of "
            (propertize (my-project--basename my-ocr--menu-root)
                        'face 'transient-value)
            (when (my-ocr--live-p run)
              (propertize (format "  (running, %s)" (my-ocr--elapsed run))
                          'face 'warning)))))

(defun my-ocr--has-review-p ()
  "Return non-nil when the menu's project has a review buffer."
  (get-buffer (my-ocr--buffer-name "review" my-ocr--menu-root)))

(defun my-ocr--has-log-p ()
  "Return non-nil when the menu's project has a log buffer."
  (get-buffer (my-ocr--buffer-name "log" my-ocr--menu-root)))

(defun my-ocr--running-p ()
  "Return non-nil when the menu's project has a running review."
  (my-ocr--live-p (my-ocr--run my-ocr--menu-root)))

(transient-define-prefix my-ocr-menu ()
  "open-code-review run: check the settings, C-c RET starts."
  [:description my-ocr--menu-title
   ["Model"
    ("-p" my-ocr-set-provider :transient t
     :description
     (lambda ()
       (my-ocr--describe "Provider" (my-ocr--get :provider)
                         (format "%s (ocr config)"
                                 (or (my-ocr--config-provider
                                      my-ocr--menu-config)
                                     "?")))))
    ("-m" my-ocr-set-model :transient t
     :description
     (lambda ()
       (my-ocr--describe "Model" (my-ocr--get :model)
                         (format "%s (default)"
                                 (or (my-ocr--config-model
                                      my-ocr--menu-config
                                      (my-ocr--provider))
                                     "?")))))]
   ["Limits"
    ("-c" my-ocr-set-concurrency :transient t
     :description
     (lambda () (my-ocr--describe "Concurrency" (my-ocr--get :concurrency)
                                  "ocr default")))
    ("-b" my-ocr-set-budget :transient t
     :description
     (lambda () (my-ocr--describe "Token budget" (my-ocr--get :budget)
                                  "unlimited")))]]
  [["Changes"
    ("-w" my-ocr-toggle-mode :transient t
     :description
     (lambda () (my-ocr--describe "Review"
                                  (if (eq (my-ocr--get :mode) 'range)
                                      "branch range (merge-base)"
                                    "uncommitted changes")
                                  "")))
    ("-f" my-ocr-set-from :transient t
     :description (lambda () (my-ocr--describe-ref "From" :from)))
    ("-t" my-ocr-set-to :transient t
     :description (lambda () (my-ocr--describe-ref "To" :to)))]]
  [["Run"
    ("C-c RET" "Start" my-ocr-start)
    ("D" "Reset to defaults" my-ocr-reset :transient t)]
   ["Latest run"
    ("v" "Show review" my-ocr-show-review :if my-ocr--has-review-p)
    ("l" "Show log" my-ocr-show-log :if my-ocr--has-log-p)
    ("k" "Abort" my-ocr-abort :if my-ocr--running-p)]])

;;;###autoload
(defun my-ocr-review ()
  "Open the open-code-review menu for the current project."
  (interactive)
  (my-ocr--check-executable)
  (let ((root (my-ocr--current-root)))
    (unless (equal root my-ocr--menu-root)
      ;; Refs picked for another project mean nothing here.
      (my-ocr--put :from nil)
      (my-ocr--put :to nil))
    (setq my-ocr--menu-root root
          my-ocr--menu-config (my-ocr--config)
          my-ocr--menu-defaults (list :from (my-ocr--default-from root)
                                      :to (my-ocr--default-to root)))
    (transient-setup 'my-ocr-menu)))

(provide 'desktop-ocr)
;;; desktop-ocr.el ends here
