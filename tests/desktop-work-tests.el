;;; desktop-work-tests.el --- ERT tests of the work items -*- lexical-binding: t; -*-

;;; Commentary:
;; Work items in a throwaway work file and Git repository; agent-shell,
;; the harness prompts and the session start are stubbed.  No agents,
;; no network.
;;
;;   emacs --batch -L modules -l ert -l tests/desktop-work-tests.el \
;;         -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)

(setq native-comp-enable-subr-trampolines nil)

(eval-and-compile
  (add-to-list 'load-path
               (expand-file-name "../modules"
                                 (file-name-directory
                                  (or load-file-name buffer-file-name
                                      default-directory)))))

;; desktop-dsh-acp installs agent-shell when it is missing; tests must
;; not touch the network, so pretend it is installed and skip loading.
(eval-and-compile
  (cl-letf (((symbol-function 'package-installed-p) (lambda (&rest _) nil))
            ((symbol-function 'package-refresh-contents) #'ignore)
            ((symbol-function 'package-install)
             (lambda (&rest _) (error "No network in tests"))))
    (require 'desktop-work)))

(defun my-work-test--git (dir &rest args)
  "Run git ARGS in DIR."
  (let ((default-directory dir)
        (process-environment
         (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                   "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                 process-environment)))
    (apply #'call-process "git" nil nil nil args)))

(defun my-work-test--repo (branch)
  "Return a fresh Git repository checked out on BRANCH."
  (let ((root (file-name-as-directory (make-temp-file "work-repo" t))))
    (my-work-test--git root "init" "-q" "-b" "main")
    (with-temp-file (expand-file-name "a.txt" root) (insert "a\n"))
    (my-work-test--git root "add" "a.txt")
    (my-work-test--git root "commit" "-q" "-m" "init")
    (unless (equal branch "main")
      (my-work-test--git root "switch" "-q" "-c" branch))
    root))

(defmacro my-work-test--with-file (content &rest body)
  "Run BODY with a work file holding CONTENT (nil: no file yet)."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "work-file" t))
          (my-desktop-work-file (expand-file-name "work.org" dir))
          (my-desktop-work-fetch-pr nil)
          (my-work--show-done nil)
          (my-work--project-filter nil))
     (when ,content
       (with-temp-file my-desktop-work-file (insert ,content)))
     (unwind-protect
         (progn ,@body)
       (when-let* ((buffer (find-buffer-visiting my-desktop-work-file)))
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-directory dir t))))

(defun my-work-test--item (root branch &optional extra)
  "Return the Org text of an item of BRANCH in ROOT, with EXTRA body."
  (format "* WIP %s
:PROPERTIES:
:PROJECT:  %s
:BRANCH:   %s
:END:
%s
" branch root branch (or extra "")))

(defconst my-work-test--header
  "#+TODO: WIP(w) REVIEW(r) | MERGED(m)\n\n")

(defun my-work-test--text ()
  "Return the saved text of the work file."
  (with-temp-buffer
    (insert-file-contents my-desktop-work-file)
    (buffer-string)))

;; ------------------------------------------------------------------
;; Names
;; ------------------------------------------------------------------

(ert-deftest my-work-title-from-branch ()
  (should (equal (my-work--title-from-branch "feature/lbug-query")
                 "lbug query"))
  (should (equal (my-work--title-from-branch "fix_stats.overflow")
                 "fix stats overflow"))
  (should (equal (my-work--tag "/home/u/.emacs.d/") "_emacs_d"))
  (should (equal (my-work--pr-label "https://github.com/o/r/pull/42") "#42")))

(ert-deftest my-work-new-file-gets-states ()
  (my-work-test--with-file nil
    (my-work--ensure-file)
    (should (string-match-p "^#\\+TODO: WIP(w) .* | MERGED(m) DROPPED(d)$"
                            (my-work-test--text)))))

;; ------------------------------------------------------------------
;; The work file
;; ------------------------------------------------------------------

(ert-deftest my-work-items-parse-and-get-ids ()
  (my-work-test--with-file
      (concat my-work-test--header
              (my-work-test--item "/tmp/p/" "feat/a" "\nThe note.\nMore.")
              "* MERGED done thing
:PROPERTIES:
:PROJECT:  /tmp/p/
:BRANCH:   feat/b
:PR:       https://x/pull/7
:END:
* Not an item
")
    (let ((items (my-work--items)))
      (should (= (length items) 2))
      (should (equal (plist-get (car items) :note) "The note."))
      (should (equal (plist-get (car items) :state) "WIP"))
      (should (equal (plist-get (cadr items) :pr) "https://x/pull/7"))
      (should (plist-get (cadr items) :done))
      (should (cl-every (lambda (item) (plist-get item :id)) items))
      ;; The new IDs were saved.
      (should (= 2 (cl-count-if (lambda (line) (string-prefix-p ":ID:" line))
                                (split-string (my-work-test--text) "\n")))))))

(ert-deftest my-work-add-session-builds-the-list ()
  (my-work-test--with-file
      (concat my-work-test--header
              (my-work-test--item "/tmp/p/" "feat/a" "Note.")
              "\n"
              (my-work-test--item "/tmp/p/" "feat/b"))
    (let ((id (plist-get (car (my-work--items)) :id)))
      (should (my-work--add-session id 'claude "s-1" "Claude: …"))
      (should (my-work--add-session id 'codex "s-2" "Codex: [x] y"))
      (should-not (my-work--add-session id 'claude "s-1" "again"))
      (let* ((items (my-work--items))
             (sessions (plist-get (car items) :sessions)))
        (should (equal (mapcar (lambda (s) (plist-get s :id)) sessions)
                       '("s-1" "s-2")))
        (should (equal (plist-get (cadr sessions) :label) "Codex: (x) y"))
        (should (eq (plist-get (car sessions) :harness) 'claude))
        ;; The note and the next item are untouched.
        (should (equal (plist-get (car items) :note) "Note."))
        (should-not (plist-get (cadr items) :sessions)))
      (my-work--set-session-label "s-1" "Claude: Fix the bug")
      (should (string-match-p
               "^\\*\\* Sessions\n- \\[.*\\] \\[\\[acp:claude:s-1\\]\\[Claude: Fix the bug\\]\\]\n- .*acp:codex:s-2"
               (my-work-test--text))))))

(ert-deftest my-work-unsaved-edits-are-not-saved ()
  (my-work-test--with-file
      (concat my-work-test--header (my-work-test--item "/tmp/p/" "feat/a"))
    (let ((id (plist-get (car (my-work--items)) :id)))
      (with-current-buffer (my-work--buffer)
        (goto-char (point-max))
        (insert "user typing")
        (my-work--add-session id 'claude "s-1" "Claude: …")
        (should (buffer-modified-p)))
      (should-not (string-match-p "s-1" (my-work-test--text))))))

;; ------------------------------------------------------------------
;; Filing shells
;; ------------------------------------------------------------------

(defmacro my-work-test--with-shell (root &rest body)
  "Run BODY with SHELL, a buffer whose directory is ROOT."
  (declare (indent 1))
  `(let ((shell (generate-new-buffer "shell")))
     (unwind-protect
         (progn (with-current-buffer shell
                  (setq default-directory ,root))
                ,@body)
       (kill-buffer shell))))

(ert-deftest my-work-shell-goes-to-current-branch ()
  (let ((root (my-work-test--repo "feat/a")))
    (my-work-test--with-file
        (concat my-work-test--header
                (my-work-test--item root "feat/b") "\n"
                (my-work-test--item root "feat/a"))
      (my-work-test--with-shell root
        (let ((item (my-work--file-shell shell 'claude "s-1")))
          (should (equal (plist-get item :branch) "feat/a"))
          (should (equal (buffer-local-value 'my-work-id shell)
                         (plist-get item :id)))
          (should (buffer-local-value 'my-work--needs-title shell))
          (should (equal (mapcar (lambda (i) (length (plist-get i :sessions)))
                                 (my-work--items))
                         '(0 1))))))
    (delete-directory root t)))

(ert-deftest my-work-shell-of-a-known-session-stays ()
  (let ((root (my-work-test--repo "feat/a")))
    (my-work-test--with-file
        (concat my-work-test--header
                (my-work-test--item root "feat/a") "\n"
                (my-work-test--item root "feat/b"))
      (let ((b-id (plist-get (cadr (my-work--items)) :id)))
        (my-work--add-session b-id 'codex "s-old" "Codex: x")
        (my-work-test--with-shell root
          ;; A resume of feat/b's session while feat/a is checked out.
          (should (equal (plist-get (my-work--file-shell shell 'codex "s-old")
                                    :id)
                         b-id))
          (should (equal (buffer-local-value 'my-work-id shell) b-id))
          (should-not (plist-get (car (my-work--items)) :sessions)))))
    (delete-directory root t)))

(ert-deftest my-work-shell-follows-its-work-id ()
  (let ((root (my-work-test--repo "main")))
    (my-work-test--with-file
        (concat my-work-test--header (my-work-test--item root "feat/x"))
      (let ((id (plist-get (car (my-work--items)) :id)))
        (my-work-test--with-shell root
          (with-current-buffer shell (setq my-work-id id))
          (should (my-work--file-shell shell 'dsh "s-1"))
          (should (equal (plist-get (car (plist-get (car (my-work--items))
                                                    :sessions))
                                    :id)
                         "s-1")))))
    (delete-directory root t)))

(ert-deftest my-work-shell-without-item-is-left ()
  (let ((root (my-work-test--repo "feat/z")))
    (my-work-test--with-file
        (concat my-work-test--header (my-work-test--item root "feat/a"))
      (my-work-test--with-shell root
        (should-not (my-work--file-shell shell 'claude "s-1"))
        (should-not (buffer-local-value 'my-work-id shell))
        (should-not (plist-get (car (my-work--items)) :sessions))))
    (delete-directory root t)))

(ert-deftest my-work-owned-shells-are-ignored ()
  (cl-letf (((symbol-function 'my-dsh-acp--buffer-harness)
             (lambda (_) 'claude))
            ((symbol-function 'agent-shell-session-id)
             (lambda (&rest _) "s-1"))
            ((symbol-function 'my-work--file-shell)
             (lambda (&rest _) (error "Filed an owned shell"))))
    (my-work-test--with-shell temporary-file-directory
      (with-current-buffer shell (setq my-dsh-acp-owner 'mas))
      (should-not (my-work--on-session shell)))))

(ert-deftest my-work-first-turn-titles-the-link ()
  (let ((root (my-work-test--repo "feat/a"))
        (transcript (make-temp-file "transcript" nil ".md")))
    (with-temp-file transcript
      (insert "---\nagent: \"Claude ACP\"\nsession_id: \"s-1\"\n---\n\n"
              "# Agent Shell Transcript\n\n## User (2026-12-02 10:00:00)\n\n"
              "Fix the overflow\n"))
    (my-work-test--with-file
        (concat my-work-test--header (my-work-test--item root "feat/a"))
      (my-work-test--with-shell root
        (my-work--file-shell shell 'claude "s-1")
        (with-current-buffer shell
          (setq-local agent-shell--transcript-file transcript))
        (my-work--on-turn shell)
        (should-not (buffer-local-value 'my-work--needs-title shell))
        (should (equal (plist-get (car (plist-get (car (my-work--items))
                                                  :sessions))
                                  :label)
                       "Claude: Fix the overflow"))))
    (delete-file transcript)
    (delete-directory root t)))

;; ------------------------------------------------------------------
;; New work
;; ------------------------------------------------------------------

(ert-deftest my-work-capture-files-and-starts ()
  (let ((root (my-work-test--repo "feature/lbug-query"))
        started)
    (my-work-test--with-file nil
      (cl-letf (((symbol-function 'my-dsh-acp--project-root) (lambda () root))
                ((symbol-function 'my-work--start-session)
                 (lambda (item) (push item started))))
        (my-work-new)
        (insert "100% about the graph")
        (org-capture-finalize)
        (should (= (length started) 1))
        (let ((item (car (my-work--items))))
          (should (equal (plist-get item :heading) "lbug query"))
          (should (equal (plist-get item :state) "WIP"))
          (should (equal (plist-get item :branch) "feature/lbug-query"))
          (should (equal (plist-get item :note) "100% about the graph"))
          (should (equal (plist-get (car started) :id) (plist-get item :id))))
        ;; Aborted capture: nothing filed, nothing started.
        (my-work-test--git root "switch" "-q" "-c" "feat/other")
        (my-work-new)
        (org-capture-kill)
        (should (= (length started) 1))
        (should (= (length (my-work--items)) 1))))
    (delete-directory root t)))

(ert-deftest my-work-new-on-base-branch-creates-one ()
  (let ((root (my-work-test--repo "main")))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "feat/new")))
      (should (equal (my-work--read-branch root) "feat/new"))
      (should (equal (my-work--branch root) "feat/new")))
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "")))
      (my-work-test--git root "switch" "-q" "main")
      (should (equal (my-work--read-branch root) "main")))
    (delete-directory root t)))

;; ------------------------------------------------------------------
;; Entering an item
;; ------------------------------------------------------------------

(ert-deftest my-work-enter-switches-a-clean-tree ()
  (let ((root (my-work-test--repo "feat/a")))
    (my-work-test--git root "switch" "-q" "-c" "feat/b")
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
      (my-work--enter (list :project root :branch "feat/a"))
      (should (equal (my-work--branch root) "feat/a")))
    (delete-directory root t)))

(ert-deftest my-work-enter-warns-on-a-dirty-tree ()
  (let ((root (my-work-test--repo "feat/a")))
    (my-work-test--git root "switch" "-q" "-c" "feat/b")
    (with-temp-file (expand-file-name "a.txt" root) (insert "changed\n"))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil))
              ((symbol-function 'y-or-n-p)
               (lambda (&rest _) (error "Offered a switch on a dirty tree"))))
      (should-error (my-work--enter (list :project root :branch "feat/a"))
                    :type 'user-error)
      (should (equal (my-work--branch root) "feat/b")))
    (delete-directory root t)))

(ert-deftest my-work-link-resumes-in-the-item ()
  (let (resumed)
    (my-work-test--with-file
        (concat my-work-test--header
                (my-work-test--item "/tmp/p/" "feat/a"
                                    "** Sessions\n- [[acp:claude:s-1][x]]"))
      (cl-letf (((symbol-function 'my-work--resume)
                 (lambda (item session) (push (list item session) resumed))))
        (with-current-buffer (my-work--buffer)
          (goto-char (point-min))
          (search-forward "acp:claude")
          (org-open-at-point)))
      (should (equal resumed
                     '(((:project "/tmp/p/" :branch "feat/a")
                        (:harness claude :id "s-1"))))))))

;; ------------------------------------------------------------------
;; Dashboard
;; ------------------------------------------------------------------

(ert-deftest my-work-dashboard-rows ()
  (let ((transcript (make-temp-file "transcript" nil ".md")))
    (my-work-test--with-file
        (concat my-work-test--header
                (my-work-test--item "/tmp/" "feat/a" "Note A.")
                "* MERGED old\n:PROPERTIES:\n:PROJECT: /tmp/\n:BRANCH: feat/old\n:END:\n"
                "* REVIEW b\n:PROPERTIES:\n:PROJECT: /tmp/\n:BRANCH: feat/b\n"
                ":PR: https://g/o/r/pull/42\n:END:\n")
      (let ((id (plist-get (car (my-work--items)) :id)))
        (my-work--add-session id 'claude "s-1" "Claude: x")
        (cl-letf (((symbol-function 'my-dsh-acp--sessions)
                   (lambda (_root)
                     (list (list :id "s-1" :file transcript)))))
          (with-temp-buffer
            (my-work-list-mode)
            (let ((rows (my-work--list-entries)))
              (should (equal (mapcar (lambda (row) (aref (cadr row) 2)) rows)
                             '("feat/a" "feat/b")))
              (should (equal (aref (cadr (car rows)) 3) "1"))
              (should (equal (aref (cadr (car rows)) 4) "0m"))
              (should (equal (aref (cadr (car rows)) 6) "Note A."))
              (should (equal (aref (cadr (cadr rows)) 5) "#42"))
              ;; Most recent activity sorts first.
              (should (my-work--newer-p (car rows) (cadr rows))))
            (let ((my-work--show-done t))
              (should (= (length (my-work--list-entries)) 3)))))))
    (delete-file transcript)))

(provide 'desktop-work-tests)
;;; desktop-work-tests.el ends here
