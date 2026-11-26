;;; desktop-ocr-tests.el --- ERT tests of the open-code-review runs -*- lexical-binding: t; -*-

;;; Commentary:
;; A fake `ocr' shell script stands in for open-code-review: it logs
;; its arguments, prints progress to stderr and writes a canned JSON
;; result.  Runs in a throwaway Git repository; no network, no LLM.
;;
;;   emacs --batch -L modules -l ert -l tests/desktop-ocr-tests.el \
;;         -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)

(setq native-comp-enable-subr-trampolines nil)

;; desktop-project declares difftastic with :ensure; use the installed
;; packages so nothing is downloaded.
(require 'package)
(setq package-user-dir
      (expand-file-name "../elpa" (file-name-directory
                                   (or load-file-name buffer-file-name))))
(package-initialize)

(add-to-list 'load-path
             (expand-file-name "../modules"
                               (file-name-directory
                                (or load-file-name buffer-file-name))))
(require 'desktop-ocr)

(defconst my-ocr-test--diff
  "diff --git a/a.py b/a.py
index 1111111..2222222 100644
--- a/a.py
+++ b/a.py
@@ -1,3 +1,4 @@
 import os
-x = 1
+x = 2
+y = 3
 print(x)
diff --git a/b.txt b/b.txt
new file mode 100644
--- /dev/null
+++ b/b.txt
@@ -0,0 +1,2 @@
+--- not a header
+second
"
  "A two-file diff; the new file has a line looking like a header.")

(defun my-ocr-test--line-at (pos)
  "Return the text of the line at POS."
  (save-excursion
    (goto-char pos)
    (buffer-substring (line-beginning-position) (line-end-position))))

(ert-deftest my-ocr-index-and-anchor ()
  (with-temp-buffer
    (insert my-ocr-test--diff)
    (let ((index (my-ocr--index-diff)))
      ;; New side: end line wins.
      (should (equal (my-ocr-test--line-at
                      (my-ocr--anchor index '(:path "a.py" :start_line 2
                                              :end_line 3)))
                     "+y = 3"))
      ;; Context lines count on both sides.
      (should (equal (my-ocr-test--line-at
                      (my-ocr--anchor index '(:path "a.py" :start_line 4
                                              :end_line 4)))
                     " print(x)"))
      ;; A "--- " line inside a hunk is content, not a file header.
      (should (equal (my-ocr-test--line-at
                      (my-ocr--anchor index '(:path "b.txt" :start_line 2
                                              :end_line 2)))
                     "+second"))
      ;; Outside the diff, unknown file, or no line: unanchored.
      (should-not (my-ocr--anchor index '(:path "a.py" :start_line 40
                                          :end_line 41)))
      (should-not (my-ocr--anchor index '(:path "c.py" :start_line 1
                                          :end_line 1)))
      (should-not (my-ocr--anchor index '(:path "a.py" :start_line 0
                                          :end_line 0))))))

(ert-deftest my-ocr-command-line ()
  (let ((my-desktop-ocr-executable "ocr")
        (my-desktop-ocr-extra-args '("--effort" "high")))
    (should (equal (my-ocr--command
                    '(:provider "anthropic" :model nil :concurrency 4
                      :budget nil :mode range :from "origin/main"
                      :to "feature")
                    "/tmp/out.json")
                   '("ocr" "--color" "never" "review" "--format" "json"
                     "--output" "/tmp/out.json" "--from" "origin/main"
                     "--to" "feature" "--provider" "anthropic"
                     "--concurrency" "4" "--effort" "high")))
    ;; Uncommitted changes: no range flags.
    (should-not (member "--from"
                        (my-ocr--command '(:mode workspace :from "main")
                                         "/tmp/out.json")))))

(defconst my-ocr-test--result
  "{\"status\": \"success\",
    \"llm\": {\"provider\": \"fake\", \"model\": \"m1\"},
    \"summary\": {\"files_reviewed\": 1, \"comments\": 3,
                  \"total_tokens\": 1234, \"elapsed\": \"3s\"},
    \"comments\": [
      {\"path\": \"a.py\", \"start_line\": 2, \"end_line\": 2,
       \"content\": \"x changed silently\", \"severity\": \"high\",
       \"category\": \"bug\", \"existing_code\": \"x = 2\",
       \"suggestion_code\": \"x = 1\"},
      {\"path\": \"a.py\", \"start_line\": 2, \"end_line\": 2,
       \"content\": \"second note on x\", \"severity\": \"low\"},
      {\"path\": \"zzz.py\", \"start_line\": 1, \"end_line\": 1,
       \"content\": \"elsewhere\", \"severity\": \"medium\"}],
    \"session_id\": \"s-1\"}"
  "Canned ocr JSON result.")

(defun my-ocr-test--git (dir &rest args)
  "Run git ARGS in DIR, failing the test on error."
  (let ((default-directory dir))
    (should (zerop (apply #'call-process "git" nil nil nil
                          "-c" "user.name=t" "-c" "user.email=t@t"
                          "-c" "init.defaultBranch=main" args)))))

(defmacro my-ocr-test--with-repo (&rest body)
  "Run BODY with `root' a repo (main, feature) and a fake ocr.
`argv-file' receives the fake's arguments."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (make-temp-file "ocr-repo-" t)))
          (bin (make-temp-file "ocr-bin-" t))
          (fake (expand-file-name "ocr" bin))
          (result-file (expand-file-name "result.json" bin))
          (argv-file (expand-file-name "argv" bin))
          (my-desktop-ocr-executable fake)
          (my-ocr--runs (make-hash-table :test #'equal))
          (shown nil))
     (unwind-protect
         (progn
           (with-temp-file result-file (insert my-ocr-test--result))
           (with-temp-file fake
             (insert "#!/bin/sh\n"
                     "printf '%s\\n' \"$@\" > " argv-file "\n"
                     "out=\n"
                     "while [ $# -gt 0 ]; do\n"
                     "  [ \"$1\" = --output ] && out=$2\n"
                     "  shift\n"
                     "done\n"
                     "echo '[ocr] reviewing 1 file' >&2\n"
                     "cp " result-file " \"$out\"\n"))
           (set-file-modes fake #o755)
           (my-ocr-test--git root "init" "-q")
           (with-temp-file (expand-file-name "a.py" root)
             (insert "import os\nx = 1\nprint(x)\n"))
           (my-ocr-test--git root "add" ".")
           (my-ocr-test--git root "commit" "-q" "-m" "base")
           (my-ocr-test--git root "checkout" "-q" "-b" "feature")
           (with-temp-file (expand-file-name "a.py" root)
             (insert "import os\nx = 2\nprint(x)\n"))
           (my-ocr-test--git root "commit" "-q" "-am" "change")
           (cl-letf (((symbol-function 'my-git--persp-name) #'ignore)
                     ((symbol-function 'my-git--maximize)
                      (lambda (buffer) (setq shown buffer))))
             ,@body))
       (dolist (buffer (buffer-list))
         (when (string-prefix-p "*ocr-" (buffer-name buffer))
           (let ((kill-buffer-query-functions nil))
             (kill-buffer buffer))))
       (delete-directory root t)
       (delete-directory bin t))))

(defun my-ocr-test--wait (root)
  "Wait until the ocr run of ROOT finished."
  (let ((run (my-ocr--run root)))
    (with-timeout (10 (error "ocr run did not finish"))
      (while (or (process-live-p (my-ocr-run-process run))
                 (not (my-ocr-run-result run)))
        (accept-process-output nil 0.05)))
    run))

(ert-deftest my-ocr-run-renders-review ()
  (my-ocr-test--with-repo
    (should (equal (my-ocr--default-from root) "main"))
    (should (equal (my-ocr--default-to root) "feature"))
    (my-ocr--start root '(:mode range :from "main" :to "feature"
                          :concurrency 2))
    (my-ocr-test--wait root)
    ;; The fake got the range and the JSON output flags.
    (let ((argv (with-temp-buffer
                  (insert-file-contents argv-file)
                  (split-string (buffer-string) "\n" t))))
      (should (member "--from" argv))
      (should (equal (cadr (member "--concurrency" argv)) "2"))
      (should (equal (cadr (member "--format" argv)) "json")))
    ;; Progress went to the log, the review was shown.
    (with-current-buffer (my-ocr--buffer-name "log" root)
      (should (string-match-p "\\[ocr\\] reviewing" (buffer-string))))
    (should (bufferp shown))
    (with-current-buffer shown
      (should (derived-mode-p 'my-ocr-review-mode))
      (should (eq (key-binding "n") #'my-ocr-next-finding))
      ;; Header overlay (with the unanchored finding) + one line overlay
      ;; holding both a.py findings.
      (let ((strings (mapcar (lambda (ov)
                               (or (overlay-get ov 'before-string)
                                   (overlay-get ov 'after-string)))
                             (seq-filter (lambda (ov) (overlay-get ov 'my-ocr))
                                         (overlays-in (point-min)
                                                      (point-max))))))
        (should (= (length strings) 2))
        (should (seq-find (lambda (s) (string-match-p "zzz.py" s)) strings))
        (should (seq-find (lambda (s)
                            (and (string-match-p "x changed silently" s)
                                 (string-match-p "second note" s)
                                 (string-match-p "+ x = 1" s)))
                          strings)))
      ;; n goes from the header to "+x = 2".
      (goto-char (point-min))
      (should (= (length (my-ocr--findings-at-point)) 1))
      (my-ocr-next-finding)
      (should (equal (buffer-substring (line-beginning-position)
                                       (line-end-position))
                     "+x = 2"))
      (should (= (length (my-ocr--findings-at-point)) 2))
      (should-error (my-ocr-next-finding) :type 'user-error)
      ;; Copy: prompt with preamble, range and numbered findings.
      (let ((kill-ring nil))
        (my-ocr-copy-finding)
        (should (string-match-p "main\\.\\.\\.feature" (car kill-ring)))
        (should (string-match-p "^1\\. a\\.py:2 \\[HIGH · bug\\]"
                                (car kill-ring)))
        (should (string-match-p "Suggested code:\n```\nx = 1\n```"
                                (car kill-ring)))))))

(ert-deftest my-ocr-send-uses-project-agent ()
  (my-ocr-test--with-repo
    (my-ocr--start root '(:mode range :from "main" :to "feature"))
    (my-ocr-test--wait root)
    (let (sent)
      (cl-letf (((symbol-function 'my-dsh-acp--read-running-harness)
                 (lambda (r _prompt) (should (equal r root)) 'claude))
                ((symbol-function 'my-dsh-acp--project-shell)
                 (lambda (_r _h) shown))
                ((symbol-function 'my-dsh-acp--harness-name)
                 (lambda (_h) "Claude"))
                ((symbol-function 'agent-shell-insert)
                 (lambda (&rest args) (setq sent args))))
        (with-current-buffer shown
          (my-ocr-send-all)))
      (should (plist-get sent :no-focus))
      (should-not (plist-get sent :submit))
      (should (string-match-p "^3\\. zzz\\.py:1" (plist-get sent :text))))))

(ert-deftest my-ocr-unreadable-result-is-reported-in-log ()
  (let ((my-ocr-test--result "{\"status\": \"success\", \"comments\": ["))
    (my-ocr-test--with-repo
      (my-ocr--start root '(:mode range :from "main" :to "feature"))
      (let ((run (my-ocr--run root)))
        (with-timeout (10 (error "ocr run did not finish"))
          (while (not (memq (process-status (my-ocr-run-process run))
                            '(exit signal)))
            (accept-process-output nil 0.05)))
        (accept-process-output nil 0.1)
        (should-not shown)
        (with-current-buffer (my-ocr-run-log run)
          (should (string-match-p "failed (exit 0): cannot parse"
                                  (buffer-string))))
        ;; The broken result stays for inspection.
        (should (file-exists-p (my-ocr-run-output run)))
        (delete-file (my-ocr-run-output run))))))

(ert-deftest my-ocr-deferred-review-opens-on-return ()
  ;; Loaded first: a later `require' would replace the stub below.
  (require 'notifications)
  (my-ocr-test--with-repo
    (let ((persp "ws") notified)
      (cl-letf (((symbol-function 'my-git--persp-name) (lambda () persp))
                ((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                ((symbol-function 'notifications-notify)
                 (lambda (&rest args) (setq notified args))))
        (my-ocr--start root '(:mode range :from "main" :to "feature"))
        ;; The operator moved to another perspective meanwhile.
        (setq persp "other")
        (let ((run (my-ocr-test--wait root)))
          (should-not shown)
          (should (my-ocr-run-pending run))
          (should (string-match-p "3 finding(s); the review opens in \
workspace ws" (plist-get notified :body)))
          (with-current-buffer (my-ocr-run-log run)
            (should (string-match-p "opens in workspace ws" (buffer-string))))
          ;; Another perspective: still waiting.
          (my-ocr--show-pending)
          (should-not shown)
          ;; Back in the run's perspective: it opens, once.
          (setq persp "ws")
          (my-ocr--show-pending)
          (should (eq shown (get-buffer (my-ocr--buffer-name "review" root))))
          (should-not (my-ocr-run-pending run)))))))

(ert-deftest my-ocr-refuses-empty-range ()
  (my-ocr-test--with-repo
    (should-error (my-ocr--start root '(:mode range :from "feature"
                                        :to "feature"))
                  :type 'user-error)
    (should-error (my-ocr--start root '(:mode range :from "nope"
                                        :to "feature"))
                  :type 'user-error)))

(provide 'desktop-ocr-tests)
;;; desktop-ocr-tests.el ends here
