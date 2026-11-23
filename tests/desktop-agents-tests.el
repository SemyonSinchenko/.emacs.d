;;; desktop-agents-tests.el --- ERT tests of the agents sidebar -*- lexical-binding: t; -*-

;;; Commentary:
;; agent-shell and perspective.el are stubbed; no agents needed.
;;
;;   emacs --batch -L modules -l ert -l tests/desktop-agents-tests.el \
;;         -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)

(setq native-comp-enable-subr-trampolines nil)

(add-to-list 'load-path
             (expand-file-name "../modules"
                               (file-name-directory
                                (or load-file-name buffer-file-name))))
(require 'desktop-agents)

(defvar persp-mode)

(defmacro my-agents-test--with-shells (spec &rest body)
  "Run BODY with stub shells from SPEC: (NAME STATUS PERSPECTIVE...).
STATUS is an `agent-shell-status' value or `init' while starting.
BUFFERS is bound to an alist of NAME to buffer."
  (declare (indent 1))
  `(let* ((spec ,spec)
          (buffers (mapcar (lambda (s)
                             (cons (car s) (generate-new-buffer (car s))))
                           spec))
          (persp-mode t)
          (my-agents--folded nil)
          (old-features features)
          (status-of (lambda (buffer)
                       (nth 1 (assoc (car (rassq buffer buffers)) spec)))))
     ;; `features' is set, not let-bound: a let in this file binds it
     ;; lexically, and `featurep' would not see the stub feature.
     (push 'agent-shell features)
     (unwind-protect
         (cl-letf (((symbol-function 'agent-shell-buffers)
                    (lambda () (reverse (mapcar #'cdr buffers))))
                   ((symbol-function 'agent-shell-initialized-p)
                    (lambda (&rest args)
                      (not (eq (funcall status-of (plist-get args :shell-buffer))
                               'init))))
                   ((symbol-function 'agent-shell-status)
                    (lambda (&rest args)
                      (funcall status-of (plist-get args :shell-buffer))))
                   ((symbol-function 'persp-names)
                    (lambda ()
                      (sort (delete-dups
                             (copy-sequence
                              (apply #'append
                                     (mapcar (lambda (s) (nthcdr 2 s)) spec))))
                            #'string<)))
                   ((symbol-function 'persp-get-buffers)
                    (lambda (name)
                      (delq nil
                            (mapcar (lambda (s)
                                      (when (member name (nthcdr 2 s))
                                        (cdr (assoc (car s) buffers))))
                                    spec)))))
           ,@body)
       (setq features old-features)
       (mapc (lambda (b) (kill-buffer (cdr b))) buffers))))

(defun my-agents-test--names (group)
  "Return the shell names of GROUP, a tree element."
  (mapcar (lambda (entry) (nth 1 entry)) (cdr group)))

(ert-deftest my-agents-tree-groups-by-perspective ()
  (my-agents-test--with-shells '(("b-shell" busy "one")
                                 ("a-shell" ready "one")
                                 ("c-shell" blocked "two")
                                 ("both" ready "one" "two")
                                 ("loose" ready))
    (let ((tree (my-agents--tree)))
      (should (equal (mapcar #'car tree) '("one" "two" "(none)")))
      ;; Sorted by name, so rows do not jump with buffer recency.
      (should (equal (my-agents-test--names (assoc "one" tree))
                     '("a-shell" "b-shell" "both")))
      (should (equal (my-agents-test--names (assoc "two" tree))
                     '("both" "c-shell")))
      (should (equal (my-agents-test--names (assoc "(none)" tree))
                     '("loose"))))))

(ert-deftest my-agents-status-maps-agent-shell-states ()
  (my-agents-test--with-shells '(("r" busy "p") ("i" ready "p")
                                 ("b" blocked "p") ("s" init "p"))
    (should (eq (my-agents--status (cdr (assoc "r" buffers))) 'running))
    (should (eq (my-agents--status (cdr (assoc "i" buffers))) 'idle))
    (should (eq (my-agents--status (cdr (assoc "b" buffers))) 'blocked))
    (should (eq (my-agents--status (cdr (assoc "s" buffers))) 'starting))))

(ert-deftest my-agents-tree-is-empty-before-agent-shell-loads ()
  (should-not (featurep 'agent-shell))
  (cl-letf (((symbol-function 'agent-shell-buffers)
             (lambda () (error "Must not load agent-shell"))))
    (should-not (my-agents--tree))))

(ert-deftest my-agents-worst-status-prefers-blocked ()
  (should (eq (my-agents--worst-status
               '((x "x" idle) (y "y" blocked) (z "z" running)))
              'blocked))
  (should (eq (my-agents--worst-status '((x "x" idle) (z "z" running)))
              'running)))

(ert-deftest my-agents-line-aligns-sign-from-the-right-edge ()
  (let* ((my-desktop-agents-sign-columns 3)
         (line (my-agents--line "  ├─" 5 "name" 'default 'running
                                '("p" nil) 30))
         (sign-pos (string-match "🟢" line))
         (stretch (get-text-property (1- sign-pos) 'display line)))
    (should (equal stretch '(space :align-to (- right 3))))
    (should (equal (get-text-property 4 'display line)
                   '(space :align-to 5)))
    (should (equal (get-text-property 0 'my-agents-node line) '("p" nil)))))

(ert-deftest my-agents-line-truncates-long-names ()
  (let* ((my-desktop-agents-sign-columns 3)
         (line (my-agents--line "  ├─" 5 (make-string 50 ?x) 'default 'idle
                                '("p" nil) 20)))
    (should (string-search "…" line))
    (should (< (length line) 30))))

(ert-deftest my-agents-elide-keeps-head-and-tail ()
  (should (equal (my-agents--elide "short" 10) "short"))
  (let ((s (my-agents--elide "Claude MAS implementer Agent @ spark-connect" 19)))
    (should (= (string-width s) 19))
    (should (string-prefix-p "Claude MAS" s))
    (should (string-suffix-p "onnect" s)))
  ;; Wide characters never overflow the room.
  (should (<= (string-width (my-agents--elide "日本語日本語日本語日本語" 9)) 9)))

(ert-deftest my-agents-folded-group-shows-count-and-worst-sign ()
  (let* ((my-agents--folded '("p"))
         (my-desktop-agents-sign-columns 3)
         (b (generate-new-buffer "x"))
         (lines (my-agents--group-lines
                 (list "p" (list b "x" 'idle) (list b "y" 'blocked)) 30)))
    (unwind-protect
        (progn
          (should (= (length lines) 1))
          (should (string-search "p (2)" (car lines)))
          (should (string-search "🟡" (car lines))))
      (kill-buffer b))))

(ert-deftest my-agents-last-child-gets-the-corner ()
  (let* ((my-agents--folded nil)
         (b (generate-new-buffer "x"))
         (lines (my-agents--group-lines
                 (list "p" (list b "x" 'idle) (list b "y" 'idle)) 30)))
    (unwind-protect
        (progn
          (should (string-prefix-p "  ├─" (nth 1 lines)))
          (should (string-prefix-p "  └─" (nth 2 lines))))
      (kill-buffer b))))

(ert-deftest my-agents-persp-switch-reapplies-the-state ()
  (let (called)
    (cl-letf (((symbol-function 'my-agents--display)
               (lambda () (push 'display called)))
              ((symbol-function 'my-agents--delete-window)
               (lambda () (push 'delete called))))
      (let ((my-agents--enabled t))
        (my-agents--after-persp-switch))
      (let ((my-agents--enabled nil))
        (my-agents--after-persp-switch)))
    (should (equal called '(delete display)))))

(provide 'desktop-agents-tests)
;;; desktop-agents-tests.el ends here
