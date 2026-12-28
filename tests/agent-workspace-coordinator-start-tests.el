;;; agent-workspace-coordinator-start-tests.el --- Tests for Agent workspace: an agent started on its issue  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-coordinator-start.el: an issue claimed for it gets its
;; branch, a fresh session, and its prompt (stand-ins:
;; agent-workspace-coordinator-dispatch-helper.el).

;;; Code:

(require 'agent-workspace-test-helper)
(require 'agent-workspace-coordinator-dispatch-helper)

(ert-deftest agent-workspace-coordinator-start/a-take-holds-emacs-little ()
  "ada, looping, takes an issue, her session started again: the crew's
windows laid out once at most (once, her pane open; not at all, folded, her
bar where it was), the role files checked once, no process of the system
asked for one by one; the session she had ended, with what it started
outside its process group."
  (agent-workspace-test-dispatch--with-crew "take-once"
    (agent-workspace-test-frame-size 220 40)
    (let* ((agent-workspace-exit-timeout 1)
           ;; However slow the machine: a second's check lasts the take.
           (agent-workspace--roles-fresh 600)
           (ada (agent-workspace-test-dispatch--create "ada"))
           (ken (agent-workspace-test-dispatch--create "ken"))
           (counts nil) (within nil))
      (unwind-protect
          (cl-letf* ((take (symbol-function 'agent-workspace--start-issue-opened))
                     ((symbol-function 'agent-workspace--start-issue-opened)
                      (lambda (&rest args)
                        (setq within t counts nil)
                        (unwind-protect (apply take args) (setq within nil)))))
            (cl-flet ((counted (name)
                        (let ((function (symbol-function name)))
                          (lambda (&rest args)
                            (when within (push name counts))
                            (apply function args))))
                      (count (name) (seq-count (lambda (each) (eq each name)) counts)))
              (cl-letf (((symbol-function 'agent-workspace--stack) (counted 'agent-workspace--stack))
                        ((symbol-function 'agent-workspace--roles-check) (counted 'agent-workspace--roles-check))
                        ((symbol-function 'agent-workspace--process-table) (counted 'agent-workspace--process-table)))
                (agent-workspace-open t)
                (dolist (case (list (list ada 1) (list ken 0)))
                  (pcase-let ((`(,open ,stacks) case)
                              (app (agent-workspace--app project)))
                    ;; A turn, its command left running outside its group.
                    (agent-workspace-send ada "child" :submit t)
                    (should (agent-workspace-test-dispatch--wait
                             (lambda () (seq-some (lambda (entry) (plist-get entry :child))
                                                  (agent-workspace-test-dispatch--log-entries)))))
                    (agent-workspace-interrupt ada)
                    (agent-workspace-test-dispatch--all-in (list ada) 'desk)
                    (agent-workspace-select open t)
                    (should (eq (agent-workspace--app-open app) open))
                    (let* ((old (agent-workspace-agent-buffer ada))
                           (pids (seq-keep (lambda (entry) (or (plist-get entry :pid) (plist-get entry :child)))
                                           (seq-filter (lambda (entry) (equal (plist-get entry :agent) "ada"))
                                                       (agent-workspace-test-dispatch--log-entries))))
                           (id (agent-workspace-test-dispatch--issue project "hold: it" "build" 1)))
                      ;; The cursor in the open pane: it stays there.
                      (select-window (get-buffer-window (agent-workspace-agent-buffer open)))
                      (agent-workspace-loop-set ada t)
                      (should (agent-workspace-test-dispatch--wait
                               (lambda () (and (equal (agent-workspace-agent-issue ada) id)
                                               (eq (agent-workspace-agent-state ada) 'working)))))
                      (should-not (buffer-live-p old))
                      (should (= (count 'agent-workspace--stack) stacks))
                      (should (= (count 'agent-workspace--roles-check) 1))
                      (should (= (count 'agent-workspace--process-table) 0))
                      ;; Drawn as it is now: her new session, or her bar.
                      (should (get-buffer-window (if (eq open ada) (agent-workspace-agent-buffer ada)
                                                   (agent-workspace--bar-buffer ada))))
                      (should (eq (window-buffer (selected-window)) (agent-workspace-agent-buffer open)))
                      (should (agent-workspace-test-dispatch--wait
                               (lambda () (not (seq-some (lambda (pid)
                                                           (when-let* ((attributes (process-attributes pid)))
                                                             (not (member (alist-get 'state attributes) '("Z" "X")))))
                                                         pids)))
                               20))
                      (agent-workspace-loop-set ada nil)
                      (agent-workspace-interrupt ada)
                      (agent-workspace-test-dispatch--all-in (list ada) 'desk)
                      (agent-workspace-test-dispatch--quiet ada)
                      (agent-workspace-test-dispatch--run "bd" "close" id "--force")
                      (agent-workspace--note-issue ada nil)
                      (ignore-errors (delete-file agent-workspace-test-dispatch--log))))))))
        (agent-workspace--close-app project)))))

(ert-deftest agent-workspace-coordinator-start/a-message-while-its-processes-are-listed ()
  "A message sent to ada, looping, once her issue's branch is open but her
session's processes still being listed: worked on in a branch of its own,
the issue not hers meanwhile, then taken on its branch."
  (agent-workspace-test-dispatch--with-crew "take-listed"
    (let* ((ada (agent-workspace-test-dispatch--create "ada"))
           (id nil) (listing nil)
           (then (symbol-function 'agent-workspace--processes-then)))
      ;; A turn had, for her session to be started again; still at rest.
      (agent-workspace-branch-quiet ada "slow")
      (agent-workspace-send ada "slow" :submit t)
      (agent-workspace-interrupt ada)
      (should (agent-workspace-test-dispatch--wait
               (lambda () (memq (agent-workspace-agent-state ada) '(done desk)))))
      (should (equal (agent-workspace-agent-branch ada) "agent/ada"))
      (setq id (agent-workspace-test-dispatch--issue project "hold: it" "build" 1))
      (cl-letf (((symbol-function 'agent-workspace--processes-then)
                 (lambda (function)
                   (setq listing t)
                   (let ((agent-workspace--background-ps
                          '("sh" "-c" "sleep 1; ps -A -o pid= -o ppid=")))
                     (funcall then function)))))
        (agent-workspace-loop-set ada t)
        (should (agent-workspace-test-dispatch--wait (lambda () listing)))
        (should (agent-workspace--issue-branch-p
                 (agent-workspace--worktree-head (agent-workspace-agent-worktree ada)) id))
        (agent-workspace-send ada "look around" :submit t)
        (should-not (agent-workspace-agent-issue ada))
        (should (string-prefix-p "look" (agent-workspace--worktree-head (agent-workspace-agent-worktree ada))))
        (should (string-prefix-p "look" (agent-workspace-agent-branch ada)))
        (should (agent-workspace-test-dispatch--wait
                 (lambda () (and (equal (agent-workspace-agent-issue ada) id)
                                 (eq (agent-workspace-agent-state ada) 'working)))
                 30)))
      (should (agent-workspace--issue-branch-p (agent-workspace-agent-branch ada) id)))))

(ert-deftest agent-workspace-coordinator-start/a-branch-for-each-issue ()
  "Each issue it takes gets its branch in its worktree (TYPE/ID, from the
main branch) before its prompt comes; one left holding nothing, deleted.
Its worktree with changes not committed: a failure, nothing claimed; three
in a row, stuck, saying why."
  (agent-workspace-test-dispatch--with-crew "branches"
    (let* ((one (agent-workspace-test-dispatch--issue project "close: one" "build" 1))
           (two (agent-workspace-test-dispatch--issue project "close: two" "build" 2))
           (ada (agent-workspace-test-dispatch--create "ada"))
           (dir (agent-workspace-agent-worktree ada))
           (branches (lambda () (let ((default-directory project))
                                  (agent-workspace-test-dispatch--run "git" "branch" "--format=%(refname:short)")))))
      (agent-workspace-loop-set ada t)
      (agent-workspace-test-dispatch--all-in (list ada) 'nap 90)
      (should (equal (cl-loop for entry in (agent-workspace-test-dispatch--log-entries)
                              when (and (equal (plist-get entry :agent) "ada") (plist-get entry :branch))
                              collect (plist-get entry :branch))
                     (list (concat "task/" one) (concat "task/" two "-two"))))
      (should (equal (agent-workspace-agent-branch ada) (concat "task/" two "-two")))
      (should (equal (string-trim (let ((default-directory dir)) (agent-workspace-test-dispatch--run "git" "branch" "--show-current")))
                     (concat "task/" two "-two")))
      (should-not (string-search (concat "task/" one) (funcall branches)))
      ;; Changes left in its worktree: no issue claimed.
      (write-region "half\n" nil (expand-file-name "wip" dir))
      (let ((three (agent-workspace-test-dispatch--issue project "close: three" "build" 2)))
        (agent-workspace--beads-changed (agent-workspace-agent-project ada))
        (should (agent-workspace-test-dispatch--wait (lambda () (agent-workspace--dispatch-get ada :stopped))))
        (should (eq (agent-workspace-agent-state ada) 'stuck))
        (should (string-match-p (concat "\\`stopped looping, 3 failures in a row: ada has changes not committed, on task/"
                                        (regexp-quote two))
                                (agent-workspace-agent-error ada)))
        (should (equal (agent-workspace-test-dispatch--status project three) "open"))
        (should (= (length (agent-workspace-test-dispatch--prompts "ada")) 2))))))

(provide 'agent-workspace-coordinator-start-tests)

;;; agent-workspace-coordinator-start-tests.el ends here
