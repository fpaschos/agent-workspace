;;; agent-workspace-worktree-borrow-tests.el --- Tests for Agent workspace: a worktree of yours, borrowed  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-worktree-borrow.el: an issue's branch checked out in a
;; worktree of yours, borrowed for it once you agree (c, t): its agent's session
;; there, the folder never switched, moved, locked or removed; handed back
;; as the issue leaves the agent; kept across a restart.  Stand-ins:
;; agent-workspace-coordinator-dispatch-helper.el.

;;; Code:

(require 'agent-workspace-test-helper)
(require 'agent-workspace-coordinator-dispatch-helper)

(defmacro agent-workspace-test-borrow (name answer &rest body)
  "BODY in a new project NAME, an issue's branch in a worktree of yours.
`id', the issue; `branch', its branch; `yours', that worktree, with a commit
and a change not committed; ANSWER, what you answer (`asked': the
questions); `said', the messages."
  (declare (indent 2))
  `(agent-workspace-test-dispatch--with-crew ,name
     (let* ((id (agent-workspace-test-dispatch--issue project "the lexer" "build" 1))
            (branch (agent-workspace-issue-branch id "task" "the lexer"))
            (yours (file-name-as-directory
                    (concat (file-truename (directory-file-name project)) "-yours")))
            (asked nil)
            (said nil)
            (message (symbol-function 'message)))
       (ignore branch asked said)
       (when (file-exists-p yours) (delete-directory yours t))
       (agent-workspace-test-dispatch--run "git" "worktree" "add" "-q" "-b" branch (directory-file-name yours) "HEAD")
       (let ((default-directory yours))
         (write-region "done\n" nil "lexer" nil 'silent)
         (agent-workspace-test-dispatch--run "git" "add" "lexer")
         (agent-workspace-test-dispatch--run "git" "commit" "-q" "-m" "yours")
         (write-region "half\n" nil "wip" nil 'silent))
       (let ((before (agent-workspace-test-borrow--state project yours)))
         (cl-letf (((symbol-function 'y-or-n-p) (lambda (prompt) (push prompt asked) ,answer))
                   ((symbol-function 'message)
                    (lambda (format &rest args)
                      (when format (push (apply #'format-message format args) said))
                      (apply message format args))))
           ,@body)
         ;; Whatever happened, yours is as it was.
         (should (equal (agent-workspace-test-borrow--state project yours) before))))))

(defun agent-workspace-test-borrow--state (project dir)
  "What must stay of DIR, a worktree of PROJECT.
Its entry in git's list (its folder, branch, lock), its files not committed,
its reflog, the agent its branch is noted as."
  (let ((default-directory project))
    (list (seq-find (lambda (worktree) (equal (plist-get worktree :dir) dir)) (agent-workspace--worktrees project))
          (agent-workspace--changes dir)
          (let ((default-directory dir)) (agent-workspace-test-dispatch--run "git" "reflog"))
          (agent-workspace--branch-notes project (list (agent-workspace--worktree-head dir))))))

(defun agent-workspace-test-borrow--in (agent dir)
  "Wait for AGENT's session, awake, to run in DIR."
  (should (agent-workspace-test-dispatch--wait
           (lambda ()
             (and (agent-workspace-live-p agent)
                  (equal (buffer-local-value 'default-directory (agent-workspace-agent-buffer agent)) dir)))
           20))
  (should (equal (agent-workspace-agent-folder agent) dir)))

(defun agent-workspace-test-borrow--new (id)
  "What c does on the issue ID, the agent named ada: the agent."
  (cl-letf (((symbol-function 'agent-workspace-read-role) (lambda (&rest _) "builder"))
            ((symbol-function 'agent-workspace-read-name) (lambda (&rest _) "ada")))
    (agent-workspace-new nil "builder" id "the lexer" "task")))

(defun agent-workspace-test-borrow--prompted (agent id)
  "Wait for AGENT's turn on issue ID, then end it."
  (should (agent-workspace-test-dispatch--wait
           (lambda () (seq-some (lambda (prompt) (string-prefix-p (format "Work on %s" id) prompt))
                                (agent-workspace-test-dispatch--prompts (agent-workspace-agent-name agent))))
           20))
  (agent-workspace-test-dispatch--stop-turn agent))

(defun agent-workspace-test-borrow--freed-by (text yours)
  "Non-nil if TEXT has both commands that free the branch in YOURS."
  (let ((dir (agent-workspace--shell-quote (abbreviate-file-name (directory-file-name yours)))))
    (and (string-search (format "git -C %s switch --detach" dir) text)
         (string-search (format "git worktree remove %s" dir) text))))

;; ====== BORROWED ======

(ert-deftest agent-workspace-worktree-borrow/made-for-its-issue ()
  "c on an issue whose branch is in a worktree of yours: asked, naming both;
yes: its session starts there, told so, its own worktree at rest.  The issue
closed: back in its own, fresh.  Then forgotten: yours is still there."
  (agent-workspace-test-borrow "borrow-new" t
    (let ((ada (agent-workspace-test-borrow--new id)))
      (should (= (length asked) 1))
      (should (string-search branch (car asked)))
      (should (string-search (abbreviate-file-name (directory-file-name yours)) (car asked)))
      (should (string-search "1 change not committed" (car asked)))
      (agent-workspace-test-borrow--prompted ada id)
      (agent-workspace-test-borrow--in ada yours)
      (should (agent-workspace-borrowing-p ada))
      (should (equal (agent-workspace-agent-branch ada) branch))
      (should (equal (agent-workspace--worktree-head (agent-workspace-agent-worktree ada)) "agent/ada"))
      (should (string-search (directory-file-name yours) (agent-workspace--borrow-context ada)))
      (should (string-search "wip" (agent-workspace--borrow-context ada)))
      ;; A prompt of yours there makes no branch.
      (agent-workspace-send ada "slow down" :submit t)
      (agent-workspace-test-dispatch--stop-turn ada)
      (should (equal (agent-workspace-agent-branch ada) branch))
      ;; Closed: no longer its.
      (agent-workspace--note-issue ada nil)
      (agent-workspace-test-borrow--in ada (agent-workspace-agent-worktree ada))
      (should-not (agent-workspace-borrowing-p ada))
      (should (equal (agent-workspace-agent-branch ada) "agent/ada"))
      (should-not (agent-workspace--borrow-context ada))
      (agent-workspace-forget ada 'remove)
      (should-not (file-exists-p (expand-file-name ".agent-shell/worktrees/ada" project))))))

(ert-deftest agent-workspace-worktree-borrow/forgotten-while-it-borrows ()
  "Forgotten in a worktree of yours, whatever its own holds: yours stays, its
branch too; the issue is given back."
  (agent-workspace-test-borrow "borrow-forgotten" t
    (let ((ada (agent-workspace-test-borrow--new id)))
      (agent-workspace-test-borrow--prompted ada id)
      (agent-workspace-forget ada 'remove)
      (should (agent-workspace-test-dispatch--wait
               (lambda () (equal (agent-workspace-test-dispatch--status project id) "open")) 20))
      (should (equal (agent-workspace--branches project) (list "main" branch))))))

(ert-deftest agent-workspace-worktree-borrow/its-branch-merged ()
  "Its branch merged (M) while it borrows: the branch and yours stay."
  (agent-workspace-test-borrow "borrow-merged" t
    (let ((ada (agent-workspace-test-borrow--new id)))
      (agent-workspace-test-borrow--prompted ada id)
      (should (agent-workspace-merge ada branch))
      (should (file-exists-p (expand-file-name "lexer" project)))
      (should (member branch (agent-workspace--branches project)))
      ;; Its issue closed by the merge: seen as the issues are next fetched.
      (should (agent-workspace-test-dispatch--wait
               (lambda () (equal (agent-workspace-test-dispatch--status project id) "closed")) 20))
      (agent-workspace--issues-mine-h project (list :started (1+ (float-time)) :issues nil))
      (agent-workspace-test-borrow--in ada (agent-workspace-agent-worktree ada)))))

(ert-deftest agent-workspace-worktree-borrow/given-to-one-there ()
  "Given to an agent that's there (t, an offer): asked too, naming it; its
session starts again in yours, though it had no turn; its own worktree, on
another branch, rests.  Killed: the issue given back, it starts again in its
own."
  (agent-workspace-test-borrow "borrow-given" t
    (let ((ada (agent-workspace-create :role "builder" :name "ada" :kind 'mock))
          (how nil))
      (should (agent-workspace-test-dispatch--wait (lambda () (eq (agent-workspace-agent-state ada) 'desk)) 20))
      (agent-workspace--branch-switch ada "question")
      (let ((borrow (agent-workspace--borrow-ask project id "task" "the lexer" ada)))
        (should (string-search "Let ada borrow it" (car asked)))
        (agent-workspace-give-issue ada id "the lexer" "task" (lambda (given why) (setq how (list given why))) borrow))
      (should (agent-workspace-test-dispatch--wait (lambda () how) 20))
      (should (equal how '(sent nil)))
      (agent-workspace-test-borrow--prompted ada id)
      (agent-workspace-test-borrow--in ada yours)
      (should (equal (agent-workspace--worktree-head (agent-workspace-agent-worktree ada)) "agent/ada"))
      (agent-workspace-kill ada)
      (should-not (agent-workspace-borrowing-p ada))
      (agent-workspace-wake ada)
      (agent-workspace-test-borrow--in ada (agent-workspace-agent-worktree ada)))))

(ert-deftest agent-workspace-worktree-borrow/asleep-and-awake ()
  "Asleep, then awake: in yours still.  Asleep, you took the branch back: in
its own worktree, the issue's branch opened there as its next turn starts."
  (agent-workspace-test-borrow "borrow-asleep" t
    (let ((ada (agent-workspace-test-borrow--new id)))
      (agent-workspace-test-borrow--prompted ada id)
      (agent-workspace-sleep ada)
      (should (equal (agent-workspace-agent-folder ada) yours))
      (agent-workspace-wake ada)
      (agent-workspace-test-borrow--in ada yours)
      (agent-workspace-sleep ada)
      (let ((default-directory yours))
        (agent-workspace-test-dispatch--run "git" "switch" "-q" "--detach"))
      (agent-workspace-wake ada)
      (agent-workspace-test-borrow--in ada (agent-workspace-agent-worktree ada))
      (should (equal (agent-workspace-agent-issue ada) id))
      (agent-workspace-send ada "go on" :submit t)
      (agent-workspace-test-dispatch--stop-turn ada)
      (should (equal (agent-workspace--worktree-head (agent-workspace-agent-worktree ada)) branch))
      ;; As it was, for the look at the end.
      (agent-workspace-forget ada 'keep)
      (let ((default-directory (agent-workspace-agent-worktree ada)))
        (agent-workspace-test-dispatch--run "git" "switch" "-q" "--detach"))
      (setq before (agent-workspace-test-borrow--state project yours)))))

(ert-deftest agent-workspace-worktree-borrow/after-a-restart ()
  "Its crew started again from crew.json: in yours still, though no issue is
noted yet.  The issues fetched, the issue still its: it stays; no longer:
back in its own."
  (agent-workspace-test-borrow "borrow-restart" t
    (let ((ada (agent-workspace-test-borrow--new id)))
      (agent-workspace-test-borrow--prompted ada id)
      (agent-workspace-crew-save project)
      (agent-workspace-close project)
      (clrhash agent-workspace--borrows)
      (clrhash agent-workspace--borrow-sessions)
      (should (agent-workspace--crew-start project))
      (let ((again (agent-workspace-agent "ada" project)))
        (should-not (eq again ada))
        (agent-workspace-test-borrow--in again yours)
        (should (string-search "wip" (agent-workspace--borrow-context again)))
        (should (agent-workspace-test-dispatch--wait (lambda () (eq (agent-workspace-agent-state again) 'desk)) 20))
        (agent-workspace--issues-mine-h
         project (list :started (1+ (float-time)) :issues (list (list :id id :status 'doing :assignee "ada"))))
        (should (agent-workspace--borrowed again))
        (agent-workspace--issues-mine-h
         project (list :started (1+ (float-time)) :issues (list (list :id id :status 'ready :assignee nil))))
        (agent-workspace-test-borrow--in again (agent-workspace-agent-worktree again))))))

(ert-deftest agent-workspace-worktree-borrow/its-changes ()
  "What it hasn't committed there is looked for as in its own worktree; what
you had there before isn't its."
  (agent-workspace-test-borrow "borrow-changes" t
    (let* ((ada (agent-workspace-test-borrow--new id))
           (changes (lambda () (agent-workspace--git-run (agent-workspace--issue-changes-steps ada id t) project))))
      (agent-workspace-test-borrow--prompted ada id)
      (should-not (funcall changes))
      (write-region "x\n" nil (expand-file-name "parser" yours) nil 'silent)
      (should (equal (funcall changes) (list (list yours "parser"))))
      (delete-file (expand-file-name "parser" yours)))))

;; ====== NOT BORROWED ======

(ert-deftest agent-workspace-worktree-borrow/you-say-no ()
  "No: nothing is made, the issue is nobody's, and you're told both commands
that free the branch, in the echo area and the room."
  (agent-workspace-test-borrow "borrow-no" nil
    (let ((why (cadr (should-error (agent-workspace-test-borrow--new id) :type 'user-error))))
      (should (= (length asked) 1))
      (should (agent-workspace-test-borrow--freed-by why yours))
      (should (string-search why (with-temp-buffer
                                   (insert-file-contents
                                    (expand-file-name ".agent-shell/agent-workspace/room.jsonl" project))
                                   (buffer-string)))))
    (should-not (agent-workspace-agents project))
    (should-not (agent-workspace--name-left-p project "ada"))
    (should (equal (agent-workspace-test-dispatch--holder project id) '("open")))))

(ert-deftest agent-workspace-worktree-borrow/not-asked-nothing-left ()
  "Made from Lisp, nobody asked, waited for or not: refused with both
commands, the issue given back, and neither its folder nor its branch left."
  (agent-workspace-test-borrow "borrow-lisp" (error "Asked")
    (cl-flet ((nothing-left (name)
                (should-not (agent-workspace-agents project))
                (should (agent-workspace-test-dispatch--wait
                         (lambda () (not (agent-workspace--name-left-p project name))) 20))
                (should (agent-workspace-test-dispatch--wait
                         (lambda () (equal (agent-workspace-test-dispatch--holder project id) '("open"))) 20))))
      (let ((why nil))
        (agent-workspace-create :role "builder" :name "ada" :issue id :issue-title "the lexer" :issue-type "task"
                                :then (lambda (_agent failed) (setq why (or failed t))))
        (should (agent-workspace-test-dispatch--wait (lambda () why) 20))
        (should (agent-workspace-test-borrow--freed-by why yours))
        (nothing-left "ada"))
      (should (agent-workspace-test-borrow--freed-by
               (cadr (should-error (agent-workspace-create :role "builder" :name "ken" :issue id
                                                           :issue-title "the lexer" :issue-type "task")
                                   :type 'user-error))
               yours))
      (nothing-left "ken"))))

(ert-deftest agent-workspace-worktree-borrow/never-the-coordinator ()
  "The coordinator never borrows, nor asks: it gives the issue back, its
reason naming the folder and how to free the branch."
  (agent-workspace-test-borrow "borrow-loop" (error "Asked")
    (let ((ada (agent-workspace-test-dispatch--create "ada"))
          (why nil))
      (cl-letf* ((failed (symbol-function 'agent-workspace--dispatch-failed))
                 ((symbol-function 'agent-workspace--dispatch-failed)
                  (lambda (agent text &rest more) (push text why) (apply failed agent text more))))
        (agent-workspace-loop-set ada t)
        (should (agent-workspace-test-dispatch--wait (lambda () why) 20))
        (agent-workspace-loop-set ada nil))
      (should (string-search (format "%s is checked out in" branch) (car (last why))))
      (should (agent-workspace-test-borrow--freed-by (car (last why)) yours))
      (should-not (agent-workspace-borrowing-p ada))
      (should-not (agent-workspace-test-dispatch--prompts "ada")))))

(ert-deftest agent-workspace-worktree-borrow/never-the-main-checkout ()
  "The branch in your main checkout: never offered, only told how to free it;
git can't remove that one.  Nor a worktree another agent works in."
  (agent-workspace-test-borrow "borrow-main" t
    (let ((other (agent-workspace-test-dispatch--issue project "the parser" "build" 1)))
      (agent-workspace-test-dispatch--run "git" "switch" "-q" "-c" (concat "task/" other))
      (let ((why (cadr (should-error (agent-workspace--borrow-ask project other "task" "the parser") :type 'user-error))))
        (should-not asked)
        (should (string-search "switch --detach" why))
        (should-not (string-search "worktree remove" why)))
      (agent-workspace-test-dispatch--run "git" "switch" "-q" "main"))
    (let ((ada (agent-workspace-test-borrow--new id)))
      (agent-workspace-test-borrow--prompted ada id)
      (should (string-search "which ada still works in"
                             (cadr (should-error (agent-workspace--borrow-ask project id "task" "the lexer")
                                                 :type 'user-error)))))
    ;; No branch of it anywhere: nothing to ask.
    (should-not (agent-workspace--borrow-ask project "demo-none" "task" "None"))))

(ert-deftest agent-workspace-worktree-borrow/a-wrong-entry ()
  "crew.json's borrowed: read as written; a wrong one said."
  (should-not (agent-workspace--borrow-entry-problem nil))
  (should-not (agent-workspace--borrow-entry-problem '(:issue "a" :dir "/x/" :branch "b" :changes ["c"])))
  (should (agent-workspace--borrow-entry-problem "x"))
  (should (agent-workspace--borrow-entry-problem '(:issue "a" :dir 3 :branch "b"))))

(provide 'agent-workspace-worktree-borrow-tests)

;;; agent-workspace-worktree-borrow-tests.el ends here
