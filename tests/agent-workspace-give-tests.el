;;; agent-workspace-give-tests.el --- Tests for Agent workspace: an issue you give  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-give.el, and issues.el's giving: an issue you give an agent
;; is claimed for it, and gets a fresh session once it rests, in the
;; background, what you type kept (stand-ins: agent-workspace-dispatch-helper.el).

;;; Code:

(require 'agent-workspace-test-helper)
(require 'agent-workspace-dispatch-helper)

;; An older version's, as its test has it.
(declare-function agent-workspace--loop-give-due "agent-workspace-dispatch")

(ert-deftest agent-workspace-give/an-issue-you-give-is-never-taken ()
  "An issue you give a busy agent (t, an offer) is claimed for it in bd at
once, its prompt queued: a looping agent waking doesn't take it, it naps.
Given to another agent then: refused, saying who has it, nothing sent, no
issue noted (doom-pbk.55)."
  (agent-workspace-test-dispatch--with-crew "given"
    (let* ((given (agent-workspace-test-dispatch--issue project "the lexer" "build" 1))
           (ken (agent-workspace-create :role "builder" :name "ken" :kind 'mock))
           (ada (agent-workspace-test-dispatch--create "ada")))
      (agent-workspace-send ken "hold" :submit t)
      (should (agent-workspace-test-dispatch--wait (lambda () (eq (agent-workspace-agent-state ken) 'working))))
      (should (eq (agent-workspace-give-issue ken given "the lexer" "task") 'queued))
      (should (equal (agent-workspace-agent-issue ken) given))
      (let ((issue (let ((default-directory project))
                     (car (json-parse-string (agent-workspace-test-dispatch--run "bd" "show" given "--json")
                                             :object-type 'alist :array-type 'list)))))
        (should (equal (alist-get 'status issue) "in_progress"))
        (should (equal (alist-get 'assignee issue) "ken")))
      ;; A looping builder wakes: nothing for it.
      (agent-workspace-loop-set ada t)
      (agent-workspace-test-dispatch--all-in (list ada) 'nap)
      (agent-workspace-test-dispatch--changed (agent-workspace-agent-project ada) ada)
      (should (eq (agent-workspace-agent-state ada) 'nap))
      (should-not (agent-workspace-agent-issue ada))
      (should-not (agent-workspace-test-dispatch--prompts "ada"))
      ;; Given to her too: refused, saying who has it.
      (agent-workspace-loop-set ada nil)
      (should (agent-workspace-test-dispatch--wait (lambda () (memq (agent-workspace-agent-state ada) '(desk done)))))
      (should (equal (cadr (should-error (agent-workspace-give-issue ada given "the lexer" "task") :type 'user-error))
                     (format "%s not given to ada: issue already claimed by ken" given)))
      (should-not (agent-workspace-agent-issue ada))
      (should-not (agent-workspace-test-dispatch--prompts "ada"))
      (should (equal (agent-workspace-agent-issue ken) given)))))

(ert-deftest agent-workspace-give/an-issue-you-give-gets-a-fresh-session ()
  "An issue you give an agent whose session had a turn: its session starts
again first, fresh, as for one the coordinator gives, the room saying so; a session that
had none is kept. The same issue given back to the session that worked on
it keeps that session, its work there; another issue then, fresh again."
  (agent-workspace-test-dispatch--with-crew "give-fresh"
    (let* ((one (agent-workspace-test-dispatch--issue project "the lexer" "build" 1))
           (two (agent-workspace-test-dispatch--issue project "the parser" "build" 1))
           (three (agent-workspace-test-dispatch--issue project "the docs" "build" 1))
           (ada (agent-workspace-create :role "builder" :name "ada" :kind 'mock))
           (lexer (format "Work on %s: the lexer" one))
           (parser (format "Work on %s: the parser" two)))
      ;; No turn yet: its session kept.
      (should (eq (agent-workspace-give-issue ada one "the lexer" "task") 'sent))
      (agent-workspace-test-dispatch--stop-turn ada)
      (should (equal (agent-workspace-test-dispatch--sessions "ada") (list (list lexer))))
      ;; Its session had a turn: a fresh one.
      (should (eq (agent-workspace-give-issue ada two "the parser" "task") 'sent))
      (agent-workspace-test-dispatch--stop-turn ada)
      (should (equal (agent-workspace-test-dispatch--sessions "ada") (list (list lexer) (list parser))))
      (should (member (cons "restarted" (concat "started again, fresh: given " two))
                      (agent-workspace-test-dispatch--room project "ada")))
      ;; Handed back, then given back to her: the session that worked on it.
      (let ((default-directory project))
        (agent-workspace-test-dispatch--run "bd" "update" two "--status=open" "--assignee="))
      (should (eq (agent-workspace-give-issue ada two "the parser" "task") 'sent))
      (agent-workspace-test-dispatch--stop-turn ada)
      (should (equal (agent-workspace-test-dispatch--sessions "ada") (list (list lexer) (list parser parser))))
      ;; Another issue: fresh again.
      (should (eq (agent-workspace-give-issue ada three "the docs" "task") 'sent))
      (should (agent-workspace-test-dispatch--wait
               (lambda () (equal (agent-workspace-test-dispatch--sessions "ada")
                                 (list (list lexer) (list parser parser)
                                       (list (format "Work on %s: the docs" three))))))))))

(ert-deftest agent-workspace-give/an-issue-given-while-it-works-waits-for-its-turn ()
  "An issue you give an agent at work, its session to start again: `queued',
its turn not cut; once that turn ends, its session starts again and gets
the issue. Another issue given meanwhile: refused, saying which waits. Its
coordinator gives it none meanwhile."
  (agent-workspace-test-dispatch--with-crew "give-working"
    (let* ((one (agent-workspace-test-dispatch--issue project "the lexer" "build" 1))
           (two (agent-workspace-test-dispatch--issue project "close: the parser" "build" 2))
           (ada (agent-workspace-test-dispatch--create "ada"))
           (moves nil)
           (agent-workspace-state-change-functions
            (cons (lambda (agent old new) (when (eq agent ada) (push (cons old new) moves)))
                  agent-workspace-state-change-functions)))
      (agent-workspace-send ada "slow" :submit t)
      (should (agent-workspace-test-dispatch--wait (lambda () (eq (agent-workspace-agent-state ada) 'working))))
      (agent-workspace-loop-set ada t)
      (should (eq (agent-workspace-give-issue ada one "the lexer" "task") 'queued))
      (should (eq (agent-workspace-agent-state ada) 'working))
      (should (= (length (agent-workspace-test-dispatch--sessions "ada")) 1))
      (should (equal (cadr (should-error (agent-workspace-give-issue ada two "close: the parser" "task") :type 'user-error))
                     (format "%s not given to ada: it gets %s once its turn ends, given it already" two one)))
      (should (agent-workspace-test-dispatch--wait
               (lambda () (equal (agent-workspace-test-dispatch--sessions "ada")
                                 (list (list "slow") (list (format "Work on %s: the lexer" one)))))))
      ;; Its turn ended by itself before its session started again.
      (let ((moves (reverse moves)))
        (should-not (member '(working . waking) moves))
        (should (< (cl-position-if (lambda (move) (eq (car move) 'working)) moves)
                   (cl-position-if (lambda (move) (eq (cdr move) 'waking)) moves))))
      (should-not (agent-workspace--given-id ada))
      (agent-workspace-test-dispatch--quiet ada)
      (should (equal (agent-workspace-test-dispatch--status project two) "open")))))

(ert-deftest agent-workspace-give/an-issue-given-keeps-what-s-typed ()
  "An issue you give an agent whose session would start again, with text
typed at its prompt, not sent: refused, saying why, nothing claimed, its
session and the text kept."
  (agent-workspace-test-dispatch--with-crew "give-typed"
    (let* ((one (agent-workspace-test-dispatch--issue project "the lexer" "build" 1))
           (ada (agent-workspace-test-dispatch--create "ada"))
           (buffer (agent-workspace-agent-buffer ada)))
      (agent-workspace-send ada "hello" :submit t)
      (should (agent-workspace-test-dispatch--wait (lambda () (member "hello" (agent-workspace-test-dispatch--prompts "ada")))))
      (should (agent-workspace-test-dispatch--wait (lambda () (memq (agent-workspace-agent-state ada) '(desk done)))))
      (with-current-buffer buffer
        (goto-char (point-max))
        (insert "half a thought"))
      (should (equal (cadr (should-error (agent-workspace-give-issue ada one "the lexer" "task") :type 'user-error))
                     (format "%s not given to ada: its prompt has text typed, not sent, that its fresh session \
would lose: send it or clear it first" one)))
      (should (equal (agent-workspace-test-dispatch--status project one) "open"))
      (should-not (agent-workspace-agent-issue ada))
      (should (eq (agent-workspace-agent-buffer ada) buffer))
      (should (string-suffix-p "half a thought" (with-current-buffer buffer (buffer-string))))
      (should (equal (agent-workspace-test-dispatch--sessions "ada") (list (list "hello")))))))

(ert-deftest agent-workspace-give/given-and-taken-emacs-never-waits-for-bd ()
  "A bd that takes a second: an issue you give, then one the coordinator gives, bd
never waited for, asked to show each once at most.  Meanwhile the agent is
being given it, then waiting for bd; its prompt says its flow, its step and
its worktree of another repository."
  (agent-workspace-test-with-four-starters
    (agent-workspace-test-dispatch--with-crew "background"
      (let ((lib (file-name-as-directory (expand-file-name "awl/background-lib" agent-workspace-test-tmp)))
            (file (expand-file-name ".agent-workspace/roles/tester.md" project))
            (flows '(("check" :name "check"
                      :jobs (("test" :name "test" :role "tester" :outcomes (("ok" . end))))))))
        (when (file-exists-p lib) (delete-directory lib t))
        (make-directory lib t)
        (let ((default-directory lib)) (agent-workspace-test-dispatch--repository))
        (make-directory (file-name-directory file) t)
        (write-region (format "---\nname: tester\ndescription: tests\nlabels: test\nrepositories: lib: %s\n---\nTest.\n" lib)
                      nil file)
        (cl-letf (((symbol-function 'agent-workspace-flows) (lambda (&optional _project) flows)))
          (let ((one (agent-workspace-test-dispatch--issue project "close: the lexer" "test,lib,flow:check" 1))
                (two (agent-workspace-test-dispatch--issue project "close: the parser" "test,lib,flow:check" 2))
                (tia (agent-workspace-create :worker t :name "tia")))
            (agent-workspace-test-dispatch--all-in (list tia) 'desk)
            (agent-workspace-test-dispatch--second
              (let* ((agent-workspace--giving-slow 0.3)
                     (outcome (agent-workspace-test-dispatch--ask tia one "close: the lexer")))
                (should (equal (agent-workspace-state-text tia) (format "being given %s" one)))
                (should-not (agent-workspace-agent-issue tia))
                (should (agent-workspace-test-dispatch--wait
                         (lambda () (equal (agent-workspace-state-text tia) (format "being given %s: waiting for bd" one)))
                         10))
                (should (equal (funcall outcome) '(sent nil))))
              (should (equal (agent-workspace-test-dispatch--closed project one) "closed"))
              (agent-workspace-test-dispatch--all-in (list tia) 'done)
              (agent-workspace-loop-set tia t)
              (should (equal (agent-workspace-test-dispatch--closed project two) "closed"))
              (should-not waited)
              (dolist (id (list one two))
                ;; The test's own, as it waits for each to be closed; and
                ;; one more for the one you give: which role a worker takes.
                (should (= (asked "show" id) (if (equal id one) 2 1)))
                (should (= (asked "history" id) 1))))
            (let ((prompts (agent-workspace-test-dispatch--prompts "tia")))
              (should (= (length prompts) 2))
              (cl-loop for prompt in prompts
                       for id in (list one two)
                       do (should (string-prefix-p (format "Work on %s: close: the " id) prompt))
                       (should (string-search "It's in the flow check, at its step test" prompt))
                       (should (string-search "Its changes to other repositories go in your worktrees of them" prompt))))))))))

(ert-deftest agent-workspace-give/giving-again-meanwhile-does-nothing-twice ()
  "An issue being given: given again to the same agent, or to another one,
refused, as another issue to that agent is, each saying so; the agent
isn't renamed meanwhile.  The first is then given, once."
  (agent-workspace-test-dispatch--with-crew "give-twice"
    (let ((one (agent-workspace-test-dispatch--issue project "the lexer" "build" 1))
          (two (agent-workspace-test-dispatch--issue project "the parser" "build" 1))
          (ada (agent-workspace-test-dispatch--create "ada"))
          (ken (agent-workspace-test-dispatch--create "ken")))
      (agent-workspace-test-dispatch--second
        (let ((outcome (agent-workspace-test-dispatch--ask ada one "the lexer")))
          (cl-flet ((refused (agent id)
                      (cadr (should-error (agent-workspace-give-issue agent id "it" "task" #'ignore) :type 'user-error))))
            (should (equal (refused ada one) (format "%s is being given to ada already" one)))
            (should (equal (refused ken one) (format-message "%s not given to ken: it's being given to ada already" one)))
            (should (equal (refused ada two) (format-message "%s not given to ada: it's being given %s" two one))))
          (should (equal (cadr (should-error (agent-workspace-rename ada "zoe") :type 'user-error))
                         (format "ada is being given %s: rename it in a moment" one)))
          (should (equal (funcall outcome) '(sent nil))))
        (should (= (asked "update" one) 1)))
      (should (agent-workspace-test-dispatch--wait (lambda () (agent-workspace-test-dispatch--prompts "ada"))))
      (should (equal (agent-workspace-test-dispatch--prompts "ada") (list (format "Work on %s: the lexer" one))))
      (should-not (agent-workspace-test-dispatch--prompts "ken"))
      (should (equal (agent-workspace-test-dispatch--holder project two) '("open"))))))

(ert-deftest agent-workspace-give/asleep-or-gone-while-given-an-issue ()
  "An agent put to sleep, killed or removed while it's being given an issue:
not given, said why, the issue open and nobody's again."
  (agent-workspace-test-dispatch--with-crew "give-gone"
    (dolist (case (list (list "ada" #'agent-workspace-sleep "asleep")
                        (list "ken" #'agent-workspace-kill "gone home")
                        (list "liz" (lambda (agent) (agent-workspace-forget agent 'remove)) "gone home")))
      (pcase-let* ((`(,name ,leave ,state) case)
                   (id (agent-workspace-test-dispatch--issue project "the lexer" "build" 1))
                   (agent (agent-workspace-test-dispatch--create name)))
        (agent-workspace-test-dispatch--second
          (let ((outcome (agent-workspace-test-dispatch--ask agent id "the lexer")))
            (funcall leave agent)
            (should (equal (funcall outcome) (list nil (format-message "%s not given to %s: it's %s now" id name state))))))
        (should (agent-workspace-test-dispatch--wait
                 (lambda () (equal (agent-workspace-test-dispatch--holder project id) '("open"))) 20))
        (should-not (agent-workspace-agent-issue agent))
        (should-not (agent-workspace-test-dispatch--prompts name))))))

(ert-deftest agent-workspace-give/asleep-before-it-gets-its-issue ()
  "An issue waiting for its agent's turn to end, for a fresh session, the
agent put to sleep before: given back, the room saying so."
  (agent-workspace-test-dispatch--with-crew "queued-asleep"
    (let ((one (agent-workspace-test-dispatch--issue project "the lexer" "build" 1))
          (ada (agent-workspace-test-dispatch--create "ada")))
      (agent-workspace-send ada "hold" :submit t)
      (should (agent-workspace-test-dispatch--wait (lambda () (eq (agent-workspace-agent-state ada) 'working))))
      (should (eq (agent-workspace-give-issue ada one "the lexer" "task") 'queued))
      (agent-workspace-sleep ada)
      (should (agent-workspace-test-dispatch--wait
               (lambda () (equal (agent-workspace-test-dispatch--holder project one) '("open"))) 20))
      (should-not (agent-workspace-agent-issue ada))
      (should (member (cons "note" (format "gave %s back: put to sleep before it got it" one))
                      (agent-workspace-test-dispatch--room project "ada"))))))

(ert-deftest agent-workspace-give/given-while-you-type-at-its-prompt ()
  "Text you type at an agent's prompt while it's being given an issue is left
as it is, the issue waiting; once it's gone, the issue is sent, alone, in
the same session."
  (agent-workspace-test-dispatch--with-crew "give-typing"
    (let* ((one (agent-workspace-test-dispatch--issue project "the lexer" "build" 1))
           (ada (agent-workspace-create :role "builder" :name "ada" :kind 'mock))
           (buffer (agent-workspace-agent-buffer ada))
           (agent-workspace--given-every 0.2))
      (agent-workspace-test-dispatch--second
        (let ((outcome (agent-workspace-test-dispatch--ask ada one "the lexer")))
          (with-current-buffer buffer
            (goto-char (point-max))
            (insert "half a thought"))
          (should (equal (funcall outcome) '(queued nil)))))
      (agent-workspace-test-dispatch--sleep 0.5)
      (should-not (agent-workspace-test-dispatch--prompts "ada"))
      (with-current-buffer buffer
        (should (string-suffix-p "half a thought" (buffer-string)))
        (delete-region (- (point-max) (length "half a thought")) (point-max)))
      (should (agent-workspace-test-dispatch--wait (lambda () (agent-workspace-test-dispatch--prompts "ada"))))
      (should (equal (agent-workspace-test-dispatch--prompts "ada") (list (format "Work on %s: the lexer" one))))
      (should (eq (agent-workspace-agent-buffer ada) buffer)))))

(ert-deftest agent-workspace-give/given-your-focus-stays ()
  "An issue given with t, its give over, or refused, while you write to
another agent: the selected window, its cursor and what you typed stay;
refused, the room says why.  Its session starts again for it meanwhile."
  (agent-workspace-test-dispatch--with-crew "give-focus"
    (let* ((one (agent-workspace-test-dispatch--issue project "the lexer" "build" 1))
           (two (agent-workspace-test-dispatch--issue project "the parser" "build" 1))
           (ada (agent-workspace-test-dispatch--create "ada"))
           (ken (agent-workspace-test-dispatch--create "ken")))
      (agent-workspace-send ada "hello" :submit t)
      (should (agent-workspace-test-dispatch--wait (lambda () (agent-workspace-test-dispatch--prompts "ada"))))
      (should (agent-workspace-test-dispatch--wait (lambda () (agent-workspace--give-ready-p ada))))
      (agent-workspace-test-frame-size 220 40)
      (agent-workspace-open t)
      (agent-workspace-test-dispatch--second
        (cl-flet ((give (id title)
                    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "ada")))
                      (agent-workspace--issue-give-to project (list :id id :title title :type "task" :status 'ready))))
                  (over ()
                    (should (agent-workspace-test-dispatch--wait (lambda () (not (agent-workspace--giving-id ada))) 30))
                    (agent-workspace-test-dispatch--sleep 0.5)))
          (give one "the lexer")
          (agent-workspace-select ken t)
          (select-window (get-buffer-window (agent-workspace-agent-buffer ken)))
          (set-buffer (agent-workspace-agent-buffer ken))
          (goto-char (point-max))
          (insert "half a thought")
          (backward-char 4)
          (let* ((window (selected-window))
                 (buffer (agent-workspace-agent-buffer ken))
                 (at (point))
                 ;; The stage laid out again as her session starts has new
                 ;; windows: yours is where it was, showing the same.
                 (stays (lambda ()
                          (should (eq (window-buffer (selected-window)) buffer))
                          (should (= (window-point (selected-window)) at))
                          (should (string-suffix-p "half a thought" (with-current-buffer buffer (buffer-string)))))))
            (should (eq (window-buffer window) buffer))
            (over)
            (should (equal (agent-workspace-agent-issue ada) one))
            ;; Its new session's process may be slow to start (a busy machine).
            (should (agent-workspace-test-dispatch--wait
                     (lambda () (= (length (agent-workspace-test-dispatch--sessions "ada")) 2)) 30))
            (funcall stays)
            ;; Refused: another has it.
            (agent-workspace-test-dispatch--stop-turn ada)
            (agent-workspace-test-dispatch--run "bd" "update" two "--status" "in_progress" "--assignee" "zoe")
            (agent-workspace-give-issue ada two "the parser" "task"
                                        (lambda (_how why) (agent-workspace--give-refused ada why)))
            (over)
            (funcall stays)
            (should (member (cons "note" (format "%s not given to ada: issue already claimed by zoe" two))
                            (agent-workspace-test-dispatch--room project "ada")))))))))

(ert-deftest agent-workspace-give/loaded-over-an-older-version ()
  "Loaded into an Emacs whose crew is at work, an older version having the issues
given to agents not at rest: ada still has hers, and the look to come, set
by the older version, runs this one's: she gets it once she rests."
  (agent-workspace-test-with-reset
    (let* ((agent-workspace--crews (make-hash-table :test #'equal))
           (project (agent-workspace--root agent-workspace-test-tmp))
           (buffer (generate-new-buffer "ada · builder"))
           (ada (agent-workspace--make-agent :name "ada" :role "builder" :state 'working :project project
                                             :buffer buffer :issue "demo-1"))
           (given (make-hash-table :test #'eq :weakness 'key))
           (timer (run-at-time 0 nil 'agent-workspace--loop-give-due ada))
           (started nil))
      (puthash project (list ada) agent-workspace--crews)
      (puthash ada (list "demo-1" "the lexer" timer nil nil) given)
      (unwind-protect
          (let ((agent-workspace--given (agent-workspace-test-dispatch--load-over
                                         "agent-workspace-give" 'agent-workspace--given
                                         'agent-workspace--loop-given given 'agent-workspace--loop-give-due)))
            (should (eq agent-workspace--given given))
            (should (equal (agent-workspace--given-id ada) "demo-1"))
            (cl-letf (((symbol-function 'agent-workspace--up-p) (lambda (_agent) t))
                      ((symbol-function 'agent-workspace-live-p) (lambda (_agent) t))
                      ((symbol-function 'agent-workspace--issue-know) (lambda (_agent _id _issue then) (funcall then nil)))
                      ((symbol-function 'agent-workspace--give-start)
                       (lambda (_agent id title &rest _) (push (list id title) started))))
              ;; At work still: it waits.
              (agent-workspace-test-due-timers)
              (should (equal (agent-workspace--given-id ada) "demo-1"))
              (should-not started)
              (setf (agent-workspace-agent-state ada) 'done)
              (funcall 'agent-workspace--loop-give-due ada)
              (should (equal started '(("demo-1" "the lexer"))))
              (should-not (agent-workspace--given-id ada))))
        (cancel-timer timer)
        (agent-workspace-test-dispatch--forget 'agent-workspace--loop-give-due)
        (kill-buffer buffer)))))

(provide 'agent-workspace-give-tests)

;;; agent-workspace-give-tests.el ends here
