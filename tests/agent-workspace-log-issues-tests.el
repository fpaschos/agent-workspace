;;; agent-workspace-log-issues-tests.el --- Tests for Agent workspace: where an issue's time goes  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-log-issues.el: an issue's time from a crew's log, split
;; into what went on (a step of the coordinator's, an agent at work, one
;; waiting on its commands, waiting on you, nobody), each second once, the
;; crew closed left out; averaged over the issues whose flow ended.

;;; Code:

(require 'agent-workspace-test-helper)
(require 'agent-workspace-log-issues)

(defun agent-workspace-test-issues--times (lines)
  "The times of LINES, ((TIME KIND . KEYS)...), oldest first, in minutes.
TIME \"10:00\", of 2026-12-18, or \"2026-12-10 10:00\"; for a state, KEYS
\(AGENT ROLE STATE ISSUE), for a step (ISSUE STEP STATE . MORE), for a move
\(ISSUE . MORE); else a plist.  Up to 20:00.
\(ISSUES (PART . MINUTES)...), the longest part first."
  (let* ((at (lambda (time) (float-time (date-to-time (if (length> time 5) time (concat "2026-12-18 " time))))))
         (entries (mapcar (pcase-lambda (`(,time ,kind . ,keys))
                            (append (list :time (funcall at time) :kind kind)
                                    (pcase kind
                                      ('state (list :agent (nth 0 keys) :role (nth 1 keys) :state (nth 2 keys)
                                                    :issue (nth 3 keys)))
                                      ('step (append (list :issue (nth 0 keys) :step (nth 1 keys) :state (nth 2 keys))
                                                     (nthcdr 3 keys)))
                                      ('move (cons :issue keys))
                                      (_ keys))))
                          lines))
         (times (agent-workspace--log-issue-times (reverse entries) (funcall at "20:00"))))
    (should (< (abs (- (or (plist-get times :seconds) 0) (apply #'+ (mapcar #'cdr (plist-get times :parts))))) 0.01))
    (cons (plist-get times :issues)
          (mapcar (lambda (part) (cons (car part) (round (cdr part) 60))) (plist-get times :parts)))))

(defconst agent-workspace-test-issues--one
  '(("09:00" open)
    ("10:00" state "ada" "builder" working "p-1")
    ("10:30" state "ada" "builder" waiting "p-1")
    ("10:50" state "ada" "builder" working "p-1")
    ("11:00" move "p-1" :does on :to "review")
    ("11:00" state "ada" "builder" done nil)
    ("11:05" state "rex" "reviewer" working "p-1")
    ("11:10" state "rex" "reviewer" hand "p-1")
    ("11:12" state "rex" "reviewer" working "p-1")
    ("11:15" move "p-1" :does on :to "merge")
    ("11:15" state "rex" "reviewer" done nil)
    ("11:16" step "p-1" "merge" started)
    ("11:24" step "p-1" "merge" done)
    ("11:24" move "p-1" :does end :outcome "done"))
  "An issue built, reviewed, merged: 84 minutes from its first turn.")

(ert-deftest agent-workspace-log-issues/one-issue ()
  "From its agent's first turn to its flow's end: each part's time, all of
them its time; one whose flow didn't end not counted, nor what's done
after the end."
  (let ((times '(1 ((work . "builder") . 40) ((wait . "builder") . 20) ((work . "reviewer") . 8) (coordinator . 8)
                   (nobody . 6) (you . 2))))
    (should (equal (agent-workspace-test-issues--times agent-workspace-test-issues--one) times))
    (should (equal (agent-workspace-test-issues--times
                    (append agent-workspace-test-issues--one
                            '(("11:30" state "ada" "builder" working "p-2") ("12:00" step "p-1" "merge" done))))
                   times))))

(ert-deftest agent-workspace-log-issues/each-second-once ()
  "Steps that overlap, an agent at work during one, two agents at once: a
minute counts once, for the coordinator's step first, then for work
before a wait."
  (should (equal (agent-workspace-test-issues--times
                  '(("10:00" open)
                    ("10:00" state "ada" "builder" working "p-1")
                    ("10:10" step "p-1" "publish" started)
                    ("10:15" step "p-1" "load" started)
                    ("10:20" step "p-1" "publish" done)
                    ("10:30" step "p-1" "load" done)
                    ("10:40" state "ken" "tester" waiting "p-1")
                    ("10:50" state "ada" "builder" done nil)
                    ("11:00" move "p-1" :does end)))
                 '(1 ((work . "builder") . 30) (coordinator . 20) ((wait . "tester") . 10)))))

(ert-deftest agent-workspace-log-issues/the-crew-closed-left-out ()
  "The hours the crew was closed are none of an issue's time, Emacs stopped
without closing it too (closed from its last line); a step that was on
as it closed ended there."
  (should (equal (agent-workspace-test-issues--times
                  '(("10:00" open)
                    ("10:00" state "ada" "builder" working "p-1")
                    ("10:20" close)
                    ("13:00" open)
                    ("13:00" state "ada" "builder" working "p-1")
                    ("13:10" step "p-1" "merge" started)
                    ;; Emacs stopped after this.
                    ("13:15" usage :agent "ada")
                    ("15:00" open)
                    ("15:05" step "p-1" "merge" started)
                    ("15:10" move "p-1" :does end)))
                 '(1 ((work . "builder") . 30) (coordinator . 10) (nobody . 5)))))

(ert-deftest agent-workspace-log-issues/a-returned-issue ()
  "An issue sent back is one, its builder's two turns added up; one whose
flow ended twice is one too, the time between left out; an agent renamed
meanwhile is one agent."
  (should (equal (agent-workspace-test-issues--times
                  '(("10:00" open)
                    ("10:00" state "ada" "builder" working "p-1")
                    ("10:30" state "ada" "builder" done nil)
                    ("10:30" state "rex" "reviewer" working "p-1")
                    ("10:40" move "p-1" :does back :outcome "changes" :to "build")
                    ("10:40" state "rex" "reviewer" done nil)
                    ("10:40" state "ada" "builder" working "p-1")
                    ("10:45" renamed :agent "bea" :from "ada")
                    ("11:00" state "bea" "builder" done nil)
                    ("11:00" move "p-1" :does end)
                    ("15:00" state "bea" "builder" working "p-1")
                    ("15:20" move "p-1" :does end)))
                 '(1 ((work . "builder") . 70) ((work . "reviewer") . 10)))))

(ert-deftest agent-workspace-log-issues/the-average ()
  "Over the issues whose flow ended these 7 days: not one that ended before
them, one handed back or gone on in another flow, or no agent had; a move
of an older log, which doesn't say what it does, ends it when it leads
nowhere."
  (should (equal (agent-workspace-test-issues--times
                  '(("2026-12-10 10:00" open)
                    ("2026-12-10 10:00" state "ada" "builder" working "p-0")
                    ("2026-12-10 19:00" move "p-0" :does end)
                    ("2026-12-10 19:00" close)
                    ("10:00" open)
                    ("10:00" state "ada" "builder" working "p-1")
                    ("10:10" move "p-1" :from "review" :outcome "merged")
                    ("10:10" state "ada" "builder" working "p-2")
                    ("10:40" move "p-2" :does end)
                    ("10:40" state "ada" "builder" working "p-3")
                    ("10:50" move "p-3" :does hand-back)
                    ("10:50" state "ada" "planner" working "p-4")
                    ("11:50" move "p-4" :does flow)
                    ("11:55" move "p-5" :does end)
                    ("11:56" scaling :action removed :agent "zed")))
                 '(2 ((work . "builder") . 20)))))

(ert-deftest agent-workspace-log-issues/waiting-on-your-answer ()
  "The coordinator's question about an issue waits on you till it's answered
\(the step started again); asked whether to stop a step that goes on, the
step's still."
  (should (equal (agent-workspace-test-issues--times
                  '(("10:00" open)
                    ("10:00" state "ada" "builder" working "p-1")
                    ("10:10" state "ada" "builder" done nil)
                    ("10:10" step "p-1" "merge" started)
                    ("10:20" step "p-1" "merge" asked)
                    ("11:00" step "p-1" "merge" started)
                    ("11:10" step "p-1" "merge" asked :running t)
                    ("11:35" step "p-1" "merge" done)
                    ("11:35" move "p-1" :does end)))
                 '(1 (coordinator . 45) (you . 40) ((work . "builder") . 10)))))

(ert-deftest agent-workspace-log-issues/the-coordinator-s-steps-named ()
  "The coordinator's steps named in the order they're done, each once."
  (let ((entries (reverse (list (list :time 1000 :kind 'open)
                                (list :time 1000 :kind 'state :agent "ada" :role "builder" :state 'working :issue "p-1")
                                (list :time 1100 :kind 'step :issue "p-1" :step "publish" :state "started")
                                (list :time 1200 :kind 'step :issue "p-1" :step "publish" :state "failed")
                                (list :time 1300 :kind 'step :issue "p-1" :step "publish" :state 'started)
                                (list :time 1400 :kind 'step :issue "p-1" :step "publish" :state 'done)
                                (list :time 1400 :kind 'step :issue "p-1" :step "merge" :state 'started)
                                (list :time 1500 :kind 'move :issue "p-1" :does 'end)))))
    (should (equal (plist-get (agent-workspace--log-issue-times entries 2000) :steps) '("publish" "merge")))))

(ert-deftest agent-workspace-log-issues/none ()
  "An empty log, or no flow ended: no issue, no part."
  (should (equal (agent-workspace--log-issue-times nil 1000) '(:issues 0)))
  (should (equal (agent-workspace-test-issues--times (butlast agent-workspace-test-issues--one)) '(0))))

(provide 'agent-workspace-log-issues-tests)

;;; agent-workspace-log-issues-tests.el ends here
