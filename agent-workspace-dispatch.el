;;; agent-workspace-dispatch.el --- The coordinator gives out the ready issues  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Yorgos S.

;; Author: Yorgos S.  <https://github.com/smyrgeorge>
;; Assisted-by: Claude:claude-opus-5-6
;; URL: https://github.com/smyrgeorge/agent-workspace

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; The coordinator gives out the ready issues: each to a free agent of its
;; role whose loop is on, claimed as that agent (BEADS_ACTOR), then started on
;; it, on its branch, in a fresh session (start-issue.el).  An agent never
;; looks for its next issue itself.  Which goes to which is
;; `agent-workspace-coordinator-match's to say (coordinator.el).
;;
;; Its loop is a switch, L.  On, the coordinator may give the agent issues; off,
;; it gets only what you give it (t: give.el, claimed by the coordinator too).
;; On for a new agent whose role has labels, in a project whose issues Beads
;; tracks (`agent-workspace-loop', agent-workspace.el: said in the room as it
;; joins).  A crew started again from crew.json brings an agent whose loop is on
;; back awake (one put to sleep stays asleep); with `agent-workspace-loop' nil,
;; asleep: reopening never starts work by itself, waking it does.
;;
;; Free: at rest (at the desk, done or napping), nothing queued for it, and no
;; issue in progress of its own (bd): the one it had is closed, or handed over.
;; A turn that ended with its issue still in progress is done, and gets
;; nothing: reminded once to say how its part ended, then you're asked
;; (unfinished.el).  A raised hand isn't at rest (free.el).  One being removed
;; isn't free from the moment that's accepted (coordinator-agents.el).
;;
;; A LOOK.  One at a time in a project, for all its free agents: bd's issues in
;; progress (whose are they), then its ready ones; which goes to whom; git
;; asked whether each can have its branch, and worked out again if not; then
;; each claimed, one after the other.  Emacs waits for none of it.  It looks as
;; an agent is free, an issue is moved, .beads changes (beads-watch.el), a loop
;; is turned on, the crew resumes, or another part calls
;; `agent-workspace-loop-wake'; and every `agent-workspace-loop-check' minutes,
;; a change maybe missed (not while a look runs: its answer is as new).  A
;; change during a look: it looks once more after.
;;
;; Someone else claiming the issue first (another Emacs, your shell) is no
;; failure: the agent is still free, and the next look passes that issue over.
;;
;; None for an agent: it naps, "napping: nothing to do" (☾), said once in the
;; room and to `agent-workspace-nap-functions' (a notification), not again
;; until it took an issue.  A napping agent is free: a message to it starts a
;; turn, and it naps again after, quietly, if nothing came.
;;
;; Its branch still used by another agent (its turn on the issue not over,
;; changes not committed there, a command running in its worktree of another
;; repository: `agent-workspace--issue-held-steps'): the issue waits, said
;; once, and the agent gets the next one.  Each look asks git again; an agent's
;; turn or background work ending brings one.  With none but such issues left,
;; it doesn't nap.
;;
;; A failure: its turn stopped on an error, its session didn't start, its
;; worktree had changes not committed (no branch for the issue), or bd
;; failed.  It's tried again `agent-workspace-loop-retry' seconds later: the
;; same issue again, in its session (a fresh one if it had none, or no issue);
;; bd again.  After `agent-workspace-loop-failures' in a row it stops: stuck,
;; saying why.  A turn that ends without an error breaks the row.  Its loop
;; turned on again (L twice, or bin/agent-workspace loop NAME on, off first or
;; not) starts it again: on with the issue it holds, else the next; r, Z twice
;; or bin/agent-workspace wake too, fresh, waiting for you if it holds one.  (A
;; turn that ends with its issue in progress isn't one: unfinished.el.)

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-coordinator)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--at-rest-p "agent-workspace-free")
(declare-function agent-workspace--bd-ask "agent-workspace-issues")
(declare-function agent-workspace--bd-issue "agent-workspace-issues")
(declare-function agent-workspace--beads-p "agent-workspace-beads-watch")
(declare-function agent-workspace--beads-unwatch "agent-workspace-beads-watch")
(declare-function agent-workspace--beads-watch-update "agent-workspace-beads-watch")
(declare-function agent-workspace--current "agent-workspace-app")
(declare-function agent-workspace--flow-pane-coordinator-changed "agent-workspace-flow-pane")
(declare-function agent-workspace--give-back-of "agent-workspace-issues")
(declare-function agent-workspace--give-due "agent-workspace-give")
(declare-function agent-workspace--issue "agent-workspace-issues")
(declare-function agent-workspace--issue-know "agent-workspace-flow-prompt")
(declare-function agent-workspace--note-turn "agent-workspace-free")
(declare-function agent-workspace--pairs-held-then "agent-workspace-worktree")
(declare-function agent-workspace--room-say "agent-workspace-room")
(declare-function agent-workspace--start "agent-workspace-session")
(declare-function agent-workspace--start-issue "agent-workspace-start-issue")
(declare-function agent-workspace--start-issue-prompt "agent-workspace-start-issue")
(declare-function agent-workspace--start-issue-undo "agent-workspace-start-issue")
(declare-function agent-workspace--steps-soon "agent-workspace-steps")
(declare-function agent-workspace-coordinator-leaving-p "agent-workspace-coordinator-agents")
(declare-function agent-workspace-once-p "agent-workspace-once")
(declare-function agent-workspace-paused-p "agent-workspace-pause")
(declare-function agent-workspace--role-labels "agent-workspace-handover")
(declare-function agent-workspace--worker-roles "agent-workspace-workers")
(declare-function agent-workspace--worker-take "agent-workspace-workers")
(declare-function agent-workspace--worker-taking-put "agent-workspace-workers")

;; agent-workspace.el's; saved.el's, loaded after.
(defvar agent-workspace-loop)
(defvar agent-workspace--crew-loading)
;; give.el's, beads-watch.el's.
(defvar agent-workspace--given)
(defvar agent-workspace--beads-watches)

;; ====== VARIABLES ======

(defcustom agent-workspace-loop-failures 3
  "Failures in a row after which an agent gets no more issues: stuck, saying why."
  :type 'natnum
  :group 'agent-workspace)

(defcustom agent-workspace-loop-retry 30
  "Seconds after an agent's failure before the coordinator tries it again.
Those between two tries at giving an issue back too, bd failing."
  :type 'number
  :group 'agent-workspace)

(defcustom agent-workspace-loop-check 5
  "Minutes between two looks of the coordinator at the project's ready issues.
Besides one each time its .beads changes.  nil: none."
  :type '(choice number (const nil))
  :group 'agent-workspace)

(defvar agent-workspace-nap-functions nil
  "Called with an agent whose loop is on, no issue left for it: it naps.
Once, until it takes an issue again.")

(defvar agent-workspace--dispatch-runs (make-hash-table :test #'eq :weakness 'key)
  "How it goes with each agent given issues, a plist:
:failures (in a row), :timer (its next try, after a failure), :why (that
failure's, in words), :gave (what it's being given, for the log: (ID STEP
WHY), WHY it gets it), :stopped
\(too many failures), :busy (an issue claimed for it, being started or given
back), :asking (bd asked of its issue, for its next try), :napped (its nap
said), :paused (its role without labels: said).")

(defvar agent-workspace--dispatch-looks (make-hash-table :test #'equal)
  "The coordinator's look at each project's ready issues, by its root: a plist.
:timer, the one to come; :work, the one going on, a plist, or nil; :again,
non-nil if something changed meanwhile; :held, the issues left for later,
their branch used by another agent: (ID NAME WHY) each, NAME the agent that
would have had it; :lost, the ids someone else claimed first, which the next
look passes over.")

(defvar agent-workspace--dispatch-starting nil
  "Non-nil while the coordinator starts an agent's session:
its run goes on (one you start begins it again).")

;; ====== AN AGENT'S RUN ======

(defun agent-workspace-loop-p (agent)
  "Non-nil if AGENT's loop is on: the coordinator may give it issues."
  (agent-workspace-agent-loop agent))

(defun agent-workspace--dispatch-get (agent key)
  "KEY of AGENT's run."
  (plist-get (gethash agent agent-workspace--dispatch-runs) key))

(defun agent-workspace--dispatch-put (agent key value)
  "KEY of AGENT's run now VALUE."
  (puthash agent (plist-put (gethash agent agent-workspace--dispatch-runs) key value)
           agent-workspace--dispatch-runs))

(defun agent-workspace--dispatch-cancel (agent)
  "AGENT's try again to come, cancelled."
  (when-let* ((timer (agent-workspace--dispatch-get agent :timer)))
    (cancel-timer timer)
    (agent-workspace--dispatch-put agent :timer nil)
    (agent-workspace--flow-pane-coordinator-changed (agent-workspace-agent-project agent))))

(defun agent-workspace--dispatch-reset (agent)
  "AGENT's run begun again: no failures, not stopped, its nap to be said."
  (agent-workspace--dispatch-cancel agent)
  (dolist (key '(:failures :stopped :napped :paused))
    (agent-workspace--dispatch-put agent key nil)))

(defun agent-workspace--dispatch-active-p (agent)
  "Non-nil if the coordinator may give AGENT issues:
its loop on, AGENT in its crew, its session running, not stopped, its crew
not paused."
  (and (agent-workspace-agent-loop agent)
       (not (agent-workspace-paused-p (agent-workspace-agent-project agent)))
       (memq agent (agent-workspace-agents (agent-workspace-agent-project agent)))
       (agent-workspace-live-p agent)
       (not (agent-workspace--dispatch-get agent :stopped))))

(defun agent-workspace--dispatch-free-p (agent)
  "Non-nil if AGENT may be given an issue now, if it holds none.
At rest, nothing on its way to it, no try after a failure to come, not
being removed (coordinator-agents.el)."
  (and (agent-workspace--dispatch-active-p agent)
       (not (agent-workspace-coordinator-leaving-p agent))
       (not (agent-workspace--dispatch-get agent :busy))
       (not (agent-workspace--dispatch-get agent :timer))
       (agent-workspace--at-rest-p agent)))

(defun agent-workspace--dispatch-labels (agent)
  "The labels of the issues AGENT is for: its role's, or a worker's roles'."
  (if (agent-workspace-worker-p agent)
      (let ((project (agent-workspace-agent-project agent)))
        (seq-uniq (seq-mapcat (lambda (role) (agent-workspace--role-labels project role))
                              (agent-workspace--worker-roles project))))
    (plist-get (agent-workspace-role agent) :labels)))

(defun agent-workspace--dispatch-next-text (agent)
  "The issues AGENT is given, once free, in words: \"the next ready build issue\"."
  (if (agent-workspace-worker-p agent)
      "the next ready issue, of any role"
    (format "the next ready %s issue" (string-join (agent-workspace--dispatch-labels agent) " or "))))

(defun agent-workspace-dispatch-retries (project)
  "PROJECT's agents that the coordinator tries again after a failure.
A plist each, the next tried first: :agent, its name; :issue, the id of the
one it holds, or nil; :at, when, a `float-time'; :why, the failure's, in
words, or nil if it isn't known."
  (seq-sort-by (lambda (retry) (plist-get retry :at)) #'<
               (cl-loop for agent in (agent-workspace-agents project)
                        for timer = (agent-workspace--dispatch-get agent :timer)
                        when timer
                        collect (list :agent (agent-workspace-agent-name agent)
                                      :issue (agent-workspace-agent-issue agent)
                                      :at (float-time (timer--time timer))
                                      :why (agent-workspace--dispatch-get agent :why)))))

;; ====== WHEN IT LOOKS ======

(defun agent-workspace--dispatch-look-get (project key)
  "KEY of the coordinator's look at PROJECT's ready issues."
  (plist-get (gethash (agent-workspace--root project) agent-workspace--dispatch-looks) key))

(defun agent-workspace--dispatch-look-put (project key value)
  "KEY of the coordinator's look at PROJECT's ready issues now VALUE."
  (let ((root (agent-workspace--root project)))
    (puthash root (plist-put (gethash root agent-workspace--dispatch-looks) key value)
             agent-workspace--dispatch-looks)))

(defun agent-workspace--dispatch-soon (project)
  "The coordinator looks for issues to give in PROJECT in a moment.
Once `agent-shell' is done with the turn that ends: a message queued for its
agent goes first.  Several calls in a row: one look."
  (when (and (agent-workspace-agents project)
             (not (agent-workspace--dispatch-look-get project :timer)))
    (agent-workspace--dispatch-look-put
     project :timer (run-at-time 0 nil #'agent-workspace--dispatch-look (agent-workspace--root project)))))

(defun agent-workspace--dispatch-look-all (project &optional poll)
  "The coordinator looks at PROJECT: for issues to give, and a step it does.
POLL: its look every few minutes (`agent-workspace--dispatch-look').  The
steps it does itself are steps.el's."
  (agent-workspace--steps-soon project)
  (agent-workspace--dispatch-look project poll))

(defun agent-workspace--dispatch-look (project &optional poll)
  "Look for issues to give PROJECT's free agents, now.
None free: nothing.  A look going on: once more after it, as what changed may
be missing from its answers; not for POLL, the look every few minutes, which
knows of no change (a bd slower than those would never be idle)."
  (when-let* ((timer (agent-workspace--dispatch-look-get project :timer)))
    (cancel-timer timer)
    (agent-workspace--dispatch-look-put project :timer nil))
  (when-let* ((free (seq-filter #'agent-workspace--dispatch-free-p (agent-workspace-agents project))))
    (if (agent-workspace--dispatch-look-get project :work)
        (unless poll (agent-workspace--dispatch-look-put project :again t))
      ;; Each with what it's called and holds as bd is asked: an answer of
      ;; before a change says nothing of it after.
      (when-let* ((agents (mapcar (lambda (agent)
                                    (list agent (agent-workspace-agent-name agent) (agent-workspace-agent-issue agent)))
                                  (seq-filter #'agent-workspace--dispatch-labelled-p free)))
                  (work (list :project (agent-workspace--root project) :agents agents)))
        (agent-workspace--dispatch-look-put project :work work)
        (agent-workspace--dispatch-look-put project :again nil)
        ;; Napping, they held nothing: only what's ready is asked.
        (if (seq-every-p (pcase-lambda (`(,agent ,_ ,issue))
                           (and (not issue) (eq (agent-workspace-agent-state agent) 'nap)))
                         agents)
            (agent-workspace--dispatch-ask-ready work)
          (agent-workspace--dispatch-bd work '("list" "--status" "in_progress" "--json" "--limit" "0")
                                        #'agent-workspace--dispatch-held-now))))))

(defun agent-workspace--dispatch-labelled-p (agent)
  "Non-nil if the role of AGENT, free, has labels: there are issues for it.
None now (its file being edited, broken, gone from the branch checked out):
it naps, its loop on, said once; it goes on once they're back, said too.
A worker's: any role it can take."
  (let ((role (agent-workspace-agent-role agent))
        (worker (agent-workspace-worker-p agent)))
    (if (agent-workspace--dispatch-labels agent)
        (progn
          (when (agent-workspace--dispatch-get agent :paused)
            (agent-workspace--dispatch-put agent :paused nil)
            (agent-workspace--room-say agent 'note (if worker "▶ goes on: a role it can take has labels again"
                                                         (format "▶ goes on: its role, %s, has labels again" role))))
          t)
      (unless (eq (agent-workspace-agent-state agent) 'nap)
        (agent-workspace--set-state agent 'nap))
      (unless (agent-workspace--dispatch-get agent :paused)
        (agent-workspace--dispatch-put agent :paused t)
        (agent-workspace--room-say agent 'note (if worker "⏸ paused: no role it can take has labels now; goes on once one has"
                                                       (format "⏸ paused: its role, %s, has no labels now; goes on once it has"
                                                               role))))
      nil)))

;; ====== A LOOK ======

(defun agent-workspace--dispatch-call (work function &rest args)
  "FUNCTION called with ARGS for WORK, a look, unless it's over.
Called by processes' sentinels: an error there would leave WORK going, and
the project's agents idle.  So it ends it, a failure."
  (when (eq work (agent-workspace--dispatch-look-get (plist-get work :project) :work))
    (condition-case err (apply function args)
      (error (agent-workspace--dispatch-look-failed work (error-message-string err))))))

(defun agent-workspace--dispatch-over (work)
  "WORK, a look, is over: once more if something changed meanwhile."
  (let ((project (plist-get work :project)))
    (when (eq work (agent-workspace--dispatch-look-get project :work))
      (let ((again (agent-workspace--dispatch-look-get project :again)))
        (agent-workspace--dispatch-look-put project :work nil)
        (agent-workspace--dispatch-look-put project :again nil)
        (when again (agent-workspace--dispatch-soon project))))))

(defun agent-workspace--dispatch-look-failed (work why)
  "WORK, a look, failed, WHY: a failure of each agent it was for, still free.
Once in the log: it's the look's, not theirs."
  (agent-workspace--coordinator-log (plist-get work :project) 'failed :why why)
  (pcase-dolist (`(,agent . ,_) (plist-get work :agents))
    (when (agent-workspace--dispatch-free-p agent)
      (agent-workspace--dispatch-failed agent why t)))
  (agent-workspace--dispatch-over work))

(defun agent-workspace--dispatch-bd (work args then)
  "Bd run with ARGS for WORK, as the coordinator, in the background.
THEN called with WORK and the issues it answers, bd's alists; bd failing,
WORK fails."
  (agent-workspace--bd-ask
   (plist-get work :project) agent-workspace-coordinator-name args
   (lambda (result)
     (agent-workspace--dispatch-call
      work (lambda ()
             (let ((read (agent-workspace--flow-bd-read result)))
               (if (or (null result) (eq read 'error))
                   (agent-workspace--dispatch-look-failed
                    work (format "bd %s failed: %s" (car args) (agent-workspace--coordinator-failed result)))
                 (funcall then work read))))))))

(defun agent-workspace--dispatch-held-now (work doing)
  "What WORK's agents hold, by DOING, the issues in progress, then the ready.
One with an issue in progress keeps it, and waits: one it claimed itself is
noted as its issue.  One without is free: what it had is closed, or handed
over."
  (pcase-dolist (`(,agent ,name ,issue) (plist-get work :agents))
    (cond
     ((not (agent-workspace--dispatch-free-p agent)))
     ;; Renamed, or given another since bd was asked.
     ((not (and (equal name (agent-workspace-agent-name agent)) (equal issue (agent-workspace-agent-issue agent))))
      (agent-workspace--dispatch-look-put (plist-get work :project) :again t))
     (t
      ;; Not those it gave back, bd failing: still its in bd until a next try
      ;; is made.
      (let ((its (seq-filter (lambda (one) (and (equal (alist-get 'assignee one) name)
                                                (not (agent-workspace--give-back-of agent (alist-get 'id one)))))
                             doing)))
        (cond
         ((seq-some (lambda (one) (equal (alist-get 'id one) issue)) its))
         (its (let ((agent-workspace--issue-known (list :id (alist-get 'id (car its)) :issue (car its))))
                (agent-workspace--note-issue agent (alist-get 'id (car its)) (alist-get 'title (car its)))))
         ;; A worker started again with its crew, in the role of one that's gone.
         ((or issue (and (agent-workspace-worker-p agent) (agent-workspace-agent-role agent)))
          (agent-workspace--note-issue agent nil)))))))
  (plist-put work :agents (mapcar (pcase-lambda (`(,agent ,name ,_)) (list agent name nil)) (plist-get work :agents)))
  (if (agent-workspace--dispatch-agents work)
      (agent-workspace--dispatch-ask-ready work)
    (agent-workspace--dispatch-over work)))

(defun agent-workspace--dispatch-agents (work)
  "Those of WORK's agents that may be given an issue still.
Free, named as bd was asked, holding none."
  (cl-loop for (agent name) in (plist-get work :agents)
           when (and (agent-workspace--dispatch-free-p agent)
                     (equal name (agent-workspace-agent-name agent))
                     (not (agent-workspace-agent-issue agent)))
           collect agent))

(defun agent-workspace--dispatch-ask-ready (work)
  "The ready issues asked of bd for WORK, then given out."
  (let* ((project (plist-get work :project))
         (lost (agent-workspace--dispatch-look-get project :lost)))
    (agent-workspace--dispatch-look-put project :lost nil)
    (agent-workspace--dispatch-bd
     work '("ready" "--json" "--limit" "0")
     (lambda (work ready)
       (plist-put work :ready ready)
       (agent-workspace--dispatch-match
        work (mapcar #'agent-workspace--issue
                     (seq-remove (lambda (issue) (member (alist-get 'id issue) lost)) ready)))))))

(defun agent-workspace--dispatch-given-p (project id)
  "Non-nil if issue ID of PROJECT is on its way to an agent already."
  (seq-some (lambda (agent) (equal (agent-workspace--giving-id agent) id)) (agent-workspace-agents project)))

(defun agent-workspace--dispatch-match (work issues &optional held asked)
  "Which of ISSUES, ready, goes to which of WORK's agents; then given.
ASKED: the pairs git was asked about, (ID . NAME) each: can the agent have
that branch; HELD: those it can't, with why.  Asked of each new pair, then
worked out again, until every pair can be made."
  (let* ((project (plist-get work :project))
         (agents (agent-workspace--dispatch-agents work))
         (key (pcase-lambda (`(,issue . ,agent)) (cons (plist-get issue :id) (agent-workspace-agent-name agent))))
         (pairs (and agents
                     (plist-get (agent-workspace-coordinator-match
                                 project (seq-remove (lambda (issue)
                                                       (agent-workspace--dispatch-given-p project (plist-get issue :id)))
                                                     issues)
                                 held agents)
                                :pairs)))
         (new (seq-remove (lambda (pair) (member (funcall key pair) asked)) pairs)))
    ;; Git's asked of the branches it would have in that role.
    (pcase-dolist (`(,issue . ,agent) new)
      (when (agent-workspace-worker-p agent)
        (agent-workspace--worker-taking-put agent (plist-get issue :id)
                                            (agent-workspace--coordinator-queue-role project issue))))
    (if (not new)
        (agent-workspace--dispatch-give work agents pairs held asked)
      (agent-workspace--pairs-held-then
       project new
       (lambda (found)
         (agent-workspace--dispatch-call work #'agent-workspace--dispatch-match
                                         work issues (append held found) (append (mapcar key new) asked)))))))

(defun agent-workspace--dispatch-give (work agents pairs held asked)
  "WORK's PAIRS made, each claimed; those of AGENTS in none nap.
HELD, of the pairs ASKED: the issues left for later, said once each.  One
said before stays noted while it's ready, or its give-back isn't made yet."
  (let* ((project (plist-get work :project))
         (paired (mapcar (lambda (pair) (plist-get (car pair) :id)) pairs))
         (held (seq-remove (lambda (entry) (member (car entry) paired)) held))
         (was (agent-workspace--dispatch-look-get project :held))
         (pending (lambda (entry)
                    (when-let* ((agent (agent-workspace-agent (nth 1 entry) project)))
                      (agent-workspace--give-back-of agent (car entry)))))
         (kept (seq-filter (lambda (entry)
                             (and (not (member (cons (car entry) (nth 1 entry)) asked))
                                  (or (funcall pending entry)
                                      (and (not (member (car entry) paired))
                                           (seq-some (lambda (issue) (equal (alist-get 'id issue) (car entry)))
                                                     (plist-get work :ready))))))
                           was)))
    (agent-workspace--dispatch-look-put project :held (append held kept))
    (unless (equal was (append held kept))
      (agent-workspace--flow-pane-coordinator-changed project))
    (pcase-dolist (`(,id ,name ,why) held)
      (unless (seq-some (lambda (entry) (and (equal (car entry) id) (equal (nth 1 entry) name))) was)
        (agent-workspace--room-say (agent-workspace-agent name project) 'note (format "leaves %s for later: %s" id why))))
    (dolist (agent agents)
      ;; One left for later: there's something to do still, it stays as it is.
      (unless (or (rassq agent pairs)
                  (seq-some (lambda (entry) (equal (nth 1 entry) (agent-workspace-agent-name agent)))
                            (append held (seq-filter pending kept))))
        (agent-workspace--dispatch-nap agent)))
    (agent-workspace--dispatch-claim work pairs)))

(defun agent-workspace--dispatch-nap (agent)
  "AGENT, free, has no issue to be given: it naps, said once."
  (unless (eq (agent-workspace-agent-state agent) 'nap)
    (agent-workspace--set-state agent 'nap))
  (unless (agent-workspace--dispatch-get agent :napped)
    (agent-workspace--dispatch-put agent :napped t)
    (agent-workspace--room-say agent 'note (concat "☾ " (agent-workspace-state-text agent)))
    (run-hook-with-args 'agent-workspace-nap-functions agent)))

(defun agent-workspace--dispatch-leave (agent id why)
  "Issue ID, claimed for AGENT, left for later, WHY: its branch is used still.
Found as it was opened: another agent took it since git was asked."
  (let* ((project (agent-workspace-agent-project agent))
         (name (agent-workspace-agent-name agent))
         (held (agent-workspace--dispatch-look-get project :held)))
    (unless (seq-some (lambda (entry) (and (equal (car entry) id) (equal (nth 1 entry) name))) held)
      (agent-workspace--dispatch-look-put project :held (cons (list id name why) held))
      (agent-workspace--flow-pane-coordinator-changed project)
      (agent-workspace--room-say agent 'note (format "leaves %s for later: %s" id why)))))

;; ====== CLAIMED ======

(defun agent-workspace--dispatch-claim (work pairs)
  "The first of WORK's PAIRS, (ISSUE . AGENT) each, claimed, then the others.
One after the other: two bd that write at once wait for each other.  The look
is over with the last claim, each agent started on its issue meanwhile."
  (if (null pairs)
      (agent-workspace--dispatch-over work)
    (pcase-let* ((`((,issue . ,agent) . ,others) pairs)
                 (id (plist-get issue :id))
                 (project (plist-get work :project)))
      (if (or (not (memq agent (agent-workspace--dispatch-agents work)))
              (agent-workspace--dispatch-given-p project id))
          ;; At work since, or you gave it: that issue to another.
          (progn (agent-workspace--dispatch-look-put project :again t)
                 (agent-workspace--dispatch-claim work others))
        (agent-workspace--dispatch-put agent :busy t)
        ;; Known before it's claimed: it's the agent's then.
        (agent-workspace--dispatch-put
         agent :gave (list id (agent-workspace--coordinator-step project issue)
                           (agent-workspace--coordinator-gives issue agent)))
        (agent-workspace--giving-put agent id)
        (agent-workspace-coordinator-claim-for
         agent id
         (lambda (why claimed)
           ;; Whatever became of the look: an issue claimed is never left so.
           (condition-case err
               (agent-workspace--dispatch-claimed
                project agent
                (or claimed (seq-find (lambda (alist) (equal (alist-get 'id alist) id)) (plist-get work :ready)))
                why)
             (error (agent-workspace--dispatch-put agent :busy nil)
                    (agent-workspace--dispatch-failed agent (error-message-string err))))
           (agent-workspace--dispatch-call work #'agent-workspace--dispatch-claim work others)))))))

(defun agent-workspace--dispatch-claimed (project agent issue why)
  "ISSUE of PROJECT, bd's alist, claimed for AGENT: started on it.
WHY: it wasn't.  Someone else's by then, or closed: AGENT is free still, and
the next look passes it over.  Claimed, but AGENT no longer free (its loop
turned off, given a message, put to sleep, its crew closed), or the issue no
longer for its role (moved since it was listed; for a worker, one it can't
take): given back."
  (let ((id (alist-get 'id issue)))
    (agent-workspace--giving-put agent nil)
    (agent-workspace--dispatch-put agent :busy nil)
    (cond
     ((and why (string-match-p "already claimed\\|closed" why))
      (agent-workspace--dispatch-look-put project :lost (cons id (agent-workspace--dispatch-look-get project :lost)))
      (agent-workspace--dispatch-look-put project :again t))
     (why
      (when (agent-workspace--dispatch-free-p agent)
        (agent-workspace--dispatch-failed agent (format "%s not claimed: %s" id why))))
     ((not (and (agent-workspace--dispatch-free-p agent)
                (if (agent-workspace-worker-p agent)
                    (not (agent-workspace--worker-take agent issue))
                  (equal (agent-workspace--coordinator-queue-role project (agent-workspace--issue issue))
                         (agent-workspace-agent-role agent)))))
      (agent-workspace--start-issue-undo agent id))
     (t (agent-workspace--start-issue agent issue)))))

(defun agent-workspace--dispatch-gave (agent id)
  "AGENT has issue ID now: written in the log, if the coordinator gave it.
Not one you gave it."
  (pcase (agent-workspace--dispatch-get agent :gave)
    (`(,(pred (equal id)) ,step ,why)
     (agent-workspace--coordinator-log (agent-workspace-agent-project agent) 'gave
                                       :agent (agent-workspace-agent-name agent) :issue id :step step :why why)))
  (agent-workspace--dispatch-put agent :gave nil))

(defun agent-workspace--dispatch-started (agent)
  "The issue claimed for AGENT is its now, or given back: nothing on its way."
  (agent-workspace--dispatch-put agent :busy nil))

;; ====== FAILURES ======

(defun agent-workspace--dispatch-failed (agent why &optional logged)
  "A failure of AGENT's, WHY:
it's tried again in a moment, or stops after too many in a row.
LOGGED: it's in the log already, as every agent's."
  (let ((n (1+ (or (agent-workspace--dispatch-get agent :failures) 0))))
    (agent-workspace--dispatch-put agent :failures n)
    (agent-workspace--dispatch-put agent :why why)
    (unless logged
      (agent-workspace--coordinator-log (agent-workspace-agent-project agent) 'failed
                                        :agent (agent-workspace-agent-name agent)
                                        :issue (agent-workspace-agent-issue agent) :why why))
    (if (>= n agent-workspace-loop-failures)
        (agent-workspace--dispatch-stop agent n why)
      (agent-workspace--dispatch-cancel agent)
      (agent-workspace--room-say agent 'note (format "↻ tries again in %ss: %d of %d failures in a row"
                                                     agent-workspace-loop-retry n agent-workspace-loop-failures))
      (agent-workspace--dispatch-put agent :timer (run-at-time agent-workspace-loop-retry nil
                                                           #'agent-workspace--dispatch-retry agent))
      (agent-workspace--flow-pane-coordinator-changed (agent-workspace-agent-project agent)))))

(defun agent-workspace--dispatch-stuck (agent)
  "AGENT, its loop on, got stuck (its turn's error, its session not started):
a failure, if it still is.  Run once its error is set."
  (when (and (eq (agent-workspace-agent-state agent) 'stuck)
             (agent-workspace-agent-loop agent)
             (memq agent (agent-workspace-agents (agent-workspace-agent-project agent)))
             (not (agent-workspace--dispatch-get agent :stopped))
             (not (agent-workspace--dispatch-get agent :timer)))
    (agent-workspace--dispatch-failed agent (car (split-string (or (agent-workspace-agent-error agent) "an error")
                                                           "\n")))))

(defun agent-workspace--dispatch-retry (agent &optional issue)
  "AGENT tried again after a failure:
stuck, the same issue again in its session (started again if it has
none); at rest, the coordinator looks again.  ISSUE: bd's alist of its
issue, if bd just said it."
  (agent-workspace--dispatch-put agent :timer nil)
  (agent-workspace--flow-pane-coordinator-changed (agent-workspace-agent-project agent))
  (when (and (agent-workspace-agent-loop agent)
             (memq agent (agent-workspace-agents (agent-workspace-agent-project agent)))
             (not (agent-workspace--dispatch-get agent :stopped)))
    (pcase (agent-workspace-agent-state agent)
      ('stuck
       (if-let* ((id (agent-workspace-agent-issue agent)))
           ;; What its prompt says of it, asked of bd in the background.
           (unless (agent-workspace--dispatch-get agent :asking)
             (agent-workspace--dispatch-put agent :asking t)
             (agent-workspace--issue-know
              agent id issue
              (lambda (known)
                (agent-workspace--dispatch-put agent :asking nil)
                (when (and (eq (agent-workspace-agent-state agent) 'stuck)
                           (equal (agent-workspace-agent-issue agent) id)
                           (agent-workspace-agent-loop agent)
                           (memq agent (agent-workspace-agents (agent-workspace-agent-project agent)))
                           (not (agent-workspace--dispatch-get agent :stopped)))
                  (let ((agent-workspace--issue-known known))
                    (agent-workspace--dispatch-retry-stuck agent))))))
         (agent-workspace--dispatch-retry-stuck agent)))
      ((or 'desk 'done 'nap) (agent-workspace--dispatch-soon (agent-workspace-agent-project agent))))))

(defun agent-workspace--dispatch-retry-stuck (agent)
  "AGENT, stuck, goes on: the same issue again, if it has one."
  ;; Its session started again if it has none, or no issue (then, at the
  ;; desk, it's given the next).
  (unless (and (agent-workspace-agent-issue agent) (buffer-live-p (agent-workspace-agent-buffer agent)))
    (let ((agent-workspace--dispatch-starting t)
          (agent-workspace--issue-prompt-follows t))
      (agent-workspace--start agent)))
  (when (and (agent-workspace-agent-issue agent) (agent-workspace-live-p agent))
    (agent-workspace--start-issue-prompt agent)))

(defun agent-workspace--dispatch-start-again (agent)
  "AGENT, stuck, its loop turned on by you: tried again now, as after a failure.
The issue it holds gone on with, if it's still in progress and its (bd
asked, in the background: it may have been stuck for long); else the next
one.  Started again, put to sleep or gone meanwhile: nothing more."
  (let ((id (agent-workspace-agent-issue agent))
        (name (agent-workspace-agent-name agent)))
    (cond
     ((not id) (agent-workspace--dispatch-retry agent))
     ;; Asked already: that answer goes on.
     ((agent-workspace--dispatch-get agent :asking))
     (t
      (agent-workspace--dispatch-put agent :asking t)
      (agent-workspace--bd-wait-put agent t)
      (agent-workspace--bd-ask
       (agent-workspace-agent-project agent) name (list "show" id "--json")
       (lambda (result)
         (agent-workspace--dispatch-put agent :asking nil)
         (agent-workspace--bd-wait-put agent nil)
         (when (and (eq (agent-workspace-agent-state agent) 'stuck)
                    (equal (agent-workspace-agent-issue agent) id))
           ;; bd not saying: still its.
           (let ((issue (agent-workspace--bd-issue result)))
             (when (and issue
                        (not (and (equal (alist-get 'status issue) "in_progress")
                                  (equal (alist-get 'assignee issue) name))))
               (agent-workspace--note-issue agent nil)
               (setq issue nil))
             (agent-workspace--dispatch-retry agent issue)))))))))

(defun agent-workspace--dispatch-stop (agent n why)
  "AGENT gets no more issues after N failures in a row, the last WHY:
stuck, saying so (its loop stays on; what starts it again: the top of
this file)."
  (let ((text (format "stopped looping, %d failures in a row: %s" n why)))
    (agent-workspace--dispatch-cancel agent)
    (agent-workspace--dispatch-put agent :stopped t)
    (setf (agent-workspace-agent-error agent) text)
    (if (eq (agent-workspace-agent-state agent) 'stuck)
        (progn (agent-workspace--changed agent 'state)
               (agent-workspace--room-say agent 'stuck (concat "stuck: " text)))
      ;; Said by the room as it's stuck.
      (agent-workspace--set-state agent 'stuck))
    (agent-workspace--beads-watch-update (agent-workspace-agent-project agent))))

;; ====== ITS HOOKS ======

(defun agent-workspace--dispatch-state-h (agent old new)
  "AGENT's state changed from OLD to NEW: at rest, the coordinator looks.
Its turn's end, or its background work's, is a look too while an issue waits
for a branch: it may have let go of it.  Stuck, a failure.  In
`agent-workspace-state-change-functions'."
  (let ((project (agent-workspace-agent-project agent)))
    (when (and (memq old '(working hand waiting)) (not (memq new '(working hand)))
               (agent-workspace--dispatch-look-get project :held))
      (agent-workspace--dispatch-soon project))
    (when (eq new 'working)
      (agent-workspace--note-turn agent))
    ;; After `agent-shell' is done with its turn, as the coordinator's look: a
    ;; message queued for it goes first.
    (when (gethash agent agent-workspace--given)
      (run-at-time 0 nil #'agent-workspace--give-due agent))
    (when (agent-workspace-agent-loop agent)
      (when (memq new '(working hand asleep home))
        (agent-workspace--dispatch-cancel agent))
      (when (and (memq old '(working hand)) (memq new '(desk done)))
        ;; A turn that ended without an error: the row of failures broken.
        (agent-workspace--dispatch-put agent :failures nil)
        (agent-workspace--dispatch-put agent :stopped nil))
      (pcase new
        ((or 'desk 'done) (agent-workspace--dispatch-soon project))
        ;; Its error is set after: read then.
        ('stuck (unless (agent-workspace--dispatch-get agent :stopped)
                  (run-at-time 0 nil #'agent-workspace--dispatch-stuck agent))))
      (agent-workspace--beads-watch-update project))))

(defun agent-workspace--dispatch-changed-h (agent what)
  "AGENT's WHAT changed: a session you started, its run begun again;
gone from its crew, its run ended.  In
`agent-workspace-change-functions'."
  (pcase what
    ('session
     (unless agent-workspace--dispatch-starting
       (agent-workspace--dispatch-reset agent)))
    ((or 'forgotten 'closed)
     (agent-workspace--dispatch-cancel agent)
     (agent-workspace--beads-watch-update (agent-workspace-agent-project agent)))))

(defun agent-workspace--dispatch-closing-h (project)
  "PROJECT's crew closing: no more looks, its issues no longer watched.
In `agent-workspace-closing-functions'."
  (when-let* ((timer (agent-workspace--dispatch-look-get project :timer)))
    (cancel-timer timer))
  (remhash (agent-workspace--root project) agent-workspace--dispatch-looks)
  (agent-workspace--beads-unwatch (agent-workspace--root project)))

(defun agent-workspace--dispatch-created-h (agent what)
  "AGENT just made (c, a crew, bin/agent-workspace new, Lisp; WHAT: `created'):
its loop on, said in the room after it joined, with
`agent-workspace-loop', if its role has labels and its project's issues
are Beads'.  Not one made for one job (once.el), nor one started again
from crew.json: its loop as crew.json says.  In
`agent-workspace-change-functions'."
  (when (and (eq what 'created)
             agent-workspace-loop
             (not (bound-and-true-p agent-workspace--crew-loading))
             (not (agent-workspace-agent-loop agent))
             (not (agent-workspace-once-p agent))
             (agent-workspace--dispatch-labels agent)
             (agent-workspace--beads-p (agent-workspace-agent-project agent)))
    (agent-workspace-loop-set agent t)))

;; ====== WHAT YOU DO ======

(defun agent-workspace-loop-set (agent on &optional why)
  "Turn AGENT's loop ON (non-nil) or off (WHY: said in the room).
On, once free it's given the next ready issue of its role's labels (now,
if it is); off, only what you give it (a napping one is at the desk).  On for
a stuck one, its loop on already or not: started again
\(`agent-workspace--dispatch-start-again').  Return ON."
  (let* ((on (and on t))
         (project (agent-workspace-agent-project agent))
         (changed (not (eq on (agent-workspace-agent-loop agent))))
         (again (and on (eq (agent-workspace-agent-state agent) 'stuck))))
    (when (and on changed)
      (when (agent-workspace-once-p agent)
        (user-error "%s was made for one job: it doesn't loop" (agent-workspace-agent-name agent)))
      (unless (agent-workspace--dispatch-labels agent)
        (if (agent-workspace-worker-p agent)
            (user-error "%s is a worker, and no role it can take has labels: no issue is its to take"
                        (agent-workspace-agent-name agent))
          (user-error "%s's role, %s, has no labels: no issue is its to take"
                      (agent-workspace-agent-name agent) (agent-workspace-agent-role agent))))
      (unless (agent-workspace--beads-p project)
        (user-error "%s doesn't track its issues with Beads: it has none to be given"
                    (file-name-nondirectory (directory-file-name project)))))
    (when (or changed again)
      (setf (agent-workspace-agent-loop agent) on)
      (agent-workspace--dispatch-reset agent)
      (when changed
        (agent-workspace--changed agent 'loop))
      (agent-workspace--room-say
       agent 'note (cond ((not on) (concat "stopped looping" (if why (concat ": " why) "")))
                         (changed (concat "↻ loops: once free, it's given "
                                          (agent-workspace--dispatch-next-text agent)))
                         (t "↻ loops again")))
      (cond (again (agent-workspace--dispatch-start-again agent))
            (on (agent-workspace--dispatch-soon project))
            ((eq (agent-workspace-agent-state agent) 'nap) (agent-workspace--set-state agent 'desk)))
      (agent-workspace--beads-watch-update project))
    on))

(defun agent-workspace-loop-here ()
  "Turn the agent's loop on or off (L):
on, once free it's given the next ready issue of its role, or naps; off,
it gets only what you give it."
  (interactive)
  (let* ((agent (agent-workspace--current))
         (name (agent-workspace-agent-name agent)))
    (if (agent-workspace-loop-set agent (not (agent-workspace-agent-loop agent)))
        (message "%s loops: once free, it's given %s%s" name
                 (agent-workspace--dispatch-next-text agent)
                 (if (agent-workspace-live-p agent) "" " (once woken: s)"))
      (message "%s no longer loops" name))))

(defun agent-workspace-loop-wake (agent)
  "Wake AGENT if it naps:
the coordinator looks for its next issue now, as when its project's issues
change (one ready, it gets it; none, it naps on, saying nothing).  For other
parts (the inbox).  Non-nil if it was napping."
  (when (and (eq (agent-workspace-agent-state agent) 'nap)
             (agent-workspace--dispatch-active-p agent))
    (agent-workspace--dispatch-look (agent-workspace-agent-project agent))
    t))

;; ====== LOADED OVER THE AGENTS' OWN LOOPS ======
;; A crew at work as this is loaded, each agent looking for its issues itself
;; until then: what those looks left is ended, and the coordinator goes on.

(defconst agent-workspace--dispatch-older
  '(agent-workspace--loop-active-p agent-workspace--loop-answered agent-workspace--loop-bd
    agent-workspace--loop-cancel agent-workspace--loop-changed-h agent-workspace--loop-claim
    agent-workspace--loop-claim-next agent-workspace--loop-closing-h agent-workspace--loop-created-h
    agent-workspace--loop-failed agent-workspace--loop-get agent-workspace--loop-held-then
    agent-workspace--loop-look agent-workspace--loop-look-all agent-workspace--loop-nap
    agent-workspace--loop-next agent-workspace--loop-pause agent-workspace--loop-put
    agent-workspace--loop-reset agent-workspace--loop-retry agent-workspace--loop-retry-stuck
    agent-workspace--loop-soon agent-workspace--loop-start-again agent-workspace--loop-state-h
    agent-workspace--loop-stop agent-workspace--loop-stuck)
  "The functions of the agents' own loops: a timer, a hook or bd may call them.")

(defun agent-workspace--dispatch-take-over ()
  "The agents' own loops ended, each agent keeping the issue it holds.
Their timers cancelled, their functions doing nothing from then on: a claim
bd is still making for one is given back, as for an agent no longer looping
\(`agent-workspace--loop-active-p').  One stopped by failures stays so, one
to be tried again is."
  (when (boundp 'agent-workspace--loop-runs)
    (dolist (function agent-workspace--dispatch-older)
      (when (fboundp function) (defalias function #'ignore)))
    (when (fboundp 'agent-workspace--loop-safely)
      (defalias 'agent-workspace--loop-safely (lambda (_agent function) (funcall function))))
    (dolist (timer (append timer-list nil))
      (when (memq (timer--function timer) agent-workspace--dispatch-older)
        (cancel-timer timer)))
    (maphash (lambda (agent run)
               (dolist (key '(:failures :stopped :napped :paused))
                 (agent-workspace--dispatch-put agent key (plist-get run key)))
               (when (or (plist-get run :timer) (plist-get run :asking))
                 (agent-workspace--bd-wait-put agent nil)
                 (agent-workspace--dispatch-put
                  agent :timer (run-at-time agent-workspace-loop-retry nil #'agent-workspace--dispatch-retry agent))))
             (symbol-value 'agent-workspace--loop-runs))
    (makunbound 'agent-workspace--loop-runs)
    ;; Their watches of .beads stay, each look of theirs to come made anew.
    (maphash (lambda (_project watch)
               (plist-put watch :timer nil)
               (plist-put watch :soon nil))
             agent-workspace--beads-watches)
    (dolist (project (hash-table-keys agent-workspace--crews))
      (agent-workspace--beads-watch-update project)
      (agent-workspace--dispatch-soon project))))

(agent-workspace--dispatch-take-over)

(provide 'agent-workspace-dispatch)

;;; agent-workspace-dispatch.el ends here
