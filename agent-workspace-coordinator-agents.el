;;; agent-workspace-coordinator-agents.el --- Agents added, woken and removed by the coordinator  -*- lexical-binding: t; -*-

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

;; An agent joins or leaves a crew through the coordinator, which gives the
;; issues out: so none is given to one that leaves.  How many workers there
;; are isn't decided here: scaling does (scaling-act.el, scaling-remove.el),
;; or you, with c and X.
;;
;; THREE FUNCTIONS
;; - `agent-workspace-coordinator-add': a new agent of a role, in crew.json at
;;   once.
;; - `agent-workspace-coordinator-wake': one that doesn't run started again.
;; - `agent-workspace-coordinator-remove': one out of the crew, nothing of its
;;   work lost.
;; How an agent, its session and its worktree are made, started and removed is
;; still core.el's, session.el's and worktree.el's.
;;
;; ONE REMOVED
;; Refused at once, saying why, if it isn't free (WHO STAYS below).  Accepted,
;; it's leaving from then on (`agent-workspace-coordinator-leaving-p'): the
;; coordinator gives it no issue.  Then, in the background, Emacs waiting for
;; none of it, its worktrees are looked at, and bd is asked what's ready and
;; what's in progress; what Emacs knows is checked again on that, right before
;; it goes.  It goes, or it stays, no longer leaving, and why is said to
;; whoever asked:
;; - it holds an issue by then, or did something, or you woke it;
;; - it's a worker, and an issue is ready that it may have: the coordinator
;;   gives it out;
;; - its work would be lost, or what it holds isn't known (bd, git or the
;;   system failing).
;; An issue that becomes ready once bd has answered finds the agent gone: it's
;; another worker's.
;;
;; Yours (X) goes whatever holds it: you're shown what its worktrees hold, and
;; asked, as before.  It's given no issue while you are.
;;
;; WHO STAYS (`agent-workspace--removal-stays', then
;; `agent-workspace--removal-work-steps', slower: git, lsof and ps)
;; - A pinned one (pins.el), one you hold, or in its minute to look (holds.el),
;;   a lead, one made for one job, the crew's last.
;; - One with something unfinished: an issue, its hand raised, a prompt, an
;;   event or a message waiting, an answer it waits for, a one-job agent or a
;;   temporary monitor it made, its background work.
;; - One you're in a conversation with: the cursor in its session, text typed
;;   there, or you wrote to it since it last took an issue or started, and
;;   haven't seen its answer, or its turn ended less than an hour ago.
;; - One whose worktree, or its worktree of another repository, has changes
;;   not committed, a commit no other branch holds, or a command running.
;;
;; WHAT BECOMES OF ITS WORK
;; Its worktrees go, in the background: it's out of the crew at once, and
;; whoever asked is told once git is done.  Its branches with commits the main
;; branch hasn't stay.
;; An issue that waits for an agent no longer in the crew (open, ready,
;; assigned to it: sent back to it, say) is unassigned, whoever removed the
;; agent, scaling on or off: any worker takes it.  Said in the room.

;;; Code:

(require 'cl-lib)
(require 'generator)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-worktree)
(require 'agent-workspace-worktree-repositories)
(require 'agent-workspace-pins)
(require 'agent-workspace-holds)
(require 'agent-workspace-coordinator)
(require 'agent-workspace-coordinator-queue)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--at-work-steps "agent-workspace-background" t t)
(declare-function agent-workspace--background-p "agent-workspace-background")
(declare-function agent-workspace--background-under "agent-workspace-background")
(declare-function agent-workspace--bd-ask "agent-workspace-issues")
(declare-function agent-workspace--dispatch-get "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--dispatch-soon "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--flow-bd-read "agent-workspace-flow-prompt")
(declare-function agent-workspace--folder-command "agent-workspace-background")
(declare-function agent-workspace--inbox-for "agent-workspace-inbox")
(declare-function agent-workspace--issue "agent-workspace-issues")
(declare-function agent-workspace--issues-refresh "agent-workspace-issues")
(declare-function agent-workspace--log-get "agent-workspace-log")
(declare-function agent-workspace--messages-load "agent-workspace-messages")
(declare-function agent-workspace--monitors-state "agent-workspace-monitors")
(declare-function agent-workspace--once-get "agent-workspace-once")
(declare-function agent-workspace--queued-p "agent-workspace-free")
(declare-function agent-workspace--session-process "agent-workspace-session")
(declare-function agent-workspace--start "agent-workspace-session")
(declare-function agent-workspace--typed-p "agent-workspace-free")
(declare-function agent-workspace-crew-members "agent-workspace-saved")
(declare-function agent-workspace-crew-save "agent-workspace-saved")
(declare-function agent-workspace-inbox "agent-workspace-inbox")
(declare-function agent-workspace-issues-data "agent-workspace-issues")
(declare-function agent-workspace-log-entries "agent-workspace-log")
(declare-function agent-workspace-once-p "agent-workspace-once")
(declare-function agent-workspace-paused-p "agent-workspace-pause")
(declare-function agent-workspace-pool-name "agent-workspace-new")
(declare-function agent-workspace-room-post "agent-workspace-room")
(declare-function agent-workspace--takes-role-p "agent-workspace-workers")
(defvar agent-workspace--awaiting-answer)
(defvar agent-workspace--event-turns)
(defvar agent-workspace--given)
(defvar agent-workspace--messages-waiting)
(defvar agent-workspace--processes-listed)

;; ====== VARIABLES ======

(defconst agent-workspace--removal-talk-seconds 3600
  "Seconds after its turn's end that an agent you wrote to is still talked with.")

(defconst agent-workspace--left-retry 600
  "Seconds before an issue bd didn't unassign is tried again.")

(defconst agent-workspace--left-reading 5
  "Seconds before the crew's log, still being read, is asked again who left.")

(defvar agent-workspace--removal-talked (make-hash-table :test #'eq :weakness 'key)
  "The agents you wrote to since they last took an issue or started.
An agent to t.")

(defvar agent-workspace--removals (make-hash-table :test #'eq :weakness 'key)
  "The agents being removed, given no issue meanwhile: an agent to a plist.
:then and :wanted, as `agent-workspace-coordinator-remove' takes them;
:stop, a function that stops the bd it waits for; :going, non-nil once
nothing calls it off any more: checked, or yours.")

(defvar agent-workspace--left (make-hash-table :test #'equal)
  "The agents that left each project's crew, by its root: a plist.
:names, those that left in this Emacs (the crew's log knows them longer,
unless it's off); :tries, the issues of theirs being unassigned, each to
when it may be tried again, ((ID . TIME)...); :timer, the look to come.")

;; ====== ONE ADDED, ONE WOKEN ======

(cl-defun agent-workspace-coordinator-add (project role &rest keys &key name (loop nil loop-given) &allow-other-keys)
  "Add an agent of ROLE to PROJECT's crew and start it.  Return it.
NAME: its name, a free one of its role's by default.  LOOP: whether the
coordinator gives it issues; left out, as `agent-workspace-loop' says.
ROLE nil, with :worker in KEYS: a worker (workers.el).
KEYS, the others, are `agent-workspace-create''s: with :then, a function,
its worktree is made in the background, and it's in the crew at once.
For example, (agent-workspace-coordinator-add project nil :worker t :loop t).

In crew.json as this returns: Emacs stopped right after, it's in the crew
as it starts again."
  (let* ((agent-workspace-loop (if loop-given loop agent-workspace-loop))
         (agent (apply #'agent-workspace-create
                       :project project :role role :name (or name (agent-workspace-pool-name project (or role "worker")))
                       (cl-loop for (key value) on keys by #'cddr
                                unless (memq key '(:name :loop)) append (list key value)))))
    (agent-workspace-crew-save project)
    agent))

(defun agent-workspace-coordinator-wake (agent)
  "Start AGENT, of the crew and not running, again: the queue is for it too.
Being removed, it no longer is."
  (agent-workspace--removal-off agent 'busy "it's woken")
  (agent-workspace--start agent))

;; ====== WHY ONE STAYS ======

(defun agent-workspace--removal-heard-h (project entry)
  "ENTRY posted in PROJECT's room: whom you write to noted.
A message of yours, to one agent or all.  Called by
`agent-workspace-room-post'."
  (when (eq (plist-get entry :kind) 'you)
    (let ((to (plist-get entry :to)))
      (dolist (agent (agent-workspace-agents project))
        (when (member to (list "all" (agent-workspace-agent-name agent)))
          (puthash agent t agent-workspace--removal-talked))))))

(defun agent-workspace--removal-cursor-p (agent)
  "Non-nil if the cursor is in AGENT's session, on a visible frame."
  (when-let* ((buffer (agent-workspace-agent-buffer agent))
              ((buffer-live-p buffer)))
    (seq-some (lambda (frame)
                (and (frame-visible-p frame)
                     (eq (window-buffer (frame-selected-window frame)) buffer)))
              (frame-list))))

(defun agent-workspace--removal-talking (agent now)
  "Why AGENT is in a conversation with you at NOW, in words, or nil."
  (cond ((agent-workspace--removal-cursor-p agent) "the cursor is in its session")
        ((agent-workspace--typed-p agent) "its prompt has text typed, not sent")
        ((not (gethash agent agent-workspace--removal-talked)) nil)
        ((eq (agent-workspace-agent-state agent) 'done) "you haven't seen its answer yet")
        ((< (- now (agent-workspace--queue-rested-since agent now)) agent-workspace--removal-talk-seconds)
         "you wrote to it a moment ago")))

(defun agent-workspace--removal-message (agent)
  "Why a message keeps AGENT, in words, or nil."
  (let* ((project (agent-workspace-agent-project agent))
         (name (agent-workspace-agent-name agent))
         (its (list name (concat "#" (agent-workspace-agent-role agent)))))
    (agent-workspace--messages-load project)
    (cond ((or (agent-workspace--inbox-for agent (agent-workspace-inbox project))
               (gethash agent agent-workspace--event-turns))
           "an event is queued for it")
          ((agent-workspace--queued-p agent) "a prompt waits in its queue")
          ((or (gethash agent agent-workspace--awaiting-answer)
               (seq-some (lambda (message)
                           (or (member (plist-get message :to) its) (equal (plist-get message :from) name)))
                         (gethash (agent-workspace--root project) agent-workspace--messages-waiting)))
           "a message of its waits")
          ((seq-some (lambda (other)
                       (seq-some (lambda (entry) (equal (plist-get (plist-get entry :message) :from) name))
                                 (gethash other agent-workspace--awaiting-answer)))
                     (agent-workspace-agents project))
           "it waits for another agent's answer"))))

(defun agent-workspace--removal-stays (agent data now)
  "Why AGENT isn't removed at NOW, in words, or nil if nothing holds it.
DATA: the issues as fetched.  From what Emacs knows: its worktree's
apart (`agent-workspace--removal-work-steps')."
  (let* ((project (agent-workspace-agent-project agent))
         (name (agent-workspace-agent-name agent))
         (agents (agent-workspace-agents project))
         (state (agent-workspace-agent-state agent)))
    (cond
     ((agent-workspace-pinned-p agent) "it's pinned")
     ((agent-workspace-on-hold-p agent) "it's held")
     ((agent-workspace--look-until agent) "its step has just ended, and its chat is on screen")
     ((plist-get (agent-workspace-role agent) :leads) "it leads the crew")
     ((agent-workspace-once-p agent) "it was made for one job")
     ((null (cdr (seq-remove #'agent-workspace-once-p agents))) "it's the crew's last agent")
     ((eq state 'hand) "its hand is raised")
     ((agent-workspace--background-p agent) "its background work runs")
     ((not (memq state agent-workspace--queue-rest)) "it isn't at rest")
     ((agent-workspace--queue-holds-p agent data) "it holds an issue")
     ((or (agent-workspace--dispatch-get agent :busy) (agent-workspace--giving-id agent)
          (gethash agent agent-workspace--given))
      "it's taking an issue")
     ((agent-workspace--removal-message agent))
     ((seq-some (lambda (other) (eq (agent-workspace--once-get other :maker) agent)) agents)
      "an agent it made for one job is at work")
     ((seq-some (lambda (monitor) (and (plist-get monitor :temporary) (equal (plist-get monitor :made-by) name)))
                (plist-get (agent-workspace--monitors-state project) :monitors))
      "a temporary monitor it made runs")
     ((agent-workspace--removal-talking agent now)))))

(defun agent-workspace-coordinator-stays (agent &optional now)
  "Why AGENT wouldn't be removed at NOW, in words, or nil: nothing holds it.
NOW: a `float-time', this moment's by default.  By what Emacs knows: what
its worktrees hold is looked at only as it's removed."
  (agent-workspace--removal-stays agent (agent-workspace-issues-data (agent-workspace-agent-project agent))
                                  (or now (float-time))))

(defun agent-workspace--removal-command (agent at-work)
  "A command running in AGENT's worktrees, in words, or nil.
AT-WORK: what runs, just listed (`agent-workspace--at-work-steps').  Not its
session's own processes (its agent's, its shell buffer's): what those run
is its background work."
  (let* ((buffer (agent-workspace-agent-buffer agent))
         (roots (delq nil (mapcar (lambda (process) (and (process-live-p process) (process-id process)))
                                  (delq nil (cons (agent-workspace--session-process buffer)
                                                  (and buffer
                                                       (seq-filter (lambda (process) (eq (process-buffer process) buffer))
                                                                   (process-list))))))))
         (own (mapcan (lambda (pid)
                        (cons pid (mapcar #'car (agent-workspace--background-under pid (plist-get at-work :children)))))
                      roots)))
    (seq-some (lambda (dir)
                (and dir (file-directory-p dir) (agent-workspace--folder-command dir at-work own)))
              (list (agent-workspace--worktree-live agent) (agent-workspace--repositories-dir agent)))))

(iter-defun agent-workspace--removal-work-steps (agent)
  "The steps saying why AGENT's worktrees keep it: (WHY . CHILDREN).
WHY, in words, or nil if nothing there does: work of it that isn't here
yet, changes not committed, a commit no other branch holds, a command
running; git or lsof failing, or the system listing no process, too: what
they hold isn't known.  CHILDREN: each pid's children's, as just listed,
for its session's end."
  (condition-case err
      (let* ((project (agent-workspace-agent-project agent))
             (own (agent-workspace-branch (agent-workspace-agent-name agent)))
             (branch (and (iter-yield-from (agent-workspace--branch-p-steps project own)) own))
             (dir (agent-workspace--worktree-live agent))
             (places (append (and dir (list (list "its worktree" dir branch)))
                             (mapcar (lambda (worktree)
                                       (list (concat "its worktree of " (plist-get worktree :name))
                                             (plist-get worktree :worktree) nil))
                                     (agent-workspace-agent-repositories agent))))
             (why (agent-workspace--work-elsewhere agent))
             (at-work nil))
        (while (and places (not why))
          (pcase-let ((`(,place ,dir ,branch) (pop places)))
            (setq why (cond ((iter-yield-from (agent-workspace--changes-steps dir))
                             (concat place " has changes not committed"))
                            ((iter-yield-from (agent-workspace--lone-commit-steps dir branch))
                             (concat place " has a commit no other branch holds"))))))
        (unless why
          (setq at-work (iter-yield-from (agent-workspace--at-work-steps)))
          (when-let* ((command (agent-workspace--removal-command agent at-work)))
            (setq why (concat "a command runs in its worktree, " command))))
        (cons why (plist-get at-work :children)))
    (error (list (error-message-string err)))))

;; ====== ONE REMOVED ======

(defun agent-workspace-coordinator-leaving-p (agent)
  "Non-nil if AGENT is being removed: the coordinator gives it no issue."
  (and (gethash agent agent-workspace--removals) t))

(cl-defun agent-workspace-coordinator-remove (agent &key asked worktree wanted then)
  "Remove AGENT from its crew, nothing of its work lost.
Return nil if it's accepted, or why it's refused, in words: it isn't free
\(\"it holds an issue\"), or it's being removed already.

Accepted, AGENT gets no issue from now on.  What its worktrees hold is
looked at in the background, the issues asked of bd, then all that Emacs
knows is checked again: it goes, its worktrees with it, or it stays and may
get issues as before.  WANTED, a function of no argument, is called last:
nil, it stays too.  THEN is called with AGENT, STATE and MORE once that's
over.  STATE is one of:
left, it went, git done: MORE, its branches with work that stay, in words;
busy, it stays, by what it does or an issue ready for its role: MORE, why;
work, its worktrees keep it: MORE, why;
unknown, bd didn't say what it holds: MORE, why;
failed, an error: MORE, its message.

ASKED: you ask for it.  It's never refused, WORKTREE is as
`agent-workspace-forget' takes it (nil: you're shown what would be lost,
and asked), and it's gone as this returns, THEN called with left alone;
you quitting, it stays."
  (cond
   (asked (agent-workspace--removal-asked agent worktree then) nil)
   ((agent-workspace-coordinator-leaving-p agent) "it's being removed already")
   ((not (memq agent (agent-workspace-agents (agent-workspace-agent-project agent)))) "it isn't in the crew")
   ((agent-workspace-coordinator-stays agent))
   (t (let ((entry (list :then then :wanted wanted :stop nil :going nil)))
        (puthash agent entry agent-workspace--removals)
        ;; The slowest first: what bd says is new as it goes.
        (agent-workspace--git-go
         (agent-workspace--removal-work-steps agent) (agent-workspace-agent-project agent)
         (lambda (failed found)
           (when (eq entry (gethash agent agent-workspace--removals))
             (if-let* ((why (or failed (car found))))
                 (agent-workspace--removal-off agent 'work why)
               (condition-case err
                   (agent-workspace--removal-ask agent entry (cdr found))
                 (error (agent-workspace--removal-failed agent entry (error-message-string err))))))))
        nil))))

(defun agent-workspace--removal-ask (agent entry children)
  "Bd asked what's ready and in progress, for AGENT's removal ENTRY.
Then its end, CHILDREN given it (`agent-workspace--removal-end')."
  ;; What's ready first: an issue AGENT holds that's claimed in between is
  ;; in the second answer.
  (agent-workspace--removal-bd
   agent entry '("ready" "--json" "--limit" "0")
   (lambda (ready)
     (agent-workspace--removal-bd
      agent entry '("list" "--status" "in_progress" "--json" "--limit" "0")
      (lambda (doing)
        (agent-workspace--removal-end agent entry (list :ready ready :doing doing) children))))))

(defun agent-workspace--removal-asked (agent worktree then)
  "AGENT, that you remove, out of its crew: `agent-workspace-forget'.
WORKTREE and THEN: as `agent-workspace-coordinator-remove' takes them."
  (agent-workspace--removal-off agent 'busy "you remove it yourself")
  (puthash agent (list :going t) agent-workspace--removals)
  (unwind-protect
      (agent-workspace-forget agent worktree
                              (lambda (agent _failed stay) (when then (funcall then agent 'left stay))))
    (remhash agent agent-workspace--removals)
    ;; You quit: it's there still, free maybe.
    (when (memq agent (agent-workspace-agents (agent-workspace-agent-project agent)))
      (agent-workspace--dispatch-soon (agent-workspace-agent-project agent)))))

(defun agent-workspace--removal-bd (agent entry args then)
  "Bd run with ARGS as the coordinator, for AGENT's removal ENTRY.
THEN called with the issues it answers, unless the removal is over by then.
Bd failing, AGENT stays: what it holds isn't known.  An error too: it's
raised in a process's sentinel, and AGENT would be leaving for ever."
  (plist-put
   entry :stop
   (agent-workspace--bd-ask
    (agent-workspace-agent-project agent) agent-workspace-coordinator-name args
    (lambda (result)
      (when (eq entry (gethash agent agent-workspace--removals))
        (condition-case err
            (let ((read (agent-workspace--flow-bd-read result)))
              (if (or (null result) (eq read 'error))
                  (agent-workspace--removal-off
                   agent 'unknown (concat "what it holds isn't known: " (agent-workspace--coordinator-failed result)))
                (funcall then (mapcar #'agent-workspace--issue read))))
          (error (agent-workspace--removal-failed agent entry (error-message-string err)))))))))

(defun agent-workspace--removal-failed (agent entry why)
  "AGENT's removal ENTRY stopped on an error, WHY: said to who asked.
In its crew still, or out of it already."
  (plist-put entry :going nil)
  (agent-workspace--removal-off agent 'failed why)
  (unless (memq agent (agent-workspace-agents (agent-workspace-agent-project agent)))
    (agent-workspace-crew-save (agent-workspace-agent-project agent))))

(defun agent-workspace--removal-off (agent state why)
  "AGENT's removal, if one is under way, called off: it may get issues again.
STATE and WHY: for its :then (`agent-workspace-coordinator-remove').  One
that's going already isn't."
  (when-let* ((entry (gethash agent agent-workspace--removals))
              ((not (plist-get entry :going))))
    (remhash agent agent-workspace--removals)
    (when (plist-get entry :stop) (funcall (plist-get entry :stop)))
    (agent-workspace--dispatch-soon (agent-workspace-agent-project agent))
    (when (plist-get entry :then) (funcall (plist-get entry :then) agent state why))))

(defun agent-workspace--removal-ready (agent data)
  "Why AGENT stays for an issue of DATA's, ready for its role, or nil.
One nobody has, that isn't on its way to another agent, and that no limit
keeps waiting (coordinator-pool.el).  Only a worker is given one."
  (let* ((project (agent-workspace-agent-project agent))
         (agents (agent-workspace-agents project))
         (pool (and (agent-workspace-worker-p agent) (agent-workspace--pool project))))
    (when-let* ((issue (seq-find (lambda (issue)
                                   (and pool
                                        (agent-workspace--takes-role-p agent (plist-get issue :role))
                                        (not (agent-workspace--pool-full pool (plist-get issue :role)))
                                        (not (seq-some (lambda (other)
                                                         (equal (agent-workspace--giving-id other)
                                                                (plist-get issue :id)))
                                                       agents))))
                                 (agent-workspace--queue-ready project data agents))))
      (format "%s is ready for a %s" (plist-get issue :id) (plist-get issue :role)))))

(defun agent-workspace--removal-end (agent entry data children)
  "AGENT out of its crew, or not: its removal ENTRY checked again on DATA.
DATA: the issues ready and in progress, as bd just said.  Nothing of Emacs
runs between these checks and its leaving.  Nothing in its worktrees kept
it, before bd was asked; what git finds there since, it doesn't remove.
CHILDREN: each pid's children's, listed then, for its session's end."
  (let* ((project (agent-workspace-agent-project agent))
         (now (float-time))
         (wanted (plist-get entry :wanted))
         (then (plist-get entry :then))
         (busy (cond ((agent-workspace-paused-p project) "the crew is paused")
                     ((agent-workspace--removal-stays agent data now))
                     ((agent-workspace--removal-ready agent data))
                     ((and wanted (not (funcall wanted))) "it's no longer one too many"))))
    (cond
     (busy
      (agent-workspace--removal-off agent 'busy busy)
      ;; The issue list may not know what bd just said.
      (agent-workspace--issues-refresh project))
     (t
      (plist-put entry :going t)
      (let ((agent-workspace--processes-listed children))
        (agent-workspace-forget agent 'tidy
                                ;; A worktree git doesn't remove is said there.
                                (lambda (agent _failed stay) (when then (funcall then agent 'left stay)))))
      (remhash agent agent-workspace--removals)
      ;; Emacs stopped right after: it isn't started again.
      (agent-workspace-crew-save project)))))

(defun agent-workspace--removal-changed-h (agent what)
  "AGENT's WHAT changed: its removal called off if it does something again.
Its conversation with you forgotten as it takes an issue or starts anew;
one that left noted, for its issues (`agent-workspace--left-pass-on').  In
`agent-workspace-change-functions'."
  (let ((took (and (eq what 'issue) (agent-workspace-agent-issue agent))))
    (when (or (eq what 'session) took)
      (remhash agent agent-workspace--removal-talked))
    (when (or (eq what 'session) took
              (and (eq what 'state) (not (memq (agent-workspace-agent-state agent) agent-workspace--queue-rest))))
      (agent-workspace--removal-off agent 'busy "it did something meanwhile"))
    (when (eq what 'forgotten)
      (agent-workspace--removal-off agent 'busy "it left the crew meanwhile")
      (let ((project (agent-workspace-agent-project agent)))
        (agent-workspace--left-put project :names (cons (agent-workspace-agent-name agent)
                                                        (agent-workspace--left-get project :names)))
        (agent-workspace--left-pass-on project)))))

(defun agent-workspace--removal-closing-h (project)
  "PROJECT's crew closing: nobody is removed, nothing of theirs unassigned.
In `agent-workspace-closing-functions'."
  (dolist (agent (agent-workspace-agents project))
    (agent-workspace--removal-off agent 'busy "the crew closes"))
  (when-let* ((timer (agent-workspace--left-get project :timer)))
    (cancel-timer timer)
    (agent-workspace--left-put project :timer nil)))

;; ====== WORK THAT WAITS FOR ONE THAT LEFT ======

(defun agent-workspace--left-get (project key)
  "KEY of the agents that left PROJECT's crew (variable `agent-workspace--left')."
  (plist-get (gethash (agent-workspace--root project) agent-workspace--left) key))

(defun agent-workspace--left-put (project key value)
  "KEY of the agents that left PROJECT's crew now VALUE."
  (let ((root (agent-workspace--root project)))
    (puthash root (plist-put (gethash root agent-workspace--left) key value) agent-workspace--left)))

(defun agent-workspace--left-names (project)
  "The names of the agents PROJECT's crew had, by its log and this Emacs."
  (append (agent-workspace--left-get project :names)
          (delete-dups (delq nil (mapcar (lambda (entry) (plist-get entry :agent))
                                         (agent-workspace-log-entries project))))))

(defun agent-workspace--left-unowned (project)
  "PROJECT's ready issues of its roles' assigned to nobody of its crew.
To an agent that left it, or to somebody who never was in it."
  (let ((members (agent-workspace-crew-members project)))
    (seq-filter (lambda (issue)
                  (and (plist-get issue :role)
                       (not (member (plist-get issue :assignee) '(nil "")))
                       (not (assoc (plist-get issue :assignee) members))))
                (plist-get (agent-workspace-issues-data project) :ready))))

(defun agent-workspace--left-pass-on (project)
  "PROJECT's issues that wait for an agent that left unassigned, by bd.
Nobody takes one: an issue assigned to an agent is that one's alone.  One
of somebody who never was in the crew is theirs.
In the background, each said.  Bd failing: said, tried again in 10
minutes.  One given to another, or taken, meanwhile is left as it is.  Not
while its crew is paused."
  (when-let* (((agent-workspace-agents project))
              ((not (agent-workspace-paused-p project)))
              (unowned (agent-workspace--left-unowned project)))
    (let* ((now (float-time))
           (names (agent-workspace--left-names project))
           (returned (seq-filter (lambda (issue) (member (plist-get issue :assignee) names)) unowned))
           (tries (seq-filter (pcase-lambda (`(,id . ,_))
                                (seq-some (lambda (issue) (equal (plist-get issue :id) id)) returned))
                              (agent-workspace--left-get project :tries))))
      (dolist (issue returned)
        (let ((id (plist-get issue :id)))
          (when (<= (or (cdr (assoc id tries)) 0) now)
            (setf (alist-get id tries nil nil #'equal) (+ now agent-workspace--left-retry))
            (agent-workspace--left-unassign project issue))))
      (agent-workspace--left-put project :tries tries)
      ;; Its log being read, one that left isn't known yet.
      (when (or tries (plist-get (agent-workspace--log-get project) :reading))
        (agent-workspace--left-later project
                                     (if (plist-get (agent-workspace--log-get project) :reading)
                                         agent-workspace--left-reading
                                       (max 1 (- (apply #'min (mapcar #'cdr tries)) now))))))))

(defun agent-workspace--left-later (project seconds)
  "PROJECT's issues of agents that left looked at in SECONDS, once."
  (when-let* ((timer (agent-workspace--left-get project :timer)))
    (cancel-timer timer))
  (agent-workspace--left-put project :timer
                             (run-at-time seconds nil #'agent-workspace--left-pass-on (agent-workspace--root project))))

(defun agent-workspace--left-unassign (project issue)
  "ISSUE of PROJECT, assigned to an agent that left, made nobody's, and said.
No longer its, or open, by then: left as it is, nothing said."
  (let ((id (plist-get issue :id))
        (name (plist-get issue :assignee)))
    (agent-workspace-coordinator-unassign
     project id name
     (lambda (result)
       (unless (eql (car-safe result) 13)
         (agent-workspace-room-post
          project :kind 'note
          :text (format (if (eql (car-safe result) 0)
                            "%s was assigned to %s, who left the crew: any worker takes it"
                          "couldn't unassign %s, assigned to %s, who left the crew: if it's still so, tried again in 10m for any worker")
                        id name)))
       (agent-workspace--issues-refresh project)
       (agent-workspace--dispatch-soon project)))))

(defun agent-workspace--left-fetched-h (project _data)
  "PROJECT's issues fetched: those of agents that left unassigned.
In `agent-workspace-issues-fetched-functions'."
  (agent-workspace--left-pass-on project))

(provide 'agent-workspace-coordinator-agents)

;;; agent-workspace-coordinator-agents.el ends here
