;;; agent-workspace-coordinator-queue.el --- The coordinator's queue, and its workers  -*- lexical-binding: t; -*-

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

;; What waits for each role of a crew, and the workers there for it, as the
;; coordinator knows it (`agent-workspace-coordinator-queue'): for each role,
;; the ready issues nobody has and since when, those in progress and whose; for
;; all of them, the workers that are free, that start, that are about to be free,
;; that don't run, that are idle and since when.  Workers are one pool: each
;; takes an issue of any role.
;;
;; It says what is, and decides nothing: how many workers there should be is
;; scaling's (scaling-decide.el), which reads this alone, and no issue.
;;
;; A role's queue is what the coordinator would give a free worker: an
;; issue assigned to someone isn't in it, nor one that no agent does (an epic,
;; one at a step of yours, or at one that code does: a script, a merge), nor
;; one an agent just took, though the issues were fetched before.
;;
;; About to be free: a worker whose issue went (it handed it on with finish)
;; while its turn goes on, for the few seconds that turn takes to end.  Until
;; `agent-workspace--queue-ending-most' seconds after, no longer: its turn may
;; go on to something else.  One in its minute to look (holds.el) is too,
;; until that's over.  One you hold is neither free nor about to be.
;;
;; From what Emacs has already: the issue list as last fetched, the pulse's
;; histories (since when each issue is ready) and closed issues (a role's
;; pace), the crew's states.  No bd command is run or waited for; the
;; histories not read yet are read in the background when asked
;; (`agent-workspace-coordinator-queue-read').

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-app)
(require 'agent-workspace-issues)
(require 'agent-workspace-pulse)
(require 'agent-workspace-coordinator)
(require 'agent-workspace-coordinator-pool)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--look-until "agent-workspace-holds")
(declare-function agent-workspace-on-hold-p "agent-workspace-holds")
(declare-function agent-workspace--at-rest-p "agent-workspace-free")
(declare-function agent-workspace--rests-next-p "agent-workspace-free")
(declare-function agent-workspace--dispatch-active-p "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--dispatch-get "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace-coordinator-leaving-p "agent-workspace-coordinator-agents")
(declare-function agent-workspace-once-p "agent-workspace-once")
(declare-function agent-workspace-roles "agent-workspace-roles")
(defvar agent-workspace--roles-checked)

;; ====== VARIABLES ======

(defconst agent-workspace--queue-rest '(desk done nap asleep)
  "An agent's states in which it does nothing: it may be idle.")

(defvar agent-workspace--queue-rested (make-hash-table :test #'eq :weakness 'key)
  "Since when each agent does nothing: an agent to a `float-time'.")

(defconst agent-workspace--queue-ending-most 30
  "Seconds after its issue went that a worker still in its turn ends it.
Past them it isn't about to be free any more: it's at work.")

(defvar agent-workspace--queue-ending (make-hash-table :test #'eq :weakness 'key)
  "When each agent's issue went while its turn went on: to a `float-time'.
Kept until it has another, or that turn is over and it does something else.")

;; ====== FREE, AND IDLE SINCE ======

(defun agent-workspace--queue-holds-p (agent data)
  "Non-nil if AGENT holds an issue: its own, or one of DATA's assigned to it.
DATA: the issues as fetched, those in progress, and those ready (one you
assigned to it)."
  (or (agent-workspace-agent-issue agent)
      (seq-some (lambda (issue) (equal (plist-get issue :assignee) (agent-workspace-agent-name agent)))
                (append (plist-get data :doing) (plist-get data :ready)))))

(defun agent-workspace--queue-free-p (agent data)
  "Non-nil if AGENT, a worker, would be given an issue of the queue now.
Its loop on, not held nor in its minute to look (holds.el), at rest
\(free.el), holding no issue of DATA's, the issues as fetched, none on its way
to it, and not being removed.  Done with its turn,
its issue still in progress (it asked you something in its reply, say), it
isn't: it waits for you."
  (and (agent-workspace--dispatch-active-p agent)
       (not (agent-workspace--look-until agent))
       (agent-workspace--at-rest-p agent)
       (not (agent-workspace-coordinator-leaving-p agent))
       (not (agent-workspace--giving-id agent))
       (not (agent-workspace--queue-holds-p agent data))))

(defun agent-workspace--queue-ending-until (agent data now)
  "Until when AGENT, a worker, counts as about to be free by NOW, or nil.
Its issue went while its turn went on, less than
`agent-workspace--queue-ending-most' seconds ago, that turn still going on
or just over, and nothing known keeps it from an issue then: its loop on,
nothing queued, typed or on its way to it, not being removed, holding none of
DATA's, the issues as fetched.  Not one that is free already
\(`agent-workspace--queue-free-p').  In its minute to look, at rest: until
that's over."
  (if (agent-workspace--look-until agent)
      (and (memq (agent-workspace-agent-state agent) agent-workspace--queue-rest)
           (agent-workspace--dispatch-active-p agent)
           (agent-workspace--rests-next-p agent)
           (not (agent-workspace-coordinator-leaving-p agent))
           (agent-workspace--look-until agent))
    (agent-workspace--queue-turn-until agent data now)))

(defun agent-workspace--queue-turn-until (agent data now)
  "Until when AGENT, its turn ending, counts as about to be free by NOW, or nil.
DATA: the issues as fetched (`agent-workspace--queue-ending-until')."
  (when-let* ((since (gethash agent agent-workspace--queue-ending))
              (until (+ since agent-workspace--queue-ending-most))
              ((< now until))
              ((memq (agent-workspace-agent-state agent) '(working desk done nap)))
              ((agent-workspace--dispatch-active-p agent))
              ((agent-workspace--rests-next-p agent))
              ((not (agent-workspace-coordinator-leaving-p agent)))
              ;; Fetched before its issue went, DATA has it in progress still.
              ((not (agent-workspace--queue-holds-p
                     agent (if (> (or (plist-get data :started) 0) since) data
                             (list :ready (plist-get data :ready))))))
              ((not (agent-workspace--queue-free-p agent data))))
    until))

(defun agent-workspace--queue-startable-p (agent data)
  "Non-nil if AGENT doesn't run, and once started again is given an issue.
A worker, asleep, or stuck (its session didn't start, too many failures), its
loop on, not held, and holding no issue of DATA's.  Not one tried again in a
moment."
  (and (agent-workspace-worker-p agent)
       (agent-workspace-agent-loop agent)
       (not (agent-workspace-on-hold-p agent))
       (memq (agent-workspace-agent-state agent) '(asleep stuck))
       (not (agent-workspace--dispatch-get agent :timer))
       (not (agent-workspace--queue-holds-p agent data))))

(defun agent-workspace--queue-starting-p (agent data)
  "Non-nil if AGENT starts, and is given an issue then.
A worker, its loop on, not held, waking or tried again in a moment, holding
none of DATA's, the issues as fetched: not one that starts for the issue it
has."
  (and (agent-workspace-worker-p agent)
       (agent-workspace-agent-loop agent)
       (not (agent-workspace-on-hold-p agent))
       (pcase (agent-workspace-agent-state agent)
         ('waking t)
         ('stuck (agent-workspace--dispatch-get agent :timer)))
       (not (agent-workspace--giving-id agent))
       (not (agent-workspace--queue-holds-p agent data))
       t))

(defun agent-workspace--queue-running-p (agent data)
  "Non-nil if AGENT runs: not asleep, nor stuck and to be started again.
DATA: the issues as fetched."
  (not (or (eq (agent-workspace-agent-state agent) 'asleep)
           (agent-workspace--queue-startable-p agent data))))

(defun agent-workspace--queue-changed-h (agent what)
  "Keep since when AGENT does nothing, as WHAT (its state, its issue) changes.
And since when it's about to be free: its issue gone in the middle of its
turn, until its hand is raised, it waits on something or another turn starts.
Its session started again at rest doesn't begin it anew: it did nothing
before.  An issue taken from it does: until then it held one.  In
`agent-workspace-change-functions'."
  (let ((state (agent-workspace-agent-state agent)))
    (pcase what
      ('state (when (or (not (memq state '(working desk done nap)))
                        ;; From rest: another turn.
                        (and (eq state 'working) (gethash agent agent-workspace--queue-rested)))
                (remhash agent agent-workspace--queue-ending))
              (cond ((memq state agent-workspace--queue-rest)
                     (agent-workspace--queue-rested-since agent (float-time)))
                    ((not (eq state 'waking))
                     (remhash agent agent-workspace--queue-rested))))
      ('issue (cond ((agent-workspace-agent-issue agent) (remhash agent agent-workspace--queue-ending))
                    ((and (eq state 'working) (not (gethash agent agent-workspace--queue-ending)))
                     (puthash agent (float-time) agent-workspace--queue-ending)))
              (when (memq state agent-workspace--queue-rest)
                (puthash agent (float-time) agent-workspace--queue-rested))))))

(defun agent-workspace--queue-rested-since (agent now)
  "Since when AGENT, at rest, does nothing: NOW if it wasn't seen coming to it."
  (or (gethash agent agent-workspace--queue-rested)
      (puthash agent now agent-workspace--queue-rested)))

(defun agent-workspace--queue-idle-since (agent data now)
  "Since when AGENT is idle by NOW, a `float-time', or nil if it isn't.
Idle: at rest, holding no issue, none of DATA's (the issues as fetched) in
progress or ready its own."
  (and (memq (agent-workspace-agent-state agent) agent-workspace--queue-rest)
       (not (agent-workspace--queue-holds-p agent data))
       (agent-workspace--queue-rested-since agent now)))

;; ====== THE QUEUE ======

(defun agent-workspace--queue-unknown (project)
  "Why what waits in PROJECT isn't known, in words, or nil if it is."
  (if (not (agent-workspace--app project))
      "its app isn't open in Emacs"
    (let ((data (buffer-local-value 'agent-workspace--issues-data (agent-workspace--issues-buffer project))))
      (cond ((not data) "its issues aren't fetched yet")
            ((plist-get data :error) "bd didn't give its issues")))))

(defun agent-workspace--queue-crew (project)
  "PROJECT's agents but those gone home."
  (seq-remove (lambda (agent) (eq (agent-workspace-agent-state agent) 'home))
              (agent-workspace-agents project)))

(defun agent-workspace--queue-ready (project data agents)
  "The ready issues of DATA that PROJECT's coordinator may give anyone.
Nobody's, for an agent to do, and not one of AGENTS' own, nor on its way to
one: it took it since DATA was fetched.  Each with its :role, the one it's for
by its step."
  (let ((taken (delq nil (append (mapcar #'agent-workspace-agent-issue agents)
                                 (mapcar #'agent-workspace--giving-id agents)))))
    (seq-keep (lambda (issue)
                (when-let* (((member (plist-get issue :assignee) '(nil "")))
                            ((not (member (plist-get issue :id) taken)))
                            (role (agent-workspace--coordinator-queue-role project issue)))
                  (plist-put (copy-sequence issue) :role role)))
              (plist-get data :ready))))

(defun agent-workspace--queue-of (project data agents closed history now)
  "PROJECT's queue at NOW: `agent-workspace-coordinator-queue''s, known.
DATA: the issues as fetched; AGENTS: its crew, none gone home; CLOSED:
the issues closed over the pulse's days, HISTORY: the histories it read,
nil while either isn't known."
  (let* ((agent-workspace--roles-checked (or agent-workspace--roles-checked t))
         (lasting (seq-remove #'agent-workspace-once-p agents))
         (workers (seq-filter #'agent-workspace-worker-p agents))
         (waiting (agent-workspace--queue-ready project data agents))
         (days (agent-workspace--pulse-days-to now agent-workspace--pulse-week))
         (flow (agent-workspace--pulse-roles
                project (list :ready waiting :doing (plist-get data :doing))
                lasting (agent-workspace--pulse-closed-all closed data) history
                (agent-workspace--pulse-day now) (- (cdr (car days)) (* 12 3600)) now))
         ;; Read since it last changed: an older one doesn't know it was
         ;; handed on, say.
         (read-p (lambda (id)
                   (when-let* ((entry (and history (gethash id history))))
                     (equal (plist-get entry :updated)
                            (or (alist-get id (plist-get data :updated) nil nil #'equal) "")))))
         (of-role (lambda (role) (lambda (issue) (equal (plist-get issue :role) role))))
         (doing (mapcar (lambda (issue)
                          (plist-put (copy-sequence issue) :role
                                     (agent-workspace--issue-role project (plist-get issue :labels))))
                        (plist-get data :doing))))
    (list
     :agents agents
     :running (seq-filter (lambda (agent) (agent-workspace--queue-running-p agent data)) agents)
     :workers workers
     :free (seq-filter (lambda (agent) (agent-workspace--queue-free-p agent data)) workers)
     :starting (seq-filter (lambda (agent) (agent-workspace--queue-starting-p agent data)) workers)
     :ending (seq-sort-by #'cdr #'>
                          (seq-keep (lambda (agent)
                                      (when-let* ((until (agent-workspace--queue-ending-until agent data now)))
                                        (cons agent until)))
                                    workers))
     :startable (seq-sort-by (lambda (agent) (if (eq (agent-workspace-agent-state agent) 'asleep) 0 1)) #'<
                             (seq-filter (lambda (agent) (agent-workspace--queue-startable-p agent data)) workers))
     :idle (seq-sort-by #'cdr #'<
                        (seq-keep (lambda (agent)
                                    (when-let* ((since (agent-workspace--queue-idle-since agent data now)))
                                      (cons agent since)))
                                  workers))
     :ready waiting
     :roles
     (mapcar
      (pcase-lambda (`(,role . ,spec))
        (let ((row (seq-find (lambda (row) (equal (plist-get row :role) role)) flow)))
          (list :role role :labels (plist-get spec :labels) :leads (plist-get spec :leads) :max (plist-get spec :max)
                :ready (seq-filter (funcall of-role role) waiting)
                :since (seq-filter (pcase-lambda (`(,id . ,_)) (funcall read-p id)) (plist-get row :since))
                :doing (seq-filter (funcall of-role role) doing)
                :pace (plist-get row :pace)
                :agents (seq-filter (lambda (agent) (equal (agent-workspace-agent-role agent) role)) lasting))))
      (agent-workspace-roles project)))))

(defun agent-workspace-coordinator-queue (project &optional now)
  "What waits for each of PROJECT's roles at NOW, and the workers there for it.

NOW: a `float-time', this moment's by default.  Return a plist:
:unknown, why the issues aren't known, in words (its app isn't open, bd
failed...), or nil; :agents, the crew's but those gone home; :running,
those of them that run (not asleep, nor stuck and to be started again);
:workers, its workers; of them, :free, those that would be given an issue now,
:starting, those that start, and would be then, :ending, those about to be
free, ((AGENT . UNTIL)...), their issue handed on and their turn ending, each
until when it counts as such, the latest first, :startable, those that don't
run, and would be once started again, those asleep first, and :idle, those
that do nothing and hold no issue, ((AGENT . SINCE)...), the one idle the
longest first; :ready, the ready issues nobody has, each its :role, in the
order they're given out; :roles, a plist for each role, in the roles' order,
its :role alone while the issues aren't known:

:role, its name; :labels, :leads and :max, as its file has them;
:ready, the ready issues for it that nobody has, those sent back too, in
the issue list's order; :since, since when, ((ID . TIME)...), those alone
whose history was read since they last changed; :doing, the issues in
progress with its label, each its :assignee;
:pace, the seconds one takes, or nil (`agent-workspace--pulse-roles');
:agents, those of that role now, the workers with an issue of it too, those
made for one job left out.  Only :agents, :running and :roles while the
issues aren't known.

For example, (:role \"builder\" :ready ((:id \"demo-1\" ...)) :since
\((\"demo-1\" . 1766512800.0)) :doing nil :agents (AGENT) ...).

From what Emacs has already: nothing is run, nothing changed."
  (let* ((now (or now (float-time)))
         (unknown (agent-workspace--queue-unknown project))
         (agents (agent-workspace--queue-crew project))
         (data (agent-workspace-issues-data project)))
    (if unknown
        (list :unknown unknown
              :agents agents
              :running (seq-filter (lambda (agent) (agent-workspace--queue-running-p agent data)) agents)
              :roles (mapcar (pcase-lambda (`(,role . ,_)) (list :role role)) (agent-workspace-roles project)))
      (let ((pulse (agent-workspace--pulse-buffer project)))
        (agent-workspace--queue-of
         project
         (buffer-local-value 'agent-workspace--issues-data (agent-workspace--issues-buffer project))
         agents
         (buffer-local-value 'agent-workspace--pulse-closed pulse)
         ;; Without the closed ones, a blocker closed yesterday isn't known:
         ;; no wait is.
         (and (buffer-local-value 'agent-workspace--pulse-closed-day pulse)
              (buffer-local-value 'agent-workspace--pulse-history pulse))
         now)))))

(defun agent-workspace-coordinator-queue-read (project)
  "Read since when each of PROJECT's ready issues waits, in the background.
Only the histories not read since their issue last changed: the queue's
:since has them once they're there.  Nothing without a pulse."
  (agent-workspace--pulse-read-ready project))

(provide 'agent-workspace-coordinator-queue)

;;; agent-workspace-coordinator-queue.el ends here
