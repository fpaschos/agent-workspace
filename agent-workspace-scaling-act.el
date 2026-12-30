;;; agent-workspace-scaling-act.el --- A crew scaled up by its queues  -*- lexical-binding: t; -*-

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

;; With scaling on (scaling.el), the workers its decisions ask for
;; (scaling-decide.el) added to the crew, nobody asked; with none to add, one
;; it no longer needs removed (scaling-remove.el).
;;
;; It changes the crew by three functions of the coordinator alone
;; (coordinator-agents.el): one added, one woken, one removed.  It never reads
;; nor changes an issue: the coordinator's queue says what waits, and the
;; coordinator gives the issues out.
;;
;; WHEN IT LOOKS
;; While the crew runs, its app open and its switch on: a moment after its
;; issues are fetched, or an agent changes (its state, its issue, its loop,
;; one made or gone), a burst of them once; and every minute, for the waits;
;; as one about to be free no longer counts, an issue ready for it.
;; Off, no timer runs.  What's asked is what Emacs knows already; the ready
;; issues' histories (since when each waits) are read each minute by the
;; coordinator, in the background, only those not read yet, its app shown or
;; not.
;;
;; ONE AT A TIME
;; A look starts one worker at most, its worktree made in the background, then
;; looks again.  It counts from then on: starting, free, or on the issue it
;; took, even while the issue list is from before that.  So does one started
;; again from crew.json, which is written as soon as one is added: an issue
;; waiting never starts two, Emacs restarted or not.
;;
;; Its loop is on, whatever `agent-workspace-loop' says: the coordinator
;; gives it the issue: the first one ready then, of any role, maybe not the one
;; it was added for.  While a worker is being removed, none is started: an issue
;; ready for it calls the removal off.  A worker that doesn't run is started
;; again instead of a new one (asleep, or stuck without an issue:
;; coordinator-queue.el; one scaling added whose session ended too), but one
;; on hold (holds.el): it would take no issue.
;;
;; WHAT IT SAYS
;; In the room: each worker added or woken, and why; a limit that stops it
;; while issues wait, or the crew has fewer workers than its min, once, until
;; the role has no issue ready, gets a worker or meets another limit.
;; In the crew's log (log.el), a scaling line for each of these, one removed,
;; one that should go but is kept, and a failure, with the role it's for, if
;; one, and why (`agent-workspace--scaling-log'): it lasts, Emacs restarted or
;; not.  One kept is said once for a reason, again once that's another or it had
;; an issue.  A look that finds nothing new: no line.
;;
;; To the shell (bin/agent-workspace status), what's decided as it asks, and
;; which of the workers that may go something keeps, and why, in the words of
;; the flow's pane (`agent-workspace--scaling-stays', scaling-remove.el).
;;
;; In the header lines of the minimap and of the crew under treemacs
;; (`agent-workspace--scaling-text'): ⇅ and the crew's agents of max_agents.
;;
;; On the app's stage, the flow's bar says that too, and its pane what the
;; last look decided, and the crew's log's last scaling lines
;; (flow-pane-scaling.el).
;;
;; A FAILURE
;; An agent that can't be made, or one started that's stuck (the coordinator's
;; tries over) or gone before it took an issue or napped: said, and the
;; role's next try waits 10 minutes, then 20, 40, an hour at most, till one
;; starts well.  The next try starts that same agent again.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-app-look)
(require 'agent-workspace-app)
(require 'agent-workspace-roles)
(require 'agent-workspace-pulse)
(require 'agent-workspace-coordinator-pool)
(require 'agent-workspace-coordinator-queue)
(require 'agent-workspace-coordinator-agents)
(require 'agent-workspace-scaling)
(require 'agent-workspace-scaling-decide)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--flow-pane-scaling-looked "agent-workspace-flow-pane")
(declare-function agent-workspace--log-write "agent-workspace-log")
(declare-function agent-workspace--dispatch-get "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--scaling-leave "agent-workspace-scaling-remove")
(declare-function agent-workspace--scaling-stays "agent-workspace-scaling-remove")
(declare-function agent-workspace-room-post "agent-workspace-room")
(declare-function agent-workspace-on-hold-p "agent-workspace-holds")
(declare-function agent-workspace-paused-p "agent-workspace-pause")
(defvar agent-workspace--roles-checked)

;; ====== VARIABLES ======

(defconst agent-workspace--scaling-every 60
  "Seconds between two looks while nothing changes: a wait grows by itself.")

(defconst agent-workspace--scaling-moment 1
  "Seconds after a change that it looks (a burst of changes: one look).")

(defconst agent-workspace--scaling-retry 600
  "Seconds before a role's next try, once one failed; twice that after each.")

(defconst agent-workspace--scaling-retry-most 3600
  "The most seconds before a role's next try.")

(defvar agent-workspace--scaling-runs (make-hash-table :test #'equal)
  "The projects whose crews are scaled: a project's root to a plist.
:timer, its next look; :soon, non-nil if that comes from a change; :said,
the limits said, ((ROLE . LIMIT)...), ROLE nil for the pool's min;
:decisions, the last look's, and :unknown, why the queues weren't known then,
or nil: what the flow's pane says (flow-pane-scaling.el); :held, the decisions a
limit stops now, issues waiting; :did, the last thing it did, (TIME . TEXT);
:tries,
\((ROLE . TRY)...), TRY a plist: :agent, the one started and not known to
work yet, :failures, in a row, :until, when its next may be.")

(defvar agent-workspace--scaling-adding nil
  "Non-nil while scaling makes an agent: marked as it's made.")

(defun agent-workspace--scaling-get (project key)
  "KEY of PROJECT's scaling (variable `agent-workspace--scaling-runs')."
  (plist-get (gethash (agent-workspace--root project) agent-workspace--scaling-runs) key))

(defun agent-workspace--scaling-put (project key value)
  "KEY of PROJECT's scaling now VALUE."
  (let ((root (agent-workspace--root project)))
    (puthash root (plist-put (gethash root agent-workspace--scaling-runs) key value)
             agent-workspace--scaling-runs)))

(defun agent-workspace--scaling-role-put (project key role value)
  "ROLE's VALUE in KEY of PROJECT's scaling, an alist by role; nil: none."
  (agent-workspace--scaling-put
   project key (append (and value (list (cons role value)))
                       (seq-remove (lambda (entry) (equal (car entry) role))
                                   (agent-workspace--scaling-get project key)))))

(defun agent-workspace--scaling-try (project role)
  "ROLE's try in PROJECT's scaling, a plist, or nil."
  (cdr (assoc role (agent-workspace--scaling-get project :tries))))

(defun agent-workspace--scaling-say (project name format &rest args)
  "FORMAT with ARGS said in PROJECT's room, of the agent NAME (nil: none)."
  (apply #'agent-workspace-room-post project :kind 'note :text (apply #'format format args)
         (and name (list :agent name))))

(defun agent-workspace--scaling-none-text (role)
  "That no worker is added for ROLE, or up to the pool's min (nil), in words."
  (if role (format "no worker added for the role %s" role) "no worker added"))

(defun agent-workspace--scaling-log (project action role name why)
  "ACTION of scaling's for ROLE written in PROJECT's crew's log, WHY in words.
ROLE nil: for no role, the pool's.
ACTION: added, woken, started (again), removed, kept (one that should go),
failed, or held (a limit stops it).  NAME: its agent, or nil."
  (agent-workspace--log-write project (list :kind 'scaling :action action :agent name :role role :why why)))

(defun agent-workspace--scaling-did (project action role name why)
  "ACTION, what scaling just did to NAME, of ROLE, in PROJECT, WHY: said, kept.
ACTION as `agent-workspace--scaling-log' has it.  The last one is what
hovering its count says."
  (let ((text (format "%s by scaling%s: %s" (if (eq action 'started) "started again" action)
                      ;; A worker added has no role to say whose issues it's for.
                      (if role (format " for the role %s" role) "") why)))
    (agent-workspace--scaling-put project :did (cons (float-time) (concat name " " text)))
    (agent-workspace--scaling-say project name "%s" text)
    (agent-workspace--scaling-log project action role name why)))

;; ====== ITS TRIES ======

(defun agent-workspace--scaling-tried-until (project role now)
  "When ROLE of PROJECT may be tried again, if that's after NOW, or nil."
  (when-let* ((until (plist-get (agent-workspace--scaling-try project role) :until))
              ((> until now)))
    until))

(defun agent-workspace--scaling-failed (project role name why now)
  "ROLE's try in PROJECT failed at NOW, WHY: said, its next one later.
NAME: the agent that didn't start, or nil if none was made."
  (let* ((failures (1+ (or (plist-get (agent-workspace--scaling-try project role) :failures) 0)))
         (wait (min agent-workspace--scaling-retry-most
                    (* agent-workspace--scaling-retry (expt 2 (min 10 (1- failures))))))
         (text (format "%s: %s; scaling tries again in %s"
                       (if name "didn't start" (agent-workspace--scaling-none-text role))
                       (car (split-string why "\n")) (agent-workspace--pulse-duration wait))))
    (agent-workspace--scaling-role-put project :tries role (list :failures failures :until (+ now wait)))
    (agent-workspace--scaling-say project name "%s" text)
    (agent-workspace--scaling-log project 'failed role name text)))

(defun agent-workspace--scaling-tries-look (project now)
  "How PROJECT's agents last started do at NOW.
One that took an issue, napped or works: well, its role's failures
forgotten.  One stuck, not to be tried again, or whose session
ended: failed.  Else it's still to be seen."
  (pcase-dolist (`(,role . ,try) (agent-workspace--scaling-get project :tries))
    (when-let* ((agent (plist-get try :agent)))
      (let ((state (agent-workspace-agent-state agent)))
        (cond
         ;; Gone from the crew: not its failure.
         ((not (memq agent (agent-workspace-agents project)))
          (agent-workspace--scaling-role-put project :tries role nil))
         ((and (eq state 'stuck) (not (agent-workspace-agent-issue agent)))
          (unless (agent-workspace--dispatch-get agent :timer)
            (agent-workspace--scaling-failed project role (agent-workspace-agent-name agent)
                                             (or (agent-workspace-agent-error agent) "stuck") now)))
         ((eq state 'home)
          (agent-workspace--scaling-failed project role (agent-workspace-agent-name agent) "its session ended" now))
         ((or (agent-workspace-agent-issue agent) (memq state '(nap working hand waiting)))
          (agent-workspace--scaling-role-put project :tries role nil)))))))

;; ====== ONE MORE ======

(defun agent-workspace--scaling-make (project then)
  "A new worker in PROJECT's crew, marked as scaling's, its loop on.
Its worktree made in the background: THEN called with it and why it wasn't,
or nil (`agent-workspace-create')."
  (let ((agent-workspace--scaling-adding t))
    (agent-workspace-coordinator-add project nil :worker t :loop t :then then)))

(defun agent-workspace--scaling-ended (project)
  "A worker scaling added to PROJECT's crew whose session ended, or nil.
Its loop on, holding no issue; not one on hold, which would get none."
  (seq-find (lambda (agent)
              (and (agent-workspace-worker-p agent)
                   (eq (agent-workspace-agent-state agent) 'home)
                   (agent-workspace-scaled-p agent)
                   (agent-workspace-agent-loop agent)
                   (not (agent-workspace-on-hold-p agent))
                   (not (agent-workspace-agent-issue agent))))
            (agent-workspace-agents project)))

(defun agent-workspace--scaling-start (project decision now)
  "The worker DECISION, one of PROJECT's, asks for, started at NOW; said.
wake: the one it names started again; add: a new one, or one that scaling
added whose session ended.  Not made: a failure, said once it's known,
as one added is once its worktree is there."
  (let ((role (plist-get decision :role))
        (why (plist-get decision :why)))
    (agent-workspace--scaling-role-put project :said role nil)
    (condition-case err
        (let* ((there (if (eq (plist-get decision :action) 'wake)
                          (agent-workspace-agent (plist-get decision :agent) project)
                        (agent-workspace--scaling-ended project)))
               (asleep (and there (eq (agent-workspace-agent-state there) 'asleep)))
               (agent (or there
                          (agent-workspace--scaling-make
                           project
                           (lambda (agent failed)
                             (cond ((eq failed 'left))
                                   (failed
                                    (agent-workspace--scaling-failed project role nil failed (float-time)))
                                   (t (agent-workspace--scaling-did
                                       project 'added role (agent-workspace-agent-name agent) why)))
                             ;; The look that asked for it is over.
                             (agent-workspace--flow-pane-scaling-looked project))))))
          ;; Its failures kept, till it's seen to work.
          (agent-workspace--scaling-role-put
           project :tries role
           (list :agent agent :failures (plist-get (agent-workspace--scaling-try project role) :failures)))
          (when there
            (agent-workspace--scaling-did project (if asleep 'woken 'started) role (agent-workspace-agent-name agent) why)
            (agent-workspace-coordinator-wake there)))
      (error (agent-workspace--scaling-failed project role nil (error-message-string err) now)))))

(defun agent-workspace--scaling-say-limits (project rows decisions)
  "The limits that stop PROJECT's DECISIONS said, and logged, each once.
Again only once the role had no issue ready (by ROWS, its figures), or
another limit stopped it."
  (dolist (decision decisions)
    (let* ((role (plist-get decision :role))
           (limit (plist-get decision :limit))
           (row (seq-find (lambda (row) (equal (plist-get row :role) role)) rows)))
      (cond
       ((not limit)
        ;; The pool's, which has no row: its min is reached.
        (when (eql (or (plist-get row :ready) 0) 0)
          (agent-workspace--scaling-role-put project :said role nil)))
       ((not (eq limit (cdr (assoc role (agent-workspace--scaling-get project :said)))))
        (agent-workspace--scaling-role-put project :said role limit)
        (agent-workspace--scaling-say project nil "scaling: %s: %s"
                                      (agent-workspace--scaling-none-text role) (plist-get decision :why))
        (agent-workspace--scaling-log project 'held role nil (plist-get decision :why)))))))

(defun agent-workspace--scaling-hold (project decisions)
  "Those of PROJECT's DECISIONS a limit stops kept: its count says so."
  (let ((held (seq-filter (lambda (decision) (plist-get decision :limit)) decisions))
        (was (agent-workspace--scaling-get project :held)))
    (agent-workspace--scaling-put project :held held)
    (unless (eq (null held) (null was))
      (force-mode-line-update t))))

;; ====== ITS LOOKS ======

(defun agent-workspace--scaling-active-p (project)
  "Non-nil if PROJECT's crew is scaled now: on, its crew running, its app open."
  (and (agent-workspace-agents project)
       (agent-workspace--app project)
       (agent-workspace--scaling-on-p project)))

(defun agent-workspace--scaling-stop (project)
  "PROJECT's crew no longer scaled: no look to come, what it kept forgotten."
  (when-let* ((timer (agent-workspace--scaling-get project :timer)))
    (cancel-timer timer))
  (remhash (agent-workspace--root project) agent-workspace--scaling-runs))

(defun agent-workspace--scaling-soon (project)
  "PROJECT's crew looked at in a moment, if it's scaled; one look for a burst.
Not put off by another change: a busy crew is looked at too."
  (when (and (agent-workspace--scaling-active-p project)
             (not (agent-workspace--scaling-get project :soon)))
    (agent-workspace--scaling-next project agent-workspace--scaling-moment t)))

(defun agent-workspace--scaling-next (project seconds soon)
  "PROJECT's next look in SECONDS, in place of the one to come.
SOON: for a change."
  (when-let* ((timer (agent-workspace--scaling-get project :timer)))
    (cancel-timer timer))
  (agent-workspace--scaling-put project :soon soon)
  (agent-workspace--scaling-put
   project :timer (run-at-time seconds nil #'agent-workspace--scaling-look (agent-workspace--root project))))

(defun agent-workspace--scaling-look (project)
  "Look at PROJECT's queues: one worker started if they need it; then again.
None started: one asked to be removed if they don't.  In a moment
if one was started, else in a minute, or once a worker about to be free no
longer counts, issues waiting.  No longer scaled: stopped.  Its crew
paused: nothing, until a look after Resume.
Its role files checked once (`agent-workspace--roles-checked')."
  (let ((agent-workspace--roles-checked (or agent-workspace--roles-checked t)))
    (if (not (agent-workspace--scaling-active-p project))
        (agent-workspace--scaling-stop project)
      ;; Before anything else: an error doesn't end its looks.
      (agent-workspace--scaling-next project agent-workspace--scaling-every nil)
      (unless (agent-workspace-paused-p project)
        (agent-workspace--scaling-look-1 project))
      (agent-workspace--flow-pane-scaling-looked project))))

(defun agent-workspace--scaling-leaving-p (project)
  "Non-nil if a worker of PROJECT's crew is being removed.
An issue ready for it calls that off: one more would be one too many."
  (seq-some (lambda (agent)
              (and (agent-workspace-worker-p agent)
                   (agent-workspace-coordinator-leaving-p agent)))
            (agent-workspace-agents project)))

(defun agent-workspace--scaling-look-1 (project)
  "`agent-workspace--scaling-look' at PROJECT's queues, its crew scaled."
  (let* ((now (float-time))
         (options (agent-workspace-scaling-options project))
         (_ (agent-workspace--scaling-tries-look project now))
         (facts (agent-workspace--scaling-facts project options now))
         (decisions (agent-workspace--scaling-decide facts options now)))
    (agent-workspace--scaling-put project :decisions decisions)
    (agent-workspace--scaling-put project :unknown (plist-get facts :unknown))
    (unless (plist-get facts :unknown)
      (agent-workspace--scaling-hold project decisions)
      (agent-workspace--scaling-say-limits project (plist-get facts :roles) decisions)
      (if-let* (((not (agent-workspace--scaling-leaving-p project)))
                (decision (seq-find (lambda (decision) (memq (plist-get decision :action) '(add wake))) decisions)))
          (progn
            (agent-workspace--scaling-start project decision now)
            (agent-workspace--scaling-next project agent-workspace--scaling-moment t))
        (agent-workspace--scaling-leave project decisions now)
        (when (seq-some (lambda (row) (> (plist-get row :ready) 0)) (plist-get facts :roles))
          ;; Not in place of a look in a moment, for what this one changed.
          (when-let* (((not (agent-workspace--scaling-get project :soon)))
                      (until (car (last (plist-get (plist-get facts :workers) :ending)))))
            (agent-workspace--scaling-next project (min agent-workspace--scaling-every (max 0 (- until now))) nil))
          (agent-workspace-coordinator-queue-read project))))))

;; ====== ITS HOOKS ======

(defun agent-workspace--scaling-look-h (agent what)
  "AGENT's WHAT changed: its crew looked at in a moment.
One scaling makes, marked.  In `agent-workspace-change-functions'."
  (when (and (eq what 'created) agent-workspace--scaling-adding)
    (agent-workspace--scaled-set agent t))
  (when (memq what '(created state issue loop hold role forgotten))
    (agent-workspace--scaling-soon (agent-workspace-agent-project agent))))

(defun agent-workspace--scaling-fetched-h (project _data)
  "PROJECT's issues fetched: its crew looked at in a moment.
In `agent-workspace-issues-fetched-functions'."
  (agent-workspace--scaling-soon project))

(defun agent-workspace--scaling-setting-h (project package _key)
  "PACKAGE's setting of PROJECT's crew changed: scaling's, held at once.
In `agent-workspace-crew-setting-functions'."
  (when (eq package 'scaling)
    (if (agent-workspace--scaling-active-p project)
        (agent-workspace--scaling-soon project)
      (agent-workspace--scaling-stop project))
    ;; The flow's bar and pane; the header lines that say it's on, its limit.
    (agent-workspace--flow-pane-scaling-looked project)
    (force-mode-line-update t)))

(defun agent-workspace--scaling-closing-h (project)
  "PROJECT's crew closing: no longer looked at.
In `agent-workspace-closing-functions'."
  (agent-workspace--scaling-stop project))

;; ====== WHAT YOU SEE ======

(defun agent-workspace--scaling-hover-limits (project)
  "PROJECT's limits for scaling, in words.
\"at most 8 agents, 3 of a role (reviewer 2)\": those of a role of its
own, in the options or its file, named."
  (let* ((options (car (agent-workspace--scaling-read project)))
         (most (plist-get options :max-per-role))
         (own (cl-loop for (role . spec) in (agent-workspace-roles project)
                       for row = (append (list :role role) spec)
                       for max = (agent-workspace--scaling-role-max row options)
                       unless (or (= max most) (agent-workspace--scaling-out row options))
                       collect (format "%s %d" role max))))
    (format "at most %d agents, %d of a role%s" (plist-get options :max-agents) most
            (if own (format " (%s)" (string-join own ", ")) ""))))

(defun agent-workspace--scaling-hover (project)
  "What hovering PROJECT's scaling says, a line each.
Its limits, what they hold back now, the last thing it did."
  (let ((did (agent-workspace--scaling-get project :did)))
    (string-join
     (append (list (concat "Scaling is on: " (agent-workspace--scaling-hover-limits project)))
             (if (agent-workspace-paused-p project)
                 (list "The crew is paused: it adds and removes nobody until Resume")
               (mapcar (lambda (decision)
                         (concat (replace-regexp-in-string
                                  "\\`n" "N" (agent-workspace--scaling-none-text (plist-get decision :role)) t)
                                 ": " (plist-get decision :why)))
                       (agent-workspace--scaling-get project :held)))
             (list (if did
                       (format "Last, %s ago: %s" (agent-workspace--pulse-duration (- (float-time) (car did))) (cdr did))
                     "Nobody added or removed since it started")))
     "\n")))

(defun agent-workspace--scaling-text (project)
  "PROJECT's scaling as a header line says it, or nil if it's off: \"⇅ 5/8\".
The crew's agents of max_agents: in the warning colour while a limit
keeps issues waiting, or the crew below its min, all of it dimmed while the
crew is paused.  Its hover worked out only once it's shown.  No file is
read."
  (when (agent-workspace--scaling-on-p project)
    (let ((paused (agent-workspace-paused-p project)))
      (propertize
       (concat (agent-workspace-glyph 'scaling (and paused 'shadow))
               (propertize (format "%d/%d" (length (agent-workspace--queue-crew project))
                                   (agent-workspace--scaling-most project))
                           'face (cond (paused 'shadow)
                                       ((agent-workspace--scaling-get project :held) 'warning))))
       'help-echo (lambda (&rest _) (agent-workspace--scaling-hover project))))))

;; ====== AS THE SHELL ASKS ======

(defun agent-workspace--scaling-stopped (project unknown)
  "Why PROJECT's scaling, on, adds and removes nobody now, in words, or nil.
UNKNOWN: why its queues aren't known, or nil."
  (cond ((not (agent-workspace-agents project)) "the crew has no agent: it isn't scaled until it has one")
        ((agent-workspace-paused-p project) "the crew is paused: nobody is added or removed until it's resumed")
        (unknown)))

(defun agent-workspace--scaling-decision-status (decision limit)
  "DECISION as `agent-workspace--scaling-status' has it, a plist.
LIMIT: (LIMIT . WHY), the one that stops one more worker now, or nil."
  (list :action (plist-get decision :action) :why (plist-get decision :why)
        :agent (plist-get decision :agent) :may-leave (plist-get decision :agents)
        :until (plist-get decision :until)
        :limit (car limit) :held (cdr limit)))

(defun agent-workspace--scaling-role-status (row decision facts options)
  "DECISION, ROW's role's by FACTS and OPTIONS, with its figures: a plist.
As `agent-workspace--scaling-status' has it.  Its :limit is the one that
stops one more now, needed or not: before an issue is filed for it, say."
  (let* ((scales (not (agent-workspace--scaling-out row options)))
         (startable (plist-get (plist-get facts :workers) :startable))
         (limit (cond ((plist-get decision :limit) (cons (plist-get decision :limit) (plist-get decision :held)))
                      ((and scales (not (plist-get facts :unknown)))
                       (agent-workspace--pool-full (plist-get facts :pool) (plist-get row :role)
                                                   (if startable 'wake 'add))))))
    (append (list :role (plist-get row :role) :scales scales)
            (agent-workspace--scaling-decision-status decision limit)
            (when scales
              (list :min (or (agent-workspace--scaling-own row options :min) 0)
                    :max (agent-workspace--scaling-role-max row options)
                    :add-after-minutes (car (agent-workspace--scaling-add-after row options)))))))

(defun agent-workspace--scaling-kept-status (project decision now)
  "Those of PROJECT that DECISION, the pool's, lets go but something keeps.
At NOW, each with why, in words: ((:agent \"ken\" :why \"its hand is
raised\")...)."
  (cl-loop for name in (plist-get decision :agents)
           for agent = (agent-workspace-agent name project)
           for stays = (and agent (agent-workspace--scaling-stays agent now))
           when stays collect (list :agent name :why (car stays))))

(defun agent-workspace--scaling-pool-status (rows decision facts options kept)
  "DECISION, the pool's by FACTS and OPTIONS, with its figures: a plist.
ROWS: the roles'.  KEPT: `agent-workspace--scaling-kept-status'.
As `agent-workspace--scaling-status' has it."
  (let ((pool (plist-get facts :pool))
        (workers (plist-get facts :workers)))
    (append (list :workers (plist-get workers :count) :places (plist-get pool :places) :busy (plist-get pool :busy)
                  :free (plist-get workers :free)
                  :min (agent-workspace--scaling-min rows options)
                  :down-to-one-after-minutes (plist-get options :down-to-one-after-minutes)
                  :down-to-zero-after-minutes (plist-get options :down-to-zero-after-minutes))
            (agent-workspace--scaling-decision-status
             decision (and (plist-get decision :limit) (cons (plist-get decision :limit) (plist-get decision :held))))
            (list :kept kept))))

(defun agent-workspace--scaling-status (project)
  "PROJECT's scaling as bin/agent-workspace status says it, or nil if it's off.

A plist: :stopped, why it adds and removes nobody now, in words, or nil;
:agents, how many the crew has, and :max-agents; :pool, its workers, and
:roles, a plist for each of its roles, those with no agent too.

Of each, what's decided of it now, :action, :why, :agent, :until, as
`agent-workspace-scaling-decisions' has them, :may-leave being its :agents;
:limit and :held, the limit that stops one more, needed or not.

The pool's: :workers, how many there are, :places, how many there may be,
:busy, those with an issue, :free, those free for one (:workers and :free nil
while the queues aren't known), :min, how long an idle one stays,
:down-to-one-after-minutes and :down-to-zero-after-minutes, and :kept, those
of its :may-leave that something keeps now, and why: ((:agent NAME :why
WHY)...).  A role's: :role;
:scales, nil for one that never does; :min, :max and :add-after-minutes, if it
scales.

Decided anew, not the last look's: an issue labelled since counts.  Nobody
is started or removed, nothing run."
  (when (agent-workspace--scaling-on-p project)
    (let* ((now (float-time))
           (options (agent-workspace-scaling-options project))
           (facts (agent-workspace--scaling-facts project options now))
           (decisions (agent-workspace--scaling-decide facts options now))
           (pool (car (last decisions)))
           (roles (agent-workspace-roles project))
           ;; Its queues not known, a row is its name alone.
           (rows (mapcar (lambda (row) (append row (cdr (assoc (plist-get row :role) roles))))
                         (plist-get facts :roles))))
      (list :stopped (agent-workspace--scaling-stopped project (plist-get facts :unknown))
            :agents (plist-get facts :agents)
            :max-agents (plist-get options :max-agents)
            :pool (agent-workspace--scaling-pool-status
                   rows pool facts options (agent-workspace--scaling-kept-status project pool now))
            :roles (cl-mapcar (lambda (row decision) (agent-workspace--scaling-role-status row decision facts options))
                              rows decisions)))))

(provide 'agent-workspace-scaling-act)

;;; agent-workspace-scaling-act.el ends here
