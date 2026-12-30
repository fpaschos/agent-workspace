;;; agent-workspace-scaling-decide.el --- Whether a crew needs one more worker, or one fewer  -*- lexical-binding: t; -*-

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

;; Whether a crew gets a worker, loses one or stays as it is, and why, by its
;; queues and its options for scaling (scaling.el).  Only decided here: nobody
;; is started or removed (scaling-act.el and scaling-remove.el do).
;;
;; ONE POOL
;; A crew's workers take the issues of every role (workers.el), so it's one pool
;; that is scaled.  A role asks for one more worker; the pool as a whole keeps
;; some, and lets go of those idle for long.
;;
;; FREE ONES FIRST (`agent-workspace--scaling-cover')
;; An issue that a worker who's free, starting, or about to be free can take
;; adds nobody: each takes one, in the order the coordinator gives them out,
;; within the same limits.  What's below is about the issues left.
;;
;; About to be free: it handed its issue on, and its turn is ending (the
;; queue's :ending).  Only for a short time: its turn going on past it, or
;; ending with the worker not free, it covers none, and one is added as if it
;; weren't there.  scaling-act.el looks again as that time is over.
;;
;; A ROLE'S RULES (`agent-workspace--scaling-judge')
;; - Never: a role that leads, one without labels, one of exclude_roles.
;; - Its first worker: an issue is ready for it, and no worker is busy with
;;   another of its.  At once.
;; - One more: its oldest ready issue has waited longer than
;;   add_after_minutes, no role its work goes on to holds the work up, and one
;;   more clears its issues clearly sooner
;;   (`agent-workspace--scaling-sooner-p').  The time is the role's own, where
;;   the options' roles has it (`agent-workspace--scaling-add-after').
;;
;; THE POOL'S (`agent-workspace--scaling-judge-pool')
;; - Up to its min, the sum of its roles' (`agent-workspace--scaling-min'): it
;;   has fewer workers, asleep ones counted.  No issue nor wait needed, and
;;   nobody woken for it.
;; - One fewer: no issue is ready that a worker takes soon, and one of them has
;;   been idle for down_to_one_after_minutes, with several workers, busy ones
;;   counted, or for down_to_zero_after_minutes, with one.  Each worker's time
;;   is its own: another at work, or idle since later, doesn't hold it.  Never
;;   a pinned one (pins.el), one you hold or in its minute to look (holds.el),
;;   nor one that leaves fewer than its min; the one idle the longest first.
;;
;; Then all of them together (`agent-workspace--scaling-decide'): the first
;; workers, then those up to the min, then one more of a role, those whose
;; issues have waited longest first, each within the limits, which are the
;; coordinator's (`agent-workspace--pool-full', coordinator-pool.el); one more
;; goes to a single role at a time, the bottleneck.
;;
;; WOKEN BEFORE ONE IS ADDED
;; A worker that doesn't run clears no issue, so it's no reason to leave them
;; waiting: asleep, or stuck holding no issue, its loop on (the queue's
;; :startable).  A role that needs one gets that one started again (wake), a new
;; one (add) only with none such.  One whose loop is off would take no issue:
;; left as it is.
;;
;; WHAT IT KNOWS
;; The coordinator's queue, and nothing else of the issues
;; (`agent-workspace-coordinator-queue', coordinator-queue.el): what's ready
;; for each role and since when, what's in progress and whose, which workers are
;; free, start, are about to be free, may be started again or are idle.
;; `agent-workspace--scaling-facts' makes figures of it, with the flows (where a
;; role's work goes on to) and the tries that failed.  No bd command is run or
;; waited for.  What isn't known yet adds nobody: a wait counts once its issue's
;; history is read.  `agent-workspace--scaling-decide' works on those facts and
;; a time alone.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-pulse)
(require 'agent-workspace-coordinator-pool)
(require 'agent-workspace-coordinator-queue)
(require 'agent-workspace-scaling)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--look-until "agent-workspace-holds")
(declare-function agent-workspace-on-hold-p "agent-workspace-holds")
(declare-function agent-workspace--flow-job "agent-workspace-flows")
(declare-function agent-workspace--flow-reached "agent-workspace-flows")
(declare-function agent-workspace--scaling-tried-until "agent-workspace-scaling-act")
(declare-function agent-workspace-flows "agent-workspace-flows")
(declare-function agent-workspace-pinned-p "agent-workspace-pins")
(declare-function agent-workspace-roles "agent-workspace-roles")

;; ====== VARIABLES ======

(defconst agent-workspace--scaling-sooner-share 0.25
  "The share of the time a role's issues take that one more worker saves.
At least this, or `agent-workspace--scaling-sooner-seconds': clearly
sooner.")

(defconst agent-workspace--scaling-sooner-seconds 3600
  "The seconds one more worker saves that are clearly sooner, whatever share.")

(defconst agent-workspace--scaling-sooner-least 300
  "The seconds one more worker saves, at least, whatever share they are.
The pulse's forecasts are rounded to as much.")

;; ====== WHAT IT KNOWS ======

(defun agent-workspace--scaling-onward (project)
  "The roles each role's work goes on to in PROJECT: ((ROLE . ROLES)...).
By its flows, if it has some: the roles of the steps after its own, in
the same flow, not back.  Else by its roles' hands-to (\"any\" says
nothing), and theirs in turn.  Two roles whose work goes on to each other:
neither, or each would wait for the other."
  (let* ((roles (agent-workspace-roles project))
         (flows (agent-workspace-flows project))
         (onward
          (mapcar
           (lambda (role)
             (cons role
                   (delete
                    role
                    (if flows
                        (seq-uniq
                         (cl-loop for (_ . flow) in flows
                                  append (cl-loop for (job . spec) in (plist-get flow :jobs)
                                                  when (equal (plist-get spec :role) role)
                                                  append (seq-keep (lambda (to)
                                                                     (plist-get (agent-workspace--flow-job flow to) :role))
                                                                   (agent-workspace--flow-reached flow job '(on))))))
                      (let ((queue (list role)) (reached nil))
                        (while queue
                          (dolist (to (plist-get (cdr (assoc (pop queue) roles)) :hands-to))
                            (when (and (assoc to roles) (not (member to reached)))
                              (push to reached)
                              (setq queue (append queue (list to))))))
                        (nreverse reached))))))
           (mapcar #'car roles))))
    (mapcar (pcase-lambda (`(,role . ,to))
              (cons role (seq-remove (lambda (other) (member role (cdr (assoc other onward)))) to)))
            onward)))

(defun agent-workspace--scaling-rows (project queue pool now)
  "What's to know of each of PROJECT's roles at NOW: a plist each.

QUEUE: the coordinator's, as `agent-workspace-coordinator-queue' gives it,
its issues known.  POOL: its workers, as function `agent-workspace--pool' does.

:role, its name; :labels, :leads and :max, as its file has them;
:onward, the roles its work goes on to; :running, how many workers are busy
with an issue of it; :tried-until, when its next try may be, the last one
failed (scaling-act.el), or nil;
:ready, how many issues are ready for it that nobody has; :since, when the
oldest of them became ready, a `float-time', nil while no history says;
:left, those ready and in progress in the crew, not what you do yourself;
:pace, the seconds one takes, or nil."
  (let* ((onward (agent-workspace--scaling-onward project))
         (names (mapcar #'agent-workspace-agent-name (plist-get queue :workers))))
    (mapcar
     (lambda (its)
       (let* ((role (plist-get its :role))
              (ready (length (plist-get its :ready)))
              (running (alist-get role (plist-get pool :working) 0 nil #'equal))
              (since (mapcar #'cdr (plist-get its :since))))
         (list :role role :labels (plist-get its :labels) :leads (plist-get its :leads) :max (plist-get its :max)
               :onward (cdr (assoc role onward))
               :running running
               :tried-until (agent-workspace--scaling-tried-until project role now)
               :ready ready
               :since (and since (apply #'min since))
               :left (+ ready (max running (seq-count (lambda (issue) (member (plist-get issue :assignee) names))
                                                      (plist-get its :doing))))
               :pace (plist-get its :pace))))
     (plist-get queue :roles))))

(defun agent-workspace--scaling-kept-by (agent)
  "Why scaling leaves AGENT however long it's idle, a symbol, or nil.
pinned; held, by you; look, for now, in its minute to look."
  (cond ((agent-workspace-pinned-p agent) 'pinned)
        ((agent-workspace-on-hold-p agent) 'held)
        ((agent-workspace--look-until agent) 'look)))

(defun agent-workspace--scaling-workers (project queue now)
  "What's to know of PROJECT's workers at NOW, by QUEUE: a plist.
:count, how many there are, asleep too; :free, how many the coordinator would
give an issue now, :starting, how many once they've started; :ending, until
when each of those about to be free counts as such, the latest first;
:startable, the names of those to start again before one is added, those
asleep first; :idle, how many are idle; :pinned, how many are pinned; :kept,
why each idle one that scaling leaves is left, a symbol each: pinned, held, or
look, in its minute to look (holds.el), and :looks, when each such minute is
over; :going, the other idle ones, each with since when, the one idle the
longest first, the order they go in: ((\"linus\" . 1766512800.0)...);
:tried-until, when the next try to add one up to the min may be, the last one
failed, or nil."
  (list :count (length (plist-get queue :workers))
        :free (length (plist-get queue :free))
        :starting (length (plist-get queue :starting))
        :ending (mapcar #'cdr (plist-get queue :ending))
        :startable (mapcar #'agent-workspace-agent-name (plist-get queue :startable))
        :idle (length (plist-get queue :idle))
        :pinned (seq-count #'agent-workspace-pinned-p (plist-get queue :workers))
        :kept (seq-keep (pcase-lambda (`(,agent . ,_)) (agent-workspace--scaling-kept-by agent)) (plist-get queue :idle))
        :looks (seq-keep #'agent-workspace--look-until (plist-get queue :workers))
        :going (cl-loop for (agent . since) in (plist-get queue :idle)
                        unless (agent-workspace--scaling-kept-by agent)
                        collect (cons (agent-workspace-agent-name agent) since))
        :tried-until (agent-workspace--scaling-tried-until project nil now)))

(defun agent-workspace--scaling-facts (project options now)
  "What PROJECT's crew is decided on at NOW by OPTIONS, a plist.
:roles, `agent-workspace--scaling-rows'; :workers,
`agent-workspace--scaling-workers'; :ready, the role of each ready issue, in
the order they're given out; :pool, its places and limits, as function
`agent-workspace--pool' gives them; :agents, how many the crew has, all of
them but those gone home; :unknown, why its queues aren't known, in words, nil
if they are.  From the coordinator's queue alone
\(`agent-workspace-coordinator-queue')."
  (let* ((queue (agent-workspace-coordinator-queue project now))
         (unknown (plist-get queue :unknown))
         (pool (agent-workspace--pool project :options options)))
    (append (list :unknown unknown :agents (length (plist-get queue :agents)) :pool pool)
            (if unknown
                (list :roles (plist-get queue :roles))
              (list :ready (mapcar (lambda (issue) (plist-get issue :role)) (plist-get queue :ready))
                    :workers (agent-workspace--scaling-workers project queue now)
                    :roles (agent-workspace--scaling-rows project queue pool now))))))

;; ====== IN WORDS ======

(defun agent-workspace--scaling-n-workers (n)
  "N workers, in words: \"1 worker\", \"3 workers\"."
  (format "%d worker%s" n (if (= n 1) "" "s")))

(defun agent-workspace--scaling-ready-text (row)
  "ROW's ready issues, in words: \"1 issue is ready\", \"3 issues are ready\"."
  (let ((n (plist-get row :ready)))
    (if (= n 1) "1 issue is ready" (format "%d issues are ready" n))))

;; ====== A ROLE'S OWN OPTIONS ======

(defun agent-workspace--scaling-own (row options key)
  "ROW's role's own KEY in OPTIONS's roles, or nil."
  (plist-get (cdr (assoc (plist-get row :role) (plist-get options :roles))) key))

(defun agent-workspace--scaling-add-after (row options)
  "The minutes ROW's role's issues wait by OPTIONS, and in words.
\(10 . \"add_after_minutes (10)\"), the crew's; the role's own, if it has
one: (2 . \"its add_after_minutes in roles (2)\")."
  (let ((own (agent-workspace--scaling-own row options :add-after-minutes)))
    (if own
        (cons own (format "its add_after_minutes in roles (%s)" own))
      (cons (plist-get options :add-after-minutes)
            (format "add_after_minutes (%s)" (plist-get options :add-after-minutes))))))

(defun agent-workspace--scaling-past-text (row options)
  "What ROW's oldest issue waited past, if its role's own in OPTIONS, or \"\".
\", past its add_after_minutes in roles (2)\"."
  (if (agent-workspace--scaling-own row options :add-after-minutes)
      (concat ", past " (cdr (agent-workspace--scaling-add-after row options)))
    ""))

(defun agent-workspace--scaling-role-max (row options)
  "The most workers ROW's role gets by OPTIONS and its file's max.
Its own max in OPTIONS's roles, else max_per_role; its file's, if lower."
  (cdr (agent-workspace--pool-most
        (list :options options :max (and (plist-get row :max) (list (cons (plist-get row :role) (plist-get row :max)))))
        (plist-get row :role))))

(defun agent-workspace--scaling-min (rows options)
  "The fewest workers the pool of ROWS' roles has by OPTIONS.
The sum of the mins of those that scale."
  (cl-loop for row in rows
           unless (agent-workspace--scaling-out row options)
           sum (or (agent-workspace--scaling-own row options :min) 0)))

;; ====== A ROLE'S RULES ======

(defun agent-workspace--scaling-out (row options)
  "Why ROW's role never adds a worker by OPTIONS, in words, or nil if it does."
  (cond ((plist-get row :leads) "it leads the crew, and no worker leads")
        ((not (plist-get row :labels)) "it has no labels, so no issue is ever ready for it")
        ((member (plist-get row :role) (plist-get options :exclude-roles))
         "exclude_roles leaves it out: only a worker that's free takes its issues")))

(defun agent-workspace--scaling-waited (row now)
  "The seconds ROW's oldest ready issue has waited by NOW, nil if not known."
  (when-let* ((since (plist-get row :since)))
    (max 0 (- now since))))

(defun agent-workspace--scaling-waits-p (row options now)
  "Non-nil if ROW's ready issues wait at NOW, for longer than OPTIONS allow.
More than its add_after_minutes, no worker about to take one."
  (when-let* (((> (plist-get row :ready) 0))
              ((= (or (plist-get row :covered) 0) 0))
              (waited (agent-workspace--scaling-waited row now)))
    (> waited (* 60 (car (agent-workspace--scaling-add-after row options))))))

(defun agent-workspace--scaling-cover (facts)
  "Who takes which of FACTS' ready issues, nobody added: (ROWS . POOL).
Each worker that's free takes one, then each that starts, then each about to
be free, in the order the coordinator gives them out, within the pool's
limits.  ROWS: FACTS' roles, each with :covered, how many of its ready issues
are so taken, :soon, non-nil if by one that starts, and :ending, if by one
about to be free, until when it counts as such, :look non-nil if that's the
end of its minute to look; POOL: FACTS' once they are."
  (let* ((pool (plist-get facts :pool))
         (workers (plist-get facts :workers))
         ;; Those about to be free the latest first: a role's last one is the
         ;; first that no longer counts.
         (takers (append (make-list (or (plist-get workers :free) 0) 'free)
                         (make-list (or (plist-get workers :starting) 0) 'starting)
                         (plist-get workers :ending)))
         (takeable (cl-loop for row in (plist-get facts :roles)
                            when (and (plist-get row :labels) (not (plist-get row :leads)))
                            collect (plist-get row :role)))
         (covered nil)
         (soon nil)
         (ending nil))
    (dolist (role (plist-get facts :ready))
      (when (and takers (member role takeable) (not (agent-workspace--pool-full pool role)))
        (cl-incf (alist-get role covered 0 nil #'equal))
        (pcase (pop takers)
          ('starting (push role soon))
          ((and until (pred numberp)) (setf (alist-get role ending nil nil #'equal) until)))
        (setq pool (agent-workspace--pool-with pool role))))
    (cons (mapcar (lambda (row)
                    (append (list :covered (alist-get (plist-get row :role) covered 0 nil #'equal)
                                  :soon (and (member (plist-get row :role) soon) t)
                                  :ending (alist-get (plist-get row :role) ending nil nil #'equal)
                                  :look (and (member (alist-get (plist-get row :role) ending nil nil #'equal)
                                                     (plist-get workers :looks))
                                             t))
                            row))
                  (plist-get facts :roles))
          pool)))

(defun agent-workspace--scaling-times (row)
  "When ROW's issues clear with its workers and with one more: (NOW . MORE).
In rounds of an issue each, as `agent-workspace--pulse-clears' counts them,
NOW nil with no worker busy with one.  5 issues, 2 workers: (3 . 2)."
  (let ((left (plist-get row :left)) (running (plist-get row :running)))
    (cons (and (> running 0) (agent-workspace--pulse-clears left running 1))
          (agent-workspace--pulse-clears left (1+ running) 1))))

(defun agent-workspace--scaling-sooner-p (row)
  "Non-nil if one more worker clears ROW's issues clearly sooner.

A quarter of the time at least, or an hour, and never under 5 minutes.  Its
pace not known, a quarter alone.  No worker busy with one: always.

4 issues of 18 minutes, 1 worker: 36 minutes, not 72: yes.  9 issues, 3
workers: 3 rounds with 4 too: no.  2 issues of 4 minutes, 1 worker: 4
minutes sooner: no.  40 issues of 30 minutes, 4 workers: 4 hours, not 5:
yes, by the hour."
  (pcase-let ((`(,now . ,more) (agent-workspace--scaling-times row))
              (pace (plist-get row :pace)))
    (or (not now)
        (let ((saved (- now more)))
          (and (> saved 0)
               (or (>= saved (* agent-workspace--scaling-sooner-share now))
                   (and pace (>= (* pace saved) agent-workspace--scaling-sooner-seconds)))
               (or (not pace) (>= (* pace saved) agent-workspace--scaling-sooner-least)))))))

(defun agent-workspace--scaling-judge (row rows options now)
  "What ROW's role needs at NOW by OPTIONS alone, the limits apart.
ROWS: every role's, as `agent-workspace--scaling-cover' gives them.

\(ACTION WHY UNTIL): first, one while no worker is busy with an issue of it;
more, one more; stay.  WHY in words, a sentence without its role.  UNTIL, as
`agent-workspace-scaling-decisions' has it: when what it waits for is over, a
`float-time', t if nobody knows, nil if it waits for nothing."
  (let* ((ready (plist-get row :ready))
         (covered (plist-get row :covered))
         (waited (agent-workspace--scaling-waited row now))
         (add-after (agent-workspace--scaling-add-after row options))
         (time #'agent-workspace--pulse-duration)
         (issues (agent-workspace--scaling-ready-text row)))
    (cond
     ((and (= ready 0) (not (agent-workspace--scaling-out row options))) (list 'stay "no issue is ready for it"))
     ;; Free, or soon: no role is asked whether it scales.
     ((plist-get row :ending)
      (list 'stay (format "%s, and a worker is about to be free: %s" issues
                          (if (plist-get row :look) "its step has just ended, and its chat is on screen"
                            "its turn is ending"))
            (plist-get row :ending)))
     ((plist-get row :soon) (list 'stay (format "%s, and a worker is starting already" issues) t))
     ((> covered 0)
      (list 'stay (format "%s, and %s free to take the next" issues
                          (if (= covered 1) "1 worker is" (format "%d workers are" covered)))))
     ((agent-workspace--scaling-out row options) (list 'stay (agent-workspace--scaling-out row options)))
     ((= (plist-get row :running) 0)
      (list 'first (concat issues " for it, and no worker is busy with one")))
     ((not waited)
      (list 'stay (format "%s, but since when isn't known yet (bd's history of them isn't read)" issues) t))
     ((<= waited (* 60 (car add-after)))
      (list 'stay (format "%s, the oldest for %s: one more comes after %s" issues (funcall time waited) (cdr add-after))
            (+ (plist-get row :since) (* 60 (car add-after)))))
     (t
      (if-let* ((holding (seq-find (lambda (other)
                                     (and (member (plist-get other :role) (plist-get row :onward))
                                          (agent-workspace--scaling-waits-p other options now)))
                                   rows)))
          (list 'stay (format "the work is held up after it: %s for the %s, the oldest for %s%s"
                              (agent-workspace--scaling-ready-text holding)
                              (agent-workspace--pulse-plural (plist-get holding :role))
                              (funcall time (agent-workspace--scaling-waited holding now))
                              (agent-workspace--scaling-past-text holding options))
                t)
        (pcase-let* ((`(,now-in . ,more-in) (agent-workspace--scaling-times row))
                     (pace (plist-get row :pace))
                     (with (1+ (plist-get row :running)))
                     (estimate (lambda (rounds) (agent-workspace--pulse-estimate (* pace rounds)))))
          (if (agent-workspace--scaling-sooner-p row)
              (list 'more
                    (format "%s, the oldest for %s%s, %s" issues (funcall time waited)
                            (agent-workspace--scaling-past-text row options)
                            (if pace
                                (format "and they clear in %s with %d, not %s"
                                        (funcall estimate more-in) with (funcall estimate now-in))
                              "and no worker is free")))
            (list 'stay
                  (format "%s, the oldest for %s, but one more wouldn't clear them clearly sooner%s"
                          issues (funcall time waited)
                          (if pace (format " (%s with %d, %s now)" (funcall estimate more-in) with (funcall estimate now-in))
                            ""))
                  t))))))))

;; ====== THE POOL'S RULES ======

(defun agent-workspace--scaling-judge-min (workers rows options)
  "Why the pool of WORKERS gets one up to its min, in words, or nil.
WORKERS, ROWS: `agent-workspace--scaling-facts'' :workers and :roles; the min
by OPTIONS (`agent-workspace--scaling-min')."
  (let ((min (agent-workspace--scaling-min rows options))
        (count (plist-get workers :count)))
    (when (< count min)
      (format "the crew has %s, and the mins in roles add up to %d"
              (if (= count 0) "no worker" (agent-workspace--scaling-n-workers count)) min))))

(defun agent-workspace--scaling-judge-kept (workers)
  "That none of WORKERS goes, each idle one being left: (stay WHY UNTIL).
WORKERS: `agent-workspace--scaling-facts'' :workers.  By its :kept: pinned,
held, or in its minute to look, UNTIL the first of these is over."
  (let* ((kept (plist-get workers :kept))
         (how (cond ((not (or (memq 'held kept) (memq 'look kept))) "pinned")
                    ((not (or (memq 'pinned kept) (memq 'look kept))) "held")
                    ((not (memq 'look kept)) "pinned or held"))))
    (if (not how)
        (list 'stay "the step of an idle worker has just ended, and its chat is on screen"
              (apply #'min (plist-get workers :looks)))
      (list 'stay (cond ((= (plist-get workers :count) 1) (concat "the crew's worker is " how))
                        ((and (equal how "pinned") (>= (plist-get workers :pinned) (plist-get workers :count)))
                         "the workers are all pinned")
                        ((= (plist-get workers :idle) 1) (concat "the idle worker is " how))
                        (t (concat "the idle workers are " how)))))))

(defun agent-workspace--scaling-judge-pool (workers rows options now taken)
  "Whether one of WORKERS goes at NOW by OPTIONS: (ACTION WHY UNTIL GOING).
WORKERS, ROWS: `agent-workspace--scaling-facts'' :workers and :roles.  TAKEN:
how many ready issues a worker takes at once, or before long.  ACTION: remove
or stay; WHY and UNTIL as `agent-workspace--scaling-judge' has them.  GOING,
those that may go, now or at UNTIL, the first to go first, each with why:
\((\"linus\" . \"linus has been idle for...\")...), nil for none.  Each idle one
by its own time: those past it may go, else the next one waits."
  (let* ((count (plist-get workers :count))
         (going (plist-get workers :going))
         (min (agent-workspace--scaling-min rows options))
         (to-one (plist-get options :down-to-one-after-minutes))
         (to-zero (plist-get options :down-to-zero-after-minutes))
         ;; Several: the shorter of the two, if to 0 comes before to 1.
         (after (if (and (> count 1) (<= to-one to-zero))
                    (cons to-one "down_to_one_after_minutes")
                  (cons to-zero "down_to_zero_after_minutes")))
         (seconds (* 60 (car after)))
         (over (seq-filter (pcase-lambda (`(,_ . ,since)) (>= (- now since) seconds)) going))
         (why (pcase-lambda (format `(,name . ,since))
                (cons name (format format name (agent-workspace--pulse-duration (max 0 (- now since)))
                                   (cdr after) (car after))))))
    (cond
     ((= count 0) (list 'stay "the crew has no worker"))
     ((= (plist-get workers :idle) 0)
      (list 'stay (if (= count 1) "the crew's worker isn't idle" "none of the workers is idle")))
     ((> taken 0)
      (list 'stay (if (= taken 1) "an issue is ready for a worker" (format "%d issues are ready for a worker" taken))))
     ((<= count min)
      (list 'stay (format "the crew has %s, and the mins in roles add up to %d"
                          (agent-workspace--scaling-n-workers count) min)))
     ((not going)
      (agent-workspace--scaling-judge-kept workers))
     (over
      (let ((may (mapcar (apply-partially why "%s has been idle for %s, and it goes after %s (%s)") over)))
        (list 'remove (cdar may) nil may)))
     (t
      (let ((next (funcall why "%s has been idle for %s: it goes after %s (%s)" (car going))))
        (list 'stay (cdr next) (+ (cdar going) seconds) (list next)))))))

;; ====== ALL OF THEM ======

(defun agent-workspace--scaling-want (role action why pool worker until now)
  "The decision that gives ROLE one more worker, or not: a plist.
ACTION: first, min (ROLE nil: the pool's) or more; WHY, in words; POOL, what
its limits are; WORKER, the name of the one to start again, or nil: one is
added; UNTIL, when the next try may be after NOW, or nil."
  (let ((limit (agent-workspace--pool-full pool role (if worker 'wake 'add))))
    (cond
     (limit (list :role role :action 'stay :why (format "%s, but %s" why (cdr limit)) :limit (car limit)
                  :held (cdr limit)))
     (until (list :role role :action 'stay :limit nil :until until
                  :why (format "%s, but the last one didn't start: the next try in %s"
                               why (agent-workspace--pulse-duration (max 60 (- until now))))))
     ((eq action 'later) (list :role role :action 'stay :why why :limit nil :until t))
     (t (append (list :role role :action (if worker 'wake 'add) :why why :limit nil)
                (and worker (list :agent worker)))))))

(defun agent-workspace--scaling-decide (facts options now)
  "What each role of FACTS and its pool need at NOW by OPTIONS, a decision each.
FACTS as `agent-workspace--scaling-facts' gives them, OPTIONS as
`agent-workspace-scaling-options'.  The decisions as
`agent-workspace-scaling-decisions' gives them.  Nothing else is looked
at."
  (if-let* ((unknown (plist-get facts :unknown)))
      (mapcar (lambda (role) (list :role role :action 'stay :why unknown :limit nil :until t))
              (append (mapcar (lambda (row) (plist-get row :role)) (plist-get facts :roles)) (list nil)))
    (pcase-let* ((`(,rows . ,pool) (agent-workspace--scaling-cover facts))
                 (workers (plist-get facts :workers))
                 (startable (plist-get workers :startable))
                 (judged (mapcar (lambda (row) (cons row (agent-workspace--scaling-judge row rows options now))) rows))
                 (min (agent-workspace--scaling-judge-min workers rows options))
                 (bottleneck nil)
                 (decided nil))
      (cl-flet ((wanting (action)
                  ;; Those that have waited longest first; not known, last.
                  (seq-sort-by (pcase-lambda (`(,row . ,_)) (or (agent-workspace--scaling-waited row now) -1)) #'>
                               (seq-filter (pcase-lambda (`(,_ . (,does . ,_))) (eq does action)) judged)))
                (want (role action why until)
                  ;; Each added counts for the next one's limit.  One up to
                  ;; the min may as well sleep: nobody is woken for it.
                  (let* ((worker (and (not (eq action 'min)) (car startable)))
                         (decision (agent-workspace--scaling-want role action why pool worker until now)))
                    (when (memq (plist-get decision :action) '(add wake))
                      (setq pool (agent-workspace--pool-with pool role (plist-get decision :action)))
                      (when worker (setq startable (cdr startable))))
                    (push decision decided)
                    decision)))
        (pcase-dolist (`(,row ,_ ,why . ,_) (wanting 'first))
          (want (plist-get row :role) 'first why (plist-get row :tried-until)))
        ;; Those added for a role count up to it too.
        (when (and min (not (seq-find (lambda (decision) (eq (plist-get decision :action) 'add)) decided)))
          (want nil 'min min (plist-get workers :tried-until)))
        (pcase-dolist (`(,row ,_ ,why . ,_) (wanting 'more))
          (let ((role (plist-get row :role)))
            (if bottleneck
                (want role 'later
                      (format "%s, but the %s come first: their issues have waited longer"
                              (agent-workspace--scaling-ready-text row) (agent-workspace--pulse-plural bottleneck))
                      (plist-get row :tried-until))
              (when (memq (plist-get (want role 'more why (plist-get row :tried-until)) :action) '(add wake))
                (setq bottleneck role))))))
      (let ((roles (mapcar (pcase-lambda (`(,row ,action ,why ,until))
                             (or (seq-find (lambda (decision) (equal (plist-get decision :role) (plist-get row :role)))
                                           decided)
                                 (append (list :role (plist-get row :role) :action action :why why :limit nil)
                                         (and until (list :until until)))))
                           judged)))
        (append roles
                (list (or (seq-find (lambda (decision) (not (plist-get decision :role))) decided)
                          (agent-workspace--scaling-decide-pool workers rows options now roles))))))))

(defun agent-workspace--scaling-decide-pool (workers rows options now roles)
  "The pool's decision, its min reached: whether one of WORKERS goes, a plist.
ROWS, OPTIONS, NOW: as `agent-workspace--scaling-judge-pool' takes them.
ROLES: the decisions of ROWS' roles: an issue that a limit holds is taken by
nobody soon, and keeps no idle worker."
  (pcase-let* ((taken (apply #'+ (cl-mapcar (lambda (row decision)
                                              (if (or (plist-get decision :limit) (agent-workspace--scaling-out row options))
                                                  (plist-get row :covered)
                                                (plist-get row :ready)))
                                            rows roles)))
               (`(,action ,why ,until ,going)
                (agent-workspace--scaling-judge-pool workers rows options now taken)))
    (append (list :role nil :action action :why why :limit nil)
            (and until (list :until until))
            ;; Idle: for long enough, or not yet.
            (and going (list :agents (mapcar #'car going) :whys going)))))

(defun agent-workspace--scaling-why (decision name)
  "Why the agent NAME goes by DECISION, one that removes, in words.
Its own time, not that of the first that may go."
  (or (cdr (assoc name (plist-get decision :whys))) (plist-get decision :why)))

(defun agent-workspace-scaling-decisions (&optional project)
  "Which of PROJECT's roles need one more worker, whether one goes, and why.

Which of PROJECT's roles (default: the current project's) need one more
worker now, and whether an idle one goes, by its queues and its options for
scaling (`agent-workspace-scaling-options'), scaling on or off.  Nobody is
started or removed.

A plist for each role, in the roles' order, then the pool's, :role nil:
:role, its name; :action, add (a new worker), wake (:agent, the name of one
that doesn't run, to start again), remove (the pool's: one worker, one of
:agents, the names of those idle for long enough, each by its own time, the
one idle the longest first, :whys saying why of each: ((NAME . WHY)...)) or
stay; :why, in words; :limit, the limit that stops a worker it needs, or nil:
max (its role file's), roles (its own in the options), max-per-role,
max-agents or last-place (`agent-workspace--pool-full'), :held saying it in
words; :until, while it stays only for now, when what it waits for is over,
a `float-time' (t: nobody knows): its issues have waited long enough, its
next try, a worker about to be free no longer counts, or a worker has been
idle long enough, :agents then that one:

  (:role \"reviewer\" :action stay :limit max-per-role
   :held \"3 reviewers run already, and max_per_role is 3\"
   :why \"4 issues are ready, the oldest for 25m, and they clear in ~40m
with 4, not ~1h, but 3 reviewers run already, and max_per_role is 3\")

From what Emacs has already: bd isn't run.  Since when an issue waits is
known once its history is read, as it is while the app is shown; for one
that isn't, `agent-workspace-pulse-read' reads it."
  (let ((project (agent-workspace--root (or project (agent-workspace-project)
                                            (user-error "No project here: a git repository has one"))))
        (now (float-time)))
    (let ((options (agent-workspace-scaling-options project)))
      (agent-workspace--scaling-decide (agent-workspace--scaling-facts project options now) options now))))

(provide 'agent-workspace-scaling-decide)

;;; agent-workspace-scaling-decide.el ends here
