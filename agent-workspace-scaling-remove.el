;;; agent-workspace-scaling-remove.el --- The agents scaling removes, and why one stays  -*- lexical-binding: t; -*-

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

;; With scaling on (scaling.el), the workers its decisions no longer need
;; (scaling-decide.el) taken out of the crew.  Here: who is asked to go, in
;; which order, and how often.  The coordinator removes it, or says why it
;; stays, nothing of its work lost (`agent-workspace-coordinator-remove',
;; coordinator-agents.el).
;;
;; WHO GOES
;; Any worker but a pinned one (pins.el) and one you hold (holds.el), yours
;; too, once it has been idle for long enough itself, no issue ready that it
;; takes, the crew with more workers than the sum of its roles' mins: the one
;; idle the longest first, one at a time (scaling-act.el).  An agent that
;; isn't a worker never.  Nor the crew's last agent: with none, a crew isn't
;; scaled.
;;
;; WHO STAYS
;; One the coordinator refuses to remove, or calls off: the next one,
;; idle for long enough too, goes instead.  Kept by its worktrees, it isn't
;; asked for again for 5 minutes; bd not saying what it holds, for one.
;; Why (`agent-workspace--scaling-stays') is said by status, by the flow's
;; pane, and in the crew's log, once for a reason.  Not why a removal was called
;; off, an issue that came, say: that's over by the next look, or what still
;; holds the agent is said then.
;;
;; CHECKED AGAIN RIGHT BEFORE
;; The coordinator asks bd again before one goes.  Last, it's decided anew here
;; whether that agent is still one too many: scaling turned off, an option
;; changed or another agent gone meanwhile, it stays.
;;
;; Said in the room, and in the crew's log: who went and why, its branches that
;; stay.  In the log alone: who was kept, and why.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-coordinator-agents)
(require 'agent-workspace-scaling-decide)
(require 'agent-workspace-scaling-act)

;; ====== VARIABLES ======

(defconst agent-workspace--scaling-recheck 300
  "Seconds before an agent its worktree keeps is asked for again.")

(defvar agent-workspace--scaling-kept (make-hash-table :test #'eq :weakness 'key)
  "The agents their worktrees keep, or that bd didn't say what they hold.
An agent to when it's asked for again, a `float-time', and why it's kept,
in words: (TIME . WHY).")

(defvar agent-workspace--scaling-kept-logged (make-hash-table :test #'eq :weakness 'key)
  "Why each agent was kept, as the crew's log says it last: an agent to words.")

(defun agent-workspace--scaling-kept-changed-h (agent what)
  "AGENT's WHAT changed: its worktree looked at again, as it did something.
An issue: why it's kept logged anew.  In `agent-workspace-change-functions'."
  (when (memq what '(state issue))
    (remhash agent agent-workspace--scaling-kept))
  (when (eq what 'issue)
    (remhash agent agent-workspace--scaling-kept-logged)))

;; ====== WHY ONE STAYS ======

(defun agent-workspace--scaling-stays (agent now)
  "Why scaling keeps AGENT at NOW, and until when: (WHY . UNTIL), or nil.
WHY, in words: what the coordinator refuses to remove it for, UNTIL t
\(nobody knows), or what its last look at its worktrees found, UNTIL when
it's asked for again, a `float-time'.  For example, (\"its hand is raised\"
. t).  From what Emacs knows: nothing is run."
  (if-let* ((why (agent-workspace-coordinator-stays agent now)))
      (cons why t)
    (pcase (gethash agent agent-workspace--scaling-kept)
      ((and `(,until . ,why) (guard (> until now))) (cons why until)))))

(defun agent-workspace--scaling-log-kept (project agent why)
  "That AGENT of PROJECT, one to go, is kept, WHY in words, in the crew's log.
Once for a reason, until it's another or AGENT had an issue.  Return nil."
  (unless (equal why (gethash agent agent-workspace--scaling-kept-logged))
    (puthash agent why agent-workspace--scaling-kept-logged)
    (agent-workspace--scaling-log project 'kept (agent-workspace-agent-role agent)
                                  (agent-workspace-agent-name agent) why))
  nil)

;; ====== ONE FEWER ======

(defun agent-workspace--scaling-leave (project decisions now)
  "One agent of PROJECT that DECISIONS let go asked to be removed at NOW.
The first that nothing keeps, why those before it stay logged; none while
one is leaving."
  (unless (agent-workspace--scaling-leaving-p project)
    (seq-some
     (lambda (decision)
       (and (eq (plist-get decision :action) 'remove)
            (seq-some (lambda (name)
                        (when-let* ((agent (agent-workspace-agent name project)))
                          (if-let* ((stays (agent-workspace--scaling-stays agent now)))
                              (agent-workspace--scaling-log-kept project agent (car stays))
                            (agent-workspace--scaling-remove project agent decision))))
                      (plist-get decision :agents))))
     decisions)))

(defun agent-workspace--scaling-remove (project agent decision)
  "AGENT of PROJECT asked to be removed, DECISION, the pool's, saying why.
Non-nil if the coordinator accepts; what comes of it is said, or kept."
  (let ((name (agent-workspace-agent-name agent))
        (role (agent-workspace-agent-role agent))
        (why (agent-workspace--scaling-why decision (agent-workspace-agent-name agent))))
    (not (agent-workspace-coordinator-remove
          agent
          :wanted (lambda () (agent-workspace--scaling-goes-p project agent))
          :then (lambda (agent state more)
                  (pcase state
                    ('left
                     (agent-workspace--scaling-did
                      project 'removed role name
                      (concat why (and more (format "; not merged yet, kept: %s" (string-join more ", "))))))
                    ('failed (agent-workspace--scaling-say project name "couldn't be removed: %s" more))
                    ((or 'work 'unknown)
                     (puthash agent (cons (+ (float-time) (if (eq state 'work) agent-workspace--scaling-recheck
                                                            agent-workspace--scaling-every))
                                          more)
                              agent-workspace--scaling-kept)
                     (agent-workspace--scaling-log-kept project agent more)
                     ;; The next one, in its place.
                     (agent-workspace--scaling-soon project))))))))

(defun agent-workspace--scaling-goes-p (project agent)
  "Non-nil if AGENT is still one that PROJECT's queues let go, decided anew."
  (and (agent-workspace--scaling-active-p project)
       (seq-some (lambda (decision)
                   (and (eq (plist-get decision :action) 'remove)
                        (member (agent-workspace-agent-name agent) (plist-get decision :agents))))
                 (agent-workspace-scaling-decisions project))))

(provide 'agent-workspace-scaling-remove)

;;; agent-workspace-scaling-remove.el ends here
