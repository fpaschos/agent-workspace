;;; agent-workspace-holds.el --- Workers held, their chat kept to read  -*- lexical-binding: t; -*-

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

;; A worker's next issue starts it in a fresh session: how its last step
;; ended is gone by then.  Two things keep it to read.
;;
;; A HOLD
;; h on an agent's bar (anywhere in the app, its session after your prefix)
;; holds a worker, or releases it, as the button in its line does, and
;; agent-workspace hold NAME on|off from a shell.  Held, it finishes what it
;; has: its step, its reminders, its retries, an issue you gave it before.
;; Then it stays as it is, its session open, until it's released:
;;
;; - the coordinator gives it no issue (coordinator-dispatch.el,
;;   coordinator.el), nor can you (`agent-workspace--give-check');
;; - scaling neither removes nor wakes it (scaling-decide.el);
;; - nothing else starts its session again or ends it: a try again after a
;;   failure, a monitor's restart, a borrowed worktree's return, a pause
;;   (`agent-workspace--hold-keeps-p').  What you do to it by hand does.
;;
;; Its line shows the role it had, dimmed, as any worker's at rest does while
;; its session is the one that worked (`agent-workspace--last-role').  That's
;; only shown: its own is gone with its issue, so it counts in no role's
;; limits, and #builder isn't it.  Its loop and its pin stay as they are.
;; Kept in crew.json (saved.el), as "hold" and "hold_role".
;;
;; Not `agent-workspace--held' (worktree.el): that's an agent at rest whose
;; worktree can't follow the main branch.
;;
;; THE MINUTE TO LOOK
;; A looping worker whose step ends while its chat is on screen gets no
;; issue for `agent-workspace--look-seconds'.  From when it rests, its issue
;; gone; you looking away doesn't end it, nor does a turn you start.  Its
;; button counts it down.  For the coordinator's queue it's about to be free
;; (coordinator-queue.el): scaling adds nobody for so short a wait.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-app-look)
(require 'agent-workspace-app)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--beads-watch-update "agent-workspace-issues-watch")
(declare-function agent-workspace--borrow-leave "agent-workspace-worktree-borrow")
(declare-function agent-workspace--coordinator-changed "agent-workspace-minimap-coordinator")
(declare-function agent-workspace--dispatch-cancel "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--dispatch-soon "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--dispatch-stuck "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--line-button "agent-workspace-hands")
(declare-function agent-workspace--queue-rested-since "agent-workspace-coordinator-queue")
(declare-function agent-workspace-once-p "agent-workspace-once")
(defvar agent-workspace--given)
(defvar agent-workspace--queue-rested)
(defvar agent-workspace--turned)

;; ====== VARIABLES ======

(defconst agent-workspace--look-seconds 60
  "Seconds a worker whose step ends on screen gets no issue.")

(defvar agent-workspace--holds (make-hash-table :test #'eq :weakness 'key)
  "The workers on hold: an agent to (ROLE), the role it had, maybe nil.")

(defvar agent-workspace--looks (make-hash-table :test #'eq :weakness 'key)
  "The workers in their minute to look: an agent to a plist.
:until, when it's over, a `float-time'; :timer, its end; :rest, non-nil
until another turn starts.")

(defvar agent-workspace--look-steps (make-hash-table :test #'eq :weakness 'key)
  "Where each worker is with its step: `on', it has an issue; `over', that went.
Over until it rests: its minute begins then, or it has none.")

;; ====== ON HOLD ======

(defun agent-workspace-on-hold-p (agent)
  "Non-nil if AGENT is on hold: it's given no issue, and scaling leaves it."
  (and (gethash agent agent-workspace--holds) t))

(defun agent-workspace--hold-role (agent)
  "The role AGENT, on hold, had, or nil if it had none."
  (car (gethash agent agent-workspace--holds)))

(defun agent-workspace--hold-set (agent on &optional role)
  "AGENT on hold (ON non-nil), the role it had ROLE, or not; nobody told."
  (if on
      (puthash agent (list role) agent-workspace--holds)
    (remhash agent agent-workspace--holds)))

(defun agent-workspace--hold-issue-p (agent)
  "Non-nil if AGENT has an issue, or one on its way to it."
  (or (agent-workspace-agent-issue agent)
      (agent-workspace--giving-id agent)
      (gethash agent agent-workspace--given)))

(defun agent-workspace--hold-keeps-p (agent)
  "Non-nil if AGENT is on hold and has finished: only you end its session."
  (and (agent-workspace-on-hold-p agent)
       (not (agent-workspace--hold-issue-p agent))))

(defun agent-workspace--hold-check (agent)
  "A user error if AGENT can't be held: only a worker is."
  (cond ((agent-workspace-once-p agent)
         (user-error "%s was made for one job: it leaves once that's done, and can't be held"
                     (agent-workspace-agent-name agent)))
        ((not (agent-workspace-worker-p agent))
         (user-error "%s has a role of its own, %s, so it gets only what you give it: only a worker is held"
                     (agent-workspace-agent-name agent) (agent-workspace-agent-role agent)))))

(defun agent-workspace-hold (agent on)
  "Hold AGENT, a worker (ON non-nil), or release it.
Held, it finishes what it's at, then keeps its session: it's given no issue,
and scaling neither removes nor wakes it.  Released, it's free again, idle
from now on.  Its loop and its pin stay as they are.  Kept in crew.json.  A
user error for an agent that isn't a worker."
  (when on (agent-workspace--hold-check agent))
  (unless (eq (and on t) (agent-workspace-on-hold-p agent))
    (agent-workspace--look-end agent)
    (agent-workspace--hold-set agent on (agent-workspace-session-role agent))
    (if on
        (agent-workspace--hold-settle agent)
      (agent-workspace--hold-released agent))
    (agent-workspace--hold-changed agent)))

(defun agent-workspace--hold-settle (agent)
  "AGENT, on hold, isn't tried again after a failure once it has finished.
That would start its session again."
  (when (agent-workspace--hold-keeps-p agent)
    (agent-workspace--dispatch-cancel agent)))

(defun agent-workspace--hold-released (agent)
  "AGENT, no longer on hold, goes on: idle from now, what waited for it done."
  (when (gethash agent agent-workspace--queue-rested)
    (puthash agent (float-time) agent-workspace--queue-rested))
  (run-at-time 0 nil #'agent-workspace--borrow-leave agent)
  (agent-workspace--dispatch-stuck agent)
  (agent-workspace--dispatch-soon (agent-workspace-agent-project agent)))

(defun agent-workspace--hold-changed (agent)
  "AGENT's hold, or its minute to look, changed: said to all that go by it."
  (agent-workspace--changed agent 'hold)
  (agent-workspace--coordinator-changed (agent-workspace-agent-project agent))
  (agent-workspace--beads-watch-update (agent-workspace-agent-project agent)))

(defun agent-workspace--hold-toggle (agent on)
  "Hold AGENT (ON non-nil) or release it, and say so."
  (agent-workspace-hold agent on)
  (message (if on "%s is held: it takes no new issue, and its chat stays (h releases it)"
             "%s is released: once free, it may get the next issue, in a fresh session")
           (agent-workspace-agent-name agent)))

(defun agent-workspace-hold-here ()
  "Hold the worker, or release it (h).
A held one finishes its step, then takes no new issue and keeps its chat.
crew.json keeps it."
  (interactive)
  (let ((agent (agent-workspace--current)))
    (agent-workspace--hold-toggle agent (not (agent-workspace-on-hold-p agent)))))

;; ====== THE MINUTE TO LOOK ======

(defun agent-workspace--look-until (agent)
  "When AGENT's minute to look is over, a `float-time', or nil: none."
  (plist-get (gethash agent agent-workspace--looks) :until))

(defun agent-workspace--look-end (agent)
  "AGENT's minute to look, if it's in it, over; nobody told."
  (when-let* ((look (gethash agent agent-workspace--looks)))
    (cancel-timer (plist-get look :timer))
    (remhash agent agent-workspace--looks)))

(defun agent-workspace--look-over (agent)
  "AGENT's minute to look has passed: it's free, and the coordinator looks."
  (agent-workspace--look-end agent)
  (agent-workspace--borrow-leave agent)
  (agent-workspace--dispatch-soon (agent-workspace-agent-project agent))
  (agent-workspace--hold-changed agent))

(defun agent-workspace--look-begin (agent)
  "AGENT's minute to look begins, if its step has just ended and you see it.
Its step is over once it rests, its issue gone.  Its chat not on screen
then, its loop off or AGENT held: it has none."
  (when (and (eq (gethash agent agent-workspace--look-steps) 'over)
             (agent-workspace--hold-rests-p agent)
             (not (agent-workspace--hold-issue-p agent)))
    (remhash agent agent-workspace--look-steps)
    (when (and (agent-workspace-agent-loop agent)
               (not (agent-workspace-on-hold-p agent))
               (agent-workspace--hold-worked-p agent)
               (agent-workspace--looked-at-p agent))
      (puthash agent (list :until (+ (float-time) agent-workspace--look-seconds)
                           :timer (run-at-time agent-workspace--look-seconds nil #'agent-workspace--look-over agent)
                           :rest t)
               agent-workspace--looks))))

(defun agent-workspace--look-state (agent)
  "AGENT's state changed: its minute to look begun, or over with its rest.
Found to wait on its background work, it isn't at rest yet: it begins then."
  (let ((look (gethash agent agent-workspace--looks)))
    (pcase (agent-workspace-agent-state agent)
      ((or 'desk 'done 'nap) (agent-workspace--look-begin agent))
      ((or 'working 'hand) (when look (plist-put look :rest nil)))
      ('waiting (when (plist-get look :rest)
                  (agent-workspace--look-end agent)
                  (puthash agent 'over agent-workspace--look-steps)))
      (_ (agent-workspace--look-end agent)))))

(defun agent-workspace--hold-changed-h (agent what)
  "AGENT's WHAT changed: its hold and its minute to look follow.
In `agent-workspace-change-functions'."
  (when (agent-workspace-worker-p agent)
    (pcase what
      ('state (agent-workspace--look-state agent))
      ('issue
       (if (not (agent-workspace-agent-issue agent))
           (when (eq (gethash agent agent-workspace--look-steps) 'on)
             (puthash agent 'over agent-workspace--look-steps)
             (agent-workspace--look-begin agent)
             (agent-workspace--hold-settle agent))
         (puthash agent 'on agent-workspace--look-steps)
         (agent-workspace--look-end agent)
         (when (and (agent-workspace-on-hold-p agent) (agent-workspace-agent-role agent))
           (agent-workspace--hold-set agent t (agent-workspace-agent-role agent)))))
      ('loop (unless (agent-workspace-agent-loop agent)
               (agent-workspace--look-end agent)))
      ('session (agent-workspace--look-end agent)
                (unless (agent-workspace-agent-issue agent)
                  (remhash agent agent-workspace--look-steps)))
      ((or 'forgotten 'closed) (agent-workspace--look-end agent)))))

;; ====== ITS LINE ======

(defun agent-workspace--hold-rests-p (agent)
  "Non-nil if AGENT is at the desk, done or napping."
  (memq (agent-workspace-agent-state agent) '(desk done nap)))

(defun agent-workspace--hold-worked-p (agent)
  "Non-nil if AGENT's session, there now, had a turn on an issue."
  (pcase-let ((`(,buffer . ,issues) (gethash agent agent-workspace--turned)))
    (and issues (buffer-live-p buffer) (eq buffer (agent-workspace-agent-buffer agent)))))

(defun agent-workspace--hold-shown (agent)
  "What AGENT's line says in its state's place, or nil: its state.
`held', on hold and at rest; `look', in its minute to look, at rest."
  (when (and (agent-workspace--hold-rests-p agent)
             (not (agent-workspace--giving-text agent)))
    (cond ((agent-workspace-on-hold-p agent) 'held)
          ((agent-workspace--look-until agent) 'look))))

(defun agent-workspace--last-role (agent)
  "The role AGENT, with none now, last had, or nil.
On hold, the one kept with its hold.  Else its session's, while that session
had a turn on an issue, as its [Hold] button goes by.  Only for what's shown
\(dimmed): it has no role, so it takes any issue and no limit counts it."
  (cond ((agent-workspace-agent-role agent) nil)
        ((agent-workspace-on-hold-p agent) (agent-workspace--hold-role agent))
        ((agent-workspace--hold-worked-p agent) (agent-workspace-session-role agent))))

(defun agent-workspace--shown-role-text (agent)
  "AGENT's role as its line says it, in words: \"reviewer\".
Its own, else the one it last had (`agent-workspace--last-role'), else
\"worker\"."
  (or (agent-workspace--last-role agent) (agent-workspace-role-text agent)))

(defun agent-workspace--hold-since (agent)
  "Since when AGENT rests, a `float-time', if its line says it, or nil."
  (when (agent-workspace--hold-shown agent)
    (agent-workspace--queue-rested-since agent (float-time))))

(defun agent-workspace--look-left (agent)
  "What's left of AGENT's minute to look: \"0:42\"."
  (let ((left (max 0 (ceiling (- (agent-workspace--look-until agent) (float-time))))))
    (format "%d:%02d" (/ left 60) (% left 60))))

(defun agent-workspace--hold-button (agent)
  "The button in AGENT's line that holds or releases it, or nil: none.
[Release] while it's on hold; [Hold], at rest, its session done with an
issue, [Hold · 0:42] in its minute to look.  None while its hand is raised:
its answers are there."
  (cond ((or (not (agent-workspace-worker-p agent)) (eq (agent-workspace-agent-state agent) 'hand)) nil)
        ((agent-workspace-on-hold-p agent)
         (agent-workspace--line-button "Release" (format "%s: release it, so it takes issues again (h)"
                                                         (agent-workspace-agent-name agent))
                                       (lambda () (agent-workspace--hold-toggle agent nil))))
        ((and (agent-workspace--hold-rests-p agent)
              (not (agent-workspace--hold-issue-p agent))
              (or (agent-workspace--look-until agent) (agent-workspace--hold-worked-p agent)))
         (agent-workspace--line-button (if (agent-workspace--look-until agent)
                                           (concat "Hold · " (agent-workspace--look-left agent))
                                         "Hold")
                                       (format "%s: hold it, so its chat stays: no new issue until it's released (h)"
                                               (agent-workspace-agent-name agent))
                                       (lambda () (agent-workspace--hold-toggle agent t))))))

(defun agent-workspace--hold-mark (agent)
  "The ⏸ of AGENT, on hold, two columns, or nil: in its lane, for its ↻.
At rest, two blanks: the ⏸ is its state's there, drawn once."
  (when (agent-workspace-on-hold-p agent)
    (propertize (if (eq (agent-workspace--hold-shown agent) 'held) "  "
                  (agent-workspace-glyph 'hold (if (agent-workspace-dim-p agent) 'shadow (agent-workspace--fg agent))))
                'help-echo "Held: it takes no new issue, and its chat stays (h releases it)")))

(provide 'agent-workspace-holds)

;;; agent-workspace-holds.el ends here
