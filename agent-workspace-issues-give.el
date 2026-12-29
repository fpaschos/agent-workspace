;;; agent-workspace-issues-give.el --- An issue you give, in a fresh session once its agent rests  -*- lexical-binding: t; -*-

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

;; An issue you give (t, an offer's button, bin/agent-workspace give:
;; issues.el), looping or not, gets a fresh session as one the coordinator gives does: its
;; session started again if it had a turn, none on that issue (one given
;; back to the session that worked on it keeps it), the room saying so
;; ("started again, fresh: given ID").  Not while it works, waits on its
;; background work, or has a prompt queued or text typed: once it rests,
;; the coordinator giving it nothing meanwhile.  Text typed at its prompt as you
;; give it: refused, nothing given.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--idle-p "agent-workspace-free")
(declare-function agent-workspace--issue-know "agent-workspace-flow-prompt")
(declare-function agent-workspace--resting-p "agent-workspace-free")
(declare-function agent-workspace--once-up "agent-workspace-session")
(declare-function agent-workspace--room-say "agent-workspace-room")
(declare-function agent-workspace--start-asked-p "agent-workspace-session")
(declare-function agent-workspace-paused-p "agent-workspace-pause")
(declare-function agent-workspace-send "agent-workspace-session")

(defvar agent-workspace--given (make-hash-table :test #'eq :weakness 'key)
  "An agent given an issue by you while it wasn't at rest, its session used.
\(ID TITLE TIMER ASKING KEEP): its session starts again, fresh, and gets the
issue once it rests (TIMER: its next look, while what it would lose holds
it; ASKING: it rests, and bd is asked of the issue).  KEEP: its session
kept, not started again; only text typed at its prompt held the issue.")

(defconst agent-workspace--given-every 3
  "Seconds between two looks at an agent given an issue, at rest but held.
Held by what a fresh session would lose: text typed at its prompt, a
prompt queued.")

(defun agent-workspace--given-id (agent)
  "The issue given AGENT that waits for its session to start again, or nil."
  (car (gethash agent agent-workspace--given)))

(defun agent-workspace--give-ready-p (agent)
  "Non-nil if AGENT's session can start again now, losing nothing.
At the desk, done, napping or stuck, and idle
\(`agent-workspace--idle-p')."
  (and (memq (agent-workspace-agent-state agent) '(desk done nap stuck))
       (agent-workspace--idle-p agent)))

(defun agent-workspace--give-fresh (agent id title)
  "AGENT, given issue ID (its TITLE) by you, needs a fresh session for it.
Started again, then sent \"Work on ID: TITLE\", as the coordinator gives one:
now if it rests (`sent'), else once it does (`queued'): its turn over,
nothing of it left in the background, queued or typed at its prompt.
A user error, ID given back, if its session didn't start now."
  (if (agent-workspace--give-ready-p agent)
      (progn (agent-workspace--give-start agent id title t)
             'sent)
    (agent-workspace--give-later agent id title)))

(defun agent-workspace--give-later (agent id title &optional keep)
  "AGENT, given issue ID (its TITLE), gets it once it can: `queued'.
KEEP: in the session it has, once nothing's typed at its prompt."
  (puthash agent (list id title nil nil keep) agent-workspace--given)
  ;; At rest already: no change of its state looks again.
  (when (agent-workspace--resting-p agent)
    (agent-workspace--give-due agent))
  'queued)

(defun agent-workspace--give-start (agent id title &optional now keep)
  "AGENT's session started again, fresh, for issue ID; then sent it.
TITLE, its title.  The room says it: \"started again, fresh: given ID\".
Its session not started (AGENT stuck, saying why): ID given back, a user
error if NOW (given now), else said in the room.  On another machine, it's
sent once its place there is prepared (`agent-workspace--give-once-up').
KEEP: the session it has kept, only sent it."
  (cond
   ((or keep
        (let ((agent-workspace--issue-prompt-follows t))
          (agent-workspace-restart agent (concat "given " id))))
    (condition-case err
        (agent-workspace-send agent (agent-workspace--issue-prompt-to agent id title) :submit t)
      (error (if now
                 (signal (car err) (cdr err))
               (agent-workspace--give-unsent agent id err)))))
   ((agent-workspace--start-asked-p agent)
    (agent-workspace--give-once-up agent id title))
   (t
    (agent-workspace--give-back agent)
    (if now
        (user-error "%s not given to %s: its session didn't start" id (agent-workspace-agent-name agent))
      (agent-workspace--give-not-started agent id)))))

(defun agent-workspace--give-unsent (agent id err)
  "Say in its room that AGENT didn't get issue ID, ERR."
  (agent-workspace--room-say agent 'note (format "didn't get %s: %s" id (error-message-string err))))

(defun agent-workspace--give-not-started (agent id)
  "Say in its room that AGENT gave issue ID back, its session not started."
  (agent-workspace--room-say agent 'note (format "gave %s back: its session didn't start" id)))

(defun agent-workspace--give-once-up (agent id title)
  "AGENT, its session about to start, sent issue ID (its TITLE) once it's there.
Not started, or put to sleep by you: ID given back, said in the room."
  (agent-workspace--once-up
   agent (agent-workspace--issue-prompt-to agent id title)
   (lambda (prompt)
     (cond
      ;; Given back since, or another's.
      ((not (equal id (agent-workspace-agent-issue agent))))
      ((agent-workspace-live-p agent)
       (condition-case err
           (agent-workspace-send agent prompt :submit t)
         (error (agent-workspace--give-unsent agent id err))))
      (t (agent-workspace--give-back agent)
         (agent-workspace--give-not-started agent id))))))

(defun agent-workspace--give-due (agent)
  "AGENT, given an issue while it wasn't at rest: started again for it if it is.
Out of its crew, asleep (the issue given back), gone home, or the issue no
longer its (given back, closed): no more.  Working, its hand raised, waiting
on its background work: its next state looks again.  At rest, but text typed
at its prompt or a prompt queued: looked at again in a few seconds.  What
its prompt says of the issue is asked of bd first, in the background."
  (pcase-let ((`(,id ,title ,timer ,asking ,keep) (gethash agent agent-workspace--given)))
    (when timer
      (cancel-timer timer))
    (cond
     ((not id))
     ;; Asked for it already: that answer looks again.
     ((and asking (agent-workspace--up-p agent)))
     ((not (and (memq agent (agent-workspace-agents (agent-workspace-agent-project agent)))
                (agent-workspace--up-p agent)
                (equal id (agent-workspace-agent-issue agent))))
      (remhash agent agent-workspace--given)
      ;; Put to sleep before it was told of it: nobody would work on it. Its
      ;; crew paused, it gets it as that goes on.
      (when (and (eq (agent-workspace-agent-state agent) 'asleep)
                 (equal id (agent-workspace-agent-issue agent))
                 (not (agent-workspace-paused-p (agent-workspace-agent-project agent))))
        (agent-workspace--give-back agent)
        (agent-workspace--room-say agent 'note (format "gave %s back: put to sleep before it got it" id))))
     ((agent-workspace--give-ready-p agent)
      (let ((entry (list id title nil t keep)))
        (puthash agent entry agent-workspace--given)
        (agent-workspace--giving-put agent id)
        (agent-workspace--issue-know
         agent id nil
         (lambda (known)
           (agent-workspace--giving-put agent nil)
           (when (eq entry (gethash agent agent-workspace--given))
             (if (and (agent-workspace--give-ready-p agent)
                      (agent-workspace-live-p agent)
                      (equal id (agent-workspace-agent-issue agent)))
                 (let ((agent-workspace--issue-known known))
                   (remhash agent agent-workspace--given)
                   (agent-workspace--give-start agent id title nil keep))
               ;; At work again, asleep, the issue no longer its...
               (puthash agent (list id title nil nil keep) agent-workspace--given)
               (agent-workspace--give-due agent)))))))
     ((memq (agent-workspace-agent-state agent) '(desk done nap stuck))
      (puthash agent (list id title (run-at-time agent-workspace--given-every nil
                                                 #'agent-workspace--give-due agent)
                           nil keep)
               agent-workspace--given))
     (t (puthash agent (list id title nil nil keep) agent-workspace--given)))))

(provide 'agent-workspace-issues-give)

;;; agent-workspace-issues-give.el ends here
