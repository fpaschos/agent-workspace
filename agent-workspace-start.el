;;; agent-workspace-start.el --- An agent's start, watched  -*- lexical-binding: t; -*-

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

;; An agent's start (`agent-workspace--start-1', session.el) watched until its
;; agent is at the desk, so that none stays waking up for good.
;;
;; - Cut short (a quit, a throw to something outside it): started again.
;; - Nothing coming of it for `agent-workspace--start-tick' times
;;   `agent-workspace--start-ticks' seconds (it waits on a question nobody
;;   answers, its agent says nothing): cut, and started again.  Each step of its
;;   agent's start counts as a sign: a slow one that goes on is left alone.
;; - `agent-workspace--start-tries' starts in all, then it's stuck, saying why.
;; - What it's sent before its turn is kept, across its starts: sent once its
;;   session is there, or said not to be.
;;
;; A start that waits runs Emacs's timers inside it (a question in the
;; minibuffer, `accept-process-output'): one of them sees that it's hung, and
;; throws to it, which ends its question too.  Its time is counted in ticks,
;; not by the clock: Emacs busy, or the machine asleep, isn't its start's
;; silence.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'agent-workspace-core)
(require 'agent-workspace-session)

(declare-function agent-shell-buffers "agent-shell")
(declare-function agent-workspace-room-post "agent-workspace-room")
(declare-function agent-workspace--pulse-duration "agent-workspace-pulse")

(defvar agent-workspace--start-tick 30
  "Seconds between two looks at an agent's start.")

(defvar agent-workspace--start-ticks 6
  "How many looks in a row with no sign of an agent's start make it hung.")

(defvar agent-workspace--start-tries 3
  "How many times an agent's session is started, cut short or hung, in all.")

(defvar agent-workspace--start-again-after 2
  "Seconds before an agent's session, its start cut short, is started again.")

(defvar agent-workspace--start-watches (make-hash-table :test #'eq :weakness 'key)
  "An agent waking up to its last start, a plist.
:running, non-nil while it's on the stack; :quiet, the looks since its last
sign; :timer, its next look; :shells, the `agent-shell' buffers there were
before it; :again, what the start before it was sent, for its session;
:sent, what its own session was, a list each, the last first: its text, then
submit, no-branch and late as `agent-workspace-send' has them.")

(defvar agent-workspace--start-cuts (make-hash-table :test #'eq :weakness 'key)
  "An agent waking up to how many of its starts were cut short or hung.")

(defun agent-workspace--start-tries-forget (agent)
  "AGENT's starts count from none again: it's started for another reason."
  (remhash agent agent-workspace--start-cuts))

(defun agent-workspace--start-current-p (agent start)
  "Non-nil if START is AGENT's last start, AGENT still waking up from it."
  (eq start (gethash agent agent-workspace--start-watches)))

;; ====== WATCHING IT ======

(defun agent-workspace--start-watched (agent function)
  "Call FUNCTION with AGENT's start, watched: its session's buffer, or nil.
FUNCTION starts it (`agent-workspace--start-session').  It left by a quit or
a throw, or hung: AGENT started again in a moment, or stuck, saying why."
  (let ((start (list :running t :quiet 0 :timer nil :shells (agent-shell-buffers) :sent nil
                     :again (agent-workspace--start-unwatch agent)))
        (why "its start was cut short"))
    (puthash agent start agent-workspace--start-watches)
    (agent-workspace--start-look-later agent start)
    (unwind-protect
        ;; START, thrown to by its look (`agent-workspace--start-look').
        (prog1 (catch start
                 (prog1 (funcall function start)
                   (setq why nil)))
          (when why
            (setq why (agent-workspace--start-hung-text))))
      (plist-put start :running nil)
      (when why
        (let ((inhibit-quit t))
          (agent-workspace--start-cut agent start why)))
      ;; Over, and not waking up from it: no look to come.
      (unless (agent-workspace--start-current-p agent start)
        (cancel-timer (plist-get start :timer))))))

(defun agent-workspace--start-unwatch (agent)
  "AGENT's start no longer watched: what its session was sent, in order.
One still running is looked at all the same, to end it once it's hung."
  (when-let* ((start (gethash agent agent-workspace--start-watches)))
    (remhash agent agent-workspace--start-watches)
    (unless (plist-get start :running)
      (cancel-timer (plist-get start :timer)))
    (append (plist-get start :again) (reverse (plist-get start :sent)))))

(defun agent-workspace--start-sign (agent)
  "AGENT's start goes on: its session said something."
  (when-let* ((start (gethash agent agent-workspace--start-watches)))
    (plist-put start :quiet 0)))

(defun agent-workspace--start-look-later (agent start)
  "AGENT's START looked at in `agent-workspace--start-tick' seconds."
  (plist-put start :timer (run-at-time agent-workspace--start-tick nil
                                       #'agent-workspace--start-look agent start)))

(defun agent-workspace--start-look (agent start)
  "AGENT's START looked at: hung, it's cut.
Over, or another in its place: nothing more, unless it still runs."
  (let ((running (plist-get start :running)))
    (when (or running (agent-workspace--start-current-p agent start))
      (plist-put start :quiet (1+ (plist-get start :quiet)))
      (cond ((< (plist-get start :quiet) agent-workspace--start-ticks)
             (agent-workspace--start-look-later agent start))
            (running (throw start nil))
            (t (agent-workspace--start-cut agent start (agent-workspace--start-hung-text)))))))

(defun agent-workspace--start-hung-text ()
  "Why a start with no sign for too long was cut, in words."
  (format "nothing came of its start for %s"
          (agent-workspace--pulse-duration (* agent-workspace--start-tick agent-workspace--start-ticks))))

(defun agent-workspace--start-state-h (agent _old state)
  "AGENT now in STATE: awake, or no longer waking up, its start is over.
What its session was sent, and it won't get (asleep, gone, stuck): said."
  ;; Its state now too: a handler before this one may have started it again.
  (unless (or (eq state 'waking) (eq (agent-workspace-agent-state agent) 'waking))
    (agent-workspace--start-tries-forget agent)
    (when-let* ((sent (agent-workspace--start-unwatch agent))
                ((not (agent-workspace-live-p agent))))
      (run-at-time 0 nil #'agent-workspace--start-resend agent sent))))

;; ====== CUT SHORT, OR HUNG ======

(defun agent-workspace--start-cut (agent start why)
  "AGENT's START was cut, WHY: its session started again in a moment.
After `agent-workspace--start-tries' of them, AGENT is stuck, saying so.
What START left is gone.  Asleep, gone, or started again since: only that."
  (agent-workspace--start-leftovers agent start)
  (when (and (agent-workspace--start-current-p agent start)
             (memq agent (agent-workspace-agents (agent-workspace-agent-project agent))))
    (let ((cuts (1+ (gethash agent agent-workspace--start-cuts 0))))
      (puthash agent cuts agent-workspace--start-cuts)
      (if (>= cuts agent-workspace--start-tries)
          (agent-workspace--start-failed agent (format "%s (started %d times)" why cuts)
                                         (agent-workspace-agent-buffer agent))
        (agent-workspace-room-post
         (agent-workspace-agent-project agent) :kind 'note :agent (agent-workspace-agent-name agent)
         :text (format "%s: starting it again (try %d of %d)" why (1+ cuts) agent-workspace--start-tries))
        (agent-workspace--start-wait
         agent
         (lambda (answer)
           (let ((timer (run-at-time agent-workspace--start-again-after nil answer t)))
             (lambda () (cancel-timer timer))))
         (lambda (_) (agent-workspace--start agent))
         "starting again")))))

(defun agent-workspace--start-leftovers (agent start)
  "Kill the session AGENT's START was making as it was cut, not AGENT's yet."
  (when-let* ((dir (agent-workspace-agent-worktree agent)))
    (dolist (buffer (seq-difference (agent-shell-buffers) (plist-get start :shells) #'eq))
      (when (and (not (buffer-local-value 'agent-workspace--agent buffer))
                 (file-equal-p (buffer-local-value 'default-directory buffer) dir))
        (agent-workspace--session-kill buffer)))))

;; ====== WHAT IT'S SENT MEANWHILE ======

(defun agent-workspace--start-hold (agent start)
  "What AGENT is sent from now on waits for its session, START making it.
What the start before it was sent and didn't get, too.  What START is to call
once AGENT started is kept with it: a start that takes its place calls it."
  (puthash agent (list :then (agent-workspace--starting-then-of agent) :stop #'ignore)
           agent-workspace--starts-asked)
  (agent-workspace--start-resend agent (plist-get start :again))
  (plist-put start :again nil))

(defun agent-workspace--start-sent (agent sent)
  "Note that AGENT's session was SENT something before it was ready.
SENT: see `agent-workspace--start-watches'.  Its start hung, its next session
gets it."
  (when-let* (((eq (agent-workspace-agent-state agent) 'waking))
              (start (gethash agent agent-workspace--start-watches)))
    (plist-put start :sent (cons sent (plist-get start :sent)))))

(defun agent-workspace--start-sent-forget (agent)
  "What AGENT's starting session was sent is kept by another now."
  (when-let* ((start (gethash agent agent-workspace--start-watches)))
    (plist-put start :sent nil)
    (plist-put start :again nil)))

(defun agent-workspace--start-resend (agent sent)
  "AGENT sent what's in SENT, in order, once its session is there.
SENT: a list of `agent-workspace--start-watches'' :sent."
  (pcase-dolist (`(,text ,submit ,no-branch ,late) sent)
    (agent-workspace--send-once-up agent text submit no-branch late)))

(provide 'agent-workspace-start)

;;; agent-workspace-start.el ends here
