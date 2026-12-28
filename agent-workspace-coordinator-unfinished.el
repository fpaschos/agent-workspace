;;; agent-workspace-coordinator-unfinished.el --- An agent whose turn ends with no outcome  -*- lexical-binding: t; -*-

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

;; An agent says how its part of an issue ended with agent-workspace finish
;; (request-finish.el).  One that ends its turn holding an issue, in progress
;; and its own, without it, is reminded, once: the issue, and the command of
;; each outcome of its step.  Its next turn ending the same way, you're asked
;; (coordinator-questions.el): follow one of the step's outcomes, give the
;; issue back to its queue, remind the agent again, or leave it.
;;
;; Its loop on or off: you may have given it that issue.  Not one made for one
;; job, which has a reminder of its own (once.el).
;;
;; Its turn isn't over, for this, while it waits for something: its hand is
;; raised, its background work runs, a message or an event is queued for it,
;; an issue is being claimed for it or given to it, its crew is paused, or
;; you're typing at its prompt.  It's looked at again once that's over.  Nor
;; is it one you interrupted, or one that stopped on an error (it's
;; tried again: coordinator-dispatch.el).
;;
;; bd says whether it holds an issue, asked as its turn ends.  An outcome that
;; is yours to follow (agents may not talk: request-finish.el) was reported,
;; though the issue stays the agent's.
;;
;; That it was reminded is kept with the agent, in this Emacs, while it holds
;; that issue at that step: the issue's history says whether it left it since,
;; whoever moved it, and however.  Its session gone since its turn ended (put
;; to sleep, or Emacs started again): the agent remembers nothing of it, so
;; you're asked once it's back at its desk, and it isn't reminded.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-flow-prompt)
(require 'agent-workspace-coordinator)
(require 'agent-workspace-coordinator-questions)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--bd-ask "agent-workspace-issues")
(declare-function agent-workspace--bd-issue "agent-workspace-issues")
(declare-function agent-workspace--flow-event "agent-workspace-flows")
(declare-function agent-workspace--flow-move-choices "agent-workspace-flow-move")
(declare-function agent-workspace--flow-move-label "agent-workspace-flow-move")
(declare-function agent-workspace--flow-ways "agent-workspace-flows")
(declare-function agent-workspace--give-back-of "agent-workspace-issues")
(declare-function agent-workspace--inbox-waiting "agent-workspace-inbox")
(declare-function agent-workspace--issue "agent-workspace-issues")
(declare-function agent-workspace--issues-refresh-soon "agent-workspace-issues")
(declare-function agent-workspace--at-rest-p "agent-workspace-free")
(declare-function agent-workspace--dispatch-get "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--pulse-duration "agent-workspace-pulse")
(declare-function agent-workspace-issue-flow "agent-workspace-flows")
(declare-function agent-workspace-once-p "agent-workspace-once")
(declare-function agent-workspace-paused-p "agent-workspace-pause")
(declare-function agent-workspace-room-post "agent-workspace-room")
(declare-function agent-workspace-send "agent-workspace-session")
(defvar agent-workspace--crew-loading)

(defconst agent-workspace--unfinished-every 3
  "Seconds between two looks at an agent at rest that waits for something.")

(defconst agent-workspace--unfinished-retry 30
  "Seconds after which bd is asked again, when it didn't answer.")

(defvar agent-workspace--unfinished (make-hash-table :test #'eq :weakness 'key)
  "Each agent's turn's end, a plist:
:due, its turn over and not looked at yet: t, or `ask', its session gone
since (you're asked, it isn't reminded); :interrupted, you interrupted the
turn that ends; :timer, its next look; :asking, bd asked of its issue, an
object of that ask's own;
:issue, :step and :hold (`agent-workspace--unfinished-hold'), those that
what follows is of: :reminded; :reported, its outcome, yours to follow;
:left, you said to leave it.
:told, the reminder it was last given: (ID . TIME), the issue and when.")

(defun agent-workspace--unfinished-get (agent key)
  "KEY of AGENT's turn's end."
  (plist-get (gethash agent agent-workspace--unfinished) key))

(defun agent-workspace--unfinished-put (agent &rest keys)
  "KEYS (:KEY VALUE...) of AGENT's turn's end, set."
  (let ((entry (gethash agent agent-workspace--unfinished)))
    (cl-loop for (key value) on keys by #'cddr do (setq entry (plist-put entry key value)))
    (puthash agent entry agent-workspace--unfinished)))

;; ====== ITS TURN'S END ======

(defun agent-workspace--unfinished-turn-over (agent cancelled)
  "AGENT's turn is over, CANCELLED non-nil if you interrupted it.
Called by core.el before its state changes."
  (agent-workspace--unfinished-put agent :interrupted (and cancelled t)))

(defun agent-workspace--unfinished-state-h (agent old new)
  "AGENT went from OLD to NEW: its turn over, it's looked at.
What bd was asked before says nothing of it now: not used, but for one that
naps, at rest as it was.  In `agent-workspace-state-change-functions'."
  (let ((due (agent-workspace--unfinished-get agent :due)))
    (unless (eq new 'nap) (agent-workspace--unfinished-put agent :asking nil))
    (pcase new
      ('working (agent-workspace--unfinished-put agent :due nil))
      ('stuck (agent-workspace--unfinished-put agent :due nil))
      ((or 'desk 'done)
       (when (and (memq old '(working hand)) (not (agent-workspace--unfinished-get agent :interrupted)))
         (agent-workspace--unfinished-put agent :due (or due t)))
       (agent-workspace--unfinished-put agent :interrupted nil)
       (agent-workspace--unfinished-look-soon agent))
      ((or 'asleep 'home)
       (when due (agent-workspace--unfinished-put agent :due 'ask))))))

(defun agent-workspace--unfinished-changed-h (agent what)
  "AGENT's WHAT changed: started again with its crew, or out of it.
Started again, its turns before aren't known: looked at once it's at its
desk.  In `agent-workspace-change-functions'."
  (pcase what
    ('created (when (bound-and-true-p agent-workspace--crew-loading)
                (agent-workspace--unfinished-put agent :due 'ask)))
    ;; Its issue handed on: were it to come back, it wasn't reminded of it.
    ('issue (when (and (agent-workspace--unfinished-get agent :told)
                       (not (equal (car (agent-workspace--unfinished-get agent :told)) (agent-workspace-agent-issue agent))))
              (agent-workspace--unfinished-put agent :told nil)))
    ((or 'forgotten 'closed)
     (when-let* ((timer (agent-workspace--unfinished-get agent :timer)))
       (cancel-timer timer))
     (remhash agent agent-workspace--unfinished))))

(defun agent-workspace--unfinished-reported (agent issue events)
  "AGENT reported an outcome of ISSUE, yours to follow: it's still its.
EVENTS: its history, nil if it can't be read."
  (let ((at (and events (agent-workspace--unfinished-at (agent-workspace-agent-project agent) issue events
                                                        (agent-workspace-agent-name agent)))))
    (agent-workspace--unfinished-of agent (plist-get issue :id) at
                                    (and at (agent-workspace--unfinished-hold agent at events)))
    (agent-workspace--unfinished-put agent :reported t)))

(defun agent-workspace--unfinished-hold (agent at events)
  "Which time AGENT holds its issue, AT its step, by EVENTS.
Another once it left it, however it moved, and came back: (STEPS . LEFT),
how many steps the issue did, and how many times it was nobody's, another's
or not in progress."
  (cons (length (plist-get at :steps))
        (seq-count (lambda (event)
                     (pcase-let (((map :kind :status :assignee) (agent-workspace--flow-event event)))
                       (or (memq kind '(closed reopened))
                           (and status (not (equal status "in_progress")))
                           (and assignee (not (equal assignee (agent-workspace-agent-name agent)))))))
                   events)))

(defun agent-workspace--unfinished-of (agent id at hold)
  "What's kept of AGENT is of issue ID, AT its step, held the time HOLD.
Of another issue, step or time, it's forgotten, and what you were asked of
ID then is closed.  AT and HOLD nil: not known, so taken for those of the
next look."
  (pcase-let (((map :issue (:step was) (:hold held)) (gethash agent agent-workspace--unfinished))
              (step (and at (or (plist-get at :job) "none"))))
    (unless (and (equal id issue)
                 (or (not held) (not hold) (and (equal step was) (equal hold held))))
      (when (equal id issue)
        (agent-workspace--questions-moved (agent-workspace-agent-project agent) id))
      (agent-workspace--unfinished-put agent :reminded nil :reported nil :left nil))
    (agent-workspace--unfinished-put agent :issue id :step step :hold hold)))

;; ====== LOOKED AT ======

(defun agent-workspace--unfinished-look-soon (agent &optional seconds)
  "AGENT looked at in SECONDS (default 0), if its turn's end is due one.
After `agent-shell' is done with its turn: a message queued goes first."
  (when-let* ((timer (agent-workspace--unfinished-get agent :timer)))
    (cancel-timer timer)
    (agent-workspace--unfinished-put agent :timer nil))
  (when (agent-workspace--unfinished-get agent :due)
    (agent-workspace--unfinished-put
     agent :timer (run-at-time (or seconds 0) nil #'agent-workspace--unfinished-look agent))))

(defun agent-workspace--unfinished-over-p (agent)
  "Non-nil if AGENT's turn is over, and it waits for nothing.
At rest (`agent-workspace--at-rest-p': its hand not raised, nothing in
the background, queued or typed), its crew not paused, no event queued.
Nor while the coordinator claims an issue for it: bd may have it as the
agent's already, before it's started on it."
  (and (agent-workspace--at-rest-p agent)
       (not (agent-workspace--dispatch-get agent :busy))
       (agent-workspace-live-p agent)
       (not (agent-workspace-paused-p (agent-workspace-agent-project agent)))
       (not (seq-some (lambda (event) (equal (plist-get event :to) (agent-workspace-agent-name agent)))
                      (agent-workspace--inbox-waiting (agent-workspace-agent-project agent))))))

(defun agent-workspace--unfinished-look (agent)
  "AGENT, its turn's end due a look: the issue it holds asked of bd.
Waiting for something still: looked at again in a few seconds; at work, or
its hand raised, as its state changes."
  (agent-workspace--unfinished-put agent :timer nil)
  (when (and (agent-workspace--unfinished-get agent :due)
             (not (agent-workspace--unfinished-get agent :asking))
             (memq (agent-workspace-agent-state agent) '(desk done nap))
             (memq agent (agent-workspace-agents (agent-workspace-agent-project agent))))
    (cond ((agent-workspace-once-p agent) (agent-workspace--unfinished-put agent :due nil))
          ((agent-workspace--unfinished-over-p agent) (agent-workspace--unfinished-ask agent))
          (t (agent-workspace--unfinished-look-soon agent agent-workspace--unfinished-every)))))

(defun agent-workspace--unfinished-ask (agent)
  "The issue AGENT holds, and its history, asked of bd, then acted on.
AGENT at work again meanwhile: the answer isn't used, that turn's end looks
again."
  (let ((project (agent-workspace-agent-project agent))
        (name (agent-workspace-agent-name agent))
        (asking (list 'asking)))
    (cl-labels
        ((ask (args then)
           (agent-workspace--bd-ask
            project nil args
            (lambda (result)
              ;; Run by bd's sentinel: an error there would leave it asking.
              (when (eq asking (agent-workspace--unfinished-get agent :asking))
                (condition-case err
                    (let ((read (agent-workspace--flow-bd-read result)))
                      (cond ((null result) (end nil))
                            ((eq read 'error) (again agent-workspace--unfinished-retry))
                            ((not (and (agent-workspace--unfinished-get agent :due)
                                       (agent-workspace--unfinished-over-p agent)))
                             (again agent-workspace--unfinished-every))
                            (t (funcall then read))))
                  (error (end nil)
                         (message "%s not reminded of its issue: %s" name (error-message-string err))))))))
         (again (seconds)
           (agent-workspace--unfinished-put agent :asking nil)
           (agent-workspace--unfinished-look-soon agent seconds))
         (end (due) (agent-workspace--unfinished-put agent :asking nil :due due))
         (held (read)
           (let* ((doing (seq-remove (lambda (issue) (agent-workspace--give-back-of agent (alist-get 'id issue))) read))
                  (alist (or (seq-find (lambda (issue) (equal (alist-get 'id issue) (agent-workspace-agent-issue agent)))
                                       doing)
                             (car doing))))
             (if (not alist)
                 (end nil)
               (ask (list "history" (alist-get 'id alist) "--events" "--json")
                    (lambda (events)
                      (let ((due (agent-workspace--unfinished-get agent :due)))
                        (end nil)
                        (agent-workspace--unfinished-act agent (agent-workspace--issue alist) events due))))))))
      (agent-workspace--unfinished-put agent :asking asking)
      (ask (list "list" "--status" "in_progress" "--assignee" name "--json" "--limit" "0") #'held))))

(defun agent-workspace--unfinished-act (agent issue events due)
  "AGENT's turn over, ISSUE, with EVENTS, still its: it's told, or you are.
Reminded once; you're asked once: not while that question is open, nor after
you said to leave it.  DUE: `ask', it isn't reminded."
  (let* ((project (agent-workspace-agent-project agent))
         (id (plist-get issue :id))
         (at (agent-workspace--unfinished-at project issue events (agent-workspace-agent-name agent))))
    (agent-workspace--unfinished-of agent id at (agent-workspace--unfinished-hold agent at events))
    (unless (or (agent-workspace--unfinished-get agent :reported)
                (agent-workspace--unfinished-get agent :left)
                (seq-some (lambda (question) (and (equal (plist-get question :issue) id)
                                                  (equal (plist-get question :agent) (agent-workspace-agent-name agent))))
                          (agent-workspace-questions project)))
      (if (or (eq due 'ask) (agent-workspace--unfinished-get agent :reminded))
          (agent-workspace--unfinished-question agent issue events at (eq due 'ask))
        (agent-workspace--unfinished-remind agent issue at)))))

;; ====== ITS STEP ======

(defun agent-workspace--unfinished-at (project issue events name)
  "Where ISSUE of PROJECT, held by the agent NAME, is, by EVENTS: a plist.
:flow, its flow or the one in memory, :job, its step, and :steps, those it
did (`agent-workspace--coordinator-place'); or :problem, why that isn't
known."
  (condition-case err
      (pcase-let ((`(,flow ,job ,steps) (agent-workspace--coordinator-place project issue events name)))
        (list :flow flow :job job :steps steps))
    (user-error (list :problem (error-message-string err)))))

(defun agent-workspace--unfinished-title (issue)
  "ISSUE's id and title: \"demo-1 (Lexer)\"."
  (if (string-empty-p (or (plist-get issue :title) "")) (plist-get issue :id)
    (format "%s (%s)" (plist-get issue :id) (plist-get issue :title))))

;; ====== REMINDED ======

(defun agent-workspace--unfinished-told (agent issue at)
  "What AGENT is reminded of: ISSUE, AT its step, and how it reports its end."
  (pcase-let (((map :flow :job :problem) at)
              (id (plist-get issue :id)))
    (concat
     (format "You ended your turn holding %s%s, with no outcome reported, so it goes nowhere: it's still yours, in progress."
             (agent-workspace--unfinished-title issue) (if job (format ", at %s" job) ""))
     (if problem (format " Where it goes next isn't known: %s." problem) "")
     "\n\nIf your part of it is over, say how it ended, with that outcome's command:"
     (mapconcat (lambda (way) (car (agent-workspace--flow-outcome-told agent id flow job way)))
                (and flow (agent-workspace--flow-ways flow job)) "")
     (format "\n- %s: when you can't go on with it: back to its step's queue, open and nobody's, the notes saying why: %s"
             agent-workspace-coordinator-hand-back
             (agent-workspace--finish-told id agent-workspace-coordinator-hand-back))
     "\n\nIf it isn't, go on with it. If you're waiting for the user, raise your hand: ask them with your question \
tool, or on your canvas. A question in your reply alone raises none. You're reminded only once: if your next turn \
ends the same way, the user is asked.")))

(defun agent-workspace--unfinished-remind (agent issue at)
  "AGENT told, once, that it holds ISSUE, AT its step, and how to report its end."
  (agent-workspace-send agent (agent-workspace--unfinished-told agent issue at) :submit t :no-branch t)
  (agent-workspace--unfinished-put agent :reminded t :told (cons (plist-get issue :id) (float-time)))
  (agent-workspace--coordinator-log (agent-workspace-agent-project agent) 'reminded
                                    :agent (agent-workspace-agent-name agent) :issue (plist-get issue :id)
                                    :step (plist-get at :job)
                                    :why "its turn ended with it still its, no outcome reported")
  (agent-workspace-room-post (agent-workspace-agent-project agent) :kind 'note
                             :agent (agent-workspace-agent-name agent) :issue-id (plist-get issue :id)
                             :text (format "reminded: its turn ended with %s still its, no outcome reported"
                                           (plist-get issue :id))))

(defun agent-workspace-unfinished-reminded (project)
  "PROJECT's agents reminded of the issue they hold still: a plist each.
The latest first: :agent, its name; :issue, its id; :at, when, a
`float-time'.  Not one that reported its outcome since, nor one you were
asked about, or said to leave."
  (seq-sort-by
   (lambda (reminded) (plist-get reminded :at)) #'>
   (cl-loop for agent in (agent-workspace-agents project)
            for name = (agent-workspace-agent-name agent)
            for (id . at) = (agent-workspace--unfinished-get agent :told)
            when (and id (equal id (agent-workspace-agent-issue agent))
                      (not (agent-workspace--unfinished-get agent :reported))
                      (not (agent-workspace--unfinished-get agent :left))
                      (not (seq-some (lambda (question) (and (equal (plist-get question :issue) id)
                                                             (equal (plist-get question :agent) name)))
                                     (agent-workspace-questions project))))
            collect (list :agent name :issue id :at at))))

;; ====== YOU'RE ASKED ======

(defun agent-workspace--unfinished-held (project issue events)
  "How long ISSUE of PROJECT was held, by EVENTS: \"2h 5m\", or nil."
  (when-let* ((step (car (last (plist-get (agent-workspace-issue-flow project issue :events events) :steps))))
              (since (or (plist-get step :started) (plist-get step :since))))
    (agent-workspace--pulse-duration (max 0 (- (float-time) since)))))

(defun agent-workspace--unfinished-text (agent issue events at again)
  "What you're asked of AGENT and ISSUE, with EVENTS, AT its step.
AGAIN: its session started again since."
  (pcase-let* (((map :flow :job :problem) at)
               (held (agent-workspace--unfinished-held (agent-workspace-agent-project agent) issue events))
               (ways (and flow (agent-workspace--flow-ways flow job)))
               (named (lambda (does) (string-join (cl-loop for (outcome . (way)) in ways when (eq way does) collect outcome)
                                                  ", ")))
               (elsewhere (funcall named 'flow))
               (duplicate (funcall named 'duplicate)))
    (concat
     (format "%s (%s) holds %s%s%s, with no outcome reported%s"
             (agent-workspace-agent-name agent) (agent-workspace-role-text agent)
             (agent-workspace--unfinished-title issue)
             (if job (format ", at %s" job) "") (if held (format ", for %s" held) "")
             (if again ": its session started again since" ": it was reminded, and its turn ended so again"))
     (if problem (format ". Where it goes next isn't known: %s" problem) "")
     (if (string-empty-p elsewhere) ""
       (format ". %s needs another issue filed first, which its agent does" elsewhere))
     (if (string-empty-p duplicate) ""
       (format ". %s needs the issue that stays open, which its agent names" duplicate))
     ". What now?")))

(defun agent-workspace--unfinished-question (agent issue events at again)
  "Ask you what to do of ISSUE, which AGENT holds, with no outcome reported.
EVENTS, AT and AGAIN: as `agent-workspace--unfinished-text' takes them."
  (pcase-let* ((project (agent-workspace-agent-project agent))
               (name (agent-workspace-agent-name agent))
               ((map :flow :job) at)
               (id (plist-get issue :id))
               ;; A fetch has no history: its step by its labels alone, which
               ;; may be another of its role's.
               (labelled (plist-get (agent-workspace--unfinished-at project issue nil name) :job))
               (text (agent-workspace--unfinished-text agent issue events at again)))
    (agent-workspace--coordinator-log project 'asked :agent name :issue id :step job :why text)
    (agent-workspace-question-open
     project text
     (append
      (cl-loop for choice in (and flow (agent-workspace--flow-move-choices flow job))
               ;; Those name another issue: its agent knows which.
               unless (memq (plist-get choice :does) '(flow duplicate))
               collect (let ((outcome (plist-get choice :outcome))
                             (to (and (memq (plist-get choice :does) '(on back)) (plist-get choice :to))))
                         (list :label (agent-workspace--flow-move-label flow choice)
                               :help (format "%s, as if %s had reported %s" id name outcome)
                               :do (lambda (end) (agent-workspace--unfinished-follow agent id job outcome to end)))))
      (list (list :label "Give it back" :help (format "%s in its step's queue again, open and nobody's" id)
                  :do (lambda (end)
                        (agent-workspace--unfinished-follow
                         agent id job agent-workspace-coordinator-hand-back nil end)))
            (list :label "Remind it" :help "Its step's commands told again; you're asked again if its turn ends so"
                  :do (lambda (end)
                        (agent-workspace--unfinished-remind agent issue at)
                        (funcall end nil)))
            (list :label "Leave it" :help (format "Nothing more said of it while %s holds it at this step" name)
                  :do (lambda (end)
                        (agent-workspace--unfinished-put agent :left t)
                        (funcall end nil)))))
     :issue id :agent name :short "no outcome"
     :stands (lambda (now) (agent-workspace--unfinished-stands-p agent now nil labelled)))))

(defun agent-workspace--unfinished-stands-p (agent issue events job)
  "Non-nil if ISSUE is still AGENT's, in progress, at the step JOB.
By its labels and EVENTS, as JOB was worked out: nil, by its labels alone.
JOB nil: its step isn't known."
  (and issue
       (eq (plist-get issue :status) 'in_progress)
       (equal (plist-get issue :assignee) (agent-workspace-agent-name agent))
       (or (not job)
           (equal job (plist-get (agent-workspace--unfinished-at (agent-workspace-agent-project agent) issue events
                                                                 (agent-workspace-agent-name agent))
                                 :job)))))

(defun agent-workspace--unfinished-follow (agent id job outcome to end)
  "Issue ID, AGENT's at the step JOB, moved as you by OUTCOME, to its step TO.
END called with nil, or with why it wasn't moved."
  (let ((project (agent-workspace-agent-project agent))
        (name (agent-workspace-agent-name agent)))
    (cl-labels
        ((ask (args then)
           (agent-workspace--bd-ask
            project nil args
            (lambda (result)
              (safely (lambda () (funcall then result))))))
         ;; Run by bd's sentinel: an error there would leave it answering.
         (safely (function)
           (condition-case err (funcall function)
             (error (funcall end (error-message-string err)))))
         (shown (result)
           (let* ((alist (agent-workspace--bd-issue result))
                  (issue (and alist (agent-workspace--issue alist))))
             (if (not issue)
                 (funcall end (format "%s can't be read: %s" id (agent-workspace--coordinator-failed result)))
               (ask (list "history" id "--events" "--json") (lambda (history) (follow issue history))))))
         (follow (issue history)
           (let ((events (agent-workspace--flow-bd-read history)))
             (cond
              ((not (consp events))
               (funcall end (format "%s's history can't be read: %s" id (agent-workspace--coordinator-failed history))))
              ((not (agent-workspace--unfinished-stands-p agent issue events job))
               (agent-workspace--issues-refresh-soon project nil 0)
               (funcall end (format "%s isn't as it was when this was asked: it moved meanwhile" id)))
              (t (agent-workspace-coordinator-make
                  (agent-workspace-coordinator-work-out
                   project issue outcome :to to :events events
                   :notes (format "%s: the user's answer, as %s ended its turn with no outcome reported" outcome name))
                  (lambda (made) (safely (lambda () (made made)))))))))
         (made (made)
           (agent-workspace--issues-refresh-soon project nil 0)
           (if (not (eq (plist-get made :state) 'moved))
               (funcall end (plist-get made :why))
             (agent-workspace-coordinator-say (plist-get made :move))
             (funcall end nil))))
      (ask (list "show" id "--json") #'shown))))

(provide 'agent-workspace-coordinator-unfinished)

;;; agent-workspace-coordinator-unfinished.el ends here
