;;; agent-workspace-handover.el --- Issues as the crew's channel: work handed on  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Yorgos S.

;; Author: Yorgos S.  <https://github.com/smyrgeorge>
;; Assisted-by: Claude:claude-opus-5-5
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

;; Issues as the crew's channel: work handed from role to role by labels and
;; status.
;;
;; A role's file names the roles its finished issues go to (hands-to:
;; builder), in order: the first one the crew has an agent of (awake or
;; asleep) takes them; any: every role with labels, the agent choosing; none
;; in the crew, it tells you.  returns-to: where work goes back (changes
;; asked, a test failing).  The starters hand work
;; along one chain: builder, tester, documenter, reviewer (which merges what
;; it approves), a role the crew has none of skipped; changes asked, a test
;; or the suite failing, back to the builders.  An
;; investigator's findings (and a designer's, security's, a profiler's) go to
;; the builders.  Every agent is told the project's roles and their labels.
;; Each agent is told how: the command that reports how its part ended
;; (agent-workspace finish: request-finish.el), its notes what they need; the
;; coordinator (coordinator.el) then changes the issue's label from its
;; role's to the next one's, the issue open again and unassigned, handed on
;; or sent back.  Beads' history says who did what.  The first free agent of that role
;; takes it: the room offers it you ([Give it to ken], once per issue, when one
;; is free), or the coordinator gives it one whose loop is on.  Claiming is bd's,
;; atomic: two agents never get the same issue.  The room says each hand-over
;; (room.el, as the issue changed: its label moved, open again).
;;
;; An issue in a flow follows it instead (flows.el): its own prompt says
;; where it goes next (flow-prompt.el).
;;
;; Only with `agent-workspace-agents-talk' (agent-workspace.el):
;; without it, an agent whose role hands on is told to hand nothing on, only to
;; tell you (its role's instructions say it hands on "as you're told").  The
;; offers stay: a ready issue of a role, for you to give.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--borrow-ask "agent-workspace-worktree-borrow")
(declare-function agent-workspace--give-check "agent-workspace-issues")
(declare-function agent-workspace--inbox-button "agent-workspace-inbox")
(declare-function agent-workspace-issues-data "agent-workspace-issues")
(declare-function agent-workspace--ordered "agent-workspace-app")
(declare-function agent-workspace--project-role "agent-workspace-roles")
(declare-function agent-workspace--room-redraw-soon "agent-workspace-room")
(declare-function agent-workspace--finish-told "agent-workspace-flow-prompt")
(declare-function agent-workspace-flows "agent-workspace-flows")
(declare-function agent-workspace--give-refused "agent-workspace-issues")
(declare-function agent-workspace-give-issue "agent-workspace-issues")
(declare-function agent-workspace-roles "agent-workspace-roles")
(declare-function agent-workspace-room-post "agent-workspace-room")
(declare-function agent-workspace--crew-worker-p "agent-workspace-workers")
(declare-function agent-workspace--takes-role-p "agent-workspace-workers")
(defvar agent-workspace-coordinator-hand-back)
(defvar agent-workspace--room-indent)
(defvar agent-workspace--roles-checked)

(defun agent-workspace--role-labels (project role)
  "ROLE's labels in PROJECT (the issues it's for)."
  (plist-get (cdr (assoc role (agent-workspace-roles project))) :labels))

(defun agent-workspace-label-role (project label)
  "The role of PROJECT whose issues LABEL marks, or nil."
  (car (seq-find (lambda (role) (member label (plist-get (cdr role) :labels)))
                 (agent-workspace-roles project))))

(defun agent-workspace--crew-has-p (project role)
  "Non-nil if PROJECT's crew has an agent of ROLE, awake or asleep.

Non-nil if PROJECT's crew has an agent of ROLE, awake or asleep (not
gone home), or a worker, which takes it with an issue."
  (or (seq-some (lambda (agent)
                  (and (equal (agent-workspace-agent-role agent) role)
                       (not (eq (agent-workspace-agent-state agent) 'home))))
                (agent-workspace-agents project))
      (agent-workspace--crew-worker-p project role)))

(defun agent-workspace-hands-to (project role &optional key)
  "Where ROLE's work goes in PROJECT's crew, by its KEY.

Where ROLE's work goes in PROJECT's crew, by its KEY (:hands-to, the
default, or :returns-to): of the roles it names, in order, the first one
the crew has an agent of, as a list; `any' (hands-to): every role of the
project with labels the crew has one of, but ROLE.  nil: none."
  (let* ((roles (agent-workspace-roles project))
         (names (plist-get (agent-workspace--project-role project role) (or key :hands-to))))
    (if (and (member "any" names) (not (eq key :returns-to)))
        (seq-filter (lambda (name)
                      (and (not (equal name role))
                           (plist-get (cdr (assoc name roles)) :labels)
                           (agent-workspace--crew-has-p project name)))
                    (mapcar #'car roles))
      (when-let* ((first (seq-find (lambda (name)
                                     (and (agent-workspace--role-labels project name)
                                          (agent-workspace--crew-has-p project name)))
                                   names)))
        (list first)))))

(defun agent-workspace--handover-roles (project role &optional key)
  "The roles ROLE's work may go to in PROJECT by its KEY.

The roles ROLE's work may go to in PROJECT by its KEY (:hands-to, the
default, or :returns-to), whatever the crew has: those it names that take
issues (have labels), in order; `any' (hands-to): every role with labels
but ROLE.  `agent-workspace-hands-to' picks among them by the crew."
  (let ((roles (agent-workspace-roles project))
        (names (plist-get (agent-workspace--project-role project role) (or key :hands-to))))
    (if (and (member "any" names) (not (eq key :returns-to)))
        (seq-filter (lambda (name) (and (not (equal name role)) (plist-get (cdr (assoc name roles)) :labels)))
                    (mapcar #'car roles))
      (seq-filter (lambda (name) (agent-workspace--role-labels project name)) names))))

(defun agent-workspace--handover-context (agent)
  "How AGENT hands an issue on, if its role hands to others: in what it's told.
In a project with flows, that an issue in one follows it instead.  In
`agent-workspace-context-functions'."
  (when-let* ((told (agent-workspace--handover-told agent)))
    (concat told
            (when (agent-workspace-flows (agent-workspace-agent-project agent))
              " An issue in a flow (a flow: label) follows its flow instead: the message that gives you \
the issue says its step there, that step's outcomes, and what to do at each."))))

(defun agent-workspace--handover-routed (project)
  "The other outcomes of a role of PROJECT that hands to any, as it's told.
A flow's step, in a project with flows, and duplicate."
  (concat
   (if (agent-workspace-flows project)
       (format " One that belongs in a flow goes there instead, the outcome FLOW/STEP, a step whose start isn't null \
(%s flows lists them), whether the crew has an agent for it or not: %s."
               agent-workspace-command (agent-workspace--finish-told nil "FLOW/STEP"))
     "")
   (format " One filed already is closed as a duplicate of the other, which stays open: %s."
           (agent-workspace--finish-told nil "duplicate" "--filed OTHER-ID"))))

(defun agent-workspace--handover-told (agent)
  "How AGENT hands an issue in no flow on, if its role hands to others.
Not the crew as its session starts (it changes while it runs: an agent
made, forgotten, gone home): the roles its hands-to names, in order, of
which the first the crew has an agent of then gets the issue; with `any',
the role it's for of those, or a flow's step, or closed as a duplicate
\(`agent-workspace--handover-routed'); its returns-to the same for work going
back.
Each with the command that reports it, `finish', which finds who it is, and
refuses while the crew has none of them.  While agents may not talk
\(`agent-workspace-agents-talk'), that it hands nothing on."
  (let* ((project (agent-workspace-agent-project agent))
         (name (agent-workspace-agent-role agent))
         (role (agent-workspace-role agent))
         (named (or (plist-get role :hands-to) (plist-get role :returns-to)))
         (to-any (member "any" (plist-get role :hands-to)))
         (next (agent-workspace--handover-roles project name))
         (back (agent-workspace--handover-roles project name :returns-to))
         (status (format "%s status says who is in it now; asleep counts, gone home doesn't"
                         agent-workspace-command))
         (finish (lambda (outcome) (agent-workspace--finish-told nil outcome)))
         (described (lambda (name)
                      (let ((what (plist-get (agent-workspace--project-role project name) :description)))
                        (if what (format "the %ss (%s)" name what) (format "the %ss" name)))))
         (plural (lambda (roles) (string-join (mapcar (lambda (to) (format "the %ss" to)) roles) ", ")))
         (first (lambda (roles)
                  (if (cdr roles)
                      (format "the first of these roles the crew has an agent of (%s): %s"
                              status (mapconcat described roles ", "))
                    (format "the %ss, if the crew has one (%s)" (car roles) status))))
         (hand-back (format " When you can't go on with it, hand it back to its queue, the notes saying why: %s."
                            (funcall finish agent-workspace-coordinator-hand-back))))
    (cond
     ((and named (not agent-workspace-agents-talk))
      (concat
       "You work only with the user, never with the other agents of your crew: hand nothing on to \
them, whatever your role's instructions say. When your part of an issue is done, leave its labels, \
status and assignee as they are, tell the user what you did"
       (cond
        ((null next) "")
        (to-any " and which role it's for next")
        ((null (cdr next)) (format " and which role is next (\"next: the %ss\")" (car next)))
        (t (format " and which role is next: the first of %s the crew has an agent of (%s), as \"next: the %ss\""
                   (funcall plural next) status (car next))))
       ", and end your turn: the user decides what comes next, and who takes it."
       (when next
         (format " What they need, write on the issue first: %s. It writes the notes, and its answer has the \
command that moves the issue, for the user."
                 (funcall finish (if to-any "ROLE" "done"))))
       (if to-any (agent-workspace--handover-routed project) "")
       hand-back))
     ((not named) nil)
     (t
      (concat
       "Work moves between roles through the project's issues, by the command that says how your part of one \
ended. It moves the issue you hold (its labels, its status, its assignee: never change them with bd), your notes what the next one needs (long ones: --notes-file FILE instead)."
       (cond
        ((null next)
         (if (plist-get role :hands-to)
             " When your part of an issue is done, leave its labels, status and assignee as they are, tell \
the user what you did and that it's ready for them, and end your turn."
           (format " When your part of an issue is done and nothing is left to do, it closes, your notes the reason: %s."
                   (funcall finish "done"))))
        (t
         (concat
          " When your part of an issue is done, hand it to "
          (if to-any
              (format "the role it's for, of those the crew has an agent of (%s), its name the outcome (%s): %s"
                      status (string-join next ", ") (funcall finish "ROLE"))
            (format "%s: %s" (funcall first next) (funcall finish "done")))
          ". Then tell the user, and end your turn: the first free "
          (if (or to-any (cdr next)) "agent of that role" (car next))
          " takes it. "
          (format "If the crew has %s, it's refused and stays yours: tell the user \
what you did and that it's ready for them, and end your turn."
                  (if (or to-any (cdr next)) "none of them" (format "no %s" (car next)))))))
       (if to-any (agent-workspace--handover-routed project) "")
       (when back
         (format " When it must go back instead (changes asked, a test failing), give it back to %s: %s. The first \
of them free takes it, on its branch."
                 (funcall first back) (funcall finish "changes")))
       hand-back)))))


(defun agent-workspace--roles-context (agent)
  "The roles of AGENT's project, a line each.

The roles of AGENT's project, a line each (its name, what it does, the
labels of the issues it's for), from their files: the starters, the
project's own and your local ones.  In `agent-workspace-context-functions',
before how it hands on."
  (let ((roles (agent-workspace-roles (agent-workspace-agent-project agent))))
    (when roles
      (concat "The project's roles, and the labels of the issues each is for (an issue goes to a \
role by its label):"
              (mapconcat (lambda (role)
                           (let ((labels (plist-get (cdr role) :labels))
                                 (what (plist-get (cdr role) :description)))
                             (format "\n- %s%s: %s" (car role) (if what (concat ", " what) "")
                                     (if labels (string-join labels ", ") "no labels"))))
                         roles "")))))


;; ====== A READY ISSUE OFFERED ======

(defvar agent-workspace--offered (make-hash-table :test #'equal)
  "A project's issues offered in the room:
\((ID ROLE ASSIGNEE) . NAME)s, once each: offered again once handed to
another role (or back to an agent).")

(defvar agent-workspace-offer-skip-functions nil
  "Called with an agent:
non-nil if it's never offered an issue (its loop on: the coordinator gives
it them).")

(defun agent-workspace--free-to-offer-p (agent)
  "Non-nil if AGENT is free to be offered an issue:
at the desk or done, on none, nothing skipping it (its loop)."
  (and (memq (agent-workspace-agent-state agent) '(desk done))
       (not (agent-workspace-agent-issue agent))
       (not (agent-workspace--giving-id agent))
       (not (agent-workspace--run-hook-until-success agent-workspace--offer-skip-handlers 'agent-workspace-offer-skip-functions agent))))

(defun agent-workspace--free-for (project role)
  "PROJECT's first agent of ROLE, else worker, free to take an issue of it:
at the desk or done, on none, nothing skipping it."
  (seq-find (lambda (agent)
              (and (agent-workspace--takes-role-p agent role)
                   (agent-workspace--free-to-offer-p agent)))
            (agent-workspace--ordered project)))

(defun agent-workspace--offer-ready (project &optional data)
  "PROJECT's ready issues for a role (DATA, else as last fetched)
offered in the room to its first free agent, once each; one you assigned
to an agent (open), to that agent, once it's free.  Its
role files checked once a second at most for them all (the crew's order:
`agent-workspace--roles-checked')."
  (let* ((agent-workspace--roles-checked (or agent-workspace--roles-checked t))
         (key (agent-workspace--root project))
         (data (or data (agent-workspace-issues-data project)))
         (ready (mapcar (lambda (issue) (list (plist-get issue :id) (plist-get issue :role) (plist-get issue :assignee)))
                        (plist-get data :ready))))
    ;; One ready no more (taken, handed on): forgotten, offered again the
    ;; next time it's ready so (a re-review after changes, a second return).
    (when data
      (puthash key (seq-filter (lambda (entry) (member (car entry) ready)) (gethash key agent-workspace--offered))
               agent-workspace--offered))
    (dolist (issue (plist-get data :ready))
      (let* ((id (plist-get issue :id))
             (role (plist-get issue :role))
             (assignee (plist-get issue :assignee))
             (back (and assignee (agent-workspace-agent assignee project)))
             (offer (list id role assignee)))
        (when-let* (((not (assoc offer (gethash key agent-workspace--offered))))
                    (agent (cond (assignee (and back (agent-workspace--free-to-offer-p back) back))
                                 (role (agent-workspace--free-for project role)))))
          (push (cons offer (agent-workspace-agent-name agent)) (gethash key agent-workspace--offered))
          (agent-workspace-room-post project :kind 'offer :agent (agent-workspace-agent-name agent)
                                     :issue-id id :role role
                                     :text (if back
                                               (format "%s is assigned to %s, free now" id assignee)
                                             (format "%s is ready for the %ss: %s is free"
                                                     id role (agent-workspace-agent-name agent)))))))))

(defun agent-workspace--offer-fetched-h (project data)
  "PROJECT's issues fetched (DATA):
the ready ones offered, the offers' buttons drawn again (gone with their
issue).  In `agent-workspace-issues-fetched-functions'."
  (agent-workspace--offer-ready project data)
  (when (fboundp 'agent-workspace--room-redraw-soon)
    (agent-workspace--room-redraw-soon project)))

(defun agent-workspace--offer-state-h (agent _old new)
  "AGENT free (NEW, its state, desk or done):
its crew's ready issues offered (as last fetched).  In
`agent-workspace-state-change-functions'."
  (when (memq new '(desk done))
    (agent-workspace--offer-ready (agent-workspace-agent-project agent))))


(defun agent-workspace--still-ready (project id &optional name)
  "PROJECT's issue ID if it's still ready (as last fetched), not given since.

PROJECT's issue ID if it's still ready (as last fetched), not given
since, and nobody's (or the agent NAME's: assigned to it)."
  (seq-find (lambda (issue) (and (equal (plist-get issue :id) id)
                                 (not (plist-get issue :given))
                                 (member (plist-get issue :assignee) (list nil name))))
            (plist-get (agent-workspace-issues-data project) :ready)))

(defun agent-workspace--ready-given (project id name)
  "PROJECT's ready issue ID (as last fetched)
marked given to the agent NAME until it's fetched again: not offered to
another meanwhile, its offer's button gone."
  (when-let* ((ready (seq-find (lambda (ready) (equal (plist-get ready :id) id))
                               (plist-get (agent-workspace-issues-data project) :ready))))
    (plist-put ready :assignee name)
    (plist-put ready :given name)
    (agent-workspace--room-redraw-soon project)))

(defun agent-workspace-offer-take (project id name)
  "PROJECT's ready issue ID given to the agent NAME: free, it takes it now;
working, after its turn.  Claimed for it in bd at once, its branch for it
first (`agent-workspace-give-issue'), bd asked in the background: refused,
said, if another agent has it, or its worktree has changes not committed.
Its branch checked out in a worktree of yours: you're asked whether the
agent may borrow that one (`agent-workspace--borrow-ask')."
  (let* ((issue (or (agent-workspace--still-ready project id name) (user-error "%s is not ready any more" id)))
         (agent (or (agent-workspace-agent name project) (user-error "%s is not in the crew now" name)))
         (borrow (progn (agent-workspace--give-check agent id)
                        (agent-workspace--borrow-ask project id (plist-get issue :type) (plist-get issue :title)
                                                     agent))))
    (agent-workspace-give-issue
     agent id (plist-get issue :title) (plist-get issue :type)
     (lambda (_how why)
       (if why
           (agent-workspace--give-refused agent why)
         (agent-workspace--ready-given project id name)
         (agent-workspace-room-post project :kind 'issue :agent name :text (format "given %s (you)" id))))
     borrow)))

(defun agent-workspace--room-offer-line (project entry)
  "An offer's button while its issue is still ready.

ENTRY's, an offer in PROJECT's room, while its issue is still ready, for
the role it was offered for (not since handed to another): [Give it to
NAME]."
  (let* ((id (plist-get entry :issue-id))
         (name (plist-get entry :agent))
         (issue (and id name (agent-workspace--still-ready project id name))))
    (when (and issue (agent-workspace-agent name project)
               (or (not (plist-member entry :role)) (equal (plist-get issue :role) (plist-get entry :role))))
      (concat (make-string agent-workspace--room-indent ?\s)
              (agent-workspace--inbox-button (format "Give it to %s" name)
                                             (lambda () (agent-workspace-offer-take project id name)))))))

(provide 'agent-workspace-handover)

;;; agent-workspace-handover.el ends here
