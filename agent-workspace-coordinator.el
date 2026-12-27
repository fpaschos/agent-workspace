;;; agent-workspace-coordinator.el --- An issue's next move, worked out and made  -*- lexical-binding: t; -*-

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

;; The coordinator: plain code that decides what happens next to an issue,
;; from the outcome its step had.  It decides two things here: where the
;; outcome leads, with the labels, the status, the assignee and the note
;; that come with it (`agent-workspace-coordinator-work-out', which changes
;; nothing); and, when the issue isn't as it was read, whether the move
;; still holds (`agent-workspace-coordinator-make', which makes it).
;;
;; How each thing is done is other files': reading the flows and an issue's
;; steps so far (flows.el), a step's labels and who did it (flow-prompt.el),
;; the first role of a hands-to that the crew has (handover.el), running bd
;; (issues.el).  What a caller asks the user is the caller's (x:
;; flow-move.el), and so is whether agents may hand work on at all
;; (`agent-workspace-agents-talk'), which nothing here looks at.
;;
;; Beads is the only record: nothing is kept between two moves.  A move is
;; one bd command, so an issue is never half moved, run as the one who
;; reports the outcome: the issue's history says who did each step, which is
;; who gets it when it's sent back.  It's made only if the issue's revision,
;; status and assignee are those just read.  Not: read again, and tried once
;; more if it's still at the same step with the same assignee (a note was
;; added, say); else someone else moved it, and their change counts.  Labels
;; don't change bd's revision, so its step is compared as it's read, right
;; before.
;;
;; An issue in no flow follows one made in memory from the roles' hands-to
;; and returns-to and the crew as it is then: a step for each role that has
;; labels, named after it, with the outcomes done (its hands-to, or the end)
;; and changes (its returns-to), or, handing to any, one for each other
;; role.  No file is written, and Agent workflow isn't needed.  In a project
;; with flow files, a role with neither key has no outcome: such an issue
;; stays where it is.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-flow-prompt)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--bd-ask "agent-workspace-issues")
(declare-function agent-workspace--bd-issue "agent-workspace-issues")
(declare-function agent-workspace--bd-why "agent-workspace-issues")
(declare-function agent-workspace--flow-again-words "agent-workspace-flows")
(declare-function agent-workspace--flow-done "agent-workspace-flows")
(declare-function agent-workspace--flow-files "agent-workspace-flows")
(declare-function agent-workspace--flow-job "agent-workspace-flows")
(declare-function agent-workspace--flow-labelled "agent-workspace-flows")
(declare-function agent-workspace--flow-of "agent-workspace-flows")
(declare-function agent-workspace--flow-ways "agent-workspace-flows")
(declare-function agent-workspace--issue "agent-workspace-issues")
(declare-function agent-workspace--issue-role "agent-workspace-issues")
(declare-function agent-workspace--role-labels "agent-workspace-handover")
(declare-function agent-workspace-flows "agent-workspace-flows")
(declare-function agent-workspace-hands-to "agent-workspace-handover")
(declare-function agent-workspace-issue-flow "agent-workspace-flows")
(declare-function agent-workspace-roles "agent-workspace-roles")
(defvar agent-workspace-flows-directory)

;; ====== A FLOW IN MEMORY ======

(defun agent-workspace--coordinator-role-job (project role flows)
  "The step of ROLE, (NAME . SPEC) of PROJECT's, in the flow in memory.
As `agent-workspace--flow-job' gives one, with :missing too: its outcomes
that can't be followed, as the crew has none of the roles they name,
\((\"done\" \"tester\" \"reviewer\")).  FLOWS: non-nil if PROJECT has flow
files."
  (pcase-let* ((`(,name . ,spec) role)
               (hands (plist-get spec :hands-to))
               (returns (plist-get spec :returns-to))
               (next (agent-workspace-hands-to project name))
               (back (car (agent-workspace-hands-to project name :returns-to)))
               (outcomes nil)
               (missing nil))
    (cond
     ((member "any" hands)
      (pcase-dolist (`(,other . ,its) (agent-workspace-roles project))
        (when (and (plist-get its :labels) (not (equal other name)))
          (if (member other next)
              (push `(,other goto ,other) outcomes)
            (push (list other other) missing)))))
     (next (push `("done" goto ,(car next)) outcomes))
     (hands (push (cons "done" hands) missing))
     ((or returns (not flows)) (push '("done" . end) outcomes)))
    (cond (back (push `("changes" rerun ,back) outcomes))
          (returns (push (cons "changes" returns) missing)))
    (list name :name name :role name :outcomes (nreverse outcomes) :missing (nreverse missing))))

(defun agent-workspace--coordinator-flow (project)
  "The flow an issue of PROJECT in no flow follows, made from its roles.
A plist as `agent-workspace-flows' gives one, without a :name: a step for
each role that has labels, by the crew as it is now."
  (let ((flows (or (agent-workspace-flows project)
                   (agent-workspace--flow-files (expand-file-name agent-workspace-flows-directory project)))))
    (list :jobs (cl-loop for role in (agent-workspace-roles project)
                         when (plist-get (cdr role) :labels)
                         collect (agent-workspace--coordinator-role-job project role flows)))))

;; ====== WHERE THE ISSUE IS ======

(defun agent-workspace--coordinator-place (project issue events)
  "Where ISSUE of PROJECT is, by its labels and EVENTS: (FLOW JOB STEPS).
FLOW: its flow, or the one in memory; STEPS: those it did.  A user error
if it's closed, or at no step that's known."
  (let ((id (plist-get issue :id))
        (labels (plist-get issue :labels)))
    (when (eq (plist-get issue :status) 'closed)
      (user-error "%s is closed" id))
    (pcase-let* ((`(,flow . ,problem) (agent-workspace--flow-of project labels))
                 (at (progn
                       (when problem
                         (user-error "%s's flow can't be followed: %s" id problem))
                       (agent-workspace-issue-flow project issue)))
                 (done (if events (agent-workspace-issue-flow project issue :events events) at))
                 (steps (agent-workspace--flow-done done)))
      (if flow
          (list flow
                ;; Its labels say, its history only which of its role's steps
                ;; when they don't.
                (or (and (plist-get at :guess) (plist-get done :job))
                    (plist-get at :job)
                    (user-error "%s is at none of its flow's steps: %s" id (plist-get at :off)))
                steps)
        (list (agent-workspace--coordinator-flow project)
              (or (agent-workspace--issue-role project labels)
                  (user-error "%s is in no flow, and none of its labels is a role's" id))
              ;; By roles alone, its steps name no job: here, their role is.
              (mapcar (lambda (step) (append (list :job (plist-get step :role)) step)) steps))))))

;; ====== WHAT ITS OUTCOME SAYS ======

(defun agent-workspace--coordinator-way (id flow job outcome)
  "The way of OUTCOME, of issue ID's step JOB of FLOW.
One of `agent-workspace--flow-ways''; a user error if JOB has no such
outcome, or if the crew has none of the roles it leads to."
  (let* ((ways (agent-workspace--flow-ways flow job))
         (missing (plist-get (agent-workspace--flow-job flow job) :missing))
         (names (mapcar #'car (append ways missing))))
    (cond
     ((assoc outcome ways))
     ((assoc outcome missing)
      (user-error "%s stays with the %ss: %s leads to a role the crew has no agent of (%s)"
                  id job outcome (string-join (cdr (assoc outcome missing)) ", ")))
     (names (user-error "%s has no outcome %s at %s: it has %s" id outcome job (string-join names ", ")))
     (t (user-error "%s has no outcome at %s: it stays there, in no flow, and its role hands nothing on" id job)))))

(defun agent-workspace--coordinator-to (id job way to)
  "The step WAY, an outcome of issue ID's step JOB, leads to.
TO, if it leads to several: which.  A user error without it, or if WAY
doesn't lead there."
  (pcase-let ((`(,outcome ,_ . ,targets) way))
    (cond ((and to (member to targets)) to)
          ((and (null to) (null (cdr targets))) (car targets))
          (t (user-error "%s at %s of %s leads to %s%s" outcome job id (string-join targets ", ")
                         (if to (format ", not to %s" to) ": say which"))))))

(defun agent-workspace--coordinator-note (from to notes)
  "The note a move from step FROM to step TO adds, or nil for none.
NOTES: what was written, or nil.  FROM again: that, which its history counts
the round by, then NOTES."
  (let ((notes (string-trim (or notes "")))
        (again (and (equal from to) (agent-workspace--flow-again-words from))))
    (cond ((string-empty-p notes) again)
          (again (concat again ": " notes))
          (t notes))))

(defun agent-workspace--coordinator-whose (flow to target)
  "Whose FLOW's step TO is, in words, by TARGET (`agent-workspace--flow-target').
\"for the builders\", \"for ken, who did it\", \"a step of yours\"."
  (pcase-let (((map :role :doer) target))
    (cond ((not role)
           (format "the workflow %s, which no agent takes" (plist-get (agent-workspace--flow-job flow to) :workflow)))
          ((equal role "user") "a step of yours")
          ((stringp doer) (format "for %s, who did it" doer))
          (t (format "for the %ss" role)))))

(defun agent-workspace--coordinator-why (flow from way to whose)
  "Why an issue goes from FLOW's step FROM to its step TO, a sentence.
WAY: the outcome followed.  WHOSE: whose TO is, in words."
  (pcase-let ((`(,outcome ,does . ,targets) way)
              (name (plist-get flow :name)))
    (pcase does
      ('end (if name (format "%s at %s ends the flow %s" outcome from name)
              (format "%s closes it: the role %s has no hands-to" outcome from)))
      ('flow (format "%s at %s, of the flow %s, goes on as another issue, at %s" outcome from name
                     (mapconcat (pcase-lambda (`(,other ,job)) (format "%s of the flow %s" job other)) targets ", and ")))
      (_ (concat (format "%s at %s%s leads %s to %s, %s" outcome from
                         (if name (format ", of the flow %s," name) "")
                         (if (eq does 'back) "back" "on") to whose)
                 (cond (name "")
                       ((eq does 'back) (format " (the returns-to of the role %s)" from))
                       (t (format " (the hands-to of the role %s)" from))))))))

(defun agent-workspace--coordinator-relabel (project issue flow from to target label)
  "The labels ISSUE of PROJECT changes from FLOW's step FROM to TO: a plist.
:add and :remove; :pick, TO's role's labels, when it has several and
nothing says which one the issue gets: the first, or LABEL.  TARGET: as
`agent-workspace--flow-target' gives it.  Nothing for a step done again."
  (pcase-let* (((map :role :labels :had :step) target)
               (its (agent-workspace--role-labels project role))
               (has (plist-get issue :labels))
               (yours (equal role "user"))
               (kept (or (seq-intersection its has) had))
               (from-role (plist-get (agent-workspace--flow-job flow from) :role))
               (holds (if (member from-role '(nil "user")) (agent-workspace--issue-role project has) from-role))
               (new (append (cond (kept) (label (list label)) (t labels)) step)))
    (when (and label (not (member label its)))
      (user-error "%s is no label of the %ss: %s" label role (string-join its ", ")))
    (unless (equal from to)
      (list :add (seq-difference new has)
            :remove (seq-difference
                     (seq-intersection
                      has
                      (append
                       ;; At a step of the user's it keeps its role's, which
                       ;; says who had it.
                       (unless yours (agent-workspace--role-labels project holds))
                       ;; One it has though its step needs none goes too.
                       (when (plist-get flow :name)
                         (seq-filter (lambda (label) (string-prefix-p "step:" label)) has))))
                     new)
            :pick (and (not kept) (cdr its) its)))))

(defun agent-workspace--coordinator-keeps-p (project issue by from to target)
  "Non-nil if BY, who has ISSUE of PROJECT in progress, keeps it at step TO.
It's FROM again, or of BY's role too, and not sent back to another agent.
TARGET: as `agent-workspace--flow-target' gives it."
  (pcase-let (((map :role :doer) target))
    (and by
         (equal by (plist-get issue :assignee))
         (eq (plist-get issue :status) 'in_progress)
         (or (equal from to)
             (when-let* ((role)
                         (agent (agent-workspace-agent by project)))
               (and (equal role (agent-workspace-agent-role agent))
                    (or (not (stringp doer)) (equal doer by))))))))

(defun agent-workspace--coordinator-others (project targets)
  "The issues an outcome goes on as, at TARGETS, a (FLOW JOB) each: plists.
:flow, :job and :role; :labels, :status and :link, what that issue of
PROJECT gets, LINK its dependency's type.  A user error if one of the flows
can't be followed."
  (mapcar
   (pcase-lambda (`(,name ,job))
     (when-let* ((problem (cdr (agent-workspace--flow-of project (list (concat "flow:" name))))))
       (user-error "It goes on in the flow %s, which can't be followed: %s" name problem))
     (pcase-let* ((flow (cdr (assoc name (agent-workspace-flows project))))
                  (`(,label . ,step) (agent-workspace--flow-step-labels project flow job)))
       (list :flow name :job job :role (plist-get (agent-workspace--flow-job flow job) :role)
             :labels (delq nil (list (concat "flow:" name) label step))
             :status (agent-workspace--flow-step-status flow job)
             :link "related")))
   targets))

;; ====== A MOVE WORKED OUT ======

(cl-defun agent-workspace-coordinator-work-out (project issue outcome &key notes by to label events)
  "The move ISSUE of PROJECT makes when its step has OUTCOME; none is made.

ISSUE: an issue plist, as `agent-workspace-issue-flow' takes it, with its
:revision.  EVENTS: its history, bd's JSON (bd history ID --events): without
it, who did a step it goes back to isn't known, so it's nobody's there.
NOTES: what the next one needs, or why it's closed.  BY: who reports
OUTCOME, an agent's name, or nil for you.  TO: which step, of an OUTCOME
that leads to several.  LABEL: which label of the next role's, if it has
several and the issue none of them.

A plist:
:outcome, and :does, what it does: on, back, end or flow;
:flow, its flow's name, nil for the one made from the roles' hands-to and
returns-to;
:from and :to, its steps (in that flow, roles), and :role, TO's; :to nil if
it's closed;
:add and :remove, labels; :pick, those to pick LABEL from, if nothing says
which it gets;
:status and :assignee, as bd has them (\"\" for nobody);
:note, added to its notes, or :reason, why it's closed;
:others, for flow, the issues it goes on as: a plist each, :flow, :job,
:role, :labels, :status and :link;
:why, why it goes there, a sentence;
and what it was worked out from: :project, :issue, :by, :notes, :label and
:events.

A user error if OUTCOME isn't one of its step's, naming those, or can't be
followed: its flow can't be, or the crew has none of the roles OUTCOME
leads to."
  (pcase-let* ((id (plist-get issue :id))
               (`(,flow ,from ,steps) (agent-workspace--coordinator-place project issue events))
               (way (agent-workspace--coordinator-way id flow from outcome))
               (does (nth 1 way))
               (move (list :project project :issue issue :by by :notes notes :label label :events events
                           :outcome outcome :does does :flow (plist-get flow :name) :from from)))
    (if (memq does '(end flow))
        (append move
                (list :to nil :role nil :status "closed" :assignee (or (plist-get issue :assignee) "")
                      :reason (let ((notes (string-trim (or notes "")))) (if (string-empty-p notes) outcome notes))
                      :others (and (eq does 'flow) (agent-workspace--coordinator-others project (cddr way)))
                      :why (agent-workspace--coordinator-why flow from way nil nil)))
      (let* ((to (agent-workspace--coordinator-to id from way to))
             (target (agent-workspace--flow-target project flow from to (eq does 'back) steps))
             (doer (plist-get target :doer))
             (keeps (agent-workspace--coordinator-keeps-p project issue by from to target)))
        (append move
                (list :to to :role (plist-get target :role))
                (agent-workspace--coordinator-relabel project issue flow from to target label)
                (list :status (if keeps "in_progress" (agent-workspace--flow-step-status flow to))
                      :assignee (cond (keeps by) ((stringp doer) doer) (t ""))
                      :note (agent-workspace--coordinator-note from to notes)
                      :why (concat (agent-workspace--coordinator-why
                                    flow from way to (agent-workspace--coordinator-whose flow to target))
                                   (cond (keeps (format "; %s keeps it" by))
                                         ((eq doer 'gone) "; the one who did it isn't in the crew")
                                         (t "")))))))))

;; ====== MADE ======

(defun agent-workspace--coordinator-args (move)
  "Bd's arguments that make MOVE, if its issue is still as MOVE has it.
A close is guarded by the revision alone: bd close has no other guard, and
a status or an assignee changed changes the revision.  None from a bd that
says no revision."
  (pcase-let* (((map :issue :add :remove :status :assignee :note :reason) move)
               ((map :id :revision) issue)
               (guard (when revision (list (format "--if-revision=%s" revision)))))
    (if (equal status "closed")
        (append (list "close" id) guard (list (concat "--reason=" reason)))
      (append (list "update" id
                    (format "--if-status=%s" (plist-get issue :status))
                    (format "--if-assignee=%s" (or (plist-get issue :assignee) "")))
              guard
              (agent-workspace--flow-relabel-args remove add)
              ;; Always there: bd wants a field changed to check its guards.
              (list (concat "--status=" status) (concat "--assignee=" assignee))
              (when note (list (concat "--append-notes=" note)))))))

(defun agent-workspace--coordinator-failed (result)
  "Why bd's RESULT, (STATUS . OUTPUT) or nil, isn't an answer, in words."
  (pcase result
    ('nil "no bd, or no Beads in this project")
    (`(timeout . ,_) "bd didn't answer in time")
    (`(0 . ,_) "bd's answer couldn't be read")
    (`(,_ . ,output) (agent-workspace--bd-why output))))

(defun agent-workspace--coordinator-read (move ask callback)
  "The issue of MOVE read from bd again, then CALLBACK with ISSUE and EVENTS.
Its history too, if MOVE was worked out with it and the issue's revision
isn't MOVE's.  bd failing: CALLBACK with nil and why.  ASK: as
`agent-workspace-coordinator-make' takes it."
  (pcase-let (((map :project :issue :by :events) move))
    (funcall
     ask project by (list "show" (plist-get issue :id) "--json")
     (lambda (shown)
       (let* ((read (agent-workspace--bd-issue shown))
              (now (and read (agent-workspace--issue read)))
              (revision (plist-get now :revision)))
         (cond
          ((null now) (funcall callback nil (agent-workspace--coordinator-failed shown)))
          ((or (null events) (and revision (equal revision (plist-get issue :revision))))
           (funcall callback now events))
          (t
           (funcall
            ask project by (list "history" (plist-get issue :id) "--events" "--json")
            (lambda (result)
              (let ((history (agent-workspace--flow-bd-read result)))
                (if (consp history)
                    (funcall callback now history)
                  (funcall callback nil (agent-workspace--coordinator-failed result)))))))))))))

(defun agent-workspace--coordinator-again (move issue events)
  "MOVE worked out again for its issue as it's now, ISSUE, with EVENTS.
A string, what changed, if it's no longer MOVE's to make: closed, another's,
or at another step."
  (let ((id (plist-get issue :id))
        (assignee (or (plist-get issue :assignee) "")))
    (condition-case err
        (cond
         ((not (equal assignee (or (plist-get (plist-get move :issue) :assignee) "")))
          (if (string-empty-p assignee) (format "%s is nobody's now" id) (format "%s is %s's now" id assignee)))
         ((pcase-let ((`(,_ ,at . ,_) (agent-workspace--coordinator-place (plist-get move :project) issue events)))
            (unless (equal at (plist-get move :from))
              (format "%s is at %s now" id at))))
         (t (agent-workspace-coordinator-work-out
             (plist-get move :project) issue (plist-get move :outcome) :notes (plist-get move :notes)
             :by (plist-get move :by) :to (plist-get move :to) :label (plist-get move :label) :events events)))
      ;; It was worked out before: its issue, its flow or the crew changed.
      (user-error (error-message-string err)))))

(defun agent-workspace-coordinator-make (move callback &optional ask)
  "Make MOVE, worked out by `agent-workspace-coordinator-work-out', in bd.

As the one who reports it (its :by), in one command, in the background.
The issue is read again right before, and MOVE worked out again for what it
is then.  bd refusing it, as the issue changed in between: once more.
CALLBACK is called with a plist:
:state, moved; changed, someone else moved the issue meanwhile (it's closed,
another's, or at another step), nothing changed; failed, nothing changed;
or unknown, bd stopped as it took too long, the move maybe made;
:move, the one made, or MOVE; :why, what went wrong, in words, nil once
moved.

ASK runs bd, called as `agent-workspace--bd-ask', the default, is.  A user
error, nothing asked, if MOVE leads to another flow: its issues aren't
filed here."
  (when (eq (plist-get move :does) 'flow)
    (user-error "%s: %s, which isn't filed here" (plist-get (plist-get move :issue) :id) (plist-get move :why)))
  (let ((ask (or ask #'agent-workspace--bd-ask))
        (tries 2))
    (cl-labels
        ((end (state made why) (funcall callback (list :state state :move made :why why)))
         (try () (agent-workspace--coordinator-read move ask #'read))
         (read (issue events)
           (let ((now (and issue (agent-workspace--coordinator-again move issue events))))
             (cond ((null issue) (end 'failed move events))
                   ((stringp now) (end 'changed move now))
                   (t (run now)))))
         (run (now)
           (funcall ask (plist-get now :project) (plist-get now :by) (agent-workspace--coordinator-args now)
                    (lambda (result)
                      (pcase result
                        (`(0 . ,_) (end 'moved now nil))
                        (`(13 . ,_)
                         (if (> (cl-decf tries) 0)
                             (try)
                           (end 'changed move (format "%s changed again as it was moved" (plist-get (plist-get move :issue) :id)))))
                        (`(timeout . ,_) (end 'unknown now (agent-workspace--coordinator-failed result)))
                        (_ (end 'failed move (agent-workspace--coordinator-failed result))))))))
      (try))))

(provide 'agent-workspace-coordinator)

;;; agent-workspace-coordinator.el ends here
