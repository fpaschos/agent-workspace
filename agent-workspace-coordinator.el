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
;; from the outcome its step had.  It decides three things here: where the
;; outcome leads, with the labels, the status, the assignee and the note
;; that come with it (`agent-workspace-coordinator-work-out', which changes
;; nothing); when the issue isn't as it was read, whether the move
;; still holds (`agent-workspace-coordinator-make', which makes it); and which
;; ready issue goes to which free agent, with why for each that goes to none
;; (`agent-workspace-coordinator-match', which changes nothing:
;; coordinator-dispatch.el gives them), or why each ready one goes to none now
;; (`agent-workspace-coordinator-waiting': the flow's pane shows it).
;;
;; Two parts of it are files of their own: its queue, what waits for each role
;; and who is free for it (coordinator-queue.el), and the agents that join and
;; leave the crew (coordinator-agents.el).  How many agents a role has is never
;; decided in any of them: that's scaling's, which in turn reads that queue,
;; calls those functions, and never touches an issue.
;;
;; How each thing is done is other files': reading the flows and an issue's
;; steps so far (flows.el), a step's labels (flow-prompt.el),
;; the first role of a hands-to that the crew has (handover.el), running bd
;; (issues.el).  What a caller asks the user is the caller's (x:
;; flow-move.el), and so is whether agents may hand work on at all
;; (`agent-workspace-agents-talk'), which nothing here looks at.
;;
;; Beads is the only record: nothing is kept between two moves.  A move is
;; one bd command, so an issue is never half moved, run as the one who
;; reports the outcome: the issue's history says who did each step.  Handed on
;; or sent back, it's nobody's: any free agent of the next step's role takes
;; it, on its branch.  Only one who has it in progress and whose own role the
;; next step is keeps it.  It's made only if the issue's revision,
;; status and assignee are those just read.  Not: read again, and tried once
;; more if it's still at the same step with the same assignee (a note was
;; added, say); else someone else moved it, and their change counts.  Labels
;; don't change bd's revision, so its step is compared as it's read, right
;; before.
;;
;; An outcome that leads to another flow goes on as the issues filed for it,
;; by their ids.  Each gets its link to this one, then its labels and its
;; status, in one guarded command, those that others need first; this one is
;; closed last.  Stopped halfway, the same move made again goes on from there:
;; an issue linked and in its flow already is left alone.
;;
;; hand-back is an outcome of every step: the issue is open again, nobody's,
;; at the step it was at, for an agent that can't go on.
;;
;; Six changes come of no outcome (CHANGED BY WHAT BECOMES OF ITS AGENT OR
;; ITS BRANCH below): an issue claimed for an agent, by the coordinator or as
;; you give it; one given back, as its agent can't have it now; an agent's
;; issues made its new name's; a merged branch's issue closed; one
;; claimed for the coordinator itself, at a step that code does
;; (coordinator-steps.el); one that waits for an agent that left the crew made
;; nobody's.  Each is the same guarded command.  What's said of them, and
;; whether one bd failed is tried again, is their callers' (issues.el,
;; worktree.el).
;;
;; A label of another repository, which an agent adds to the issue it holds
;; (request-take.el), is no move, but it's added here too, with a move's guard
;; (`agent-workspace-coordinator-label').
;;
;; A move made is said (`agent-workspace-coordinator-say') in the crew's room
;; and in its log, with why, by whoever had it made (request-finish.el, x).
;;
;; An issue in no flow follows one made in memory from the roles' hands-to
;; and returns-to and the crew as it is then: a step for each role that has
;; labels, named after it, with the outcomes done (its hands-to, or the end)
;; and changes (its returns-to), or, handing to any, one for each other
;; role, one for each step an issue may start at in a flow (FLOW/STEP: the
;; issue is put in that flow, there), and duplicate (closed, linked to the one
;; that stays open).  No file is written, and Agent workflow isn't needed.  In
;; a project with flow files, a role with neither key has no outcome: such an
;; issue stays where it is.  Its step is its agent's role, while one holds it (you
;; may give an agent any issue), else its label's.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-flow-prompt)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--look-until "agent-workspace-holds")
(declare-function agent-workspace-on-hold-p "agent-workspace-holds")
(declare-function agent-workspace--hold-shown "agent-workspace-holds")
(declare-function agent-workspace--at-rest-p "agent-workspace-free")
(declare-function agent-workspace--bd-ask "agent-workspace-issues")
(declare-function agent-workspace--bd-issue "agent-workspace-issues")
(declare-function agent-workspace--bd-now "agent-workspace-issues")
(declare-function agent-workspace--bd-why "agent-workspace-issues")
(declare-function agent-workspace--bd-give-back "agent-workspace-issues")
(declare-function agent-workspace--dispatch-free-p "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--dispatch-look-get "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--dispatch-soon "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--give-back-end "agent-workspace-issues")
(declare-function agent-workspace--holds-p "agent-workspace-issues")
(declare-function agent-workspace--flow-again-words "agent-workspace-flows")
(declare-function agent-workspace--flow-done "agent-workspace-flows")
(declare-function agent-workspace--flow-files "agent-workspace-flows")
(declare-function agent-workspace--flow-job "agent-workspace-flows")
(declare-function agent-workspace--flow-labelled "agent-workspace-flows")
(declare-function agent-workspace--flow-of "agent-workspace-flows")
(declare-function agent-workspace--flow-own-told "agent-workspace-flows")
(declare-function agent-workspace--flow-place "agent-workspace-flows")
(declare-function agent-workspace--flow-reached "agent-workspace-flows")
(declare-function agent-workspace--flow-starts "agent-workspace-flows")
(declare-function agent-workspace--flow-ways "agent-workspace-flows")
(declare-function agent-workspace--issue "agent-workspace-issues")
(declare-function agent-workspace--issue-left-id "agent-workspace-worktree-repositories")
(declare-function agent-workspace--issue-role "agent-workspace-issues")
(declare-function agent-workspace--log-open "agent-workspace-log")
(declare-function agent-workspace--log-write "agent-workspace-log")
(declare-function agent-workspace--questions-moved "agent-workspace-coordinator-questions")
(declare-function agent-workspace--role-labels "agent-workspace-handover")
(declare-function agent-workspace--steps-soon "agent-workspace-coordinator-steps")
(declare-function agent-workspace-coordinator-leaving-p "agent-workspace-coordinator-agents")
(declare-function agent-workspace-flows "agent-workspace-flows")
(declare-function agent-workspace-hands-to "agent-workspace-handover")
(declare-function agent-workspace-issue-flow "agent-workspace-flows")
(declare-function agent-workspace-issues-data "agent-workspace-issues")
(declare-function agent-workspace-once-p "agent-workspace-once")
(declare-function agent-workspace-paused-p "agent-workspace-pause")
(declare-function agent-workspace-roles "agent-workspace-roles")
(declare-function agent-workspace-room-moved "agent-workspace-room")
(declare-function agent-workspace-room-post "agent-workspace-room")
(declare-function agent-workspace--pool "agent-workspace-coordinator-pool")
(declare-function agent-workspace--pool-full "agent-workspace-coordinator-pool")
(declare-function agent-workspace--pool-with "agent-workspace-coordinator-pool")
(declare-function agent-workspace--worker-role-for "agent-workspace-workers")
(declare-function agent-workspace--worker-roles "agent-workspace-workers")
(defvar agent-workspace-flows-directory)
;; issues.el's; roles.el's; coordinator-queue.el's.
(defvar agent-workspace-claim-timeout)
(defvar agent-workspace--roles-checked)
(defvar agent-workspace--queue-rested)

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
            (push (list other other) missing))))
      (let ((project-flows (agent-workspace-flows project)))
        (pcase-dolist (`(,flow . ,its) project-flows)
          (dolist (step (agent-workspace--flow-starts its project-flows))
            (push `(,(format "%s/%s" flow step) into ,flow ,step) outcomes))))
      (push '("duplicate" . duplicate) outcomes))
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

(defconst agent-workspace-coordinator-hand-back "hand-back"
  "The outcome every step has: its agent can't go on with the issue.")

(defun agent-workspace--coordinator-holder-role (project issue by)
  "The role of BY, the agent of PROJECT's crew that holds ISSUE, or nil.
nil too if that role has no labels: no issue is at a step of it."
  (when-let* ((by)
              ((equal by (plist-get issue :assignee)))
              (agent (agent-workspace-agent by project))
              (role (agent-workspace--role-name-on agent (plist-get issue :id)))
              ((agent-workspace--role-labels project role)))
    role))

(defun agent-workspace--coordinator-place (project issue events &optional by)
  "Where ISSUE of PROJECT is, by its labels and EVENTS: (FLOW JOB STEPS).
FLOW: its flow, or the one in memory; STEPS: those it did.  In no flow, it's
at the step of BY's role, if BY holds it (BY nil: whoever has it in
progress).  A user error if it's closed, or at no step that's known."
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
              (or (agent-workspace--coordinator-holder-role
                   project issue (or by (and (eq (plist-get issue :status) 'in_progress) (plist-get issue :assignee))))
                  (agent-workspace--issue-role project labels)
                  (user-error "%s is in no flow, and none of its labels is a role's" id))
              ;; By roles alone, its steps name no job: here, their role is.
              (mapcar (lambda (step) (append (list :job (plist-get step :role)) step)) steps))))))

(defun agent-workspace--coordinator-hand-back-place (project issue events)
  "Where ISSUE of PROJECT is handed back to, by its labels and EVENTS.
As `agent-workspace--coordinator-place', but nil at no step that's known:
an agent that can't go on may hand that one back too."
  (condition-case err
      (agent-workspace--coordinator-place project issue events)
    (user-error (when (eq (plist-get issue :status) 'closed)
                  (signal (car err) (cdr err))))))

(defun agent-workspace--coordinator-hand-back-p (project issue outcome)
  "Non-nil if OUTCOME hands ISSUE of PROJECT back to its step's queue.
Not one of that name its flow's step has itself."
  (and (equal outcome agent-workspace-coordinator-hand-back)
       (pcase-let ((`(,flow ,job . ,_) (agent-workspace--coordinator-hand-back-place project issue nil)))
         (not (and flow (assoc outcome (agent-workspace--flow-ways flow job)))))))

(defun agent-workspace--coordinator-at (move issue events)
  "Where ISSUE, as it's now with EVENTS, is for MOVE's outcome: a step."
  (let ((project (plist-get move :project)))
    (nth 1 (if (eq (plist-get move :does) 'hand-back)
               (agent-workspace--coordinator-hand-back-place project issue events)
             (agent-workspace--coordinator-place project issue events (plist-get move :by))))))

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
NOTES: what was written, or nil.  FROM again, if it's known: that, which
its history counts the round by, then NOTES."
  (let ((notes (string-trim (or notes "")))
        (again (and from (equal from to) (agent-workspace--flow-again-words from))))
    (cond ((string-empty-p notes) again)
          (again (concat again ": " notes))
          (t notes))))

(defun agent-workspace--coordinator-whose (flow to)
  "Whose FLOW's step TO is, in words.
\"for the builders\", \"a step of yours\", \"the merge, which the coordinator
does\"."
  (let ((role (plist-get (agent-workspace--flow-job flow to) :role)))
    (cond ((not role)
           (pcase-let ((`(,what . ,why) (agent-workspace--flow-own-told (agent-workspace--flow-job flow to))))
             (format "%s, %s" what why)))
          ((equal role "user") "a step of yours")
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
               (labelled (agent-workspace--issue-role project has))
               ;; In no flow, the agent that had it may be of another role
               ;; than its label's: neither's stays.
               (held (cond ((member from-role '(nil "user")) (list labelled))
                           ((plist-get flow :name) (list from-role))
                           (t (list from-role labelled))))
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
                       (unless yours
                         (seq-mapcat (lambda (role) (agent-workspace--role-labels project role)) held))
                       ;; One it has though its step needs none goes too.
                       (when (plist-get flow :name)
                         (seq-filter (lambda (label) (string-prefix-p "step:" label)) has))))
                     new)
            :pick (and (not kept) (cdr its) its)))))

(defun agent-workspace--coordinator-keeps-p (project issue by from to role)
  "Non-nil if BY, who has ISSUE of PROJECT in progress, keeps it at step TO.
It's FROM again, or ROLE, TO's, is BY's too."
  (and by
       (equal by (plist-get issue :assignee))
       (eq (plist-get issue :status) 'in_progress)
       (or (equal from to)
           (when-let* ((role)
                       (agent (agent-workspace-agent by project)))
             (equal role (agent-workspace--role-name-on agent (plist-get issue :id)))))))

(defun agent-workspace--coordinator-pairs (id outcome targets filed)
  "TARGETS, a (FLOW JOB) each, with the issues FILED for them: (ID FLOW JOB)s.
One target: every one of FILED goes there.  Several: one each, in TARGETS'
order.  None FILED: each target with a nil ID.  A user error if FILED
doesn't fit OUTCOME of issue ID."
  (let ((filed (seq-uniq filed)))
    (cond
     ((null filed) (mapcar (lambda (target) (cons nil target)) targets))
     ((member id filed) (user-error "%s can't go on as itself: name the issue filed for %s" id outcome))
     ((null (cdr targets)) (mapcar (lambda (other) (cons other (car targets))) filed))
     ((= (length filed) (length targets)) (cl-mapcar #'cons filed targets))
     (t (user-error "%s goes on as %d issues, not %d: name them in this order, %s" outcome (length targets) (length filed)
                    (mapconcat (pcase-lambda (`(,name ,job)) (format "one at %s of the flow %s" job name))
                               targets ", "))))))

(defun agent-workspace--coordinator-others (project pairs)
  "The issues an outcome goes on as, by PAIRS, an (ID FLOW JOB) each: plists.
:id, the issue filed, nil if it's not known; :flow, :job and :role; :labels,
:status and :link, what that issue of PROJECT gets, LINK its dependency's
type.  A user error if one of the flows can't be followed."
  (mapcar
   (pcase-lambda (`(,id ,name ,job))
     (when-let* ((problem (cdr (agent-workspace--flow-of project (list (concat "flow:" name))))))
       (user-error "It goes on in the flow %s, which can't be followed: %s" name problem))
     (pcase-let* ((flow (cdr (assoc name (agent-workspace-flows project))))
                  (`(,label . ,step) (agent-workspace--flow-step-labels project flow job)))
       (append
        (and id (list :id id))
        (list :flow name :job job :role (plist-get (agent-workspace--flow-job flow job) :role)
              :labels (delq nil (list (concat "flow:" name) label step))
              :status (agent-workspace--flow-step-status flow job)
              :link "related"))))
   pairs))

(defun agent-workspace--coordinator-why-filed (flow from outcome others)
  "Why an issue closes as OUTCOME of FLOW's step FROM, going on as OTHERS."
  (format "%s at %s, of the flow %s, goes on as %s" outcome from (plist-get flow :name)
          (mapconcat (pcase-lambda ((map :id :flow :job)) (format "%s, at %s of the flow %s" id job flow))
                     others ", and ")))

(defun agent-workspace--coordinator-handed-back (project issue events notes)
  "ISSUE of PROJECT handed back to its step's queue: the end of its move.
EVENTS: its history.  NOTES: why, or nil."
  (pcase-let* ((`(,flow ,at . ,_) (agent-workspace--coordinator-hand-back-place project issue events))
               (role (plist-get (agent-workspace--flow-job flow at) :role))
               (name (plist-get flow :name)))
    (list :flow name :from at :to at :role role :status "open" :assignee ""
          :note (agent-workspace--coordinator-note nil at notes)
          :why (if at
                   (format "%s at %s%s: it waits there again, %s" agent-workspace-coordinator-hand-back at
                           (if name (format ", of the flow %s" name) "")
                           (agent-workspace--coordinator-whose flow at))
                 (format "%s: it's at no step that's known, so it waits for you to give it"
                         agent-workspace-coordinator-hand-back)))))

(defun agent-workspace--coordinator-into (move way to)
  "How MOVE puts its issue, in no flow, in one: the end of its move.
WAY: its outcome's, into, with the flow and the step.  TO: that step, or nil."
  (pcase-let* (((map :project :issue :by :notes :from) move)
               (`(,outcome ,_ ,name ,job) way)
               (to (agent-workspace--coordinator-to (plist-get issue :id) from (list outcome 'into job) to))
               (other (car (agent-workspace--coordinator-others project (list (list nil name to)))))
               ((map :role :status) other)
               ((map :add :remove) (agent-workspace--coordinator-other-move project other issue))
               (keeps (agent-workspace--coordinator-keeps-p project issue by nil to role)))
    (list :to to :role role :add add :remove remove
          :status (if keeps "in_progress" status) :assignee (if keeps by "")
          :note (agent-workspace--coordinator-note nil to notes)
          :why (format "%s at %s puts it in the flow %s, at %s, %s%s" outcome from name to
                       (agent-workspace--coordinator-whose (cdr (assoc name (agent-workspace-flows project))) to)
                       (if keeps (format "; %s keeps it" by) "")))))

(defun agent-workspace--coordinator-duplicate (move)
  "How MOVE closes its issue, a duplicate of the one it names: its end."
  (pcase-let* (((map :issue :notes :filed :from :outcome) move)
               (id (plist-get issue :id))
               (notes (string-trim (or notes "")))
               (`(,of . ,more) (seq-uniq filed)))
    (when (or (not of) more (equal of id))
      (user-error "%s is a duplicate of which other issue? Name the one that stays open, once: --filed ID" id))
    (list :to nil :role nil :status "closed" :assignee (or (plist-get issue :assignee) "") :of of
          :reason (concat "Duplicate of " of (if (string-empty-p notes) "" (concat ": " notes)))
          :why (format "%s at %s closes it: %s, the same, stays open" outcome from of))))

;; ====== A MOVE WORKED OUT ======

(cl-defun agent-workspace-coordinator-work-out (project issue outcome &key notes by to label events filed)
  "The move ISSUE of PROJECT makes when its step has OUTCOME; none is made.

ISSUE: an issue plist, as `agent-workspace-issue-flow' takes it, with its
:revision.  EVENTS: its history, bd's JSON (bd history ID --events): without
it, which of its role's labels it had at a step it goes back to isn't known:
it gets the first.
NOTES: what the next one needs, or why it's closed.  BY: who reports
OUTCOME, an agent's name, or nil for you.  TO: which step, of an OUTCOME
that leads to several.  LABEL: which label of the next role's, if it has
several and the issue none of them.  FILED: the ids of the issues filed for
an OUTCOME that leads to another flow; to several, one each, in their order;
or, for duplicate, the one that stays open.

A plist:
:outcome, and :does, what it does: on, back, end, flow, into (put in a
flow), duplicate or hand-back (an OUTCOME every step has,
`agent-workspace-coordinator-hand-back');
:flow, its flow's name, nil for the one made from the roles' hands-to and
returns-to; into: the one it's put in, :from a role still;
:from and :to, its steps (in that flow, roles), and :role, TO's; :to nil if
it's closed;
:add and :remove, labels; :pick, those to pick LABEL from, if nothing says
which it gets;
:status and :assignee, as bd has them (\"\" for nobody);
:note, added to its notes, or :reason, why it's closed;
:others, for flow, the issues it goes on as: a plist each, :id (if FILED),
:flow, :job, :role, :labels, :status and :link;
:of, for duplicate, the issue that stays open;
:why, why it goes there, a sentence;
and what it was worked out from: :project, :issue, :by, :notes, :label,
:filed and :events.

A user error if OUTCOME isn't one of its step's, naming those, or can't be
followed: its flow can't be, or the crew has none of the roles OUTCOME
leads to."
  (let ((move (list :project project :issue issue :by by :notes notes :label label :filed filed :events events
                    :outcome outcome)))
    (if (agent-workspace--coordinator-hand-back-p project issue outcome)
        (append move (list :does 'hand-back)
                (agent-workspace--coordinator-handed-back project issue events notes))
      (agent-workspace--coordinator-followed move to))))

(defun agent-workspace--coordinator-followed (move to)
  "MOVE, what it's worked out from, with where its outcome leads.
TO: as `agent-workspace-coordinator-work-out' takes it."
  (pcase-let* (((map :project :issue :by :notes :label :filed :events :outcome) move)
               (id (plist-get issue :id))
               (`(,flow ,from ,steps) (agent-workspace--coordinator-place project issue events by))
               (way (agent-workspace--coordinator-way id flow from outcome))
               (does (nth 1 way))
               (move (append move (list :does does :flow (if (eq does 'into) (nth 2 way) (plist-get flow :name))
                                        :from from))))
    (when (and filed (not (memq does '(flow duplicate))))
      (user-error "%s at %s leads to no other flow: no issue is filed for it" outcome from))
    (pcase does
      ('into (append move (agent-workspace--coordinator-into move way to)))
      ('duplicate (append move (agent-workspace--coordinator-duplicate move)))
      ((or 'end 'flow)
       (let ((others (and (eq does 'flow)
                          (agent-workspace--coordinator-others
                           project (agent-workspace--coordinator-pairs id outcome (cddr way) filed)))))
         (append move
                 (list :to nil :role nil :status "closed" :assignee (or (plist-get issue :assignee) "")
                       :reason (let ((notes (string-trim (or notes "")))) (if (string-empty-p notes) outcome notes))
                       :others others
                       :why (if filed (agent-workspace--coordinator-why-filed flow from outcome others)
                              (agent-workspace--coordinator-why flow from way nil nil))))))
      (_
       (let* ((to (agent-workspace--coordinator-to id from way to))
              (target (agent-workspace--flow-target project flow from to (eq does 'back) steps))
              (keeps (agent-workspace--coordinator-keeps-p project issue by from to (plist-get target :role))))
         (append move
                 (list :to to :role (plist-get target :role))
                 (agent-workspace--coordinator-relabel project issue flow from to target label)
                 (list :status (if keeps "in_progress" (agent-workspace--flow-step-status flow to))
                       :assignee (if keeps by "")
                       :note (agent-workspace--coordinator-note from to notes)
                       :why (concat (agent-workspace--coordinator-why
                                     flow from way to (agent-workspace--coordinator-whose flow to))
                                    (if keeps (format "; %s keeps it" by) "")))))))))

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
         ((let ((at (agent-workspace--coordinator-at move issue events)))
            (unless (equal at (plist-get move :from))
              (format "%s is at %s now" id at))))
         (t (agent-workspace-coordinator-work-out
             (plist-get move :project) issue (plist-get move :outcome) :notes (plist-get move :notes)
             :by (plist-get move :by) :to (plist-get move :to) :label (plist-get move :label) :filed (plist-get move :filed)
             :events events)))
      ;; It was worked out before: its issue, its flow or the crew changed.
      (user-error (error-message-string err)))))

;; ====== THE ISSUES IT GOES ON AS ======

(defun agent-workspace--coordinator-linked-p (one other)
  "Non-nil if ONE and OTHER, bd show's alists, are linked, either way.
By any dependency: bd refuses another between a parent and its child."
  (cl-flet ((names (issue id) (seq-some (lambda (dep) (equal (alist-get 'id dep) id)) (alist-get 'dependencies issue))))
    (or (names one (alist-get 'id other)) (names other (alist-get 'id one)))))

(defun agent-workspace--coordinator-settled-p (project other issue)
  "Non-nil if ISSUE, filed for OTHER, is in its flow already, there or past it.
OTHER: one of a move's :others.  Its builder may have it since, or have
handed it on: PROJECT's crew works on it, and it isn't taken back."
  (pcase-let* (((map :flow :job) other)
               (labels (plist-get issue :labels))
               (spec (cdr (assoc flow (agent-workspace-flows project)))))
    (and (member (concat "flow:" flow) labels)
         (or (eq (plist-get issue :status) 'closed)
             (when-let* ((at (plist-get (agent-workspace--flow-place project spec labels) :job)))
               (or (equal at job)
                   (member at (agent-workspace--flow-reached spec job '(on back)))))))))

(defun agent-workspace--coordinator-unfit (project other issue by)
  "Why ISSUE of PROJECT can't be OTHER, one of a move's :others, or nil.
BY: who makes the move: ISSUE may be theirs, not another's."
  (unless (agent-workspace--coordinator-settled-p project other issue)
    (let ((id (plist-get issue :id))
          (holder (or (plist-get issue :assignee) ""))
          (flow (car (remove (plist-get other :flow) (agent-workspace--flow-labelled (plist-get issue :labels) "flow")))))
      (cond ((eq (plist-get issue :status) 'closed) (format "%s is closed" id))
            (flow (format "%s is in the flow %s already" id flow))
            ((not (member holder (list "" by))) (format "%s is %s's" id holder))))))

(defun agent-workspace--coordinator-other-move (project other issue)
  "The move that puts ISSUE of PROJECT where OTHER, one of :others, says.
As `agent-workspace--coordinator-args' takes it.  A label of its role's
that ISSUE has stays; another role's goes, and another step's."
  (let* ((has (plist-get issue :labels))
         (its (agent-workspace--role-labels project (plist-get other :role)))
         (kept (seq-intersection its has))
         (new (append (if kept (seq-difference (plist-get other :labels) its) (plist-get other :labels)) kept))
         (roles (seq-mapcat (lambda (role) (plist-get (cdr role) :labels)) (agent-workspace-roles project))))
    (list :issue issue :status (plist-get other :status) :assignee ""
          :add (seq-difference new has)
          :remove (seq-filter (lambda (label)
                                (and (not (member label new))
                                     (or (member label roles) (string-prefix-p "step:" label))))
                              has))))

(defun agent-workspace--coordinator-in-order (shown)
  "SHOWN, bd's alists of the issues filed, those that others need first."
  (let ((left shown) (ids (mapcar (lambda (issue) (alist-get 'id issue)) shown)) (ordered nil))
    (while left
      (let ((next (or (seq-find (lambda (issue)
                                  (not (seq-some (lambda (dep)
                                                   (and (equal (alist-get 'dependency_type dep) "blocks")
                                                        (member (alist-get 'id dep) ids)))
                                                 (alist-get 'dependencies issue))))
                                left)
                      (car left))))
        (push next ordered)
        (setq left (remq next left)
              ids (remove (alist-get 'id next) ids))))
    (nreverse ordered)))

(defun agent-workspace--coordinator-show (move ask ids callback)
  "The issues IDS of MOVE's project read from bd, one after the other.
Then CALLBACK with their alists, or with nil and why.  ASK: as
`agent-workspace-coordinator-make' takes it."
  (let ((shown nil))
    (cl-labels
        ((next (ids)
           (if (null ids)
               (funcall callback (nreverse shown))
             (funcall ask (plist-get move :project) (plist-get move :by) (list "show" (car ids) "--json")
                      (lambda (result)
                        (if-let* ((issue (agent-workspace--bd-issue result)))
                            (progn (push issue shown) (next (cdr ids)))
                          (funcall callback nil (format "%s: %s" (car ids) (agent-workspace--coordinator-failed result)))))))))
      (next ids))))

(defun agent-workspace--coordinator-file (move ask callback)
  "Put the issues MOVE goes on as, its :others, in their flows.
Each is linked to MOVE's issue, then gets its labels and its status, in one
command guarded by what was just read.  All are read before the first is
changed.  Then CALLBACK with nil, or with why not and whether some were
changed.  ASK: as `agent-workspace-coordinator-make' takes it."
  (pcase-let* (((map :project :by :others) move)
               (id (plist-get (plist-get move :issue) :id))
               (changed nil))
    (cl-labels
        ((other-of (shown) (seq-find (lambda (other) (equal (plist-get other :id) (alist-get 'id shown))) others))
         (unfit (shown) (agent-workspace--coordinator-unfit project (other-of shown) (agent-workspace--issue shown) by))
         (stop (why) (funcall callback why changed))
         (write (args shown then)
           (funcall ask project by args
                    (lambda (result)
                      (pcase result
                        (`(0 . ,_) (setq changed t) (funcall then))
                        (_ (when (eq (car-safe result) 'timeout) (setq changed t))
                           (funcall then (cons (car-safe result)
                                               (format "%s: %s" (alist-get 'id shown)
                                                       (agent-workspace--coordinator-failed result)))))))))
         (each (original left)
           (cond ((null left) (funcall callback nil changed))
                 ((agent-workspace--coordinator-linked-p original (car left)) (label original left 2))
                 (t (write (list "dep" "add" (alist-get 'id (car left)) id "--type" (plist-get (other-of (car left)) :link))
                           (car left)
                           (lambda (&optional failed)
                             (if failed (stop (cdr failed)) (label original left 2)))))))
         (label (original left tries)
           (let* ((shown (car left)) (issue (agent-workspace--issue shown)) (other (other-of shown)))
             (if (agent-workspace--coordinator-settled-p project other issue)
                 (each original (cdr left))
               (write (agent-workspace--coordinator-args (agent-workspace--coordinator-other-move project other issue))
                      shown
                      (lambda (&optional failed)
                        (cond ((not failed) (each original (cdr left)))
                              ((and (eql (car failed) 13) (> tries 1)) (again original left (1- tries)))
                              (t (stop (cdr failed)))))))))
         (again (original left tries)
           (agent-workspace--coordinator-show
            move ask (list (alist-get 'id (car left)))
            (lambda (shown &optional why)
              (let ((why (or why (unfit (car shown)))))
                (if why (stop why) (label original (cons (car shown) (cdr left)) tries)))))))
      (agent-workspace--coordinator-show
       move ask (cons id (mapcar (lambda (other) (plist-get other :id)) others))
       (lambda (shown &optional why)
         (let ((why (or why (seq-some #'unfit (cdr shown)))))
           (if why (stop why)
             (each (car shown) (agent-workspace--coordinator-in-order (cdr shown))))))))))

(defun agent-workspace--coordinator-mark (move ask callback)
  "Link MOVE's issue to the one it's a duplicate of, its :of, still open.
Then CALLBACK with nil, or with why not, and whether it was changed.  One
linked already, however, stays so: bd has one link between two issues.
ASK: as `agent-workspace-coordinator-make' takes it."
  (pcase-let* (((map :project :by :of) move)
               (id (plist-get (plist-get move :issue) :id)))
    (agent-workspace--coordinator-show
     move ask (list id of)
     (lambda (shown &optional why)
       (cond
        (why (funcall callback why nil))
        ((equal (alist-get 'status (cadr shown)) "closed")
         (funcall callback (format "%s is closed: name the one that stays open" of) nil))
        ((agent-workspace--coordinator-linked-p (car shown) (cadr shown)) (funcall callback nil nil))
        (t (funcall ask project by (list "dep" "add" id of "--type" "duplicates")
                    (lambda (result)
                      (if (eql (car-safe result) 0)
                          (funcall callback nil t)
                        (funcall callback (format "%s: %s" of (agent-workspace--coordinator-failed result))
                                 (eq (car-safe result) 'timeout)))))))))))

;; ====== THE MOVE ======

(defun agent-workspace-coordinator-make (move callback &optional ask)
  "Make MOVE, worked out by `agent-workspace-coordinator-work-out', in bd.

As the one who reports it (its :by), in one command, in the background.
The issue is read again right before, and MOVE worked out again for what it
is then.  bd refusing it, as the issue changed in between: once more.
CALLBACK is called with a plist:
:state, moved; changed, someone else moved the issue meanwhile (it's closed,
another's, or at another step), nothing changed; failed, nothing changed;
halfway, some of the issues it goes on as were changed, or it was linked to
the one it's a duplicate of, but it isn't closed: the same move made again
goes on from there; or unknown, bd stopped as it took too long, the move
maybe made;
:move, the one made, or MOVE; :why, what went wrong, in words, nil once
moved.

MOVE leading to another flow: the issues filed for it are put there first
\(`agent-workspace--coordinator-file').  A user error, nothing asked, if it
was worked out without them.

ASK runs bd, called as `agent-workspace--bd-ask', the default, is."
  (when (and (eq (plist-get move :does) 'flow) (not (plist-get move :filed)))
    (user-error "%s: %s: file it first" (plist-get (plist-get move :issue) :id) (plist-get move :why)))
  (let ((ask (or ask #'agent-workspace--bd-ask))
        (tries 2)
        (filed nil))
    (cl-labels
        ((end (state made why)
           (funcall callback (list :state (if (and filed (memq state '(changed failed))) 'halfway state)
                                   :move made :why why)))
         (try () (agent-workspace--coordinator-read move ask #'read))
         (read (issue events)
           (let ((now (and issue (agent-workspace--coordinator-again move issue events))))
             (cond ((null issue) (end 'failed move events))
                   ((stringp now) (end 'changed move now))
                   ((or (plist-get now :others) (plist-get now :of))
                    (funcall
                     (if (plist-get now :of) #'agent-workspace--coordinator-mark #'agent-workspace--coordinator-file)
                     now ask (lambda (why changed)
                               (setq filed (or filed changed))
                               (if why (end 'failed move why) (run now)))))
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

;; ====== CHANGED BY WHAT BECOMES OF ITS AGENT OR ITS BRANCH ======

(defun agent-workspace--coordinator-held-args (id name status assignee &optional note)
  "Bd's arguments that give issue ID, NAME's in progress, STATUS and ASSIGNEE.
NOTE: added to its notes, if any.  Nothing written, exit status 13, if it's
no longer NAME's in progress."
  (agent-workspace--coordinator-args
   (list :issue (list :id id :status "in_progress" :assignee name) :status status :assignee assignee :note note)))

(defun agent-workspace-coordinator-give-back (project name id callback &optional status note)
  "Give issue ID of PROJECT, claimed for its agent NAME, back.
Open again (or STATUS) and nobody's, if it's still NAME's in progress, NOTE,
if any, added to its notes.  Run as NAME, in the background, once; then
CALLBACK with bd's result, (STATUS . OUTPUT), as `agent-workspace--bd-ask'
has it: 13, no longer NAME's, nothing changed.  Return a function that
stops it, CALLBACK then never called."
  (agent-workspace--bd-ask project name (agent-workspace--coordinator-held-args id name (or status "open") "" note)
                           callback))

(defun agent-workspace-coordinator-unassign (project id name callback)
  "Make issue ID of PROJECT, open and assigned to NAME, nobody's, in bd.
For one that waits for an agent that left the crew.  Run as the
coordinator, in the background, once; then CALLBACK with bd's result: 13,
no longer open or no longer NAME's, nothing changed."
  (agent-workspace--bd-ask
   project agent-workspace-coordinator-name
   (agent-workspace--coordinator-args (list :issue (list :id id :status "open" :assignee name)
                                            :status "open" :assignee ""))
   (lambda (result)
     (when (eql (car-safe result) 0)
       (agent-workspace-room-moved project id :status 'open :assignee ""))
     (funcall callback result))))

(defun agent-workspace-coordinator-claim (project id callback)
  "Claim issue ID of PROJECT for the coordinator itself, in bd.
In progress and its own, if it's open and nobody's: of two that try, one
gets it.  Not bd's --claim, which the one that has it already gets again.
In the background, once; then CALLBACK with bd's result: 13, no longer open
and nobody's, nothing changed."
  (agent-workspace--bd-ask
   project agent-workspace-coordinator-name
   (agent-workspace--coordinator-args (list :issue (list :id id :status "open")
                                            :status "in_progress" :assignee agent-workspace-coordinator-name))
   (lambda (result)
     (when (eql (car-safe result) 0)
       (agent-workspace-room-moved project id :status 'in_progress :assignee agent-workspace-coordinator-name))
     (funcall callback result))))

(defun agent-workspace-coordinator-claim-for (agent id callback &optional ask)
  "Claim issue ID in bd for AGENT, as AGENT (BEADS_ACTOR its name), now.
The one way an agent gets an issue, given by the coordinator or by you: in
progress and AGENT's, so nobody else gets it meanwhile.  In the background;
then CALLBACK with WHY and ISSUE.  WHY: nil once claimed (AGENT's already
too), or with nothing to claim it in (no bd, its project's issues not tracked
by Beads); else why not, in bd's words (another agent has it).  ISSUE: the
issue claimed, bd's alist, its labels in it; nil if bd didn't say it.

bd not answering in `agent-workspace-claim-timeout' seconds, stopped
\(maybe after its write): asked what ID is now, so that it's never left
claimed and not given.  In progress and AGENT's: claimed.  Else:
\"bd didn't answer in 10s, and hadn't claimed it\".  No answer to that
either: given back in the background (`agent-workspace--bd-give-back'),
unless AGENT held it before (`agent-workspace--holds-p'), which stays
AGENT's.

A give-back of ID for AGENT not made yet is stopped first: made after,
it would take ID from it.  The claim refused, it's tried again.

ASK runs bd, called as `agent-workspace--bd-ask', the default, is."
  (let ((ask (or ask #'agent-workspace--bd-ask))
        (project (agent-workspace-agent-project agent))
        (name (agent-workspace-agent-name agent))
        (back (agent-workspace--give-back-end agent id))
        (held (agent-workspace--holds-p agent id)))
    (funcall
     ask project name (list "update" id "--claim" "--json")
     (lambda (result)
       (pcase result
         (`(timeout . ,_)
          (funcall
           ask project name (list "show" id "--json")
           (lambda (shown)
             (let ((issue (agent-workspace--bd-issue shown)))
               (cond
                ((and (equal (alist-get 'status issue) "in_progress")
                      (equal (alist-get 'assignee issue) name))
                 (funcall callback nil issue))
                (issue
                 (funcall callback (format "bd didn't answer in %ss, and hadn't claimed it" agent-workspace-claim-timeout)
                          nil))
                (t
                 (when (or back (not held)) (agent-workspace--bd-give-back agent id))
                 (funcall callback
                          (format "bd didn't answer in %ss, nor to a look after: %s" agent-workspace-claim-timeout
                                  (if (and held (not back)) (format "still %s's" name)
                                    "its claim given back, if it made one"))
                          nil)))))))
         ((or 'nil `(0 . ,_)) (funcall callback nil (agent-workspace--bd-issue result)))
         (`(,_ . ,output)
          (when back (agent-workspace--bd-give-back agent id))
          (funcall callback (agent-workspace--bd-why output) nil)))))))

(defun agent-workspace-coordinator-rename (project was name)
  "Make the issues of PROJECT in progress and WAS's NAME's, waiting for bd.
WAS: what the agent NAME was called.  Run as WAS, their holder.  One that's
no longer WAS's in progress by then is left as it is.  Return those bd
failed to change, with its result: ((\"demo-1\" 1 . \"disk I/O error\"))."
  (let ((doing (agent-workspace--flow-bd-read
                (agent-workspace--bd-now project was (list "list" "--status" "in_progress" "--assignee" was
                                                           "--json" "--limit" "0")))))
    (cl-loop for issue in (and (consp doing) doing)
             for id = (alist-get 'id issue)
             for result = (agent-workspace--bd-now
                           project was (agent-workspace--coordinator-held-args id was "in_progress" name))
             unless (memql (car result) '(0 13))
             collect (cons id result))))

(defun agent-workspace-coordinator-merged (project id reason callback)
  "Close issue ID of PROJECT, its branch merged by you, with REASON.
If it's open or in progress, whoever has it.  In the background; then
CALLBACK with STATE and RESULT.  STATE: closed; left, it was closed already,
or not to be closed (blocked, say); or failed, RESULT then bd's, as
`agent-workspace--bd-ask' has it.

It's read right before, and closed only if its revision is still that one;
changed in between, once more.  bd stopped as it took too long, maybe after
its write: asked what the issue is now."
  (let ((tries 2))
    (cl-labels
        ((ask (args then) (agent-workspace--bd-ask project nil args then))
         (show (then) (ask (list "show" id "--json") then))
         (closed-p (shown) (equal (alist-get 'status (agent-workspace--bd-issue shown)) "closed"))
         (try ()
           (show (lambda (shown)
                   (let ((issue (agent-workspace--bd-issue shown)))
                     (cond ((null issue) (funcall callback 'failed shown))
                           ((member (alist-get 'status issue) '("open" "in_progress"))
                            (close (agent-workspace--issue issue)))
                           ;; bd ran it again after a write it said failed.
                           ((and (< tries 2) (closed-p shown)) (funcall callback 'closed nil))
                           (t (funcall callback 'left nil)))))))
         (close (issue)
           (ask (append (agent-workspace--coordinator-args (list :issue issue :status "closed" :reason reason))
                        ;; The issue its agent holds: bd refuses otherwise.
                        '("--force"))
                (lambda (result)
                  (pcase result
                    (`(0 . ,_) (funcall callback 'closed nil))
                    ((and `(13 . ,_) (guard (> (cl-decf tries) 0))) (try))
                    (`(timeout . ,_)
                     (show (lambda (shown)
                             (if (closed-p shown)
                                 (funcall callback 'closed nil)
                               (funcall callback 'failed result)))))
                    (_ (funcall callback 'failed result)))))))
      (try))))

;; ====== A LABEL ADDED ======

(defun agent-workspace-coordinator-label (project issue label by callback)
  "Add LABEL to ISSUE of PROJECT, an issue plist, which BY holds, in bd.
As BY, in the background, with the guard of a move: only while ISSUE is in
progress and BY's.  Changed otherwise since it was read: read again, and
tried once more.  Then CALLBACK with nil, or with why it wasn't added."
  (let ((id (plist-get issue :id)))
    (cl-labels
        ((add (issue tries)
           (agent-workspace--bd-ask
            project by (agent-workspace--coordinator-args
                        (list :issue issue :add (list label) :status "in_progress" :assignee by))
            (lambda (result)
              (pcase result
                (`(0 . ,_)
                 (agent-workspace-room-moved project id :status 'in_progress :assignee by :add (list label))
                 (agent-workspace-room-post project :kind 'issue :agent by :issue-id id
                                            :text (format "added the label %s to %s" label id))
                 (funcall callback nil))
                ((and `(13 . ,_) (guard (> tries 1))) (again (1- tries)))
                (_ (funcall callback (agent-workspace--coordinator-failed result)))))))
         (again (tries)
           (agent-workspace--bd-ask
            project by (list "show" id "--json")
            (lambda (shown)
              (let ((now (and (agent-workspace--bd-issue shown)
                              (agent-workspace--issue (agent-workspace--bd-issue shown)))))
                (cond ((not now) (funcall callback (agent-workspace--coordinator-failed shown)))
                      ((and (eq (plist-get now :status) 'in_progress) (equal (plist-get now :assignee) by))
                       (add now tries))
                      (t (funcall callback (format "%s is no longer yours, in progress" id)))))))))
      (add issue 2))))

;; ====== SAID ======

(defun agent-workspace--coordinator-said (move)
  "What MOVE, made, did, in a few words: \"sent demo-1 back to the builders\"."
  (pcase-let* (((map :does :to :role :status) move)
               (id (plist-get (plist-get move :issue) :id)))
    (cond ((eq does 'hand-back) (format "handed %s back to its queue" id))
          ((not to) (format "closed %s" id))
          ((or (equal status "in_progress") (member role '(nil "user"))) (format "moved %s to %s" id to))
          ((eq does 'back) (format "sent %s back to the %ss" id role))
          (t (format "handed %s to the %ss" id role)))))

(defun agent-workspace-coordinator-say (move)
  "Say MOVE, made, in its crew's room and in its log, with why.
By the one who reported the outcome, or you.  The room doesn't say it again
once the issues are fetched (`agent-workspace-room-moved').  What you were
asked of the issue, where it was, is closed.  A worker that had it has no
role from then on.  Where it is now may be a step the coordinator does
itself, or one of a free agent's: it looks (coordinator-steps.el,
coordinator-dispatch.el)."
  (pcase-let* (((map :project :issue :by :outcome :flow :from :to :status :assignee :add :remove :why) move)
               (id (plist-get issue :id))
               (agent (and by (agent-workspace-agent by project))))
    (agent-workspace--questions-moved project id)
    (agent-workspace-room-moved project id :status (intern status) :assignee assignee :add add :remove remove)
    (agent-workspace-room-post project :kind 'issue :agent (or by "you") :issue-id id
                               :text (format "%s: %s" (agent-workspace--coordinator-said move) why))
    (when agent (agent-workspace--log-open project))
    (agent-workspace--log-write project (list :kind 'move :agent (or by "you")
                                              :role (and agent (agent-workspace--session-role-text agent))
                                              :issue id :outcome outcome :does (plist-get move :does)
                                              :flow flow :from from :to to :why why))
    ;; Not left to the next fetch of the issues, as another agent's issue is.
    (dolist (worker (agent-workspace-agents project))
      (when (and (agent-workspace-worker-p worker)
                 (equal (agent-workspace-agent-issue worker) id)
                 (not (equal (agent-workspace-agent-name worker) assignee)))
        (agent-workspace--note-issue worker nil)))
    (agent-workspace--steps-soon project)
    (agent-workspace--dispatch-soon project)))

;; ====== WHICH READY ISSUE GOES TO WHICH AGENT ======
;; Who gives them is coordinator-dispatch.el.  The order: an agent's own first
;; (one you assigned to it), then the one it left with changes not committed,
;; which its worktree is on still, then those nobody has, as bd ready lists
;; them.  Only the last are shared out between the workers.  An agent that
;; isn't one gets none: it has only what you give it.  How many workers a role
;; may have at once is the pool's to say (coordinator-pool.el).

(defun agent-workspace--coordinator-queue-role (project issue)
  "The role ISSUE of PROJECT, a ready one, is for, or nil.
By its step in its flow, else by its labels.  nil for one no agent does: an
epic, or one at a step of yours or one that code does."
  (let* ((labels (plist-get issue :labels))
         (flow (car (agent-workspace--flow-of project labels)))
         (role (if flow
                   (plist-get (agent-workspace--flow-place project flow labels) :role)
                 (agent-workspace--issue-role project labels))))
    (unless (or (equal (plist-get issue :type) "epic") (equal role "user"))
      role)))

(defun agent-workspace--coordinator-step (project issue)
  "The step ISSUE of PROJECT is at in its flow, by its labels, or nil."
  (let ((labels (plist-get issue :labels)))
    (when-let* ((flow (car (agent-workspace--flow-of project labels))))
      (plist-get (agent-workspace--flow-place project flow labels) :job))))

(defun agent-workspace--coordinator-free (project)
  "PROJECT's agents that can start on an issue now, the one free longest first.
At rest, on no issue, whether their loop is on or not.  Since when isn't
known of one: last.  Free as long: in the crew's order.  Not one made for
one job: it takes no issue of the queue; nor one being removed, one you hold,
nor one in its minute to look (holds.el)."
  (let ((since (lambda (agent) (or (gethash agent agent-workspace--queue-rested) 1.0e+INF))))
    (sort (seq-filter (lambda (agent)
                        (and (agent-workspace-live-p agent)
                             (agent-workspace--at-rest-p agent)
                             (not (agent-workspace-agent-issue agent))
                             (not (agent-workspace-once-p agent))
                             (not (agent-workspace-on-hold-p agent))
                             (not (agent-workspace--look-until agent))
                             (not (agent-workspace-coordinator-leaving-p agent))))
                      (agent-workspace-agents project))
          (lambda (a b) (< (funcall since a) (funcall since b))))))

(defun agent-workspace--coordinator-held (held issue agent)
  "Why AGENT can't have ISSUE's branch, by HELD, or nil.
HELD: as `agent-workspace-coordinator-match' takes it."
  (nth 2 (seq-find (pcase-lambda (`(,id ,name . ,_))
                     (and (equal id (plist-get issue :id)) (equal name (agent-workspace-agent-name agent))))
                   held)))

(defun agent-workspace--coordinator-no-worker (project role pool)
  "Why no worker of PROJECT is free for ROLE, none being: (REASON . WHY).
POOL: its workers now, `agent-workspace--pool'.  While it scales, the limit
that keeps one from being added, or started again, for ROLE.  One in its
minute to look takes it after: that one is said."
  (let* ((workers (seq-filter (lambda (agent) (and (agent-workspace-worker-p agent)
                                                   (not (eq (agent-workspace-agent-state agent) 'home))))
                              (agent-workspace-agents project)))
         (sleeps (seq-some (lambda (worker)
                             (and (agent-workspace-agent-loop worker)
                                  (not (agent-workspace-on-hold-p worker))
                                  (not (agent-workspace-agent-issue worker))
                                  (memq (agent-workspace-agent-state worker) '(asleep stuck))))
                           workers))
         (looked (seq-find (lambda (worker)
                             (eq (agent-workspace--hold-shown worker) 'look))
                           workers))
         (none (if workers "no worker is free" "the crew has no worker")))
    (pcase (and (plist-get pool :options)
                (agent-workspace--pool-full pool role (cond (looked nil) (sleeps 'wake) (t 'add))))
      ((and 'nil (guard looked))
       (cons 'role (format "%s yet: %s's step has just ended, and its chat is on screen" none
                           (agent-workspace-agent-name looked))))
      ('nil (cons 'role none))
      (`(max-agents . ,why) (cons 'limit (concat none ": " why)))
      (`(,_ . ,why) (cons 'limit why)))))

(defun agent-workspace--coordinator-waits (project issue role free held pool)
  "Why ISSUE of PROJECT, for ROLE, goes to no agent: (REASON . WHY).
FREE: the agents free, those given another issue too.  POOL: its workers, as
they are once those are given (`agent-workspace--pool').  HELD, and what
REASON and WHY are: `agent-workspace-coordinator-match'."
  (let* ((name (plist-get issue :assignee))
         (yours (not (member name '(nil ""))))
         (agent (and yours (agent-workspace-agent name project)))
         (able (seq-filter (lambda (other) (if yours (eq other agent) (agent-workspace-worker-p other))) free))
         (on (seq-filter #'agent-workspace-agent-loop able))
         (branch (seq-some (lambda (other) (agent-workspace--coordinator-held held issue other)) on))
         (full (and on (agent-workspace--pool-full pool role))))
    (cond
     ((agent-workspace-paused-p project) '(paused . "the crew is paused"))
     ((and yours (not agent)) (cons 'assignee (format "it's assigned to %s, who isn't in the crew" name)))
     ((and yours (not (agent-workspace-worker-p agent)))
      (cons 'off (format "it's assigned to %s, who isn't a worker: it gets only what you give it" name)))
     ((and yours (agent-workspace-on-hold-p agent)) (cons 'off (format "it's assigned to %s, who is held" name)))
     ((not (member role (agent-workspace--worker-roles project)))
      (cons 'role (cdr (agent-workspace--worker-role-for project issue))))
     (branch (cons 'branch branch))
     ((and able (not on))
      (cons 'off (if yours (format "it's assigned to %s, whose loop is off" name)
                   "the loop of every free worker is off")))
     (full (cons 'limit (cdr full)))
     (yours (cons 'assignee (format (if on "it's assigned to %s, who gets another issue first"
                                      "it's assigned to %s, who isn't free")
                                    name)))
     (on '(role . "the workers that are free get other issues"))
     (t (agent-workspace--coordinator-no-worker project role pool)))))

(defun agent-workspace-coordinator-match (project issues &optional held agents)
  "Work out which of ISSUES, PROJECT's ready ones, goes to which free agent.

ISSUES: issue plists, in the order bd ready lists them, P0 first.  HELD: the
branches that git says can't be had yet, an (ID NAME WHY) each: the agent
NAME can't have issue ID's, as another uses it, or has changes not committed
on it.  For example, (\"demo-1\" \"bob\" \"task/demo-1 is ada's: it's working
on it\").  git isn't asked here: ask it of the pairs, then call this again
with what it held.
AGENTS: those that may get one now, of the free ones; nil: every one;
`none': no one.

Return a plist:
:pairs, those to make, an (ISSUE . AGENT) each, an agent in one at most;
:waiting, the others, a plist each: :issue, :role, the one it's for,
:reason, and :why, in words, \"no worker is free\".  REASON is one of:
paused, the crew is;
assignee, it's assigned to an agent that isn't free, that gets another
first, or that isn't in the crew;
off, it's assigned to one that takes no issue by itself (not a worker, held,
or its loop is off), or the loop of each worker that's free is;
branch, HELD says so of a worker free for it;
limit, its role has as many workers as it may have now
\(`agent-workspace--pool-full'), or the crew as many agents;
role, no worker is free, or those that are get other issues; or no worker
takes its role: it leads, or has no labels.
Both in ISSUES' order.  An issue that no agent does (an epic, a step of
yours, or one that code does) is in neither.

Only workers get one, and each takes its issue's role with it.  An issue
assigned to one goes to that one only, before any other.  Then a worker gets
the one it left with changes not committed.  Each of the rest goes to the
worker that has been free longest.  None beyond what its role may have at
once.  Changes nothing, and runs neither bd nor git."
  (let* ((agent-workspace--roles-checked (or agent-workspace--roles-checked t))
         (queue (seq-keep (lambda (issue)
                            (when-let* ((role (agent-workspace--coordinator-queue-role project issue)))
                              (cons issue role)))
                          issues))
         ;; One left out of AGENTS, as it waits for its next try, say, isn't free.
         (free (seq-filter (lambda (agent)
                             (or (null agents) (and (listp agents) (memq agent agents))
                                 (not (agent-workspace-agent-loop agent))))
                           (agent-workspace--coordinator-free project)))
         (left (unless (agent-workspace-paused-p project)
                 (seq-filter (lambda (agent)
                               (and (agent-workspace-worker-p agent) (agent-workspace-agent-loop agent)))
                             free)))
         ;; Each pair counts for the next one's limits.
         (pool (agent-workspace--pool project))
         (roles (agent-workspace--worker-roles project))
         (pairs nil))
    (cl-flet* ((give (fits)
                ;; Each issue not given yet, to the first agent left that
                ;; FITS says it may go to.
                (pcase-dolist (`(,issue . ,role) queue)
                  (when-let* (((not (assq issue pairs)))
                              ((member role roles))
                              ((not (agent-workspace--pool-full pool role)))
                              (agent (seq-find (lambda (agent)
                                                 (and (funcall fits issue agent)
                                                      (not (agent-workspace--coordinator-held held issue agent))))
                                               left)))
                    (push (cons issue agent) pairs)
                    (setq pool (agent-workspace--pool-with pool role))
                    (setq left (remq agent left)))))
              (nobodys-p (issue) (member (plist-get issue :assignee) '(nil ""))))
      (give (lambda (issue agent) (equal (plist-get issue :assignee) (agent-workspace-agent-name agent))))
      (give (lambda (issue agent)
              (and (nobodys-p issue) (equal (plist-get issue :id) (agent-workspace--issue-left-id agent)))))
      (give (lambda (issue _) (nobodys-p issue)))
      (list :pairs (seq-keep (lambda (entry) (assq (car entry) pairs)) queue)
            :waiting (cl-loop for (issue . role) in queue
                              unless (assq issue pairs)
                              collect (pcase-let ((`(,reason . ,why)
                                                   (agent-workspace--coordinator-waits
                                                    project issue role free held pool)))
                                        (list :issue issue :role role :reason reason :why why)))))))

(defun agent-workspace-coordinator-waiting (project)
  "PROJECT's ready issues that go to no agent now, and why: a plist each.
As `agent-workspace-coordinator-match' has them (its :waiting: :issue,
:role, :reason, :why), in bd ready's order, by the issues as the app last
fetched them, the agents as they are and what git last said of their
branches.  Not one that an agent holds or is being given, nor one it would
give at its next look.  Changes nothing, and runs neither bd nor git."
  (let* ((agents (agent-workspace-agents project))
         (taken (append (mapcar #'agent-workspace-agent-issue agents) (mapcar #'agent-workspace--giving-id agents))))
    (plist-get (agent-workspace-coordinator-match
                project
                (seq-remove (lambda (issue) (member (plist-get issue :id) taken))
                            (plist-get (agent-workspace-issues-data project) :ready))
                (agent-workspace--dispatch-look-get project :held)
                (or (seq-filter #'agent-workspace--dispatch-free-p agents) 'none))
               :waiting)))

(defun agent-workspace--coordinator-gives (issue agent)
  "Why AGENT is the one that gets ISSUE, not claimed for it yet, in words.
By the order of `agent-workspace-coordinator-match'."
  (cond ((equal (plist-get issue :assignee) (agent-workspace-agent-name agent)) "it's assigned to it")
        ((equal (plist-get issue :id) (agent-workspace--issue-left-id agent)) "its changes for it are in its worktree")
        (t "it's the worker free the longest")))

;; ====== WHAT IT DID, IN THE LOG ======

(defun agent-workspace--coordinator-log (project action &rest keys)
  "ACTION of the coordinator's in PROJECT written in its crew's log, with KEYS.
ACTION: gave, reminded, asked or failed.  KEYS: its :agent, its :issue, the
:step that's at and :why, in words, each if there's one.  Its moves and its
steps have lines of their own (`agent-workspace-coordinator-say',
coordinator-steps.el)."
  (agent-workspace--log-write project (append (list :kind 'coordinator :action action) keys)))

(provide 'agent-workspace-coordinator)

;;; agent-workspace-coordinator.el ends here
