;;; agent-workspace-flow-prompt.el --- An agent told where its issue goes next in its flow  -*- lexical-binding: t; -*-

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

;; What an issue's prompt says of its flow (flows.el): the step it's at,
;; that step's outcomes, and for each when it's the one, where it leads, and
;; the command that reports it: agent-workspace finish (finish.el).  The
;; agent only says how its step ended; the coordinator (coordinator.el) moves
;; the issue: no label, status or assignee is named here.
;;
;; Said with the issue, whoever gives it (you, a loop):
;; `agent-workspace--issue-prompt-to'.  A session started again (r, woken)
;; with the issue its agent holds gets no such message: it's told the same
;; as it starts (`agent-workspace--flow-context').  The steps after it
;; too, as long as the agent keeps the issue: those of its own role.  A step
;; of yours isn't one: the issue waits there for you, nobody's.  Given to an
;; agent while it's at one, it asks you, holding the issue meanwhile.
;;
;; Sent back, it's the agent's that did that step, while the crew has it.  A
;; step that reruns itself: its agent keeps the issue.  An outcome that leads
;; to another flow: the agent files that issue with what it's to say and no
;; label, and names it as it finishes; its labels, its link and this one's
;; close come of that.  hand-back, at every step, is for an agent that can't
;; go on.
;;
;; Its flow can't be followed (its file has errors, its labels name a flow or
;; a step there isn't, or several): where it is isn't known, nor whether a
;; step of yours comes before the merge.  It's told so, and to ask you where
;; the issue goes next, doing nothing with it before
;; (`agent-workspace--flow-problem-told').  An outcome that leads to such a
;; flow: the same of that outcome alone, the step's others as ever
;; (`agent-workspace--flow-others-told').
;;
;; An issue in no flow: nothing is said, its role's hands-to and returns-to
;; say (handover.el); in a project without flows, bd isn't even asked.  While
;; agents may not talk (`agent-workspace-agents-talk'), the outcomes that
;; hand work on are yours to follow: finish writes its notes, and gives it
;; the command to tell you.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--bd-ask "agent-workspace-issues")
(declare-function agent-workspace--bd-issue "agent-workspace-issues")
(declare-function agent-workspace--bd-now "agent-workspace-issues")
(declare-function agent-workspace--flow-again-words "agent-workspace-flows")
(declare-function agent-workspace--flow-job "agent-workspace-flows")
(declare-function agent-workspace--flow-labelled "agent-workspace-flows")
(declare-function agent-workspace--flow-of "agent-workspace-flows")
(declare-function agent-workspace--flow-own-told "agent-workspace-flows")
(declare-function agent-workspace--flow-ways "agent-workspace-flows")
(declare-function agent-workspace--issue "agent-workspace-issues")
(declare-function agent-workspace--issue-role "agent-workspace-issues")
(declare-function agent-workspace--log-names "agent-workspace-log")
(declare-function agent-workspace--role-labels "agent-workspace-handover")
(declare-function agent-workspace--shell-quote "agent-workspace-session")
(declare-function agent-workspace-flow-problems "agent-workspace-flows")
(declare-function agent-workspace-flows "agent-workspace-flows")
(declare-function agent-workspace-issue-flow "agent-workspace-flows")
(declare-function agent-workspace--flow-done "agent-workspace-flows")
(declare-function agent-workspace-log-entries "agent-workspace-log")

;; Coordinator.el's: it requires this file.
(defvar agent-workspace-coordinator-hand-back)

;; ====== A STEP'S LABELS ======

(defun agent-workspace--flow-step-labels (project flow job)
  "The labels of an issue of PROJECT at FLOW's JOB: (ROLE-LABEL . STEP-LABEL).
ROLE-LABEL: its role's first, nil for a step no role has (the user's, a
workflow's, one that code does).
STEP-LABEL: nil when ROLE-LABEL alone says it, FLOW having one step of that
role.  The ticket flow's build: (\"build\"), its publish: (\"review\" .
\"step:publish\")."
  (let* ((role (plist-get (agent-workspace--flow-job flow job) :role))
         (label (and role (not (equal role "user")) (car (agent-workspace--role-labels project role))))
         (alone (= 1 (seq-count (lambda (other) (equal (plist-get (cdr other) :role) role)) (plist-get flow :jobs)))))
    (cons label (unless (and label alone) (concat "step:" job)))))

(defun agent-workspace--flow-step-status (flow job)
  "The status of an issue that comes new to FLOW's JOB.
\"blocked\" at a step of the user's, nobody's until they act on it, else
\"open\"."
  (if (equal (plist-get (agent-workspace--flow-job flow job) :role) "user") "blocked" "open"))

(defun agent-workspace--flow-relabel-args (removed added)
  "Bd update's arguments for the labels REMOVED and ADDED, one of both left.
\(\"review\") and (\"build\"):
\(\"--remove-label\" \"review\" \"--add-label\" \"build\")."
  (append (mapcan (lambda (label) (list "--remove-label" label)) (seq-uniq (seq-difference removed added)))
          (mapcan (lambda (label) (list "--add-label" label)) added)))

(defun agent-workspace--flow-labels-had (project job role steps)
  "The labels of ROLE an issue of PROJECT had at JOB, by STEPS, the last time.
STEPS: `agent-workspace-issue-flow's.  Only those still ROLE's; nil if STEPS
don't say.  Filed as an incident, sent back to the investigator:
\(\"incident\")."
  (seq-intersection
   (plist-get (seq-find (lambda (step) (and (equal (plist-get step :job) job) (plist-get step :labels)))
                        (reverse steps))
              :labels)
   (agent-workspace--role-labels project role)))

;; ====== WHOSE A STEP WAS ======

(defun agent-workspace--flow-doer (project job role steps)
  "Who did JOB, of ROLE, by STEPS (`agent-workspace-issue-flow's), last.
The name the agent goes by now, if PROJECT's crew has it, of ROLE still;
`gone' if not; nil if STEPS don't say."
  (when-let* ((step (seq-find (lambda (step) (and (equal (plist-get step :job) job) (plist-get step :agent)))
                              (reverse steps))))
    (let* ((was (plist-get step :agent))
           (name (gethash was (agent-workspace--log-names (reverse (agent-workspace-log-entries project))) was))
           (agent (agent-workspace-agent name project)))
      (if (and agent
               (equal (agent-workspace-agent-role agent) role)
               (not (eq (agent-workspace-agent-state agent) 'home)))
          name
        'gone))))

;; ====== WHERE AN OUTCOME LEADS ======

(defun agent-workspace--finish-told (id outcome &rest more)
  "The command that reports OUTCOME of issue ID, for an agent's shell.
ID nil: the issue it holds.  MORE: its other arguments, as they're typed."
  (string-join (append (list (agent-workspace--shell-quote agent-workspace-command) "finish")
                       (and id (list id))
                       (list "--outcome" (shell-quote-argument outcome))
                       more
                       '("--notes \"...\""))
               " "))

(defun agent-workspace--flow-others-told (project id outcome targets)
  "How issue ID of PROJECT goes on as others by OUTCOME, at TARGETS.
Those: a (FLOW JOB) each.  How each is filed, or found, then the command
that names them.  One of their flows can't be followed (its file has
errors): what they get isn't known, so why, and to ask the user first, with
no command."
  (if-let* ((problems (seq-uniq (seq-keep (pcase-lambda (`(,name . ,_))
                                            (cdr (agent-workspace--flow-of project (list (concat "flow:" name)))))
                                          targets))))
      (format "it goes on as %s, which can't be filed now: %s. Tell the user of the problem, and ask them how it goes on. \
Until they answer, file no issue for it and don't close this one."
              (mapconcat (pcase-lambda (`(,name ,job))
                           (format "an issue %s the flow %s" (if job (format "at %s of" job) "in") name))
                         targets " and ")
              (string-join problems "; "))
    (agent-workspace--flow-theirs
     (format "when it goes on as %s. Look first for one filed already (linked to %s, or %s). None: file it, \
bd create --title \"...\" --description \"...\", what it's to say in full, and no label of a role, a flow or a step, \
nor a link to %s: they come with the command, which closes %s last%s: %s"
             (mapconcat (pcase-lambda (`(,name ,job)) (format "an issue at %s of the flow %s" job name)) targets " and ")
             id
             (mapconcat (lambda (name) (format "bd list --label flow:%s" name)) (seq-uniq (mapcar #'car targets)) ", ")
             id id
             (if (cdr targets) " (a --filed for each, in that order)" " (several filed: a --filed for each)")
             (apply #'agent-workspace--finish-told id outcome
                    (if (cdr targets)
                        (seq-map-indexed (lambda (_ i) (format "--filed NEW-ID-%d" (1+ i))) targets)
                      '("--filed NEW-ID")))))))

(defun agent-workspace--flow-theirs (text)
  "TEXT, how work is handed on; while agents may not talk, the user's to do."
  (if agent-workspace-agents-talk text (concat "the user's to hand on, not yours: " text)))

(defun agent-workspace--flow-handed-told (flow to doer back)
  "Whom an issue is handed to at FLOW's step TO, another's.
DOER: who did it (`agent-workspace--flow-doer'), when it's sent BACK."
  (let* ((spec (agent-workspace--flow-job flow to))
         (role (plist-get spec :role)))
    (agent-workspace--flow-theirs
     (cond ((not role)
            (pcase-let ((`(,what . ,why) (agent-workspace--flow-own-told spec)))
              (format "to %s, %s" what why)))
           ((stringp doer) (format "to %s, who did it" doer))
           ((eq doer 'gone) (format "to the %ss (the one who did it isn't in the crew)" role))
           (back (format "to the %s who did it, if its history says" role))
           (t (format "to the %ss" role))))))

;; What the agents are told (below) and what the coordinator does
;; (coordinator.el, your key's moves too) are both made from it: they agree.
(defun agent-workspace--flow-target (project flow from to back steps)
  "What moves an issue of PROJECT from FLOW's step FROM to its step TO.
BACK: it's sent back there.  STEPS: its steps so far
\(`agent-workspace-issue-flow').  A plist:
:role, TO's (nil: no role has it); :left, the step: label it leaves; :labels,
those of :role it gets, the ones it HAD there or its role's first; :had,
non-nil if it had them; :step, its new step: label; :doer, sent back, who
did TO (`agent-workspace--flow-doer').  Labels, lists of one or none.  From
the ticket flow's open to its build: (:role \"builder\"
:left (\"step:open\") :labels (\"build\") :had nil :step nil :doer nil)."
  (pcase-let* ((role (plist-get (agent-workspace--flow-job flow to) :role))
               (`(,label . ,step) (agent-workspace--flow-step-labels project flow to))
               (had (and back (agent-workspace--flow-labels-had project to role steps))))
    (list :role role
          :left (delq nil (list (cdr (agent-workspace--flow-step-labels project flow from))))
          :labels (or had (and label (list label)))
          :had had
          :step (and step (list step))
          :doer (and back role (not (equal role "user"))
                     (agent-workspace--flow-doer project to role steps)))))

(defun agent-workspace--flow-again-told (flow job)
  "How FLOW's step JOB is done again, its agent keeping the issue."
  (let ((spec (agent-workspace--flow-job flow job)))
    (format "which %s, the issue still yours"
            (cond ((equal (plist-get spec :role) "user") "you ask the user again")
                  ((not (plist-get spec :role)) "the user runs again")
                  (t "you do again")))))

(defun agent-workspace--flow-target-told (agent flow from to back at)
  "Whose an issue of AGENT's is at FLOW's step TO, from its step FROM.
BACK: it's sent back there.  (TEXT . KEPT), KEPT non-nil if AGENT keeps the
issue: TO is FROM itself, or of the role that has it.  AT: as
`agent-workspace--flow-outcome-told' takes it."
  (pcase-let* ((project (agent-workspace-agent-project agent))
               ((map :role :doer) (agent-workspace--flow-target project flow from to back (plist-get at :steps))))
    (cond
     ((equal from to) (cons (agent-workspace--flow-again-told flow to) t))
     ((equal role "user") (list "the user's step: it waits there for them, no longer yours"))
     ;; Not one sent back to the agent of its role that did it, another.
     ((and role (equal role (plist-get at :role))
           (or (not (stringp doer)) (equal doer (agent-workspace-agent-name agent))))
      (cons "yours too, you keep the issue" t))
     (t (list (agent-workspace--flow-handed-told flow to doer back))))))

(defun agent-workspace--flow-outcome-told (agent id flow from way at)
  "How AGENT follows WAY, an outcome of FLOW's step FROM, with issue ID.
WAY: one of `agent-workspace--flow-ways''.  AT: (:role ROLE :steps STEPS),
AGENT's role, and the issue's steps so far.  (TEXT . KEPT): a line for each
step it leads to, when it's the one and its command, and those of them where
AGENT keeps the issue."
  (pcase-let ((`(,outcome ,does . ,targets) way))
    (pcase does
      ('end (list (format "\n- %s: when nothing is left to do: the issue is finished, and closes, its notes the reason: %s"
                          outcome (agent-workspace--finish-told id outcome))))
      ('flow
       (list (format "\n- %s: %s" outcome
                     (agent-workspace--flow-others-told (agent-workspace-agent-project agent) id outcome targets))))
      (_
       (let* ((back (eq does 'back))
              (told (mapcar (lambda (to) (cons to (agent-workspace--flow-target-told agent flow from to back at)))
                            targets)))
         (cons (mapconcat (pcase-lambda (`(,to ,text . ,_))
                            (format "\n- %s: %s %s, %s, %s: %s" outcome (if back "back to" "on to") to text
                                    (if back (format "when %s must be done again" to) "when this step's work is done")
                                    (apply #'agent-workspace--finish-told id outcome
                                           (and (cdr targets) (list "--to" to)))))
                          told "")
               (cl-loop for (to _ . kept) in told when kept collect to)))))))

;; ====== ITS STEPS, WHILE IT KEEPS THE ISSUE ======

(defun agent-workspace--flow-steps-told (agent issue flow at)
  "The steps of FLOW that AGENT goes through while it keeps ISSUE, told.
ISSUE: an issue plist.  AT: where it is (`agent-workspace-issue-flow').
The one it's at first, then those its outcomes lead to and it keeps."
  (let* ((now (plist-get at :job))
         ;; Whether it keeps it is by its own role, as the coordinator has it.
         (has (list :role (agent-workspace-agent-role agent) :steps (agent-workspace--flow-done at)))
         (queue (list now))
         (seen (list now))
         (told ""))
    (while queue
      (let* ((job (pop queue))
             (spec (agent-workspace--flow-job flow job))
             (first (equal job now)))
        (setq told
              (concat told "\n\n"
                      (cond
                       ((equal (plist-get spec :role) "user")
                        (format "%s, the user's step: ask them which outcome it is, keep the issue in progress and yours \
meanwhile, then follow the one they choose:" job))
                       ((plist-get spec :workflow)
                        (format "%s, a step of the workflow %s: ask the user to run it, then follow its outcome:" job
                                (plist-get spec :workflow)))
                       ((plist-get spec :kind)
                        (pcase-let ((`(,what . ,why) (agent-workspace--flow-own-told spec)))
                          (format "%s, %s, %s%s: ask the user to see to it, then follow its outcome%s:" job what why
                                  (if-let* ((suite (plist-get spec :suite))) (format " (its tests: %s)" suite) "")
                                  (if (assoc "failed" (plist-get spec :outcomes)) ""
                                    " (failed: ask them where the issue goes)"))))
                       (t (format "%s, your step%s:" job (if first " now" " then"))))))
        (dolist (way (agent-workspace--flow-ways flow job))
          (pcase-let ((`(,text . ,kept) (agent-workspace--flow-outcome-told agent (plist-get issue :id) flow job way has)))
            (setq told (concat told text))
            (dolist (next kept)
              (unless (member next seen)
                (push next seen)
                (setq queue (append queue (list next)))))))))
    told))

(defun agent-workspace--flow-problem-told (problem)
  "What the agent of an issue whose flow can't be followed is told.
PROBLEM: why, `agent-workspace--flow-of's: \"step:paint: no such step in
ticket (build, review)\"."
  (format "Its flow can't be followed: %s. So where it is in the flow isn't known, nor whether the user approves the \
work before it's merged. Tell the user of the problem, and ask them where this issue goes next. Until they answer, \
merge nothing, close nothing and hand nothing on, whatever your role's instructions say."
          problem))

(defun agent-workspace--flow-told (agent issue events)
  "What AGENT is told of the flow ISSUE (an issue plist) is in, or nil.
EVENTS: its history, bd's JSON.  nil in no flow; its flow that can't be
followed, that's said (`agent-workspace--flow-problem-told')."
  (let* ((project (agent-workspace-agent-project agent))
         (at (agent-workspace-issue-flow project issue :events events))
         (name (plist-get at :flow))
         (job (plist-get at :job)))
    (cond
     ((plist-get at :problem) (agent-workspace--flow-problem-told (plist-get at :problem)))
     ((not name) nil)
     ((not job)
      (format "It's in the flow %s, at none of its steps (%s): ask the user which it's at, of %s."
              name (plist-get at :off)
              (string-join (mapcar #'car (plist-get (cdr (assoc name (agent-workspace-flows project))) :jobs)) ", ")))
     (t
      (concat
       (format "It's in the flow %s, at its step %s%s. The flow says where it goes next, whatever your role's instructions \
say of that: when a step is done, follow the outcome it had, with its command below, the flow's command for it \
(its notes: what the next one needs; long ones: --notes-file FILE instead). It moves the issue: never change its \
labels, status or assignee with bd, nor close it. \
Do only the work of the step it's at: what's a later step's (the merge, say) waits until the issue is there, even \
where your role's instructions do it without asking."
               name job
               (if (plist-get at :guess)
                   " (a guess: your role has several there, and no step: label says which; ask the user if it can't be)"
                 ""))
       (agent-workspace--flow-steps-told agent issue (cdr (assoc name (agent-workspace-flows project))) at)
       (format "\n\nAt any step:\n- %s: when you can't go on with it: back to its step's queue, open and nobody's, \
the notes saying why and how far you got: %s"
               agent-workspace-coordinator-hand-back
               (agent-workspace--finish-told (plist-get issue :id) agent-workspace-coordinator-hand-back))
       "\n\n"
       (if agent-workspace-agents-talk
           "The command's answer says where the issue is now, whether the crew has an agent for it, and what you do next \
(next). Refused, it says why, and nothing changed. Once it's handed on or closed, tell the user, and end your turn: \
the first free agent of the next role takes it. If the crew has none, say so: it waits for one."
         "Hand nothing on to other agents: at an outcome that's the user's to hand on, run its command all the same. It \
writes your notes and leaves the issue where it is; its answer has what moves it. Tell the user which outcome it is, \
who is next and that command, and end your turn."))))))

;; ====== IN THE ISSUE'S PROMPT ======

(defun agent-workspace--flow-bd (project actor &rest args)
  "Bd's JSON for ARGS, run in PROJECT and waited for, or `error'.
ACTOR: the agent's name it's run as; nil, you.  nil without bd or Beads
there."
  (agent-workspace--flow-bd-read (agent-workspace--bd-now project actor args)))

(defun agent-workspace--flow-bd-read (result)
  "The JSON of bd's RESULT, (STATUS . OUTPUT), or `error'; nil for nil."
  (pcase result
    ('nil nil)
    (`(0 . ,output)
     (condition-case nil
         (json-parse-string output :object-type 'alist :array-type 'list :null-object nil :false-object nil)
       (json-error 'error)))
    (_ 'error)))

(defun agent-workspace--issue-know (agent id issue callback)
  "What giving AGENT issue ID needs of bd, asked in the background.
ISSUE: bd's alist of it, as its claim answered; nil: bd show asked, if
AGENT's project has flows or its role other repositories.  Its history is
asked if it's in a flow.  Then CALLBACK, with (:id ID :issue ISSUE :events
EVENTS), for `agent-workspace--issue-known': ISSUE and EVENTS `error' if bd
failed, nil if they weren't needed.  With nothing to ask, called at once."
  (let* ((project (agent-workspace-agent-project agent))
         (name (agent-workspace-agent-name agent))
         (flows (condition-case nil
                    (or (agent-workspace-flows project) (agent-workspace-flow-problems project))
                  (error nil))))
    (cl-flet ((history (issue)
                (if (and flows (consp issue) (agent-workspace--flow-labelled (alist-get 'labels issue) "flow"))
                    (agent-workspace--bd-ask
                     project name (list "history" id "--events" "--json")
                     (lambda (result)
                       (funcall callback (list :id id :issue issue :events (agent-workspace--flow-bd-read result)))))
                  (funcall callback (list :id id :issue issue)))))
      (if (or issue (not (or flows (plist-get (agent-workspace-role agent) :repositories))))
          (history issue)
        (agent-workspace--bd-ask
         project name (list "show" id "--json")
         (lambda (result)
           (history (and result (or (agent-workspace--bd-issue result) 'error)))))))))

(defun agent-workspace--flow-now (agent id &optional held)
  "What AGENT is told of the flow issue ID is in now, or nil.
HELD: nil too if the issue is no longer AGENT's (closed, or bd says it's
another's or nobody's).  Its labels and its history are asked of bd now,
only in a project with flows (files with errors too), its history only if
it's in one; not asked while they're known (`agent-workspace--issue-known').
bd not saying: that's said."
  (let* ((project (agent-workspace-agent-project agent))
         (name (agent-workspace-agent-name agent))
         (flows (or (agent-workspace-flows project) (agent-workspace-flow-problems project)))
         (known (and (equal (plist-get agent-workspace--issue-known :id) id) agent-workspace--issue-known))
         (shown (cond ((not flows) nil)
                      ((consp (plist-get known :issue)) (list (plist-get known :issue)))
                      (known (plist-get known :issue))
                      (t (agent-workspace--flow-bd project name "show" id "--json"))))
         (issue (and (consp shown) (agent-workspace--issue (car shown)))))
    (cond
     ((eq shown 'error)
      (format "Its labels couldn't be read (bd show %s): if it has a flow: label, ask the user where it goes next \
before you hand it on." id))
     ((and issue
           (agent-workspace--flow-labelled (plist-get issue :labels) "flow")
           (or (not held)
               (and (equal (plist-get issue :assignee) name)
                    (not (eq (plist-get issue :status) 'closed)))))
      (let ((events (if known (plist-get known :events)
                      (agent-workspace--flow-bd project name "history" id "--events" "--json"))))
        (agent-workspace--flow-told agent issue (and (consp events) events)))))))

(defun agent-workspace--flow-prompt (agent id)
  "What issue ID's prompt to AGENT adds: its flow, or \"\"."
  (if-let* ((told (agent-workspace--flow-now agent id)))
      (concat "\n\n" told)
    ""))

;; ====== AS ITS SESSION STARTS AGAIN ======

(defun agent-workspace--flow-context (agent)
  "Where the issue AGENT holds is in its flow, as its session starts, or nil.
Its session started again (r, woken, moved): the message that gave it the
issue went with the one before.  nil when that message comes next
\(`agent-workspace--issue-prompt-follows').  In
`agent-workspace-context-functions', after how it hands on."
  (when-let* (((not agent-workspace--issue-prompt-follows))
              (id (agent-workspace-agent-issue agent))
              (told (agent-workspace--flow-now agent id t)))
    (let ((title (agent-workspace-agent-issue-title agent)))
      (format "You hold the issue %s already, as this session starts: no message gives it to you again, so this says \
what that one would. Start nothing on it by yourself: go on with it when you're asked to.\n\n%s"
              (if title (format "%s (%s)" id title) id) told))))

(provide 'agent-workspace-flow-prompt)

;;; agent-workspace-flow-prompt.el ends here
