;;; agent-workspace-coordinator-steps.el --- A flow's steps that code does, done  -*- lexical-binding: t; -*-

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

;; A step of a flow that no role has, and code does (uses: merge, run:
;; COMMAND): the coordinator does it itself.  It looks for an issue that waits
;; at one, open and nobody's, claims it as `agent-workspace-coordinator-name',
;; does the step, and moves the issue on by its outcome, done or failed.
;; Which steps it can do is `agent-workspace--steps-doer': a merge, by Agent
;; workflow (`agent-workflow-merge-branch'), and a command, run in the
;; project's main checkout (A COMMAND).
;;
;; A step holds repositories while it runs: a merge the project's own, and
;; those its holds: adds; a command those its holds: names, and without one it
;; runs alone in the project.  Two repositories are one by their true folder.
;; A step starts once all it holds are free, and takes them together, so no
;; two wait for each other.  Bd ready's order, the coordinator's own first: one
;; that can't start keeps its place, what it holds kept from those after it, so
;; it isn't overtaken for ever (`agent-workspace--steps-plan').  At most
;; `agent-workspace-steps-at-once' run at once.
;;
;; An issue is claimed only as its step starts, so in Beads in progress means
;; at work, or waiting for you.  One look at a time says which start; each then
;; goes on by itself, a WORK of its own.  It looks as the crew starts, as
;; .beads changes (issues-watch.el), as an issue is moved, as a step ends, as
;; the crew resumes.  Paused, it starts none; those going end.
;;
;; Beads is the only record.  Emacs stopped in the middle of steps: their
;; issues are still the coordinator's, in progress, and each step runs again
;; from its start.  A merge made already then has nothing to merge, and passes;
;; a command has to be safe to run twice.
;;
;; A step that fails sends its issue where failed leads, nobody's, why in its
;; notes.  How many times it failed before is counted in the issue's history;
;; after `agent-workspace--steps-returns' of them you're asked instead
;; (coordinator-questions.el).  You're asked too when a merge waits for you:
;; your changed files in its way, files that need your go; when a command broke
;; (an exit status but 0 and 1); when the flow's file, which says what a suite
;; or a command runs, isn't trusted yet.  None of those is a failure.  Meanwhile
;; the issue stays the coordinator's, and holds no repository.  A question
;; isn't kept: after a restart the step runs again, and asks again.
;;
;; A step that takes long isn't stopped by itself, but holds back those that
;; need its repositories: after `agent-workspace-step-limit' you're asked, as it
;; goes on, whether to wait or stop it.  You stop one at any time too, from the
;; flow's pane (S: `agent-workspace-flow-stop').  Stopped, it's no failure:
;; you're asked what now, and what it held is free.
;;
;; "Leave it to me" makes the issue blocked and nobody's: the coordinator
;; doesn't look at it until you set it open again.
;;
;; An issue closed by its step has no more use of its branch: deleted, once
;; no agent works on it, unless it has commits the main branch hasn't.

;;; Code:

(require 'ansi-color)
(require 'cl-lib)
(require 'generator)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-worktree)
(require 'agent-workspace-coordinator)
(require 'agent-workspace-coordinator-questions)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--app "agent-workspace-app")
(declare-function agent-workspace--bd-ask "agent-workspace-issues")
(declare-function agent-workspace--bd-issue "agent-workspace-issues")
(declare-function agent-workspace--flow-bd-read "agent-workspace-flow-prompt")
(declare-function agent-workspace--flow-job "agent-workspace-flows")
(declare-function agent-workspace--flow-move-choices "agent-workspace-flow-move")
(declare-function agent-workspace--flow-move-here "agent-workspace-flow-move")
(declare-function agent-workspace--flow-of "agent-workspace-flows")
(declare-function agent-workspace--flow-place "agent-workspace-flows")
(declare-function agent-workspace--flow-repositories "agent-workspace-flows")
(declare-function agent-workspace--flow-true-folder "agent-workspace-flows")
(declare-function agent-workspace--issue "agent-workspace-issues")
(declare-function agent-workspace--issues-refresh-soon "agent-workspace-issues")
(declare-function agent-workspace--log-write "agent-workspace-log")
(declare-function agent-workspace--beads-watch-update "agent-workspace-issues-watch")
(declare-function agent-workspace--minimap-soon "agent-workspace-minimap")
(declare-function agent-workspace--pulse-duration "agent-workspace-pulse")
(declare-function agent-workspace--unfinished-title "agent-workspace-coordinator-unfinished")
(declare-function agent-workspace-flows "agent-workspace-flows")
(declare-function agent-workspace-issue-flow "agent-workspace-flows")
(declare-function agent-workspace-issues-data "agent-workspace-issues")
(declare-function agent-workspace-paused-p "agent-workspace-pause")
(declare-function agent-workspace-roles "agent-workspace-roles")
(declare-function agent-workspace-room-moved "agent-workspace-room")
(declare-function agent-workspace-room-post "agent-workspace-room")

;; Agent UI's and Agent workflow's.
(declare-function agent-ui-dashboard-trust "agent-ui-dashboards" (file &optional hash))
(declare-function agent-ui-dashboard-trusted-p "agent-ui-dashboards" (file &optional hash))
(declare-function agent-workflow-merge-branch "ext:agent-workflow-merge" (project branch callback &rest keys))
(declare-function agent-workflow-merge-stop "ext:agent-workflow-merge" (merging))

(defcustom agent-workspace-step-limit 60
  "Minutes a merge or a command of a flow runs before you're asked about it.
You keep waiting, and are asked again after as many, or stop it.  It's never
stopped by itself.  Well above what your whole test suite takes.  nil: you
aren't asked."
  :type '(choice (const :tag "Never asked" nil) number)
  :group 'agent-workspace)

(defcustom agent-workspace-steps-at-once 2
  "How many merges and commands of flows run at once in a project, at most.
Only those that hold different repositories do (a step's holds:, in its
flow's file); a command that says none runs alone.  1: one at a time."
  :type 'natnum
  :group 'agent-workspace)

(defconst agent-workspace--steps-timeout (* 365 24 60 60)
  "Seconds Agent workflow lets a merge's suite run: a year, so never its end.
Its own limit would end it, failed, before you're asked.")

(defconst agent-workspace--steps-returns 2
  "How many failures of one step return its issue: at the next, you're asked.")

(defconst agent-workspace--steps-debounce 0.3
  "Seconds after which the coordinator looks: a burst of changes, once.")

(defconst agent-workspace--steps-retry 30
  "Seconds after which bd is asked again, when it failed.")

(defconst agent-workspace--steps-tries 3
  "How many times a move bd fails to make is tried before you're asked.")

(defconst agent-workspace--steps-output 30
  "How many lines of a failed command's output, its last, go in the notes.")

(defconst agent-workspace--steps-logs ".agent-shell/agent-workspace/steps/"
  "Where the output of a step's command goes, in the project: a file each.")

(defvar agent-workspace--steps (make-hash-table :test #'equal)
  "What the coordinator does in each project, by its root: a plist.
:timer and :due, its next look; :look, the one under way, or nil: a work
with no issue; :again, non-nil if something changed during it: it looks
again after; :works, the steps it does, the first begun first, a plist each:
:project, :id, its issue's, and :holds, what it holds
\(`agent-workspace--steps-holds'), then, once it has begun, :job, :title,
:since and :does (merge or run), and
:stop, while its merge or its command runs, a function that stops it, nil if
it's too late, :timer, which asks you once it's long, :question, that
question, open, and :stopped, non-nil once you stopped it;
:go, the branches you agreed to merge though they change .agent-workflow/:
\(ID . COMMIT) each; :trust, the questions about a flow's file not trusted:
\(QUESTION FILE HASH) each; :left, merged branches an agent still has.")

(defun agent-workspace--steps-get (project key)
  "KEY of what the coordinator does in PROJECT."
  (plist-get (gethash (agent-workspace--root project) agent-workspace--steps) key))

(defun agent-workspace--steps-put (project key value)
  "KEY of what the coordinator does in PROJECT set to VALUE."
  (let ((root (agent-workspace--root project)))
    (puthash root (plist-put (gethash root agent-workspace--steps) key value) agent-workspace--steps)))

;; ====== THE STEPS IT DOES ======

(defun agent-workspace--steps-doer (spec)
  "The function that does SPEC, a flow's job, or nil: nothing here does it.
Called with the work at hand and its issue.  A merge needs an Agent workflow
that merges a branch out of a run."
  (pcase (plist-get spec :kind)
    ('run #'agent-workspace--steps-run)
    ((and 'merge (guard (or (fboundp 'agent-workflow-merge-branch)
                            (progn (require 'agent-workflow nil t) (fboundp 'agent-workflow-merge-branch)))))
     #'agent-workspace--steps-merge)))

(defun agent-workspace--steps-p (project)
  "Non-nil if a flow of PROJECT has a step the coordinator does."
  (seq-some (lambda (flow) (seq-some (lambda (job) (agent-workspace--steps-doer (cdr job))) (plist-get (cdr flow) :jobs)))
            (agent-workspace-flows project)))

(defun agent-workspace--steps-at (project issue)
  "The step of ISSUE of PROJECT, if the coordinator does it: (FLOW . JOB).
nil if it's at another, or at none; `unknown' if its flow can't be
followed, its file having errors, say."
  (pcase-let ((`(,flow . ,problem) (agent-workspace--flow-of project (plist-get issue :labels))))
    (if problem 'unknown
      (when-let* ((flow)
                  (job (plist-get (agent-workspace--flow-place project flow (plist-get issue :labels)) :job))
                  ((agent-workspace--steps-doer (agent-workspace--flow-job flow job))))
        (cons flow job)))))

(defun agent-workspace--steps-mine-p (issue)
  "Non-nil if ISSUE is in progress and the coordinator's."
  (and (eq (plist-get issue :status) 'in_progress)
       (equal (plist-get issue :assignee) agent-workspace-coordinator-name)))

(defun agent-workspace--steps-free-p (issue)
  "Non-nil if ISSUE is open and nobody's."
  (and (eq (plist-get issue :status) 'open) (string-empty-p (or (plist-get issue :assignee) ""))))

(defun agent-workspace--steps-stands-p (project issue job)
  "Non-nil if ISSUE of PROJECT is the coordinator's still, at its step JOB."
  (and issue (agent-workspace--steps-mine-p issue)
       (equal job (cdr-safe (agent-workspace--steps-at project issue)))))

(defun agent-workspace-steps-going (project)
  "The issues whose steps the coordinator does now in PROJECT.
The first begun first, a plist each: its :id, its :title, the step's name,
:job, :since, when it began, a `float-time', and :does, what the step is:
merge, or run, a command.  nil if it does none."
  (cl-loop for work in (agent-workspace--steps-get project :works)
           when (plist-get work :since)
           collect (cl-loop for key in '(:id :title :job :since :does) append (list key (plist-get work key)))))

(defun agent-workspace-steps-waiting (project)
  "PROJECT's issues that wait for the coordinator to do their step.
A plist each: :issue, its step's name, :job, and :after, what it waits for:
the ids of the issues that hold a repository it needs, or come before it for
one; `limit', as many steps run as may (`agent-workspace-steps-at-once'); or
nil, it starts in a moment.  :alone, non-nil if its step runs alone.  Those
the coordinator has already first (Emacs stopped in the middle), then the
ready ones, in bd ready's order, as the app last fetched them.  Not those
whose step it does now, nor one it asked you about.  Runs nothing."
  (let* ((data (agent-workspace-issues-data project))
         (out (append (mapcar (lambda (step) (plist-get step :id)) (agent-workspace-steps-going project))
                      (mapcar (lambda (question) (plist-get question :issue)) (agent-workspace--steps-questions project)))))
    (mapcar (pcase-lambda (`(,step . ,after))
              (list :issue (plist-get step :issue) :job (cdr (plist-get step :at)) :after after
                    :alone (eq (plist-get step :holds) t)))
            (agent-workspace--steps-plan
             project
             (agent-workspace--steps-queue
              project
              (append (seq-filter #'agent-workspace--steps-mine-p (plist-get data :doing))
                      (seq-filter (lambda (issue) (member (plist-get issue :assignee) '(nil ""))) (plist-get data :ready)))
              out)))))

;; ====== WHAT EACH HOLDS, AND WHICH MAY START ======

(defun agent-workspace--steps-most ()
  "How many steps run at once in a project, at most: 1 at least."
  (max 1 agent-workspace-steps-at-once))

(defun agent-workspace--steps-holds (project spec)
  "The repositories that SPEC, a job of a flow of PROJECT, holds as it runs.
Their true folders; t, all there are: it runs alone.  A merge holds
PROJECT's own too.  A name that no role's repositories have any more, or
several do, could be any: alone."
  (let ((merge (eq (plist-get spec :kind) 'merge))
        (names (plist-get spec :holds)))
    (if (not (or merge names)) t
      (let* ((repositories (and names (agent-workspace--flow-repositories project)))
             (folders (mapcar (lambda (name)
                                (if (equal name "project") (agent-workspace--flow-true-folder project)
                                  (pcase (cdr (assoc name repositories))
                                    (`(,folder) folder))))
                              (if merge (cons "project" names) names))))
        (if (memq nil folders) t (seq-uniq folders))))))

(defun agent-workspace--steps-clash-p (holds others)
  "Non-nil if a step that HOLDS and one that holds OTHERS can't run together."
  (or (eq holds t) (eq others t) (seq-intersection holds others)))

(defun agent-workspace--steps-queue (project issues out)
  "ISSUES of PROJECT at a step the coordinator does, but those whose id is OUT.
In their order, each once, a plist each: :id, :issue, :at, its (FLOW . JOB),
and :holds."
  (let ((seen (copy-sequence out)))
    (cl-loop for issue in issues
             for id = (plist-get issue :id)
             for at = (and (not (member id seen)) (agent-workspace--steps-at project issue))
             when (consp at)
             collect (progn (push id seen)
                            (list :id id :issue issue :at at
                                  :holds (agent-workspace--steps-holds
                                          project (agent-workspace--flow-job (car at) (cdr at))))))))

(defun agent-workspace--steps-plan (project queue)
  "What each step of QUEUE waits for in PROJECT: ((STEP . AFTER)...).
QUEUE: as `agent-workspace--steps-queue' gives it.  AFTER: nil, it may start
now, with those that start before it here; the ids of the steps going that
hold what it needs, else of the first before it that waits for that; or
`limit'.  One that waits keeps what it holds from those after it."
  (let* ((going (mapcar (lambda (work) (cons (plist-get work :id) (plist-get work :holds)))
                        (agent-workspace--steps-get project :works)))
         (waiting nil))
    (cl-loop
     for step in queue
     for (id holds) = (list (plist-get step :id) (plist-get step :holds))
     collect
     (cons step
           ;; Its issue being claimed: it has its place already.
           (unless (assoc id going)
             (cl-flet ((clashing (steps)
                         (cl-loop for (other . others) in steps
                                  when (agent-workspace--steps-clash-p holds others) collect other)))
               (let ((after (or (clashing going)
                                (take 1 (clashing (reverse waiting)))
                                (and (>= (length going) (agent-workspace--steps-most)) 'limit))))
                 (if after (push (cons id holds) waiting)
                   (setq going (append going (list (cons id holds)))))
                 after)))))))

;; ====== WHEN IT LOOKS ======

(defun agent-workspace--steps-soon (project &optional seconds)
  "The coordinator looks for a step to do in PROJECT soon.
In SECONDS (default `agent-workspace--steps-debounce'), or at the look
already due, the first of the two.  Nothing if no flow has such a step."
  (when (and (or (agent-workspace-agents project) (agent-workspace--app project))
             (agent-workspace--steps-p project))
    (let* ((seconds (or seconds agent-workspace--steps-debounce))
           (due (+ (float-time) seconds))
           (timer (agent-workspace--steps-get project :timer)))
      (when (or (not timer) (< due (agent-workspace--steps-get project :due)))
        (when timer (cancel-timer timer))
        (agent-workspace--steps-put project :due due)
        (agent-workspace--steps-put
         project :timer (run-at-time seconds nil #'agent-workspace--steps-look (agent-workspace--root project)))))))

(defun agent-workspace--steps-changed-h (agent what)
  "AGENT's WHAT changed: made, or started again with its crew.
The issues its project's steps wait with are looked for, and watched.  In
`agent-workspace-change-functions'."
  (when (eq what 'created)
    (let ((project (agent-workspace-agent-project agent)))
      (when (agent-workspace--steps-p project)
        (agent-workspace--steps-soon project)
        (agent-workspace--beads-watch-update project)))))

(defun agent-workspace--steps-closing-h (project)
  "PROJECT's crew closing: the steps it does are stopped, all of them.
Their issues stay the coordinator's, in progress: done again as the crew
starts.  In `agent-workspace-closing-functions'."
  (when-let* ((timer (agent-workspace--steps-get project :timer)))
    (cancel-timer timer))
  (let* ((works (agent-workspace--steps-get project :works))
         (stops (delq nil (mapcar (lambda (work) (plist-get work :stop)) works))))
    (mapc #'agent-workspace--steps-ran works)
    ;; Forgotten first: what stopping them says is of no work any more.
    (remhash (agent-workspace--root project) agent-workspace--steps)
    (dolist (stop stops)
      ;; One that can't be stopped keeps no other going.
      (with-demoted-errors "The coordinator's step, not stopped: %S" (funcall stop))))
  (dolist (question (agent-workspace--steps-questions project))
    (agent-workspace--question-close question)))

;; ====== THE WORK AT HAND ======

(defun agent-workspace--steps-on-p (work)
  "Non-nil if WORK isn't over: its project's look, or a step it does."
  (let ((project (plist-get work :project)))
    (or (eq work (agent-workspace--steps-get project :look))
        (memq work (agent-workspace--steps-get project :works)))))

(defun agent-workspace--steps-work (project id)
  "The step that the coordinator does of issue ID of PROJECT, or nil."
  (seq-find (lambda (work) (equal (plist-get work :id) id)) (agent-workspace--steps-get project :works)))

(defun agent-workspace--steps-call (work function &rest args)
  "FUNCTION called with ARGS for WORK, unless WORK is over.
Called by processes' sentinels: an error there would leave WORK going, and
the issues that need what it holds waiting.  So it ends it."
  (when (agent-workspace--steps-on-p work)
    (condition-case err
        (apply function args)
      (error
       (let ((why (error-message-string err)))
         (message "The coordinator, on %s: %s" (or (plist-get work :id) "its next step") why)
         (condition-case nil
             (if (plist-get work :since)
                 (agent-workspace--steps-broken work why)
               (agent-workspace--steps-over work agent-workspace--steps-retry))
           (error (agent-workspace--steps-over work agent-workspace--steps-retry))))))))

(defun agent-workspace--steps-bd (work args then)
  "Bd run with ARGS for WORK, as the coordinator, in the background.
THEN called with its result (`agent-workspace--bd-ask')."
  (agent-workspace--bd-ask (plist-get work :project) agent-workspace-coordinator-name args
                           (lambda (result) (agent-workspace--steps-call work then result))))

(defun agent-workspace--steps-over (work &optional seconds)
  "WORK is over: the next is looked for, in SECONDS (default: soon).
SECONDS `none', of a look: once something changes.  What a step held is
free."
  (let* ((project (plist-get work :project))
         (look (eq work (agent-workspace--steps-get project :look)))
         (again (and look (agent-workspace--steps-get project :again))))
    (when (agent-workspace--steps-on-p work)
      (if look
          (progn (agent-workspace--steps-put project :look nil)
                 (agent-workspace--steps-put project :again nil))
        (agent-workspace--steps-ran work)
        (agent-workspace--steps-put project :works (remq work (agent-workspace--steps-get project :works)))
        (when (plist-get work :since) (agent-workspace--steps-drawn project)))
      (cond ((or again (null seconds)) (agent-workspace--steps-soon project))
            ((numberp seconds) (agent-workspace--steps-soon project seconds))))))

(defun agent-workspace--steps-drawn (project)
  "PROJECT's steps at work changed: its issue list and its minimap drawn again."
  (agent-workspace--issues-refresh-soon project nil 0)
  (agent-workspace--minimap-soon project))

(defun agent-workspace--steps-say (project id job state text)
  "Say TEXT, of issue ID of PROJECT at its step JOB, in the room and the log.
STATE: started, done, failed or asked."
  ;; What it asks is a line of the room's already, with its answers.
  (unless (equal state "asked")
    (agent-workspace-room-post project :kind 'issue :agent agent-workspace-coordinator-name :issue-id id :text text))
  (agent-workspace--log-write project (list :kind 'step :agent agent-workspace-coordinator-name :issue id
                                            :step job :does (plist-get (agent-workspace--steps-work project id) :does)
                                            :state state :why text)))

;; ====== THE NEXT ONES ======

(defun agent-workspace--steps-full-p (project)
  "Non-nil if no step could start in PROJECT now, whatever it holds.
As many go as may, or one that runs alone does."
  (let ((works (agent-workspace--steps-get project :works)))
    (or (>= (length works) (agent-workspace--steps-most))
        (seq-some (lambda (work) (eq (plist-get work :holds) t)) works))))

(defun agent-workspace--steps-look (project)
  "Look for the issues of PROJECT whose step the coordinator starts now.
Its own first (Emacs stopped in the middle, or you answered), then the
ready ones.  Looking already: again, once that's over.  None could start:
not before a step that goes is over, which looks."
  (agent-workspace--steps-put project :timer nil)
  (cond
   ((agent-workspace--steps-get project :look) (agent-workspace--steps-put project :again t))
   ((and (or (agent-workspace-agents project) (agent-workspace--app project))
         (not (agent-workspace-paused-p project))
         (not (agent-workspace--steps-full-p project))
         (agent-workspace--steps-p project)
         ;; Its crew runs in another Emacs: that one's coordinator does it.
         (not (agent-workspace--crew-lock-holder project)))
    ;; What bd lists is of now.  A step that ends meanwhile, or asks you, is
    ;; there as it was: its issue isn't this look's.
    (let ((look (list :project project
                      :going (mapcar (lambda (work) (plist-get work :id)) (agent-workspace--steps-get project :works))
                      :questions (agent-workspace--steps-questions project))))
      (agent-workspace--steps-put project :look look)
      (agent-workspace--steps-put project :again nil)
      (agent-workspace--steps-bd look '("list" "--json" "--limit" "0")
                                 (lambda (result) (agent-workspace--steps-found look result)))))))

(defun agent-workspace--steps-out (project)
  "The ids of PROJECT's issues that no look starts.
Those whose step goes, and those the coordinator asked you about."
  (append (mapcar (lambda (work) (plist-get work :id)) (agent-workspace--steps-get project :works))
          (mapcar (lambda (question) (plist-get question :issue)) (agent-workspace--steps-questions project))))

(defun agent-workspace--steps-found (look result)
  "The issues bd's RESULT lists: which steps LOOK's project starts now."
  (let ((read (agent-workspace--flow-bd-read result))
        (project (plist-get look :project)))
    (cond
     ((null result) (agent-workspace--steps-over look 'none))
     ((eq read 'error) (agent-workspace--steps-over look agent-workspace--steps-retry))
     (t
      (agent-workspace--steps-questions-look project (mapcar #'agent-workspace--issue read) (plist-get look :questions))
      (let* ((issues (mapcar #'agent-workspace--issue read))
             (out (append (plist-get look :going) (agent-workspace--steps-out project)))
             (mine (seq-filter (lambda (issue) (and (agent-workspace--steps-mine-p issue)
                                                    (not (member (plist-get issue :id) out))))
                               issues))
             ;; Moved by hand to a step it doesn't do: whoever does takes it.
             (moved (seq-find (lambda (issue) (null (agent-workspace--steps-at project issue))) mine)))
        (cond
         (moved
          (agent-workspace-coordinator-give-back
           project agent-workspace-coordinator-name (plist-get moved :id)
           (lambda (given)
             (agent-workspace--steps-call
              look (lambda () (agent-workspace--steps-over
                               look (if (memql (car-safe given) '(0 13)) nil agent-workspace--steps-retry)))))))
         ((seq-some (lambda (issue) (and (agent-workspace--steps-free-p issue)
                                         (consp (agent-workspace--steps-at project issue))))
                    issues)
          (agent-workspace--steps-bd look '("ready" "--json" "--limit" "0")
                                     (lambda (ready) (agent-workspace--steps-ready look mine ready))))
         (t (agent-workspace--steps-start look mine))))))))

(defun agent-workspace--steps-ready (look mine result)
  "The steps of MINE and of bd's ready issues, RESULT, that LOOK starts.
MINE: the coordinator's own.  One that another issue blocks isn't ready: it
waits, and keeps no place."
  (let ((read (agent-workspace--flow-bd-read result)))
    (if (eq read 'error)
        (agent-workspace--steps-over look agent-workspace--steps-retry)
      (agent-workspace--steps-start
       look (append mine (seq-filter #'agent-workspace--steps-free-p (mapcar #'agent-workspace--issue read)))))))

(defun agent-workspace--steps-start (look issues)
  "Start the steps of ISSUES, in their order, that may start now: LOOK is over.
Each a work of its own from here, which has what it holds before bd is
asked for its issue."
  (let* ((project (plist-get look :project))
         (works (unless (agent-workspace-paused-p project)
                  (cl-loop for (step . after) in (agent-workspace--steps-plan
                                                  project (agent-workspace--steps-queue
                                                           project issues (agent-workspace--steps-out project)))
                           unless after
                           collect (cons (list :project project :id (plist-get step :id) :holds (plist-get step :holds))
                                         (plist-get step :issue))))))
    (agent-workspace--steps-put project :works (append (agent-workspace--steps-get project :works) (mapcar #'car works)))
    (agent-workspace--steps-over look 'none)
    (pcase-dolist (`(,work . ,issue) works)
      (agent-workspace--steps-call work (if (agent-workspace--steps-mine-p issue) #'agent-workspace--steps-begin
                                          #'agent-workspace--steps-claim)
                                   work issue))))

(defun agent-workspace--steps-claim (work issue)
  "ISSUE, a ready one, claimed for the coordinator, then its step, for WORK."
  (agent-workspace-coordinator-claim
   (plist-get work :project) (plist-get issue :id)
   (lambda (claimed)
     (agent-workspace--steps-call
      work (lambda ()
             (pcase claimed
               (`(0 . ,_) (agent-workspace--steps-begin work issue))
               ;; Another's since: the next one.
               (`(13 . ,_) (agent-workspace--steps-over work))
               (_ (agent-workspace--steps-over work agent-workspace--steps-retry))))))))

(defun agent-workspace--steps-begin (work issue)
  "ISSUE, the coordinator's, read again, then its step done, for WORK.
Its labels may have changed since it was listed: bd's guards don't cover
them.  At a step that holds something else then, it waits its turn as the
coordinator's own: WORK is over."
  (agent-workspace--steps-bd
   work (list "show" (plist-get issue :id) "--json")
   (lambda (result)
     (let* ((project (plist-get work :project))
            (alist (agent-workspace--bd-issue result))
            (issue (and alist (agent-workspace--issue alist)))
            (at (and issue (agent-workspace--steps-mine-p issue) (agent-workspace--steps-at project issue)))
            (spec (and (consp at) (agent-workspace--flow-job (car at) (cdr at)))))
       (cond
        ((not issue) (agent-workspace--steps-over work agent-workspace--steps-retry))
        ((not (and spec (equal (agent-workspace--steps-holds project spec) (plist-get work :holds))))
         (agent-workspace--steps-over work))
        (t
         (cl-loop for (key value) on (list :job (cdr at) :since (float-time)
                                           :title (agent-workspace--unfinished-title issue)
                                           :does (plist-get spec :kind))
                  by #'cddr do (plist-put work key value))
         (agent-workspace--steps-drawn project)
         (funcall (agent-workspace--steps-doer spec) work issue)))))))

;; ====== ITS OUTCOME ======

(defun agent-workspace--steps-read (project id job then)
  "Issue ID of PROJECT, at its step JOB, read from bd with its history.
THEN called with STATE, ISSUE and EVENTS.  STATE: ok; changed, it isn't the
coordinator's at JOB any more; or failed, ISSUE then why."
  (cl-labels ((ask (args next) (agent-workspace--bd-ask project agent-workspace-coordinator-name args next)))
    (ask (list "show" id "--json")
         (lambda (shown)
           (let* ((alist (agent-workspace--bd-issue shown))
                  (issue (and alist (agent-workspace--issue alist))))
             (cond
              ((not issue) (funcall then 'failed (agent-workspace--coordinator-failed shown) nil))
              ((not (agent-workspace--steps-stands-p project issue job)) (funcall then 'changed issue nil))
              (t (ask (list "history" id "--events" "--json")
                      (lambda (history)
                        (let ((events (agent-workspace--flow-bd-read history)))
                          (if (consp events)
                              (funcall then 'ok issue events)
                            (funcall then 'failed (agent-workspace--coordinator-failed history) nil))))))))))))

(defun agent-workspace--steps-failures (project issue events job)
  "How many times JOB failed for ISSUE of PROJECT before now, by EVENTS."
  (seq-count (lambda (step)
               (let ((outcomes (plist-get step :outcomes)))
                 ;; Leading where done does too, it isn't told from it.
                 (and (equal (plist-get step :job) job) (member "failed" outcomes) (not (member "done" outcomes)))))
             (plist-get (agent-workspace-issue-flow project issue :events events) :steps)))

(defun agent-workspace--steps-choices (project issue job outcome)
  "Where OUTCOME of ISSUE of PROJECT at its step JOB may lead.
Those of `agent-workspace--flow-move-choices' the coordinator can follow:
not one to another flow, which needs an issue filed."
  (seq-filter (lambda (choice) (and (equal (plist-get choice :outcome) outcome)
                                    (memq (plist-get choice :does) '(on back end))))
              (agent-workspace--flow-move-choices (car (agent-workspace--steps-at project issue)) job)))

(defun agent-workspace--steps-to (choice)
  "The step CHOICE leads to, nil if it closes the issue."
  (and (memq (plist-get choice :does) '(on back)) (plist-get choice :to)))

(defun agent-workspace--steps-make (project issue events outcome to notes then)
  "ISSUE of PROJECT, with EVENTS, moved on by OUTCOME of its step, to TO.
Why in NOTES.  Said once it's moved; THEN called with what became of it, as
`agent-workspace-coordinator-make' gives it."
  (agent-workspace-coordinator-make
   (agent-workspace-coordinator-work-out project issue outcome :to to :notes notes :events events
                                         :by agent-workspace-coordinator-name)
   (lambda (made)
     (when (eq (plist-get made :state) 'moved)
       (agent-workspace-coordinator-say (plist-get made :move)))
     (funcall then made))))

(defun agent-workspace--steps-end (work outcome notes &optional branch tries)
  "WORK's step ended with OUTCOME, done or failed; NOTES say what it did.
Its issue moves on; you're asked when the flow alone doesn't say where, or
it failed too often.  BRANCH, merged, is removed if that closed the issue.
TRIES: how many are left, bd failing."
  (pcase-let* (((map :project :id :job) work)
               (tries (or tries agent-workspace--steps-tries))
               (again (lambda (why)
                        (if (> tries 1)
                            (run-at-time agent-workspace--steps-retry nil #'agent-workspace--steps-call work
                                         #'agent-workspace--steps-end work outcome notes branch (1- tries))
                          (agent-workspace--steps-broken
                           work (format "its step's outcome is %s, but %s can't be moved on: %s" outcome id why))))))
    (agent-workspace--steps-read
     project id job
     (lambda (state issue events)
       (agent-workspace--steps-call
        work
        (lambda ()
          (pcase state
            ('failed (funcall again issue))
            ;; Someone else moved it: their change counts.
            ('changed (agent-workspace--steps-over work))
            (_
             (let ((choices (agent-workspace--steps-choices project issue job outcome))
                   (failures (if (equal outcome "failed")
                                 (agent-workspace--steps-failures project issue events job)
                               0)))
               (if (or (/= (length choices) 1) (>= failures agent-workspace--steps-returns))
                   (agent-workspace--steps-which work outcome notes choices (1+ failures) branch)
                 (agent-workspace--steps-make
                  project issue events outcome (agent-workspace--steps-to (car choices)) notes
                  (lambda (made)
                    (agent-workspace--steps-call
                     work
                     (lambda ()
                       (pcase (plist-get made :state)
                         ('moved (agent-workspace--steps-merged project (plist-get made :move) branch)
                                 (agent-workspace--steps-over work))
                         ('changed (agent-workspace--steps-over work))
                         (_ (funcall again (plist-get made :why))))))))))))))))))

(defun agent-workspace--steps-which (work outcome notes choices times branch)
  "Ask you where WORK's issue goes: its step ended with OUTCOME, as NOTES say.
CHOICES: where OUTCOME may lead.  TIMES: which failure of the step it is.
BRANCH: as `agent-workspace--steps-end' takes it."
  (pcase-let* (((map :project :id :job :title) work)
               (failed (equal outcome "failed")))
    (agent-workspace--steps-ask
     work
     (concat (format "%s, at %s: " title job)
             (if (and failed (> times agent-workspace--steps-returns))
                 (format "it failed %d times. " times)
               "")
             notes
             (cond ((null choices) (format "\n\nIts flow says no step it goes to when it's %s." outcome))
                   ((and (cdr choices) (<= times agent-workspace--steps-returns))
                    (format "\n\nIts flow gives several steps for %s." outcome)))
             "\n\nWhat now?")
     (append
      (when failed (list (agent-workspace--steps-again-answer project)))
      (mapcar
       (lambda (choice)
         (let ((to (agent-workspace--steps-to choice)))
           (list :label (cond ((not to) "Close it")
                              ((cdr choices) (format "%s to %s" (if failed "Return it" "On") to))
                              (failed "Return it anyway")
                              (t (format "On to %s" to)))
                 :help (if to (format "%s goes to %s, as %s leads there" id to outcome)
                         (format "%s is closed, as %s leads there" id outcome))
                 :do (lambda (end) (agent-workspace--steps-follow project id job outcome to notes branch end)))))
       choices)
      (list (agent-workspace--steps-leave-answer project id job notes))))))

(defun agent-workspace--steps-follow (project id job outcome to notes branch end)
  "Issue ID of PROJECT moved on from its step JOB by OUTCOME, to TO: your answer.
NOTES and BRANCH: as `agent-workspace--steps-end' takes them.  END called
with nil, or with why it wasn't moved."
  (cl-flet ((safely (function)
              ;; Run by bd's sentinel: an error would leave it answering.
              (condition-case err (funcall function)
                (error (funcall end (error-message-string err))))))
    (agent-workspace--steps-read
     project id job
     (lambda (state issue events)
       (safely
        (lambda ()
          (pcase state
            ('failed (funcall end issue))
            ('changed (agent-workspace--issues-refresh-soon project nil 0)
                      (funcall end (format "%s isn't as it was when this was asked: it moved meanwhile" id)))
            (_ (agent-workspace--steps-make
                project issue events outcome to notes
                (lambda (made)
                  (safely
                   (lambda ()
                     (agent-workspace--issues-refresh-soon project nil 0)
                     (when (eq (plist-get made :state) 'moved)
                       (agent-workspace--steps-merged project (plist-get made :move) branch))
                     (funcall end (plist-get made :why))))))))))))))

;; ====== YOU'RE ASKED ======

(defun agent-workspace--steps-questions (project)
  "The coordinator's questions to you about PROJECT's steps, open."
  (seq-filter (lambda (question) (equal (plist-get question :agent) agent-workspace-coordinator-name))
              (agent-workspace-questions project)))

(defun agent-workspace--steps-questions-look (project issues questions)
  "PROJECT's steps' questions that no longer hold, by ISSUES, closed.
The issue moved, or its flow's file is trusted now: its step runs.
QUESTIONS: those open as ISSUES were listed.  One asked since stays."
  (let ((trust nil))
    (dolist (question (agent-workspace--steps-questions project))
      (let ((asked (assq question (agent-workspace--steps-get project :trust)))
            (issue (seq-find (lambda (issue) (equal (plist-get issue :id) (plist-get question :issue))) issues)))
        (cond ((or (plist-get question :answering) (not (memq question questions))))
              ((or (not (funcall (plist-get question :stands) issue))
                   (and asked (agent-ui-dashboard-trusted-p (nth 1 asked) (nth 2 asked))))
               (agent-workspace--question-close question)
               (setq asked nil)))
        (when asked (push asked trust))))
    (agent-workspace--steps-put project :trust trust)))

(defun agent-workspace--steps-ask (work text answers)
  "Ask you TEXT, with ANSWERS, of WORK's issue: WORK is over till you answer.
The issue stays the coordinator's meanwhile.  Return the question."
  (pcase-let (((map :project :id :job) work))
    (agent-workspace--steps-say project id job "asked" text)
    (prog1 (agent-workspace-question-open
            project text answers :issue id :agent agent-workspace-coordinator-name
            :stands (lambda (issue) (agent-workspace--steps-stands-p project issue job)))
      (agent-workspace--steps-over work))))

(defun agent-workspace--steps-again-answer (project &optional label help before)
  "The answer that runs the step asked about again, in PROJECT, from its start.
LABEL and HELP: its own.  BEFORE, a function, is called first: why it
can't be, or nil."
  (list :label (or label "Try again") :help (or help "Its step runs again, from its start")
        :do (lambda (end)
              (let ((why (and before (funcall before))))
                (funcall end why)
                (unless why (agent-workspace--steps-soon project))))))

(defun agent-workspace--steps-leave-answer (project id job why)
  "The answer that leaves issue ID of PROJECT, at its step JOB, to you.
Blocked, nobody's, WHY in its notes."
  (list :label "Leave it to me"
        :help (format "%s is blocked and nobody's, at %s: set it open, and its step runs again" id job)
        :do (lambda (end)
              (agent-workspace-coordinator-give-back
               project agent-workspace-coordinator-name id
               (lambda (result)
                 (pcase result
                   (`(0 . ,_)
                    (agent-workspace-room-moved project id :status 'blocked :assignee "")
                    (agent-workspace--steps-say project id job "left" (format "left %s, at %s, to you" id job))
                    (agent-workspace--issues-refresh-soon project nil 0)
                    (funcall end nil)
                    (agent-workspace--steps-soon project))
                   (`(13 . ,_) (funcall end (format "%s isn't as it was when this was asked: it moved meanwhile" id)))
                   (_ (funcall end (agent-workspace--coordinator-failed result)))))
               "blocked" (format "Left to the user, at %s: %s" job why)))))

(defun agent-workspace--steps-broken (work why)
  "WORK's step couldn't be done, WHY in words: you're asked, no failure counted."
  (pcase-let (((map :project :id :job :title) work))
    (agent-workspace--steps-ask
     work (format "%s, at %s: %s. What now?" title job (string-trim-right why "[. \n]+"))
     (list (agent-workspace--steps-again-answer project)
           (agent-workspace--steps-leave-answer project id job why)))))

;; ====== TOO LONG, OR STOPPED ======

(defun agent-workspace--steps-running (work stop)
  "WORK's merge or command runs: STOP, a function, stops it.
STOP returns nil if it's too late to.  You're asked once it's long
\(`agent-workspace-step-limit')."
  (plist-put work :stop stop)
  (agent-workspace--steps-wait work))

(defun agent-workspace--steps-wait (work)
  "Ask you about WORK's step in `agent-workspace-step-limit', if it still runs."
  (when agent-workspace-step-limit
    (plist-put work :timer (run-at-time (* 60 agent-workspace-step-limit) nil #'agent-workspace--steps-long work))))

(defun agent-workspace--steps-ran (work)
  "WORK's step runs no more: it can't be stopped, nor are you asked to.
Nothing if it didn't run, or WORK is nil."
  (when-let* ((timer (plist-get work :timer)))
    (cancel-timer timer)
    (plist-put work :timer nil))
  (when (plist-get work :stop)
    (plist-put work :stop nil))
  (when-let* ((question (plist-get work :question)))
    (plist-put work :question nil)
    (agent-workspace--question-close question)))

(defun agent-workspace--steps-took (work)
  "How long WORK's step has run: \"1h 4m\"."
  (agent-workspace--pulse-duration (- (float-time) (plist-get work :since))))

(defun agent-workspace--steps-long (work)
  "WORK's step has run for long: you're asked whether to stop it.
It goes on meanwhile, and the question closes once it ends."
  (plist-put work :timer nil)
  (when (and (agent-workspace--steps-on-p work) (plist-get work :stop))
    (pcase-let* (((map :project :id :job :title :holds) work)
                 (text (format "%s, at %s: it has run for %s, and the steps %s wait. Keep waiting, or stop it?"
                               title job (agent-workspace--steps-took work)
                               (if (eq holds t) "after it"
                                 (format "that need %s"
                                         (mapconcat (lambda (dir) (file-name-nondirectory (directory-file-name dir)))
                                                    holds " or "))))))
      (agent-workspace--steps-say project id job "asked" text)
      (plist-put
       work :question
       (agent-workspace-question-open
        project text
        (list (list :label "Keep waiting"
                    :help (if agent-workspace-step-limit
                              (format "You're asked again in %s"
                                      (agent-workspace--pulse-duration (* 60 agent-workspace-step-limit)))
                            "It goes on, and you aren't asked again")
                    :do (lambda (end)
                          (plist-put work :question nil)
                          (agent-workspace--steps-wait work)
                          (funcall end nil)))
              (list :label "Stop it" :help "It ends, no failure counted, and you're asked what now"
                    :do (lambda (end) (funcall end (agent-workspace--steps-stop work)))))
        :issue id :agent agent-workspace-coordinator-name
        ;; Its issue moved by hand, it runs all the same, the others waiting.
        :stands (lambda (_) (agent-workspace--steps-on-p work)))))))

(defun agent-workspace--steps-stop (work)
  "Stop WORK's merge or command: nil, or why it can't be, a string.
Once it has ended, you're asked what now."
  (let ((stop (plist-get work :stop)))
    (cond
     ((not (and stop (agent-workspace--steps-on-p work)))
      (format "%s's step isn't running" (plist-get work :id)))
     ((funcall stop)
      (plist-put work :stopped t)
      (agent-workspace--steps-ran work)
      nil)
     (t "it's too late: it's ending by itself"))))

(defun agent-workspace-flow-stop ()
  "Stop the merge or the command that runs for the issue here (S).
In the flow's pane, the issue list and the reader.  You confirm it.  Those
of other issues go on.  It's no failure: the issue stays at its step, and
you're asked what now.  A user error, nothing stopped: none runs for it, or
it's too late, its merge being made."
  (interactive)
  (pcase-let* ((`(,project . ,id) (agent-workspace--flow-move-here))
               (work (agent-workspace--steps-work project id)))
    (unless (plist-get work :stop)
      (user-error "No merge or command runs for %s" id))
    (when (y-or-n-p (format "Stop %s at %s, running for %s? " id (plist-get work :job) (agent-workspace--steps-took work)))
      (when-let* ((why (agent-workspace--steps-stop work)))
        (user-error "%s not stopped: %s" id why))
      (message "%s stopped at %s: the Activity panel asks what now" id (plist-get work :job)))))

;; ====== WHAT IT RUNS, TRUSTED ======

(defun agent-workspace--steps-hash (file)
  "FILE's content's sha256, as Agent UI's trust has it, or nil."
  (when (and file (file-readable-p file))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (secure-hash 'sha256 (current-buffer)))))

(defun agent-workspace--steps-command (work issue)
  "What WORK's step, where ISSUE is, runs: (COMMAND FILE HASH TRUSTED).
COMMAND: a merge's suite, or a run's command.  FILE: its flow's, HASH its
content's.  Hashed before the flow is read: one that changes in between
isn't the one trusted.  No COMMAND: trusted."
  (pcase-let* ((project (plist-get work :project))
               (file (plist-get (car (agent-workspace--steps-at project issue)) :file))
               (hash (agent-workspace--steps-hash file))
               (`(,flow . ,job) (agent-workspace--steps-at project issue))
               (spec (agent-workspace--flow-job flow job))
               (command (or (plist-get spec :suite) (plist-get spec :command))))
    (list command file hash
          (or (not command) (and hash (agent-ui-dashboard-trusted-p file hash) t)))))

(defun agent-workspace--steps-trust-ask (work command file hash)
  "Ask you whether COMMAND, what WORK's step runs, may run.
FILE, its flow's, has the content HASH: a yes lets that content run, no
other."
  (pcase-let* (((map :project :id :job :title) work)
               (where (if file (file-relative-name file project) "its flow's file"))
               (question
                (agent-workspace--steps-ask
                 work
                 (format "%s, at %s: it runs a command that you haven't let run yet, from %s:\n\n%s\n\nRun it?"
                         title job where (string-trim command))
                 (list (agent-workspace--steps-again-answer
                        project "Run it" (format "%s is trusted as it is now; changed, you're asked again" where)
                        (lambda ()
                          (if (not (and hash (equal hash (agent-workspace--steps-hash file))))
                              (format "%s changed since this was asked" where)
                            (agent-ui-dashboard-trust file hash)
                            nil)))
                       (agent-workspace--steps-leave-answer project id job (format "%s isn't trusted" where))))))
    (when hash
      (agent-workspace--steps-put project :trust (cons (list question file hash)
                                                       (agent-workspace--steps-get project :trust))))))

;; ====== A MERGE ======

(iter-defun agent-workspace--steps-branch-steps (project issue)
  "The steps finding the branch ISSUE of PROJECT has: (BRANCH . COMMIT), or nil."
  (let* ((branch (iter-yield-from (agent-workspace--issue-branch-there-steps
                                   project (plist-get issue :id) (plist-get issue :type) (plist-get issue :title))))
         (commit (iter-yield (list :in project "rev-parse" "--verify" "--quiet" (concat "refs/heads/" branch)))))
    (when (eql 0 (car commit))
      (cons branch (cdr commit)))))

(defun agent-workspace--steps-merge (work issue)
  "Merge ISSUE's branch, for WORK, whose step is a merge.
Its suite's file not trusted yet: you're asked first.  No branch: nothing
to merge, done."
  (pcase-let ((`(,suite ,file ,hash ,trusted) (agent-workspace--steps-command work issue))
              ((map :project :id) work))
    (if (not trusted)
        (agent-workspace--steps-trust-ask work suite file hash)
      (agent-workspace--git-go
       (agent-workspace--steps-branch-steps project issue) project
       (lambda (why found)
         (agent-workspace--steps-call
          work
          (lambda ()
            (cond
             (why (agent-workspace--steps-broken work (format "its branch can't be looked for: %s" why)))
             ((not found)
              (agent-workspace--steps-done work (format "%s has no branch: nothing to merge" id)))
             (t (agent-workspace--steps-merge-go work (car found) (cdr found) suite))))))))))

(defun agent-workspace--steps-merge-go (work branch commit suite)
  "Merge BRANCH, at COMMIT, for WORK: SUITE, or nil, run on the merge first.
Your go to what it changes of .agent-workflow/ is of that COMMIT alone."
  (pcase-let* (((map :project :id :job) work)
               (go (equal commit (cdr (assoc id (agent-workspace--steps-get project :go))))))
    (agent-workspace--steps-say project id job "started"
                                (format "merging %s, for %s%s" branch id
                                        (if suite (format ", once this passes: %s" (agent-workspace--steps-line suite)) "")))
    (let ((merging (agent-workflow-merge-branch
                    project branch
                    (lambda (result)
                      (agent-workspace--steps-call work #'agent-workspace--steps-merge-over work commit suite
                                                   (append result (list :branch branch))))
                    :suite suite :name id :go go :timeout agent-workspace--steps-timeout)))
      (agent-workspace--steps-running work (lambda () (agent-workflow-merge-stop merging))))))

(defun agent-workspace--steps-merge-over (work commit suite over)
  "WORK's merge is OVER: its result, as `agent-workflow-merge-branch' has it.
COMMIT: its branch's; SUITE: its suite, or nil."
  (agent-workspace--steps-ran work)
  (pcase-let* (((map :project :id :job :title) work)
               ((map :result :branch :into :files :why) over)
               (into (or into "the main branch"))
               (files (string-join files ", ")))
    (pcase result
      ('merged
       (agent-workspace--steps-done
        work (format "Merged %s into %s (%s)" branch into
                     (truncate-string-to-width (or (plist-get over :commit) "") 10))
        branch))
      ('nothing (agent-workspace--steps-done work (format "%s has all of %s: nothing to merge" into branch) branch))
      ('conflict
       (agent-workspace--steps-failed
        work (format "%s conflicts with %s in %s" branch into files)
        (format "%s conflicts with %s in %s. Nothing was merged: merge %s into the branch, and mend them there."
                branch into files into)))
      ('suite-failed
       (pcase-let ((`(,said . ,notes) (agent-workspace--steps-suite-told branch into suite over)))
         (agent-workspace--steps-failed work said notes)))
      ('waiting
       (agent-workspace--steps-ask
        work (format "%s, at %s: %s can't be merged into %s yet: %s%s. What now?" title job branch into
                     (string-trim-right (or why "it waits for you") "[. \n]+")
                     (if (string-empty-p files) "" (format " (%s)" files)))
        (list (agent-workspace--steps-again-answer project)
              (agent-workspace--steps-leave-answer project id job (format "%s waits: %s" branch (or why files))))))
      ('needs-go (agent-workspace--steps-go-ask work branch commit files))
      ('stopped (agent-workspace--steps-broken work (format "stopped after %s, nothing was merged"
                                                            (agent-workspace--steps-took work))))
      (_ (agent-workspace--steps-broken work (format "%s wasn't merged: %s" branch (or why "no reason given")))))))

(defun agent-workspace--steps-go-ask (work branch commit files)
  "Ask you whether BRANCH, at COMMIT, may change FILES of .agent-workflow/.
FILES: their names, in a string.  For WORK."
  (pcase-let* (((map :project :id :job :title) work)
               (why (format "%s changes what the project's workflows run (%s)" branch files))
               (notes (format "%s: the user didn't agree to it. Nothing was merged." why)))
    (agent-workspace--steps-read
     project id job
     (lambda (state issue _events)
       (agent-workspace--steps-call
        work
        (lambda ()
          (agent-workspace--steps-ask
           work (format "%s, at %s: %s. Merge it?" title job why)
           (append
            (list (agent-workspace--steps-again-answer
                   project "Merge it" (format "%s is merged as it is now; changed, you're asked again" branch)
                   (lambda ()
                     (agent-workspace--steps-put
                      project :go (cons (cons id commit)
                                        (assoc-delete-all id (agent-workspace--steps-get project :go))))
                     nil)))
            (let ((choices (and (eq state 'ok) (agent-workspace--steps-choices project issue job "failed"))))
              (mapcar (lambda (choice)
                        (let ((to (agent-workspace--steps-to choice)))
                          (list :label (if (and to (cdr choices)) (format "Send it back to %s" to) "Send it back")
                                :help (format "Not merged: %s" (if to (format "%s goes to %s" id to) (format "%s is closed" id)))
                                :do (lambda (end)
                                      (agent-workspace--steps-follow project id job "failed" to notes nil end)))))
                      choices))
            (list (agent-workspace--steps-leave-answer project id job why))))))))))

(defun agent-workspace--steps-done (work what &optional branch)
  "WORK's step is done: WHAT it did, said, and its issue moved on.
BRANCH: merged, or nil."
  (pcase-let (((map :project :id :job) work))
    (agent-workspace--steps-say project id job "done" (format "%s, at %s: %s" id job what))
    (agent-workspace--steps-end work "done" what branch)))

(defun agent-workspace--steps-failed (work why notes)
  "WORK's step failed, WHY in a line: said, and its issue moved on with NOTES."
  (pcase-let (((map :project :id :job) work))
    (agent-workspace--steps-say project id job "failed" (format "%s failed at %s: %s" id job why))
    (agent-workspace--steps-end work "failed" notes)))

(defun agent-workspace--steps-line (command)
  "COMMAND, a script, on one line, cut if it's long: for the room."
  (truncate-string-to-width (string-join (split-string command "\n" t "[ \t]+") "; ") 60 nil nil t))

(defun agent-workspace--steps-suite-told (branch into suite result)
  "How SUITE failed on the merge of BRANCH into INTO, by RESULT: (SAID . NOTES).
SAID: a line.  NOTES: its exit status, its output's end and its log."
  (pcase-let* (((map :status :output :log) result)
               (said (format "%s merged with %s doesn't pass %s: %s" branch into (agent-workspace--steps-line suite)
                             (if (eq status 'timeout) "stopped, it took too long" (format "exit status %s" status)))))
    (cons said (concat said ". Nothing was merged." (agent-workspace--steps-output-told log output)))))

(defun agent-workspace--steps-output-told (log output)
  "LOG, a file or nil, and the end of OUTPUT, a command's, in lines.
Each after a newline: they follow what the command did."
  (let ((end (agent-workspace--steps-output-end output)))
    (concat (if log (format "\nLog: %s" log) "")
            (if (string-empty-p end) "\nIt printed nothing." (format "\nThe end of its output:\n\n%s" end)))))

(defun agent-workspace--steps-output-end (output)
  "The end of OUTPUT, a command's: its last lines, plain text.
`agent-workspace--steps-output' of them, 4000 characters at most."
  (let* ((plain (replace-regexp-in-string "[^[:print:]\n\t]" "" (ansi-color-filter-apply (or output ""))))
         (end (string-join (last (split-string (string-trim plain "\n+" "[ \t\n]+") "\n") agent-workspace--steps-output) "\n")))
    (if (> (length end) 4000) (concat "…" (substring end -4000)) end)))

;; ====== A COMMAND ======

(defun agent-workspace--steps-repositories (project issue)
  "The other repositories that ISSUE of PROJECT changes: their folders.
Those its labels name, in PROJECT's roles (their :repositories)."
  (seq-uniq
   (cl-loop for (_ . role) in (agent-workspace-roles project)
            append (cl-loop for repository in (plist-get role :repositories)
                            for path = (expand-file-name (plist-get repository :path) project)
                            when (and (member (plist-get repository :label) (plist-get issue :labels))
                                      (file-directory-p path))
                            collect (file-name-as-directory path)))))

(iter-defun agent-workspace--steps-branch-name-steps (project issue)
  "The steps finding the name of the branch ISSUE of PROJECT has, or nil.
PROJECT's, or else another repository's that ISSUE changes: with nothing of
its own in PROJECT, its branch there is gone once its agent left it."
  (let ((places (cons project (agent-workspace--steps-repositories project issue)))
        (branch nil))
    (while (and places (not branch))
      (setq branch (car (iter-yield-from (agent-workspace--steps-branch-steps (pop places) issue)))))
    branch))

(defun agent-workspace--steps-run (work issue)
  "Run the command of WORK's step, where ISSUE is, in the main checkout.
Its flow's file not trusted yet: you're asked first."
  (pcase-let ((`(,command ,file ,hash ,trusted) (agent-workspace--steps-command work issue))
              ((map :project) work))
    (if (not trusted)
        (agent-workspace--steps-trust-ask work command file hash)
      (agent-workspace--git-go
       (agent-workspace--steps-branch-name-steps project issue) project
       (lambda (why branch)
         (agent-workspace--steps-call
          work
          (lambda ()
            (if why
                (agent-workspace--steps-broken work (format "its branch can't be looked for: %s" why))
              (agent-workspace--steps-run-go work command branch)))))))))

(defun agent-workspace--steps-run-go (work command branch)
  "Run COMMAND for WORK, whose issue has BRANCH, or none: nil.
What it's told of the issue is in its environment alone: a branch's name is
data, never a part of a command."
  (pcase-let (((map :project :id :job) work))
    (agent-workspace--steps-say project id job "started"
                                (format "running %s, for %s" (agent-workspace--steps-line command) id))
    (let ((process (agent-workspace--steps-process
                    project command
                    (list (concat "AGENT_WORKSPACE_ISSUE=" id)
                          (concat "AGENT_WORKSPACE_BRANCH=" branch)
                          (concat "AGENT_WORKSPACE_PROJECT=" (directory-file-name (expand-file-name project)))
                          (concat "AGENT_WORKSPACE_STEP=" job))
                    (lambda (status output)
                      (agent-workspace--steps-call work #'agent-workspace--steps-run-over
                                                   work command branch status output)))))
      (agent-workspace--steps-running
       work (lambda ()
              (when (process-live-p process)
                (delete-process process)
                t))))))

(defun agent-workspace--steps-process (project command environment then)
  "COMMAND run by bash in PROJECT, in the background: its process.
ENVIRONMENT (\"NAME=VALUE\"...) is added to Emacs's.  THEN is called once it
ended, with its exit status, or in words what killed it (\"killed by signal
9\"), and with its output, its errors in it."
  (let* ((default-directory (file-name-as-directory project))
         (process-environment (append environment process-environment))
         (output (generate-new-buffer " *agent-workspace-step*" t))
         (process
          (condition-case err
              (make-process
               :name "agent-workspace-step" :buffer output :command (list "bash" "-c" command)
               :connection-type 'pipe :noquery t
               :sentinel
               (lambda (process _event)
                 (unless (or (process-live-p process) (not (buffer-live-p output)))
                   (let ((text (with-current-buffer output (buffer-string)))
                         (status (process-exit-status process)))
                     (kill-buffer output)
                     ;; Killed, its status is the signal's number: not an exit's.
                     (run-at-time 0 nil then
                                  (if (eq (process-status process) 'signal) (format "killed by signal %d" status) status)
                                  text)))))
            (error (kill-buffer output)
                   (signal (car err) (cdr err))))))
    ;; Nothing to read: one that asks fails, and doesn't wait.  Ended
    ;; already: no pipe to close.
    (condition-case nil (process-send-eof process) (error nil))
    process))

(defun agent-workspace--steps-log (project id job output)
  "OUTPUT of issue ID's step JOB of PROJECT written to its log: its file.
Over the one of the step's last run.  nil if it can't be: what the command
did counts all the same."
  (let ((file (expand-file-name (format "%s.%s.log" id job) (expand-file-name agent-workspace--steps-logs project)))
        (coding-system-for-write 'utf-8-unix))
    (condition-case err
        (progn (make-directory (file-name-directory file) t)
               (write-region output nil file nil 'silent)
               file)
      (file-error (message "The log of %s, at %s, can't be written: %s" id job (error-message-string err))
                  nil))))

(defun agent-workspace--steps-run-over (work command branch status output)
  "WORK's COMMAND ended with STATUS and OUTPUT: 0 is done, and 1 failed.
Any other, or a signal, is a command that broke, or that you stopped:
you're asked, no failure counted.  BRANCH: its issue's, or nil."
  (agent-workspace--steps-ran work)
  (pcase-let* (((map :project :id :job :title) work)
               (told (agent-workspace--steps-output-told (agent-workspace--steps-log project id job output) output))
               (how (if (stringp status) status (format "exit status %d" status))))
    (pcase status
      (0 (agent-workspace--steps-done work (format "Ran %s: it passed" command) branch))
      (1 (agent-workspace--steps-failed work (format "%s: %s" (agent-workspace--steps-line command) how)
                                        (format "%s failed: %s.%s" command how told)))
      (_ (let ((why (format "%s %s.%s" command
                            ;; Ended by itself just before: as it ended.
                            (if (and (plist-get work :stopped) (stringp status))
                                (format "was stopped after %s" (agent-workspace--steps-took work))
                              (concat "broke: " how))
                            told)))
           (agent-workspace--steps-ask
            work (format "%s, at %s: %s\n\nWhat now?" title job why)
            (list (agent-workspace--steps-again-answer project)
                  (agent-workspace--steps-leave-answer project id job why))))))))

;; ====== ITS BRANCH, MERGED ======

(defun agent-workspace--steps-merged (project move branch)
  "MOVE, made, left an issue of PROJECT closed: BRANCH, its, merged, is removed.
Nothing if it isn't closed (a later step may want it), or without BRANCH."
  (let ((id (plist-get (plist-get move :issue) :id)))
    (agent-workspace--steps-put project :go (assoc-delete-all id (agent-workspace--steps-get project :go)))
    (when (and branch (equal (plist-get move :status) "closed"))
      (agent-workspace--steps-tidy project branch))))

(iter-defun agent-workspace--steps-tidy-steps (project branch)
  "The steps deleting BRANCH of PROJECT, merged; `later' if an agent uses it.
The agent whose worktree is on it goes at rest first, its turn waiting for
that.  Kept if it holds commits the main branch hasn't, or is checked out
in no agent's worktree."
  (let* ((holder (iter-yield-from (agent-workspace--branch-holder-steps project branch)))
         (agent (and holder
                     (seq-find (lambda (agent)
                                 (when-let* ((dir (agent-workspace--worktree-live agent)))
                                   (equal (file-name-as-directory (file-truename dir)) holder)))
                               (agent-workspace-agents project)))))
    (cond ((not holder) (iter-yield-from (agent-workspace--branch-drop-steps project branch)) nil)
          ((not agent) nil)
          ((iter-yield-from (agent-workspace--branch-held-steps agent branch)) 'later)
          (t (iter-yield-from (agent-workspace--opening-steps agent (agent-workspace--rest-steps agent))) nil))))

(defun agent-workspace--steps-tidy (project branch)
  "PROJECT's BRANCH, merged, its issue closed, deleted in the background.
An agent works on it still, or has changes not committed there: once its
turn ends (`agent-workspace--steps-state-h')."
  (agent-workspace--git-go
   (agent-workspace--steps-tidy-steps project branch) project
   (lambda (why later)
     (when why (message "%s, merged, not deleted: %s" branch why))
     (when (and (eq later 'later) (agent-workspace-agents project))
       (agent-workspace--steps-put project :left (cons branch (remove branch (agent-workspace--steps-get project :left))))))))

(defun agent-workspace--steps-state-h (agent _old new)
  "AGENT's state is NEW: at rest, the merged branch it had is removed.
In `agent-workspace-state-change-functions'."
  (let ((project (agent-workspace-agent-project agent)))
    (when-let* (((not (memq new '(working hand))))
                (left (agent-workspace--steps-get project :left)))
      (agent-workspace--steps-put project :left nil)
      (dolist (branch left)
        (agent-workspace--steps-tidy project branch)))))

(provide 'agent-workspace-coordinator-steps)

;;; agent-workspace-coordinator-steps.el ends here
