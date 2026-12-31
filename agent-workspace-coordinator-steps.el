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
;; A merge whose with: names repositories: merges the issue's branch in each of
;; them that its labels name too, nested ones or not, each tested by its own
;; command: all of them, or none (`agent-workflow-merge-branches').  Git moves
;; one repository's branch at a time, so one may still land and the next not:
;; you're asked, and trying again merges the rest.  A branch in a repository
;; that the labels name and the step doesn't isn't merged: what the step did
;; names it.
;;
;; A step whose runs-on: names a label has its command, or its merge's suites,
;; run on a machine with that label: the merge itself is made here.  Nothing
;; here knows of machines: `agent-workspace-runs-on-function', an extension's,
;; gives the local command that has it run there.  Without one you're asked, and
;; the command doesn't run here.  So you are when the machine failed, not the
;; command (`agent-workspace--steps-machine-statuses').
;;
;; A step holds repositories while it runs.  A command: those its holds:
;; names, and for changed there, each that the roles list and that has the
;; issue's branch; without a holds: it runs alone in the project.  A merge:
;; those where the issue's branch has something to merge (its agent had a
;; branch in the project whatever it changed), and those its holds: adds; none
;; at all if it has nothing to merge.  A step reads repositories too: what the
;; tests of those it changes read, as crew.json says (WHAT THE TESTS READ).
;; Those that read one share it; one that holds it has it alone.  Two
;; repositories are one by their true folder.
;; So a look finds the branches first (git, in the background), and they're
;; looked for again once the issue is claimed: a step that then holds something
;; else waits its turn with that.  What can't be told runs alone.
;; A step starts once it can have all it holds and reads, and takes them
;; together, so no two wait for each other.  Bd ready's order, the coordinator's
;; own first: one that can't start keeps its place, what it holds and reads kept
;; from those after it, so it isn't overtaken for ever
;; (`agent-workspace--steps-plan').  At most `agent-workspace-steps-at-once' run
;; at once, or as many as the project's crew.json says (THE LIMIT).
;;
;; A command with a batch: runs once for several issues that wait together, and
;; so does a merge's suite, their branches merged one after another
;; (`agent-workflow-merge-batch'): a BATCH (coordinator-batches.el).  Each is a
;; work, claimed, read again and moved on by itself; the batch is what runs,
;; holds and takes one place.  What acts on what runs takes a RUN: a batch, or a
;; work alone.
;;
;; An issue is claimed only as its step starts, so in Beads in progress means
;; at work, or waiting for you.  One look at a time says which start; each then
;; goes on by itself, a WORK of its own.  It looks as the crew starts, as
;; .beads changes (issues-watch.el), as an issue is moved, as a step ends, as
;; the crew resumes.  Paused, it starts none; those going end.
;;
;; Beads is the only record.  Emacs stopped in the middle of steps: their
;; issues are still the coordinator's, in progress, and each step runs again
;; from its start.  A merge made already then has nothing to merge, and passes,
;; in each repository; a command has to be safe to run twice.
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
;; The package may be loaded again while a step runs, by the step itself even:
;; what waits for its end was made by the code before.  So it passes how it
;; ended by name (`agent-workspace--steps-ended').  Should the new code fail on
;; it all the same, the step runs again, once, as after a restart; then you're
;; asked, told of the load (`agent-workspace--steps-erred').
;;
;; "Leave it to me" makes the issue blocked and nobody's: the coordinator
;; doesn't look at it until you set it open again.
;;
;; An issue closed by its step has no more use of its branches: deleted in each
;; repository that its flow merges, once no agent works on them, unless they
;; have commits the main branch hasn't.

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
(require 'agent-workspace-coordinator-batches)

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
(declare-function agent-workspace--same-dir-p "agent-workspace-worktree-repositories")
(declare-function agent-workspace-agent-repositories "agent-workspace-worktree-repositories")
(declare-function agent-workspace--issue "agent-workspace-issues")
(declare-function agent-workspace--issues-redraw "agent-workspace-issues")
(declare-function agent-workspace--issues-refresh-soon "agent-workspace-issues")
(declare-function agent-workspace--log-write "agent-workspace-log")
(declare-function agent-workspace--beads-watch-update "agent-workspace-issues-watch")
(declare-function agent-workspace--coordinator-changed "agent-workspace-minimap-coordinator")
(declare-function agent-workspace--crew-json-object-p "agent-workspace-saved")
(declare-function agent-workspace--crew-file-name "agent-workspace-saved")
(declare-function agent-workspace--crew-project-settings "agent-workspace-saved")
(declare-function agent-workspace--crew-settings "agent-workspace-saved")
(declare-function agent-workspace--lanes-soon "agent-workspace-minimap-coordinator")
(declare-function agent-workspace--pulse-duration "agent-workspace-pulse")
(declare-function agent-workspace--scaling-key-name "agent-workspace-scaling")
(declare-function agent-workspace--scaling-right-p "agent-workspace-scaling")
(declare-function agent-workspace--scaling-shown "agent-workspace-scaling")
(declare-function agent-workspace--unfinished-title "agent-workspace-coordinator-unfinished")
(declare-function agent-workspace-flows "agent-workspace-flows")
(declare-function agent-workspace-issue-flow "agent-workspace-flows")
(declare-function agent-workspace-issues-data "agent-workspace-issues")
(declare-function agent-workspace-paused-p "agent-workspace-pause")
(declare-function agent-workspace-roles "agent-workspace-roles")
(declare-function agent-workspace-room-moved "agent-workspace-room")
(declare-function agent-workspace-room-post "agent-workspace-room")

;; Steps (iter-defun), no defun to find.
(declare-function agent-workspace--repositories-tidy-steps "agent-workspace-worktree-repositories" t t)
(declare-function agent-workspace--repository-held "agent-workspace-worktree-repositories" t t)

;; Agent UI's and Agent workflow's.
(declare-function agent-ui-dashboard-trust "agent-ui-dashboards" (file &optional hash))
(declare-function agent-ui-dashboard-trusted-p "agent-ui-dashboards" (file &optional hash))
(declare-function agent-workflow-merge-branch "ext:agent-workflow-merge" (project branch callback &rest keys))
(declare-function agent-workflow-merge-batch "ext:agent-workflow-merge" (project branches callback &rest keys))
(declare-function agent-workflow-merge-branches "ext:agent-workflow-merge" (merges callback))
(declare-function agent-workflow-merge-stop "ext:agent-workflow-merge" (merging))
(declare-function agent-workflow-main-branch "ext:agent-workflow-worktree" (project))

;; saved.el's.
(defvar agent-workspace-project-crew-file)

(defcustom agent-workspace-step-limit 60
  "Minutes a merge or a command of a flow runs before you're asked about it.
You keep waiting, and are asked again after as many, or stop it.  It's never
stopped by itself.  Well above what your whole test suite takes.  nil: you
aren't asked."
  :type '(choice (const :tag "Never asked" nil) number)
  :group 'agent-workspace)

(defcustom agent-workspace-steps-at-once 2
  "How many merges and commands of flows run at once in a project, at most.
Only those that hold different repositories do, none that another reads (a
step's holds:, in its flow's file, and crew.json's reads); a command that
says none runs alone.  1: one at a time.
A project's crew.json may say its own, which wins: \"settings\":
{\"coordinator\": {\"steps_at_once\": 4}}."
  :type 'natnum
  :group 'agent-workspace)

(defvar agent-workspace-runs-on-function nil
  "How a command of a flow runs on another machine: a function, or nil.
For a step with a runs-on: in its flow's file.  Called with the command, as
the file has it, the label that the machine must have, the project, and the
names of the variables of its environment that mean something there too:

  (\"make test\" \"heavy\" \"~/project/\"
   (\"BRANCH\" \"BRANCHES\" \"MAIN_BRANCH\"))

It returns a command for bash here, run in the folder whose files the other
machine needs, with those variables set.  It runs there and ends as it ends:
with its exit status, or with 124 when it took too long there, 125 when it
couldn't be run there and 130 when it was stopped there, which ask you.  Told
to end (SIGTERM), it stops the other first, in `agent-workspace--steps-grace'
seconds.  A user error says why it can't: you're asked.  nil, no extension
set it: you're asked too.  The command never runs here instead.")

(defconst agent-workspace--steps-grace 60
  "Seconds a command that runs on another machine gets to stop there.
Killed at once, it would go on there.")

(defconst agent-workspace--steps-machine-statuses
  '((124 . "it took too long there (exit status 124)")
    (125 . "it couldn't be run there (exit status 125)")
    (130 . "it was stopped there (exit status 130)"))
  "How a command ends when the machine it ran on failed, not itself.
Or when you had it stopped there.")

(defconst agent-workspace--steps-timeout (* 365 24 60 60)
  "Seconds Agent workflow lets a merge's suite run: a year, so never its end.
Its own limit would end it, failed, before you're asked.")

(defconst agent-workspace--steps-returns 2
  "How many failures of one step return its issue: at the next, you're asked.")

(defconst agent-workspace--steps-no-batch "no-batch"
  "The label of an issue whose steps are done for it alone, whatever batch: says.")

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
again after; :found, the branches that the last look found for each issue at
a step that goes by them, ((ID . JOB) . FOUND)
\(`agent-workspace--steps-found-steps'), FOUND `unknown' if they can't be
looked for; :works, the steps it does, the first begun first, a plist each:
:project, :id, its issue's, :at, the step it was planned for, (FLOW . JOB),
:holds and :reads, what it holds and reads
\(`agent-workspace--steps-takes'), :shares, the repositories that let
others join it, :batch, what it runs as with others (coordinator-batches.el),
then, once it has begun, :job, :title, :since and :does (merge or run), its
:spec, its flow's job, :issue, as it was read then, :found, the branches it
goes by, or :unknown, why they aren't known, :ready, in a batch, once it may
run, a command's :branch and :branches, those it's told of and those to
remove, and :stop, while its merge or its command runs, a function that stops
it, nil if it's too late, :timer, which asks you once it's long, :question,
that question, open, :stopped, non-nil once you stopped it, and :loads,
`agent-workspace--steps-loads' as it began;
:go, the branches you agreed to merge though they change .agent-workflow/:
\((ID . DIR) . COMMIT) each, DIR the repository's folder; :trust, the
questions about a flow's file not trusted: (QUESTION FILE HASH) each; :left,
merged branches an agent still has, (DIR . BRANCH) each; :rerun, the steps
run again by themselves since the package was loaded, (ID . JOB) each, till
you're asked or their issue is claimed anew.")

;; A defconst, set by each load, the package loaded again too: no defvar is.
(defconst agent-workspace--steps-loads (1+ (or (bound-and-true-p agent-workspace--steps-loads) 0))
  "How many times this file was loaded: which code a step began with.")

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
Called with the work at hand.  A merge needs an Agent workflow that merges
a branch out of a run."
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
merge, or run, a command; :holds, the repositories it holds, true folders, or
t, all there are; and :with, the ids of the other issues that it's done for
in the same run, nil for none.  nil if it does none."
  (cl-loop for work in (agent-workspace--steps-get project :works)
           when (plist-get work :since)
           collect (append (cl-loop for key in '(:id :title :job :since :does :holds) append (list key (plist-get work key)))
                           (list :with (agent-workspace--batch-with work)))))

(defun agent-workspace-steps-runs (project)
  "What the coordinator runs now in PROJECT, the first begun first.
A plist each, one for a batch whatever its issues: :job, the step's name,
:since and :does, as `agent-workspace-steps-going' has them; :holds, the
repositories it holds, true folders, or t, all there are; :issues, the ids
of all its issues not moved on yet, and :now, of those that its command
runs for now.  After a run for several failed, until what it was for is
over: :failed, how many issues that was, and :halves, the ids of each half
of them still to run after this one, a list each, the next first.  :again,
the ids of those tried again after the others, as they may conflict with one
of them.  nil if it runs nothing.  Runs nothing."
  (seq-keep #'agent-workspace--batch-going (agent-workspace--batch-runs project)))

(defun agent-workspace-steps-waiting (project)
  "PROJECT's issues that wait for the coordinator to do their step.
A plist each: :issue, its step's name, :job, and :after, what it waits for:
the ids of the issues that hold a repository it needs, or read one it
changes, or come before it for one; `limit', as many steps run as may
\(`agent-workspace--steps-limit'); or nil, it starts in a moment.  :alone,
non-nil if its step runs alone.  Those the coordinator has already first
\(Emacs stopped in the middle), then the ready ones, in bd ready's order, as
the app last fetched them.  :holds, the repositories it'll hold, as
`agent-workspace-steps-going' has them.  Not those whose step it does now,
nor one it asked you about.  Runs nothing."
  (let* ((data (agent-workspace-issues-data project))
         (out (append (mapcar (lambda (step) (plist-get step :id)) (agent-workspace-steps-going project))
                      (seq-mapcat (lambda (question) (plist-get question :issues)) (agent-workspace--steps-questions project)))))
    (mapcar (pcase-lambda (`(,step . ,after))
              (list :issue (plist-get step :issue) :job (cdr (plist-get step :at)) :after after
                    :alone (eq (plist-get step :holds) t) :holds (plist-get step :holds)))
            (agent-workspace--steps-plan
             project
             (agent-workspace--steps-queue
              project
              (append (seq-filter #'agent-workspace--steps-mine-p (plist-get data :doing))
                      (seq-filter (lambda (issue) (member (plist-get issue :assignee) '(nil ""))) (plist-get data :ready)))
              out)))))

;; ====== THE LIMIT ======

;; crew.json's settings (saved.el) may say it: "coordinator":
;; {"steps_at_once": 4}, yours over the project's committed one, over
;; `agent-workspace-steps-at-once'.  Read as the rest of crew.json is, as the
;; crew opens and with gR, which say its mistakes.

(defun agent-workspace--steps-limit (project)
  "How many steps run at once in PROJECT, at most, and the file that says so.
\(4 . \".agent-workspace/crew.json\"); (2), `agent-workspace-steps-at-once',
1 at least.  From what's kept in Emacs: no file read, no mistake said."
  (or (cl-loop for (file . settings) in (agent-workspace--steps-limit-files project)
               for most = (plist-get settings :steps_at_once)
               when (agent-workspace--scaling-right-p 'count most) return (cons most file))
      (list (max 1 agent-workspace-steps-at-once))))

(defun agent-workspace--steps-limit-files (project)
  "What PROJECT's crew files say of the coordinator: (FILE . SETTINGS) each.
Yours, then the committed one's: ((\"crew.json\" :steps_at_once 4)
\(\".agent-workspace/crew.json\"))."
  (list (cons (agent-workspace--crew-file-name)
              (plist-get (agent-workspace--crew-settings project) :coordinator))
        (cons agent-workspace-project-crew-file
              (plist-get (agent-workspace--crew-project-settings project) :coordinator))))

(defun agent-workspace--steps-most (project)
  "How many steps run at once in PROJECT, at most."
  (car (agent-workspace--steps-limit project)))

(defun agent-workspace--steps-limit-check (project)
  "Say what's wrong in what PROJECT's crew files say of the coordinator.
As they're read: its crew opened, gR.  Then those that waited only for the
limit are looked for."
  (let ((reads (agent-workspace--steps-reads-file project)))
    (pcase-dolist (`(,file . ,settings) (agent-workspace--steps-limit-files project))
      (cl-flet ((say (wrong then)
                  (display-warning 'agent-workspace (format "%s: its settings' coordinator: %s: %s" file wrong then))))
        (cl-loop for (key value) on settings by #'cddr
                 for name = (agent-workspace--scaling-key-name key)
                 do (pcase key
                      (:steps_at_once
                       (unless (agent-workspace--scaling-right-p 'count value)
                         (say (format "%s %s isn't a whole number above 0" name (agent-workspace--scaling-shown value))
                              "ignored")))
                      (:reads
                       (dolist (wrong (cdr (agent-workspace--steps-reads-read project value)))
                         ;; Not the next file's instead: it may say less.
                         (say wrong (if (equal file (car reads)) "until it's mended, a step that changes a repository runs alone"
                                      "ignored"))))
                      (_ (say (format "unknown key %s" (agent-workspace--scaling-shown name)) "ignored")))))))
  ;; With none going, none waits for it.
  (when (agent-workspace--steps-get project :works)
    (agent-workspace--steps-limit-changed project)))

(defun agent-workspace--steps-limit-changed (project)
  "PROJECT's limit may be another: a higher one starts steps that waited for it.
Or what its tests read.  A lower limit stops none.  The flow's pane, which
says it, drawn again."
  (agent-workspace--steps-soon project)
  (agent-workspace--coordinator-changed project))

(defun agent-workspace--steps-setting-h (project package _key)
  "PACKAGE's setting of PROJECT's crew changed: the coordinator's holds at once.
In `agent-workspace-crew-setting-functions'."
  (when (eq package 'coordinator)
    (agent-workspace--steps-limit-changed project)))

;; ====== WHAT THE TESTS READ ======

;; crew.json's settings say it, beside the limit: "coordinator": {"reads":
;; {"app": ["lib"], "project": ["lib", "app"]}}, for each repository those its
;; tests read, by the names a holds: has.  Yours is instead of the project's
;; committed one, whole: what one leaves out isn't taken from the other.

(defun agent-workspace--steps-reads-file (project)
  "The crew file that says what the tests of PROJECT's repositories read.
\(FILE . READS), READS as it has it; nil if none does."
  (cl-loop for (file . settings) in (agent-workspace--steps-limit-files project)
           for reads = (plist-member settings :reads)
           when reads return (cons file (cadr reads))))

(defun agent-workspace--steps-reads-read (project reads)
  "READS, as a crew file of PROJECT has it: (READ . PROBLEMS).
\(:app [\"lib\"]) is (((\"/dev/app/\" \"/dev/lib/\"))): each repository's true
folder, then those its tests read.  PROBLEMS: what's wrong, in words each."
  (let ((own (agent-workspace--flow-true-folder project))
        (repositories (agent-workspace--flow-repositories project))
        (problems nil))
    (cl-flet* ((wrong (format &rest args) (ignore (push (apply #'format format args) problems)))
               (folder (name)
                 (pcase (if (equal name "project") (list own) (cdr (assoc name repositories)))
                   (`(,dir) dir)
                   ('nil (wrong "reads: %s: no such repository (%s)" (agent-workspace--scaling-shown name)
                                (string-join (cons "project" (mapcar #'car repositories)) ", ")))
                   (dirs (wrong "reads: %s: the roles give several repositories of that name (%s)"
                                (agent-workspace--scaling-shown name) (mapconcat #'abbreviate-file-name dirs ", "))))))
      (let ((read (if (not (agent-workspace--crew-json-object-p reads))
                      (wrong "reads %s isn't an object, each repository with those its tests read (\"app\": [\"lib\"])"
                             (agent-workspace--scaling-shown reads))
                    (cl-loop for (key names) on reads by #'cddr
                             for name = (agent-workspace--scaling-key-name key)
                             for dir = (folder name)
                             if (and (vectorp names) (seq-every-p #'stringp names))
                             collect (cons dir (mapcar #'folder names))
                             else do (wrong "reads: %s's %s isn't an array of repositories' names" name
                                            (agent-workspace--scaling-shown names))))))
        (cons read (nreverse problems))))))

(defun agent-workspace--steps-reads (project)
  "What the tests of each of PROJECT's repositories read: (DIR DIR...) each.
True folders, each repository's first.  `unknown' if the file that says it
has a mistake: what it leaves out could be what a step changes."
  (pcase (agent-workspace--steps-reads-file project)
    (`(,_ . ,reads)
     (pcase-let ((`(,read . ,problems) (agent-workspace--steps-reads-read project reads)))
       (if problems 'unknown read)))))

;; ====== WHAT EACH HOLDS, AND WHICH MAY START ======

(defun agent-workspace--steps-several-p (spec)
  "Non-nil if SPEC, a flow's job, merges in other repositories too."
  (and (eq (plist-get spec :kind) 'merge) (plist-get spec :repositories) t))

(defun agent-workspace--steps-by-branches-p (spec)
  "Non-nil if what SPEC, a flow's job, holds goes by its issue's branches.
A merge, and a command that holds changed."
  (or (eq (plist-get spec :kind) 'merge) (member "changed" (plist-get spec :holds))))

(defun agent-workspace--steps-most-issues (spec)
  "How many issues SPEC, a flow's job, may be done for at once, at most."
  (or (and (not (agent-workspace--steps-several-p spec)) (plist-get spec :batch)) 1))

(defun agent-workspace--steps-looks-p (spec)
  "Non-nil if SPEC, a flow's job, has its issue's branches looked for.
What it holds goes by them, or which issues it's done with."
  (or (agent-workspace--steps-by-branches-p spec) (> (agent-workspace--steps-most-issues spec) 1)))

(defun agent-workspace--steps-changes (project spec issue found)
  "The repositories that SPEC, a job of PROJECT's, works on for ISSUE.
Their true folders: where a merge has something to merge, or those a
command's changed is, as FOUND says (`agent-workspace--steps-found-steps').
FOUND nil, not looked for yet: as ISSUE's labels say, to show it."
  (let ((merge (eq (plist-get spec :kind) 'merge)))
    (cond ((not (agent-workspace--steps-by-branches-p spec)) nil)
          ((and found merge) (mapcar (lambda (place) (plist-get place :dir)) (agent-workspace--steps-to-merge found)))
          (found (plist-get found :changed))
          (merge (cons (agent-workspace--flow-true-folder project)
                       (mapcar #'cadr (agent-workspace--steps-named project issue (plist-get spec :repositories)))))
          (t (mapcar #'cdr (agent-workspace--steps-repositories project issue))))))

(defun agent-workspace--steps-takes (project spec &optional issue found)
  "What SPEC, a job of a flow of PROJECT, has as it runs: (HOLDS . READS).
Repositories, their true folders: those it holds, no other step beside it
in them, and those it reads, which it shares with others that do.  HOLDS t,
all there are: it runs alone.  Those it changes for ISSUE, by FOUND
\(`agent-workspace--steps-changes'), and those its holds: names; what the
tests of the first read (`agent-workspace--steps-reads').  A merge with
nothing to merge has none: (nil).  Alone: a command without a holds:, a
name that no role's repositories have any more, or several do, as it could
be any, FOUND `unknown', and what the tests read, needed and not known."
  (let ((names (plist-get spec :holds))
        (merge (eq (plist-get spec :kind) 'merge)))
    (if (or (and (eq found 'unknown) (agent-workspace--steps-by-branches-p spec)) (not (or merge names))) (list t)
      (let ((changes (agent-workspace--steps-changes project spec issue found)))
        (if (and merge (not changes)) (list nil)
          (let* ((repositories (agent-workspace--flow-repositories project))
                 (folders (mapcar (lambda (name)
                                    (if (equal name "project") (agent-workspace--flow-true-folder project)
                                      (pcase (cdr (assoc name repositories))
                                        (`(,folder) folder))))
                                  (remove "changed" names)))
                 (reads (and changes (agent-workspace--steps-reads project))))
            (if (or (memq nil folders) (eq reads 'unknown)) (list t)
              (let ((holds (seq-uniq (append changes folders))))
                (cons holds (seq-difference (seq-uniq (seq-mapcat (lambda (dir) (cdr (assoc dir reads))) changes))
                                            holds))))))))))

(defun agent-workspace--steps-clash-p (takes others)
  "Non-nil if a step that TAKES and one that OTHERS can't run together.
\(HOLDS . READS) each: one runs alone, or holds what the other holds or
reads.  Both may read one."
  (pcase-let ((`(,holds . ,reads) takes)
              (`(,theirs . ,read) others))
    (or (eq holds t) (eq theirs t)
        (seq-intersection holds (append theirs read))
        (seq-intersection reads theirs))))

(defun agent-workspace--steps-shares (project spec issue found)
  "The repositories by which ISSUE, at SPEC, goes with others in one run.
True folders: where a merge has something to merge.  A command's: those of
PROJECT's roles where it has a branch, by FOUND, and PROJECT's own likewise,
unless SPEC's holds: leaves it out: a branch there says little then.  nil,
it runs alone: SPEC is done for one issue at a time, ISSUE is labelled
no-batch, it has no branch, nothing to merge, or FOUND doesn't know."
  (when (and (consp found) (> (agent-workspace--steps-most-issues spec) 1)
             (not (member agent-workspace--steps-no-batch (plist-get issue :labels))))
    (if (eq (plist-get spec :kind) 'merge) (agent-workspace--steps-changes project spec issue found)
      (seq-uniq (append (plist-get found :changed)
                        (and (plist-get found :own) (list (agent-workspace--flow-true-folder project))))))))

(defun agent-workspace--steps-queue (project issues out)
  "ISSUES of PROJECT at a step the coordinator does, but those whose id is OUT.
In their order, each once, a plist each: :id, :issue, :at, its (FLOW . JOB),
:holds and :reads, and :shares (`agent-workspace--steps-shares')."
  (let ((seen (copy-sequence out)))
    (cl-loop for issue in issues
             for id = (plist-get issue :id)
             for at = (and (not (member id seen)) (agent-workspace--steps-at project issue))
             when (consp at)
             collect (pcase-let* ((spec (agent-workspace--flow-job (car at) (cdr at)))
                                  (found (cdr (assoc (cons id (cdr at)) (agent-workspace--steps-get project :found))))
                                  (`(,holds . ,reads) (agent-workspace--steps-takes project spec issue found)))
                       (push id seen)
                       (list :id id :issue issue :at at :holds holds :reads reads
                             :shares (agent-workspace--steps-shares project spec issue found))))))

(defun agent-workspace--steps-spec (step)
  "The flow's job that STEP, one of `agent-workspace--steps-queue', is."
  (agent-workspace--flow-job (car (plist-get step :at)) (cdr (plist-get step :at))))

(defun agent-workspace--steps-same-p (at other)
  "Non-nil if AT and OTHER, (FLOW . JOB) each, are one step of one flow.
Either may be what else `agent-workspace--steps-at' gives: no step."
  (and (consp at) (consp other)
       (equal (cdr at) (cdr other))
       (equal (plist-get (car at) :name) (plist-get (car other) :name))))

(defun agent-workspace--steps-joins-p (step first)
  "Non-nil if STEP may be done in one run with FIRST, one before it.
The same step of the same flow, for issues that share a repository."
  (and (agent-workspace--steps-same-p (plist-get step :at) (plist-get first :at))
       (seq-intersection (plist-get step :shares) (plist-get first :shares))))

(defun agent-workspace--steps-plan (project queue)
  "What each step of QUEUE waits for in PROJECT: ((STEP . AFTER)...).
QUEUE: as `agent-workspace--steps-queue' gives it.  AFTER: nil, it may start
now, with those that start before it here; the ids of the steps going that
can't run beside it, else of the first before it that waits and can't; or
`limit'.  One that waits keeps what it holds and reads from those after it.
A STEP that starts in one run with one before it here, taking no place of
its own, has that one's id as its :joins."
  (cl-flet ((taken (step) (cons (plist-get step :holds) (plist-get step :reads))))
    ;; What goes, (IDS . TAKES) each: a batch once.
    (let ((going (mapcar (lambda (run) (cons (agent-workspace--batch-ids (agent-workspace--batch-on run)) (taken run)))
                         (agent-workspace--batch-runs project)))
          (waiting nil)
          ;; Those that start here and may be joined: (STEP . its one of GOING).
          (open nil))
      (cl-loop
       for step in queue
       for id = (plist-get step :id)
       for takes = (taken step)
       collect
       (cl-flet ((clashing (steps)
                   (cl-loop for (ids . others) in steps
                            when (agent-workspace--steps-clash-p takes others) append ids)))
         (if-let* (((not (seq-some (lambda (one) (member id (car one))) going)))
                   (first (seq-find (pcase-lambda (`(,first . ,one))
                                      (and (agent-workspace--steps-joins-p step first)
                                           (< (length (car one))
                                              (agent-workspace--steps-most-issues (agent-workspace--steps-spec first)))
                                           (not (clashing (remq one going)))
                                           (not (clashing waiting))))
                                    open))
                   (one (cdr first)))
             (progn
               (setcdr one (agent-workspace--batch-takes (list (cdr one) takes)))
               (setcar one (append (car one) (list id)))
               (list (append step (list :joins (plist-get (car first) :id)))))
           (cons step
                 ;; Its issue being claimed: it has its place already.
                 (unless (seq-some (lambda (one) (member id (car one))) going)
                   (let ((after (or (clashing going)
                                    (take 1 (clashing (reverse waiting)))
                                    (and (>= (length going) (agent-workspace--steps-most project)) 'limit))))
                     (if after (push (cons (list id) takes) waiting)
                       (let ((one (cons (list id) takes)))
                         (setq going (append going (list one)))
                         (when (plist-get step :shares) (setq open (append open (list (cons step one)))))))
                     after)))))))))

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
  (let* ((runs (agent-workspace--batch-runs project))
         (stops (delq nil (mapcar (lambda (run) (plist-get run :stop)) runs))))
    (mapc #'agent-workspace--steps-ran runs)
    ;; Forgotten first: what stopping them says is of no work any more.
    (remhash (agent-workspace--root project) agent-workspace--steps)
    (dolist (stop stops)
      ;; One that can't be stopped keeps no other going.
      (with-demoted-errors "The coordinator's step, not stopped: %S" (funcall stop))))
  (dolist (question (agent-workspace--steps-questions project))
    (agent-workspace--question-close question)))

;; ====== THE WORK AT HAND ======

(defun agent-workspace--steps-on-p (work)
  "Non-nil if WORK isn't over: its project's look, or a step it does.
Or a batch, some of its issues' outcome still to come."
  (let ((project (plist-get work :project)))
    (cond ((plist-member work :works) (and (agent-workspace--batch-works work) t))
          ((eq work (agent-workspace--steps-get project :look)))
          ((memq work (agent-workspace--steps-get project :works))))))

(defun agent-workspace--steps-work (project id)
  "The step that the coordinator does of issue ID of PROJECT, or nil."
  (seq-find (lambda (work) (equal (plist-get work :id) id)) (agent-workspace--steps-get project :works)))

(defun agent-workspace--steps-call (work function &rest args)
  "FUNCTION called with ARGS for WORK, or a batch, unless it's over.
Called by processes' sentinels: an error there would leave WORK going, and
the issues that need what it holds waiting.  So it ends it."
  (when (agent-workspace--steps-on-p work)
    (condition-case err
        (apply function args)
      (error
       (let ((ids (delq nil (agent-workspace--batch-ids (agent-workspace--batch-works work)))))
         (message "The coordinator, on %s: %s" (if ids (agent-workspace--batch-told ids) "its next step")
                  (error-message-string err))
         (condition-case nil
             (if (plist-get work :since)
                 (agent-workspace--steps-erred work err)
               (agent-workspace--steps-over work agent-workspace--steps-retry))
           (error (agent-workspace--steps-over work agent-workspace--steps-retry))))))))

(defun agent-workspace--steps-erred (run err)
  "ERR, an error, ended RUN's step, begun: you're asked what now.
But when the package was loaded again since it began, the new code may not
read what the old one left it: the step runs again from its start, as after a
restart, so what it did is never guessed.  Once: a step may load the package
each time it runs.  Not one that you stopped, nor for a user error, which
says why by itself."
  (pcase-let* (((map :project :job :loads :stopped) run)
               (why (error-message-string err))
               (ids (agent-workspace--batch-ids (agent-workspace--batch-works run)))
               (keys (mapcar (lambda (id) (cons id job)) ids))
               (reruns (agent-workspace--steps-get project :rerun))
               (rerun (seq-some (lambda (key) (member key reruns)) keys)))
    (cond
     ;; No :loads: begun by a version from before it was kept.
     ((or (eq (car err) 'user-error)
          (not (or rerun (not (eql loads agent-workspace--steps-loads)))))
      (agent-workspace--steps-broken run why))
     ((or rerun stopped)
      (agent-workspace--steps-broken
       run (format "agent-workspace was loaded again while it ran, and how it ended can't be told%s: %s"
                   (if rerun ", though it ran again since" "") why)))
     (t
      (agent-workspace--steps-put project :rerun (append keys reruns))
      ;; In the room alone: in the log its step hasn't failed.
      (agent-workspace-room-post
       project :kind 'issue :agent agent-workspace-coordinator-name :issue-id (car ids)
       :text (format "%s, at %s: agent-workspace was loaded again while it ran, and how it ended can't be told. It runs again"
                     (agent-workspace--batch-told ids) job))
      (agent-workspace--steps-over run)))))

(defun agent-workspace--steps-rerun-forget (project ids job)
  "The steps JOB of issues IDS of PROJECT may run again by themselves, once.
You're asked about them, or they're claimed anew: one that runs again stays
the coordinator's."
  (agent-workspace--steps-put
   project :rerun (seq-difference (agent-workspace--steps-get project :rerun)
                                  (mapcar (lambda (id) (cons id job)) ids))))

(defun agent-workspace--steps-bd (work args then)
  "Bd run with ARGS for WORK, as the coordinator, in the background.
THEN called with its result (`agent-workspace--bd-ask')."
  (agent-workspace--bd-ask (plist-get work :project) agent-workspace-coordinator-name args
                           (lambda (result) (agent-workspace--steps-call work then result))))

(defun agent-workspace--steps-over (work &optional seconds)
  "WORK is over: the next is looked for, in SECONDS (default: soon).
SECONDS `none', of a look: once something changes.  What a step held is
free, in a batch once its last issue is over.  WORK a batch: each of its
issues whose outcome isn't known."
  (if (plist-member work :works)
      (let ((works (agent-workspace--batch-works work)))
        (agent-workspace--steps-ran work)
        ;; It doesn't begin with those not over yet.
        (plist-put work :gathering nil)
        (dolist (one works) (agent-workspace--steps-over one seconds)))
    (let* ((project (plist-get work :project))
           (batch (plist-get work :batch))
           (look (eq work (agent-workspace--steps-get project :look)))
           (again (and look (agent-workspace--steps-get project :again))))
      (when (agent-workspace--steps-on-p work)
        (if look
            (progn (agent-workspace--steps-put project :look nil)
                   (agent-workspace--steps-put project :again nil))
          (agent-workspace--steps-ran work)
          (agent-workspace--steps-put project :works (remq work (agent-workspace--steps-get project :works)))
          (when (plist-get work :since) (agent-workspace--steps-drawn project))
          ;; Which others it ran with: not of the issues, drawn as they change.
          (when batch (agent-workspace--issues-redraw project)))
        (cond ((or again (null seconds)) (agent-workspace--steps-soon project))
              ((numberp seconds) (agent-workspace--steps-soon project seconds)))
        (when batch (agent-workspace--batch-gathered batch))))))

(defun agent-workspace--steps-drawn (project)
  "PROJECT's steps at work changed: its issue list and its lanes drawn again."
  (agent-workspace--issues-refresh-soon project nil 0)
  (agent-workspace--lanes-soon project))

(defun agent-workspace--steps-say (project ids job state text &optional running)
  "Say TEXT, of issue IDS of PROJECT at its step JOB, in the room and the log.
IDS: an id, or those of several issues in one run: one line in the room, one
each in the log.  STATE: started, done, failed, asked or left.  RUNNING:
asked as the step goes on."
  (let ((ids (ensure-list ids)))
    ;; What it asks is a line of the room's already, with its answers.
    (unless (equal state "asked")
      (agent-workspace-room-post project :kind 'issue :agent agent-workspace-coordinator-name :issue-id (car ids) :text text))
    (dolist (id ids)
      (agent-workspace--log-write project (list :kind 'step :agent agent-workspace-coordinator-name :issue id
                                                :step job :does (plist-get (agent-workspace--steps-work project id) :does)
                                                :state state :running running :why text)))))

;; ====== THE NEXT ONES ======

(defun agent-workspace--steps-full-p (project)
  "Non-nil if no step could start in PROJECT now, whatever it holds.
As many go as may, or one that runs alone does."
  (let ((runs (agent-workspace--batch-runs project)))
    (or (>= (length runs) (agent-workspace--steps-most project))
        (seq-some (lambda (run) (eq (plist-get run :holds) t)) runs))))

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
          (seq-mapcat (lambda (question) (plist-get question :issues)) (agent-workspace--steps-questions project))))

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
  "Start the steps of ISSUES, in their order, that may start now, for LOOK.
The branches that say what some of them hold are looked for first."
  (let* ((project (plist-get look :project))
         (those (seq-filter (lambda (step) (agent-workspace--steps-looks-p (agent-workspace--steps-spec step)))
                            (agent-workspace--steps-queue project issues (agent-workspace--steps-out project)))))
    (if (not those)
        (agent-workspace--steps-start-those look issues)
      (agent-workspace--git-go
       (agent-workspace--steps-found-all-steps project those) project
       (lambda (why found)
         (agent-workspace--steps-call
          look
          (lambda ()
            (agent-workspace--steps-put
             project :found
             (if why (mapcar (lambda (step) (cons (agent-workspace--steps-key step) 'unknown)) those) found))
            (agent-workspace--steps-start-those look issues))))))))

(defun agent-workspace--steps-start-those (look issues)
  "Start the steps of ISSUES, in their order, that may start now: LOOK is over.
Each a work of its own from here, which has what it holds before bd is
asked for its issue.  Those that run together share a batch."
  (let* ((project (plist-get look :project))
         ;; (FIRST . ((WORK . ISSUE)...)) each, by what runs.
         (runs nil))
    (unless (agent-workspace-paused-p project)
      (pcase-dolist (`(,step . ,after) (agent-workspace--steps-plan
                                        project (agent-workspace--steps-queue
                                                 project issues (agent-workspace--steps-out project))))
        (unless after
          (push (cons (list :project project :id (plist-get step :id) :at (plist-get step :at)
                            :holds (plist-get step :holds) :reads (plist-get step :reads)
                            :shares (plist-get step :shares) :batch nil)
                      (plist-get step :issue))
                (alist-get (or (plist-get step :joins) (plist-get step :id)) runs nil nil #'equal)))))
    (setq runs (mapcar (lambda (run) (reverse (cdr run))) (reverse runs)))
    (dolist (run runs)
      (when (cdr run) (agent-workspace--batch-make project (mapcar #'car run))))
    (agent-workspace--steps-put project :works (append (agent-workspace--steps-get project :works)
                                                       (mapcar #'car (apply #'append runs))))
    (agent-workspace--steps-over look 'none)
    (pcase-dolist (`(,work . ,issue) (apply #'append runs))
      (agent-workspace--steps-call work (if (agent-workspace--steps-mine-p issue) #'agent-workspace--steps-begin
                                          #'agent-workspace--steps-claim)
                                   work issue))))

(defun agent-workspace--steps-claim (work issue)
  "ISSUE, a ready one, claimed for the coordinator, then its step, for WORK."
  (agent-workspace--steps-rerun-forget (plist-get work :project) (list (plist-get work :id)) (cdr (plist-get work :at)))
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
them.  At another step than its batch was made for, it leaves that one, and
waits its turn as the coordinator's own.  The branches that what it holds
goes by are looked for again too: one may have been made since."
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
        ((not spec) (agent-workspace--steps-over work))
        ;; What it holds may be the same there: that doesn't tell.
        ((and (plist-get work :batch) (not (agent-workspace--steps-same-p at (plist-get work :at))))
         (agent-workspace--steps-over work))
        ((agent-workspace--steps-looks-p spec)
         (agent-workspace--git-go
          (agent-workspace--steps-found-steps project issue spec) project
          (lambda (why found)
            (agent-workspace--steps-call work #'agent-workspace--steps-begin-there work issue (cdr at) spec found why))))
        (t (agent-workspace--steps-begin-there work issue (cdr at) spec)))))))

(defun agent-workspace--steps-begin-there (work issue job spec &optional found why)
  "ISSUE's step JOB, SPEC in its flow, done for WORK.
FOUND: the branches it goes by, or WHY they aren't known.  At a step that
holds or reads something else than WORK does, or, in a batch, changes
others or is labelled no-batch since, it waits its turn as the
coordinator's own: WORK is over.  In a batch it's ready then, for a run once
the others are."
  (let ((project (plist-get work :project))
        (batch (plist-get work :batch))
        (found (if why 'unknown found)))
    (if (not (and (equal (agent-workspace--steps-takes project spec issue found)
                         (cons (plist-get work :holds) (plist-get work :reads)))
                  (or (not batch)
                      (equal (agent-workspace--steps-shares project spec issue found) (plist-get work :shares)))))
        (agent-workspace--steps-over work)
      (cl-loop for (key value) on (list :job job :since (float-time)
                                        :title (agent-workspace--unfinished-title issue)
                                        :does (plist-get spec :kind) :spec spec :issue issue
                                        :found (and (not why) found) :unknown why :ready t
                                        :loads agent-workspace--steps-loads)
               by #'cddr do (plist-put work key value))
      (agent-workspace--steps-drawn project)
      (if batch (agent-workspace--batch-gathered batch)
        (funcall (agent-workspace--steps-doer spec) work)))))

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

(defun agent-workspace--steps-end (work outcome notes &optional branches tries)
  "WORK's step ended with OUTCOME, done or failed; NOTES say what it did.
Its issue moves on; you're asked when the flow alone doesn't say where, or
it failed too often.  BRANCHES, merged, (DIR . BRANCH) each, DIR its
repository, are removed if that closed the issue.  TRIES: how many are left,
bd failing."
  (pcase-let* (((map :project :id :job) work)
               (tries (or tries agent-workspace--steps-tries))
               (again (lambda (why)
                        (if (> tries 1)
                            (run-at-time agent-workspace--steps-retry nil #'agent-workspace--steps-call work
                                         #'agent-workspace--steps-end work outcome notes branches (1- tries))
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
                   (agent-workspace--steps-which work outcome notes choices (1+ failures) branches)
                 (agent-workspace--steps-make
                  project issue events outcome (agent-workspace--steps-to (car choices)) notes
                  (lambda (made)
                    (agent-workspace--steps-call
                     work
                     (lambda ()
                       (pcase (plist-get made :state)
                         ('moved (agent-workspace--steps-merged project (plist-get made :move) branches)
                                 (agent-workspace--steps-over work))
                         ('changed (agent-workspace--steps-over work))
                         (_ (funcall again (plist-get made :why))))))))))))))))))

(defun agent-workspace--steps-which (work outcome notes choices times branches)
  "Ask you where WORK's issue goes: its step ended with OUTCOME, as NOTES say.
CHOICES: where OUTCOME may lead.  TIMES: which failure of the step it is.
BRANCHES: as `agent-workspace--steps-end' takes them."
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
                 :do (lambda (end) (agent-workspace--steps-follow project id job outcome to notes branches end)))))
       choices)
      (list (agent-workspace--steps-leave-answer project id job notes))))))

(defun agent-workspace--steps-follow (project id job outcome to notes branches end)
  "Issue ID of PROJECT moved on from its step JOB by OUTCOME, to TO: your answer.
NOTES and BRANCHES: as `agent-workspace--steps-end' takes them.  END called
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
                       (agent-workspace--steps-merged project (plist-get made :move) branches))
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
      (let ((asked (assq question (agent-workspace--steps-get project :trust))))
        (cond ((or (plist-get question :answering) (not (memq question questions))))
              ((and asked (agent-ui-dashboard-trusted-p (nth 1 asked) (nth 2 asked)))
               (agent-workspace--question-close question)
               (setq asked nil))
              ((not (agent-workspace--question-holds question issues)) (setq asked nil)))
        (when asked (push asked trust))))
    (agent-workspace--steps-put project :trust trust)))

(defun agent-workspace--steps-ask (run text answers)
  "Ask you TEXT, with ANSWERS, of RUN's issue: RUN is over till you answer.
The issue stays the coordinator's meanwhile.  RUN a batch: once, about each
of its issues whose outcome isn't known.  Return the question."
  (pcase-let (((map :project :job) run)
              (ids (agent-workspace--batch-ids (agent-workspace--batch-works run))))
    (agent-workspace--steps-say project ids job "asked" text)
    (agent-workspace--steps-rerun-forget project ids job)
    (prog1 (agent-workspace-question-open
            project text answers :issues ids :agent agent-workspace-coordinator-name :short (concat "at " job)
            :stands (lambda (issue) (agent-workspace--steps-stands-p project issue job)))
      (agent-workspace--steps-over run))))

(defun agent-workspace--steps-again-answer (project &optional label help before)
  "The answer that runs the step asked about again, in PROJECT, from its start.
LABEL and HELP: its own.  BEFORE, a function, is called first: why it
can't be, or nil."
  (list :label (or label "Try again") :help (or help "Its step runs again, from its start")
        :do (lambda (end)
              (let ((why (and before (funcall before))))
                (funcall end why)
                (unless why (agent-workspace--steps-soon project))))))

(defun agent-workspace--steps-leave-answer (project ids job why)
  "The answer that leaves issues IDS of PROJECT, at their step JOB, to you.
IDS: an id, or several.  Blocked, nobody's, WHY in the notes of each."
  (let ((ids (ensure-list ids)))
    (list :label "Leave it to me"
          :help (if (cdr ids)
                    (format "%s are blocked and nobody's, at %s: set one open, and its step runs again"
                            (agent-workspace--batch-told ids) job)
                  (format "%s is blocked and nobody's, at %s: set it open, and its step runs again" (car ids) job))
          :do (lambda (end) (agent-workspace--steps-leave project ids job why end)))))

(defun agent-workspace--steps-leave (project ids job why end &optional left)
  "Issues IDS of PROJECT, at their step JOB, left to you, one after the other.
Blocked, nobody's, WHY in their notes.  One that moved meanwhile is passed
over.  END called with nil, or with why not all are, or none was.  LEFT:
non-nil if one before them was."
  (if (not ids)
      (progn (funcall end nil)
             (agent-workspace--steps-soon project))
    (let ((id (car ids)))
      (agent-workspace-coordinator-give-back
       project agent-workspace-coordinator-name id
       (lambda (result)
         (pcase result
           (`(0 . ,_)
            (agent-workspace-room-moved project id :status 'blocked :assignee "")
            (agent-workspace--steps-say project id job "left" (format "left %s, at %s, to you" id job))
            (agent-workspace--issues-refresh-soon project nil 0)
            ;; Not asked about any more, should the next one fail.
            (agent-workspace--questions-moved project id)
            (agent-workspace--steps-leave project (cdr ids) job why end t))
           ((and `(13 . ,_) (guard (or left (cdr ids))))
            (agent-workspace--steps-leave project (cdr ids) job why end left))
           (`(13 . ,_) (funcall end (format "%s isn't as it was when this was asked: it moved meanwhile" id)))
           (_ (funcall end (agent-workspace--coordinator-failed result)))))
       "blocked" (format "Left to the user, at %s: %s" job why)))))

(defun agent-workspace--steps-broken (run why)
  "RUN's step couldn't be done, WHY in words: you're asked, no failure counted."
  (agent-workspace--steps-what-now run (format "%s. What now?" (string-trim-right why "[. \n]+")) why))

(defun agent-workspace--steps-broke-ask (run why)
  "Ask you what now, RUN's command broken or stopped: no failure counted.
WHY: which, and the end of its output, in lines."
  (agent-workspace--steps-what-now run (concat why "\n\nWhat now?") why))

(defun agent-workspace--steps-what-now (run asks why)
  "Ask you ASKS of RUN's step: it runs again, or it's left to you, for WHY."
  (pcase-let (((map :project :job) run))
    (agent-workspace--steps-ask
     run (format "%s, at %s: %s" (agent-workspace--batch-titles run) job asks)
     (list (agent-workspace--steps-again-answer project)
           (agent-workspace--steps-leave-answer
            project (agent-workspace--batch-ids (agent-workspace--batch-works run)) job why)))))

;; ====== IT ENDED ======

;; What waits for the end of a merge or a command holds these functions by
;; name, and may be older than they are.  So `agent-workspace--steps-call' and
;; this one keep their arguments, and ENDED's keys keep what they mean: a new
;; one may be missing.  Those they call are free to change.

(defun agent-workspace--steps-ended (run ended)
  "RUN's merge or command ended as ENDED says, a plist.
:does, which: merge or run; :works, those it was for.  Of a command,
:command, :status and :output, as `agent-workspace--steps-process' gives
them.  Of a merge, :result, Agent workflow's, and :place, where it was if
it was one branch's alone: its result isn't as several have it."
  (pcase-let (((map :does :works :command :status :output :result :place) ended))
    (pcase-exhaustive does
      ('run (agent-workspace--steps-run-over run works command status output))
      ('merge (agent-workspace--steps-merge-over
               run works (if place (agent-workspace--steps-as-several place result) result))))))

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

(defun agent-workspace--steps-keeps-told (work)
  "The steps that WORK's keeps waiting, in words; \"\" if it has no repository.
\", and the steps that need lib or change ui wait\": it holds lib, reads ui."
  (pcase-let (((map :holds :reads) work))
    (cl-flet ((named (dirs) (mapconcat (lambda (dir) (file-name-nondirectory (directory-file-name dir))) dirs " or ")))
      (cond ((eq holds t) ", and the steps after it wait")
            ((or holds reads)
             (format ", and the steps that %s wait"
                     (string-join (delq nil (list (and holds (concat "need " (named holds)))
                                                  (and reads (concat "change " (named reads)))))
                                  " or ")))
            (t "")))))

(defun agent-workspace--steps-long (work)
  "WORK's step has run for long: you're asked whether to stop it.
It goes on meanwhile, and the question closes once it ends."
  (plist-put work :timer nil)
  (when (and (agent-workspace--steps-on-p work) (plist-get work :stop))
    (pcase-let* (((map :project :job) work)
                 (ids (agent-workspace--batch-ids (agent-workspace--batch-works work)))
                 (text (format "%s, at %s: it has run for %s%s. Keep waiting, or stop it?"
                               (agent-workspace--batch-titles work) job (agent-workspace--steps-took work) (agent-workspace--steps-keeps-told work))))
      (agent-workspace--steps-say project ids job "asked" text t)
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
        :issues ids :agent agent-workspace-coordinator-name :short (format "still at %s" job)
        ;; Its issue moved by hand, it runs all the same, the others waiting.
        :stands (lambda (_) (agent-workspace--steps-on-p work)))))))

(defun agent-workspace--steps-stop (work)
  "Stop WORK's merge or command: nil, or why it can't be, a string.
Once it has ended, you're asked what now."
  (let ((stop (plist-get work :stop)))
    (cond
     ((not (and stop (agent-workspace--steps-on-p work)))
      "its step isn't running")
     ((funcall stop)
      (plist-put work :stopped t)
      (agent-workspace--steps-ran work)
      nil)
     (t "it's too late: it's ending by itself"))))

(defun agent-workspace-flow-stop ()
  "Stop the merge or the command that runs for the issue here (S).
In the flow's pane, the issue list and the reader.  You confirm it.  One
that runs for several issues stops for all of them, which it names as it
asks; those of other issues go on.  It's no failure: the issue stays
at its step, and you're asked what now.  A user error, nothing stopped: none
runs for it, or it's too late, its merge being made."
  (interactive)
  (pcase-let* ((`(,project . ,id) (agent-workspace--flow-move-here))
               (work (agent-workspace--steps-work project id))
               (run (agent-workspace--batch-run-of work)))
    ;; Of a batch, one that's being moved on already isn't stopped any more.
    (unless (and (plist-get run :stop) (memq work (agent-workspace--batch-works run)))
      (user-error "No merge or command runs for %s" id))
    (let ((told (agent-workspace--batch-told (agent-workspace--batch-ids (agent-workspace--batch-works run)))))
      (when (y-or-n-p (format "Stop %s at %s, running for %s? " told (plist-get run :job) (agent-workspace--steps-took run)))
        (when-let* ((why (agent-workspace--steps-stop run)))
          (user-error "%s not stopped: %s" told why))
        (message "%s stopped at %s: the Activity panel asks what now" told (plist-get run :job))))))

;; ====== WHAT IT RUNS, TRUSTED ======

(defun agent-workspace--steps-hash (file)
  "FILE's content's sha256, as Agent UI's trust has it, or nil."
  (when (and file (file-readable-p file))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (secure-hash 'sha256 (current-buffer)))))

(defun agent-workspace--steps-command (work issue)
  "What WORK's step, where ISSUE is, runs: (COMMANDS FILE HASH TRUSTED SPEC).
WORK: a batch too.
COMMANDS: a merge's suite, or a run's command; of a merge in several
repositories, each one's that has one, after its name (\"lib: make test\").
FILE: its flow's, HASH its content's.  Hashed before the flow is read: one
that changes in between isn't the one trusted.  SPEC: the job as read then.
No COMMANDS: trusted."
  (pcase-let* ((project (plist-get work :project))
               (file (plist-get (car (agent-workspace--steps-at project issue)) :file))
               (hash (agent-workspace--steps-hash file))
               (`(,flow . ,job) (agent-workspace--steps-at project issue))
               (spec (agent-workspace--flow-job flow job))
               (suite (plist-get spec :suite))
               (commands (if (agent-workspace--steps-several-p spec)
                             (cl-loop for (name . command) in (cons (cons "project" suite) (plist-get spec :repositories))
                                      when command collect (format "%s: %s" name (string-trim command)))
                           (ensure-list (or suite (plist-get spec :command))))))
    (list commands file hash
          (or (not commands) (and hash (agent-ui-dashboard-trusted-p file hash) t))
          spec)))

(defun agent-workspace--steps-trust-ask (run commands file hash label)
  "Ask you whether COMMANDS, what RUN's step runs, may run.
FILE, its flow's, has the content HASH: a yes lets that content run, no
other.  LABEL: that of the machine they run on, or nil, this one."
  (pcase-let* (((map :project :job) run)
               (ids (agent-workspace--batch-ids (agent-workspace--batch-works run)))
               (where (if file (file-relative-name file project) "its flow's file"))
               (question
                (agent-workspace--steps-ask
                 run
                 (format "%s, at %s: it runs %s%s that you haven't let run yet, from %s:\n\n%s\n\nRun %s?"
                         (agent-workspace--batch-titles run) job (if (cdr commands) "commands" "a command")
                         (if label (format ", on a remote machine with the label %s," label) "") where
                         (mapconcat #'string-trim commands "\n") (if (cdr commands) "them" "it"))
                 (list (agent-workspace--steps-again-answer
                        project "Run it" (format "%s is trusted as it is now; changed, you're asked again" where)
                        (lambda ()
                          (if (not (and hash (equal hash (agent-workspace--steps-hash file))))
                              (format "%s changed since this was asked" where)
                            (agent-ui-dashboard-trust file hash)
                            nil)))
                       (agent-workspace--steps-leave-answer project ids job (format "%s isn't trusted" where))))))
    (when hash
      (agent-workspace--steps-put project :trust (cons (list question file hash)
                                                       (agent-workspace--steps-get project :trust))))))

;; ====== ON ANOTHER MACHINE ======

(defun agent-workspace--steps-label (work)
  "The label of the machine that WORK's step runs its commands on, or nil."
  (plist-get (plist-get work :spec) :runs-on))

(defun agent-workspace--steps-on (work)
  "Where WORK's commands run, to follow one: \" on heavy\", or \"\", here."
  (if-let* ((label (agent-workspace--steps-label work))) (concat " on " label) ""))

(defun agent-workspace--steps-command-there (work command variables)
  "The command that bash runs here for COMMAND of WORK's step, or nil for none.
COMMAND itself, but at a step with a runs-on:, whose VARIABLES go along
\(`agent-workspace-runs-on-function').  A user error if nothing can run it
there."
  (let ((label (agent-workspace--steps-label work)))
    (cond ((not (and label command)) command)
          (agent-workspace-runs-on-function
           (funcall agent-workspace-runs-on-function command label (plist-get work :project) variables))
          (t (user-error "%s runs on a machine with the label %s, and nothing in this Emacs runs a command on another machine: load agent-workspace-remote"
                         (agent-workspace--steps-line command) label)))))

(defun agent-workspace--steps-machine-failed (work status)
  "Why STATUS, of a command of WORK's, is its machine's failure, in words.
nil if it isn't: it ran here, or it ended so itself."
  (and (agent-workspace--steps-label work)
       (cdr (assoc status agent-workspace--steps-machine-statuses))))

(defun agent-workspace--steps-end-soon (process)
  "Tell PROCESS, whose command runs on another machine, to stop it there.
Killed `agent-workspace--steps-grace' seconds later, if it hasn't ended."
  (signal-process process 'SIGTERM)
  (run-at-time agent-workspace--steps-grace nil
               (lambda () (when (process-live-p process) (delete-process process)))))

;; ====== A MERGE ======

(iter-defun agent-workspace--steps-branch-steps (project issue)
  "The steps finding the branch ISSUE of PROJECT has: (BRANCH . COMMIT), or nil.
An error if git can't say: that isn't no branch."
  (let* ((branch (iter-yield-from (agent-workspace--issue-branch-there-steps
                                   project (plist-get issue :id) (plist-get issue :type) (plist-get issue :title))))
         (commit (iter-yield (list :in project "rev-parse" "--verify" "--quiet" (concat "refs/heads/" branch)))))
    (pcase (car commit)
      (0 (cons branch (cdr commit)))
      (1 nil)
      (_ (user-error "%s: git: %s" (abbreviate-file-name (directory-file-name project)) (cdr commit))))))

(defun agent-workspace--steps-repository-p (dir)
  "Non-nil if DIR is there, a git repository of its own."
  (file-exists-p (expand-file-name ".git" dir)))

(defun agent-workspace--steps-repositories (project issue)
  "The other repositories that ISSUE of PROJECT changes: (NAME . DIR) each.
Those its labels name, in PROJECT's roles (their :repositories), each once,
by its true folder.  There or not."
  (let ((own (agent-workspace--flow-true-folder project))
        (found nil))
    (pcase-dolist (`(,_ . ,role) (agent-workspace-roles project))
      (dolist (repository (plist-get role :repositories))
        (when (member (plist-get repository :label) (plist-get issue :labels))
          (let ((dir (agent-workspace--flow-true-folder (expand-file-name (plist-get repository :path) project))))
            (unless (or (equal dir own) (rassoc dir found))
              (push (cons (plist-get repository :name) dir) found))))))
    (nreverse found)))

(defun agent-workspace--steps-named (project issue repositories)
  "Those of REPOSITORIES that ISSUE of PROJECT changes: (NAME DIR COMMAND) each.
REPOSITORIES: a merge's, (NAME . COMMAND) each.  One its labels don't name
isn't its."
  (let ((its (agent-workspace--steps-repositories project issue))
        (all (agent-workspace--flow-repositories project)))
    (cl-loop for (name . command) in repositories
             for dir = (cadr (assoc name all))
             when (rassoc dir its) collect (list name dir command))))

(iter-defun agent-workspace--steps-place-steps (issue name dir suite)
  "The steps finding what ISSUE has to merge in the repository NAME, in DIR.
A place, a plist: :name, :dir, :suite, SUITE, the command that tests it,
:branch, ISSUE's there, :commit, that it's at, :main, the branch it merges
into, and :ahead, non-nil if that hasn't all of it.  nil if ISSUE has no
branch there; an error if there's no repository."
  (unless (agent-workspace--steps-repository-p dir)
    (user-error "%s: no git repository there" (abbreviate-file-name (directory-file-name dir))))
  (when-let* ((found (iter-yield-from (agent-workspace--steps-branch-steps dir issue))))
    ;; The branch that Agent workflow merges into, which needn't be the one
    ;; checked out: told by another, an issue would pass, not merged.
    (let ((main (agent-workflow-main-branch dir)))
      (list :name name :dir dir :suite suite :branch (car found) :commit (cdr found) :main main
            :ahead (iter-yield-from (agent-workspace--ahead-p-steps dir (cdr found) main))))))

(iter-defun agent-workspace--steps-found-steps (project issue spec)
  "The steps finding the branches of ISSUE of PROJECT that SPEC goes by.
A plist: a merge's as `agent-workspace--steps-found-merge-steps' has it, a
command's with :changed, the folders `agent-workspace--steps-changed-steps'
gives, and, if it may be done for several issues, :own, non-nil if it has a
branch in PROJECT's own repository too: with no holds: or one that names it."
  (if (eq (plist-get spec :kind) 'merge)
      (iter-yield-from (agent-workspace--steps-found-merge-steps project issue spec))
    (let ((holds (plist-get spec :holds)))
      (list :changed (iter-yield-from (agent-workspace--steps-changed-steps project issue))
            :own (and (> (agent-workspace--steps-most-issues spec) 1)
                      (or (not holds) (member "project" holds))
                      (iter-yield-from (agent-workspace--steps-branch-steps project issue))
                      t)))))

(iter-defun agent-workspace--steps-changed-steps (project issue)
  "The steps finding which repositories have ISSUE's branch: their true folders.
Of those PROJECT's roles list, whatever ISSUE's labels say, and whether or
not there's something to merge: a command that runs again after it pushed
works on it still.  One that isn't there has none."
  (let ((found nil))
    (dolist (dir (seq-uniq (seq-mapcat #'cdr (agent-workspace--flow-repositories project))))
      (when (and (agent-workspace--steps-repository-p dir)
                 (iter-yield-from (agent-workspace--steps-branch-steps dir issue)))
        (push dir found)))
    (nreverse found)))

(iter-defun agent-workspace--steps-found-merge-steps (project issue spec)
  "The steps finding what SPEC, a merge, merges of ISSUE of PROJECT.
A plist, :places, those where it has a branch, in the order they merge,
PROJECT the last (`agent-workspace--steps-place-steps'), its name nil if
SPEC merges there alone, and :left, those that a SPEC in several
repositories doesn't name, with something to merge."
  (let ((named (agent-workspace--steps-named project issue (plist-get spec :repositories)))
        (several (agent-workspace--steps-several-p spec))
        (places nil)
        (left nil))
    (pcase-dolist (`(,name ,dir ,command) (append named (list (list (and several "project") (agent-workspace--flow-true-folder project)
                                                                    (plist-get spec :suite)))))
      (when-let* ((place (iter-yield-from (agent-workspace--steps-place-steps issue name dir command))))
        (push place places)))
    (pcase-dolist (`(,name . ,dir) (and several (agent-workspace--steps-repositories project issue)))
      (when (and (not (seq-some (lambda (its) (equal (cadr its) dir)) named))
                 (agent-workspace--steps-repository-p dir))
        (when-let* ((place (iter-yield-from (agent-workspace--steps-place-steps issue name dir nil)))
                    ((plist-get place :ahead)))
          (push place left))))
    (list :places (nreverse places) :left (nreverse left))))

(defun agent-workspace--steps-key (step)
  "What STEP, one of `agent-workspace--steps-queue', is found by: (ID . JOB).
Its issue moved on to another step, what was found for this one isn't its."
  (cons (plist-get step :id) (cdr (plist-get step :at))))

(iter-defun agent-workspace--steps-found-all-steps (project steps)
  "The steps finding the branches that each of STEPS of PROJECT goes by.
STEPS: as `agent-workspace--steps-queue' gives them.  (KEY . FOUND) each
\(`agent-workspace--steps-key', `agent-workspace--steps-found-steps'); FOUND
is `unknown' for one that can't be told: it says why once it begins."
  (let ((all nil))
    (dolist (step steps)
      (push (cons (agent-workspace--steps-key step)
                  (condition-case nil
                      (iter-yield-from (agent-workspace--steps-found-steps
                                        project (plist-get step :issue) (agent-workspace--steps-spec step)))
                    (error 'unknown)))
            all))
    all))

(defun agent-workspace--steps-to-merge (found)
  "The places of FOUND with something to merge."
  (seq-filter (lambda (place) (plist-get place :ahead)) (plist-get found :places)))

(defun agent-workspace--steps-merge (run)
  "Merge the branch of RUN's issue, its step a merge.
Its suite's file not trusted yet: you're asked first.  No branch, or one
that adds nothing: nothing to merge, done.  RUN a batch: each of its issues
has something to merge, or it wouldn't be in it."
  (pcase-let* ((works (agent-workspace--batch-works run))
               (work (car works))
               (`(,commands ,file ,hash ,trusted ,spec) (agent-workspace--steps-command run (plist-get work :issue)))
               ((map :id :found :unknown) work))
    (cond
     ;; Its flow's file changed since what it merges was looked for.
     ((not (equal spec (plist-get run :spec))) (agent-workspace--steps-over run))
     ((not trusted) (agent-workspace--steps-trust-ask run commands file hash (agent-workspace--steps-label run)))
     (unknown (agent-workspace--steps-broken work (format "its branches can't be looked for: %s" unknown)))
     ((or (cdr works) (agent-workspace--steps-to-merge found)) (agent-workspace--steps-merge-go run))
     ((plist-get found :places)
      (agent-workspace--steps-merge-done work (agent-workspace--steps-nothing-told (plist-get found :places))))
     (t (agent-workspace--steps-merge-done work (format "%s has no branch: nothing to merge" id))))))

(defun agent-workspace--steps-go-p (work place)
  "Non-nil if you agreed to what PLACE's branch changes of .agent-workflow/.
For WORK's issue, in that repository, and at that commit alone."
  (equal (plist-get place :commit)
         (cdr (assoc (cons (plist-get work :id) (plist-get place :dir))
                     (agent-workspace--steps-get (plist-get work :project) :go)))))

(defun agent-workspace--steps-merge-go (run &optional again)
  "Merge what RUN's issue has to, each branch once its suite, if any, passes.
In several repositories: all of them, or none.  Of a batch, for the next
half of its issues (`agent-workspace--batch-now'): their branches one after
another, one run of the suite for them all.  AGAIN: not its first merge, so
it's no start of their step."
  (pcase-let* (((map :project :spec) run)
               (works (agent-workspace--batch-now run))
               (ids (agent-workspace--batch-ids works))
               (together (cdr works))
               (several (agent-workspace--steps-several-p spec))
               ;; (PLACE . ITS KEYS) each, an issue of a batch having one.
               (merges (cl-loop for work in works append
                                (mapcar (lambda (place)
                                          (cons place (list :branch (plist-get place :branch) :name (plist-get work :id)
                                                            :go (agent-workspace--steps-go-p work place))))
                                        (agent-workspace--steps-to-merge (plist-get work :found)))))
               (places (mapcar #'car merges))
               ;; First: one that can't run begins nothing.
               (tests (lambda (place)
                        (append (list :suite (agent-workspace--steps-command-there
                                              run (plist-get place :suite)
                                              (if together '("BRANCHES" "MAIN_BRANCH") '("BRANCH" "BRANCHES" "MAIN_BRANCH")))
                                      :timeout agent-workspace--steps-timeout)
                                ;; An Agent workflow from before runs-on: has no such key.
                                (when (agent-workspace--steps-label run)
                                  (list :grace agent-workspace--steps-grace)))))
               (keys (if together (funcall tests (car places))
                       (mapcar (pcase-lambda (`(,place . ,its)) (append its (funcall tests place))) merges)))
               (suites (seq-keep (lambda (place)
                                   (when-let* ((suite (plist-get place :suite)))
                                     (concat (agent-workspace--steps-line suite) (agent-workspace--steps-on run)
                                             (and several (format " (%s)" (plist-get place :name))))))
                                 (if together (take 1 places) places)))
               (alone (not (or together several)))
               (over (lambda (result)
                       (agent-workspace--steps-call
                        run #'agent-workspace--steps-ended
                        run (list :does 'merge :works works :result result :place (and alone (car places)))))))
    (agent-workspace--steps-started
     run ids (format "merging %s%s, for %s%s%s" (mapconcat #'agent-workspace--steps-branch-told places ", ") (if again " again" "")
                     (agent-workspace--batch-told ids) (if together " together" "")
                     (if suites
                         (format ", once %s: %s" (if (cdr suites) "these pass" "this passes") (string-join suites ", "))
                       ""))
     again)
    (let ((merging
           (cond
            (together (apply #'agent-workflow-merge-batch project (mapcar #'cdr merges) over :name (car ids) keys))
            (several (agent-workflow-merge-branches
                      (cl-mapcar (lambda (place its) (cl-list* :project (plist-get place :dir) its)) places keys) over))
            (t (apply #'agent-workflow-merge-branch project (plist-get (car places) :branch) over
                      ;; Its :branch is no key of this one's.
                      (cddr (car keys)))))))
      (agent-workspace--steps-running run (lambda () (agent-workflow-merge-stop merging))))))

(defun agent-workspace--steps-started (run ids told &optional again)
  "RUN's step starts for issues IDS, TOLD saying what it does.
AGAIN: not its first run, so it's said in the room alone."
  (pcase-let (((map :project :job) run))
    (if again
        (agent-workspace-room-post project :kind 'issue :agent agent-workspace-coordinator-name
                                   :issue-id (car ids) :text told)
      (agent-workspace--steps-say project ids job "started" told))))

(defun agent-workspace--steps-as-several (place result)
  "RESULT, of the merge of PLACE's branch, as if it were one of several.
As `agent-workflow-merge-branches' gives it."
  (let ((its (append (list :project (plist-get place :dir)) result)))
    (append its (list :merges (list its)))))

(defun agent-workspace--steps-branch-told (place)
  "PLACE's branch in words: \"fix/a1b\", \"fix/a1b of lib\" in several."
  (pcase-let (((map :branch :name) place))
    (pcase name
      ('nil branch)
      ("project" (concat branch " of the project"))
      (_ (format "%s of %s" branch name)))))

(defun agent-workspace--steps-merged-told (merged)
  "What MERGED, (PLACE . RESULT) each, did: \"Merged fix/a1b into main (0123)\"."
  (concat "Merged "
          (mapconcat (pcase-lambda (`(,place . ,result))
                       (format "%s into %s (%s)" (agent-workspace--steps-branch-told place)
                               (or (plist-get result :into) "the main branch")
                               (truncate-string-to-width (or (plist-get result :commit) "") 10)))
                     merged ", ")))

(defun agent-workspace--steps-nothing-told (places)
  "That PLACES' main branches have all of their branches, in words."
  (concat (mapconcat (lambda (place)
                       (format "%s has all of %s" (or (plist-get place :main) "the main branch")
                               (agent-workspace--steps-branch-told place)))
                     places ", ")
          ": nothing to merge"))

(defun agent-workspace--steps-waits-told (place result)
  "Why PLACE's branch can't be merged yet, by RESULT, in words."
  (pcase-let (((map :into :why :files) result))
    (format "%s can't be merged into %s yet: %s%s" (agent-workspace--steps-branch-told place) (or into "the main branch")
            (string-trim-right (or why "it waits for you") "[. \n]+")
            (if files (format " (%s)" (string-join files ", ")) ""))))

(defun agent-workspace--steps-merge-done (work what)
  "WORK's merge is done: WHAT it did.
And the branches it left, in repositories its step doesn't name: said, so
that they aren't lost unseen."
  (let ((found (plist-get work :found)))
    (agent-workspace--steps-done
     work
     (if-let* ((left (plist-get found :left)))
         (format "%s. Not merged, as its flow's step doesn't name the repository: %s" what
                 (mapconcat #'agent-workspace--steps-branch-told left ", "))
       what)
     (mapcar (lambda (place) (cons (plist-get place :dir) (plist-get place :branch))) (plist-get found :places)))))

(defun agent-workspace--steps-merge-over (run works over)
  "RUN's merge, for WORKS, is OVER: its result.
As `agent-workflow-merge-branches' has it for one work, as
`agent-workflow-merge-batch' for several."
  (agent-workspace--steps-ran run)
  (pcase-let* (((map :result :files :status) over)
               (work (car works))
               (next (lambda ()
                       (agent-workspace--batch-next run "its merge" (lambda () (agent-workspace--steps-merge-go run t))))))
    (cond
     ((cdr works) (agent-workspace--steps-together-over run works over next))
     ;; What isn't of its branch keeps all those left from merging: asked once.
     ((or (eq result 'stopped) (and (eq result 'waiting) (not files))
          (and (eq result 'suite-failed) (agent-workspace--steps-machine-failed run status)))
      (agent-workspace--steps-merge-ended run work over))
     (t
      (agent-workspace--batch-ended run)
      (agent-workspace--steps-call work #'agent-workspace--steps-merge-ended work work over)
      (funcall next)))))

(defun agent-workspace--steps-together-over (run works over next)
  "The merge of WORKS, several of RUN's batch, is OVER; NEXT does the next half.
OVER: as `agent-workflow-merge-batch' has it.  One that can't be merged
leaves with its own outcome, and the others are merged without it.  A
conflict that may be with another of them: tried again after those.  A
suite that failed: halved."
  (pcase-let* (((map :project :job) run)
               ((map :result :why :status :merges) over)
               (its (cl-mapcar #'cons works merges))
               (those (lambda (test) (mapcar #'car (seq-filter (lambda (one) (funcall test (cdr one))) its))))
               (held (funcall those (lambda (merge) (eq (plist-get merge :result) 'held))))
               (later (funcall those (lambda (merge) (and (eq (plist-get merge :result) 'conflict) (plist-get merge :with)))))
               (waits (car (funcall those (lambda (merge) (and (eq (plist-get merge :result) 'waiting) (not (plist-get merge :files)))))))
               (place (lambda (work) (car (agent-workspace--steps-to-merge (plist-get work :found)))))
               (suite (plist-get (funcall place (car works)) :suite))
               (branches (mapconcat (lambda (work) (agent-workspace--steps-branch-told (funcall place work))) works ", "))
               (end (lambda (work &optional others)
                      (agent-workspace--steps-call
                       work #'agent-workspace--steps-merge-ended work work
                       (agent-workspace--steps-as-several (funcall place work) (cdr (assq work its))) others))))
    (pcase result
      ((or 'merged 'nothing)
       (agent-workspace--batch-ended run)
       (let ((merged (agent-workspace--batch-ids (funcall those (lambda (merge) (eq (plist-get merge :result) 'merged))))))
         (dolist (work works) (funcall end work (remove (plist-get work :id) merged))))
       (funcall next))
      ('stopped (agent-workspace--steps-broken run (agent-workspace--steps-stopped-told run)))
      ('suite-failed
       (if-let* ((how (agent-workspace--steps-machine-failed run status)))
           (agent-workspace--steps-suite-broke-ask run branches suite over how "Nothing was merged")
         (agent-workspace--batch-split run suite works (format "exit status %s" status))
         (funcall next)))
      ;; The main branch checked out elsewhere: no branch's own.
      ((guard waits) (agent-workspace--steps-merge-ended run waits (agent-workspace--steps-as-several (funcall place waits) (cdr (assq waits its)))))
      ((guard (length= held (length works)))
       (agent-workspace--steps-broken run (format "%s weren't merged: %s" branches (or why "no reason given"))))
      (_
       (plist-put run :halves (cl-list* held later (cdr (plist-get run :halves))))
       (dolist (work (seq-difference works (append held later) #'eq)) (funcall end work))
       (dolist (work later)
         (agent-workspace-room-post
          project :kind 'issue :agent agent-workspace-coordinator-name :issue-id (plist-get work :id)
          :text (format "%s, at %s: %s conflicts with %s, or with a branch merged before it: %s. It's tried again after those"
                        (plist-get work :id) job (agent-workspace--steps-branch-told (funcall place work))
                        (or (plist-get over :into) "the main branch")
                        (string-join (plist-get (cdr (assq work its)) :files) ", "))))
       (funcall next)))))

(defun agent-workspace--steps-stopped-told (run)
  "That RUN's merge was stopped, in words."
  (format "stopped after %s, nothing was merged" (agent-workspace--steps-took run)))

(defun agent-workspace--steps-suite-broke-ask (run what suite over how nothing)
  "Ask you what now: the machine that ran SUITE for RUN's merge failed, HOW.
WHAT: the branches merged with the main one, in words.  OVER: the merge's
result.  NOTHING: a sentence saying so was merged."
  (agent-workspace--steps-broke-ask
   run (format "%s%s broke on %s merged with %s: %s. %s.%s"
               (agent-workspace--steps-line suite) (agent-workspace--steps-on run)
               what (or (plist-get over :into) "the main branch") how nothing
               (agent-workspace--steps-output-told (plist-get over :log) (plist-get over :output)))))

(defun agent-workspace--steps-merge-ended (run work over &optional others)
  "WORK's merge ended as OVER says: its result, as one of several has it.
RUN: whom you're asked about when it isn't WORK's branch that's at fault:
WORK, or its batch.  OTHERS: the ids of the issues merged with it."
  (pcase-let* (((map :project :job :spec :found) work)
               ((map :result :into :files :why) over)
               (into (or into "the main branch"))
               (places (agent-workspace--steps-to-merge found))
               ;; Each with its own result, and those that ended as one does.
               (its (cl-loop for merge in (plist-get over :merges)
                             for place = (seq-find (lambda (place) (equal (plist-get place :dir) (plist-get merge :project)))
                                                   places)
                             when place collect (cons place merge)))
               (those (lambda (result) (seq-filter (lambda (one) (eq (plist-get (cdr one) :result) result)) its)))
               (place (or (car (seq-find (lambda (one) (equal (plist-get (cdr one) :project) (plist-get over :project))) its))
                          (car places)))
               (branch (agent-workspace--steps-branch-told place))
               (nothing (if (agent-workspace--steps-several-p spec) "Nothing was merged in any repository"
                          "Nothing was merged")))
    (pcase result
      ('merged (agent-workspace--steps-merge-done
                work (concat (agent-workspace--steps-merged-told (funcall those 'merged))
                             (if others (concat ", with " (agent-workspace--batch-told others)) ""))))
      ('nothing
       (agent-workspace--steps-merge-done
        work (agent-workspace--steps-nothing-told
              (mapcar (pcase-lambda (`(,place . ,merge)) (append (list :main (plist-get merge :into)) place)) its))))
      ('partly (agent-workspace--steps-partly work (funcall those 'merged) its place))
      ('conflict
       (let ((said (format "%s conflicts with %s in %s" branch into (string-join files ", "))))
         (agent-workspace--steps-failed
          work said (format "%s. %s: merge %s into the branch, and mend them there." said nothing into))))
      ((and 'suite-failed (let (and how (pred stringp)) (agent-workspace--steps-machine-failed work (plist-get over :status))))
       (agent-workspace--steps-suite-broke-ask run branch (plist-get place :suite) over how nothing))
      ('suite-failed
       (pcase-let ((`(,said . ,notes)
                    (agent-workspace--steps-suite-told branch into (plist-get place :suite) over nothing
                                                       (agent-workspace--steps-on work))))
         (agent-workspace--steps-failed work said notes)))
      ('waiting
       (let ((waits (mapconcat (pcase-lambda (`(,place . ,merge)) (agent-workspace--steps-waits-told place merge))
                               (funcall those 'waiting) "; ")))
         (agent-workspace--steps-ask
          run (format "%s, at %s: %s. What now?" (agent-workspace--batch-titles run) job waits)
          (list (agent-workspace--steps-again-answer project)
                (agent-workspace--steps-leave-answer project (agent-workspace--batch-ids (agent-workspace--batch-works run)) job waits)))))
      ('needs-go (agent-workspace--steps-go-ask work place (string-join files ", ") nothing))
      ('stopped (agent-workspace--steps-broken run (agent-workspace--steps-stopped-told run)))
      (_ (agent-workspace--steps-broken work (format "%s wasn't merged: %s" branch (or why "no reason given")))))))

(defun agent-workspace--steps-partly (work merged its place)
  "Ask you about WORK's merge, which landed in some repositories, not in all.
MERGED: those where it did, of ITS, all: (PLACE . RESULT) each.  PLACE: the
one that couldn't.  What landed has nothing to merge the next time."
  (pcase-let* ((result (cdr (assq place its)))
               ((map :why :files) result)
               (held (seq-remove (lambda (one) (or (eq (car one) place)
                                                   (memq (plist-get (cdr one) :result) '(merged nothing))))
                                 its)))
    (agent-workspace--steps-broken
     work
     (format "%s, but %s couldn't be: %s%s%s" (agent-workspace--steps-merged-told merged)
             (agent-workspace--steps-branch-told place)
             (string-trim-right (or why (format "%s" (plist-get result :result))) "[. \n]+")
             (if files (format " (%s)" (string-join files ", ")) "")
             (if held
                 (format ". Not merged either: %s"
                         (mapconcat (lambda (one) (agent-workspace--steps-branch-told (car one))) held ", "))
               "")))))

(defun agent-workspace--steps-go-ask (work place files nothing)
  "Ask you whether PLACE's branch may change FILES of its .agent-workflow/.
FILES: their names, in a string.  NOTHING: a sentence saying so was merged.
For WORK.  Your go is for that repository, at that commit, alone."
  (pcase-let* (((map :project :id :job :title) work)
               ((map :name :dir :commit) place)
               (branch (agent-workspace--steps-branch-told place))
               (why (format "%s changes what %s's workflows run (%s)" branch
                            (if (member name '(nil "project")) "the project" name) files))
               (notes (format "%s: the user didn't agree to it. %s." why nothing)))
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
                     (let ((key (cons id dir)))
                       (agent-workspace--steps-put
                        project :go (cons (cons key commit)
                                          (assoc-delete-all key (agent-workspace--steps-get project :go)))))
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

(defun agent-workspace--steps-done (work what &optional branches)
  "WORK's step is done: WHAT it did, said, and its issue moved on.
BRANCHES: merged, as `agent-workspace--steps-end' takes them, or nil."
  (pcase-let (((map :project :id :job) work))
    (agent-workspace--steps-say project id job "done" (format "%s, at %s: %s" id job what))
    (agent-workspace--steps-end work "done" what branches)))

(defun agent-workspace--steps-failed (work why notes)
  "WORK's step failed, WHY in a line: said, and its issue moved on with NOTES."
  (pcase-let (((map :project :id :job) work))
    (agent-workspace--steps-say project id job "failed" (format "%s failed at %s: %s" id job why))
    (agent-workspace--steps-end work "failed" notes)))

(defun agent-workspace--steps-line (command)
  "COMMAND, a script, on one line, cut if it's long: for the room."
  (truncate-string-to-width (string-join (split-string command "\n" t "[ \t]+") "; ") 60 nil nil t))

(defun agent-workspace--steps-suite-told (what into suite result &optional nothing on)
  "How SUITE failed on the merge of WHAT into INTO, by RESULT: (SAID . NOTES).
SAID: a line.  NOTES: its exit status, its output's end and its log.
NOTHING: how they say that nothing was merged, its own words by default.
ON: where SUITE ran, \" on heavy\", or nil."
  (pcase-let* (((map :status :output :log) result)
               (said (format "%s merged with %s doesn't pass %s%s: %s" what into (agent-workspace--steps-line suite) (or on "")
                             (if (eq status 'timeout) "stopped, it took too long" (format "exit status %s" status)))))
    (cons said (concat said ". " (or nothing "Nothing was merged") "." (agent-workspace--steps-output-told log output)))))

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

(iter-defun agent-workspace--steps-run-branches-steps (project issue)
  "The steps finding the branches ISSUE of PROJECT has: (BRANCH . BRANCHES).
BRANCH: PROJECT's, or else another repository's that ISSUE changes: with
nothing of its own in PROJECT, its branch there is gone once its agent left
it.  BRANCHES: those a merge of its flow merges, (DIR . BRANCH) each."
  (let* ((flow (car (agent-workspace--steps-at project issue)))
         (merged (mapcar #'cadr (agent-workspace--steps-named
                                 project issue
                                 (seq-mapcat (lambda (job) (plist-get (cdr job) :repositories)) (plist-get flow :jobs)))))
         (own (car (iter-yield-from (agent-workspace--steps-branch-steps project issue))))
         (first own)
         (branches (and own (list (cons project own)))))
    (pcase-dolist (`(,_ . ,dir) (agent-workspace--steps-repositories project issue))
      (when (and (agent-workspace--steps-repository-p dir) (or (not first) (member dir merged)))
        (when-let* ((branch (car (iter-yield-from (agent-workspace--steps-branch-steps dir issue)))))
          (unless first (setq first branch))
          (when (member dir merged) (push (cons dir branch) branches)))))
    (cons first (nreverse branches))))

(iter-defun agent-workspace--steps-run-all-branches-steps (works)
  "The steps finding the branches of each of WORKS' issues, in their order.
As `agent-workspace--steps-run-branches-steps' gives them."
  (let ((all nil))
    (dolist (work works)
      (push (iter-yield-from (agent-workspace--steps-run-branches-steps (plist-get work :project) (plist-get work :issue)))
            all))
    (nreverse all)))

(defun agent-workspace--steps-run (run)
  "Run the command of RUN's step, for its issue, in the main checkout.
Or, at a step with a runs-on:, on another machine, on a copy of it.  Its
flow's file not trusted yet: you're asked first.  RUN a batch: once, for all
of its issues."
  (pcase-let* ((works (agent-workspace--batch-works run))
               (`(,commands ,file ,hash ,trusted ,spec)
                (agent-workspace--steps-command run (plist-get (car works) :issue))))
    (cond
     ;; Its flow's file changed since what it holds was worked out.
     ((not (equal spec (plist-get run :spec))) (agent-workspace--steps-over run))
     ((not trusted) (agent-workspace--steps-trust-ask run commands file hash (agent-workspace--steps-label run)))
     (t
      (agent-workspace--git-go
       (agent-workspace--steps-run-all-branches-steps works) (plist-get run :project)
       (lambda (why found)
         (agent-workspace--steps-call
          run
          (lambda ()
            (if why
                (agent-workspace--steps-broken run (format "its branch can't be looked for: %s" why))
              (cl-loop for work in works for (branch . branches) in found
                       do (plist-put work :branch branch) (plist-put work :branches branches))
              (agent-workspace--steps-run-go run (car commands)))))))))))

(defun agent-workspace--steps-run-go (run command &optional again)
  "Run COMMAND for RUN, its issues' branches found.
Of a batch, for the next half of them (`agent-workspace--batch-now'); AGAIN:
not its first run, so it's no start of their step.
What it's told of the issues is in its environment alone: a branch's name is
data, never a part of a command."
  (pcase-let* (((map :project :job) run)
               (works (agent-workspace--batch-now run))
               (ids (agent-workspace--batch-ids works))
               (runs (agent-workspace--steps-command-there
                      run command (append (unless (cdr works) '("AGENT_WORKSPACE_ISSUE" "AGENT_WORKSPACE_BRANCH"))
                                          '("AGENT_WORKSPACE_BATCH" "AGENT_WORKSPACE_STEP"))))
               (told (format "running %s%s%s, for %s%s" (agent-workspace--steps-line command)
                             (agent-workspace--steps-on run) (if again " again" "")
                             (agent-workspace--batch-told ids) (if (cdr ids) " together" ""))))
    (agent-workspace--steps-started run ids told again)
    (let ((process (agent-workspace--steps-process
                    project runs
                    (append (agent-workspace--batch-environment works)
                            (list (concat "AGENT_WORKSPACE_PROJECT=" (directory-file-name (expand-file-name project)))
                                  (concat "AGENT_WORKSPACE_STEP=" job)))
                    (lambda (status output)
                      (agent-workspace--steps-call
                       run #'agent-workspace--steps-ended
                       run (list :does 'run :works works :command command :status status :output output))))))
      (agent-workspace--steps-running
       run (lambda ()
             (when (process-live-p process)
               (if (agent-workspace--steps-label run) (agent-workspace--steps-end-soon process)
                 (delete-process process))
               t))))))

(defun agent-workspace--steps-process (project command environment then)
  "COMMAND run by bash in PROJECT, in the background: its process.
ENVIRONMENT (\"NAME=VALUE\"...) is added to Emacs's, a \"NAME\" alone taken
out of it.  THEN is called once it ended, with its exit status, or in words
what killed it (\"killed by signal 9\"), and with its output, its errors in
it."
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

(defun agent-workspace--steps-run-over (run works command status output)
  "RUN's COMMAND, for WORKS, ended with STATUS and OUTPUT: 0 is done, 1 failed.
Failed for several, none is returned: it runs again on each half of them.
Any other, or a signal, is a command that broke, its machine that failed, or
one that you stopped: you're asked, no failure counted, once about all of
RUN's issues whose outcome isn't known."
  (agent-workspace--steps-ran run)
  (pcase-let* (((map :project :job :stopped) run)
               (ids (agent-workspace--batch-ids works))
               ;; Each issue's log, those in one run all of it.
               (log (car (mapcar (lambda (id) (agent-workspace--steps-log project id job output)) ids)))
               (told (agent-workspace--steps-output-told log output))
               (on (agent-workspace--steps-on run))
               (next (lambda ()
                       (agent-workspace--batch-next run (concat command on)
                                                    (lambda () (agent-workspace--steps-run-go run command t)))))
               (how (cond ((stringp status) status)
                          ((agent-workspace--steps-machine-failed run status))
                          (t (format "exit status %d" status)))))
    (pcase status
      (0 (agent-workspace--batch-ended run)
         (dolist (work works)
           (let ((others (remove (plist-get work :id) ids)))
             (agent-workspace--steps-call
              work #'agent-workspace--steps-done
              work (format "Ran %s%s%s: it passed" command on
                           (if others (concat ", with " (agent-workspace--batch-told others)) ""))
              (plist-get work :branches))))
         (funcall next))
      ((and 1 (guard (not (cdr works))))
       (agent-workspace--batch-ended run)
       (agent-workspace--steps-call
        (car works) #'agent-workspace--steps-failed
        (car works) (format "%s%s: %s" (agent-workspace--steps-line command) on how)
        (format "%s%s failed: %s.%s" command on how told))
       (funcall next))
      ((and 1 (guard (not stopped)))
       (agent-workspace--batch-split run command works how)
       (funcall next))
      (_ (agent-workspace--steps-broke-ask
          run (format "%s%s %s.%s" command on
                      ;; Ended by itself just before: as it ended.  One on
                      ;; another machine isn't killed: it ends once told to.
                      ;; Failed for several, it would have run again.
                      (if (and stopped (or (stringp status) (eql status 1)
                                           (and (agent-workspace--steps-label run) (eql status 130))))
                          (format "was stopped after %s" (agent-workspace--steps-took run))
                        (concat "broke: " how))
                      told))))))

;; ====== ITS BRANCHES, MERGED ======

(defun agent-workspace--steps-merged (project move branches)
  "MOVE, made, left an issue of PROJECT closed: BRANCHES, its, are removed.
\(DIR . BRANCH) each, DIR its repository.  Nothing if it isn't closed (a
later step may want them)."
  (let ((id (plist-get (plist-get move :issue) :id)))
    (agent-workspace--steps-put project :go (seq-remove (lambda (go) (equal (caar go) id))
                                                        (agent-workspace--steps-get project :go)))
    (when (and branches (equal (plist-get move :status) "closed"))
      (agent-workspace--steps-tidy project branches))))

(iter-defun agent-workspace--steps-tidy-own-steps (project branch)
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

(iter-defun agent-workspace--steps-tidy-other-steps (project dir branch)
  "The steps deleting BRANCH, merged, of another repository, DIR.
As `agent-workspace--steps-tidy-own-steps' does PROJECT's: the worktree
that an agent has of it goes with it (worktree-repositories.el), once the
agent is at rest, with nothing uncommitted and no command running there."
  (let* ((worktree nil)
         (holder (iter-yield-from (agent-workspace--branch-holder-steps dir branch)))
         (agent (and holder
                     (seq-find (lambda (agent)
                                 (setq worktree (seq-find (lambda (one)
                                                            (agent-workspace--same-dir-p (plist-get one :worktree) holder))
                                                          (agent-workspace-agent-repositories agent))))
                               (agent-workspace-agents project)))))
    (cond ((not holder) (iter-yield-from (agent-workspace--branch-drop-steps dir branch)) nil)
          ((not agent) nil)
          ;; Kept for good, which isn't to be tried at each turn's end.
          ((iter-yield-from (agent-workspace--ahead-p-steps
                             dir branch (iter-yield-from (agent-workspace--main-branch-steps dir))))
           nil)
          ((or (memq (agent-workspace-agent-state agent) '(working hand))
               (agent-workspace--opening-p agent)
               (iter-yield-from (agent-workspace--repository-held
                                 (list :branch branch :name (plist-get worktree :name)) holder agent)))
           'later)
          (t (iter-yield-from (agent-workspace--opening-steps agent (agent-workspace--repositories-tidy-steps agent)))
             nil))))

(iter-defun agent-workspace--steps-tidy-steps (project branches)
  "The steps deleting BRANCHES, merged, of PROJECT and of other repositories.
\(DIR . BRANCH) each.  One after the other, as one agent may have several.
They return those an agent still uses.  One that can't be deleted keeps no
other: it's said."
  (let ((later nil))
    (pcase-dolist (`(,dir . ,branch) branches)
      (condition-case err
          (when (eq 'later (iter-yield-from
                            (if (agent-workspace--same-dir-p dir project)
                                (agent-workspace--steps-tidy-own-steps project branch)
                              (agent-workspace--steps-tidy-other-steps project dir branch))))
            (push (cons dir branch) later))
        (error (message "%s, merged, not deleted: %s" branch (error-message-string err)))))
    (nreverse later)))

(defun agent-workspace--steps-tidy (project branches)
  "PROJECT's BRANCHES, merged, their issue closed, deleted in the background.
\(DIR . BRANCH) each.  An agent works on one still, or has changes not
committed there: once its turn ends (`agent-workspace--steps-state-h')."
  (agent-workspace--git-go
   (agent-workspace--steps-tidy-steps project branches) project
   (lambda (why later)
     (when why (message "Merged branches not deleted: %s" why))
     (when (and later (agent-workspace-agents project))
       (agent-workspace--steps-put project :left (seq-union later (agent-workspace--steps-get project :left)))))))

(defun agent-workspace--steps-state-h (agent _old new)
  "AGENT's state is NEW: at rest, the merged branches it had are removed.
In `agent-workspace-state-change-functions'."
  (let ((project (agent-workspace-agent-project agent)))
    (when-let* (((not (memq new '(working hand))))
                (left (agent-workspace--steps-get project :left)))
      (agent-workspace--steps-put project :left nil)
      (agent-workspace--steps-tidy project left))))

(provide 'agent-workspace-coordinator-steps)

;;; agent-workspace-coordinator-steps.el ends here
