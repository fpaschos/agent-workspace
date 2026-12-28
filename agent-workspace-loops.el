;;; agent-workspace-loops.el --- Loops: an agent taking the next ready issue  -*- lexical-binding: t; -*-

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

;; Loops: an agent that, once free, takes the next ready issue of its role by
;; itself, or naps and says so.
;;
;; On for a new agent whose role has labels, in a project whose issues Beads
;; tracks (`agent-workspace-loop', agent-workspace.el: said in the
;; room as it joins); off for the others.  L turns an agent's on or off (its
;; bar shows ↻).  A crew started again from crew.json brings a looping agent
;; back awake: it takes the next ready issue (one put to sleep stays asleep).
;; With `agent-workspace-loop' nil, a new agent doesn't loop, and one started
;; again comes back asleep, still looping: reopening never starts work by
;; itself, waking it does.
;;
;; Free: at rest (at the desk, done or napping), nothing queued for it, and no
;; issue in progress of its own (bd): the one it had is closed, or handed over.
;; A turn that ended with its issue still in progress is done, and takes
;; nothing: reminded once to say how its part ended, then you're asked
;; (unfinished.el); closed or handed on, it's free.  A raised hand
;; isn't at rest.  Free, it takes the next issue: one you gave it first (t:
;; sent to it at once, or after its turn), else the next ready one its role's
;; labels say, P0 first, then P1..., claimed as itself (bd ready --claim, as
;; BEADS_ACTOR): atomic, so two looping agents never get the same one.  Then
;; it's started on it, on its branch, in a fresh session (start-issue.el).
;;
;; Not the loop's own: whether an agent is free (free.el), an issue you give
;; (give.el), the watch on .beads (beads-watch.el).
;;
;; None left: it naps, "napping: nothing to do" (☾), said once in the room
;; and to `agent-workspace-nap-functions' (a notification), not again until it
;; took an issue.  It wakes when one comes: its project's .beads changing
;; (beads-watch.el), a look every `agent-workspace-loop-check' minutes
;; (none while one runs: its answer is as new), or another part calling
;; `agent-workspace-loop-wake'.  A look that finds nothing says nothing.
;; A napping agent is free: a message to it starts a turn, and it naps
;; again after, quietly, if nothing came.
;;
;; Its branch still used by another agent (its turn on the issue not over,
;; changes not committed there, a command running in its worktree of another
;; repository: `agent-workspace--issue-held-steps'): no failure.  The issue is
;; given back and left for later, said once, and it takes the next ready one.
;; Each look after (.beads changing, an agent's turn or background work
;; ending, every few minutes) asks again whether it's free, without claiming
;; it; with none but such issues left, it doesn't nap.  An agent that left an
;; issue with changes not committed on its branch takes that one first, if it's
;; still ready for it (`agent-workspace--issue-left').  A give-back
;; failing (bd's error, or no answer in time) is said in the room and tried
;; again until it's made (issues.el, `agent-workspace--give-back-failed'):
;; the issue isn't taken for one it works on meanwhile.
;;
;; A failure: its turn stopped on an error, its session didn't start, its
;; worktree had changes not committed (no branch for the issue), or bd
;; failed.  It tries again `agent-workspace-loop-retry' seconds later: the same
;; issue again, in its session (a fresh one if it had none, or no issue); bd
;; again.  After `agent-workspace-loop-failures' in a row it stops: stuck,
;; saying why.  A turn that ends without an error breaks the row.  Its loop
;; turned on again (L twice, or bin/agent-workspace loop NAME on, off first or
;; not) starts it again: on with the issue it holds, else the next; r, Z twice
;; or bin/agent-workspace wake too, fresh, waiting for you if it holds one.  (A
;; turn that ends with its issue in progress isn't one: unfinished.el.)

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--at-rest-p "agent-workspace-free")
(declare-function agent-workspace--bd-ask "agent-workspace-issues")
(declare-function agent-workspace--bd-give-back "agent-workspace-issues")
(declare-function agent-workspace--bd-issue "agent-workspace-issues")
(declare-function agent-workspace--beads-p "agent-workspace-beads-watch")
(declare-function agent-workspace--beads-unwatch "agent-workspace-beads-watch")
(declare-function agent-workspace--beads-watch-update "agent-workspace-beads-watch")
(declare-function agent-workspace--current "agent-workspace-app")
(declare-function agent-workspace--give-back-of "agent-workspace-issues")
(declare-function agent-workspace--give-due "agent-workspace-give")
(declare-function agent-workspace--issue-know "agent-workspace-flow-prompt")
(declare-function agent-workspace--issue-left-id "agent-workspace-repositories")
(declare-function agent-workspace--issues-held-then "agent-workspace-worktree")
(declare-function agent-workspace--note-turn "agent-workspace-free")
(declare-function agent-workspace--room-say "agent-workspace-room")
(declare-function agent-workspace--start "agent-workspace-session")
(declare-function agent-workspace--start-issue "agent-workspace-start-issue")
(declare-function agent-workspace--start-issue-prompt "agent-workspace-start-issue")
(declare-function agent-workspace--steps-soon "agent-workspace-steps")
(declare-function agent-workspace-once-p "agent-workspace-once")
(declare-function agent-workspace-paused-p "agent-workspace-pause")

;; agent-workspace.el's; saved.el's, loaded after.
(defvar agent-workspace-loop)
(defvar agent-workspace--crew-loading)
;; give.el's.
(defvar agent-workspace--given)

;; ====== VARIABLES ======

(defcustom agent-workspace-loop-failures 3
  "Failures in a row after which a looping agent stops: stuck, saying why."
  :type 'natnum
  :group 'agent-workspace)

(defcustom agent-workspace-loop-retry 30
  "Seconds a looping agent waits after a failure, before it tries again.
Those between two tries at giving an issue back too, bd failing."
  :type 'number
  :group 'agent-workspace)

(defcustom agent-workspace-loop-check 5
  "Minutes between two looks at the project's issues for its napping agents.

Minutes between two looks at the project's issues for its napping agents
\(besides one each time its .beads changes).  nil: none."
  :type '(choice number (const nil))
  :group 'agent-workspace)

(defvar agent-workspace-nap-functions nil
  "Called with a looping agent that found no issue left for it: it naps.
Once, until it takes an issue again.")

(defvar agent-workspace--loop-runs (make-hash-table :test #'eq :weakness 'key)
  "A looping agent's run, a plist:
:failures (in a row), :busy (its bd command running), :again (a look
asked for meanwhile), :timer (its next try, after a failure), :asking (bd
asked of its issue, for that try), :stopped
\(too many failures), :napped (its nap said), :paused (its role without
labels: said), :held (the issues left for later, their branch used by
another agent: (ID TYPE TITLE LABELS) each).")

(defvar agent-workspace--loop-starting nil
  "Non-nil while a loop starts its agent's session:
its run goes on (one you start begins it again).")

;; ====== ITS RUN ======

(defun agent-workspace-loop-p (agent)
  "Non-nil if AGENT loops."
  (agent-workspace-agent-loop agent))

(defun agent-workspace--loop-get (agent key)
  "KEY of AGENT's run."
  (plist-get (gethash agent agent-workspace--loop-runs) key))

(defun agent-workspace--loop-put (agent key value)
  "KEY of AGENT's run now VALUE."
  (puthash agent (plist-put (gethash agent agent-workspace--loop-runs) key value)
           agent-workspace--loop-runs))

(defun agent-workspace--loop-cancel (agent)
  "AGENT's try again to come, cancelled."
  (when-let* ((timer (agent-workspace--loop-get agent :timer)))
    (cancel-timer timer)
    (agent-workspace--loop-put agent :timer nil)))

(defun agent-workspace--loop-reset (agent)
  "AGENT's run begun again: no failures, not stopped, its nap to be said."
  (agent-workspace--loop-cancel agent)
  (dolist (key '(:failures :stopped :napped :held :paused))
    (agent-workspace--loop-put agent key nil)))

(defun agent-workspace--loop-active-p (agent)
  "Non-nil if AGENT's loop runs:
on, AGENT in its crew, its session running, not stopped, its crew not
paused."
  (and (agent-workspace-agent-loop agent)
       (not (agent-workspace-paused-p (agent-workspace-agent-project agent)))
       (memq agent (agent-workspace-agents (agent-workspace-agent-project agent)))
       (agent-workspace-live-p agent)
       (not (agent-workspace--loop-get agent :stopped))))

(defun agent-workspace--loop-labels (agent)
  "AGENT's role's labels: the issues it's for."
  (plist-get (agent-workspace-role agent) :labels))

;; ====== BD ======

(defun agent-workspace--loop-line (text)
  "TEXT's first line that isn't empty, or \"no output\"."
  (or (seq-find (lambda (line) (not (string-empty-p line)))
                (mapcar #'string-trim (split-string (or text "") "\n")))
      "no output"))

(defun agent-workspace--loop-bd (agent args callback)
  "Run bd with ARGS as AGENT (BEADS_ACTOR its name), in its project.

Run bd with ARGS as AGENT (BEADS_ACTOR its name), in its project, in the
background; CALLBACK with (ok . JSON) or (error . WHY)."
  (let* ((default-directory (agent-workspace-agent-project agent))
         (process-environment (cons (concat "BEADS_ACTOR=" (agent-workspace-agent-name agent))
                                    process-environment))
         (output (generate-new-buffer " *agent-workspace loop bd*"))
         (errors (make-pipe-process :name "agent-workspace-loop-bd errors" :noquery t
                                    :buffer (generate-new-buffer " *agent-workspace loop bd errors*"))))
    (cl-flet ((done ()
                (let ((why (with-current-buffer (process-buffer errors) (buffer-string))))
                  (delete-process errors)
                  (kill-buffer (process-buffer errors))
                  (kill-buffer output)
                  why)))
      (condition-case err
          (make-process
           :name "agent-workspace-loop-bd" :buffer output :stderr errors
           :command (cons "bd" args) :connection-type 'pipe :noquery t
           :sentinel
           (lambda (process _event)
             (unless (process-live-p process)
               (let* ((text (with-current-buffer output (buffer-string)))
                      (why (done)))
                 (funcall callback
                          (if (eql (process-exit-status process) 0)
                              (condition-case nil
                                  (cons 'ok (json-parse-string text :object-type 'alist :array-type 'list
                                                               :null-object nil :false-object nil))
                                (error (cons 'error (concat "bd answered no JSON: "
                                                            (agent-workspace--loop-line text)))))
                            (cons 'error (format "bd %s failed: %s" (car args)
                                                 (agent-workspace--loop-line
                                                  (if (string-blank-p why) text why))))))))))
        (error
         (done)
         (funcall callback (cons 'error (concat "bd: " (error-message-string err)))))))))

;; ====== TAKING THE NEXT ISSUE ======

(defun agent-workspace--loop-soon (agent)
  "AGENT looks for its next issue in a moment.

AGENT looks for its next issue in a moment (once `agent-shell' is done
with its turn: a message queued for it goes first)."
  (run-at-time 0 nil #'agent-workspace--loop-look agent))

(defun agent-workspace--loop-answered (agent)
  "AGENT's bd command answered (and its answer used):
nothing running for it now.  Non-nil if a look was asked for meanwhile:
done now."
  (agent-workspace--loop-put agent :busy nil)
  (when (agent-workspace--loop-get agent :again)
    (agent-workspace--loop-put agent :again nil)
    (agent-workspace--loop-look agent)
    t))

(defun agent-workspace--loop-safely (agent function)
  "Call FUNCTION, AGENT's loop going on: an error in it, a failure."
  (condition-case err
      (funcall function)
    (error (agent-workspace--loop-failed agent (error-message-string err)))))

(defun agent-workspace--loop-look (agent &optional poll)
  "AGENT, looping and at rest, looks for its next issue:
free, it takes one or naps; its issue still in progress, it waits (for
you to look).  POLL: its look every few minutes, nothing while its bd
command runs."
  (cond
   ((not (and (agent-workspace--loop-active-p agent) (agent-workspace--at-rest-p agent))))
   ;; Its bd command running: it looks again once that answers (.beads
   ;; changed meanwhile: its answer may be old). Not for its look every
   ;; few minutes, which knows of no change: that one's answer is as new,
   ;; and a bd slower than those looks never left it idle, each look
   ;; started as the one before answered.
   ((agent-workspace--loop-get agent :busy)
    (unless poll (agent-workspace--loop-put agent :again t)))
   ;; A try again to come, after a failure: it waits for it.
   ((agent-workspace--loop-get agent :timer))
   ((eq (agent-workspace-agent-state agent) 'nap) (agent-workspace--loop-claim agent))
   (t
    (agent-workspace--loop-put agent :busy t)
    (agent-workspace--loop-bd
     agent (list "list" "--status" "in_progress" "--assignee" (agent-workspace-agent-name agent)
                 "--json" "--limit" "0")
     (lambda (answer)
       ;; Its answer used even when another look was asked for meanwhile
       ;; (.beads changing, its look every few minutes), then that one:
       ;; thrown away instead, a bd slower than those never got anywhere.
       (unwind-protect
           (progn
             (agent-workspace--loop-put agent :busy nil)
             (when (and (agent-workspace--loop-active-p agent)
                        (agent-workspace--at-rest-p agent))
               (agent-workspace--loop-safely
                agent
                (lambda ()
                  (pcase (if (eq (car answer) 'ok)
                             ;; Not those it gave back, bd failing: still
                             ;; its in bd until a next try is made.
                             (cons 'ok (seq-remove (lambda (issue)
                                                     (agent-workspace--give-back-of agent (alist-get 'id issue)))
                                                   (cdr answer)))
                           answer)
                    (`(error . ,why) (agent-workspace--loop-failed agent why))
                    (`(ok . ,(and doing (pred consp)))
                     ;; Its issue still in progress: it waits. One it claimed
                     ;; itself noted as its issue.
                     (unless (seq-find (lambda (issue) (equal (alist-get 'id issue) (agent-workspace-agent-issue agent)))
                                       doing)
                       (agent-workspace--note-issue agent (alist-get 'id (car doing)) (alist-get 'title (car doing)))))
                    (_
                     ;; Free: the issue it had is done (closed, or handed over).
                     (when (agent-workspace-agent-issue agent)
                       (agent-workspace--note-issue agent nil))
                     (agent-workspace--loop-claim agent)))))))
         ;; A claim it started is busy now: its own answer looks again.
         (unless (agent-workspace--loop-get agent :busy)
           (agent-workspace--loop-answered agent))))))))

(defun agent-workspace--loop-held-then (agent then)
  "The issues AGENT left for later whose branch is free now, forgotten.
Ready for it again; one git can't be asked about stays.  In the
background, then THEN called."
  (let ((asked (agent-workspace--loop-get agent :held)))
    (agent-workspace--issues-held-then
     agent asked
     (lambda (held)
       (agent-workspace--loop-put
        agent :held (seq-remove (lambda (issue) (and (memq issue asked) (not (memq issue held))))
                                (agent-workspace--loop-get agent :held)))
       (funcall then)))))

(defun agent-workspace--loop-next (agent issues)
  "The first of ISSUES, ready (bd's), AGENT can claim, none left for later.
One assigned to it first, then the one it left with changes not committed
\(`agent-workspace--issue-left-id'), which its worktree is on still: it can
take no other; else one nobody has.  Those left for later
that are no longer ready (closed, taken) are forgotten; not one whose
give-back bd hasn't made yet."
  (let* ((held (seq-filter (lambda (held)
                             (or (seq-some (lambda (issue) (equal (alist-get 'id issue) (car held))) issues)
                                 (agent-workspace--give-back-of agent (car held))))
                           (agent-workspace--loop-get agent :held)))
         (free (seq-remove (lambda (issue) (assoc (alist-get 'id issue) held)) issues)))
    (agent-workspace--loop-put agent :held held)
    (let ((left (agent-workspace--issue-left-id agent))
          (nobodys (seq-filter (lambda (issue) (member (alist-get 'assignee issue) '(nil ""))) free)))
      (or (seq-find (lambda (issue) (equal (alist-get 'assignee issue) (agent-workspace-agent-name agent))) free)
          (seq-find (lambda (issue) (equal (alist-get 'id issue) left)) nobodys)
          (car nobodys)))))

(defun agent-workspace--loop-claim (agent)
  "AGENT, free, claims the next ready issue of its role's labels.

AGENT, free, claims the next ready issue of its role's labels (bd, as
itself): one you assigned to it first (open: bd ready
--claim skips those), else the first nobody has; takes it, or naps if
there's none.  With issues left for later, those whose branch is free
forgotten first (`agent-workspace--loop-held-then'), the ready ones listed
and the first other claimed by its id: bd ready --claim can't leave one
out.  The same with one it left with changes not committed: that one
first.  Its worktree with changes not committed (no branch for an issue
there): found as it takes one (its branch not
opened), the issue given back, a failure; not before each look (git
status for every napping agent at each change)."
  (if-let* ((labels (agent-workspace--loop-labels agent)))
      (progn
        (when (agent-workspace--loop-get agent :paused)
          (agent-workspace--loop-put agent :paused nil)
          (agent-workspace--room-say agent 'note (format "▶ goes on: its role, %s, has labels again"
                                                         (agent-workspace-agent-role agent))))
        (if (not (agent-workspace--loop-get agent :held))
            (agent-workspace--loop-claim-next agent labels)
          (agent-workspace--loop-put agent :busy t)
          (agent-workspace--loop-held-then
           agent (lambda ()
                   (if (and (agent-workspace--loop-active-p agent) (agent-workspace--at-rest-p agent))
                       (agent-workspace--loop-claim-next agent labels)
                     (agent-workspace--loop-answered agent))))))
    ;; Its role without labels now (its file being edited, broken, gone from
    ;; the branch checked out): paused, its loop kept.
    (agent-workspace--loop-pause agent)))

(defun agent-workspace--loop-claim-next (agent labels)
  "AGENT, free, claims the next ready issue of LABELS, none left for later.
See `agent-workspace--loop-claim'."
  (let* ((listed (or (agent-workspace--loop-get agent :held) (agent-workspace--issue-left-id agent)))
         (filters (list "--label-any" (string-join labels ",") "--exclude-type" "epic" "--json"))
         (taking nil)
         (claimed
          (lambda (answer)
            (unwind-protect
                (agent-workspace--loop-safely
                 agent
                 (lambda ()
                   (let ((issue (and (eq (car answer) 'ok) (car (cdr answer)))))
                     (cond
                      ((not (and (agent-workspace--loop-active-p agent) (agent-workspace--at-rest-p agent)))
                       ;; No longer free (its loop turned off, given a message,
                       ;; put to sleep, its crew closed): the issue claimed for
                       ;; it given back.
                       (when issue (agent-workspace--bd-give-back agent (alist-get 'id issue))))
                      ;; Listed, then claimed by another first: the next.
                      ((and listed (eq (car answer) 'error) (string-search "already claimed" (cdr answer)))
                       (agent-workspace--loop-put agent :again t))
                      ((eq (car answer) 'error) (agent-workspace--loop-failed agent (cdr answer)))
                      (issue (agent-workspace--start-issue agent issue)
                             (setq taking t))
                      (t (agent-workspace--loop-nap agent))))))
              ;; Taking one, it's busy until it has it.
              (unless taking
                (agent-workspace--loop-answered agent))))))
    (agent-workspace--loop-put agent :busy t)
    (agent-workspace--loop-bd
     agent (append (if listed
                       (list "ready" "--limit" "0")
                     (list "ready" "--assignee" (agent-workspace-agent-name agent)))
                   filters)
     (lambda (answer)
       (let ((next (and (eq (car answer) 'ok)
                        (if listed (agent-workspace--loop-next agent (cdr answer)) (cadr answer)))))
         (condition-case err
             (cond
              ((eq (car answer) 'error) (funcall claimed answer))
              ;; Assigned to it, or the first of those listed:
              ;; claimed (in progress, its).
              (next (agent-workspace--loop-bd
                     agent (list "update" (alist-get 'id next) "--claim" "--json") claimed))
              (listed (funcall claimed '(ok)))
              (t (agent-workspace--loop-bd agent (append (list "ready" "--claim") filters) claimed)))
           (error (funcall claimed (cons 'error (error-message-string err))))))))))

(defun agent-workspace--loop-pause (agent)
  "AGENT's role has no labels now: it naps, its loop on, said once;
its next look, its role's labels back, goes on
\(`agent-workspace--loop-claim')."
  (unless (eq (agent-workspace-agent-state agent) 'nap)
    (agent-workspace--set-state agent 'nap))
  (unless (agent-workspace--loop-get agent :paused)
    (agent-workspace--loop-put agent :paused t)
    (agent-workspace--room-say agent 'note (format "⏸ paused: its role, %s, has no labels now; goes on once it has"
                                                   (agent-workspace-agent-role agent)))))

(defun agent-workspace--loop-nap (agent)
  "AGENT, free, found no issue for it: it naps, said once.
One left for later: there's something to do still, it stays as it is."
  (unless (agent-workspace--loop-get agent :held)
    (unless (eq (agent-workspace-agent-state agent) 'nap)
      (agent-workspace--set-state agent 'nap))
    (unless (agent-workspace--loop-get agent :napped)
      (agent-workspace--loop-put agent :napped t)
      (agent-workspace--room-say agent 'note (concat "☾ " (agent-workspace-state-text agent)))
      (run-hook-with-args 'agent-workspace-nap-functions agent))))

;; ====== FAILURES ======

(defun agent-workspace--loop-failed (agent why)
  "AGENT's loop failed, WHY:
it tries again in a moment, or stops after too many in a row."
  (let ((n (1+ (or (agent-workspace--loop-get agent :failures) 0))))
    (agent-workspace--loop-put agent :failures n)
    (if (>= n agent-workspace-loop-failures)
        (agent-workspace--loop-stop agent n why)
      (agent-workspace--loop-cancel agent)
      (agent-workspace--room-say agent 'note (format "↻ tries again in %ss: %d of %d failures in a row"
                                                     agent-workspace-loop-retry n agent-workspace-loop-failures))
      (agent-workspace--loop-put agent :timer (run-at-time agent-workspace-loop-retry nil
                                                           #'agent-workspace--loop-retry agent)))))

(defun agent-workspace--loop-stuck (agent)
  "AGENT, looping, got stuck (its turn's error, its session not started):
a failure, if it still is.  Run once its error is set."
  (when (and (eq (agent-workspace-agent-state agent) 'stuck)
             (agent-workspace-agent-loop agent)
             (memq agent (agent-workspace-agents (agent-workspace-agent-project agent)))
             (not (agent-workspace--loop-get agent :stopped))
             (not (agent-workspace--loop-get agent :timer)))
    (agent-workspace--loop-failed agent (car (split-string (or (agent-workspace-agent-error agent) "an error")
                                                           "\n")))))

(defun agent-workspace--loop-retry (agent &optional issue)
  "AGENT tries again after a failure:
stuck, the same issue again in its session (started again if it has
none); at rest, it looks again.  ISSUE: bd's alist of its issue, if bd
just said it."
  (agent-workspace--loop-put agent :timer nil)
  (when (and (agent-workspace-agent-loop agent)
             (memq agent (agent-workspace-agents (agent-workspace-agent-project agent)))
             (not (agent-workspace--loop-get agent :stopped)))
    (pcase (agent-workspace-agent-state agent)
      ('stuck
       (if-let* ((id (agent-workspace-agent-issue agent)))
           ;; What its prompt says of it, asked of bd in the background.
           (unless (agent-workspace--loop-get agent :asking)
             (agent-workspace--loop-put agent :asking t)
             (agent-workspace--issue-know
              agent id issue
              (lambda (known)
                (agent-workspace--loop-put agent :asking nil)
                (when (and (eq (agent-workspace-agent-state agent) 'stuck)
                           (equal (agent-workspace-agent-issue agent) id)
                           (agent-workspace-agent-loop agent)
                           (memq agent (agent-workspace-agents (agent-workspace-agent-project agent)))
                           (not (agent-workspace--loop-get agent :stopped)))
                  (let ((agent-workspace--issue-known known))
                    (agent-workspace--loop-retry-stuck agent))))))
         (agent-workspace--loop-retry-stuck agent)))
      ((or 'desk 'done 'nap) (agent-workspace--loop-look agent)))))

(defun agent-workspace--loop-retry-stuck (agent)
  "AGENT, stuck, goes on: the same issue again, if it has one."
  ;; Its session started again if it has none, or no issue (then, at the
  ;; desk, it looks).
  (unless (and (agent-workspace-agent-issue agent) (buffer-live-p (agent-workspace-agent-buffer agent)))
    (let ((agent-workspace--loop-starting t)
          (agent-workspace--issue-prompt-follows t))
      (agent-workspace--start agent)))
  (when (and (agent-workspace-agent-issue agent) (agent-workspace-live-p agent))
    (agent-workspace--start-issue-prompt agent)))

(defun agent-workspace--loop-start-again (agent)
  "AGENT, stuck, its loop turned on by you: tried again now, as after a failure.
The issue it holds gone on with, if it's still in progress and its (bd
asked, in the background: it may have been stuck for long); else the next
one.  Started again, put to sleep or gone meanwhile: nothing more."
  (let ((id (agent-workspace-agent-issue agent))
        (name (agent-workspace-agent-name agent)))
    (cond
     ((not id) (agent-workspace--loop-retry agent))
     ;; Asked already: that answer goes on.
     ((agent-workspace--loop-get agent :asking))
     (t
      (agent-workspace--loop-put agent :asking t)
      (agent-workspace--bd-wait-put agent t)
      (agent-workspace--bd-ask
       (agent-workspace-agent-project agent) name (list "show" id "--json")
       (lambda (result)
         (agent-workspace--loop-put agent :asking nil)
         (agent-workspace--bd-wait-put agent nil)
         (when (and (eq (agent-workspace-agent-state agent) 'stuck)
                    (equal (agent-workspace-agent-issue agent) id))
           ;; bd not saying: still its.
           (let ((issue (agent-workspace--bd-issue result)))
             (when (and issue
                        (not (and (equal (alist-get 'status issue) "in_progress")
                                  (equal (alist-get 'assignee issue) name))))
               (agent-workspace--note-issue agent nil)
               (setq issue nil))
             (agent-workspace--loop-retry agent issue)))))))))

(defun agent-workspace--loop-stop (agent n why)
  "AGENT stops looping after N failures in a row, the last WHY:
stuck, saying so (its loop stays on; what starts it again: the top of
this file)."
  (let ((text (format "stopped looping, %d failures in a row: %s" n why)))
    (agent-workspace--loop-cancel agent)
    (agent-workspace--loop-put agent :stopped t)
    (setf (agent-workspace-agent-error agent) text)
    (if (eq (agent-workspace-agent-state agent) 'stuck)
        (progn (agent-workspace--changed agent 'state)
               (agent-workspace--room-say agent 'stuck (concat "stuck: " text)))
      ;; Said by the room as it's stuck.
      (agent-workspace--set-state agent 'stuck))
    (agent-workspace--beads-watch-update (agent-workspace-agent-project agent))))

;; ====== WATCHING ITS ISSUES ======

(defun agent-workspace--loop-look-all (project &optional poll)
  "PROJECT's looping agents at rest look for their next issue.

PROJECT's looping agents at rest look for their next issue (a nap that
finds nothing says nothing).  POLL: their look every few minutes
\(`agent-workspace--loop-look').  The coordinator looks for a step it does
too (steps.el)."
  (agent-workspace--steps-soon project)
  (dolist (agent (agent-workspace-agents project))
    (when (and (agent-workspace--loop-active-p agent) (agent-workspace--at-rest-p agent))
      (agent-workspace--loop-look agent poll))))

;; ====== ITS HOOKS ======

(defun agent-workspace--loop-state-h (agent old new)
  "AGENT's state changed from OLD to NEW:
its turn's end, a look (that or its background work's end, one for the
looping agents that left an issue for later too: it may have let go of its
branch); stuck, a failure.  In
`agent-workspace-state-change-functions'."
  (when (and (memq old '(working hand waiting)) (not (memq new '(working hand))))
    (dolist (other (remq agent (agent-workspace-agents (agent-workspace-agent-project agent))))
      (when (agent-workspace--loop-get other :held)
        (agent-workspace--loop-soon other))))
  (when (eq new 'working)
    (agent-workspace--note-turn agent))
  ;; After `agent-shell' is done with its turn, as its loop's look: a
  ;; message queued for it goes first.
  (when (gethash agent agent-workspace--given)
    (run-at-time 0 nil #'agent-workspace--give-due agent))
  (when (agent-workspace-agent-loop agent)
    (when (memq new '(working hand asleep home))
      (agent-workspace--loop-cancel agent))
    (when (and (memq old '(working hand)) (memq new '(desk done)))
      ;; A turn that ended without an error: the row of failures broken.
      (agent-workspace--loop-put agent :failures nil)
      (agent-workspace--loop-put agent :stopped nil))
    (pcase new
      ((or 'desk 'done) (agent-workspace--loop-soon agent))
      ;; Its error is set after: read then.
      ('stuck (unless (agent-workspace--loop-get agent :stopped)
                (run-at-time 0 nil #'agent-workspace--loop-stuck agent))))
    (agent-workspace--beads-watch-update (agent-workspace-agent-project agent))))

(defun agent-workspace--loop-changed-h (agent what)
  "AGENT's WHAT changed: a session you started, its run begun again;
gone from its crew, its run ended.  In
`agent-workspace-change-functions'."
  (pcase what
    ('session
     (unless agent-workspace--loop-starting
       (agent-workspace--loop-reset agent)))
    ((or 'forgotten 'closed)
     (agent-workspace--loop-cancel agent)
     (agent-workspace--beads-watch-update (agent-workspace-agent-project agent)))))

(defun agent-workspace--loop-closing-h (project)
  "PROJECT's crew closing: its issues no longer watched.
In `agent-workspace-closing-functions'."
  (agent-workspace--beads-unwatch (agent-workspace--root project)))

(defun agent-workspace--loop-created-h (agent what)
  "AGENT just made (c, a crew, bin/agent-workspace new, Lisp; WHAT: `created'):
its loop on, said in the room after it joined, with
`agent-workspace-loop', if its role has labels and its project's issues
are Beads'.  Not one made for one job (once.el), nor one started again
from crew.json: its loop as crew.json says.  In
`agent-workspace-change-functions'."
  (when (and (eq what 'created)
             agent-workspace-loop
             (not (bound-and-true-p agent-workspace--crew-loading))
             (not (agent-workspace-agent-loop agent))
             (not (agent-workspace-once-p agent))
             (agent-workspace--loop-labels agent)
             (agent-workspace--beads-p (agent-workspace-agent-project agent)))
    (agent-workspace-loop-set agent t)))

;; After the others: the room says it joined first, crew.json keeps it.

;; ====== WHAT YOU DO ======

(defun agent-workspace-loop-set (agent on &optional why)
  "Turn AGENT's loop ON (non-nil) or off (WHY: said in the room).
On, once free it takes the next ready issue of its role's labels (now,
if it is); off, it no longer does (a napping one is at the desk).  On for
a stuck one, its loop on already or not: started again
\(`agent-workspace--loop-start-again').  Return ON."
  (let* ((on (and on t))
         (project (agent-workspace-agent-project agent))
         (changed (not (eq on (agent-workspace-agent-loop agent))))
         (again (and on (eq (agent-workspace-agent-state agent) 'stuck))))
    (when (and on changed)
      (when (agent-workspace-once-p agent)
        (user-error "%s was made for one job: it doesn't loop" (agent-workspace-agent-name agent)))
      (unless (agent-workspace--loop-labels agent)
        (user-error "%s's role, %s, has no labels: no issue is its to take"
                    (agent-workspace-agent-name agent) (agent-workspace-agent-role agent)))
      (unless (agent-workspace--beads-p project)
        (user-error "%s doesn't track its issues with Beads: a loop takes them"
                    (file-name-nondirectory (directory-file-name project)))))
    (when (or changed again)
      (setf (agent-workspace-agent-loop agent) on)
      (agent-workspace--loop-reset agent)
      (when changed
        (agent-workspace--changed agent 'loop))
      (agent-workspace--room-say
       agent 'note (cond ((not on) (concat "stopped looping" (if why (concat ": " why) "")))
                         (changed (format "↻ loops: once free, takes the next ready %s issue"
                                          (string-join (agent-workspace--loop-labels agent) " or ")))
                         (t "↻ loops again")))
      (cond (again (agent-workspace--loop-start-again agent))
            (on (agent-workspace--loop-soon agent))
            ((eq (agent-workspace-agent-state agent) 'nap) (agent-workspace--set-state agent 'desk)))
      (agent-workspace--beads-watch-update project))
    on))

(defun agent-workspace-loop-here ()
  "Turn the agent's loop on or off (L):
looping, once free it takes the next ready issue of its role by itself,
or naps."
  (interactive)
  (let* ((agent (agent-workspace--current))
         (name (agent-workspace-agent-name agent)))
    (if (agent-workspace-loop-set agent (not (agent-workspace-agent-loop agent)))
        (message "%s loops: once free, it takes the next ready %s issue%s" name
                 (string-join (agent-workspace--loop-labels agent) " or ")
                 (if (agent-workspace-live-p agent) "" " (once woken: s)"))
      (message "%s no longer loops" name))))

(defun agent-workspace-loop-wake (agent)
  "Wake AGENT if it naps:
it looks for its next issue now, as when its project's issues change
\(one ready, it takes it; none, it naps on, saying nothing).  For other
parts (the inbox).  Non-nil if it was napping."
  (when (and (eq (agent-workspace-agent-state agent) 'nap)
             (agent-workspace--loop-active-p agent))
    (agent-workspace--loop-look agent)
    t))

;; Looping, it takes its issues itself: never offered one in the room
;; (handover.el).

(provide 'agent-workspace-loops)

;;; agent-workspace-loops.el ends here
