;;; agent-workspace-coordinator-start.el --- An agent started on an issue claimed for it  -*- lexical-binding: t; -*-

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

;; An agent, free, started on an issue the coordinator claimed for it.  Its branch
;; for the issue is opened in its worktree (`agent-workspace-give': none while
;; its worktree has changes not committed, a failure), its session starts
;; again for it (a fresh context per issue; not if it had no turn yet, but a
;; worker's always, for the issue's role: workers.el), then
;; it's given the issue as t gives one: "Work on ID: TITLE".
;;
;; Not started (its agent no longer free, its branch not opened, or still used
;; by another agent): the issue is given back, and the coordinator looks again
;; (coordinator-dispatch.el: a failure, or the issue left for later).

;;; Code:

(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--at-rest-p "agent-workspace-free")
(declare-function agent-workspace--bd-give-back "agent-workspace-issues")
(declare-function agent-workspace--give-back-end "agent-workspace-issues")
(declare-function agent-workspace--issue-branch-then "agent-workspace-worktree")
(declare-function agent-workspace--issue-branch-undo "agent-workspace-worktree")
(declare-function agent-workspace--issue-know "agent-workspace-flow-prompt")
(declare-function agent-workspace--dispatch-active-p "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--dispatch-leave "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--dispatch-soon "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--dispatch-started "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--dispatch-failed "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--dispatch-gave "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--dispatch-put "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace--once-up "agent-workspace-session")
(declare-function agent-workspace--processes-then "agent-workspace-session")
(declare-function agent-workspace--roles-checked-now "agent-workspace-roles")
(declare-function agent-workspace--room-say "agent-workspace-room")
(declare-function agent-workspace--start "agent-workspace-session")
(declare-function agent-workspace--next-fresh-p "agent-workspace-free")
(declare-function agent-workspace-send "agent-workspace-session")

;; coordinator-dispatch.el's, roles.el's, session.el's.
(defvar agent-workspace--dispatch-starting)
(defvar agent-workspace--roles-checked)
(defvar agent-workspace--processes-listed)

(defun agent-workspace--start-issue (agent issue)
  "AGENT takes ISSUE (bd's alist), claimed for it:
its branch for it, its session fresh (if it had a turn), then given it
as t gives one.  bd is asked for its history first, if it's in a flow, in
the background: AGENT no longer free by then, the issue is given back.
Until it's done, nothing else is given it
\(`agent-workspace--dispatch-started')."
  (let ((id (alist-get 'id issue)))
    ;; Claimed anew: an older give-back of it, not made yet, isn't to be.
    (agent-workspace--give-back-end agent id)
    (agent-workspace--dispatch-put agent :busy t)
    (agent-workspace--giving-put agent id)
    (agent-workspace--issue-know
     agent id issue
     (lambda (known)
       (agent-workspace--giving-put agent nil)
       (if (and (agent-workspace--dispatch-active-p agent) (agent-workspace--at-rest-p agent))
           (agent-workspace--start-issue-now agent issue known)
         (agent-workspace--start-issue-undo agent id))))))

(defun agent-workspace--start-issue-undo (agent id &optional then)
  "Issue ID, claimed for AGENT, given back; THEN, a function, called.
AGENT is given nothing until that's done, then the coordinator looks: before,
the issue is still AGENT's in bd, and that look could find nothing for it."
  (agent-workspace--dispatch-put agent :busy t)
  (agent-workspace--bd-give-back
   agent id
   (lambda ()
     (when (and then (agent-workspace--dispatch-active-p agent))
       (funcall then))
     (agent-workspace--dispatch-started agent)
     (agent-workspace--dispatch-soon (agent-workspace-agent-project agent)))))

(defun agent-workspace--start-issue-now (agent issue known)
  "AGENT, free, takes ISSUE (bd's alist), claimed for it, bd having said KNOWN.
KNOWN: `agent-workspace--issue-known'.  Its branch opened in the
background first: AGENT no longer free by then, the issue is given back.
Its branch not opened (changes there since): given back too, a failure.
Its branch still used by another agent (one handing the issue on, its turn
not over yet): given back, no failure: left for later, said once, and it
gets the next one."
  (let ((id (alist-get 'id issue))
        (type (alist-get 'issue_type issue))
        (title (alist-get 'title issue))
        (labels (alist-get 'labels issue))
        (children nil)
        (agent-workspace--issue-known known))
    (agent-workspace--giving-put agent id)
    (agent-workspace--giving-for agent "opening its branch")
    (agent-workspace--issue-branch-then
     agent id type title
     (lambda (why held)
       (agent-workspace--giving-put agent nil)
       (cond
        (why (agent-workspace--issue-branch-undo agent id)
             (agent-workspace--start-issue-undo agent id (lambda () (agent-workspace--dispatch-failed agent why))))
        (held
         (agent-workspace--start-issue-undo
          agent id (lambda () (agent-workspace--dispatch-leave agent id held))))
        ((not (and (agent-workspace--dispatch-active-p agent) (agent-workspace--at-rest-p agent)))
         (agent-workspace--issue-branch-undo agent id)
         (agent-workspace--start-issue-undo agent id))
        (t (let ((agent-workspace--issue-known known)
                 (agent-workspace--processes-listed children))
             ;; Its already: a failure is its session's.
             (condition-case err
                 (agent-workspace--start-issue-opened agent id title)
               (error (agent-workspace--dispatch-failed agent (error-message-string err)))))
           (agent-workspace--dispatch-started agent))))
     :take (list labels)
     ;; What its session runs, which its start stops: listed while a message
     ;; sent to it still finds its branch opening.
     :before (lambda (end)
               (if (agent-workspace--next-fresh-p agent)
                   (agent-workspace--processes-then (lambda (listed)
                                                      (setq children listed)
                                                      (funcall end)))
                 (funcall end))))))

(defun agent-workspace--start-issue-opened (agent id title)
  "AGENT takes issue ID (its TITLE), claimed for it, its branch open."
  (let ((woke (eq (agent-workspace-agent-state agent) 'nap))
        ;; Its role files checked once, for all it takes.
        (agent-workspace--roles-checked (agent-workspace--roles-checked-now (agent-workspace-agent-project agent))))
    (agent-workspace--dispatch-put agent :napped nil)
    (agent-workspace--note-issue agent id title)
    (agent-workspace--dispatch-gave agent id)
    (agent-workspace--room-say agent 'issue (format "%s %s: %s" (if woke "woke up, took" "took") id title))
    (when (agent-workspace--next-fresh-p agent)
      (let ((agent-workspace--dispatch-starting t)
            (agent-workspace--issue-prompt-follows t))
        (agent-workspace--start agent)))
    ;; Its session not started: stuck, a failure (tried again).
    (when (agent-workspace--up-p agent)
      (agent-workspace--start-issue-prompt agent))))

(defun agent-workspace--start-issue-prompt (agent)
  "AGENT given its issue, as t gives one: \"Work on ID: TITLE\".
Not sent, a failure.  Its session waiting for its place on another machine:
once it's there; not started then, that's the failure."
  (condition-case err
      (let ((id (agent-workspace-agent-issue agent)))
        (agent-workspace--once-up
         agent (agent-workspace--issue-prompt-to agent id (agent-workspace-agent-issue-title agent))
         (lambda (prompt)
           (when (and (agent-workspace-live-p agent) (equal id (agent-workspace-agent-issue agent)))
             (condition-case err
                 (agent-workspace-send agent prompt :submit t)
               (error (agent-workspace--start-issue-unsent agent err)))))))
    (error (agent-workspace--start-issue-unsent agent err))))

(defun agent-workspace--start-issue-unsent (agent err)
  "AGENT's issue's prompt wasn't sent, ERR: a failure."
  (agent-workspace--dispatch-failed agent (concat "its prompt: " (error-message-string err))))

(provide 'agent-workspace-coordinator-start)

;;; agent-workspace-coordinator-start.el ends here
