;;; agent-workspace-free.el --- Whether an agent is free  -*- lexical-binding: t; -*-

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

;; Whether an agent can be given work now, for whatever gives it some: the
;; coordinator (coordinator-dispatch.el), an issue you give (issues-give.el),
;; monitors, scaling, a pause.
;;
;; At rest: at the desk, done or napping, and idle, no issue on its way to it.
;; Idle: nothing queued for it, no text typed at its prompt (you're writing to
;; it), nothing of it in the background: its session started again now would
;; lose nothing.  A raised hand isn't at rest.
;;
;; Its session had a turn: its next issue needs a fresh one, a fresh context
;; per issue; not an issue given back to the session that worked on it.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'map)
(require 'agent-workspace)
(require 'agent-workspace-core)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--borrow-leave "agent-workspace-worktree-borrow")
(declare-function agent-workspace--borrow-misplaced-p "agent-workspace-worktree-borrow")
(declare-function agent-shell--input "agent-shell")
(declare-function agent-workspace--background-p "agent-workspace-background")
(declare-function agent-workspace--give-due "agent-workspace-issues-give")
(declare-function agent-workspace--dispatch-soon "agent-workspace-coordinator-dispatch")

(defvar agent-shell--state)
;; issues-give.el's.
(defvar agent-workspace--given)

(defvar agent-workspace--turned (make-hash-table :test #'eq :weakness 'key)
  "An agent to its session that had a turn, and the issues it had one on.
\(BUFFER ID...): its next issue needs a fresh session, unless it's one of
those (given back to the session that worked on it).")

;; ====== AT REST ======

(defun agent-workspace--queued-p (agent)
  "Non-nil if a message waits for AGENT's next turn (agent-shell's queue)."
  (when-let* ((buffer (agent-workspace-agent-buffer agent)))
    (and (buffer-live-p buffer)
         (local-variable-p 'agent-shell--state buffer)
         (map-elt (buffer-local-value 'agent-shell--state buffer) :pending-prompts))))

(defun agent-workspace--typed-p (agent)
  "Non-nil if text is typed at AGENT's prompt, not sent:
a fresh session would lose it.  Asked of an `agent-shell' buffer only:
elsewhere `agent-shell--input' looks for a shell, and offers to make one
\(asking: a GUI Emacs waits for the answer)."
  (when-let* ((buffer (agent-workspace-agent-buffer agent))
              ((buffer-live-p buffer))
              ((fboundp 'agent-shell--input)))
    (with-current-buffer buffer
      (and (derived-mode-p 'agent-shell-mode)
           (condition-case nil (agent-shell--input) (error nil))))))

(defun agent-workspace--at-rest-p (agent)
  "Non-nil if AGENT rests:
at the desk, done or napping, nothing queued, nothing typed at its
prompt (you're writing to it: the coordinator waits), nothing of it in the
background (waiting on it, or looking for it as its turn ended:
background.el), no issue being given it, nor one you gave it waiting for
its session to start again (`agent-workspace--give-fresh')."
  (and (memq (agent-workspace-agent-state agent) '(desk done nap))
       (not (agent-workspace--giving-id agent))
       (not (gethash agent agent-workspace--given))
       (agent-workspace--idle-p agent)))

(defun agent-workspace--rests-next-p (agent)
  "Non-nil if nothing known keeps AGENT from resting once its turn is over.
Nothing queued for it, nothing typed at its prompt, no issue being given it.
What it left in the background is looked for only then."
  (not (or (agent-workspace--queued-p agent)
           (agent-workspace--typed-p agent)
           (agent-workspace--giving-id agent)
           (gethash agent agent-workspace--given))))

(defun agent-workspace--idle-p (agent)
  "Non-nil if AGENT's session would lose nothing, started again now.
Nothing of it in the background, nothing queued, nothing typed at its
prompt.  Its state asked apart."
  (not (or (agent-workspace--background-p agent)
           (agent-workspace--queued-p agent)
           (agent-workspace--typed-p agent))))

(defun agent-workspace--resting-p (agent)
  "Non-nil if AGENT is at rest, or stuck: nothing it does ends by itself."
  (memq (agent-workspace-agent-state agent) '(desk done nap stuck)))

(defun agent-workspace--rested (agent)
  "AGENT at rest, its turn's end's look at its background work finding none.
The coordinator looks for its next issue; one you gave it meanwhile gets
its fresh session.  Both waited for that look (background.el).  A worktree
of yours handed back meanwhile: it leaves it."
  (run-at-time 0 nil #'agent-workspace--borrow-leave agent)
  (when (agent-workspace-agent-loop agent)
    (agent-workspace--dispatch-soon (agent-workspace-agent-project agent)))
  (when (gethash agent agent-workspace--given)
    (run-at-time 0 nil #'agent-workspace--give-due agent)))

;; ====== ITS SESSION USED ======

(defun agent-workspace--used-p (agent)
  "Non-nil if AGENT's session had a turn: its next issue needs a fresh one."
  (let ((buffer (agent-workspace-agent-buffer agent)))
    (and buffer (eq (car (gethash agent agent-workspace--turned)) buffer))))

(defun agent-workspace--needs-fresh-p (agent id)
  "Non-nil if issue ID, given AGENT, needs a fresh session.
Its session had a turn, none on ID: ID coming back to the session that
worked on it keeps that session, its work there.  A worker's is kept only if
it started in the role that ID has now, for ID or with a turn on it since.
Always, if it runs in another folder than ID's: a worktree of yours borrowed
for ID, or handed back."
  (let ((worked (and (agent-workspace--used-p agent)
                     (member id (cdr (gethash agent agent-workspace--turned))))))
    (cond ((agent-workspace--borrow-misplaced-p agent))
          ((agent-workspace-worker-p agent)
           (pcase-let ((`(,role . ,issue) (agent-workspace--session-started agent)))
             (not (and role
                       (equal role (agent-workspace--role-name-on agent id))
                       (or worked (equal issue id))))))
          (t (and (agent-workspace--used-p agent) (not worked))))))

(defun agent-workspace--next-fresh-p (agent)
  "Non-nil if AGENT's session starts again for its next issue.
It had a turn, or runs in a worktree of yours handed back; a worker's
always: it starts with that issue's role."
  (or (agent-workspace-worker-p agent) (agent-workspace--used-p agent)
      (agent-workspace--borrow-misplaced-p agent)))

(defun agent-workspace--note-turn (agent)
  "AGENT's turn starts: its session noted as used, on its issue if it has one."
  (let* ((buffer (agent-workspace-agent-buffer agent))
         (turned (gethash agent agent-workspace--turned))
         (issues (and (eq (car turned) buffer) (cdr turned)))
         (issue (agent-workspace-agent-issue agent)))
    (puthash agent (cons buffer (if (and issue (not (member issue issues))) (cons issue issues) issues))
             agent-workspace--turned)))

(provide 'agent-workspace-free)

;;; agent-workspace-free.el ends here
