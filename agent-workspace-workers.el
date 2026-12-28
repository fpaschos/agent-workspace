;;; agent-workspace-workers.el --- Agents that take the role of each issue  -*- lexical-binding: t; -*-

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

;; A worker is an agent with no role of its own.  Free, it can be given an
;; issue of any role that has labels and doesn't lead: it takes the role of
;; the step that issue is at, and its session starts again, fresh, with that
;; role's prompt, tools, model, mode, kind and repositories.  Once the issue
;; leaves it (handed on, closed, given back), it has no role: its session
;; stays, to read and to talk to, until its next issue.
;;
;; The same however the issue comes: from the coordinator (dispatch.el), from
;; you (t, bin/agent-workspace give: issues.el) or taken by the worker as you
;; asked it to (take.el).  An issue no worker can take is refused, saying why.
;;
;; Three roles, which may differ for a moment (core.el, A WORKER):
;;
;; - its own (`agent-workspace-agent-role'), its issue's: it changes as that
;;   issue becomes its, or leaves it;
;; - the one it takes, from the moment an issue is claimed for it: its branch
;;   and its worktrees there are made for that one;
;; - its session's (`agent-workspace-session-role'), the one it started with.
;;   An agent hands its issue on in the middle of a turn: the rest of it has
;;   the same rules, and its log's lines the role the work was done in.
;;
;; A role's max counts the workers in it.  crew.json keeps that an agent is a
;; worker, and its role while it holds an issue (saved.el).

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--coordinator-queue-role "agent-workspace-coordinator")
(declare-function agent-workspace--flow-of "agent-workspace-flows")
(declare-function agent-workspace--issue "agent-workspace-issues")
(declare-function agent-workspace--project-role "agent-workspace-roles")
(declare-function agent-workspace-issues-data "agent-workspace-issues")
(declare-function agent-workspace-roles "agent-workspace-roles")

;; ====== THE ROLES A WORKER CAN TAKE ======

(defun agent-workspace--worker-roles (project)
  "The roles of PROJECT a worker can take, their names, in order.
Those with labels, but one that leads."
  (seq-keep (lambda (role)
              (and (plist-get (cdr role) :labels) (not (plist-get (cdr role) :leads)) (car role)))
            (agent-workspace-roles project)))

(defun agent-workspace--takes-role-p (agent role)
  "Non-nil if AGENT takes issues for ROLE: its own role, or any a worker can."
  (if (agent-workspace-worker-p agent)
      (member role (agent-workspace--worker-roles (agent-workspace-agent-project agent)))
    (equal (agent-workspace-agent-role agent) role)))

(defun agent-workspace--crew-worker-p (project role)
  "Non-nil if PROJECT's crew has a worker, not gone home, that can take ROLE."
  (seq-some (lambda (agent)
              (and (agent-workspace-worker-p agent)
                   (not (eq (agent-workspace-agent-state agent) 'home))
                   (agent-workspace--takes-role-p agent role)))
            (agent-workspace-agents project)))

(defun agent-workspace--worker-role-for (project issue)
  "The role a worker has with ISSUE of PROJECT, a plist: (ROLE . WHY).
ROLE nil: no worker can take it, and WHY, in words."
  (let ((role (agent-workspace--coordinator-queue-role project issue)))
    (cond
     ((member role (agent-workspace--worker-roles project)) (list role))
     ((equal (plist-get issue :type) "epic") '(nil . "it's an epic: give one of its issues"))
     ((plist-get (agent-workspace--project-role project role) :leads)
      (cons nil (format "it's for the role %s, which leads the crew: no worker takes it" role)))
     (role (cons nil (format "it's for the role %s, which has no labels: no worker takes it" role)))
     ((car (agent-workspace--flow-of project (plist-get issue :labels)))
      '(nil . "it's at a step no agent does"))
     (t '(nil . "it has no role's label: a worker takes its role from its issue")))))

(defun agent-workspace--worker-full (project role &optional worker more)
  "Why no worker can take ROLE of PROJECT now, as its max run, or nil.
Those in it already, and the workers being given an issue of it, but WORKER,
the one asked for; and MORE."
  (when-let* ((max (plist-get (agent-workspace--project-role project role) :max))
              (running (seq-count
                        (lambda (agent)
                          (let ((taking (gethash agent agent-workspace--worker-taking)))
                            (and (not (eq agent worker))
                                 (not (memq (agent-workspace-agent-state agent) '(asleep home)))
                                 (or (equal (agent-workspace-agent-role agent) role)
                                     (and (equal (cdr taking) role)
                                          (equal (car taking) (agent-workspace--giving-id agent)))))))
                        (agent-workspace-agents project)))
              ((>= (+ running (or more 0)) max)))
    (format "%d %s%s run already, as many as the role allows" max role (if (= max 1) "" "s"))))

;; ====== TAKEN WITH AN ISSUE ======

(defun agent-workspace--worker-take (worker issue)
  "WORKER takes the role of ISSUE, bd's alist, being given it.
Return why it can't, in words, or nil.  Its own role changes once ISSUE is
its (`agent-workspace--note-issue')."
  (let ((project (agent-workspace-agent-project worker))
        (issue (agent-workspace--issue issue)))
    (pcase-let ((`(,role . ,why) (agent-workspace--worker-role-for project issue)))
      (or why
          (agent-workspace--worker-full project role worker)
          (progn (agent-workspace--worker-taking-put worker (plist-get issue :id) role)
                 nil)))))

(defun agent-workspace--worker-taking-put (worker id role)
  "WORKER takes ROLE with issue ID, not its yet."
  (puthash worker (cons id role) agent-workspace--worker-taking))

(defun agent-workspace--worker-role-noted (worker id)
  "The role WORKER has with issue ID, its from now on, or nil if it isn't known.
The one it takes with it; else the one it has, started again with its crew
holding ID; else ID's, as bd just said it or the app last fetched it."
  (let ((taking (gethash worker agent-workspace--worker-taking))
        (role (agent-workspace-agent-role worker))
        (project (agent-workspace-agent-project worker)))
    (cond
     ((equal (car taking) id) (cdr taking))
     ((and role (member (agent-workspace-agent-issue worker) (list nil id))) role)
     (t (when-let* ((issue (if (equal (plist-get agent-workspace--issue-known :id) id)
                               (when-let* ((said (plist-get agent-workspace--issue-known :issue))
                                           ((consp said)))
                                 (agent-workspace--issue said))
                             (seq-find (lambda (issue) (equal (plist-get issue :id) id))
                                       (plist-get (agent-workspace-issues-data project) :issues)))))
          (car (agent-workspace--worker-role-for project issue)))))))

(defun agent-workspace--worker-settle (worker issues)
  "WORKER, started again with its crew in a role, holds an issue of ISSUES or none.
ISSUES: the project's, plists.  Noted, or its role dropped: crew.json keeps
the role, and bd says which issue it's for."
  (when (and (agent-workspace-agent-role worker)
             (not (agent-workspace-agent-issue worker))
             (not (agent-workspace--giving-id worker)))
    (let ((held (seq-find (lambda (issue)
                            (and (eq (plist-get issue :status) 'in_progress)
                                 (equal (plist-get issue :assignee) (agent-workspace-agent-name worker))))
                          issues)))
      (agent-workspace--note-issue worker (plist-get held :id) (plist-get held :title)))))

(provide 'agent-workspace-workers)

;;; agent-workspace-workers.el ends here
