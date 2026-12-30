;;; agent-workspace-coordinator-pool.el --- The pool of workers, and its limits  -*- lexical-binding: t; -*-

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

;; A crew's workers are one pool: any of them takes a ready issue of any role
;; a worker can take (workers.el).  Here: how many places the pool has, how
;; many are taken, and why a role can't have one more worker now.
;;
;; ONE FUNCTION, ASKED BY ALL
;; `agent-workspace--pool-full' says it, on the pool as function
;; `agent-workspace--pool' reads it.  The coordinator asks it before it gives
;; an issue (coordinator.el), a worker as it takes one, from you too
;; (workers.el), and scaling before it adds a worker or starts one again
;; (scaling-decide.el).  So an issue nobody may take adds nobody either, and
;; both say the same of it.
;;
;; THE LIMITS, the first that's reached
;; - max: its role file's.
;; - roles, max-per-role: its own max in scaling's options, else max_per_role.
;;   While scaling is on.
;; - max-agents: the crew's max_agents, for one more agent, or one started
;;   again.  Scaling's alone, as it's never reached by giving an issue.
;; - last-place: one place is left in the pool, or none, and it's kept for a
;;   role with no worker busy.  With builds waiting, a review still gets a
;;   worker at once.  A pool of one place keeps none.
;;
;; ITS PLACES
;; With scaling on, max_agents less the agents that take no issue of the queue:
;; those that aren't workers, and the workers whose loop is off, or that you
;; hold (holds.el), with none.
;; With scaling off nobody is added: as many as there are workers that can be
;; given an issue, or hold one.
;;
;; It changes nothing, and runs neither bd nor git.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace-on-hold-p "agent-workspace-holds")
(declare-function agent-workspace--pulse-plural "agent-workspace-pulse")
(declare-function agent-workspace--scaling-on-p "agent-workspace-scaling")
(declare-function agent-workspace--scaling-read "agent-workspace-scaling")
(declare-function agent-workspace-roles "agent-workspace-roles")

;; ====== THE POOL ======

(defun agent-workspace--pool-role (agent)
  "The role AGENT counts for: its own, or a worker's with the issue on its way.
nil: a worker with no issue."
  (let ((taking (gethash agent agent-workspace--worker-taking)))
    (if (and taking (equal (car taking) (agent-workspace--giving-id agent)))
        (cdr taking)
      (agent-workspace-agent-role agent))))

(defun agent-workspace--pool-busy-p (worker)
  "Non-nil if WORKER has an issue, or one on its way to it."
  (or (agent-workspace-agent-issue worker) (agent-workspace--giving-id worker)))

(defun agent-workspace--pool-takes-p (worker)
  "Non-nil if WORKER takes the queue's issues: its loop on, not on hold."
  (and (agent-workspace-agent-loop worker) (not (agent-workspace-on-hold-p worker))))

(defun agent-workspace--pool-options (project)
  "The options PROJECT's crew scales by, or nil if scaling is off.
As `agent-workspace-scaling-options' merges them; what's wrong in them is
said as they're read, not here."
  (and (agent-workspace--scaling-on-p project)
       (car (agent-workspace--scaling-read project))))

(cl-defun agent-workspace--pool (project &key but (options 'crew))
  "PROJECT's pool of workers as it is, a plist.
BUT: a worker left out, the one an issue is for.  OPTIONS: scaling's, whose
limits hold; nil: none of them does; crew: PROJECT's, while it's on.

:places, how many workers there may be at once; :busy, how many of them have
an issue; :agents, how many agents the crew has, but those gone home, and
:up, those of them that run (not asleep, nor a worker stuck with no issue);
:held and :up-held, how many of each you hold;
:counts, how many of each role run, and :working, how many of these are
workers with an issue, ((ROLE . N)...) both;
:max, the most its role file allows, ((ROLE . MAX)...); :options, OPTIONS."
  (let* ((options (if (eq options 'crew) (agent-workspace--pool-options project) options))
         (crew (seq-remove (lambda (agent) (eq (agent-workspace-agent-state agent) 'home))
                           (agent-workspace-agents project)))
         (others (remq but crew))
         (workers (seq-filter #'agent-workspace-worker-p crew))
         ;; A worker that got stuck with no issue is to be started again too.
         (up (seq-remove (lambda (agent)
                           (or (eq (agent-workspace-agent-state agent) 'asleep)
                               (and (eq (agent-workspace-agent-state agent) 'stuck)
                                    (agent-workspace-worker-p agent)
                                    (not (agent-workspace--pool-busy-p agent)))))
                         others))
         (by-role (lambda (agents)
                    (let ((counts nil))
                      (dolist (role (delq nil (mapcar #'agent-workspace--pool-role agents)) counts)
                        (cl-incf (alist-get role counts 0 nil #'equal)))))))
    (list :places
          (if options
              (max 0 (- (plist-get options :max-agents)
                        (seq-count (lambda (agent)
                                     (not (and (agent-workspace-worker-p agent)
                                               (or (eq agent but)
                                                   (agent-workspace--pool-takes-p agent)
                                                   (agent-workspace--pool-busy-p agent)))))
                                   crew)))
            (seq-count (lambda (worker)
                         (or (eq worker but)
                             (agent-workspace--pool-busy-p worker)
                             (and (agent-workspace--pool-takes-p worker)
                                  (not (memq (agent-workspace-agent-state worker) '(asleep stuck))))))
                       workers))
          :busy (seq-count #'agent-workspace--pool-busy-p (remq but workers))
          :agents (length crew)
          :up (length up)
          :held (seq-count #'agent-workspace-on-hold-p crew)
          :up-held (seq-count #'agent-workspace-on-hold-p up)
          :counts (funcall by-role up)
          :working (funcall by-role (seq-filter (lambda (agent)
                                                  (and (agent-workspace-worker-p agent)
                                                       (agent-workspace--pool-busy-p agent)))
                                                up))
          :max (seq-keep (pcase-lambda (`(,role . ,spec))
                           (and (plist-get spec :max) (cons role (plist-get spec :max))))
                         (agent-workspace-roles project))
          :options options)))

(defun agent-workspace--pool-with (pool role &optional how)
  "POOL with one more worker, of ROLE, as `agent-workspace--pool' has it.
HOW, as `agent-workspace--pool-full' takes it.  ROLE nil: with no issue."
  (cl-flet ((more (key)
              (let ((counts (copy-alist (plist-get pool key))))
                (cl-incf (alist-get role counts 0 nil #'equal))
                counts)))
    (append (list :agents (+ (plist-get pool :agents) (if (eq how 'add) 1 0))
                  :up (+ (plist-get pool :up) (if how 1 0)))
            (when role
              (list :busy (1+ (plist-get pool :busy)) :counts (more :counts) :working (more :working)))
            pool)))

;; ====== WHY A ROLE CAN'T HAVE ONE MORE ======

(defun agent-workspace--pool-most (pool role)
  "The most workers ROLE may have at once by POOL, or nil: (LIMIT . MOST).
The lowest of its file's max, LIMIT max, and scaling's: its own in the
options, LIMIT roles, else max_per_role, LIMIT max-per-role."
  (let* ((options (plist-get pool :options))
         (max (cdr (assoc role (plist-get pool :max))))
         (own (plist-get (cdr (assoc role (plist-get options :roles))) :max))
         (most (or own (plist-get options :max-per-role))))
    (cond ((and max (or (not most) (<= max most))) (cons 'max max))
          (own (cons 'roles own))
          (most (cons 'max-per-role most)))))

(defun agent-workspace--pool-full (pool role &optional how)
  "Why ROLE can't have one more worker now by POOL, or nil if it can.
POOL: as function `agent-workspace--pool' gives it.  HOW it would get it: nil,
a worker that's free takes its issue; add, one is added to the crew; wake,
one of the crew's that doesn't run is started again.

\(LIMIT . WHY), LIMIT one of max, roles, max-per-role, max-agents and
last-place (the top of this file), WHY in words: (max-per-role . \"3 builders
run already, and max_per_role is 3\").  Reached or passed, by agents you
added.  ROLE nil: a worker with no issue, max_agents alone."
  (let* ((n (alist-get role (plist-get pool :counts) 0 nil #'equal))
         (most (and role (agent-workspace--pool-most pool role)))
         (agents (pcase how ('add (plist-get pool :agents)) ('wake (plist-get pool :up))))
         (held (or (plist-get pool (if (eq how 'wake) :up-held :held)) 0))
         (max-agents (plist-get (plist-get pool :options) :max-agents)))
    (cond
     ((and most (>= n (cdr most)))
      (cons (car most)
            (format "%d %s already, %s" n
                    (if (= n 1) (concat role " runs") (concat (agent-workspace--pulse-plural role) " run"))
                    (pcase (car most)
                      ('max "as many as the role allows")
                      ('roles (format "and its max in roles is %d" (cdr most)))
                      ('max-per-role (format "and max_per_role is %d" (cdr most)))))))
     ((and agents max-agents (>= agents max-agents))
      (cons 'max-agents (format "the crew has %d agent%s%s, and max_agents is %d%s" agents (if (= agents 1) "" "s")
                                (if (eq how 'wake) " running" "") max-agents
                                (if (> held 0) (format ", %d of them held" held) ""))))
     ((and role
           (> (plist-get pool :places) 1)
           (>= (1+ (plist-get pool :busy)) (plist-get pool :places))
           (> (alist-get role (plist-get pool :working) 0 nil #'equal) 0))
      (cons 'last-place
            (if (>= (plist-get pool :busy) (plist-get pool :places))
                (format "all %d of the pool's places are taken" (plist-get pool :places))
              (format "%d of the pool's %d places %s taken, and the last is kept for a role with no worker busy"
                      (plist-get pool :busy) (plist-get pool :places) (if (= (plist-get pool :busy) 1) "is" "are"))))))))

(provide 'agent-workspace-coordinator-pool)

;;; agent-workspace-coordinator-pool.el ends here
