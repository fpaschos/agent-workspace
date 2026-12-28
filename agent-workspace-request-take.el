;;; agent-workspace-request-take.el --- An agent takes an issue, or adds a repository to its own  -*- lexical-binding: t; -*-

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

;; What an agent asks of the coordinator besides how its part ended
;; (request-finish.el), from its session:
;;
;; - agent-workspace take ID: the user asked it, in its conversation, to work
;;   on an issue.  It's given it as they would with t
;;   (`agent-workspace-give-issue'): claimed at once, then sent as its next
;;   message, once its turn is over, on the issue's branch, in a fresh session
;;   if its own had a turn.  Refused while it holds another, or another agent
;;   has that one.
;; - agent-workspace repository NAME: the issue it holds changes another
;;   repository too.  That one's label goes on the issue, with the guard of a
;;   move (`agent-workspace-coordinator-label'), and the agent gets its
;;   worktree of it (worktree-repositories.el), if its role has that
;;   repository.  NAME is one that any role of the project lists: a planner
;;   adds a label for the builder's.
;;
;; What it holds is what bd says now, not what the crew last fetched: it may
;; have finished its issue a second ago.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-coordinator)
(require 'agent-workspace-request-finish)
(require 'agent-workspace-worktree-repositories)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--bd-ask "agent-workspace-issues")
(declare-function agent-workspace--bd-issue "agent-workspace-issues")
(declare-function agent-workspace--issue "agent-workspace-issues")
(declare-function agent-workspace--issues-refresh-soon "agent-workspace-issues")
(declare-function agent-workspace--ready-given "agent-workspace-handover")
(declare-function agent-workspace--request-issue "agent-workspace-request")
(declare-function agent-workspace--shell-quote "agent-workspace-session")
(declare-function agent-workspace-give-issue "agent-workspace-issues")
(declare-function agent-workspace-roles "agent-workspace-roles")
(declare-function agent-workspace-room-post "agent-workspace-room")

(defun agent-workspace--take-safely (answer function)
  "Call FUNCTION; an error in it is ANSWER's reply.
It's run by bd's sentinel: signalled there, its script would wait on."
  (condition-case err (funcall function)
    (error (funcall answer (list :ok :false :error (error-message-string err))))))

;; ====== AN ISSUE TAKEN ======

(defun agent-workspace--take-refusal (agent id ids)
  "Why AGENT can't take issue ID, holding IDS now, or nil."
  (cond
   ((and (member id ids) (equal (agent-workspace-agent-issue agent) id))
    (format "You hold %s already: go on with it. Nothing changed" id))
   ((when-let* ((others (remove id ids)))
      (format "%s not taken: you hold %s, and an agent holds one issue at a time. Nothing changed. Finish that one first, \
or hand it back (%s finish --outcome hand-back --notes \"why\"), if the user agrees"
              id (string-join others ", ") (agent-workspace--shell-quote agent-workspace-command))))))

(defun agent-workspace-take (agent id answer)
  "AGENT takes issue ID, as the user asked it to in its conversation.
Given it as you do (`agent-workspace-give-issue'), in the background.
ANSWER is called with a plist: (:ok t :issue ID :prompt \"queued\" :title
TITLE :next WHAT-TO-DO), or (:ok :false :error WHY), nothing changed: AGENT
holds another issue, another agent has ID, or it can't be given."
  (let ((project (agent-workspace-agent-project agent))
        (name (agent-workspace-agent-name agent)))
    (cl-labels
        ((refuse (why) (funcall answer (list :ok :false :error why)))
         (given (title how why)
           (if why
               (refuse why)
             (agent-workspace--ready-given project id name)
             (agent-workspace-room-post project :kind 'issue :agent name :issue-id id
                                        :text (format "took %s, as you asked it to" id))
             (funcall answer
                      (list :ok t :issue id :title title :prompt (symbol-name how)
                            :next (format "%s is yours. End your turn now, and start nothing on it before: it comes to you \
as your next message, on its own branch, in a fresh session if this one had a turn." id)))))
         (show (shown)
           (let ((issue (agent-workspace--request-issue project id shown)))
             (if-let* ((holder (plist-get issue :assignee))
                       ((not (member holder (list "" name)))))
                 (refuse (format "%s not taken: it's %s's. Nothing changed: tell the user" id holder))
               (agent-workspace-give-issue
                agent id (plist-get issue :title) (plist-get issue :type)
                (lambda (how why) (given (plist-get issue :title) how why)))))))
      (agent-workspace--held-ids
       agent
       (lambda (ids why)
         (if-let* ((why (if why (format "%s not taken: the issues you hold aren't known: %s" id why)
                          (agent-workspace--take-refusal agent id ids))))
             (refuse why)
           (agent-workspace--bd-ask
            project name (list "show" id "--json")
            (lambda (shown) (agent-workspace--take-safely answer (lambda () (show shown)))))))))))

;; ====== A REPOSITORY ADDED ======

(defun agent-workspace--listed-repository (agent name)
  "The repository NAME that a role of AGENT's project lists, a plist.
Its own role's first.  A user error naming those there are, if none does."
  (let ((all (append (plist-get (agent-workspace-role agent) :repositories)
                     (seq-mapcat (lambda (role) (plist-get (cdr role) :repositories))
                                 (agent-workspace-roles (agent-workspace-agent-project agent))))))
    (or (seq-find (lambda (repository) (equal (plist-get repository :name) name)) all)
        (user-error "No role of this project lists a repository %s: %s" name
                    (if all (string-join (seq-uniq (mapcar (lambda (repository) (plist-get repository :name)) all)) ", ")
                      "none lists any (a role file's repositories:)")))))

(defun agent-workspace--add-repository-next (item why)
  "What the agent whose issue got a repository's label does now, in words.
ITEM: its worktree of it, as a plan has it, or nil.  WHY: why it has none."
  (cond (item (format "Its changes go in your worktree of it, on its branch: %s."
                      (abbreviate-file-name (directory-file-name (plist-get item :dir)))))
        (why "The label is on the issue, but you have no worktree of it yet (why). You get it once that changes, and \
you're told: tell the user if it's yours to put right.")
        (t "The label is on the issue: you get no worktree of it, an agent whose role changes it does, with the issue.")))

(defun agent-workspace-add-repository (agent name answer)
  "The issue AGENT holds changes the repository NAME too: its label added.
And AGENT's worktree of it made, if its role has that repository, all in the
background.  ANSWER is called with a plist: (:ok t :issue ID :repository NAME
:label LABEL :worktree DIR :branch BRANCH :why WHY :next WHAT-TO-DO),
:worktree `:null' if it gets none, WHY saying why one it's to have couldn't be
made; or (:ok :false :error WHY), nothing changed.  A user error, bd not
asked, if no role of the project lists NAME."
  (let* ((project (agent-workspace-agent-project agent))
         (by (agent-workspace-agent-name agent))
         (repository (agent-workspace--listed-repository agent name))
         (label (plist-get repository :label)))
    (cl-labels
        ((refuse (why) (funcall answer (list :ok :false :error why)))
         (done (id item why)
           (agent-workspace--issues-refresh-soon project by)
           (funcall answer
                    (list :ok t :issue id :repository name :label label
                          :worktree (if item (directory-file-name (plist-get item :dir)) :null)
                          :branch (or (plist-get item :branch) :null)
                          :why (or why :null)
                          :next (agent-workspace--add-repository-next item why))))
         (worktree (issue)
           (agent-workspace--repositories-label
            agent issue label
            (lambda (item why)
              (agent-workspace--take-safely answer (lambda () (done (plist-get issue :id) item why))))))
         (add (id shown)
           (let ((issue (when-let* ((alist (agent-workspace--bd-issue shown))) (agent-workspace--issue alist))))
             (cond
              ((not issue) (refuse (format "%s can't be read: %s. Nothing changed" id
                                           (agent-workspace--coordinator-failed shown))))
              ((member label (plist-get issue :labels)) (worktree issue))
              (t (agent-workspace-coordinator-label
                  project issue label by
                  (lambda (why)
                    (if why (refuse (format "%s didn't get the label %s: %s" id label why))
                      (agent-workspace--take-safely answer (lambda () (worktree issue)))))))))))
      (agent-workspace--held-ids
       agent
       (lambda (ids why)
         (cond
          (why (refuse (format "The issue you hold isn't known: %s. Nothing changed" why)))
          ((null ids) (refuse (format "You hold no issue: %s's label goes on the one you hold. Nothing changed" name)))
          ((cdr ids) (refuse (format "You hold %d issues (%s): which one changes %s isn't known. Nothing changed: finish or \
hand back the others first" (length ids) (string-join ids ", ") name)))
          (t (agent-workspace--bd-ask
              project by (list "show" (car ids) "--json")
              (lambda (shown)
                (agent-workspace--take-safely answer (lambda () (add (car ids) shown))))))))))))

(provide 'agent-workspace-request-take)

;;; agent-workspace-request-take.el ends here
