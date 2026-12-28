;;; agent-workspace-request-finish.el --- An agent's part of its issue ends: the outcome it reports  -*- lexical-binding: t; -*-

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

;; agent-workspace finish, from an agent's session: its part of the issue it
;; holds is over, with an outcome and notes for the next one.  Its prompt
;; gives the command of each outcome (flow-prompt.el, handover.el); the
;; coordinator (coordinator.el) works out where that leads and moves the
;; issue; this file checks that the issue is the agent's to finish, and says
;; what came of it, in the words it acts on next.
;;
;; The agent's own issue only, in progress and assigned to it, as bd says now:
;; a finish that comes twice finds it gone, changes nothing, and says where it
;; is.  Nor while its worktrees for the issue have changes not committed: its
;; branch then holds everything, for whoever takes it next.  Any refusal says
;; what to do instead, and nothing changed.
;;
;; While agents may not talk (`agent-workspace-agents-talk'), an outcome that
;; hands the issue to another agent is the user's to follow: the notes are
;; written on it, it stays where it is, and the answer has the command that
;; moves it, for the agent to tell the user.  What goes to no other agent (its
;; end, a step of the user's, one it keeps, its queue again) is done as ever.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-flow-prompt)
(require 'agent-workspace-coordinator)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--bd-ask "agent-workspace-issues")
(declare-function agent-workspace--bd-issue "agent-workspace-issues")
(declare-function agent-workspace--crew-has-p "agent-workspace-handover")
(declare-function agent-workspace--flow-job "agent-workspace-flows")
(declare-function agent-workspace--flow-own-told "agent-workspace-flows")
(declare-function agent-workspace--issue "agent-workspace-issues")
(declare-function agent-workspace--issue-changes-text "agent-workspace-worktree-repositories")
(declare-function agent-workspace--issue-changes-then "agent-workspace-worktree-repositories")
(declare-function agent-workspace--issues-refresh-soon "agent-workspace-issues")
(declare-function agent-workspace--unfinished-reported "agent-workspace-coordinator-unfinished")
(declare-function agent-workspace-flows "agent-workspace-flows")
(declare-function agent-workspace-issue-flow "agent-workspace-flows")
(declare-function agent-workspace--shell-quote "agent-workspace-session")
(declare-function agent-workspace-room-post "agent-workspace-room")

;; ====== WHETHER IT'S THE AGENT'S ======

(defun agent-workspace--finish-refusal (project issue name)
  "Why ISSUE of PROJECT isn't the agent NAME's to finish, or nil.
With where it is, and what to do: its command came twice, maybe."
  (let* ((id (plist-get issue :id))
         (assignee (or (plist-get issue :assignee) ""))
         (status (plist-get issue :status))
         (at (agent-workspace-issue-flow project issue))
         (step (or (plist-get at :job) (plist-get at :role)))
         (where (if step (format ", at %s" step) "")))
    (cond
     ((eq status 'closed)
      (format "%s is closed already. Nothing changed: tell the user, and end your turn" id))
     ((not (equal assignee name))
      (format "%s isn't yours to finish: it's %s, %s%s. Nothing changed. If you've finished it already, it has moved: \
tell the user, and end your turn"
              id (if (string-empty-p assignee) "nobody's" (concat assignee "'s"))
              (string-replace "_" " " (symbol-name status)) where))
     ((not (eq status 'in_progress))
      (format "%s is assigned to you, but %s, not in progress%s. Nothing changed. Take it first \
\(%s take %s) and end your turn: it comes to you as your next message. If you've done its work already, finish it then"
              id (string-replace "_" " " (symbol-name status)) where
              (agent-workspace--shell-quote agent-workspace-command) id)))))

(defun agent-workspace--held-ids (agent callback)
  "The issues in progress and AGENT's, as bd says now.
CALLBACK with their ids, or with nil and why they aren't known."
  (let ((name (agent-workspace-agent-name agent)))
    (agent-workspace--bd-ask
     (agent-workspace-agent-project agent) name
     (list "list" "--status" "in_progress" "--assignee" name "--json" "--limit" "0")
     (lambda (result)
       (let ((read (agent-workspace--flow-bd-read result)))
         (if (or (null result) (eq read 'error))
             (funcall callback nil (agent-workspace--coordinator-failed result))
           (funcall callback (mapcar (lambda (issue) (alist-get 'id issue)) read) nil)))))))

(defun agent-workspace--finish-id (agent id callback)
  "The issue AGENT finishes: ID, or without it the one it holds.
CALLBACK with its id, or with nil and why there's none, or not one."
  (if-let* ((id (or id (agent-workspace-agent-issue agent))))
      (funcall callback id)
    ;; Claimed by itself, its crew's issues not fetched since.
    (agent-workspace--held-ids
     agent
     (lambda (ids why)
       (cond (why
              (funcall callback nil (format "The issue you hold isn't known: %s. Name it: finish ID --outcome NAME" why)))
             ((null ids)
              (funcall callback nil "You hold no issue. If you've finished it already, it has moved: tell the user, \
and end your turn"))
             ((cdr ids)
              (funcall callback nil (format "You hold %d issues: say which, finish ID --outcome NAME, of %s"
                                            (length ids) (string-join ids ", "))))
             (t (funcall callback (car ids))))))))

(defun agent-workspace--finish-misfit (err)
  "What an agent is told of ERR, a user error: its outcome can't be followed."
  (format "%s. Nothing changed: run it again with what it names, or, if none fits, tell the user \
and ask them where the issue goes next" (error-message-string err)))

(defun agent-workspace--finish-uncommitted (id why changes)
  "Why issue ID isn't finished for what its agent hasn't committed, or nil.
WHY and CHANGES: as `agent-workspace--issue-changes-then' says them."
  (cond
   (why (format "Whether everything of %s is committed can't be told: %s. Nothing changed: put that right and run it again, \
or tell the user" id why))
   (changes (format "%s has changes not committed: %s. Whoever takes it next gets its branch alone. Nothing changed: commit \
what's part of it, drop what isn't, then run the same command again"
                    id (agent-workspace--issue-changes-text changes)))))

;; ====== WHAT CAME OF IT ======

(defun agent-workspace--finish-kept-p (move)
  "Non-nil if the agent that makes MOVE has the issue still, after it."
  (equal (plist-get move :status) "in_progress"))

(defun agent-workspace--finish-theirs-p (move)
  "Non-nil if MOVE hands work to other agents.
The user's to follow, while agents may not talk."
  (pcase (plist-get move :does)
    ('flow t)
    ((or 'on 'back 'into) (not (or (agent-workspace--finish-kept-p move) (equal (plist-get move :role) "user"))))))

(defun agent-workspace--finish-in-crew (project role)
  "Whether PROJECT's crew has an agent of ROLE, as JSON: t, :false.
:null if no agent is to take it: a step of the user's, a workflow's or
code's, an issue closed."
  (cond ((member role '(nil "user")) :null)
        ((agent-workspace--crew-has-p project role) t)
        (t :false)))

(defun agent-workspace--finish-command (move)
  "The bd commands that make MOVE, for a shell of the user's."
  (pcase-let* (((map :issue :status :assignee :reason :add :remove :others) move)
               (id (plist-get issue :id))
               (update (lambda (id removed added status assignee)
                         (append (list "bd" "update" id) (agent-workspace--flow-relabel-args removed added)
                                 (list "--status" status "--assignee" assignee)))))
    (mapconcat
     (lambda (command) (mapconcat #'shell-quote-argument command " "))
     (if others
         (append
          (seq-mapcat (pcase-lambda ((map (:id other) :labels (:status its) :link))
                        (list (list "bd" "dep" "add" other id "--type" link)
                              (funcall update other nil labels its "")))
                      others)
          (list (list "bd" "close" id "--reason" reason)))
       (list (funcall update id remove add status assignee)))
     " && ")))

(defun agent-workspace--finish-next (move)
  "What the agent that made MOVE does now, in words."
  (pcase-let* (((map :project :to :role :others :does) move)
               (waits (lambda (role) (eq (agent-workspace--finish-in-crew project role) :false)))
               (missing (seq-uniq (seq-filter waits (if others (mapcar (lambda (other) (plist-get other :role)) others)
                                                      (list role))))))
    (cond
     ((agent-workspace--finish-kept-p move) (format "The issue is still yours, at %s: do that step now." to))
     ((and (equal role "user") (not (eq does 'hand-back)))
      (format "It waits for the user at %s: tell them what you did and what they decide there, and end your turn." to))
     (missing (format "The crew has no %s now: tell the user what you did and that it waits for one, and end your turn."
                      (string-join missing ", nor ")))
     ((and to (not role))
      (pcase-let ((`(,what . ,who) (agent-workspace--flow-own-told
                                    (agent-workspace--flow-job
                                     (cdr (assoc (plist-get move :flow) (agent-workspace-flows project))) to))))
        (format "Tell the user what you did and that it waits at %s for %s, %s, and end your turn." to what who)))
     (t "Tell the user what you did and where the issue went, and end your turn."))))

(defun agent-workspace--finish-reply (move state)
  "The reply for MOVE, a plist for JSON.
STATE: moved, or recorded, its notes alone written, the move the user's."
  (pcase-let* (((map :project :issue :outcome :flow :from :to :role :assignee :why :others) move)
               (or-null (lambda (value) (if (member value '(nil "")) :null value)))
               (theirs (equal state "recorded"))
               (command (and theirs (agent-workspace--finish-command move))))
    (list :ok t :issue (plist-get issue :id) :outcome outcome :state state
          :flow (funcall or-null flow) :from (funcall or-null from) :to (funcall or-null to)
          :role (funcall or-null role) :assignee (if to (funcall or-null assignee) :null)
          :in_crew (agent-workspace--finish-in-crew project role)
          :why why
          :filed (vconcat (mapcar (pcase-lambda ((map :id (:flow its) :job (:role whose)))
                                    (list :issue id :flow its :step job :role (funcall or-null whose)
                                          :in_crew (agent-workspace--finish-in-crew project whose)))
                                  others))
          :command (funcall or-null command)
          :next (if theirs
                    (format "Agents hand nothing on here: your notes are on the issue, which stays where it is. Tell the user \
what you did, that its outcome is %s, where that leads (why), and the command that moves it there: %s. Then end your turn."
                            outcome command)
                  (agent-workspace--finish-next move)))))

(defun agent-workspace--finish-made (made answer)
  "ANSWER called with the reply for MADE, `agent-workspace-coordinator-make's.
Moved: said in the room and in the log first."
  (pcase-let* (((map :state :move :why) made)
               ((map :project :by :issue) move)
               (id (plist-get issue :id)))
    ;; What it changed, moved or not.
    (unless (eq state 'failed) (agent-workspace--issues-refresh-soon project by))
    (if (eq state 'moved)
        (progn (agent-workspace-coordinator-say move)
               (funcall answer (agent-workspace--finish-reply move "moved")))
      (funcall answer
               (list :ok :false
                     :error (pcase state
                              ('changed (format "%s. Someone else changed it meanwhile, and that counts: you changed nothing. \
See where it is (bd show %s), and tell the user" why id))
                              ('halfway (format "%s. %s, and %s isn't closed: \
put that right, then run the same command again, it goes on from there"
                                                why
                                                (if (eq (plist-get move :does) 'duplicate) "It's linked as a duplicate already"
                                                  "Some of the issues filed are in their flow already")
                                                id))
                              ('unknown (format "%s: %s, so it may have moved, or not: run the same command again, which changes \
nothing if it has" id why))
                              (_ (format "%s not moved: %s. Nothing changed: put that right and run it again, or tell the user"
                                         id why))))))))

(defun agent-workspace--finish-record (move notes answer)
  "MOVE's notes written on its issue, the move itself left to the user.
NOTES: those the issue has: written once.  Then ANSWER with the reply."
  (pcase-let* (((map :project :by :issue (:notes text) :outcome :why :events) move)
               (id (plist-get issue :id))
               (text (string-trim (or text "")))
               (recorded (lambda ()
                           (when-let* ((agent (agent-workspace-agent by project)))
                             (agent-workspace--unfinished-reported agent issue events))
                           (agent-workspace-room-post
                            project :kind 'issue :agent by :issue-id id
                            :text (format "finished its part of %s, %s, yours to move: %s" id outcome why))
                           (funcall answer (agent-workspace--finish-reply move "recorded")))))
    (if (or (string-empty-p text) (string-search text (or notes "")))
        (funcall recorded)
      (agent-workspace--bd-ask
       project by (list "update" id "--if-status=in_progress" (concat "--if-assignee=" by) (concat "--append-notes=" text))
       (lambda (result)
         (if (eql (car-safe result) 0)
             (funcall recorded)
           (funcall answer (list :ok :false
                                 :error (format "The notes weren't written on %s: %s. Run it again, or tell the user"
                                                id (agent-workspace--coordinator-failed result))))))))))

;; ====== ITS OUTCOME FOLLOWED ======

(cl-defun agent-workspace--outcome-follow (project by id outcome answer refusal &key notes to filed checked instead)
  "Issue ID of PROJECT moved where its step's OUTCOME leads, as BY says.
BY: an agent's name, or nil for you.  NOTES, TO and FILED: as
`agent-workspace-coordinator-work-out' takes them.  In the background:
ANSWER is called with the reply, a plist.

REFUSAL: called with the issue, a plist: why it isn't BY's to move, or nil.
CHECKED: called with it, a function that refuses it, given why, and one
that goes on; nil: nothing more to look at.  INSTEAD: called with the move
and the notes the issue has; non-nil: it answers itself, nothing is moved."
  (cl-labels
      ((refuse (why) (funcall answer (list :ok :false :error why)))
       (ask (args callback) (agent-workspace--bd-ask project by args callback))
       (safely (function)
         ;; Run by bd's sentinel: an error there would leave its script
         ;; waiting, and say nothing.
         (condition-case err (funcall function)
           (error (refuse (error-message-string err)))))
       (read-history (issue had)
         (ask (list "history" (plist-get issue :id) "--events" "--json")
              (lambda (result) (safely (lambda () (move issue had result))))))
       (move (issue had result)
         (let* ((history (agent-workspace--flow-bd-read result))
                (move (condition-case err
                          (agent-workspace-coordinator-work-out
                           project issue outcome :events (and (consp history) history)
                           :notes notes :by by :to to :filed filed)
                        (user-error (agent-workspace--finish-misfit err)))))
           (cond
            ((stringp move) (refuse move))
            ;; The label it had at the step it goes back to is in its history.
            ((and (eq (plist-get move :does) 'back) (not (consp history)))
             (refuse (format "%s's history can't be read: %s. Nothing changed: run it again" (plist-get issue :id)
                             (agent-workspace--coordinator-failed result))))
            ((and (eq (plist-get move :does) 'flow) (not filed))
             (refuse (format "%s. File it first (bd create, with no label of a role or a flow), then run it again with \
--filed ID, one for each. Nothing changed" (plist-get move :why))))
            ((and instead (funcall instead move had)))
            (t (agent-workspace-coordinator-make
                move (lambda (made) (safely (lambda () (agent-workspace--finish-made made answer))))))))))
    (safely
     (lambda ()
       (ask (list "show" id "--json")
            (lambda (shown)
              (safely
               (lambda ()
                 (if-let* ((alist (agent-workspace--bd-issue shown)))
                     (let ((issue (agent-workspace--issue alist))
                           (had (alist-get 'notes alist)))
                       (if-let* ((why (funcall refusal issue)))
                           (refuse why)
                         (if checked
                             (funcall checked issue #'refuse (lambda () (safely (lambda () (read-history issue had)))))
                           (read-history issue had))))
                   (refuse (format "%s can't be read: %s. Nothing changed" id
                                   (agent-workspace--coordinator-failed shown))))))))))))

;; ====== FINISHED ======

(cl-defun agent-workspace-finish (agent outcome answer &key id notes to filed)
  "AGENT's part of the issue it holds is over, with OUTCOME, a string.
The issue moves where its step's OUTCOME leads: on, back, closed, on as the
issues FILED for it (ids), or, hand-back, to its queue again.  Its role
handing to any, in no flow: in a flow, FLOW/STEP, or closed, duplicate, FILED
the one that stays open.  ID: the issue; nil, the one AGENT holds.  NOTES:
what the next one needs.  TO: which step, of an OUTCOME that leads to
several.

In the background: ANSWER is called with a plist, bin/agent-workspace's
reply: (:ok t :issue ID :state \"moved\" :to \"review\" ...), or (:ok :false
:error WHY), WHY saying what to do instead.  Refused, nothing changed: an
issue that isn't AGENT's, in progress, one with changes not committed in
AGENT's worktrees for it, and an OUTCOME its step hasn't."
  (let ((project (agent-workspace-agent-project agent))
        (name (agent-workspace-agent-name agent)))
    (agent-workspace--finish-id
     agent id
     (lambda (id &optional why)
       (if (not id)
           (funcall answer (list :ok :false :error why))
         (agent-workspace--outcome-follow
          project name id outcome answer
          (lambda (issue) (agent-workspace--finish-refusal project issue name))
          :notes notes :to to :filed filed
          :checked (lambda (issue refuse go-on)
                     (let ((id (plist-get issue :id)))
                       (agent-workspace--issue-changes-then
                        agent id
                        (lambda (why changes)
                          (if-let* ((why (agent-workspace--finish-uncommitted id why changes)))
                              (funcall refuse why)
                            (funcall go-on))))))
          :instead (lambda (move had)
                     (when (and (not agent-workspace-agents-talk) (agent-workspace--finish-theirs-p move))
                       (agent-workspace--finish-record move had answer)
                       t))))))))

;; ====== MOVED FOR YOU ======

(defun agent-workspace--move-refusal (issue)
  "Why ISSUE isn't to be moved but by who has it, or nil."
  (let ((id (plist-get issue :id))
        (assignee (or (plist-get issue :assignee) "")))
    (pcase (plist-get issue :status)
      ('closed (format "%s is closed already. Nothing changed" id))
      ('in_progress
       (format "%s is in progress%s: who has it moves it, as its step ends. Nothing changed" id
               (if (string-empty-p assignee) "" (concat ", " assignee "'s")))))))

(cl-defun agent-workspace-move (project id outcome answer &key by notes to filed)
  "Issue ID of PROJECT, which nobody works on, moved for you by OUTCOME.
As x moves one on from a step of yours, nothing asked, and from an agent's
step too: where its step's OUTCOME leads, by the coordinator.  BY: the lead
that does it at your word, its name; nil: you.  NOTES, TO and FILED: as
`agent-workspace-finish' takes them.  In the background: ANSWER is called
with a reply as that one's.  Refused, nothing changed: an issue in progress
or closed, and an OUTCOME its step hasn't."
  (agent-workspace--outcome-follow project by id outcome answer #'agent-workspace--move-refusal
                                   :notes notes :to to :filed filed))

(provide 'agent-workspace-request-finish)

;;; agent-workspace-request-finish.el ends here
