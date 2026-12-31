;;; agent-workspace-flow-move.el --- An issue moved on from a step of yours  -*- lexical-binding: t; -*-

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

;; x on an issue in the flow's pane, the issue list or the reader: an
;; outcome of its step followed, when that step is yours and no agent holds
;; it.  A fix an investigation filed waits at open, say: x, a yes, and it's
;; the builders'.
;;
;; One outcome: it says where the issue goes, and asks.  Several: which, each
;; with where it leads.  Then the coordinator (coordinator.el) works out the
;; move and makes it in bd, as you: the labels, the status and the assignee
;; the flow says.  Sent back, it's any agent's of that step's role, with a note
;; if you write one; your own step again, the note says so, as an agent's
;; does; at an end, it's closed, with a reason.  This file asks, and says
;; what came of it; the room and the log say the move, with why.
;;
;; Its labels and history are asked of bd as you press it: the list's may be
;; from before.  One an agent took, or that was moved, while you were asked
;; stays as it is.
;;
;; Emacs never waits for bd: it's asked in the background, then you are, then
;; the move is made in the background too, each said in the echo area.  You
;; aren't asked in the middle of something else: gone to another buffer, or a
;; minibuffer open, by the time bd answers, and the issue isn't moved.
;;
;; An agent that holds it at a step of yours asks you: answer that agent,
;; which then moves it on itself (request-finish.el).  An outcome that leads to
;; another flow needs an issue filed or found: said, nothing changed.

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
(declare-function agent-workspace--flow-ways "agent-workspace-flows")
(declare-function agent-workspace--issue "agent-workspace-issues")
(declare-function agent-workspace--issue-agent "agent-workspace-issues")
(declare-function agent-workspace--issues-refresh-soon "agent-workspace-issues")
(declare-function agent-workspace--reader-fetch-now "agent-workspace-issues-reader")
(declare-function agent-workspace--reader-here "agent-workspace-issues-reader")
(declare-function agent-workspace--reader-prefix "agent-workspace-issues-reader")
(declare-function agent-workspace--reader-shown "agent-workspace-issues-reader")
(declare-function agent-workspace--short-id "agent-workspace-issues")
(declare-function agent-workspace-flows "agent-workspace-flows")
(declare-function agent-workspace-issue-flow "agent-workspace-flows")
(defvar agent-workspace--flow-pane-of)
(defvar agent-workspace--issues-project)
(defvar agent-workspace--reader-id)

;; ====== THE ISSUE, AND WHETHER IT'S YOURS TO MOVE ======

(defun agent-workspace--flow-move-here ()
  "The issue x acts on here: (PROJECT . ID), or a user error.
The one read, the one at point in the flow's pane or in the issue list."
  (cond
   ((derived-mode-p 'agent-workspace-reader-mode) (agent-workspace--reader-here))
   ((derived-mode-p 'agent-workspace-flow-mode)
    (pcase (get-text-property (point) 'agent-workspace-flow-spot)
      (`(,(or 'issue 'chain) ,id . ,_) (cons agent-workspace--flow-pane-of id))
      (_ (user-error "No issue here"))))
   ((derived-mode-p 'agent-workspace-issues-mode)
    (cons agent-workspace--issues-project
          (plist-get (or (get-text-property (point) 'agent-workspace-issue)
                         (get-text-property (point) 'agent-workspace-epic)
                         (user-error "No issue here"))
                     :id)))
   (t (user-error "No issue here"))))

(defun agent-workspace--flow-move-refused (project issue at id)
  "Why ISSUE of PROJECT, AT its step, isn't yours to move on, or nil.
AT: `agent-workspace-issue-flow's.  ID: the issue's, as it's shown."
  (let ((job (plist-get at :job))
        (role (plist-get at :role))
        (agent (agent-workspace--issue-agent project issue)))
    (cond
     ((plist-get at :problem) (format "%s's flow can't be followed: %s" id (plist-get at :problem)))
     ((not (plist-get at :flow)) (format "%s is in no flow" id))
     ((eq (plist-get at :state) 'closed) (format "%s is closed" id))
     ((not job) (format "%s is at none of its flow's steps: %s" id (plist-get at :off)))
     ((not (equal role "user"))
      (format "%s is at %s, %s: only an issue at a step of yours is moved on" id job
              (cond (role (format "a step of the %ss" role))
                    ((plist-get (car (last (plist-get at :steps))) :kind) "a step that code does")
                    (t "a workflow's step"))))
     (agent
      (let ((name (agent-workspace-agent-name agent)))
        (format "%s has %s, and asks you at %s: answer %s, who then moves it on" name id job name))))))

;; ====== WHERE ITS OUTCOMES LEAD ======

(defun agent-workspace--flow-move-choices (flow job)
  "Where an issue at JOB of FLOW may go: plists.
One for each step its outcomes lead to: :outcome, :does
\(`agent-workspace--flow-ways') and :to, the step; of a flow's, :to its
\(FLOW JOB)s; of one it's put in, that FLOW and its JOB, a list."
  (seq-mapcat
   (pcase-lambda (`(,outcome ,does . ,targets))
     (if (memq does '(on back))
         (mapcar (lambda (to) (list :outcome outcome :does does :to to)) targets)
       (list (list :outcome outcome :does does :to targets))))
   (agent-workspace--flow-ways flow job)))

(defun agent-workspace--flow-move-whose (flow choice)
  "Whose the step of FLOW is that CHOICE leads to, in words.
\"for the builders\", \"a step of yours\"."
  (agent-workspace--coordinator-whose flow (plist-get choice :to)))

(defun agent-workspace--flow-move-others (choice)
  "The steps of other flows CHOICE leads to: \"check of the flow ticket\"."
  (mapconcat (pcase-lambda (`(,name ,job)) (format "%s of the flow %s" job name)) (plist-get choice :to) ", and "))

(defun agent-workspace--flow-move-label (flow choice)
  "CHOICE, of FLOW, as one of several: \"changes: back to build, for the...\"."
  (concat (plist-get choice :outcome) ": "
          (pcase (plist-get choice :does)
            ('end "close it")
            ('flow (concat "another issue, at " (agent-workspace--flow-move-others choice)))
            ('into (apply #'format "in the flow %s, at %s" (plist-get choice :to)))
            (does (format "%s to %s, %s" (if (eq does 'back) "back" "on") (plist-get choice :to)
                          (agent-workspace--flow-move-whose flow choice))))))

(defun agent-workspace--flow-move-no-other (id job choice)
  "A user error: CHOICE, of issue ID's step JOB, leads to another flow."
  (user-error "%s goes on from %s as another issue, at %s: file it or find it, link the two, \
then close %s. Nothing changed"
              id job (agent-workspace--flow-move-others choice) id))

(defun agent-workspace--flow-move-pick (flow job choices id)
  "The one of CHOICES of FLOW's step JOB you follow for issue ID, or nil.
One: asked to confirm, where it goes said.  Several: which."
  (if (cdr choices)
      (let* ((labels (mapcar (lambda (choice) (cons (agent-workspace--flow-move-label flow choice) choice)) choices))
             (picked (completing-read
                      (format "%s, at %s: " id job)
                      (lambda (string predicate action)
                        ;; In the flow's order.
                        (if (eq action 'metadata)
                            '(metadata (display-sort-function . identity) (cycle-sort-function . identity))
                          (complete-with-action action labels string predicate)))
                      nil t)))
        (cdr (assoc picked labels)))
    (let ((choice (car choices)))
      (when (eq (plist-get choice :does) 'flow)
        (agent-workspace--flow-move-no-other id job choice))
      (and (y-or-n-p (pcase (plist-get choice :does)
                       ('end (format "%s ends at %s: close it? " id job))
                       (does (format "%s to %s, %s? "
                                     (if (eq does 'back) (format "Send %s back" id) (format "Move %s on" id))
                                     (plist-get choice :to) (agent-workspace--flow-move-whose flow choice)))))
           choice))))

;; ====== IN THE BACKGROUND, ONE MOVE OF AN ISSUE AT A TIME ======

(defvar agent-workspace--flow-moving nil
  "The issues x is moving on, each (PROJECT . ID), until that's over.")

(defun agent-workspace--flow-move-over (here text)
  "The move of HERE, (PROJECT . ID), is over: TEXT said, x works on it again."
  (setq agent-workspace--flow-moving (delete here agent-workspace--flow-moving))
  (message "%s" text))

(defun agent-workspace--flow-move-try (here id function)
  "Call FUNCTION, a part of the move of HERE, (PROJECT . ID), run by itself.
An error or a \\`C-g' in it ends the move: said, as no command is there to say
it.  ID: the issue's, as it's shown."
  (condition-case err
      (funcall function)
    (quit (agent-workspace--flow-move-over here (format "%s not moved: you quit" id)))
    (error (agent-workspace--flow-move-over here (error-message-string err)))))

(defun agent-workspace--flow-move-asked (here id callback &rest args)
  "Bd asked ARGS in HERE's project, as you, in the background.
CALLBACK with its JSON.  Bd failing ends the move of HERE, (PROJECT . ID).
ID: the issue's, as it's shown."
  (agent-workspace--bd-ask
   (car here) nil args
   (lambda (result)
     (agent-workspace--flow-move-try
      here id
      (lambda ()
        (pcase (agent-workspace--flow-bd-read result)
          ('error (user-error "%s not moved: bd didn't answer: bd %s, in the project, says why"
                              id (string-join args " ")))
          ('nil (user-error "%s not moved: no bd, or no Beads in this project" id))
          (json (funcall callback json))))))))

(defun agent-workspace--flow-move-ask-soon (here id buffer function &optional delay)
  "Call FUNCTION, which asks you of the move of HERE, once you can be asked.
From a timer, in DELAY seconds (default: at once), not from bd's answer; not
while a command runs or keys are read for one (a search).  Not at all, the
move over, if you've gone from BUFFER, where you pressed x, or are in a
minibuffer.  ID: the issue's, as it's shown."
  (run-at-time
   (or delay 0) nil
   (lambda ()
     (cond
      ((> (minibuffer-depth) 0)
       (agent-workspace--flow-move-over
        here (format "%s not moved: you were in the minibuffer as bd answered; x asks again" id)))
      ((not (eq (window-buffer (selected-window)) buffer))
       (agent-workspace--flow-move-over
        here (format "%s not moved: you were in another buffer as bd answered; x asks again" id)))
      ((or this-command overriding-terminal-local-map)
       (agent-workspace--flow-move-ask-soon here id buffer function 0.2))
      (t (agent-workspace--flow-move-try
          ;; A timer's is t: C-g, and completion as you type, need it nil.
          here id (lambda () (let ((inhibit-quit nil)) (funcall function)))))))))

;; ====== MOVED ======

(defun agent-workspace--flow-move-label-picked (move id)
  "The label MOVE's issue gets, picked by you, or nil if nothing is to pick.
Asked when the next role has several and the issue none of them.  ID: the
issue's, as it's shown."
  (when-let* ((its (plist-get move :pick)))
    (completing-read (format "Which of the %ss' labels for %s: " (plist-get move :role) id) its nil t nil nil (car its))))

(defun agent-workspace--flow-move-make (here id move moved)
  "MOVE made in bd, as you, in the background; then the move of HERE is over.
MOVED, a text, said once it's made, else why it isn't.  HERE: (PROJECT . ID).
ID: the issue's, as it's shown."
  (message "Moving %s..." id)
  (agent-workspace-coordinator-make
   move
   (lambda (made)
     (agent-workspace--flow-move-try
      here id
      (lambda ()
        (pcase (plist-get made :state)
          ('moved
           (agent-workspace-coordinator-say (plist-get made :move))
           (agent-workspace--flow-move-again (car here) (cdr here))
           (agent-workspace--flow-move-over here moved))
          ('unknown (user-error "%s: bd didn't answer in time; gr shows whether it moved" id))
          ('changed (user-error "%s not moved: it changed while you were asked" id))
          (_ (user-error "%s not moved: %s" id (plist-get made :why)))))))))

(defun agent-workspace--flow-move-blockers (issue)
  "The ids of the issues not closed that ISSUE (bd show's alist) waits on."
  (cl-loop for dep in (alist-get 'dependencies issue)
           when (and (equal (alist-get 'dependency_type dep) "blocks")
                     (not (equal (alist-get 'status dep) "closed")))
           collect (alist-get 'id dep)))

(defun agent-workspace--flow-move-again (project id)
  "PROJECT's issues fetched again, and issue ID in the reader if it's read."
  (agent-workspace--issues-refresh-soon project nil 0)
  (when-let* ((buffer (agent-workspace--reader-shown project))
              ((equal (buffer-local-value 'agent-workspace--reader-id buffer) id)))
    (agent-workspace--reader-fetch-now buffer)))

(defun agent-workspace--flow-move-ask (here id shown at flow events)
  "Ask you where the issue HERE, (PROJECT . ID), goes, then move it there.
SHOWN: bd show's alist of it.  AT: where it is, as `agent-workspace-issue-flow'
has it, in FLOW.  EVENTS: its history, if it may go back.  ID: the issue's,
as it's shown."
  (let ((job (plist-get at :job)))
    (if-let* ((choice (agent-workspace--flow-move-pick flow job (agent-workspace--flow-move-choices flow job) id)))
        (cl-flet ((work-out (&rest more)
                    (apply #'agent-workspace-coordinator-work-out (car here) (agent-workspace--issue shown)
                           (plist-get choice :outcome) :events events more)))
          (pcase (plist-get choice :does)
            ('flow (agent-workspace--flow-move-no-other id job choice))
            ('end
             (let ((outcome (plist-get choice :outcome)))
               (agent-workspace--flow-move-make
                here id
                (work-out :notes (read-string (format "Reason for closing %s (default %s): " id outcome) nil nil outcome))
                (format "%s closed" id))))
            (does
             (let* ((to (plist-get choice :to))
                    (label (agent-workspace--flow-move-label-picked (work-out :to to) id))
                    (notes (cond ((equal to job) (read-string (format "Why %s is at %s again (may be empty): " id job)))
                                 ((eq does 'back) (read-string (format "What %s needs (empty: no note): " id)))))
                    (blockers (agent-workspace--flow-move-blockers shown)))
               (agent-workspace--flow-move-make
                here id (work-out :to to :label label :notes notes)
                (format "%s is at %s now, %s%s" id to (agent-workspace--flow-move-whose flow choice)
                        (if blockers (format "; still blocked by %s" (string-join blockers ", ")) "")))))))
      (agent-workspace--flow-move-over here (format "%s stays at %s" id job)))))

(defun agent-workspace-flow-follow ()
  "Move the issue here on from a step of yours, as its flow says (x).
In the flow's pane, the issue list and the reader.  Its step has one
outcome: you confirm it; several: you pick one.  Then its labels, its
status and its assignee are changed in bd, as you: a fix waiting at open is
the builders' now.  Sent back, it's any agent's of that step's role; at an
end, it's closed, with a reason you're asked.  Nothing changed, and why
said: it's at no step of yours, in no flow, an agent has it (answer that
agent), or the outcome leads to another flow.

Bd is asked in the background, before you are and as the issue is moved,
what comes of it said in the echo area.  Gone to another buffer or in a
minibuffer as bd answers, you aren't asked, and it isn't moved.  A user
error if x is moving the issue already."
  (interactive)
  (pcase-let* ((here (agent-workspace--flow-move-here))
               (`(,project . ,full) here)
               (id (substring-no-properties
                    (agent-workspace--short-id full (agent-workspace--reader-prefix project full))))
               (buffer (window-buffer (selected-window))))
    (when (member here agent-workspace--flow-moving)
      (user-error "%s is being moved already" id))
    (push here agent-workspace--flow-moving)
    (message "Asking bd about %s..." id)
    (agent-workspace--flow-move-asked
     here id
     (lambda (json)
       (let* ((shown (car json))
              (issue (agent-workspace--issue shown))
              (at (agent-workspace-issue-flow project issue)))
         (when-let* ((why (agent-workspace--flow-move-refused project issue at id)))
           (user-error "%s" why))
         (let ((flow (cdr (assoc (plist-get at :flow) (agent-workspace-flows project)))))
           (cl-flet ((ask (events)
                       (agent-workspace--flow-move-ask-soon
                        here id buffer
                        (lambda () (agent-workspace--flow-move-ask here id shown at flow events)))))
             ;; The label it had at the step it would go back to, its history says.
             (if (seq-some (lambda (way) (eq (nth 1 way) 'back))
                           (agent-workspace--flow-ways flow (plist-get at :job)))
                 (agent-workspace--flow-move-asked here id #'ask "history" full "--events" "--json")
               (ask nil))))))
     "show" full "--json")))

(provide 'agent-workspace-flow-move)

;;; agent-workspace-flow-move.el ends here
