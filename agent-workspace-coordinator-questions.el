;;; agent-workspace-coordinator-questions.el --- What the coordinator asks you  -*- lexical-binding: t; -*-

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

;; A question of the crew's own to you, not an agent's: the coordinator has no
;; session to raise a hand in.  Another part asks it
;; (`agent-workspace-question-open'), with its answers, each what it does:
;; an agent that reported no outcome (coordinator-unfinished.el) is the first.
;;
;; It shows in the room, a button for each answer; one is answered from
;; elsewhere (a notification, a chat on your phone) by its id
;; (`agent-workspace-question-answer').  `agent-workspace-question-functions'
;; are called as it opens and as it closes.
;;
;; It closes once answered, or by itself: its issue moved by the coordinator,
;; or, as the crew's issues are fetched, no longer as the question has it.  An
;; answer that fails leaves it open, and the room says why.
;;
;; Open ones are kept in this Emacs only: what asked one works it out again
;; after a restart, from Beads and the crew.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--app-buffers "agent-workspace-app")
(declare-function agent-workspace--coordinator-changed "agent-workspace-minimap-coordinator")
(declare-function agent-workspace--inbox-button "agent-workspace-inbox")
(declare-function agent-workspace--room-redraw-soon "agent-workspace-room")
(declare-function agent-workspace-room-post "agent-workspace-room")
(defvar agent-workspace--room-entries)
(defvar agent-workspace--room-indent)

(defvar agent-workspace-question-functions nil
  "Called with a question of the crew's to you, and `opened' or `closed'.
The question a plist (`agent-workspace-questions'); closed, its :answered
is the label of the answer you gave, nil if it closed by itself.")

(defvar agent-workspace--questions nil "The questions open, of every crew, the oldest first.")
(defvar agent-workspace--question-count 0 "Questions asked in this Emacs.")

;; ====== OPEN ======

(defun agent-workspace-questions (project)
  "PROJECT's crew's questions to you that are open, the oldest first.
Each a plist: :id, a string no other question has; :project; :issue, the id
of the one it's about, or nil; :issues, the ids of all of them, that one the
first; :agent, the name of the agent it's about, or
nil; :text, what it asks; :short, that in two or three words, \"no
outcome\", or nil; :answers, a plist each, its :label, which
`agent-workspace-question-answer' takes, and :help, what it does, in more
words, or nil; :asked, when, a `float-time'; :answering, the label of the
answer being carried out, or nil."
  (let ((root (agent-workspace--root project)))
    (seq-filter (lambda (question) (equal (plist-get question :project) root)) agent-workspace--questions)))

(defun agent-workspace-question (id)
  "The open question whose id is ID, or nil: it's closed."
  (seq-find (lambda (question) (equal (plist-get question :id) id)) agent-workspace--questions))

(cl-defun agent-workspace-question-open (project text answers &key issue issues agent stands short)
  "Ask you TEXT, about PROJECT's crew, with ANSWERS.  Return the question.
ANSWERS: a plist each, :label, :help, and :do, a function that does it.
It's called with a function to call once done: with nil, or with why it
isn't, a string.  ISSUE, the id of the issue it's about, or ISSUES, those of
several, and AGENT, the name of the agent.  STANDS: called with ISSUE as
each fetch has it (an issue plist, nil if it's gone), nil once the question
no longer holds: it closes.  Of several issues, one that's moved, or for
which it no longer holds, is dropped: it closes with the last.
SHORT: TEXT in two or three words, for where there's no room for it."
  (let* ((issues (or issues (and issue (list issue))))
         (issue (car issues))
         (question (list :id (format "%x.%d" (truncate (* 1000000 (float-time)))
                                    (cl-incf agent-workspace--question-count))
                        :project (agent-workspace--root project) :issue issue :issues issues :agent agent :text text :short short
                        :answers answers :asked (float-time) :stands stands :answering nil :answered nil)))
    ;; Open before its line is drawn: its buttons are.
    (setq agent-workspace--questions (append agent-workspace--questions (list question)))
    (agent-workspace-room-post project :kind 'question :agent agent :issue-id issue :text text
                               :question (plist-get question :id))
    (agent-workspace--coordinator-changed project)
    (run-hook-with-args 'agent-workspace-question-functions question 'opened)
    question))

;; ====== CLOSED ======

(defun agent-workspace--question-close (question &optional label)
  "QUESTION closed, LABEL its answer, or nil; nothing if it's closed already.
One closed as its answer is carried out (its issue moved by it) is
answered so."
  (when (memq question agent-workspace--questions)
    (setq agent-workspace--questions (remq question agent-workspace--questions))
    (plist-put question :answered (or label (plist-get question :answering)))
    (agent-workspace--question-drawn question)
    (agent-workspace--coordinator-changed (plist-get question :project))
    (run-hook-with-args 'agent-workspace-question-functions question 'closed)))

(defun agent-workspace--question-drawn (question)
  "QUESTION's line in its room drawn again: what you answered, no buttons."
  (let ((project (plist-get question :project)))
    ;; Its feed as it is: none is made for a crew that's closing.
    (when-let* ((buffer (seq-find (lambda (buffer) (eq (buffer-local-value 'major-mode buffer) 'agent-workspace-room-mode))
                                  (agent-workspace--app-buffers project))))
      (with-current-buffer buffer
        (dolist (entry agent-workspace--room-entries)
          (when (equal (plist-get entry :question) (plist-get question :id))
            (plist-put entry :answered (plist-get question :answered)))))
      (agent-workspace--room-redraw-soon project))))

(defun agent-workspace--questions-moved (project id)
  "Issue ID of PROJECT moved: the questions about it are closed.
One about others too is about those alone from now on."
  (dolist (question (agent-workspace-questions project))
    (when (member id (plist-get question :issues))
      (agent-workspace--question-about question (remove id (plist-get question :issues))))))

(defun agent-workspace--question-about (question ids)
  "QUESTION is about the issues IDS alone, some of its own; none: closed.
Return IDS."
  (cond ((not ids) (agent-workspace--question-close question))
        ((not (equal ids (plist-get question :issues)))
         (plist-put question :issues ids)
         (plist-put question :issue (car ids))
         (agent-workspace--coordinator-changed (plist-get question :project))))
  ids)

(defun agent-workspace--question-holds (question issues)
  "Non-nil if QUESTION still holds, by ISSUES, as they're now; else it's closed.
Of its several issues, those it no longer holds for are dropped."
  (let ((stands (plist-get question :stands)))
    (cl-flet ((holds (id) (funcall stands (seq-find (lambda (issue) (equal (plist-get issue :id) id)) issues))))
      (cond ((not stands))
            ((plist-get question :issues)
             (agent-workspace--question-about question (seq-filter #'holds (plist-get question :issues))))
            ;; About none: STANDS says it by itself.
            ((holds nil))
            (t (agent-workspace--question-close question) nil)))))

(defun agent-workspace--questions-fetched-h (project data)
  "PROJECT's issues fetched (DATA): the questions that no longer hold, closed.
Not by a fetch started before one was asked.  In
`agent-workspace-issues-fetched-functions'."
  (unless (plist-get data :error)
    (dolist (question (agent-workspace-questions project))
      (when (> (or (plist-get data :started) 0) (plist-get question :asked))
        (agent-workspace--question-holds question (plist-get data :issues))))))

(defun agent-workspace--questions-changed-h (agent what)
  "AGENT's WHAT changed: out of its crew, the questions about it are closed.
In `agent-workspace-change-functions'."
  (when (memq what '(forgotten closed))
    (dolist (question (agent-workspace-questions (agent-workspace-agent-project agent)))
      (when (equal (plist-get question :agent) (agent-workspace-agent-name agent))
        (agent-workspace--question-close question)))))

(defun agent-workspace--questions-renamed-h (agent was)
  "AGENT renamed from WAS: the questions about it name it so.
In `agent-workspace-renamed-functions'."
  (dolist (question (agent-workspace-questions (agent-workspace-agent-project agent)))
    (when (equal (plist-get question :agent) was)
      (plist-put question :agent (agent-workspace-agent-name agent)))))

;; ====== ANSWERED ======

(defun agent-workspace-question-answer (id label &optional then)
  "Answer the question whose id is ID with LABEL, one of its answers'.
Done in the background: it closes, and THEN, a function, is called with nil;
or it isn't, the question stays open, the room says why, and THEN is called
with that, a string.  A user error, nothing done, if it's closed, has no
such answer, or is being answered.

  (agent-workspace-question-answer
   (plist-get (car (agent-workspace-questions project)) :id) \"Leave it\")"
  (let* ((question (or (agent-workspace-question id) (user-error "That question is closed: nothing answered")))
         (answer (or (seq-find (lambda (answer) (equal (plist-get answer :label) label)) (plist-get question :answers))
                     (user-error "The question has no answer %s" label))))
    (when (plist-get question :answering)
      (user-error "The question is being answered: %s" (plist-get question :answering)))
    (plist-put question :answering label)
    (agent-workspace--coordinator-changed (plist-get question :project))
    (condition-case err
        (funcall (plist-get answer :do)
                 (lambda (why)
                   (if (not why)
                       (agent-workspace--question-close question label)
                     (plist-put question :answering nil)
                     (agent-workspace--coordinator-changed (plist-get question :project))
                     (agent-workspace-room-post (plist-get question :project) :kind 'note :agent (plist-get question :agent)
                                                :issue-id (plist-get question :issue)
                                                :text (format "\"%s\" not done: %s" label why)))
                   (when then (funcall then why))))
      (error (plist-put question :answering nil)
             (agent-workspace--coordinator-changed (plist-get question :project))
             (signal (car err) (cdr err))))))

;; ====== IN THE ROOM ======

(defun agent-workspace--room-question-line (entry)
  "The line under a question ENTRY in the room.
Its answers' buttons while it's open, the one you gave, else nothing."
  (let ((indent (make-string agent-workspace--room-indent ?\s))
        (question (agent-workspace-question (plist-get entry :question))))
    (cond
     ((plist-get entry :answered)
      (concat indent (propertize (format "→ %s (you)" (plist-get entry :answered)) 'face 'shadow)))
     (question
      (concat indent
              (mapconcat (pcase-lambda ((map :label :help))
                           (let ((button (agent-workspace--inbox-button
                                          label (lambda () (agent-workspace-question-answer (plist-get question :id) label)))))
                             (if help (propertize button 'help-echo help) button)))
                         (plist-get question :answers) " "))))))

(provide 'agent-workspace-coordinator-questions)

;;; agent-workspace-coordinator-questions.el ends here
