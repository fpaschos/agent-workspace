;;; agent-workspace-worktree-borrow.el --- A worktree of yours, borrowed for an issue  -*- lexical-binding: t; -*-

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

;; The issue you give an agent (c, t, an offer's button) may have its branch
;; checked out in a worktree of yours, one the agent workspace doesn't manage:
;; git has a branch in one worktree at a time.  You're asked whether the agent
;; may borrow that one for the issue.  Yes: its session starts there, on that
;; branch, the files as they are.  No: nothing is given, and you're told how
;; to free the branch.
;;
;; It stays yours: never switched, moved, locked, removed or noted as the
;; agent's.  So the borrow is kept beside the agent, whose own worktree (its
;; slot, what all that acts on) rests meanwhile.  Where it works is
;; `agent-workspace-agent-folder'.
;;
;; It's borrowed for that issue: once the issue leaves the agent (finished,
;; given back, taken away), it's handed back, and the agent's session, if it
;; still runs there, starts again in its own worktree as it rests.  You took
;; the branch or the folder back meanwhile: the same, the issue still its, its
;; branch opened in its own worktree as its next turn starts.
;;
;; Kept in crew.json, so it's there after a restart of Emacs.  Never borrowed:
;; the main checkout, an agent's worktree, one another agent works in, a
;; worktree of another repository.  Asked only as you give the issue in Emacs:
;; the coordinator, the command line and an agent that takes an issue are
;; refused, told how to free the branch.

;;; Code:

(require 'cl-lib)
(require 'generator)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-worktree)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--hold-keeps-p "agent-workspace-holds")
(declare-function agent-workspace--look-until "agent-workspace-holds")
(declare-function agent-workspace--give-ready-p "agent-workspace-issues-give")
(declare-function agent-workspace--given-id "agent-workspace-issues-give")
(declare-function agent-workspace--shell-quote "agent-workspace-session")
(declare-function agent-workspace--worktree-repository "agent-workspace-worktree-repositories")

(defvar agent-workspace--borrows (make-hash-table :test #'eq :weakness 'key)
  "The worktree of yours each agent borrows, a plist.
:issue, the issue it's for; :dir, its folder; :branch, the one it's on;
:changes, the files not committed there as it was borrowed: yours.")

(defvar agent-workspace--borrow-sessions (make-hash-table :test #'eq :weakness 'key)
  "The folder of yours each agent's session was started in, if in one.
It runs there still once the borrow is over, until it starts again.")

(defvar agent-workspace--borrow-timers (make-hash-table :test #'eq :weakness 'key)
  "The next look at each agent to leave a worktree handed back.")

(defconst agent-workspace--borrow-leave-every 3
  "Seconds between two looks at an agent to leave a worktree handed back.
At rest, but held by what a fresh session would lose: text typed at its
prompt, a prompt queued.")

;; ====== WHERE AN AGENT WORKS ======

(defun agent-workspace--borrow-on-p (dir branch)
  "Non-nil if the worktree DIR is on BRANCH, or in a rebase of it."
  (if-let* ((head (agent-workspace--worktree-head dir)))
      (equal head branch)
    (seq-some (lambda (file)
                (when-let* ((name (agent-workspace--worktree-file dir file)))
                  (equal (string-trim name) (concat "refs/heads/" branch))))
              '("rebase-merge/head-name" "rebase-apply/head-name"))))

(defun agent-workspace--borrowed (agent)
  "What AGENT borrows (`agent-workspace--borrows'), or nil.
nil too if you took it back: its folder gone, or on another branch.  Read
from its git files, git not run."
  (when-let* ((borrow (gethash agent agent-workspace--borrows))
              (dir (plist-get borrow :dir))
              (repository (agent-workspace--worktree-repository dir))
              ((equal (file-truename repository) (file-truename (agent-workspace-agent-project agent))))
              ((agent-workspace--borrow-on-p dir (plist-get borrow :branch))))
    borrow))

(defun agent-workspace-agent-folder (agent)
  "The folder AGENT works in: its worktree, or one of yours it borrows.
Where its session runs, or would start: \"/p/.agent-shell/worktrees/ada/\",
or \"/home/me/lexer/\" while that's borrowed for its issue."
  (or (if (agent-workspace-live-p agent)
          (gethash agent agent-workspace--borrow-sessions)
        (plist-get (agent-workspace--borrowed agent) :dir))
      (agent-workspace-agent-worktree agent)))

(defun agent-workspace-borrowing-p (agent)
  "Non-nil if AGENT works in a worktree of yours, not its own."
  (not (equal (agent-workspace-agent-folder agent) (agent-workspace-agent-worktree agent))))

(defun agent-workspace--folder-live (agent)
  "The folder AGENT works in, if it's there; else nil."
  (when-let* ((dir (agent-workspace-agent-folder agent)))
    (and (file-exists-p (expand-file-name ".git" dir)) dir)))

(defun agent-workspace--borrow-misplaced-p (agent)
  "Non-nil if AGENT's session, running, isn't where one would start now.
It's to work in a worktree of yours, or no longer."
  (and (agent-workspace-live-p agent)
       (not (equal (gethash agent agent-workspace--borrow-sessions)
                   (plist-get (agent-workspace--borrowed agent) :dir)))))

;; ====== ASKED ======

(defun agent-workspace--branch-free-text (project worktree)
  "How to free the branch checked out in WORKTREE, one of PROJECT's not an agent's.
WORKTREE: as `agent-workspace--worktrees' has it.  \"To free it: git -C
~/lexer switch --detach, or git worktree remove ~/lexer\".  The main
checkout, and a locked one, git doesn't remove."
  (let* ((dir (plist-get worktree :dir))
         (quote (lambda (dir) (agent-workspace--shell-quote (abbreviate-file-name (directory-file-name dir)))))
         (shown (funcall quote dir)))
    (cond ((not (file-directory-p dir))
           (format "That folder is gone. To free it: git -C %s worktree prune" (funcall quote project)))
          ((or (plist-get worktree :locked) (equal dir (file-name-as-directory (file-truename project))))
           (format "To free it: git -C %s switch --detach" shown))
          (t (format "To free it: git -C %s switch --detach, or git worktree remove %s" shown shown)))))

(iter-defun agent-workspace--branch-yours-steps (project branch &optional repository)
  "The steps saying that BRANCH is checked out in a worktree of yours.
And how to free it.  PROJECT: the repository, named REPOSITORY if it isn't
the crew's project."
  (let ((worktree (seq-find (lambda (worktree) (equal (plist-get worktree :branch) branch))
                            (iter-yield-from (agent-workspace--worktrees-steps project)))))
    (format "%s%s is checked out in %s. %s" branch (if repository (concat " of " repository) "")
            (abbreviate-file-name (directory-file-name (plist-get worktree :dir)))
            (agent-workspace--branch-free-text project worktree))))

(iter-defun agent-workspace--borrow-find-steps (project issue type title)
  "The steps finding the worktree of yours that has ISSUE's branch, or nil.
In PROJECT; ISSUE of TYPE, titled TITLE.  A borrow, as
`agent-workspace--borrows' has it, with :why, why it can't be one, if so:
the main checkout, or its folder gone."
  (when-let* ((branch (iter-yield-from (agent-workspace--issue-branch-there-steps project issue type title)))
              (dir (iter-yield-from (agent-workspace--branch-holder-steps project branch)))
              ;; An agent's, one forgotten too.
              ((not (or (agent-workspace--worktree-agent-name dir)
                        (string-prefix-p (file-name-as-directory
                                          (file-truename (expand-file-name agent-workspace-worktrees-directory project)))
                                         dir)))))
    (append (list :issue issue :dir dir :branch branch)
            (if (or (not (file-directory-p dir)) (equal dir (file-name-as-directory (file-truename project))))
                (list :why (iter-yield-from (agent-workspace--branch-yours-steps project branch)))
              (list :changes (mapcar #'agent-workspace--change-file
                                     (iter-yield-from (agent-workspace--changes-steps dir))))))))

(defun agent-workspace--change-file (line)
  "The file LINE, one of git status's (--porcelain), names.
\" M lexer.el\", the first without its space, is \"lexer.el\"; \"?? notes/\",
\"notes/\"."
  (replace-regexp-in-string "\\`[ MTADRCU?!]\\{1,2\\} +" "" line))

(defun agent-workspace--borrow-refuse (project issue why)
  "ISSUE of PROJECT not given, WHY: a user error, said in the room too."
  (let ((text (format "%s not given: %s" issue why)))
    (when (fboundp 'agent-workspace-room-post)
      (agent-workspace-room-post project :kind 'note :text text))
    (user-error "%s" text)))

(defun agent-workspace--borrow-ask (project issue type title &optional agent)
  "Ask whether ISSUE's agent may borrow the worktree of yours on its branch.
ISSUE of PROJECT, of TYPE, titled TITLE; AGENT, if it's there already.
Return what's borrowed (`agent-workspace--borrows'), nil if its branch is in
none.  A user error if it can't be, or you say no: how to free the branch.
Emacs waits for git: it's you who gives it, nothing claimed yet."
  (when-let* ((borrow (agent-workspace--git-run (agent-workspace--borrow-find-steps project issue type title) project)))
    (let* ((dir (plist-get borrow :dir))
           (shown (abbreviate-file-name (directory-file-name dir)))
           (changes (length (plist-get borrow :changes)))
           (other (seq-find (lambda (other)
                              (and (not (eq other agent))
                                   (member dir (list (gethash other agent-workspace--borrow-sessions)
                                                     (plist-get (agent-workspace--borrowed other) :dir)))))
                            (agent-workspace-agents project))))
      (cond
       ((plist-get borrow :why)
        (agent-workspace--borrow-refuse project issue (plist-get borrow :why)))
       (other
        (agent-workspace--borrow-refuse
         project issue (format "%s is checked out in %s, which %s still works in"
                               (plist-get borrow :branch) shown (agent-workspace-agent-name other))))
       ((y-or-n-p (format "%s is checked out in %s, a worktree of yours%s. Let %s borrow it for %s? "
                          (plist-get borrow :branch) shown
                          (if (> changes 0)
                              (format ", with %d %s not committed" changes (if (= changes 1) "change" "changes"))
                            "")
                          (if agent (agent-workspace-agent-name agent) "the agent") issue))
        borrow)
       (t
        (agent-workspace--borrow-refuse
         project issue
         (agent-workspace--git-run (agent-workspace--branch-yours-steps project (plist-get borrow :branch))
                                   project)))))))

;; ====== BORROWED, HANDED BACK ======

(defun agent-workspace--borrow-set (agent borrow)
  "AGENT borrows BORROW (`agent-workspace--borrow-ask''s), if non-nil."
  (when borrow
    (puthash agent borrow agent-workspace--borrows)
    (agent-workspace--changed agent 'borrowed)))

(defun agent-workspace--borrow-for (agent issue)
  "What AGENT borrows for ISSUE, or nil: nothing, or you took it back."
  (when-let* ((borrow (agent-workspace--borrowed agent))
              ((equal (plist-get borrow :issue) issue)))
    borrow))

(defun agent-workspace--borrow-end (agent)
  "AGENT borrows nothing any more.
Its session, if it runs there, starts again in its own worktree once it
rests."
  (when (gethash agent agent-workspace--borrows)
    (remhash agent agent-workspace--borrows)
    (agent-workspace--changed agent 'borrowed)
    ;; Out of what ends it: given another issue, it starts again for that.
    (run-at-time 0 nil #'agent-workspace--borrow-leave agent)))

(defun agent-workspace--borrow-noted (agent issue)
  "AGENT has ISSUE now, or none (nil): one borrowed for another handed back."
  (when-let* ((borrow (gethash agent agent-workspace--borrows))
              ((not (equal (plist-get borrow :issue) issue))))
    (agent-workspace--branch-say agent (format "hands %s back: %s is no longer its"
                                               (abbreviate-file-name (directory-file-name (plist-get borrow :dir)))
                                               (plist-get borrow :issue)))
    (agent-workspace--borrow-end agent)))

(defun agent-workspace--borrow-undo (agent issue)
  "AGENT didn't get ISSUE: what it was to borrow for it isn't borrowed."
  (when (and (equal (plist-get (gethash agent agent-workspace--borrows) :issue) issue)
             (not (equal (agent-workspace-agent-issue agent) issue)))
    (agent-workspace--borrow-end agent)))

(defun agent-workspace--borrow-enter (agent)
  "The folder of yours AGENT's session, starting, is to run in, or nil.
nil: in its own worktree.  You took it back: said, the branch of the issue
it has opened in its own as its next turn starts."
  (let* ((lent (gethash agent agent-workspace--borrows))
         (borrow (agent-workspace--borrowed agent))
         (issue (agent-workspace-agent-issue agent)))
    (when (and lent (not borrow))
      (remhash agent agent-workspace--borrows)
      (agent-workspace--changed agent 'borrowed)
      (when (and issue (equal issue (plist-get lent :issue)))
        (puthash agent (list issue nil (agent-workspace-agent-issue-title agent)) agent-workspace--branch-next))
      (agent-workspace--branch-say agent (format "works in its own worktree again: %s is no longer on %s"
                                                 (abbreviate-file-name (directory-file-name (plist-get lent :dir)))
                                                 (plist-get lent :branch))))
    (if (not borrow)
        (progn (remhash agent agent-workspace--borrow-sessions) nil)
      (setf (agent-workspace-agent-branch agent) (plist-get borrow :branch))
      (puthash agent (plist-get borrow :dir) agent-workspace--borrow-sessions))))

(defun agent-workspace--borrow-leave (agent)
  "AGENT's session out of a worktree of yours it no longer borrows.
Started again, fresh, in its own, once it rests with nothing to lose; not
while it's being given an issue, which starts it again itself; nor while you
hold it, or in its minute to look (holds.el): once that's over."
  (when-let* ((timer (gethash agent agent-workspace--borrow-timers)))
    (cancel-timer timer)
    (remhash agent agent-workspace--borrow-timers))
  (when (and (gethash agent agent-workspace--borrow-sessions)
             (agent-workspace--borrow-misplaced-p agent)
             (not (agent-workspace--hold-keeps-p agent))
             (not (agent-workspace--look-until agent))
             (memq agent (agent-workspace-agents (agent-workspace-agent-project agent)))
             (memq (agent-workspace-agent-state agent) '(desk done nap)))
    (if (and (agent-workspace--give-ready-p agent)
             (not (agent-workspace--giving-id agent))
             (not (agent-workspace--given-id agent)))
        (agent-workspace-restart agent "back in its own worktree")
      (puthash agent (run-at-time agent-workspace--borrow-leave-every nil #'agent-workspace--borrow-leave agent)
               agent-workspace--borrow-timers))))

;; ====== KEPT IN CREW.JSON ======

(defun agent-workspace--borrow-entry (agent)
  "What AGENT borrows, as crew.json has it, or nil."
  (when-let* ((borrow (gethash agent agent-workspace--borrows)))
    (list :issue (plist-get borrow :issue) :dir (plist-get borrow :dir) :branch (plist-get borrow :branch)
          :changes (vconcat (plist-get borrow :changes)))))

(defun agent-workspace--borrow-entry-problem (entry)
  "What's wrong with ENTRY, an agent's borrowed in crew.json, or nil."
  (unless (or (null entry)
              (and (consp entry) (keywordp (car entry))
                   (seq-every-p (lambda (key) (stringp (plist-get entry key))) '(:issue :dir :branch))
                   (seq-every-p #'stringp (plist-get entry :changes))))
    "its borrowed isn't an issue, a dir and a branch"))

(defun agent-workspace--borrow-restore (agent entry)
  "AGENT, started again from crew.json, borrows what ENTRY says still."
  (when entry
    (puthash agent (plist-put (copy-sequence entry) :changes (append (plist-get entry :changes) nil))
             agent-workspace--borrows)))

;; ====== TOLD ======

(defun agent-workspace--borrow-context (agent)
  "What AGENT, its session starting in a worktree of yours, is told, or nil.
In `agent-workspace--context-handlers'."
  (when-let* ((borrow (agent-workspace--borrowed agent)))
    (let ((changes (plist-get borrow :changes)))
      (format "For issue %s you work in another worktree than your own: %s, the user's, lent to you for this issue \
because its branch, %s, is checked out there. Make the issue's changes and commits there, on that branch, not in \
your own worktree. It stays the user's: never switch it to another branch, nor move, lock or remove it. It goes back \
to them once the issue is no longer yours.%s"
              (plist-get borrow :issue) (directory-file-name (plist-get borrow :dir)) (plist-get borrow :branch)
              (if changes
                  (format " It had changes not committed before you came: %s%s. They're the user's: leave them as they \
are, and out of your commits, unless the user says otherwise."
                          (string-join (seq-take changes 10) ", ")
                          (if (nthcdr 10 changes) (format " and %d more" (- (length changes) 10)) ""))
                "")))))

(provide 'agent-workspace-worktree-borrow)

;;; agent-workspace-worktree-borrow.el ends here
