;;; agent-workspace-beads-watch.el --- A project's .beads, watched  -*- lexical-binding: t; -*-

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

;; One watch of a project's .beads (file-notify, debounced), while its app is
;; open, an agent of it has its loop on, or one of its flows has a step the
;; coordinator does.  As it changes, by anyone, the app's issue list is fetched again
;; (issues.el), and the coordinator looks for issues to give, and steps to do
;; (`agent-workspace--dispatch-look-all').  It looks every
;; `agent-workspace-loop-check' minutes too, but for the app alone.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'filenotify)
(require 'agent-workspace)
(require 'agent-workspace-core)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--app "agent-workspace-app")
(declare-function agent-workspace--issues-refresh-soon "agent-workspace-issues")
(declare-function agent-workspace--dispatch-active-p "agent-workspace-dispatch")
(declare-function agent-workspace--dispatch-look-all "agent-workspace-dispatch")
(declare-function agent-workspace--steps-p "agent-workspace-steps")

;; dispatch.el's.
(defvar agent-workspace-loop-check)

(defconst agent-workspace--beads-debounce 1.0
  "Seconds after the last change to a project's .beads:
when the coordinator looks (a burst of changes: one look).")

;; Loaded over a version that named it otherwise (a crew at work): the same
;; table, its watches going on, none made twice; their events are this file's
;; from then on.
(defvar agent-workspace--beads-watches (or (bound-and-true-p agent-workspace--loop-watches)
                                           (make-hash-table :test #'equal))
  "A project to its watch, while its app is open or an agent of it loops:
a plist, :notify (file-notify's descriptors and their files), :timer
\(its look every few minutes, while one loops), :soon (a look to come,
.beads changed).")

(defun agent-workspace--beads-p (project)
  "Non-nil if PROJECT's issues are tracked with Beads (bd there to take them)."
  (and (executable-find "bd") (file-directory-p (expand-file-name ".beads" project))))

(defun agent-workspace--beads-changed (project)
  "PROJECT's .beads changed, by anyone:
the coordinator looks in a moment, and its app's issue list is fetched
again (a burst of changes: once each)."
  (when-let* ((watch (gethash project agent-workspace--beads-watches)))
    (agent-workspace--beads-notify project watch)
    ;; The list's own timer: a crew agent's bd command, also in the burst,
    ;; puts it sooner, its fetch noted as that agent's (the room says what
    ;; it did), and fetches once.
    (agent-workspace--issues-refresh-soon project nil agent-workspace--beads-debounce)
    (when-let* ((timer (plist-get watch :soon)))
      (cancel-timer timer))
    (puthash project (plist-put watch :soon (run-at-time agent-workspace--beads-debounce nil
                                                         #'agent-workspace--dispatch-look-all project))
             agent-workspace--beads-watches)))

(defun agent-workspace--beads-notify-event (project entry event)
  "EVENT of ENTRY, one of PROJECT's .beads watches (DESCRIPTOR . FILE).

EVENT of ENTRY, one of PROJECT's .beads watches (DESCRIPTOR . FILE): its
.beads changed.  ENTRY ended (its file removed or replaced): forgotten at
once, as its descriptor, a number with kqueue, is then given to the next
watch made, another project's maybe; its file watched again once
file-notify is done with it.  One ended by us, forgotten already:
nothing."
  (if (not (eq (nth 1 event) 'stopped))
      (agent-workspace--beads-changed project)
    (when-let* ((watch (gethash project agent-workspace--beads-watches))
                ((memq entry (plist-get watch :notify))))
      (plist-put watch :notify (delq entry (plist-get watch :notify)))
      (run-at-time 0 nil #'agent-workspace--beads-changed project))))

(defun agent-workspace--beads-notify (project watch)
  "WATCH's file-notify watches of PROJECT's .beads.

WATCH's file-notify watches of PROJECT's .beads (the folder: files made
there; its last-touched: what bd changes), added where missing or gone."
  (let* ((beads (expand-file-name ".beads" project))
         (watches (seq-filter (lambda (entry) (file-notify-valid-p (car entry))) (plist-get watch :notify))))
    (dolist (file (list beads (expand-file-name "last-touched" beads)))
      (when (and (file-exists-p file) (not (rassoc file watches)))
        (let ((entry (cons nil file)))
          (when-let* ((descriptor (condition-case nil
                                      (file-notify-add-watch
                                       file '(change)
                                       (lambda (event) (agent-workspace--beads-notify-event project entry event)))
                                    (error nil))))
            (setcar entry descriptor)
            (push entry watches)))))
    (puthash project (plist-put watch :notify watches) agent-workspace--beads-watches)))

(defun agent-workspace--beads-watch-update (project)
  "PROJECT's .beads watched while needed, looked at every few minutes.

PROJECT's .beads watched while its app is open (its issue list fetched
again as it changes), an agent of it loops (its session running), or one
of its flows has a step the coordinator does (steps.el), one watch for
all; looked at every few minutes but for the app alone.  None: not
watched."
  (let* ((key (agent-workspace--root project))
         (agents (agent-workspace-agents key))
         (looping (or (seq-some #'agent-workspace--dispatch-active-p agents)
                      (and agents (agent-workspace--steps-p key))))
         (watch (gethash key agent-workspace--beads-watches))
         (timer (plist-get watch :timer)))
    (cond
     ((not (or looping (agent-workspace--app key)))
      (agent-workspace--beads-unwatch key))
     ((and looping (not timer))
      (let ((minutes agent-workspace-loop-check))
        (puthash key (plist-put watch :timer (and (numberp minutes) (> minutes 0)
                                                  (run-at-time (* 60 minutes) (* 60 minutes)
                                                               #'agent-workspace--dispatch-look-all key 'poll)))
                 agent-workspace--beads-watches)))
     ((and timer (not looping))
      (cancel-timer timer)
      (puthash key (plist-put watch :timer nil) agent-workspace--beads-watches))
     ((not watch)
      (puthash key (list :timer nil) agent-workspace--beads-watches)))
    (when (and (not watch) (gethash key agent-workspace--beads-watches))
      (agent-workspace--beads-notify key (gethash key agent-workspace--beads-watches)))))

(defun agent-workspace--beads-unwatch (project)
  "PROJECT's .beads no longer watched."
  (when-let* ((watch (gethash project agent-workspace--beads-watches)))
    (dolist (entry (plist-get watch :notify))
      (condition-case nil (file-notify-rm-watch (car entry)) (error nil)))
    (dolist (key '(:timer :soon))
      (when-let* ((timer (plist-get watch key)))
        (cancel-timer timer)))
    (remhash project agent-workspace--beads-watches)))

(when (fboundp 'agent-workspace--loop-notify-event)
  (defalias 'agent-workspace--loop-notify-event #'agent-workspace--beads-notify-event)
  (defalias 'agent-workspace--loop-changed #'agent-workspace--beads-changed))

(provide 'agent-workspace-beads-watch)

;;; agent-workspace-beads-watch.el ends here
