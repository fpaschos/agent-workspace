;;; agent-workspace-log-issues.el --- Where an issue's time goes  -*- lexical-binding: t; -*-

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

;; Where an issue's time goes, for the crew's pulse (pulse.el), from its log
;; alone (log.el): the time of the issues whose flow ended over the last 7
;; days, from when an agent first took each to that end, by what went on.
;;
;; Each second counts once, for the first of these that holds:
;; - the coordinator did a step of the issue's (publish, merge, load);
;; - an agent worked on it, by its role;
;; - an agent waited on its commands (its tests, its checks) after its turn,
;;   by its role;
;; - it waited on you: an agent's hand raised on it, or the coordinator's
;;   question about it;
;; - nobody was on it: between two steps, no agent free, its agent's session
;;   starting.
;; The time the crew was closed is none of these: left out.
;;
;; An issue sent back is one: its builder's two turns at it add up.  So is one
;; whose flow ended twice (reopened, say), the time between left out.
;;
;; One pass over the log, its lines in order: an issue's time is added up only
;; as something of its own changes, and as the crew closes.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'agent-workspace-log)

(cl-defstruct (agent-workspace--log-track (:constructor agent-workspace--log-track-make)
                                          (:copier nil))
  "An issue's time as a log is gone through.
SINCE: up to when it's added up.  PARTS: ((PART . SECONDS)...).
AGENTS: those on it, ((NAME WHAT ROLE)...), WHAT `work', `wait' or
`you', the latest first.
STEPS: the coordinator's going on, by name; ASKED, non-nil while its
question waits for your answer.  NAMES: the steps it did, the first first."
  since parts agents steps asked names)

(defun agent-workspace--log-track-part (track)
  "What goes on with TRACK's issue: the part its time now counts for.
`coordinator', (work . ROLE), (wait . ROLE), `you' or `nobody', the first
that holds."
  (let ((agents (agent-workspace--log-track-agents track)))
    (cl-flet ((on (what) (when-let* ((agent (seq-find (lambda (agent) (eq (nth 1 agent) what)) agents)))
                           (cons what (nth 2 agent)))))
      (cond ((agent-workspace--log-track-steps track) 'coordinator)
            ((on 'work))
            ((on 'wait))
            ((or (on 'you) (agent-workspace--log-track-asked track)) 'you)
            (t 'nobody)))))

(defun agent-workspace--log-track-to (track time)
  "TRACK's time added up to TIME, for what went on since it last was."
  (let ((seconds (- time (agent-workspace--log-track-since track))))
    (when (> seconds 0)
      (cl-incf (alist-get (agent-workspace--log-track-part track) (agent-workspace--log-track-parts track)
                          0 nil #'equal)
               seconds))
    (setf (agent-workspace--log-track-since track) time)))

(defun agent-workspace--log-flow-end-p (entry)
  "Non-nil if ENTRY, a move's of the log, ended its issue's flow.
It led to no step: not on to another flow, nor handed back.  Older logs
don't say what a move does."
  (and (not (plist-get entry :to))
       (memq (plist-get entry :does) '(nil end))
       (not (equal (plist-get entry :outcome) "hand-back"))))

(defun agent-workspace--log-issue-times (entries now)
  "Where an issue's time goes, from a crew's log's ENTRIES (newest first).
Over the issues whose flow ended in the last 7 days by NOW, today the
last.

A plist: :issues, how many; :seconds, the average time of one, from when
an agent first took it to its flow's end, the crew closed left out;
:parts, ((PART . SECONDS)...), what it's made of on average, the longest
first, PART as `agent-workspace--log-track-part' gives it; :steps, the
names of the coordinator's steps among them, in the order they're done.
2 issues, their builder at work 20 and 40 minutes, then merged in 2 each:
:issues 2 :seconds 1920.0 :parts (((work . \"builder\") . 1800.0)
\(coordinator . 120.0)) :steps (\"merge\").  None: :issues 0, the rest nil."
  (let* ((chronological (reverse (seq-remove (lambda (entry) (eq (plist-get entry :kind) 'scaling)) entries)))
         (names (agent-workspace--log-names chronological))
         (week (agent-workspace--log-day-start now 6))
         ;; The issues in a flow, by id; those whose flow ended this week too.
         (tracks (make-hash-table :test #'equal))
         (ended (make-hash-table :test #'equal))
         ;; The issue each agent is on, by its name now.
         (on (make-hash-table :test #'equal))
         (open nil) (last nil))
    (cl-labels
        ((off (name)
           (when-let* ((track (gethash (gethash name on) tracks)))
             (setf (agent-workspace--log-track-agents track)
                   (assoc-delete-all name (agent-workspace--log-track-agents track))))
           (remhash name on))
         (shut (time)
           (maphash (lambda (_ track)
                      (agent-workspace--log-track-to track time)
                      (setf (agent-workspace--log-track-agents track) nil
                            (agent-workspace--log-track-steps track) nil
                            (agent-workspace--log-track-asked track) nil))
                    tracks)
           (clrhash on)
           (setq open nil))
         (reopen (time)
           (maphash (lambda (_ track) (setf (agent-workspace--log-track-since track) time)) tracks)
           (setq open t)))
      (dolist (entry chronological)
        (let* ((time (plist-get entry :time))
               (kind (plist-get entry :kind))
               (issue (plist-get entry :issue))
               (track (and issue (gethash issue tracks))))
          (pcase kind
            ;; Open again without a close: Emacs stopped, closed from its
            ;; last line.
            ('open (when open (shut last))
                   (reopen time))
            ('close (when open (shut time)))
            ((or 'state 'step 'move) (unless open (reopen time))))
          (when (and track open (memq kind '(state step move)))
            (agent-workspace--log-track-to track time))
          (pcase kind
            ('state
             (let* ((agent (plist-get entry :agent))
                    (name (gethash agent names agent))
                    (what (pcase (plist-get entry :state) ('working 'work) ('waiting 'wait) ('hand 'you)))
                    (before (gethash (gethash name on) tracks)))
               ;; The issue it was on, another's time up to now.
               (when (and before (not (eq before track)))
                 (agent-workspace--log-track-to before time))
               (off name)
               (when (and issue what)
                 (unless track
                   (setq track (puthash issue (agent-workspace--log-track-make :since time) tracks)))
                 (puthash name issue on)
                 (setf (agent-workspace--log-track-asked track) nil)
                 (push (list name what (or (plist-get entry :role) "worker"))
                       (agent-workspace--log-track-agents track)))))
            ('step
             (when track
               (let ((step (plist-get entry :step))
                     (state (format "%s" (plist-get entry :state))))
                 (pcase state
                   ("started"
                    (cl-pushnew step (agent-workspace--log-track-steps track) :test #'equal)
                    (unless (member step (agent-workspace--log-track-names track))
                      (setf (agent-workspace--log-track-names track)
                            (append (agent-workspace--log-track-names track) (list step)))))
                   ;; Asked whether to stop it, as it goes on: at work still.
                   ((guard (plist-get entry :running)))
                   (_ (setf (agent-workspace--log-track-steps track)
                            (remove step (agent-workspace--log-track-steps track)))))
                 (setf (agent-workspace--log-track-asked track)
                       (and (member state '("asked" "left")) (not (plist-get entry :running)))))))
            ('move
             (when track
               (setf (agent-workspace--log-track-asked track) nil)
               (when (agent-workspace--log-flow-end-p entry)
                 (remhash issue tracks)
                 (when (>= time week)
                   (push track (gethash issue ended)))))))
          (setq last time))))
    (agent-workspace--log-issue-average (hash-table-values ended))))

(defun agent-workspace--log-issue-average (issues)
  "ISSUES' times averaged, as `agent-workspace--log-issue-times' says them.
Each a list of its tracks, one for each flow of its that ended."
  (let ((n (length issues))
        (tracks (apply #'append issues))
        (parts nil))
    (dolist (track tracks)
      (pcase-dolist (`(,part . ,seconds) (agent-workspace--log-track-parts track))
        (cl-incf (alist-get part parts 0 nil #'equal) seconds)))
    (append
     (list :issues n)
     (when parts
       (list :seconds (/ (apply #'+ (mapcar #'cdr parts)) (float n))
             :parts (seq-sort-by #'cdr #'> (mapcar (lambda (part) (cons (car part) (/ (cdr part) (float n)))) parts))
             :steps (seq-uniq (seq-mapcat #'agent-workspace--log-track-names
                                          ;; The one of the most steps first: their order.
                                          (seq-sort-by (lambda (track) (length (agent-workspace--log-track-names track)))
                                                       #'> tracks))))))))

(provide 'agent-workspace-log-issues)

;;; agent-workspace-log-issues.el ends here
