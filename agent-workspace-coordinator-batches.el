;;; agent-workspace-coordinator-batches.el --- A flow's step done once for several issues  -*- lexical-binding: t; -*-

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

;; A flow's command, or its merge, whose batch: says how many issues one run may
;; be for, done by the coordinator (coordinator-steps.el) for those that wait
;; together.  A merge merges their branches one after another, a merge commit
;; each, with one run of its suite.
;;
;; WHICH
;; As the step of one starts, later issues that wait join it, up to that
;; number (`agent-workspace--steps-plan'): each at the same step of the same
;; flow, with a branch in a repository where the first has one too
;; (`agent-workspace--steps-shares'), and needing nothing that a step going, or
;; an earlier one that waits, keeps from it.  Of a merge, each with something to
;; merge.  It never waits for more.  An issue labelled no-batch joins none, and
;; none joins it: the label counts until its command starts, not between two of
;; a batch's runs.
;;
;; A BATCH
;; Each of its issues is a work of its own, claimed, read again, moved on or
;; returned by itself.  They share a plist, their :batch, which is what runs:
;; :project; :works, all of them, in the queue's order; :halves, the works
;; whose outcome isn't known yet, a list for each run still to come, the one
;; that goes first; :failed, the works of its run that failed, the first of
;; those halved; :gathering, non-nil until each is claimed or has left; and
;; what a work alone has of its step: :holds and :reads, what all of them hold
;; and read, kept until the last is over, :job, :since, :does, :spec, :loads,
;; :stop, :timer, :question and :stopped.  So the functions of a step that runs
;; (its time, its stop, what you're asked) take either, a RUN: a batch, or a
;; work with none.  One issue left of it as it starts is a work alone.
;;
;; ONE THAT FAILS
;; With several issues, a failure (exit status 1) returns none: which one is
;; wrong isn't known.  The command runs again on the first half, then on the
;; second, and halves again a half that fails.  One that fails alone is
;; returned, its step's only failure.  Any other end, or your stopping it, asks
;; you once about all those whose outcome isn't known.  A merge whose suite
;; fails is halved likewise.  A branch that can't be merged is known before the
;; suite runs: its issue alone leaves, returned or asked about, and the others
;; are merged without it; but one that may conflict only with another of them is
;; tried again after those (`agent-workspace--steps-together-over').

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--bd-issue "agent-workspace-issues")
(declare-function agent-workspace--coordinator-changed "agent-workspace-minimap-coordinator")
(declare-function agent-workspace--issue "agent-workspace-issues")
(declare-function agent-workspace--issues-redraw "agent-workspace-issues")
(declare-function agent-workspace--steps-at "agent-workspace-coordinator-steps")
(declare-function agent-workspace--steps-bd "agent-workspace-coordinator-steps")
(declare-function agent-workspace--steps-broke-ask "agent-workspace-coordinator-steps")
(declare-function agent-workspace--steps-call "agent-workspace-coordinator-steps")
(declare-function agent-workspace--steps-doer "agent-workspace-coordinator-steps")
(declare-function agent-workspace--steps-get "agent-workspace-coordinator-steps")
(declare-function agent-workspace--steps-line "agent-workspace-coordinator-steps")
(declare-function agent-workspace--steps-mine-p "agent-workspace-coordinator-steps")
(declare-function agent-workspace--steps-on "agent-workspace-coordinator-steps")
(declare-function agent-workspace--steps-on-p "agent-workspace-coordinator-steps")
(declare-function agent-workspace--steps-over "agent-workspace-coordinator-steps")
(declare-function agent-workspace--steps-ran "agent-workspace-coordinator-steps")
(declare-function agent-workspace--steps-same-p "agent-workspace-coordinator-steps")
(declare-function agent-workspace--steps-took "agent-workspace-coordinator-steps")
(declare-function agent-workspace-room-post "agent-workspace-room")

(defvar agent-workspace--steps-retry)

;; ====== WHAT RUNS ======

(defun agent-workspace--batch-run-of (work)
  "What runs for WORK's step: its batch, or WORK itself, alone."
  (or (plist-get work :batch) work))

(defun agent-workspace--batch-runs (project)
  "What the coordinator runs in PROJECT, the first begun first.
A batch once, whatever its issues."
  (seq-uniq (mapcar #'agent-workspace--batch-run-of (agent-workspace--steps-get project :works)) #'eq))

(defun agent-workspace--batch-on (run)
  "The works of RUN that aren't over, those being moved on among them."
  (seq-filter #'agent-workspace--steps-on-p (if (plist-member run :works) (plist-get run :works) (list run))))

(defun agent-workspace--batch-works (run)
  "The works of RUN whose outcome isn't known yet, in the queue's order."
  (seq-filter #'agent-workspace--steps-on-p
              (if (plist-member run :works) (apply #'append (plist-get run :halves)) (list run))))

(defun agent-workspace--batch-now (run)
  "The works that RUN's command is for, as it runs next."
  (if (plist-member run :works) (seq-filter #'agent-workspace--steps-on-p (car (plist-get run :halves)))
    (list run)))

(defun agent-workspace--batch-ids (works)
  "The ids of WORKS' issues."
  (mapcar (lambda (work) (plist-get work :id)) works))

(defun agent-workspace--batch-with (work)
  "The ids of the issues that WORK's step runs with, or nil: it's alone.
Those whose step hasn't begun yet left out."
  (when-let* ((batch (plist-get work :batch)))
    (agent-workspace--batch-ids (seq-filter (lambda (other) (plist-get other :since))
                                            (remq work (agent-workspace--batch-on batch))))))

(defun agent-workspace--batch-going (run)
  "RUN as `agent-workspace-steps-runs' gives it, or nil: it hasn't begun."
  (when-let* ((on (seq-filter (lambda (work) (plist-get work :since)) (agent-workspace--batch-on run))))
    (let* ((known (agent-workspace--batch-works run))
           ;; None of the halves left, its last issues are being moved on.
           (now (or (seq-intersection (agent-workspace--batch-now run) on #'eq) on))
           (failed (plist-get run :failed))
           (to-come (seq-keep (lambda (half) (seq-filter #'agent-workspace--steps-on-p half)) (cdr (plist-get run :halves))))
           (halves (seq-filter (lambda (half) (memq (car half) failed)) to-come)))
      (append (cl-loop for key in '(:job :since :does) append (list key (plist-get (car on) key)))
              (list :holds (plist-get run :holds)
                    :issues (agent-workspace--batch-ids on)
                    :now (agent-workspace--batch-ids now)
                    :failed (and (seq-intersection failed known #'eq) (length failed))
                    :halves (mapcar #'agent-workspace--batch-ids halves)
                    :again (agent-workspace--batch-ids (apply #'append (seq-difference to-come halves #'eq))))))))

(defun agent-workspace--batch-told (ids)
  "IDS in words: \"demo-1\", \"demo-1, demo-2 and demo-3\"."
  (if (not (cdr ids)) (or (car ids) "")
    (concat (string-join (butlast ids) ", ") " and " (car (last ids)))))

(defun agent-workspace--batch-titles (run)
  "RUN's issues, those whose outcome isn't known, by id and title, in words."
  (agent-workspace--batch-told (mapcar (lambda (work) (plist-get work :title)) (agent-workspace--batch-works run))))

(defun agent-workspace--batch-takes (takes)
  "What steps that take TAKES, (HOLDS . READS) each, do together: one such."
  (if (assq t takes) (list t)
    (let ((holds (seq-uniq (seq-mapcat #'car takes))))
      (cons holds (seq-difference (seq-uniq (seq-mapcat #'cdr takes)) holds)))))

(defun agent-workspace--batch-taken (batch works)
  "BATCH holds and reads what WORKS do."
  (pcase-let ((`(,holds . ,reads) (agent-workspace--batch-takes
                                   (mapcar (lambda (work) (cons (plist-get work :holds) (plist-get work :reads))) works))))
    (plist-put batch :holds holds)
    (plist-put batch :reads reads)))

;; ====== GATHERED ======

(defun agent-workspace--batch-make (project works)
  "WORKS of PROJECT, several, made a batch: each is claimed by itself first."
  (let ((batch (list :project project :works works :halves (list works) :gathering t)))
    (agent-workspace--batch-taken batch works)
    (dolist (work works) (plist-put work :batch batch))))

(defun agent-workspace--batch-gathered (batch)
  "BATCH's step begins, once each of its issues is ready for it or has left.
WORK's :ready says so.  One left: it's done alone, as if it had been so."
  (when-let* (((plist-get batch :gathering))
              (works (agent-workspace--batch-works batch))
              ((seq-every-p (lambda (work) (plist-get work :ready)) works)))
    (plist-put batch :gathering nil)
    (if (not (cdr works))
        (let ((work (car works)))
          (plist-put work :batch nil)
          (agent-workspace--steps-call work (agent-workspace--steps-doer (plist-get work :spec)) work))
      (agent-workspace--batch-taken batch works)
      (plist-put batch :halves (list works))
      (dolist (key '(:job :since :does :spec :loads))
        (plist-put batch key (plist-get (car works) key)))
      (agent-workspace--issues-redraw (plist-get batch :project))
      (agent-workspace--steps-call batch (agent-workspace--steps-doer (plist-get batch :spec)) batch))))

;; ====== RUN AFTER RUN ======

(defun agent-workspace--batch-split (batch command works how)
  "BATCH's COMMAND, or its suite, failed for WORKS, several: none is returned.
HOW: in words.  It runs again on each half of them, before what was still to
come."
  (pcase-let* (((map :project :job :halves) batch)
               (half (/ (1+ (length works)) 2))
               (first (take half works))
               (second (nthcdr half works)))
    (plist-put batch :halves (cl-list* first second (cdr halves)))
    ;; A half that fails in its turn is of the same failure.
    (unless (memq (car works) (plist-get batch :failed))
      (plist-put batch :failed works))
    (agent-workspace--coordinator-changed project)
    ;; In the room alone: in the log their step goes on, and hasn't failed.
    (agent-workspace-room-post
     project :kind 'issue :agent agent-workspace-coordinator-name :issue-id (plist-get (car works) :id)
     :text (format "%s failed together at %s: %s%s: %s. It runs again for %s, then for %s"
                   (agent-workspace--batch-told (agent-workspace--batch-ids works)) job
                   (agent-workspace--steps-line command) (agent-workspace--steps-on batch) how
                   (agent-workspace--batch-told (agent-workspace--batch-ids first))
                   (agent-workspace--batch-told (agent-workspace--batch-ids second))))))

(defun agent-workspace--batch-ended (run)
  "The outcome of those that RUN's command was for is known: the next half.
Nothing for a work alone."
  (when (plist-member run :works)
    (plist-put run :halves (cdr (plist-get run :halves)))
    (agent-workspace--coordinator-changed (plist-get run :project))))

(defun agent-workspace--batch-next (run what go)
  "RUN's step done again, for the next half of its batch, if there's one.
GO, a function, does it; WHAT it is, in words.  Stopped meanwhile: you're
asked about all those left.  An issue moved by hand while the others ran has
left by then."
  (when (plist-member run :works)
    (plist-put run :halves (seq-filter (lambda (half) (seq-some #'agent-workspace--steps-on-p half)) (plist-get run :halves)))
    (when (plist-get run :halves)
      ;; Between two runs too, S stops it.
      (plist-put run :stop #'always)
      (agent-workspace--batch-look
       run (agent-workspace--batch-now run)
       (lambda ()
         (agent-workspace--steps-ran run)
         (cond ((plist-get run :stopped)
                (agent-workspace--steps-broke-ask
                 run (format "%s was stopped after %s, before it ran again" what (agent-workspace--steps-took run))))
               ((agent-workspace--batch-now run) (funcall go))
               (t (agent-workspace--batch-next run what go))))))))

(defun agent-workspace--batch-look (run works then)
  "WORKS of RUN read again, one by one: those moved by hand leave.  Then THEN."
  (if (not works) (agent-workspace--steps-call run then)
    (let ((work (car works)))
      (agent-workspace--steps-bd
       work (list "show" (plist-get work :id) "--json")
       (lambda (result)
         (let* ((alist (agent-workspace--bd-issue result))
                (issue (and alist (agent-workspace--issue alist))))
           (cond ((not issue) (agent-workspace--steps-over work agent-workspace--steps-retry))
                 ((not (and (agent-workspace--steps-mine-p issue)
                            ;; Another flow may have a step of that name.
                            (agent-workspace--steps-same-p (agent-workspace--steps-at (plist-get work :project) issue)
                                                           (plist-get work :at))))
                  (agent-workspace--steps-over work)))
           (agent-workspace--batch-look run (cdr works) then)))))))

;; ====== WHAT ITS COMMAND IS TOLD ======

(defun agent-workspace--batch-environment (works)
  "What says, in a command's environment, that it's for WORKS' issues.
AGENT_WORKSPACE_BATCH: a line for each, its id, a space and its branch.  For
one alone its own variables too.  For several those are unset, even if
Emacs's environment has them: a script that doesn't know of batches would
take one issue for all."
  (cons (concat "AGENT_WORKSPACE_BATCH="
                (mapconcat (lambda (work) (concat (plist-get work :id) " " (plist-get work :branch))) works "\n"))
        ;; A name with no "=" unsets it (`process-environment').
        (if (cdr works) (list "AGENT_WORKSPACE_ISSUE" "AGENT_WORKSPACE_BRANCH")
          (list (concat "AGENT_WORKSPACE_ISSUE=" (plist-get (car works) :id))
                (concat "AGENT_WORKSPACE_BRANCH=" (plist-get (car works) :branch))))))

(provide 'agent-workspace-coordinator-batches)

;;; agent-workspace-coordinator-batches.el ends here
