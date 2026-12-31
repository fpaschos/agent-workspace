;;; agent-workspace-flow-pane-coordinator.el --- What the coordinator does, in the flow's pane  -*- lexical-binding: t; -*-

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

;; What the coordinator does now and waits for, and what it did, as two
;; parts of the flow's pane (flow-pane.el), which draws them: "Coordinator
;; now", a row for each thing that has something to say, or one line; "What
;; the coordinator did", a line, the last things under it until it's folded.
;; It only shows: how issues move is the coordinator's (coordinator.el,
;; coordinator-dispatch.el, coordinator-steps.el, coordinator-unfinished.el).
;;
;; NOW, FROM ITS OWN FUNCTIONS
;; Each says what it has: the steps it does (`agent-workspace-steps-going') and
;; the issues that wait for one (`agent-workspace-steps-waiting'), its
;; questions (`agent-workspace-questions'), the ready issues it gives to
;; nobody, and why (`agent-workspace-coordinator-waiting'), the agents it
;; reminded (`agent-workspace-unfinished-reminded') and those it tries again
;; (`agent-workspace-dispatch-retries').  Nothing is worked out again here, so
;; the pane can't disagree with it.  Several issues that wait for the same
;; reason are one row.  All of it is in memory: no bd, no git.
;;
;; WHAT IT DID, FROM THE LOG
;; The move, step and coordinator lines of the crew's log (log.el), kept
;; after Emacs restarts.  A step it did and the move that followed are two
;; lines there, one row here.
;;
;; In a pane too narrow for their columns, a row's issue and agent start its
;; last one; narrower still, all of the row is one.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-log)
(require 'agent-workspace-pulse)
(require 'agent-workspace-flow-pane-scaling)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--flow-pane-id "agent-workspace-flow-pane")
(declare-function agent-workspace--flow-pane-spot "agent-workspace-flow-pane")
(declare-function agent-workspace--queue-unknown "agent-workspace-coordinator-queue")
(declare-function agent-workspace-coordinator-waiting "agent-workspace-coordinator")
(declare-function agent-workspace-dispatch-retries "agent-workspace-coordinator-dispatch")
(declare-function agent-workspace-paused-p "agent-workspace-pause")
(declare-function agent-workspace-questions "agent-workspace-coordinator-questions")
(declare-function agent-workspace--steps-limit "agent-workspace-coordinator-steps")
(declare-function agent-workspace-steps-going "agent-workspace-coordinator-steps")
(declare-function agent-workspace-steps-waiting "agent-workspace-coordinator-steps")
(declare-function agent-workspace-unfinished-reminded "agent-workspace-coordinator-unfinished")

;; ====== VARIABLES ======

(defconst agent-workspace--flow-coordinator-most 20
  "The things the coordinator did that the flow's pane lists, at most.")

(defconst agent-workspace--flow-coordinator-ids 8
  "The ids of issues that wait for one reason that a row names, at most.")

(defconst agent-workspace--flow-coordinator-why 28
  "The columns the last column of its tables has at least.
Less, and a row's issue, its step and its agent start that column; still
less, everything of the row does.")

(defconst agent-workspace--flow-coordinator-did
  '((moved "moved") (gave "gave") (merged "merged") (ran "ran") (did "did") (reminded "reminded")
    (returned "returned" warning) (asked "asked" warning) (failed "failed" error))
  "What the coordinator did, as the flow's pane says it: (WHAT WORDS FACE) each.")

;; ====== NOW ======

(defun agent-workspace--flow-coordinator-grouped (key things)
  "THINGS by what KEY, a function, says of each: ((KEY . THINGS)...).
In the order of the first of each, as `seq-group-by' doesn't say it has."
  (let ((keys (mapcar key things)))
    (mapcar (lambda (one) (cons one (cl-loop for thing in things for its in keys when (equal its one) collect thing)))
            (seq-uniq keys))))

(defun agent-workspace--flow-coordinator-named (ids prefix)
  "IDS, several issues', in words: \"a1b, c2d and 3 more\".
PREFIX left out.  `agent-workspace--flow-coordinator-ids' of them at most."
  (let ((more (- (length ids) agent-workspace--flow-coordinator-ids)))
    (concat (mapconcat (lambda (id) (agent-workspace--flow-pane-id id prefix))
                       (seq-take ids agent-workspace--flow-coordinator-ids) ", ")
            (if (> more 0) (format " and %d more" more) ""))))

(defun agent-workspace--flow-coordinator-waits (project prefix)
  "The rows of PROJECT's ready issues that go to nobody: a plist each.
One for those that wait for the same reason, where the first of them is.
See `agent-workspace--flow-coordinator-rows'; PREFIX, left out of the ids."
  (mapcar
   (pcase-lambda (`(,why . ,waits))
     (let ((ids (mapcar (lambda (wait) (plist-get (plist-get wait :issue) :id)) waits))
           (name (plist-get (plist-get (car waits) :issue) :assignee)))
       (list :what "waits" :issues ids :agent (and (not (member name '(nil ""))) name)
             :why (concat why (if (cdr ids)
                                  (concat ": " (agent-workspace--flow-coordinator-named ids prefix))
                                "")))))
   (agent-workspace--flow-coordinator-grouped
    (lambda (wait) (plist-get wait :why))
    (agent-workspace-coordinator-waiting project))))

(defun agent-workspace--flow-coordinator-limit (project)
  "That as many steps run in PROJECT as may at once, how many, and what says so.
\"... (steps_at_once in .agent-workspace/crew.json: 4)\"."
  (pcase-let ((`(,most . ,file) (agent-workspace--steps-limit project)))
    (format "as many steps run as may at once (%s: %d)"
            (if file (concat "steps_at_once in " file) "agent-workspace-steps-at-once") most)))

(defun agent-workspace--flow-coordinator-next (project wait prefix)
  "Where WAIT, of PROJECT's `agent-workspace-steps-waiting', waits, for what.
\"at merge: after a1b, for its repository\", PREFIX left out of the ids."
  (pcase-let (((map :job :after :alone) wait))
    (format "at %s: %s" job
            (pcase after
              ('nil "it starts in a moment")
              ('limit (agent-workspace--flow-coordinator-limit project))
              (_ (format "after %s, %s" (agent-workspace--flow-coordinator-named after prefix)
                         (if alone "as it runs alone" "for its repository")))))))

(defun agent-workspace--flow-coordinator-rows (project now prefix)
  "What PROJECT's coordinator does and waits for at NOW: a plist each.
:what, in a word or two, and its :face, or nil; :issues, the ids of those
it's about; :agent, an agent's name, or nil; :why, in words; :question, its
id, for one it asks you.  PREFIX, left out of the ids in :why."
  (let ((clock (lambda (time) (agent-workspace--flow-scaling-time time now))))
    (append
     (mapcar (lambda (step)
               (list :what (if (eq (plist-get step :does) 'merge) "merging" "running")
                     :issues (list (plist-get step :id))
                     :why (concat (format "at %s, for %s" (plist-get step :job)
                                          (agent-workspace--pulse-duration (max 0 (- now (plist-get step :since)))))
                                  (if-let* ((with (plist-get step :with)))
                                      (concat ", with " (agent-workspace--flow-coordinator-named with prefix))
                                    ""))))
             (agent-workspace-steps-going project))
     (mapcar (lambda (question)
               (list :what "asks you" :face 'warning :question (plist-get question :id)
                     :issues (plist-get question :issues)
                     :agent (plist-get question :agent)
                     ;; Its text may be several paragraphs, a script's output in one.
                     :why (string-join (split-string (plist-get question :text)) " ")))
             (agent-workspace-questions project))
     (mapcar (pcase-lambda (`(,why . ,waits))
               (let ((ids (mapcar (lambda (wait) (plist-get (plist-get wait :issue) :id)) waits)))
                 (list :what "next" :issues ids
                       :why (concat why (if (cdr ids) (concat ": " (agent-workspace--flow-coordinator-named ids prefix)) "")))))
             (agent-workspace--flow-coordinator-grouped
              (lambda (wait) (agent-workspace--flow-coordinator-next project wait prefix))
              (agent-workspace-steps-waiting project)))
     (agent-workspace--flow-coordinator-waits project prefix)
     (mapcar (lambda (reminded)
               (list :what "reminded" :issues (list (plist-get reminded :issue)) :agent (plist-get reminded :agent)
                     :why (format "at %s: its turn ended with no outcome reported"
                                  (funcall clock (plist-get reminded :at)))))
             (agent-workspace-unfinished-reminded project))
     (mapcar (lambda (retry)
               (list :what "tries again" :issues (and (plist-get retry :issue) (list (plist-get retry :issue)))
                     :agent (plist-get retry :agent)
                     :why (concat "at " (funcall clock (plist-get retry :at))
                                  (if (plist-get retry :why) (concat ", after: " (plist-get retry :why)) ""))))
             (agent-workspace-dispatch-retries project)))))

(defun agent-workspace--flow-coordinator-quiet (project rows prefix)
  "Why PROJECT's coordinator has no row to show, in words, or nil: it has ROWS.
PREFIX, left out of an id."
  (cond
   ((agent-workspace-paused-p project)
    (concat "the crew is paused, it gives, merges and runs nothing until Resume (go)"
            ;; What it had begun isn't stopped.
            (if-let* ((going (agent-workspace-steps-going project)))
                (format ", but %s %s on"
                        (mapconcat (lambda (step)
                                     (format "%s's %s" (agent-workspace--flow-pane-id (plist-get step :id) prefix)
                                             (plist-get step :job)))
                                   going " and ")
                        (if (cdr going) "go" "goes"))
              "")
            "."))
   (rows nil)
   ((agent-workspace--queue-unknown project)
    (format "it waits for the issues: %s." (agent-workspace--queue-unknown project)))
   (t "it has nothing to do, and waits for nothing.")))

;; ====== ITS ROWS ======

(defun agent-workspace--flow-coordinator-agent (name agents key)
  "NAME, an agent's or nil, as a cell: RET or a click there opens its pane.
AGENTS: the crew.  You, or the coordinator itself: no agent's.  KEY tells it
from another cell about the same agent."
  (cond ((member name (list nil "" agent-workspace-coordinator-name)) (propertize "–" 'face 'shadow))
        ((equal name "you") "you")
        (t (agent-workspace--flow-pane-spot
            (agent-workspace--flow-scaling-agent name agents) (list 'agent name key)
            (format "RET or a click: %s's pane" name)))))

(defun agent-workspace--flow-coordinator-row (row agents key prefix)
  "The cells of ROW's: what's between its first words and its reason.
A list: its issue, or how many, its step, its agent, one of AGENTS.  Each
acts on it: the question it is, the issue (the first), or the agent.  KEY,
PREFIX: as `agent-workspace--flow-coordinator-agent' and
`agent-workspace--flow-pane-id' take them.  Return (ACT . CELLS), ACT the
function that makes a cell of the row's act so."
  (pcase-let* (((map :issues :agent :question :step) row)
               (act (cond (question
                           (lambda (cell)
                             (agent-workspace--flow-pane-spot cell (list 'question question)
                                                              "RET goes to it in the Activity panel: answer it there")))
                          (issues
                           (lambda (cell)
                             (agent-workspace--flow-pane-spot cell (list 'issue (car issues))
                                                              (format "RET reads %s" (car issues)))))
                          ((and agent (not (equal agent "you")))
                           (lambda (cell)
                             (agent-workspace--flow-pane-spot cell (list 'agent agent key)
                                                              (format "RET or a click: %s's pane" agent))))
                          (t #'identity))))
    (cons act
          (list (funcall act (cond ((cdr issues) (format "%d issues" (length issues)))
                                   (issues (agent-workspace--flow-pane-id (car issues) prefix))
                                   (t (propertize "–" 'face 'shadow))))
                (funcall act (or step (propertize "–" 'face 'shadow)))
                (agent-workspace--flow-coordinator-agent agent agents key)))))

(defun agent-workspace--flow-coordinator-table (id columns rows width)
  "The table ID of COLUMNS and ROWS, in a pane of WIDTH columns.
ROWS: a list of cells each, the first ones (when, what) a word or two, the
last its reason, a sentence.  Too narrow for the ones between beside it,
these start it: \"a1b · ada · no builder is free\"; for the first ones too,
they do: \"waits · a1b · ada · no builder is free\"."
  (let* ((least (make-string agent-workspace--flow-coordinator-why ?x))
         (join (lambda (cells kept)
                 (append (take kept cells)
                         (list (string-join (seq-remove (lambda (cell) (member (substring-no-properties cell) '("–" "")))
                                                        (nthcdr kept cells))
                                            " · ")))))
         (fits (lambda (kept)
                 (agent-workspace--flow-scaling-fits-p
                  (append (take kept columns) '("Why"))
                  (mapcar (lambda (cells) (append (take kept cells) (list least))) rows)
                  width)))
         (all (1- (length columns)))
         (kept (seq-find fits (list all (if (equal (car columns) "When") 2 1)) 0))
         (last (if (zerop kept) "What" "Why")))
    (list :type "table" :id id :fill last
          :columns (append (take kept columns) (list last))
          :rows (if (= kept all) rows
                  (mapcar (lambda (cells) (funcall join cells kept)) rows)))))

(defun agent-workspace--flow-coordinator-now (project agents now prefix width)
  "What PROJECT's coordinator does and waits for at NOW, a component.
AGENTS: its crew.  A box, its table; with nothing to say, or the crew
paused, a muted line.  PREFIX, left out of the ids; WIDTH, the pane's."
  (let* ((rows (agent-workspace--flow-coordinator-rows project now prefix))
         (quiet (agent-workspace--flow-coordinator-quiet project rows prefix)))
    (if quiet
        (list :type "text" :id "coordinator-now" :face "muted" :text (concat "Coordinator now: " quiet))
      (agent-workspace--pulse-box
       "coordinator-now-box" "Coordinator now"
       (agent-workspace--flow-coordinator-table
        "coordinator-now" '("What" "Issue" "Agent" "Why")
        (mapcar (lambda (row)
                  (pcase-let ((`(,act ,issue ,_ ,agent)
                               (agent-workspace--flow-coordinator-row
                                row agents (list 'coordinator (plist-get row :what) (car (plist-get row :issues))) prefix))
                              (face (plist-get row :face)))
                    (list (funcall act (propertize (plist-get row :what) 'face face)) issue agent
                          (funcall act (propertize (plist-get row :why) 'face face)))))
                rows)
        width)))))

;; ====== WHAT IT DID ======

(defun agent-workspace--flow-coordinator-state (entry)
  "The state of ENTRY, a step's line of the log, a symbol.
As it's written, it's a string; read from its file, a symbol already."
  (let ((state (plist-get entry :state)))
    (if (stringp state) (intern state) state)))

(defun agent-workspace--flow-coordinator-line-of (entry)
  "ENTRY, a line of the log, as a row of what the coordinator did, or nil.
:time; :what, of the variable `agent-workspace--flow-coordinator-did';
:issues, its id in a list; :step, \"build → review\"; :agent; :why.  nil:
not one, or a step that began, whose end says it."
  (pcase-let (((map :time :kind :action :does :issue :agent :from :to :step :why) entry))
    (when-let* ((what (pcase kind
                        ('move (if (or (memq does '(back hand-back))
                                       ;; A line from before it said what it does.
                                       (equal (plist-get entry :outcome) agent-workspace-coordinator-hand-back))
                                   'returned 'moved))
                        ('coordinator action)
                        ('step (pcase (agent-workspace--flow-coordinator-state entry)
                                 ('done (pcase does ('merge 'merged) ('run 'ran) (_ 'did)))
                                 ('left 'moved)
                                 ((and state (or 'failed 'asked)) state))))))
      (list :time time :what what :issues (and issue (list issue)) :agent agent
            :step (cond ((not (eq kind 'move)) step)
                        ((and from (equal from to)) from)
                        (t (concat (or from "–") " → " (or to "closed"))))
            ;; Notes, a script's output: their first line.
            :why (car (split-string (or why "") "\n"))))))

(defun agent-workspace--flow-coordinator-ended (row entry)
  "ROW, the move of an issue on from a step the coordinator did, with ENTRY.
ENTRY, that step's end in the log: what it did, and why it failed."
  (let ((step (agent-workspace--flow-coordinator-line-of entry)))
    (if (eq (agent-workspace--flow-coordinator-state entry) 'done)
        (plist-put row :what (plist-get step :what))
      (unless (eq (plist-get row :what) 'returned)
        (plist-put row :what 'failed))
      (plist-put row :why (plist-get step :why)))))

(defun agent-workspace--flow-coordinator-read (project)
  "The last things the coordinator did in PROJECT, newest first, from its log.
A plist each (`agent-workspace--flow-coordinator-line-of'),
`agent-workspace--flow-coordinator-most' at most, each :agent by the name it
goes by now.  A step's end is one with the move that followed it."
  (let ((names (make-hash-table :test #'equal))
        ;; The moves whose step's end is still to come: (ISSUE STEP) to a row.
        (moves (make-hash-table :test #'equal))
        (found nil)
        (count 0))
    (cl-loop
     for entry in (agent-workspace-log-entries project)
     for kind = (plist-get entry :kind)
     for name = (plist-get entry :agent)
     do (pcase kind
          ;; Newest first: it holds for the older ones alone.
          ('renamed (puthash (plist-get entry :from) (gethash name names name) names))
          ((or 'move 'step 'coordinator)
           (let* ((key (list (plist-get entry :issue) (or (plist-get entry :step) (plist-get entry :from))))
                  (move (and (eq kind 'step) (gethash key moves))))
             (when move (remhash key moves))
             (if (and move (memq (agent-workspace--flow-coordinator-state entry) '(done failed)))
                 (agent-workspace--flow-coordinator-ended move entry)
               (when-let* ((row (agent-workspace--flow-coordinator-line-of entry)))
                 (when (= count agent-workspace--flow-coordinator-most) (cl-return))
                 (cl-incf count)
                 (plist-put row :agent (and name (gethash name names name)))
                 (when (and (eq kind 'move) (equal name agent-workspace-coordinator-name))
                   (puthash key row moves))
                 (push row found)))))))
    (nreverse found)))

(defun agent-workspace--flow-coordinator-did-line (open)
  "The line of what the coordinator did: \"▾ What the coordinator did\".
OPEN, it's listed under it."
  (agent-workspace--flow-scaling-line
   "What the coordinator did" 'coordinator open
   (format "RET lists the last %d things it did" agent-workspace--flow-coordinator-most)))

(defun agent-workspace--flow-coordinator-did (rows reading agents now prefix width)
  "ROWS, the last things the coordinator did, at NOW, a component.
ROWS as `agent-workspace--flow-coordinator-read' has them.  READING, the
crew's log is still being read.  AGENTS: the crew; PREFIX, left out of the
ids; WIDTH, the pane's.  None: a muted line."
  (if (not rows)
      (list :type "text" :id "coordinator-did" :face "muted"
            :text (if reading "…" "Nothing yet: each issue it moves, gives, merges or asks about shows here."))
    (agent-workspace--pulse-box
     "coordinator-did-box" (format "The last %d%s" (length rows) (if reading " · reading the log…" ""))
     (agent-workspace--flow-coordinator-table
      "coordinator-did" '("When" "What" "Issue" "Step" "Agent" "Why")
      (mapcar (lambda (row)
                (pcase-let ((`(,act . ,cells)
                             (agent-workspace--flow-coordinator-row
                              row agents (list 'coordinator (plist-get row :time) (plist-get row :what)
                                               (car (plist-get row :issues)))
                              prefix))
                            (`(,words ,face) (or (cdr (assq (plist-get row :what) agent-workspace--flow-coordinator-did))
                                                 (list (format "%s" (plist-get row :what))))))
                  (append (list (funcall act (propertize (agent-workspace--flow-scaling-time (plist-get row :time) now)
                                                         'face 'shadow))
                                (funcall act (propertize words 'face face)))
                          cells
                          (list (funcall act (plist-get row :why))))))
              rows)
      width))))

(provide 'agent-workspace-flow-pane-coordinator)

;;; agent-workspace-flow-pane-coordinator.el ends here
