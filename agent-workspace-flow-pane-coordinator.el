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

;; What the coordinator asks you, what it does now and waits for, and what it
;; did, as three parts of the flow's pane (flow-pane.el), which draws them:
;; its questions, first in the pane, a box while there's one, each answered
;; there; "Coordinator", a block for each repository with something running or
;; waiting, or one line; "What the coordinator did", a line, the last things
;; under it until it's folded.  Its questions aside, it only shows: how issues
;; move is the coordinator's (coordinator.el, coordinator-dispatch.el,
;; coordinator-steps.el, coordinator-unfinished.el).
;;
;; NOW, FROM ITS OWN FUNCTIONS
;; Each says what it has: what it runs (`agent-workspace-steps-runs'), a batch
;; once, and the issues that wait for a step (`agent-workspace-steps-waiting'),
;; its questions (`agent-workspace-questions'), the ready issues it gives to
;; nobody, and why (`agent-workspace-coordinator-waiting'), the agents it
;; reminded (`agent-workspace-unfinished-reminded') and those it tries again
;; (`agent-workspace-dispatch-retries').  Nothing is worked out again here, so
;; the pane can't disagree with it.  All of it is in memory: no bd, no git.
;;
;; A REPOSITORY'S BLOCK
;; What runs there; after a batch failed, that it was split and the halves
;; still to run; then its queue, in order.  Which issues of the queue will go
;; together isn't said: that's settled as their step starts, and more may have
;; joined by then.  An issue that waits for another of the same block says
;; nothing more, its place says it; one that waits for something else says
;; what.  A step that holds several repositories is in each one's block, one
;; that holds none, or all, in a block of its own
;; (`agent-workspace--flow-coordinator-places', the minimap's hover text's
;; too).  What is of no repository is under the blocks.
;;
;; WHAT IT DID, FROM THE LOG
;; The move, step and coordinator lines of the crew's log (log.el), kept
;; after Emacs restarts.  A step it did and the move that followed are two
;; lines there, one row here.
;;
;; In a pane too narrow for their columns, a block's repository is on a line
;; of its own, what's in it under it; a row of what it did has its issue and
;; agent start its last column, and narrower still, all of it is one.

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
(declare-function agent-workspace--flow-repositories "agent-workspace-flows")
(declare-function agent-workspace--flow-true-folder "agent-workspace-flows")
(declare-function agent-workspace--steps-limit "agent-workspace-coordinator-steps")
(declare-function agent-workspace--steps-p "agent-workspace-coordinator-steps")
(declare-function agent-workspace-steps-going "agent-workspace-coordinator-steps")
(declare-function agent-workspace-steps-runs "agent-workspace-coordinator-steps")
(declare-function agent-workspace-steps-waiting "agent-workspace-coordinator-steps")
(declare-function agent-workspace-unfinished-reminded "agent-workspace-coordinator-unfinished")

;; Agent UI's.
(declare-function agent-ui-button-row "agent-ui-core")
(declare-function agent-ui-wrap "agent-ui-core")
(defvar agent-workspace--steps-no-batch)

;; ====== VARIABLES ======

(defconst agent-workspace--flow-coordinator-most 20
  "The things the coordinator did that the flow's pane lists, at most.")

(defconst agent-workspace--flow-coordinator-ids 8
  "The ids of issues that wait that a line names, at most.")

(defconst agent-workspace--flow-coordinator-room 24
  "The columns that what's in a repository's block has at least, beside its name.
Less, and it's under it.")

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

(defun agent-workspace--flow-coordinator-limit (project)
  "That as many steps run in PROJECT as may at once, how many, and what says so.
\"... (steps_at_once in .agent-workspace/crew.json: 4)\"."
  (pcase-let ((`(,most . ,file) (agent-workspace--steps-limit project)))
    (format "as many steps run as may at once (%s: %d)"
            (if file (concat "steps_at_once in " file) "agent-workspace-steps-at-once") most)))

(defun agent-workspace--flow-coordinator-rows (project now)
  "What PROJECT's coordinator says at NOW of no repository: a plist each.
:what, waits, reminded or retried; :issues, the ids of those it's about,
those that wait for the same reason together; :agent, an agent's name, or
nil; :why, in words."
  (let ((clock (lambda (time) (agent-workspace--flow-scaling-time time now))))
    (append
     (mapcar (pcase-lambda (`(,why . ,waits))
               (let ((name (plist-get (plist-get (car waits) :issue) :assignee)))
                 (list :what 'waits :issues (mapcar (lambda (wait) (plist-get (plist-get wait :issue) :id)) waits)
                       :agent (and (not (member name '(nil ""))) name) :why why)))
             (agent-workspace--flow-coordinator-grouped
              (lambda (wait) (plist-get wait :why))
              (agent-workspace-coordinator-waiting project)))
     (mapcar (lambda (reminded)
               (list :what 'reminded :issues (list (plist-get reminded :issue)) :agent (plist-get reminded :agent)
                     :why (format "at %s: its turn ended with no outcome reported"
                                  (funcall clock (plist-get reminded :at)))))
             (agent-workspace-unfinished-reminded project))
     (mapcar (lambda (retry)
               (list :what 'retried :issues (and (plist-get retry :issue) (list (plist-get retry :issue)))
                     :agent (plist-get retry :agent)
                     :why (concat "at " (funcall clock (plist-get retry :at))
                                  (if (plist-get retry :why) (concat ", after: " (plist-get retry :why)) ""))))
             (agent-workspace-dispatch-retries project)))))

(defun agent-workspace--flow-coordinator-quiet (project something prefix)
  "Why PROJECT's coordinator has nothing to show, in words, or nil.
SOMETHING, non-nil if it has.  PREFIX, left out of an id."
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
   (something nil)
   ((agent-workspace--queue-unknown project)
    (format "it waits for the issues: %s." (agent-workspace--queue-unknown project)))
   ((agent-workspace-questions project) "it waits for your answer.")
   (t "it has nothing to do, and waits for nothing.")))

;; ====== BY REPOSITORY ======

(defun agent-workspace--flow-coordinator-places (steps waits)
  "STEPS that run and WAITS, those to come, by what they hold.
\((PLACE STEPS WAITS)...), each with the :holds that
`agent-workspace-steps-going' has.  PLACE: a repository's folder; t, for
those that hold every one; for one that holds none, itself, or `waits' for
those of WAITS.  One that holds several is in each one's.  In the order of
STEPS, then of WAITS."
  (let ((places nil))
    (cl-flet ((add (thing at none)
                (let ((holds (plist-get thing :holds)))
                  (dolist (place (cond ((eq holds t) '(t)) (holds) (t (list none))))
                    (let ((its (or (assoc place places)
                                   (car (setq places (cons (list place nil nil) places))))))
                      (push thing (nth at its)))))))
      (dolist (step steps) (add step 1 step))
      (dolist (wait waits) (add wait 2 'waits)))
    (mapcar (pcase-lambda (`(,place ,steps ,waits)) (list place (reverse steps) (reverse waits)))
            (nreverse places))))

(defun agent-workspace--flow-coordinator-place-name (place)
  "PLACE, one of `agent-workspace--flow-coordinator-places', in words.
nil: one of a step that holds no repository."
  (cond ((eq place t) "every repository")
        ((stringp place) (file-name-nondirectory (directory-file-name place)))))

(defun agent-workspace--flow-coordinator-idle (project places)
  "The names of PROJECT's repositories that none of PLACES is of.
Its own, then those its roles list; none while a step holds them all."
  (unless (cadr (assq t places))
    (cl-loop for dir in (cons (agent-workspace--flow-true-folder project)
                              (seq-mapcat #'cdr (agent-workspace--flow-repositories project)))
             unless (assoc dir places) collect (agent-workspace--flow-coordinator-place-name dir))))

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
acts on it: the issue (the first), or the agent.  KEY, PREFIX: as
`agent-workspace--flow-coordinator-agent' and `agent-workspace--flow-pane-id'
take them.  Return (ACT . CELLS), ACT the function that makes a cell of the
row's act so."
  (pcase-let* (((map :issues :agent :step) row)
               (act (cond (issues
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
these start it: \"a1b · ada · its tests fail\"; for the first ones too, they
do: \"10:52 · returned · a1b · ada · its tests fail\"."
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
         (kept (seq-find fits (list all 2) 0))
         (last (if (zerop kept) "What" "Why")))
    (list :type "table" :id id :fill last
          :columns (append (take kept columns) (list last))
          :rows (if (= kept all) rows
                  (mapcar (lambda (cells) (funcall join cells kept)) rows)))))

;; ====== NOW, DRAWN ======

(defun agent-workspace--flow-coordinator-issue (id prefix key)
  "Issue ID, PREFIX left out, as RET and a click there read it.
KEY tells it from the same issue elsewhere in the part."
  (agent-workspace--flow-pane-spot (propertize (agent-workspace--flow-pane-id id prefix) 'face 'font-lock-keyword-face)
                                   (list 'issue id key) (format "RET reads %s" id)))

(defun agent-workspace--flow-coordinator-issues (ids prefix key separator)
  "Issues IDS, SEPARATOR between two, each as the function above makes it.
`agent-workspace--flow-coordinator-ids' at most, then how many more.
PREFIX, KEY: its."
  (let ((more (- (length ids) agent-workspace--flow-coordinator-ids)))
    (concat (mapconcat (lambda (id) (agent-workspace--flow-coordinator-issue id prefix key))
                       (seq-take ids agent-workspace--flow-coordinator-ids) separator)
            (if (> more 0) (propertize (format " and %d more" more) 'face 'shadow) ""))))

(defun agent-workspace--flow-coordinator-also (holds place)
  "The repositories of HOLDS but PLACE, in words, muted: \"also in ui, lib\".
nil if there's no other."
  (when-let* (((listp holds))
              (others (remove place holds)))
    (propertize (concat "also in " (mapconcat #'agent-workspace--flow-coordinator-place-name others ", ")) 'face 'shadow)))

(defun agent-workspace--flow-coordinator-run (run place now prefix)
  "The lines of RUN, one of `agent-workspace-steps-runs', in PLACE's block.
\(STEP TIME REST) each: \"▶ publish\", \"batch of 3 · 4m\" and its issues; STEP
nil, REST alone: that its batch failed, and what's still to run.  At NOW;
PREFIX, left out of the ids."
  (pcase-let* (((map :job :since :holds (:now these) :failed :halves :again) run)
               (time (agent-workspace--pulse-duration (max 0 (- now since))))
               (ids (lambda (ids) (agent-workspace--flow-coordinator-issues ids prefix place "  ")))
               (muted (lambda (text) (propertize text 'face 'shadow))))
    (delq nil
          (list
           (list (propertize (concat "▶ " job) 'face 'success)
                 (concat (if (cdr these) (format "batch of %d" (length these)) "")
                         (funcall muted (concat (if (cdr these) " · " "") time)))
                 (string-join (delq nil (list (funcall ids these) (agent-workspace--flow-coordinator-also holds place))) "  "))
           (and failed
                (list nil nil (propertize (format "✗ batch of %d failed, so it was split." failed) 'face 'error)))
           (and failed
                (list nil nil
                      (pcase halves
                        ('nil (funcall muted "The last of it runs now."))
                        (`(,half) (concat (funcall muted "The other half goes next: ") (funcall ids half)))
                        (_ (concat (funcall muted "Still to run: ") (mapconcat ids halves (funcall muted ", then ")))))))
           (and again
                (list nil nil (concat (funcall muted "Tried again after the others: ") (funcall ids again))))))))

(defun agent-workspace--flow-coordinator-wait (wait place here prefix)
  "WAIT, one of `agent-workspace-steps-waiting', in PLACE's block's queue.
\"x2p1 alone (no-batch), after a1b\": its issue, that it's labelled no-batch,
its other repositories, and what it waits for that isn't in the block, HERE
the ids of the issues that are.  PREFIX, left out of the ids."
  (pcase-let* (((map :issue :after :holds) wait)
               (elsewhere (and (listp after) (seq-difference after here))))
    (string-join
     (cons (agent-workspace--flow-coordinator-issue (plist-get issue :id) prefix place)
           (when-let* ((notes (delq nil
                                    (list (and (member agent-workspace--steps-no-batch (plist-get issue :labels))
                                               (format "alone (%s)" agent-workspace--steps-no-batch))
                                          (agent-workspace--flow-coordinator-also holds place)
                                          (cond ((not after) "starts in a moment")
                                                ((eq after 'limit) "waits for the limit")
                                                (elsewhere (concat "after " (agent-workspace--flow-coordinator-named
                                                                             elsewhere prefix))))))))
             (list (propertize (string-join notes ", ") 'face 'shadow))))
     " ")))

(defun agent-workspace--flow-coordinator-block (block now prefix)
  "BLOCK, one of `agent-workspace--flow-coordinator-places', as (NAME . LINES).
LINES as `agent-workspace--flow-coordinator-run' has them: what runs, then
its queue in order, a line for those one after another at one step, the
step named unless it's the one that runs.  At NOW; PREFIX, left out of the
ids."
  (pcase-let* ((`(,place ,runs ,waits) block)
               (jobs (seq-uniq (mapcar (lambda (run) (plist-get run :job)) runs)))
               (here (append (seq-mapcat (lambda (run) (plist-get run :issues)) runs)
                             (mapcar (lambda (wait) (plist-get (plist-get wait :issue) :id)) waits)))
               (shown (seq-take waits agent-workspace--flow-coordinator-ids))
               (more (- (length waits) (length shown)))
               (queue nil))
    ;; One after another only: the order is the queue's.
    (dolist (wait shown)
      (if (equal (plist-get wait :job) (caar queue)) (push wait (cdar queue))
        (push (list (plist-get wait :job) wait) queue)))
    (cons (propertize (or (agent-workspace--flow-coordinator-place-name place) "no repository") 'face 'bold)
          (append
           (seq-mapcat (lambda (run) (agent-workspace--flow-coordinator-run run place now prefix)) runs)
           (mapcar (pcase-lambda (`(,job . ,its))
                     (list (propertize (concat (if runs "then" "next") (if (equal jobs (list job)) "" (concat " " job)))
                                       'face 'shadow)
                           nil
                           (mapconcat (lambda (wait) (agent-workspace--flow-coordinator-wait wait place here prefix))
                                      (reverse its) (propertize " · " 'face 'shadow))))
                   (reverse queue))
           (and (> more 0) (list (list nil nil (propertize (format "and %d more" more) 'face 'shadow))))))))

(defun agent-workspace--flow-coordinator-hung (start text width)
  "TEXT after START, wrapped in WIDTH columns, its next lines under it."
  (let ((indent (string-width start)))
    (concat start (string-replace "\n" (concat "\n" (make-string indent ?\s))
                                  (agent-ui-wrap text (max 1 (- width indent)))))))

(defun agent-workspace--flow-coordinator-laid (blocks width)
  "BLOCKS (`agent-workspace--flow-coordinator-block') as texts of WIDTH columns.
In columns, the same in each: the repository, the step, its time, its
issues; too narrow for them, the repository's name, its lines under it."
  (cl-flet ((widest (texts) (apply #'max 0 (mapcar #'string-width (delq nil texts))))
            (pad (text columns) (concat text (make-string (max 0 (- (+ 3 columns) (string-width text))) ?\s))))
    (let* ((lines (seq-mapcat #'cdr blocks))
           (name (widest (mapcar #'car blocks)))
           (step (widest (mapcar #'car lines)))
           (time (widest (mapcar #'cadr lines)))
           (columns (<= (+ name step time 9 agent-workspace--flow-coordinator-room) width)))
      (mapcar
       (pcase-lambda (`(,its . ,lines))
         (if columns
             (string-join
              (seq-map-indexed
               (pcase-lambda (`(,what ,when ,rest) at)
                 (agent-workspace--flow-coordinator-hung
                  (concat (pad (if (zerop at) its "") name) (if what (pad what step) "") (if when (pad when time) ""))
                  rest width))
               lines)
              "\n")
           (concat (agent-ui-wrap its width) "\n"
                   (mapconcat (lambda (line)
                                (agent-workspace--flow-coordinator-hung "  " (string-join (delq nil line) "  ") width))
                              lines "\n"))))
       blocks))))

(defun agent-workspace--flow-coordinator-line (row agents prefix)
  "ROW, one of `agent-workspace--flow-coordinator-rows', a line.
\"Waits for a worker: a1b, c2d · no worker is free\", \"Tries again: ken · a1b ·
at 10:52\".  AGENTS: the crew; PREFIX, left out of the ids."
  (pcase-let* (((map :what :issues :agent :why) row)
               (its (and issues (agent-workspace--flow-coordinator-issues issues prefix what ", ")))
               (who (and agent (string-trim-left (agent-workspace--flow-coordinator-agent
                                                  agent agents (list 'coordinator what (car issues))))))
               (muted (lambda (text) (propertize text 'face 'shadow))))
    (concat (pcase what
              ('waits (concat (funcall muted "Waits for ") (or who (funcall muted "a worker"))))
              ('reminded (funcall muted "Reminded"))
              (_ (funcall muted "Tries again")))
            (funcall muted ": ")
            (string-join
             (delq nil (list (and (not (eq what 'waits)) who) its
                             ;; Wrapped, its next lines act on the issue too.
                             (if issues (agent-workspace--flow-pane-spot why (list 'issue (car issues) what)
                                                                         (format "RET reads %s" (car issues)))
                               why)))
             (funcall muted " · ")))))

(defun agent-workspace--flow-coordinator-now (project agents now prefix width)
  "What PROJECT's coordinator does and waits for at NOW, a component.
AGENTS: its crew.  A box, how many steps run of how many at most in its
title, a block for each repository in it; under it, what is of none.  With
nothing to say, or the crew paused, a muted line.  PREFIX, left out of the
ids; WIDTH, the pane's."
  (let* ((runs (agent-workspace-steps-runs project))
         (waits (agent-workspace-steps-waiting project))
         (rows (agent-workspace--flow-coordinator-rows project now))
         (quiet (agent-workspace--flow-coordinator-quiet project (or runs waits rows) prefix))
         (rest (and rows (list :type "text" :id "coordinator-rest"
                               :text (mapconcat (lambda (row) (agent-workspace--flow-coordinator-line row agents prefix))
                                                rows "\n")))))
    (cond
     (quiet (list :type "text" :id "coordinator-now" :face "muted" :text (concat "Coordinator now: " quiet)))
     ;; No flow has a step it does: none runs, ever.
     ((not (or runs waits (agent-workspace--steps-p project)))
      (agent-workspace--pulse-box "coordinator-now-box" "Coordinator" rest))
     (t
      (let* ((places (agent-workspace--flow-coordinator-places runs waits))
             (idle (agent-workspace--flow-coordinator-idle project places))
             (texts (agent-workspace--flow-coordinator-laid
                     (mapcar (lambda (place) (agent-workspace--flow-coordinator-block place now prefix)) places)
                     ;; The box's border, and a blank beside it.
                     (max 1 (- width 4))))
             (muted (lambda (text) (propertize text 'face 'shadow)))
             (last (delq nil (list (and (seq-some (lambda (wait) (eq (plist-get wait :after) 'limit)) waits)
                                        (funcall muted (concat "The limit: " (agent-workspace--flow-coordinator-limit project))))
                                   (and idle (funcall muted (concat "Idle: " (string-join idle ", ")))))))
             (box (append
                   (apply #'agent-workspace--pulse-box
                          "coordinator-now-box"
                          (format "Coordinator · %d of %d steps running" (length runs) (car (agent-workspace--steps-limit project)))
                          (seq-map-indexed (lambda (text at)
                                             (list :type "text" :id (format "coordinator-now-%d" at) :text text))
                                           (append texts (and last (list (string-join last "\n"))))))
                   (list :dividers t))))
        (if (not rest) box
          (list :type "panel" :id "coordinator-now" :border :false :children (list box rest))))))))

;; ====== WHAT IT ASKS ======

(defun agent-workspace--flow-coordinator-question (question agents now prefix width)
  "QUESTION, one of `agent-workspace-questions', as text, WIDTH columns.
Its issues and the agent it's about, one of AGENTS, what it asks, how long
ago at NOW; then its answers, a button each, or the one being carried out.
RET on what it asks goes to it in the Activity panel.  PREFIX, left out of
the ids."
  (pcase-let* (((map :id :issues :agent :text :answers :answering :asked) question)
               (asked (propertize (format "asked %s ago" (agent-workspace--pulse-duration (max 0 (- now asked)))) 'face 'shadow))
               (told (string-join
                      (delq nil
                            (list (and issues (agent-workspace--flow-coordinator-issues issues prefix id ", "))
                                  (and (not (member agent (list nil "" "you" agent-workspace-coordinator-name)))
                                       (string-trim-left (agent-workspace--flow-coordinator-agent agent agents (list 'question id))))
                                  (agent-workspace--flow-pane-spot
                                   ;; It may be several paragraphs, a script's output in one.
                                   (string-join (split-string text) " ")
                                   (list 'question id) "RET goes to it in the Activity panel")))
                      (propertize " · " 'face 'shadow)))
               (beside (- width (string-width asked) 2)))
    (string-join
     (delq nil
           (list
            ;; On its first line's right, if what it asks has room beside it.
            (if (< beside 40) (concat (agent-ui-wrap told width) "\n" asked)
              (let ((lines (split-string (agent-ui-wrap told beside) "\n")))
                (string-join
                 (cons (concat (car lines) (make-string (- width (string-width (car lines)) (string-width asked)) ?\s) asked)
                       (cdr lines))
                 "\n")))
            (cond (answering (propertize (format "→ %s…" answering) 'face 'shadow))
                  (answers
                   (agent-ui-button-row
                    (mapcar (pcase-lambda ((map :label :help))
                              (agent-workspace--flow-pane-spot
                               (propertize (concat "[" label "]") 'face 'agent-workspace-button)
                               (list 'answer id label) (or help (format "RET or a click answers: %s" label))))
                            answers)
                    width)))))
     "\n")))

(defun agent-workspace--flow-coordinator-asks (project agents now prefix width)
  "What PROJECT's coordinator asks you at NOW, a box, or nil: nothing.
Its border in the warning colour, as `agent-workspace--flow-pane-parts' has
it.  AGENTS: its crew; PREFIX, left out of the ids; WIDTH, the pane's."
  (when-let* ((questions (agent-workspace-questions project)))
    (cons 'warning
          (append
           (apply #'agent-workspace--pulse-box
                  "coordinator-asks-box" (format "The coordinator asks you · %d" (length questions))
                  (seq-map-indexed
                   (lambda (question at)
                     (list :type "text" :id (format "coordinator-asks-%d" at)
                           :text (agent-workspace--flow-coordinator-question question agents now prefix (max 1 (- width 4)))))
                   questions))
           (list :dividers t)))))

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
