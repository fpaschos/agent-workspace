;;; agent-workspace-minimap-coordinator.el --- The coordinator's lane in the minimap  -*- lexical-binding: t; -*-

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

;; The coordinator's lane, the last of the minimap (minimap.el) and of the
;; crew under treemacs (app-sidebar.el): always there, under the agents' and
;; the conflicts', and it doesn't scroll with them.  In the same columns as an
;; agent's (`agent-workspace--minimap-line'): its avatar, a robot in its own
;; grey, no role's icon nor ↻; a cell a minute; │; its state's glyph and what
;; it does, in words.  All of what it does, issues' titles too, on hover.
;;
;; ITS WORDS, FROM ITS OWN FUNCTIONS
;; Those the flow's pane has "Coordinator now" from
;; (flow-pane-coordinator.el), so the two can't disagree.  The first that
;; holds: a question open for you, the steps it does (a paused crew's go on
;; to their end), the crew paused, the ready issues it gives to nobody and
;; why, the issues not known, nothing to do.
;;
;; ITS CELLS, FROM THE LOG
;; Its lines of the crew's log in memory (`agent-workspace--log-recent'): each
;; minute of a step from its start to its end, an issue given, a question
;; asked.  A step that goes now, from the coordinator itself.  Nothing is read
;; from disk to draw it.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-app-look)
(require 'agent-workspace-minimap)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--flow-coordinator-grouped "agent-workspace-flow-pane-coordinator")
(declare-function agent-workspace--flow-coordinator-named "agent-workspace-flow-pane-coordinator")
(declare-function agent-workspace--flow-pane-coordinator-changed "agent-workspace-flow-pane")
(declare-function agent-workspace--flow-pane-id "agent-workspace-flow-pane")
(declare-function agent-workspace--log-recent "agent-workspace-log")
(declare-function agent-workspace--minute "agent-workspace-minimap-activity")
(declare-function agent-workspace--queue-unknown "agent-workspace-coordinator-queue")
(declare-function agent-workspace--sidebar-soon "agent-workspace-app-sidebar")
(declare-function agent-workspace-coordinator-waiting "agent-workspace-coordinator")
(declare-function agent-workspace-issues-data "agent-workspace-issues")
(declare-function agent-workspace-paused-p "agent-workspace-pause")
(declare-function agent-workspace-questions "agent-workspace-coordinator-questions")
(declare-function agent-workspace-steps-going "agent-workspace-coordinator-steps")
(defvar agent-workspace-activity-minutes)

;; ====== ITS MINUTES ======

(defun agent-workspace--coordinator-spans (project now since)
  "What PROJECT's coordinator did from SINCE to NOW: (KIND FROM TO) each.
KIND: run, a step; gave, an issue; asked, you.  FROM, TO: `float-time's, a
step's that began before SINCE too."
  (let ((spans (mapcar (lambda (step) (list 'run (plist-get step :since) now))
                       (agent-workspace-steps-going project)))
        ;; The steps whose start is still to come: an issue's id to its
        ;; step's name and end.
        (ends nil))
    ;; Newest first: a step's end before its start.
    (cl-loop
     for entry in (agent-workspace--log-recent project)
     for (time kind id step) = (mapcar (lambda (key) (plist-get entry key)) '(:time :kind :issue :step))
     ;; Past SINCE, only for the starts of the steps that ended after it.
     while (or (>= time since) ends)
     do (pcase kind
          ('coordinator
           (when-let* ((kind (car (memq (plist-get entry :action) '(gave asked)))))
             (push (list kind time time) spans)))
          ('step
           ;; As it's written, a string; read from its file, a symbol.
           (pcase (format "%s" (plist-get entry :state))
             ("started" (push (list 'run time (or (cddr (assoc id ends)) time)) spans)
              (setf (alist-get id ends nil t #'equal) nil))
             ((and state (or "done" "failed" "asked"))
              (when (equal state "asked") (push (list 'asked time time) spans))
              ;; Done at once, with nothing to run, it has no start.
              (unless (equal state "asked") (push (list 'run time time) spans))
              ;; Asked while it runs on: it ends later, known already.  Else
              ;; the end known is of a step after this one, with no start.
              (unless (and (equal state "asked") (assoc id ends) (equal step (cadr (assoc id ends))))
                (setf (alist-get id ends nil nil #'equal) (cons step time))))))
          ;; No step goes on past Emacs's end.
          ((or 'open 'close) (setq ends nil))))
    spans))

(defun agent-workspace--coordinator-minutes (project &optional now count)
  "What PROJECT's coordinator did in its last COUNT minutes up to NOW.
As `agent-workspace-activity-lane' says an agent's: a list of kinds a
minute, the oldest first, nil for none; asked, then run, then gave."
  (let* ((now (or now (float-time)))
         (last (agent-workspace--minute now))
         (first (- last (or count agent-workspace-activity-minutes) -1))
         (spans (agent-workspace--coordinator-spans project now (* 60 first))))
    (cl-loop for minute from first to last
             collect (seq-filter
                      (lambda (kind)
                        (seq-some (pcase-lambda (`(,its ,from ,to))
                                    (and (eq its kind)
                                         (<= (agent-workspace--minute from) minute (agent-workspace--minute to))))
                                  spans))
                      '(asked run gave)))))

;; ====== WHAT IT DOES NOW ======

(defun agent-workspace--coordinator-question (question prefix)
  "QUESTION, one of `agent-workspace-questions', in words: \"k4cr, no outcome\".
PREFIX, left out of its issue's id."
  (string-join
   (delq nil (list (and (plist-get question :issue) (agent-workspace--flow-pane-id (plist-get question :issue) prefix))
                   (or (plist-get question :short)
                       ;; Its text may be several paragraphs.
                       (string-join (split-string (plist-get question :text)) " "))))
   ", "))

(defun agent-workspace--coordinator-now (project)
  "What PROJECT's coordinator does now: (GLYPH FACE WORDS HOVER).
GLYPH, a key of `agent-workspace-glyphs'; FACE, its and the words'; WORDS,
\"k4cr at publish\"; HOVER, all of it, a line each."
  (let* ((prefix (plist-get (agent-workspace-issues-data project) :prefix))
         (questions (agent-workspace-questions project))
         (steps (agent-workspace-steps-going project))
         (hover (append
                 (mapcar (lambda (question) (concat "The coordinator asks you: " (plist-get question :text))) questions)
                 (mapcar (pcase-lambda ((map :job :title))
                           (format "The coordinator does the step %s of %s" job title))
                         steps))))
    (cl-flet ((now (glyph face words &optional more)
                (list glyph face words (string-join (or hover (list (concat "The coordinator: " (or more words)))) "\n"))))
      (cond
       (questions
        (now 'hand 'warning (concat "asks you: " (agent-workspace--coordinator-question (car questions) prefix))))
       (steps
        (now 'working nil (mapconcat (pcase-lambda ((map :id :job))
                                       (format "%s at %s" (agent-workspace--flow-pane-id id prefix) job))
                                     steps ", ")))
       ((agent-workspace-paused-p project) (now 'pause 'shadow "paused"))
       ((when-let* ((waits (agent-workspace--flow-coordinator-grouped
                            (lambda (wait) (plist-get wait :why)) (agent-workspace-coordinator-waiting project))))
          (cl-flet ((told (named)
                      (mapconcat
                       (pcase-lambda (`(,why . ,waits))
                         (let ((count (length waits)))
                           (concat (if (= count 1) "1 issue waits: " (format "%d issues wait: " count)) why
                                   (if (not named) ""
                                     (format " (%s)" (agent-workspace--flow-coordinator-named
                                                      (mapcar (lambda (wait) (plist-get (plist-get wait :issue) :id)) waits)
                                                      prefix))))))
                       waits "; ")))
            (now 'desk 'shadow (told nil) (told t)))))
       ((when-let* ((why (agent-workspace--queue-unknown project)))
          (now 'desk 'shadow "issues unknown" (concat "what waits isn't known: " why))))
       (t (now 'desk 'shadow "nothing to do"))))))

;; ====== ITS LANE ======

(defun agent-workspace--coordinator-who (asks)
  "The coordinator's avatar, then blanks: as wide as an agent's.
See `agent-workspace--minimap-who'.  A robot (`agent-workspace-glyphs''
coordinator) after the bar, ▌☻ in a terminal; in the GUI on a box in its
grey, as an agent's initial.  ASKS: it asks you, a dot on its box."
  (let* ((face (list :foreground (face-foreground 'agent-workspace-coordinator nil t)))
         (robot (agent-workspace-glyph 'coordinator face))
         (icon (substring-no-properties robot 0 1)))
    (concat (agent-workspace--avatar-box
             (concat (propertize "▌" 'face face) (substring robot 0 1))
             icon 'agent-workspace-coordinator nil (and asks 'warning)
             ;; Its icon, or without the icons' font its glyph for a terminal.
             (and (plist-get (car-safe (get-text-property 0 'face robot)) :family) (agent-workspace--nerd-family)))
            (substring robot 1)
            ;; A role's icon's columns and a ↻'s.
            "    ")))

(defun agent-workspace--coordinator-lane (project width &optional now)
  "PROJECT's coordinator's line, WIDTH columns, its minutes up to NOW.
As an agent's (`agent-workspace--minimap-lane'); all it does on hover."
  (pcase-let* ((`(,cells . ,room) (agent-workspace--minimap-cells width))
               (`(,glyph ,face ,words ,hover) (agent-workspace--coordinator-now project))
               (fg (list :foreground (face-foreground 'agent-workspace-coordinator nil t))))
    (propertize
     (agent-workspace--minimap-line
      (concat " " (agent-workspace--coordinator-who (eq glyph 'hand)))
      (mapconcat (lambda (kinds) (agent-workspace--minimap-cell-in fg kinds))
                 (agent-workspace--coordinator-minutes project now cells) "")
      cells (agent-workspace-glyph glyph face)
      (and room (agent-workspace--fit (propertize words 'face face) room))
      width)
     'help-echo hover
     'agent-workspace-minimap-coordinator t)))

;; ====== DRAWN AGAIN ======

(defun agent-workspace--lanes-soon (project)
  "PROJECT's lanes drawn again in a moment, where they're shown.
The minimap's and the crew's under treemacs."
  (agent-workspace--minimap-soon project)
  (agent-workspace--sidebar-soon project))

(defun agent-workspace--coordinator-changed (project)
  "PROJECT's coordinator did something, or waits for another thing.
What shows it is drawn again in a moment: the flow's pane, its lane."
  (agent-workspace--flow-pane-coordinator-changed project)
  (agent-workspace--lanes-soon project))

(defun agent-workspace--coordinator-fetched-h (project _data)
  "PROJECT's issues fetched: the coordinator's lane drawn again.
Those that wait may be others.  In
`agent-workspace-issues-fetched-functions'."
  (agent-workspace--lanes-soon project))

(provide 'agent-workspace-minimap-coordinator)

;;; agent-workspace-minimap-coordinator.el ends here
