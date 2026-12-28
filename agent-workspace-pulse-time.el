;;; agent-workspace-pulse-time.el --- The pulse: its hours, an issue's time  -*- lexical-binding: t; -*-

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

;; Two boxes of the pulse's pane (pulse.el), from the crew's log's figures:
;;
;; - At work by role, hour by hour (log.el's :hours), the last 24: a role a
;;   row, then the coordinator's steps, then the hands raised.  Agent UI's
;;   heatmap, compact: a tile the darker the more agents of the role were at
;;   work on average in its hour, on one scale for all of them, the hands in
;;   the warning colour on it too; an hour the crew was closed a dash; which
;;   agents, and how many, on hover.  By role, not by agent: agents are used
;;   again, come and go, a role's work goes on.
;;
;; - Where an issue's time goes (log-issues.el), over the last 7 days: what an
;;   issue's time is made of on average, the longest part first, its share a
;;   bar in its role's colour.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-app-look)
(require 'agent-workspace-pulse)

(declare-function agent-ui-svg-image "agent-ui-core")
(declare-function agent-ui-color "agent-ui-core")

(defun agent-workspace--pulse-log-reading (figures)
  "What a box's title says while FIGURES' log is read, else nothing."
  (if (plist-get figures :log-reading) " · reading the log…" ""))

;; ====== AT WORK BY ROLE ======

(defun agent-workspace--pulse-by-roles (rows specs)
  "ROWS, ((ROLE . ANY)...), in the roles' order in SPECS, the others after."
  (seq-sort-by (lambda (row) (or (seq-position (mapcar #'car specs) (car row)) most-positive-fixnum)) #'< rows))

(defun agent-workspace--pulse-hour-help (hour label cell closed none some)
  "What a tile says on hover: LABEL's CELL, (VALUE . NAMES) or nil, at HOUR.
\"21:00 · builder: 1.8 at work on average: hedy, ivan\".  CLOSED: the
crew was closed; NONE and SOME: what's said of none, and after a VALUE."
  (format "%s:00 · %s" hour
          (cond (cell (format "%s: %s %s on average: %s" label
                              (if (< (car cell) 0.05) "under 0.1" (format "%.1f" (car cell)))
                              some (string-join (cdr cell) ", ")))
                (closed "the crew was closed")
                (t (format "%s: %s" label none)))))

(defun agent-workspace--pulse-hours-map (figures)
  "The roles' work hour by hour, from FIGURES: Agent UI's heatmap, compact.
A role that worked a row, its icon and name in its colour, then the
coordinator's, then the hands waiting on you, in the warning colour; an
hour a column, every third one named.  The scale from none to the most
agents of a role at once, a whole one at least.  nil if there was nothing
in those hours."
  (when-let* ((hours (plist-get (plist-get figures :log) :hours))
              ((seq-some (lambda (row) (seq-some #'identity row))
                         (list (plist-get hours :rows) (plist-get hours :coordinator) (plist-get hours :you)))))
    (let* ((roles (plist-get hours :rows))
           (specs (plist-get figures :specs))
           (columns (plist-get hours :columns))
           (closed (plist-get hours :closed))
           (rows (append
                  (mapcar (lambda (row)
                            (list (agent-workspace--pulse-role-label (car row) specs) (car row) (cdr row)
                                  "nobody at work" "at work"))
                          (agent-workspace--pulse-by-roles roles specs))
                  (list (list (concat (agent-workspace-glyph 'coordinator) (propertize "coordinator" 'face 'bold))
                              "coordinator" (plist-get hours :coordinator) "no step" "steps at once")
                        (list (concat (agent-workspace-glyph 'hand 'warning) (propertize "waiting on you" 'face 'warning))
                              "waiting on you" (plist-get hours :you) "no hand raised" "hands raised"))))
           (most (apply #'max 0 (mapcar (lambda (row) (apply #'max 0 (mapcar (lambda (cell) (or (car cell) 0)) (cdr row))))
                                        roles))))
      (list :type "heatmap" :id "hours" :compact t
            :rows (mapcar #'car rows)
            ;; Every third hour named: a name an hour crowds them.
            :columns (mapcar (lambda (hour) (if (zerop (mod (string-to-number hour) 3)) hour "")) columns)
            :values (mapcar (lambda (row)
                              (cl-mapcar (lambda (cell closed) (cond (cell (car cell)) (closed "closed"))) (nth 2 row) closed))
                            rows)
            :help (mapcar (pcase-lambda (`(,_ ,label ,cells ,none ,some))
                            (cl-mapcar (lambda (hour cell closed)
                                         (agent-workspace--pulse-hour-help hour label cell closed none some))
                                       columns cells closed))
                          rows)
            :min 0 :max (max 1 (/ (ceiling (* 2 most)) 2.0)) :unit "at work"
            :row-colors (append (make-list (1- (length rows)) nil) '("warning"))
            :states '(:closed "faint")))))

(defun agent-workspace--pulse-hours-box (figures)
  "The roles' work hour by hour, from FIGURES: a box.
See `agent-workspace--pulse-hours-map'.  Titled with the hours it shows:
the last 24, or since its log began, \"At work by role · since 21:00\"."
  (agent-workspace--pulse-box
   "hours-box" (concat "At work by role · "
                       (if-let* ((since (plist-get (plist-get (plist-get figures :log) :hours) :since)))
                           (format-time-string "since %H:%M" since)
                         "the last 24 hours")
                       (agent-workspace--pulse-log-reading figures))
   (or (agent-workspace--pulse-hours-map figures)
       (list :type "text" :id "hours" :face "muted"
             :text (if (plist-get figures :log) "No agent at work in the last 24 hours." "…")))))

;; ====== WHERE AN ISSUE'S TIME GOES ======

(defun agent-workspace--pulse-shares (values)
  "VALUES' shares of their sum, in whole percents that add up to 100.
Each rounded down, then those that lost the most one more: (1 1 1), 34 33
33."
  (let* ((sum (float (apply #'+ values)))
         (exact (mapcar (lambda (value) (/ (* 100 value) sum)) values))
         (shares (vconcat (mapcar #'floor exact)))
         (order (seq-sort-by (lambda (i) (- (nth i exact) (aref shares i))) #'>
                             (number-sequence 0 (1- (length values))))))
    (dolist (i (seq-take order (- 100 (apply #'+ (append shares nil)))))
      (cl-incf (aref shares i)))
    (append shares nil)))

(defun agent-workspace--pulse-bar (share width face)
  "A bar SHARE (0 to 1) of WIDTH columns long, in FACE (nil the text's).
In a terminal ━━━╸, to half a column, one half at least; in the GUI a
rounded bar over it, to the pixel."
  (let* ((halves (max 1 (round (* 2 share width))))
         (text (propertize (concat (make-string (/ halves 2) ?━) (if (cl-oddp halves) "╸" ""))
                           'face (or face 'default))))
    (if (not (and (agent-workspace--graphic-p) (image-type-available-p 'svg)))
        text
      (let* ((columns (string-width text))
             (cw (frame-char-width)) (lh (frame-char-height))
             (high (max 4 (round (* 0.45 lh))))
             (svg (svg-create (* columns cw) lh)))
        (svg-rectangle svg 0 (/ (- lh high) 2.0) (max 3 (min (* columns cw) (* share width cw))) high
                       :rx (min 3 (/ high 2.0))
                       :fill (or (plist-get (and (listp face) face) :foreground)
                                 (agent-ui-color (if (and face (symbolp face)) face 'default))))
        (propertize text 'display (agent-ui-svg-image svg))))))

(defun agent-workspace--pulse-steps-text (steps)
  "The coordinator's STEPS (their names) as a part of an issue's time.
\"publish, merge and load\"; more than three, \"the coordinator's steps\"."
  (pcase steps
    ((or 'nil `(,_ ,_ ,_ ,_ . ,_)) "the coordinator's steps")
    (`(,one) one)
    (_ (concat (string-join (butlast steps) ", ") " and " (car (last steps))))))

(defun agent-workspace--pulse-part (part steps specs short)
  "PART of an issue's time as the pulse says it: (LABEL FACE).
PART as `agent-workspace--log-track-part' gives it, a role's by SPECS, in
its colour; STEPS the coordinator's names.  SHORT: in fewer words, for a
narrow pane.  What it is, on hover."
  (pcase part
    (`(,what . ,role)
     (list (propertize (concat (agent-workspace--pulse-role-label role specs)
                               (cond ((eq what 'work) " works") (short " waits") (t " waits on its commands")))
                       'help-echo (if (eq what 'work)
                                      (format "The %s's turns" role)
                                    (format "The %s's turn over, its commands (tests, checks) still running" role)))
           (agent-workspace--pulse-role-face role specs)))
    ('coordinator
     (list (propertize (concat (agent-workspace-glyph 'coordinator)
                               (propertize (if short "coordinator" (agent-workspace--pulse-steps-text steps)) 'face 'bold))
                       'help-echo (concat "The coordinator does " (agent-workspace--pulse-steps-text steps)))
           nil))
    ('you
     (list (propertize (concat (agent-workspace-glyph 'hand 'warning) (propertize "waiting on you" 'face 'warning))
                       'help-echo "A hand raised on it, or the coordinator's question about it")
           'warning))
    (_ (list (propertize (concat (agent-workspace-glyph 'desk 'shadow)
                                 (propertize (if short "nobody" "nobody on it") 'face 'shadow))
                         'help-echo "No agent on it: between two steps, none free, or its session starting")
             'shadow))))

(defconst agent-workspace--pulse-bar-most 48
  "The columns the longest bar of an issue's time takes at most.")

(defun agent-workspace--pulse-time-table (times specs width)
  "TIMES (`agent-workspace--log-issue-times') as a table in WIDTH columns.
A part a row, the longest first: what it is (its role by SPECS), its
average, its share, and that as a bar, the longest part's as long as
there's room for.  In fewer words if the bars would have under 12 columns;
no bars under 4."
  (let* ((parts (plist-get times :parts))
         (labels (lambda (short) (mapcar (lambda (part) (agent-workspace--pulse-part (car part) (plist-get times :steps)
                                                                                     specs short))
                                         parts)))
         (averages (mapcar (lambda (part) (agent-workspace--pulse-duration (cdr part))) parts))
         ;; Its other columns, "Average" and "Share", and what's between.
         (room (lambda (labels)
                 (- width (apply #'max (mapcar (lambda (label) (string-width (car label))) labels))
                    (apply #'max 7 (mapcar #'string-width averages)) 5 10)))
         (long (funcall labels nil))
         (shown (if (< (funcall room long) 12) (funcall labels t) long))
         (bars (min agent-workspace--pulse-bar-most (funcall room shown)))
         (most (cdar parts)))
    (list :type "table" :id "time" :nowrap t :fill (if (< bars 4) 0 3)
          :columns (append '("Part" "Average" "Share") (unless (< bars 4) '("")))
          :align (append '("left" "right" "right") (unless (< bars 4) '("left")))
          :rows (cl-mapcar (lambda (part label average share)
                             (append (list (car label) average (if (zerop share) "<1%" (format "%d%%" share)))
                                     (unless (< bars 4)
                                       (list (agent-workspace--pulse-bar (/ (cdr part) (float most)) bars (cadr label))))))
                           parts shown averages (agent-workspace--pulse-shares (mapcar #'cdr parts))))))

(defun agent-workspace--pulse-time-box (figures width)
  "Where an issue's time goes, from FIGURES: a box WIDTH wide, its table.
Titled with how many issues it covers and how long one takes, \"Where an
issue's time goes · 27 issues in 7 days · 1h 4m each\"; none, a line
saying so."
  (let* ((log (plist-get figures :log))
         (times (plist-get log :issue-times))
         (n (or (plist-get times :issues) 0)))
    (agent-workspace--pulse-box
     "time-box" (concat "Where an issue's time goes"
                        (if (> n 0)
                            (format " · %d %s in %d days" n (if (= n 1) "issue" "issues") agent-workspace--pulse-week)
                          (format " · the last %d days" agent-workspace--pulse-week))
                        (if (plist-get times :seconds)
                            (format " · %s each" (agent-workspace--pulse-duration (plist-get times :seconds)))
                          "")
                        (agent-workspace--pulse-log-reading figures))
     (if (plist-get times :parts)
         (agent-workspace--pulse-time-table times (plist-get figures :specs) (- width 4))
       (list :type "text" :id "time" :face "muted"
             :text (if log
                       (format "No issue's flow ended in the last %d days." agent-workspace--pulse-week)
                     "…"))))))

(provide 'agent-workspace-pulse-time)

;;; agent-workspace-pulse-time.el ends here
