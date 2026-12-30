;;; agent-workspace-log.el --- The crew's log: its agents' hours, hands and usage  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Yorgos S.

;; Author: Yorgos S.  <https://github.com/smyrgeorge>
;; Assisted-by: Claude:claude-opus-5-5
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

;; What bd doesn't know of a crew, kept for its pulse (pulse.el): its roles'
;; work hour by hour, where an issue's time goes, how long hands wait for
;; you, what the turns cost.
;;
;; Kept per project, per machine: .agent-shell/agent-workspace/log.jsonl, a
;; JSON object a line, its time (seconds) first, the last
;; `agent-workspace-log-days' days (14).  Its lines:
;; - open, close: the crew opened in this Emacs (its first agent there),
;;   closed (Emacs quitting too).  Emacs stopped without a close: closed
;;   from its last line (its next open says so).
;; - state: an agent's state as it changes, with its role and its issue.
;; - renamed: an agent renamed (from its name before).
;; - usage: a turn's tokens (agent-shell's, at its end), and the cost its
;;   session reported since it last did (its running cost's rise), each with
;;   the issue the turn was on.
;; - command: a command an agent ran that took 10 seconds or more, and how
;;   long (stalls.el: how long it usually takes); one that's a part of its
;;   flow's step (flow-parts.el), whatever its time, with its part and how it
;;   ended, unless it was done (ended: failed, stopped, unknown).
;; - move: an issue moved by the coordinator (coordinator.el): who had it
;;   moved (an agent, or "you"), the outcome, what that does (on, back,
;;   hand-back...), its flow, the steps from and to (none: closed), and why,
;;   in words.
;; - step: a step of a flow that the coordinator does itself
;;   (coordinator-steps.el): its issue, the step, what it is (does: merge,
;;   run), its state (started, done, failed, asked, left: to you), whether it's
;;   running still as you're asked, and why, in words.
;; - coordinator: what else it did, its action: gave (a ready issue, to an
;;   agent: coordinator-dispatch.el), reminded (an agent of its issue) and
;;   asked (you, about one: coordinator-unfinished.el), failed (an agent, tried
;;   again, or bd); with the agent, the issue, its step, those there are, and
;;   why, in words.
;; - scaling: what scaling did (scaling-act.el), its action: added, woken,
;;   started (again), removed, kept (one that should go, said once for a
;;   reason), failed (one didn't start), held (a limit stops it, said once);
;;   with its role, its agent if there's one, and why, in words.  The
;;   pulse's figures leave it out.
;;
;; Written a moment later, its new lines appended at once, never holding
;; Emacs; at once as the crew closes.  Nothing ticks: a crew at rest writes
;; nothing.  Read as the crew opens, a slice of lines at a time, what's
;; past its days dropped from the file first; again as a day's first line
;; is written.
;;
;; Its figures for the pulse (`agent-workspace--log-figures'): the hours by
;; role (how many of its agents were at work on average), the coordinator's
;; steps' and the raised hands' beside them, and those the crew was closed;
;; where an issue's time goes (log-issues.el); the hands raised and how long
;; they waited for an answer (closed time left out: a hand ends with its
;; crew), the tokens and cost by role, per issue and per day; each agent's
;; since when it has been in its state (a restart of its crew or its session,
;; back in the state it was in, doesn't start it again), and its usage today.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'map)
(require 'agent-workspace)
(require 'agent-workspace-core)

(declare-function agent-shell-subscribe-to "agent-shell")
(declare-function agent-workspace--coordinator-changed "agent-workspace-minimap-coordinator")
(declare-function agent-workspace--log-issue-times "agent-workspace-log-issues")
(declare-function agent-workspace--flow-pane-log-read "agent-workspace-flow-pane")
(declare-function agent-workspace--lanes-soon "agent-workspace-minimap-coordinator")
(declare-function agent-workspace--pulse-changed "agent-workspace-pulse")
(declare-function agent-workspace--monitors-log-read "agent-workspace-monitors")
(defvar agent-shell--state)

;; ====== VARIABLES ======

(defcustom agent-workspace-log-days 14
  "The days a crew's log keeps: its agents' hours, hands and usage.
Read by its pulse's pane: the roles' work hour by hour, where an issue's
time goes, how long hands waited for you, the tokens and cost by role,
per issue and per day.
What the coordinator and scaling did too, and why.
Older lines are dropped as the crew opens, and as a day's first line is
written.  0: no log kept."
  :type 'natnum
  :group 'agent-workspace)

(defconst agent-workspace--log-slice 2000
  "The lines read at a time as a log is read, Emacs free between them.")

(defconst agent-workspace--log-hours 24
  "The hours the pulse's heatmap shows, the current one last.")

(defvar agent-workspace--logs (make-hash-table :test #'equal)
  "The crews' logs: a project's root to its log, a plist.
:entries, newest first (plists: :time, :kind, then its keys); :fresh,
those written while it's read; :reading, the buffer it's read from;
:pending, the lines to write, newest first; :timer, their write to come;
:open, non-nil while its crew is open in it; :day, the day it was
trimmed; :figures, (KEY . FIGURES) as last worked out.")

(defconst agent-workspace--log-unkept-most 200
  "The coordinator's last lines kept in memory with no log kept, at most.")

(defvar agent-workspace--log-unkept (make-hash-table :test #'equal)
  "With no log kept, a project's root to its coordinator's last lines.
As a log's :entries, newest first, its steps' and what else it did alone:
what its lane in the minimap shows (`agent-workspace--log-recent').")

(defvar agent-workspace--log-turn-issues (make-hash-table :test #'eq :weakness 'key)
  "The issue each agent's turn was on: an agent to its issue's id.")

(defvar agent-workspace--log-costs (make-hash-table :test #'eq :weakness 'key)
  "Each session's running cost as last seen: its buffer to a number.")

;; ====== ITS FILE ======

(defun agent-workspace--log-file (project)
  "Where PROJECT's log is kept."
  (expand-file-name ".agent-shell/agent-workspace/log.jsonl" project))

(defun agent-workspace--log-day (time)
  "TIME's day (a `float-time', nil now), here: \"2026-12-18\"."
  (format-time-string "%Y-%m-%d" time))

(defun agent-workspace--log-day-start (time back)
  "The start of the day BACK days before TIME's (a `float-time')."
  (let ((day (decode-time time)))
    (float-time (encode-time (list 0 0 0 (- (nth 3 day) back) (nth 4 day) (nth 5 day) nil -1 nil)))))

(defun agent-workspace--log-since (now)
  "The time a log keeps lines from, by NOW: its first day's start.
`agent-workspace-log-days' days, today the last: 14 on the 18th, from
the 5th."
  (agent-workspace--log-day-start now (max 0 (1- agent-workspace-log-days))))

(defun agent-workspace--log-line (entry)
  "ENTRY as a line of the log's file, JSON.
nil values left out (read back as none), t as true, symbols as names:
\(:time 1766070000 :kind state :agent \"ada\" :issue nil) as
{\"time\":1766070000,\"kind\":\"state\",\"agent\":\"ada\"}."
  (decode-coding-string
   (json-serialize (cl-loop for (key value) on entry by #'cddr
                            unless (null value)
                            append (list key (cond ((eq value t) t)
                                                   ((symbolp value) (symbol-name value))
                                                   (t value)))))
   'utf-8 t))

(defun agent-workspace--log-entry (line)
  "LINE of the log's file as an entry, a plist; nil if it isn't one.
Its kind, its state, its action and what its move or its step does as
symbols:
{\"time\":1766070000,\"kind\":\"open\"} as (:time 1766070000 :kind open)."
  (when-let* ((entry (condition-case nil
                         (json-parse-string line :object-type 'plist :null-object nil :false-object nil)
                       (json-error nil)))
              ((numberp (plist-get entry :time)))
              (kind (plist-get entry :kind))
              ((stringp kind)))
    (setq entry (plist-put entry :kind (intern kind)))
    (dolist (key '(:state :action :does))
      (when (stringp (plist-get entry key))
        (setq entry (plist-put entry key (intern (plist-get entry key))))))
    entry))

(defun agent-workspace--log-trim (file since)
  "FILE's lines from before SINCE (a time) dropped: the current buffer's.
FILE read into it, its lines in time order; if it had older ones, FILE
written again without them."
  (let ((coding-system-for-read 'utf-8))
    (insert-file-contents file))
  (goto-char (point-min))
  ;; The time first on each line: no line read whole to know it.
  (while (and (not (eobp))
              (not (and (looking-at "{\"time\":\\([0-9.]+\\)")
                        (>= (string-to-number (match-string 1)) since))))
    (forward-line 1))
  (unless (bobp)
    (delete-region (point-min) (point))
    (let ((coding-system-for-write 'utf-8-unix))
      (write-region nil nil file nil 'silent)))
  (goto-char (point-min)))

;; ====== ITS LOG ======

(defun agent-workspace--log-get (project)
  "PROJECT's log, a plist (see `agent-workspace--logs'); read the first time."
  (let ((root (agent-workspace--root project)))
    (or (gethash root agent-workspace--logs)
        (prog1 (puthash root (list :entries nil :fresh nil :reading nil :pending nil :timer nil
                                   :open nil :day nil :figures nil)
                        agent-workspace--logs)
          (agent-workspace--log-read root)))))

(defun agent-workspace--log-set (project &rest pairs)
  "PROJECT's log's keys set to PAIRS' values, (KEY VALUE...)."
  (let ((log (agent-workspace--log-get project)))
    (cl-loop for (key value) on pairs by #'cddr
             do (setq log (plist-put log key value)))
    (puthash (agent-workspace--root project) log agent-workspace--logs)))

(defun agent-workspace-log-entries (project)
  "PROJECT's log's entries, the newest first: plists.
Each its :time (seconds) and :kind (open, close, state, renamed, usage,
command, move, step, coordinator, scaling), then its keys: :agent, :role,
:state, :issue; :from (a name before); a move's :outcome, :does, :flow,
:from, :to and :why; a step's :step, :does (merge, run) and :why; the
coordinator's :action (gave, reminded, asked, failed), :step and :why;
:tokens, :cost, :currency; :command, :seconds,
:part, :ended; scaling's
:action (added, woken, started, removed, kept, failed, held) and :why.
While it's read, those read so far."
  (let ((log (agent-workspace--log-get project)))
    (if (plist-get log :reading)
        (append (plist-get log :fresh) (plist-get log :entries))
      (plist-get log :entries))))

(defun agent-workspace--log-recent (project)
  "PROJECT's log's entries in memory, the newest first; its file isn't read.
nil before anything had the log read.  With no log kept
\(`agent-workspace-log-days' 0), the coordinator's last lines alone."
  (let ((root (agent-workspace--root project)))
    (cond ((zerop agent-workspace-log-days) (gethash root agent-workspace--log-unkept))
          ((gethash root agent-workspace--logs) (agent-workspace-log-entries root)))))

(defun agent-workspace--log-reading-p (project)
  "Non-nil while PROJECT's log is read from its file."
  (and (plist-get (agent-workspace--log-get project) :reading) t))

(defun agent-workspace--log-read (root)
  "ROOT's log read from its file, its lines past its days dropped first.
A slice of lines at a time (`agent-workspace--log-slice'), Emacs free
between them; then its pulse drawn again."
  (let ((file (agent-workspace--log-file root)))
    (when (file-readable-p file)
      (let ((buffer (generate-new-buffer " *agent-workspace log*" t)))
        (with-current-buffer buffer
          (condition-case err
              (agent-workspace--log-trim file (agent-workspace--log-since (float-time)))
            (file-error (message "Agent workspace: %s not read: %s" file (error-message-string err))
                        (erase-buffer))))
        (agent-workspace--log-set root :reading buffer :day (agent-workspace--log-day nil))
        (agent-workspace--log-read-slice root)))))

(defun agent-workspace--log-read-slice (root)
  "The next slice of ROOT's log read; the next one in a moment, if any.
Done, what was written meanwhile after what was read, its pulse drawn
again."
  (when-let* ((log (gethash root agent-workspace--logs))
              (buffer (plist-get log :reading)))
    (if (not (buffer-live-p buffer))
        (agent-workspace--log-set root :reading nil)
      (let ((entries (plist-get log :entries))
            (n 0))
        (with-current-buffer buffer
          (while (and (< n agent-workspace--log-slice) (not (eobp)))
            (when-let* ((entry (agent-workspace--log-entry
                                (buffer-substring-no-properties (point) (line-end-position)))))
              (push entry entries))
            (forward-line 1)
            (cl-incf n)))
        (if (not (with-current-buffer buffer (eobp)))
            (progn (agent-workspace--log-set root :entries entries)
                   (run-at-time 0.01 nil #'agent-workspace--log-read-slice root))
          (kill-buffer buffer)
          (agent-workspace--log-set root :entries (append (plist-get log :fresh) entries)
                                    :fresh nil :reading nil :figures nil)
          (when (fboundp 'agent-workspace--pulse-changed)
            (agent-workspace--pulse-changed root))
          ;; Its flow's parts done are here too, and what scaling did last.
          (when (fboundp 'agent-workspace--flow-pane-log-read)
            (agent-workspace--flow-pane-log-read root))
          ;; The coordinator's last minutes, on its lane.
          (when (fboundp 'agent-workspace--lanes-soon)
            (agent-workspace--lanes-soon root))
          ;; Its monitors were read before it was: their last firings are here.
          (when (fboundp 'agent-workspace--monitors-log-read)
            (agent-workspace--monitors-log-read root)))))))

(defun agent-workspace--log-write (project entry)
  "ENTRY (a plist: :kind, then its keys) written in PROJECT's log.
Its :time now if it has none, the second it's in (rounded, it could be
the next minute's: not in a lane drawn at once).  In memory at once; its
line appended to the file in a moment, with any others
\(`agent-workspace--log-flush').
nil if the log keeps nothing (`agent-workspace-log-days' 0): what the
coordinator did is in memory alone then (`agent-workspace--log-recent').
What shows that, its flow's pane and its lane, drawn again if it's that."
  (when (memq (plist-get entry :kind) '(move step coordinator renamed))
    (agent-workspace--coordinator-changed project))
  (when (and (zerop agent-workspace-log-days) (memq (plist-get entry :kind) '(step coordinator)))
    (let ((root (agent-workspace--root project)))
      (puthash root (take agent-workspace--log-unkept-most
                          (cons (append (list :time (floor (float-time))) entry)
                                (gethash root agent-workspace--log-unkept)))
               agent-workspace--log-unkept)))
  (when (> agent-workspace-log-days 0)
    (let* ((log (agent-workspace--log-get project))
           (entry (if (plist-member entry :time) entry (append (list :time (floor (float-time))) entry)))
           (reading (plist-get log :reading)))
      (agent-workspace--log-set project
                                (if reading :fresh :entries) (cons entry (plist-get log (if reading :fresh :entries)))
                                :pending (cons (agent-workspace--log-line entry) (plist-get log :pending)))
      (unless (timerp (plist-get log :timer))
        (agent-workspace--log-set project :timer (run-at-time 1 nil #'agent-workspace--log-flush
                                                              (agent-workspace--root project))))
      entry)))

(defun agent-workspace--log-flush (project)
  "PROJECT's log's lines still to write appended to its file, at once.
A failure said, its lines dropped.  A day's first: what's past its days
dropped (`agent-workspace--log-prune')."
  (when-let* ((log (gethash (agent-workspace--root project) agent-workspace--logs)))
    (when (timerp (plist-get log :timer))
      (cancel-timer (plist-get log :timer)))
    (let ((lines (plist-get log :pending))
          (file (agent-workspace--log-file project)))
      (agent-workspace--log-set project :pending nil :timer nil)
      (when lines
        (condition-case err
            (progn
              (make-directory (file-name-directory file) t)
              (let ((coding-system-for-write 'utf-8-unix))
                (write-region (concat (string-join (reverse lines) "\n") "\n") nil file t 'silent)))
          (error (message "Agent workspace: %s not written: %s" file (error-message-string err)))))
      (unless (equal (plist-get log :day) (agent-workspace--log-day nil))
        (agent-workspace--log-prune project (float-time))))))

;; ====== WHAT'S WRITTEN ======

(defun agent-workspace--log-state-entry (agent)
  "AGENT's state now as its log's entry."
  (list :kind 'state :agent (agent-workspace-agent-name agent) :role (agent-workspace--session-role-text agent)
        :state (agent-workspace-agent-state agent) :issue (agent-workspace-agent-issue agent)))

(defun agent-workspace--log-open (project)
  "PROJECT's crew open in its log: non-nil if it wasn't, said now.
Each agent's state with it, its sessions' usage followed
\(`agent-workspace--log-watch')."
  (unless (or (plist-get (agent-workspace--log-get project) :open)
              (zerop agent-workspace-log-days))
    (agent-workspace--log-write project (list :kind 'open))
    (agent-workspace--log-set project :open t)
    (dolist (agent (agent-workspace-agents project))
      (agent-workspace--log-write project (agent-workspace--log-state-entry agent))
      ;; Sessions started before the log was (its code loaded since).
      (when-let* ((buffer (agent-workspace-agent-buffer agent))
                  ((buffer-live-p buffer))
                  ((provided-mode-derived-p (buffer-local-value 'major-mode buffer) 'agent-shell-mode))
                  ((not (gethash buffer agent-workspace--log-costs))))
        (agent-workspace--log-watch agent buffer)))
    t))

(defun agent-workspace--log-close (project &optional time)
  "PROJECT's crew closed in its log, at TIME (default now); written at once."
  (when (plist-get (agent-workspace--log-get project) :open)
    (agent-workspace--log-write project (append (and time (list :time time)) (list :kind 'close)))
    (agent-workspace--log-set project :open nil)
    (agent-workspace--log-flush project)))

(defun agent-workspace--log-agent (agent kind &rest keys)
  "KIND written in AGENT's crew's log for AGENT, with KEYS (a plist).
Its name, its session's role (a worker's own may be gone by the end of the
turn that handed its issue on) and issue (that its turn was on, if it has
none now).
Its crew opened there first if it wasn't."
  (let ((project (agent-workspace-agent-project agent)))
    (agent-workspace--log-open project)
    (agent-workspace--log-write
     project (append (list :kind kind :agent (agent-workspace-agent-name agent)
                           :role (agent-workspace--session-role-text agent)
                           :issue (or (agent-workspace-agent-issue agent)
                                      (gethash agent agent-workspace--log-turn-issues)))
                     keys))))

(defun agent-workspace--log-state-h (agent old new)
  "AGENT's state changed from OLD to NEW: written in its crew's log.
A turn starting notes its issue.  In
`agent-workspace-state-change-functions'."
  (when (and (memq new '(working hand)) (not (memq old '(working hand))))
    (if-let* ((issue (agent-workspace-agent-issue agent)))
        (puthash agent issue agent-workspace--log-turn-issues)
      (remhash agent agent-workspace--log-turn-issues)))
  (when (agent-workspace--in-crew-p agent)
    (let ((project (agent-workspace-agent-project agent)))
      ;; Just opened: its state written with the others'.
      (unless (agent-workspace--log-open project)
        (agent-workspace--log-write project (agent-workspace--log-state-entry agent))))))

(defun agent-workspace--log-changed-h (agent what)
  "AGENT changed (WHAT): its log told.
Made, its state (its crew opened there first if it wasn't); its issue,
noted for its turn.  In `agent-workspace-change-functions'."
  (pcase what
    ('created (when (agent-workspace--in-crew-p agent)
                (unless (agent-workspace--log-open (agent-workspace-agent-project agent))
                  (agent-workspace--log-write (agent-workspace-agent-project agent)
                                              (agent-workspace--log-state-entry agent)))))
    ('issue (when-let* ((issue (agent-workspace-agent-issue agent)))
              (puthash agent issue agent-workspace--log-turn-issues)))))

(defun agent-workspace--log-renamed-h (agent was)
  "AGENT renamed from WAS: said in its log, its hours one row.
In `agent-workspace-renamed-functions'."
  (when (plist-get (agent-workspace--log-get (agent-workspace-agent-project agent)) :open)
    (agent-workspace--log-write (agent-workspace-agent-project agent)
                                (list :kind 'renamed :agent (agent-workspace-agent-name agent) :from was))))

(defun agent-workspace--log-closing-h (project)
  "PROJECT's crew closing: closed in its log, written at once.
In `agent-workspace-closing-functions'."
  (agent-workspace--log-close project))

(defun agent-workspace--log-running (buffer)
  "The running cost BUFFER's session said last (agent-shell's), or nil."
  (when (and (buffer-live-p buffer) (local-variable-p 'agent-shell--state buffer))
    (let ((cost (map-nested-elt (buffer-local-value 'agent-shell--state buffer) '(:usage :cost-amount))))
      (and (numberp cost) (> cost 0) cost))))

(defun agent-workspace--log-usage (agent buffer event)
  "AGENT's session BUFFER said EVENT (agent-shell's): its usage logged.
A turn's tokens at its end (turn-complete); its cost as its session's
running cost rises (usage-update), by what it rose (from nothing, its
first, or once it went down: a session's count started again)."
  (pcase (alist-get :event event)
    ('turn-complete
     (when-let* ((tokens (map-nested-elt event '(:data :usage :total-tokens)))
                 ((numberp tokens))
                 ((> tokens 0)))
       (agent-workspace--log-agent agent 'usage :tokens tokens)))
    ('usage-update
     (when-let* ((running (map-nested-elt event '(:data :usage :cost-amount)))
                 ((numberp running)))
       (let* ((before (gethash buffer agent-workspace--log-costs))
              (cost (if (and (numberp before) (>= running before)) (- running before) running)))
         (puthash buffer running agent-workspace--log-costs)
         (when (> cost 0)
           (agent-workspace--log-agent agent 'usage :cost (/ (round (* cost 1e6)) 1e6)
                                       :currency (map-nested-elt event '(:data :usage :cost-currency)))))))))

(defun agent-workspace--log-watch (agent buffer)
  "AGENT's session BUFFER followed: its turns' usage in its crew's log.
Its running cost as it is now its start (a session started before the
log was: what it cost before left out).  In
`agent-workspace-session-functions'."
  (puthash buffer (or (agent-workspace--log-running buffer) 0) agent-workspace--log-costs)
  (agent-shell-subscribe-to
   :shell-buffer buffer
   :on-event (lambda (event)
               (when (and (eq (agent-workspace-agent-buffer agent) buffer)
                          (memq (alist-get :event event) '(turn-complete usage-update))
                          (agent-workspace--in-crew-p agent))
                 (agent-workspace--log-usage agent buffer event)))))

;; ====== ITS DAYS ======

(defun agent-workspace--log-prune (project now)
  "PROJECT's log's entries past its days by NOW dropped, its file too.
Its lines all written first (`agent-workspace--log-flush')."
  (let ((since (agent-workspace--log-since now))
        (log (agent-workspace--log-get project)))
    (unless (plist-get log :reading)
      (agent-workspace--log-set project
                                :entries (seq-take-while (lambda (entry) (>= (plist-get entry :time) since))
                                                         (plist-get log :entries))
                                :day (agent-workspace--log-day now) :figures nil)
      (let ((file (agent-workspace--log-file project)))
        (when (file-readable-p file)
          (condition-case err
              (with-temp-buffer (agent-workspace--log-trim file since))
            (file-error (message "Agent workspace: %s not trimmed: %s" file (error-message-string err)))))))))

;; ====== ITS FIGURES ======

(defun agent-workspace--log-doing (state)
  "What an agent in STATE counts as in the hours: `work', `you' or nil.
Working in the background is work too; a hand raised waits on you; at
the desk, done, napping, stuck, asleep or gone home, nothing."
  (pcase state
    ((or 'working 'waiting) 'work)
    ('hand 'you)))

(defun agent-workspace--log-names (entries)
  "The names ENTRIES' agents (oldest first) go by now, a table.
A name to the last it was renamed to: ada, renamed bea, then cleo: ada
and bea to cleo."
  (let ((names (make-hash-table :test #'equal)))
    (dolist (entry entries)
      (when (eq (plist-get entry :kind) 'renamed)
        (let ((from (plist-get entry :from))
              (to (plist-get entry :agent)))
          (maphash (lambda (name now) (when (equal now from) (puthash name to names))) names)
          (puthash from to names))))
    names))

(defun agent-workspace--log-spread (values)
  "VALUES' (seconds) median and p90, (MEDIAN . P90); nil for none.
Between the two nearest values, as numpy's."
  (when values
    (let ((sorted (vconcat (sort (copy-sequence values) #'<))))
      (cl-flet ((at (p) (let* ((at (* p (1- (length sorted))))
                               (below (floor at))
                               (above (min (1+ below) (1- (length sorted)))))
                          (+ (aref sorted below) (* (- at below) (- (aref sorted above) (aref sorted below)))))))
        (cons (at 0.5) (at 0.9))))))

(defun agent-workspace--log-figures (entries now &optional crew)
  "The pulse's figures from a crew's log's ENTRIES (newest first) by NOW.
CREW: the agents' names now, its crew open now (else open in the log, it
closed at its last line).

A plist:
:hours, the last `agent-workspace--log-hours' hours, by role: (:columns
\(\"09\" ...) :rows ((ROLE . CELLS)...) :coordinator CELLS :you CELLS
:closed (BOOLEAN...) :since TIME), a cell for each column: (VALUE .
NAMES), nil if none.  A role's VALUE is how many of its agents were at
work on average in that hour, working or waiting on their background
work: two all hour, 2.0; one half of it, 0.5; the hour now, over what
there's been of it.  NAMES, those agents, the longest at work first.  Only
the roles that worked are rows, by name.  The coordinator's: its steps,
several at once added up, NAMES theirs (\"merge\").  YOU's: the hands
raised, NAMES whose.  CLOSED: whether the crew was closed for most of it.
A log begun since, from its first line's hour, SINCE that hour's start
\(else nil): begun at 21:40, its columns (\"21\" \"22\" ...), not hours
before it that look idle;
:hands, (:today N :week N :answered (MEDIAN . P90)): the hands raised
today and over the last 7 days, the time they took to be answered over
these (a hand ended by its crew closing, its agent stopped or stuck,
not answered);
:usage, (:today (TOKENS . COST) :roles ((ROLE TOKENS-TODAY COST-TODAY
TOKENS COST NAMES)...) :issues ((ISSUE TOKENS COST NAMES)...)
:issue-roles ((ISSUE ROLE...)...) :days ((DAY . COST)...) :currency
\"USD\"): today's, by role (today and over 7 days), per issue over 7
days (the costliest first; nil the turns on none), a day over 14 days
\(DAY \"2026-12-18\"); NAMES the agents whose turns they were, in the
order they came; ROLE..., the roles an issue's turns were done in, in
that order (\"builder\" \"reviewer\"), its agents gone or in another
role since;
:agents, each agent's, by its name now: ((NAME :state STATE :since TIME
:tokens N :cost C)...), by name.  STATE its last state line's, SINCE
when its run of that state began.  A restart doesn't start it again: the
crew opened again, its state written again the same; woken (its session
started again), back at the desk or napping as it was.  At the desk at
10:00, closed at 12:00, waking at 13:00, at the desk: since 10:00.  N
and C its usage today, nil when none."
  ;; Scaling's lines are no agent's hours, nor the crew's last sign of life.
  (let* ((chronological (reverse (seq-remove (lambda (entry) (eq (plist-get entry :kind) 'scaling)) entries)))
         (names (agent-workspace--log-names chronological))
         (name-of (lambda (name) (gethash name names name)))
         (hour-start (let ((time (decode-time now)))
                       (float-time (encode-time (list 0 0 (nth 2 time) (nth 3 time) (nth 4 time) (nth 5 time)
                                                      nil -1 nil)))))
         (start (- hour-start (* 3600 (1- agent-workspace--log-hours))))
         (today (agent-workspace--log-day-start now 0))
         (week (agent-workspace--log-day-start now 6))
         (fortnight (agent-workspace--log-day-start now 13))
         ;; The seconds in each hour, a row (a role, `coordinator', `you',
         ;; `closed') to a vector of hours, each ((NAME . SECONDS)...).
         (hours (make-hash-table :test #'equal))
         ;; What's going on: an agent to (ROW . SINCE); a step, (ISSUE .
         ;; STEP), to its start.
         (now-states (make-hash-table :test #'equal))
         (steps (make-hash-table :test #'equal))
         (open nil) (closed-since nil) (last nil)
         ;; The day a usage line is in, worked out once a day: (DAY . END).
         (day (cons nil 0))
         (hands (make-hash-table :test #'equal))
         (raised-today 0) (raised-week 0) (answers nil)
         (usage-today (cons 0 0)) (roles nil) (issues nil) (issue-roles nil) (days nil) (currency nil)
         ;; An agent's state and when its run of it began, (STATE TIME
         ;; BEFORE), BEFORE the run it was in before it was woken while
         ;; it wakes; its usage today, (TOKENS . COST): a name to each.
         (runs (make-hash-table :test #'equal))
         (spent (make-hash-table :test #'equal)))
    (cl-labels
        ((add (row name from to)
           ;; Only the hours it overlaps: most of a log is before them.
           (when (and row (< from to) (> to start))
             (let ((cells (or (gethash row hours)
                              (puthash row (make-vector agent-workspace--log-hours nil) hours))))
               (cl-loop for k from (max 0 (floor (- from start) 3600))
                        to (min (1- agent-workspace--log-hours) (floor (- to start) 3600))
                        for a = (+ start (* 3600 k))
                        for overlap = (- (min to (+ a 3600)) (max from a))
                        when (> overlap 0)
                        do (cl-incf (alist-get name (aref cells k) 0 nil #'equal) overlap)))))
         (step-over (key time)
           (when-let* ((since (gethash key steps)))
             (add 'coordinator (cdr key) since time)
             (remhash key steps)))
         ;; The crew closed at TIME: what went on over, its hands not
         ;; answered.
         (shut (time)
           (maphash (lambda (name state) (add (car state) name (cdr state) time)) now-states)
           (dolist (key (hash-table-keys steps)) (step-over key time))
           (clrhash now-states)
           (clrhash hands)
           (setq open nil closed-since time))
         (reopen (time)
           (when closed-since (add 'closed nil closed-since time))
           (setq open t closed-since nil)))
      (dolist (entry chronological)
        (let ((time (plist-get entry :time)))
          (pcase (plist-get entry :kind)
            ;; Open again without a close: Emacs stopped, closed from its
            ;; last line.
            ('open (when open (shut last))
                   (reopen time))
            ('close (shut time))
            ('state
             (unless open (reopen time))
             (let* ((name (funcall name-of (plist-get entry :agent)))
                    (state (plist-get entry :state))
                    (row (pcase (agent-workspace--log-doing state)
                           ('work (or (plist-get entry :role) "worker"))
                           ('you 'you)))
                    (before (gethash name now-states))
                    (hand (gethash name hands)))
               (let ((run (gethash name runs)))
                 (cond
                  ;; A crew opened again writes its state again: the same,
                  ;; the run it was in goes on.
                  ((eq (car run) state))
                  ;; Woken (its session started again: its crew opened
                  ;; again, a new issue) back into the state it was in: that
                  ;; run goes on.
                  ((eq (car (nth 2 run)) state) (puthash name (nth 2 run) runs))
                  (t (puthash name (list state time
                                         (pcase state
                                           ;; The run it was in, if a session
                                           ;; started comes back to it.
                                           ('waking (let ((was (or (nth 2 run) run)))
                                                      (and (memq (car was) '(desk nap)) was)))
                                           ;; At the desk as its session starts:
                                           ;; on its way back.
                                           ('desk (and (eq (car run) 'waking) (nth 2 run)))))
                              runs))))
               (when before (add (car before) name (cdr before) time))
               (puthash name (cons row time) now-states)
               (cond ((eq state 'hand)
                      (unless hand
                        (puthash name time hands)
                        (when (>= time today) (cl-incf raised-today))
                        (when (>= time week) (cl-incf raised-week))))
                     (hand
                      (remhash name hands)
                      (when (and (>= time week) (not (memq state '(asleep home stuck))))
                        (push (- time hand) answers))))))
            ('step
             (unless open (reopen time))
             (let ((key (cons (plist-get entry :issue) (plist-get entry :step))))
               (cond ((equal (format "%s" (plist-get entry :state)) "started")
                      ;; Started again without an end: from the first.
                      (unless (gethash key steps) (puthash key time steps)))
                     ;; Asked whether to stop it, as it goes on: at work still.
                     ((not (plist-get entry :running)) (step-over key time)))))
            ('usage
             (let ((tokens (or (plist-get entry :tokens) 0))
                   (cost (or (plist-get entry :cost) 0)))
               (when (plist-get entry :currency) (setq currency (plist-get entry :currency)))
               (when (>= time today)
                 (let ((name (funcall name-of (plist-get entry :agent))))
                   (puthash name (let ((was (gethash name spent '(0 . 0))))
                                   (cons (+ (car was) tokens) (+ (cdr was) cost)))
                            spent)))
               (when (>= time fortnight)
                 (when (>= time (cdr day))
                   (setq day (cons (agent-workspace--log-day time) (agent-workspace--log-day-start time -1))))
                 (let ((cell (assoc (car day) days)))
                   (if cell (setcdr cell (+ (cdr cell) cost)) (push (cons (car day) cost) days))))
               (when (>= time week)
                 (let ((cell (or (assoc (plist-get entry :issue) issues)
                                 (car (push (list (plist-get entry :issue) 0 0 nil) issues))))
                       (name (funcall name-of (plist-get entry :agent))))
                   (cl-incf (nth 1 cell) tokens)
                   (cl-incf (nth 2 cell) cost)
                   (unless (member name (nth 3 cell))
                     (setcar (nthcdr 3 cell) (append (nth 3 cell) (list name)))))
                 (let ((cell (or (assoc (plist-get entry :issue) issue-roles)
                                 (car (push (list (plist-get entry :issue)) issue-roles)))))
                   (unless (member (plist-get entry :role) (cdr cell))
                     (setcdr cell (append (cdr cell) (list (plist-get entry :role))))))
                 (let ((cell (or (assoc (plist-get entry :role) roles)
                                 (car (push (list (plist-get entry :role) 0 0 0 0 nil) roles))))
                       (name (funcall name-of (plist-get entry :agent))))
                   (cl-incf (nth 3 cell) tokens)
                   (cl-incf (nth 4 cell) cost)
                   (unless (member name (nth 5 cell))
                     (setcar (nthcdr 5 cell) (append (nth 5 cell) (list name))))
                   (when (>= time today)
                     (cl-incf (nth 1 cell) tokens)
                     (cl-incf (nth 2 cell) cost)
                     (setq usage-today (cons (+ (car usage-today) tokens) (+ (cdr usage-today) cost)))))))))
          (setq last time)))
      ;; Its crew not open now, yet open in its log (Emacs stopped): closed
      ;; from its last line.  Closed, till now.
      (when open (shut (if crew now last)))
      (when (and closed-since (< closed-since now))
        (reopen now)))
    (let* (;; The hours before its first line's: nothing logged, left out.
           (skip (if chronological
                     (min (1- agent-workspace--log-hours)
                          (max 0 (floor (- (plist-get (car chronological) :time) start) 3600)))
                   0))
           (shown (number-sequence skip (1- agent-workspace--log-hours)))
           ;; What there's been of an hour: all of it, but the one now.
           (length-of (lambda (k) (max 1.0 (min 3600.0 (- now (+ start (* 3600 k)))))))
           (seconds (lambda (row k) (when-let* ((cells (gethash row hours))) (aref cells k))))
           (cells (lambda (row)
                    (mapcar (lambda (k)
                              (when-let* ((parts (funcall seconds row k)))
                                (cons (/ (apply #'+ (mapcar #'cdr parts)) (funcall length-of k))
                                      (mapcar #'car (seq-sort-by #'cdr #'> parts)))))
                            shown))))
      (list :hours (list :columns (mapcar (lambda (k) (format-time-string "%H" (+ start (* 3600 k)))) shown)
                         :rows (cl-loop for role in (sort (seq-filter #'stringp (hash-table-keys hours)) #'string<)
                                        for row = (funcall cells role)
                                        when (seq-some #'identity row)
                                        collect (cons role row))
                         :coordinator (funcall cells 'coordinator)
                         :you (funcall cells 'you)
                         :closed (mapcar (lambda (k)
                                           (> (* 2 (or (cdar (funcall seconds 'closed k)) 0)) (funcall length-of k)))
                                         shown)
                         :since (and (> skip 0) (+ start (* 3600 skip))))
            :hands (list :today raised-today :week raised-week
                         :answered (agent-workspace--log-spread answers))
            :usage (list :today usage-today
                         :roles (seq-sort-by (lambda (row) (nth 4 row)) #'> roles)
                         :issues (seq-sort-by (lambda (row) (nth 2 row)) #'> issues)
                         :issue-roles (nreverse issue-roles)
                         :days (nreverse days)
                         :currency (or currency "USD"))
            :agents (mapcar (lambda (name)
                              (let ((run (gethash name runs))
                                    (usage (gethash name spent)))
                                (list name :state (car run) :since (nth 1 run)
                                      :tokens (car usage) :cost (cdr usage))))
                            (sort (seq-uniq (append (hash-table-keys runs) (hash-table-keys spent))) #'string<))))))

(defun agent-workspace--log-today (entries now)
  "Today's usage by NOW in a log's ENTRIES (newest first): (TOKENS . COST).
Its currency as its last says: (TOKENS COST CURRENCY)."
  (let ((today (agent-workspace--log-day-start now 0))
        (tokens 0) (cost 0) (currency nil))
    (while (and entries (>= (plist-get (car entries) :time) today))
      (let ((entry (pop entries)))
        (when (eq (plist-get entry :kind) 'usage)
          (cl-incf tokens (or (plist-get entry :tokens) 0))
          (cl-incf cost (or (plist-get entry :cost) 0))
          (setq currency (or currency (plist-get entry :currency))))))
    (list tokens cost (or currency "USD"))))

(defun agent-workspace--log-figures-of (project now crew)
  "PROJECT's log's figures by NOW (`agent-workspace--log-figures', CREW).
With :issue-times, where an issue's time goes
\(`agent-workspace--log-issue-times').
Worked out again once it has a new line, or a minute later."
  (let* ((entries (agent-workspace-log-entries project))
         (key (list (car entries) (floor now 60) crew))
         (kept (plist-get (agent-workspace--log-get project) :figures)))
    (if (equal (car kept) key)
        (cdr kept)
      (let ((figures (append (agent-workspace--log-figures entries now crew)
                             (list :issue-times (agent-workspace--log-issue-times entries now)))))
        (agent-workspace--log-set project :figures (cons key figures))
        figures))))

(provide 'agent-workspace-log)

;;; agent-workspace-log.el ends here
