;;; agent-workspace-background.el --- An agent waiting on its background work  -*- lexical-binding: t; -*-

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

;; An agent waiting on its background work.
;;
;; An agent whose turn ends with work of its own still running in the
;; background (a command, a monitor, a sub-agent: "I'll pick up from here
;; when it finishes") isn't at the desk: it waits on it, saying on what
;; ("2 commands").  It's at the desk again (or done) once none is left, and
;; working once its next turn starts: your prompt, or the task notification
;; that work sends (core.el, TURNS IT STARTS BY ITSELF).  Any kind's agent:
;; ACP says nothing of background work, so its processes say it.
;;
;; - Its commands (Bash's run_in_background, a Monitor's script, Codex's
;;   unified exec, a command left running) are processes under the agent's
;;   process (its ACP client's): each a shell running a command (zsh -lc
;;   "make test"), or, where its kind says what its commands' command lines
;;   hold (its :command-regexp in `agent-workspace-kinds'), one that holds
;;   it: Claude Code's Bash tool's shells source its shell snapshot (zsh -c
;;   source ~/.claude/shell-snapshots/snapshot-zsh-...), under its claude.
;;   What ran under it at its session's first prompt (its adapter's own,
;;   its MCP servers: noted then, by their pids) isn't counted, nor is what
;;   a command runs (its own children), nor a command that left it
;;   (reparented away).  Looked for as its turn ends, then every few
;;   seconds while it waits (3, then 10, then 30 while no waiting agent's
;;   count changes: a dev server left running): the system's processes by
;;   ps, in a process of its own (40 ms on macOS, which Emacs doesn't wait
;;   for), one for all the agents waiting, then those under each agent's.
;;   Not by their start times: Linux's, worked out from its uptime, can
;;   come before a process really started.
;; - Its sub-agents have no process: they run inside its agent.  Where its
;;   kind's adapter says whose a tool call is (its :subagent-meta:
;;   claude-agent-acp's parentToolUseId), their updates come while it
;;   rests, naming it.  One is at work from its first update after its
;;   agent's turn's end until its tool call's last update, its agent's next
;;   turn, or `agent-workspace-quiet-turn' seconds without an update.
;;   Another kind's sub-agents can't be told from its agent at work.
;;
;; - An agent that runs on another machine has no command here: its place
;;   there says how many it left running, if it can (place.el).  Asked at
;;   the same looks, it answers later; not known, it's asked again at the
;;   next, its last count kept meanwhile, or, its turn just over, AGENT not
;;   free yet.
;;
;; A folder's commands are looked for too (AT WORK IN A FOLDER), whoever's
;; they are: a worktree one still runs in isn't taken
;; (worktree-repositories.el), nor its agent removed (coordinator-agents.el).
;; What runs is listed once for all the folders, by lsof and ps in processes
;; of their own: a second or more, on a busy machine, that Emacs doesn't wait.
;;
;; Waiting, it isn't free for an issue (it's given none:
;; coordinator-dispatch.el), but a message or an event reaches it as one at the
;; desk (a prompt starts its next turn).

;;; Code:

(require 'cl-lib)
(require 'generator)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace-core)

;; session.el's and free.el's, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--agent-pid "agent-workspace-session")
(declare-function agent-workspace--place-background "agent-workspace-place")
(declare-function agent-workspace--system-processes "agent-workspace-session")
(declare-function agent-workspace--rested "agent-workspace-free")
(declare-function agent-workspace--once-rested "agent-workspace-once")
(declare-function agent-workspace--pause-rested "agent-workspace-pause")
(declare-function agent-workspace--flow-parts-none-left "agent-workspace-flow-parts")

;; ====== VARIABLES ======

(defconst agent-workspace--background-every '(3 10 30)
  "Seconds between two looks at the waiting agents' commands.
The first after a look that changed something (a waiting agent's count
of commands), the next after each look that changed nothing, the last
kept: 3, 10, then 30 for a dev server left running.")

(defconst agent-workspace--background-ps '("ps" "-A" "-o" "pid=" "-o" "ppid=")
  "The command listing the system's processes: a pid and its parent's a line.")

(defconst agent-workspace--background-shells '("sh" "bash" "zsh" "dash" "ksh" "mksh" "fish")
  "The shells an agent's commands run in: zsh -lc \"make test\".")

(defconst agent-workspace--background-shell-regexp
  (let ((space "[ \f\t\n\r\v]+") (word "[^ \f\t\n\r\v]"))
    (concat "\\`\\(?:" word "*/\\)?-?" (regexp-opt agent-workspace--background-shells)
            ;; Its options, an argument of -o's or -O's too.
            "\\(?:" space "\\(?:[-+][oO]" space word "+\\|[-+]" word "*\\)\\)*"
            space "-[a-zA-Z]*c[a-zA-Z]*\\(?:" space "\\|\\'\\)"))
  "What the command line of a shell running a command matches.
Not a script's shell's (\"sh run.sh\"), nor an interactive one's.")

(defvar-local agent-workspace--background-own nil
  "In an agent's session: what ran under its agent at its first prompt.
Under its agent's process: its adapter's own processes and its MCP
servers, never a command of its.  (:pids ((PID . START)...)), START a
process's start time (nil if not known); (:pending t) while they're
looked for; nil before its first prompt.")

(defconst agent-workspace--background-same-start 2
  "Seconds a pid's start times may differ by and be one process's.
Linux's are worked out from its uptime, a little off from one look to
the next; another process given the pid again started later.")

(defconst agent-workspace--background-start-slack 0.01
  "Seconds a process's start time may be late by.
Linux's is worked out from two times in 1/100 s, each rounded down.")

(defvar agent-workspace--background (make-hash-table :test #'eq :weakness 'key)
  "The agents whose background work is followed, to a plist.

The agents whose background work is followed (its look at its turn's
end running, or waiting), to a plist: :commands (how many of its
commands run), :subagents (its sub-agents at work, (ID . HEARD) each:
their tool call's id, when last heard from, a `float-time'), :after (its
state once none is left: desk or done), :said (what its words said,
last), :since (when it began waiting on it, a `float-time'), :look (the
listing it's counted from, running; `next' while it asks for one:
`agent-workspace--background-run').")

(defvar agent-workspace--background-listing nil
  "The listing of the system's processes the agents' looks share.
Its ps's process, running (`agent-workspace--background-list'), or nil.")

(defvar agent-workspace--background-timer nil
  "The timer of the followed agents' next look, or nil.")

(defvar agent-workspace--background-step 0
  "How many looks in a row changed nothing for the waiting agents.
Its place in `agent-workspace--background-every' (the last's beyond).")

(defvar agent-workspace--background-stepped nil
  "Non-nil once `agent-workspace--background-step' went on for this look.
The agents here are counted at once, each one elsewhere on its own.")

;; ====== WHAT IT WAITS ON ======

(defun agent-workspace--background-p (agent)
  "Non-nil if AGENT's background work is followed:
it waits on it, or its look at its turn's end runs (not free yet)."
  (and (gethash agent agent-workspace--background) t))

(defun agent-workspace--background-since (agent)
  "When AGENT began waiting on its background work, a `float-time'.
nil if it isn't waiting: at work, at rest, or its turn's end's look
running.  Its next turn ends its wait; waiting after that, anew."
  (and (eq (agent-workspace-agent-state agent) 'waiting)
       (plist-get (gethash agent agent-workspace--background) :since)))

(defun agent-workspace--background-words (agent)
  "What AGENT waits on, in words:
\"2 commands\", \"1 sub-agent\", \"1 command, 2 sub-agents\"."
  (let* ((entry (gethash agent agent-workspace--background))
         (commands (or (plist-get entry :commands) 0))
         (subagents (length (plist-get entry :subagents))))
    (or (string-join (delq nil (list (and (> commands 0)
                                          (format "%d command%s" commands (if (= commands 1) "" "s")))
                                     (and (> subagents 0)
                                          (format "%d sub-agent%s" subagents (if (= subagents 1) "" "s")))))
                     ", ")
        "")))

(defun agent-workspace-background-commands (project)
  "How many commands PROJECT's crew's agents left running, and wait on.
Two agents, one waiting on `make test' and one on two sub-agents: 1.  As
last counted, for no listing of processes: an agent at work isn't counted,
nor what it runs in its turn."
  (cl-loop for agent in (agent-workspace-agents project)
           when (eq (agent-workspace-agent-state agent) 'waiting)
           sum (or (plist-get (gethash agent agent-workspace--background) :commands) 0)))

(defun agent-workspace--process-args (attributes)
  "The command line in ATTRIBUTES, a process's `process-attributes'.
As the process has it, \"\" if not known.  Where Emacs reads it from
/proc (Linux), it puts a backslash before each space and backslash of an
argument: \"ssh:\\ /home/you/.ssh/sockets/git@github.com:22\\ [mux]\".
Taken out, it reads as on macOS: \"ssh: /home/you/...:22 [mux]\"."
  (let ((args (or (alist-get 'args attributes) "")))
    (if (memq system-type '(gnu/linux android cygwin))
        (replace-regexp-in-string "\\\\\\([\\ \t\n\v\f\r]\\)" "\\1" args)
      args)))

(defun agent-workspace--background-shell-command-p (args)
  "Non-nil if ARGS, a process's command line, is a shell running a command.
\"zsh -lc make test\", \"/bin/bash -c ...\", \"-zsh -c -l ...\", \"bash
-O extglob -c ...\", \"zsh +o nomatch -c ...\": see
`agent-workspace--background-shell-regexp'."
  (let ((case-fold-search nil))
    (string-match-p agent-workspace--background-shell-regexp args)))

(defun agent-workspace-kind-command-regexp (kind)
  "What the command line of a command that KIND's agents run matches.
A regexp, upper and lower case told apart: its :command-regexp in
`agent-workspace-kinds' (Claude Code's shell snapshot), else one of a
shell running a command (\"zsh -lc make test\").  For a package that
counts an agent's commands where Emacs can't, on another machine."
  (or (agent-workspace--kind-get kind :command-regexp)
      agent-workspace--background-shell-regexp))

(defun agent-workspace--background-own-p (agent pid attributes)
  "Non-nil if the process PID ran under AGENT's at its first prompt.
ATTRIBUTES is its `process-attributes'.  The same pid, its start time
within `agent-workspace--background-same-start' seconds of the one noted
then (`agent-workspace--background-own'): not another process given it
again."
  (when-let* ((buffer (agent-workspace-agent-buffer agent))
              ((buffer-live-p buffer))
              (known (assq pid (plist-get (buffer-local-value 'agent-workspace--background-own buffer) :pids))))
    (let ((start (alist-get 'start attributes)))
      (or (null start) (null (cdr known))
          (< (abs (float-time (time-subtract start (cdr known)))) agent-workspace--background-same-start)))))

(defun agent-workspace--background-command-p (agent pid attributes)
  "Non-nil if the process PID is a command of AGENT's.
ATTRIBUTES is its `process-attributes'.  It runs (not a zombie), didn't
run under AGENT's at its first prompt (`agent-workspace--background-own-p'),
and its command line is one of its kind's commands'
\(`agent-workspace-kind-command-regexp')."
  (let ((args (agent-workspace--process-args attributes))
        (case-fold-search nil))
    (and (not (member (alist-get 'state attributes) '("Z" "X")))
         (not (agent-workspace--background-own-p agent pid attributes))
         (string-match-p (agent-workspace-kind-command-regexp (agent-workspace-agent-kind agent)) args))))

(defun agent-workspace--background-children (text)
  "TEXT, ps's lines (a pid, then its parent's): each pid's children's.
A hash table of a pid to its children's pids."
  (let ((children (make-hash-table)))
    (dolist (line (split-string text "\n" t))
      (pcase (split-string line)
        ((and `(,pid ,parent . ,_)
              (guard (string-match-p "\\`[0-9]+\\'" pid))
              (guard (string-match-p "\\`[0-9]+\\'" parent)))
         (push (string-to-number pid) (gethash (string-to-number parent) children)))))
    children))

(defun agent-workspace--background-count (agent pid children)
  "How many of AGENT's commands run under PID, its agent's process.
CHILDREN: each pid's children's (`agent-workspace--background-children').
A command found isn't looked into: what runs under it is its own."
  (let ((count 0)
        (queue (gethash pid children))
        (seen nil))
    (while queue
      (let ((child (pop queue)))
        (unless (memq child seen)
          (push child seen)
          (when-let* ((attributes (process-attributes child)))
            (if (agent-workspace--background-command-p agent child attributes)
                (cl-incf count)
              (setq queue (append (gethash child children) queue)))))))
    count))

(defun agent-workspace--background-under (pid children &optional before)
  "What runs under PID, at any depth: ((PID . START)...).
START its start time, nil if not known.  CHILDREN: each pid's
children's (`agent-workspace--background-children').  BEFORE, a time: one
known to have started after it is left out, and what runs under it."
  (let ((queue (gethash pid children))
        (seen nil)
        (under nil))
    (while queue
      (let ((child (pop queue)))
        (unless (memq child seen)
          (push child seen)
          (let ((start (alist-get 'start (process-attributes child))))
            (unless (and before start (> (float-time (time-subtract start before)) agent-workspace--background-start-slack))
              (push (cons child start) under)
              (setq queue (append (gethash child children) queue)))))))
    under))

(defun agent-workspace--background-list (callback)
  "The system's processes listed by ps, in a process of its own.
CALLBACK called with that process and each pid's children's
\(`agent-workspace--background-children'; nil if it printed nothing)
once it ended.  Return the process."
  (let ((default-directory temporary-file-directory))
    (make-process
     :name "agent-workspace-background"
     :buffer (generate-new-buffer " *agent-workspace-background*")
     :command agent-workspace--background-ps
     :connection-type 'pipe
     :noquery t
     :sentinel (lambda (process _event)
                 (unless (process-live-p process)
                   (let ((buffer (process-buffer process)))
                     (unwind-protect
                         (funcall callback process
                                  (and (buffer-live-p buffer)
                                       (agent-workspace--background-children
                                        (with-current-buffer buffer (buffer-string)))))
                       (when (buffer-live-p buffer)
                         (kill-buffer buffer)))))))))

(defun agent-workspace--background-prompted (agent)
  "AGENT's session got a prompt: if its first, what runs under its agent noted.
Its agent's process's, at any depth, by ps in the background
\(`agent-workspace--background-own'): never a command of its, though it
may start one before ps has listed them.  Called by core.el at
input-submitted."
  (when-let* ((buffer (agent-workspace-agent-buffer agent))
              ((buffer-live-p buffer))
              ((not (buffer-local-value 'agent-workspace--background-own buffer))))
    (let ((pid (agent-workspace--agent-pid agent))
          (prompted (current-time)))
      (with-current-buffer buffer
        (setq agent-workspace--background-own
              (if (and pid (executable-find (car agent-workspace--background-ps)))
                  (list :pending t)
                (list :pids nil))))
      (when (plist-get (buffer-local-value 'agent-workspace--background-own buffer) :pending)
        (agent-workspace--background-list
         (lambda (_process children)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (setq agent-workspace--background-own
                     (list :pids (and children (agent-workspace--background-under pid children prompted))))))))))))

(defun agent-workspace--background-own-pending-p (agent)
  "Non-nil while what ran under AGENT's process at its first prompt is sought."
  (when-let* ((buffer (agent-workspace-agent-buffer agent))
              ((buffer-live-p buffer)))
    (plist-get (buffer-local-value 'agent-workspace--background-own buffer) :pending)))

;; ====== AT WORK IN A FOLDER ======

(defconst agent-workspace--at-work-ps '("ps" "-A" "-ww" "-o" "pid=" "-o" "ppid=" "-o" "args=")
  "The command listing the system's processes.
A pid, its parent's and its command line a line.")

(defconst agent-workspace--at-work-tries 5
  "How many times the system's processes are asked for, while it lists none.
macOS fails to list them now and then, while many start.")

(defun agent-workspace--at-work-read (text)
  "What runs, from TEXT, `agent-workspace--at-work-ps''s lines: a plist.
:pids, every process's; :children, a hash table of a pid to its
children's, as `agent-workspace--background-children' has it; :shells, the
pids of the shells running a command
\(`agent-workspace--background-shell-command-p').  nil for no process."
  (let ((children (make-hash-table))
        pids shells)
    (dolist (line (split-string text "\n" t))
      (when (string-match "\\` *\\([0-9]+\\) +\\([0-9]+\\) +\\(.*\\)" line)
        (let ((pid (string-to-number (match-string 1 line)))
              (parent (string-to-number (match-string 2 line)))
              (args (match-string 3 line)))
          (push pid pids)
          (push pid (gethash parent children))
          (when (agent-workspace--background-shell-command-p args)
            (push pid shells)))))
    (when pids
      (list :pids pids :shells shells :children children))))

(defun agent-workspace--at-work-proc ()
  "The system's processes as `agent-workspace--at-work-ps' prints them.
Read by Emacs from /proc, quickly: for a Linux without that ps."
  (mapconcat (lambda (pid)
               (if-let* ((attributes (process-attributes pid)))
                   (format "%d %d %s\n" pid (or (alist-get 'ppid attributes) 0)
                           (string-replace "\n" " " (agent-workspace--process-args attributes)))
                 ""))
             (agent-workspace--system-processes)))

(defun agent-workspace--proc-folders (pids)
  "The folder each of PIDS works in, from /proc: ((PID . DIR)...)."
  (cl-loop for pid in pids
           for dir = (file-symlink-p (format "/proc/%d/cwd" pid))
           when dir collect (cons pid dir)))

(defun agent-workspace--lsof-folders (text)
  "The folder each process works in, from TEXT, lsof's: ((PID . DIR)...)."
  (let (pid folders)
    (dolist (line (split-string text "\n" t))
      (cond ((string-match-p "\\`p[0-9]+\\'" line) (setq pid (string-to-number (substring line 1))))
            ((and pid (string-prefix-p "n/" line)) (push (cons pid (substring line 1)) folders))))
    folders))

(iter-defun agent-workspace--at-work-steps ()
  "The steps listing what runs, for `agent-workspace--folder-command'.
Run as git's are (`agent-workspace--git-go'), for any number of folders.
They return a plist, `agent-workspace--at-work-read''s with :folders, the
folder each process works in, its true name: ((PID . DIR)...), from /proc
where there's one (Linux), else lsof's (macOS), your own processes'.  A
user error when either isn't known."
  (let ((proc (file-directory-p "/proc/self"))
        (tries agent-workspace--at-work-tries)
        folders listed)
    ;; The folders first: what a session starts in between is in the listing,
    ;; known as its own.
    (unless proc
      ;; /usr/sbin, where macOS has it, may not be on Emacs's path.
      (let ((lsof (let ((exec-path (append exec-path '("/usr/sbin")))) (executable-find "lsof"))))
        (unless lsof
          (user-error "What runs in its worktree is unknown: there's no lsof"))
        (pcase-let ((`(,status . ,output)
                     (iter-yield (list :program lsof "-w" "-S" "2" "-a" "-u" (number-to-string (user-uid))
                                       "-d" "cwd" "-Fpn"))))
          ;; 1 too, once a process ended meanwhile.
          (setq folders (and (memql status '(0 1)) (agent-workspace--lsof-folders output)))
          (unless folders
            (user-error "What runs in its worktree is unknown: lsof lists no folder")))))
    (while (and (not listed) (> tries 0) (executable-find (car agent-workspace--at-work-ps)))
      (setq tries (1- tries))
      (pcase-let ((`(,status . ,output) (iter-yield (cons :program agent-workspace--at-work-ps))))
        (setq listed (and (eql status 0) (agent-workspace--at-work-read output)))))
    (when (and proc (not listed))
      (setq listed (agent-workspace--at-work-read (agent-workspace--at-work-proc))))
    (unless listed
      (user-error "What runs in its worktree is unknown: the system lists no process"))
    (append (list :folders (if proc (agent-workspace--proc-folders (plist-get listed :pids)) folders))
            listed)))

(defun agent-workspace--idle-shell-p (args)
  "Non-nil if ARGS, a process's command line, is a shell given nothing to run.
\"-zsh\", \"/bin/bash -i\": a terminal's; not \"sh run.sh\"."
  (pcase-let ((`(,program . ,words) (split-string args)))
    (and program
         (member (string-remove-prefix "-" (file-name-nondirectory program)) agent-workspace--background-shells)
         (seq-every-p (lambda (word) (string-prefix-p "-" word)) words))))

(defun agent-workspace--shared-ssh-p (args)
  "Non-nil if ARGS, a process's command line, is a shared connection's `ssh'.
\"ssh: /home/you/.ssh/sockets/git@github.com:22 [mux]\": what ssh calls
itself, left in the background by ControlPersist for the next ones to
share.  It stays in the folder of the command that opened it (a git
fetch, over by then), for minutes, doing nothing there."
  (string-match-p "\\`ssh: .+ \\[mux\\]" args))

(defun agent-workspace--folder-command (dir at-work &optional but)
  "A command at work in the folder DIR, in words, or nil.
\"process 4242: make test\": a process whose folder is DIR or one in it
\(not a terminal's shell, idle, nor a shared connection's ssh), or a
shell running a command that names DIR (\"zsh -c git -C ~/dev/ui gc\").
AT-WORK: what runs, just listed (`agent-workspace--at-work-steps').  BUT:
the pids of those not counted.  Only those it may be are looked at again:
one over since isn't at work."
  (let* ((folder (file-name-as-directory (file-truename dir)))
         (named (concat (regexp-opt (delete-dups (mapcar #'directory-file-name
                                                         (list folder (expand-file-name dir)
                                                               (abbreviate-file-name (expand-file-name dir))))))
                        "\\(?:[^[:alnum:]_.-]\\|\\'\\)"))
         (inside (seq-keep (lambda (process)
                             (and (string-prefix-p folder (file-name-as-directory (cdr process))) (car process)))
                           (plist-get at-work :folders))))
    (cl-loop for pid in (seq-difference (seq-union inside (plist-get at-work :shells)) (cons (emacs-pid) but))
             for attributes = (process-attributes pid)
             for args = (agent-workspace--process-args attributes)
             when (and attributes
                       (not (member (alist-get 'state attributes) '("Z" "X")))
                       (if (memq pid inside)
                           (not (or (agent-workspace--idle-shell-p args)
                                    (agent-workspace--shared-ssh-p args)))
                         (and (agent-workspace--background-shell-command-p args)
                              (string-match-p named args))))
             return (format "process %d: %s" pid (truncate-string-to-width args 60 nil nil "...")))))

;; ====== FOLLOWED ======

(defun agent-workspace--background-turn-end (agent)
  "AGENT's turn is over, it rests (at the desk, done):
its commands still running looked for, in the background; any, it waits
on them.  Called by `agent-workspace--turn-over'."
  (when (and (memq (agent-workspace-agent-state agent) '(desk done))
             (or (agent-workspace--place-background agent)
                 (executable-find (car agent-workspace--background-ps))))
    (agent-workspace--background-forget agent)
    (puthash agent (list :commands 0 :subagents nil) agent-workspace--background)
    (agent-workspace--background-look agent)))

(defun agent-workspace--background-look (agent)
  "AGENT's commands looked for, in the background.
It asks for the next listing of the system's processes, which the
other agents asking share (`agent-workspace--background-run')."
  (when-let* ((entry (gethash agent agent-workspace--background)))
    (plist-put entry :look 'next)
    (agent-workspace--background-run)))

(defun agent-workspace--background-run ()
  "The followed agents asking for a look (:look `next') looked at.

The followed agents asking for a look (:look `next') looked at: one
listing of the system's processes for all of them, ps in a process of
its own (`agent-workspace--background-list'), once none runs (one
started before an agent asked could miss a command it had just
started).  An agent whose process is gone: none.  One whose first
prompt's processes are still sought: asked again in a tenth of a
second.  One elsewhere: its place asked
\(`agent-workspace--background-ask').  Then the next look to come, if none
is."
  (unless agent-workspace--background-listing
    (let ((asking nil)
          (elsewhere nil)
          (gone nil)
          (pending nil))
      (maphash (lambda (agent entry)
                 (when (eq (plist-get entry :look) 'next)
                   (cond ((not (agent-workspace--agent-pid agent)) (push agent gone))
                         ((agent-workspace--place-background agent) (push agent elsewhere))
                         ((agent-workspace--background-own-pending-p agent) (setq pending t))
                         (t (push entry asking)))))
               agent-workspace--background)
      (when asking
        (setq agent-workspace--background-listing
              (agent-workspace--background-list #'agent-workspace--background-listed))
        (dolist (entry asking)
          (plist-put entry :look agent-workspace--background-listing)))
      (when pending
        (when agent-workspace--background-timer
          (cancel-timer agent-workspace--background-timer))
        (setq agent-workspace--background-timer
              (run-at-time 0.1 nil #'agent-workspace--background-tick nil)))
      (dolist (agent elsewhere)
        (agent-workspace--background-ask agent))
      (dolist (agent gone)
        (when-let* ((entry (gethash agent agent-workspace--background)))
          (plist-put entry :look nil)
          (agent-workspace--background-counted agent 0)))))
  (agent-workspace--background-soon))

(defun agent-workspace--background-ask (agent)
  "AGENT's place on another machine asked how many commands it left running.
It answers now or later; not a number, or an error: not known, asked again
at the next look.  An answer to a look that's over isn't heeded."
  (when-let* ((entry (gethash agent agent-workspace--background))
              (count (agent-workspace--place-background agent))
              (look (list 'elsewhere)))
    (plist-put entry :look look)
    (condition-case err
        (funcall count
                 (lambda (commands)
                   (when (and (eq entry (gethash agent agent-workspace--background))
                              (eq look (plist-get entry :look)))
                     (plist-put entry :look nil)
                     (when (natnump commands)
                       (agent-workspace--background-pace (list (cons agent commands)))
                       (agent-workspace--background-counted agent commands))
                     (agent-workspace--background-soon))))
      (error
       (plist-put entry :look nil)
       (message "%s's commands on another machine aren't known: %s" (agent-workspace-agent-name agent)
                (error-message-string err))))))

(defun agent-workspace--background-pace (counts)
  "When to look next, by COUNTS, (AGENT . COMMANDS) each, just counted.
One changed: soon (the first of `agent-workspace--background-every'); none
of a waiting agent's: a little later than the last."
  (cond
   ((seq-some (lambda (count)
                (/= (cdr count) (plist-get (gethash (car count) agent-workspace--background) :commands)))
              counts)
    (setq agent-workspace--background-step 0
          agent-workspace--background-stepped t)
    (when agent-workspace--background-timer
      (cancel-timer agent-workspace--background-timer)
      (setq agent-workspace--background-timer nil)))
   ((and (not agent-workspace--background-stepped)
         (seq-some (lambda (count) (eq (agent-workspace-agent-state (car count)) 'waiting)) counts))
    (setq agent-workspace--background-stepped t
          agent-workspace--background-step
          (min (1+ agent-workspace--background-step)
               (1- (length agent-workspace--background-every)))))))

(defun agent-workspace--background-listed (process children)
  "The agents' listing, PROCESS, ended: those it was for counted.

The agents' listing, PROCESS, ended: the commands of those it was for
counted under their agent's process.  CHILDREN: each pid's children's,
as ps listed them (nil: none).  Then those that asked meanwhile looked at."
  (when (eq process agent-workspace--background-listing)
    (setq agent-workspace--background-listing nil)
    (let ((counts nil))
      (maphash (lambda (agent entry)
                 (when (eq (plist-get entry :look) process)
                   (push (cons agent (if-let* ((children)
                                               (pid (agent-workspace--agent-pid agent)))
                                         (agent-workspace--background-count agent pid children)
                                       0))
                         counts)))
               agent-workspace--background)
      (agent-workspace--background-pace counts)
      (pcase-dolist (`(,agent . ,commands) counts)
        (when-let* ((entry (gethash agent agent-workspace--background)))
          (plist-put entry :look nil)
          (agent-workspace--background-counted agent commands))))
    (agent-workspace--background-run)))

(defun agent-workspace--background-tick (everyone)
  "The followed agents' next look's time: those asking looked at.
EVERYONE non-nil: every followed agent asks
\(`agent-workspace--background-run'), unless a listing still runs."
  (setq agent-workspace--background-timer nil
        agent-workspace--background-stepped nil)
  ;; Those it isn't for, asking now, would be listed apart from the others
  ;; from then on: the next look, set as it ends, is everyone's.
  (when (and everyone (not agent-workspace--background-listing))
    (dolist (entry (hash-table-values agent-workspace--background))
      (unless (plist-get entry :look)
        (plist-put entry :look 'next))))
  (agent-workspace--background-run))

(defun agent-workspace--background-counted (agent commands)
  "AGENT's COMMANDS counted (how many of them run).
It waits while any of them or of its sub-agents is at work."
  (when-let* ((entry (gethash agent agent-workspace--background)))
    (plist-put entry :commands commands)
    (when (zerop commands)
      (agent-workspace--flow-parts-none-left agent))
    (agent-workspace--background-update agent)))

(defun agent-workspace--background-subagent (agent event)
  "The id of AGENT's sub-agent EVENT, an update of its session, is of.

The id of AGENT's sub-agent EVENT, an update of its session, is of (its
tool call's, at its kind's :subagent-meta: claude-agent-acp's
parentToolUseId), or nil.  An update of a followed sub-agent's tool call
itself (its end) needn't name it."
  (let ((data (alist-get :data event)))
    (or (agent-workspace--meta-get (alist-get :meta data)
                                   (agent-workspace--kind-get (agent-workspace-agent-kind agent) :subagent-meta))
        (when-let* ((id (alist-get :tool-call-id data))
                    ((assoc id (plist-get (gethash agent agent-workspace--background) :subagents))))
          id))))

(defun agent-workspace--background-heard (agent event)
  "AGENT's session sent EVENT (an update), as it rests.

AGENT's session sent EVENT (an update), as it rests (at the desk, done,
napping, waiting), not late after its turn's end: one of its sub-agents'
\(`agent-workspace--background-subagent'), it waits on it, until its
tool call's last update (completed, failed).  Non-nil if EVENT is a
sub-agent's: not its agent at work.  Only for a kind whose adapter says
whose (its :subagent-meta)."
  (when-let* (((agent-workspace--kind-get (agent-workspace-agent-kind agent) :subagent-meta))
              ((memq (agent-workspace-agent-state agent) '(desk done nap waiting)))
              ((>= (- (float-time) (gethash agent agent-workspace--turn-ends 0))
                   agent-workspace--turn-late))
              (id (agent-workspace--background-subagent agent event)))
    (let* ((entry (or (gethash agent agent-workspace--background)
                      (puthash agent (list :commands 0 :subagents nil) agent-workspace--background)))
           (data (alist-get :data event))
           (over (and (equal (alist-get :tool-call-id data) id)
                      (member (alist-get :status (alist-get :tool-call data)) '("completed" "failed"))))
           (others (seq-remove (lambda (subagent) (equal (car subagent) id)) (plist-get entry :subagents))))
      (plist-put entry :subagents (if over others (cons (cons id (float-time)) others)))
      (agent-workspace--background-update agent)
      t)))

(defun agent-workspace--background-update (agent)
  "AGENT's background work as now known.

AGENT's background work as now known (its sub-agents quiet
`agent-workspace-quiet-turn' seconds no longer at work): at rest with
some of it at work, it waits on it, looked at again in a few seconds;
waiting, said again if its counts changed; none left, no longer
followed, and back at the desk (or done, if you haven't looked since its
turn's end).  Its look at its turn's end finding none: the coordinator
looks for its next issue, and an issue you gave it meanwhile gets its
fresh session (both waited for that look: `agent-workspace--rested');
made for one job, it's reminded of it, or leaves; its crew paused, it sleeps."
  (when-let* ((entry (gethash agent agent-workspace--background)))
    (plist-put entry :subagents
               (seq-filter (lambda (subagent) (< (- (float-time) (cdr subagent)) agent-workspace-quiet-turn))
                           (plist-get entry :subagents)))
    (let ((state (agent-workspace-agent-state agent))
          (words (agent-workspace--background-words agent)))
      (cond
       ((and (string-empty-p words) (eq state 'waiting))
        (agent-workspace--background-forget agent)
        (agent-workspace--set-state agent (or (plist-get entry :after) 'desk)))
       ((string-empty-p words)
        (agent-workspace--background-forget agent)
        (when (memq state '(desk done))
          (agent-workspace--rested agent)
          (agent-workspace--once-rested agent)
          (agent-workspace--pause-rested agent)))
       ((eq state 'waiting)
        (unless (equal words (plist-get entry :said))
          (plist-put entry :said words)
          (agent-workspace--changed agent 'state))
        (agent-workspace--background-soon))
       ((memq state '(desk done nap))
        (plist-put entry :after (if (eq state 'done) 'done 'desk))
        (plist-put entry :said words)
        ;; Before its state: the hooks that state calls may ask it.
        (plist-put entry :since (float-time))
        (agent-workspace--set-state agent 'waiting)
        (agent-workspace--background-soon))
       (t (agent-workspace--background-forget agent))))))

(defun agent-workspace--background-soon ()
  "The followed agents looked at again in a few seconds, all at once.

The followed agents looked at again in a few seconds, all at once: in
the seconds of `agent-workspace--background-every' at
`agent-workspace--background-step', unless a look is running or to
come, or none is followed."
  (unless (or agent-workspace--background-timer
              agent-workspace--background-listing
              (zerop (hash-table-count agent-workspace--background)))
    (setq agent-workspace--background-timer
          (run-at-time (nth (min agent-workspace--background-step
                                 (1- (length agent-workspace--background-every)))
                            agent-workspace--background-every)
                       nil #'agent-workspace--background-tick t))))

(defun agent-workspace--background-forget (agent)
  "AGENT's background work no longer followed.
None left followed: no look to come, the next agent followed looked at
soon again.  A listing running ends unheeded (others' might share it)."
  (when (gethash agent agent-workspace--background)
    (remhash agent agent-workspace--background)
    (when (zerop (hash-table-count agent-workspace--background))
      (when agent-workspace--background-timer
        (cancel-timer agent-workspace--background-timer)
        (setq agent-workspace--background-timer nil))
      (setq agent-workspace--background-step 0))))

(defun agent-workspace--background-seen (agent)
  "You looked at AGENT, waiting: once none of its work is left, at the desk."
  (when-let* ((entry (gethash agent agent-workspace--background)))
    (plist-put entry :after 'desk)))

(defun agent-workspace--background-state-h (agent _old new)
  "AGENT now in NEW: no longer at rest, its background work not followed.

AGENT now in NEW: no longer at rest (working, its hand raised, stuck,
asleep...), its background work no longer followed (its next turn's end
looks again).  In `agent-workspace-state-change-functions'."
  (unless (memq new '(desk done nap waiting))
    (agent-workspace--background-forget agent)))

(provide 'agent-workspace-background)

;;; agent-workspace-background.el ends here
