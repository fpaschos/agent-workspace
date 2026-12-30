;;; agent-workspace-place.el --- An agent that runs on another machine  -*- lexical-binding: t; -*-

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

;; An agent that runs on another machine: its role says runs-on: LABEL.
;;
;; Nothing here knows of machines.  An extension prepares the agent's place
;; (`agent-workspace-agent-runs-on-function') and answers later with a command
;; that carries the agent's program there, and which folder there each folder
;; here is.  The agent is `waking' until then (session.el, as while bd is
;; asked), and its session starts with that place:
;;
;; - its program is run by that command, a process of Emacs's as any agent's;
;; - each folder here is the one there in its session's folder, in what it's
;;   told as it starts, in its role's rules, and in each message it's sent;
;; - it gets no MCP server that's a command here, and isn't offered to read
;;   and write files through Emacs.
;;
;; All of it is its session's alone: set in its buffer, as its client is made.
;; An agent with no place prepared is stuck, and says why: it never runs here
;; instead.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--rest-follow "agent-workspace-worktree")
(declare-function agent-workspace-roles-left-out "agent-workspace-roles")
(declare-function agent-workspace--role-files "agent-workspace-roles")
(declare-function agent-workspace--rule-parse "agent-workspace-session")
(declare-function agent-workspace--start "agent-workspace-session")
(declare-function agent-workspace--start-asked-end "agent-workspace-session")
(declare-function agent-workspace--start-failed "agent-workspace-session")
(declare-function agent-workspace--start-wait "agent-workspace-session")
(declare-function agent-workspace--worktree-for-session "agent-workspace-worktree")

(defvar agent-shell-command-prefix)
(defvar agent-shell-mcp-servers)
(defvar agent-shell-path-resolver-function)
(defvar agent-shell-text-file-capabilities)

(defvar agent-workspace-agent-runs-on-function nil
  "How an agent runs on another machine: a function, or nil.
For an agent whose role has a runs-on:.  Called as its session is about to
start, its worktree there, with the agent, the label that the machine must
have, and ANSWER, a function to call once, now or later, with the agent's
place there, a plist:

  (:command (\"ssh\" \"box\" \"carry\" \"ada\")
   :folders ((\"/Users/you/demo/\" . \"/home/you/demo/\"))
   :background-commands FUNCTION
   :ended FUNCTION)

:command starts the agent's program there: the program and its arguments
are added at its end, and it's run here, with the agent's environment, its
input and output the agent's.  :folders says which folder there each folder
here is, full paths both: one that isn't named is the same there.
:background-commands, if given, is called with a function to call with how
many commands the agent left running there, or nil while that isn't known.
:ended, if given, is called with nothing once the agent's program ended by
itself, twice maybe: it returns why, in words, or nil if it can't say.

Or with a string: why it can't run there.  The agent is stuck then, saying
so, as it is on an error, or with no function here.  It never runs here
instead.

It may return a function of no argument, called if the place isn't needed
any more before the session starts in it: the agent put to sleep, killed,
or started again.")

(defvar agent-workspace--place nil
  "The place of the agent whose session starts, while it does, or nil: here.
As `agent-workspace-agent-runs-on-function' answered it, with its :for
\(`agent-workspace--place-for').")

(defvar-local agent-workspace--session-place nil
  "In the session of an agent that runs on another machine: its place.")

;; ====== PREPARED ======

(defun agent-workspace--place-label (agent)
  "The label of the machine AGENT's sessions run on, its role's, or nil: here.
\"?\" if its role's file was left out for an error, and has a runs-on:."
  (if (agent-workspace--place-broken agent)
      "?"
    (plist-get (agent-workspace-role agent) :runs-on)))

(defun agent-workspace--place-broken (agent)
  "Why the file of AGENT's role was left out, if it has a runs-on:, or nil.
AGENT has the role that the file replaces then, a starter's, or one with
nothing of its own: it would run here."
  (when-let* ((name (agent-workspace-agent-role agent))
              (project (agent-workspace-agent-project agent))
              (left (seq-filter (lambda (out) (equal (car out) name)) (agent-workspace-roles-left-out project))))
    (let* ((files (mapcar #'cdr (agent-workspace--role-files project)))
           ;; The files after its role's: they would replace it.
           (later (cdr (or (member (plist-get (agent-workspace-role agent) :file) files) (cons nil files)))))
      (cl-loop for (_ . out) in left
               for file = (plist-get out :file)
               when (and (member file later) (file-readable-p file)
                         (with-temp-buffer
                           (insert-file-contents file)
                           (re-search-forward "^runs-on:" nil t)))
               return (plist-get out :message)))))

(defun agent-workspace--place-for (agent)
  "What AGENT's place is prepared for: another, and it's prepared again."
  (list agent (agent-workspace--place-label agent) (agent-workspace-agent-name agent) (agent-workspace-agent-kind agent)
        (agent-workspace-agent-worktree agent) (agent-workspace-agent-branch agent)
        (agent-workspace-agent-issue agent)))

(defun agent-workspace--place-asks-p (agent)
  "Non-nil if AGENT's session, starting, needs its place prepared first."
  (and (agent-workspace--place-label agent)
       (not (equal (plist-get agent-workspace--place :for) (agent-workspace--place-for agent)))))

(defun agent-workspace--place-wrong (said)
  "Why SAID, an extension's answer, is no place, in words, or nil if it's one."
  (cond
   ((stringp said) (if (string-blank-p said) "no machine can run it" said))
   ((not (and (plistp said) (plist-get said :command))) (format "its place there isn't known: %S" said))
   ((not (and (listp (plist-get said :command)) (seq-every-p #'stringp (plist-get said :command))))
    (format "the command that starts it there isn't a list of strings: %S" (plist-get said :command)))
   ((seq-find (lambda (folder)
                (not (and (consp folder)
                          (seq-every-p (lambda (path) (and (stringp path) (file-name-absolute-p path)
                                                           (not (string-prefix-p "~" path))
                                                           (not (equal (directory-file-name path) "/"))))
                                       (list (car folder) (cdr folder))))))
              (plist-get said :folders))
    (format "its folders there aren't pairs of full paths: %S" (plist-get said :folders)))))

(defun agent-workspace--place-none (agent label)
  "Why no place with LABEL can even be asked for, for AGENT, or nil: it can."
  (let ((broken (agent-workspace--place-broken agent)))
    (cond (broken (format "its role's file has an error: %s" broken))
          ((not agent-workspace-agent-runs-on-function)
           (format "it runs on a machine with the label %s, and nothing in this Emacs runs an agent on another \
machine: load agent-workspace-remote" label)))))

(defun agent-workspace--place-ask (agent)
  "AGENT's session started once its place on another machine is prepared.
Its old one stopped, AGENT `waking'.  Its worktree is made ready first, as
for any session: what the extension finds there is what AGENT starts on.
No place: AGENT stuck, saying why."
  (let ((label (agent-workspace--place-label agent))
        (for nil)
        (used nil))
    (agent-workspace--start-wait
     agent
     (lambda (answer)
       (condition-case err
           (if-let* ((why (agent-workspace--place-none agent label)))
               (progn (funcall answer why)
                      nil)
             (agent-workspace--follow-role-kind agent)
             (agent-workspace--rest-follow agent (agent-workspace--worktree-for-session agent)
                                           (agent-workspace-agent-branch agent))
             (setq for (agent-workspace--place-for agent))
             (when-let* ((stop (funcall agent-workspace-agent-runs-on-function agent label
                                        ;; From a timer: it may answer at once,
                                        ;; or in a process's sentinel.
                                        (lambda (said) (run-at-time 0 nil answer said))))
                         ((functionp stop)))
               (lambda () (unless used (funcall stop)))))
         (error (funcall answer (error-message-string err))
                nil)))
     (lambda (said)
       (if-let* ((why (agent-workspace--place-wrong said)))
           (progn (setq used t)
                  (agent-workspace--start-asked-end agent)
                  (agent-workspace--start-failed agent why))
         (let ((agent-workspace--place (append (list :for for) said)))
           (setq used (not (agent-workspace--place-asks-p agent)))
           (agent-workspace--start agent))))
     (format "waiting for a machine with the label %s" label))))

;; ====== ITS FOLDERS THERE ======
;; A folder is written in several ways: its full path, ~/PATH, and each quoted
;; for a shell.  The one there is quoted as the one here was; as one in a
;; command is when the one here needs no quotes, so that what an agent is told
;; to run is what its rules allow.

(defun agent-workspace--place-forms (place)
  "How PLACE's folders here are written, and there: ((HERE . THERE)...).
The longest first: a folder in another comes before it."
  (let (forms)
    (pcase-dolist (`(,here . ,there) (plist-get place :folders))
      (let ((there (directory-file-name there)))
        (dolist (here (delete-dups (list (directory-file-name here) (directory-file-name (file-truename here)))))
          (dolist (path (delete-dups (list here (abbreviate-file-name here))))
            (let ((quoted (if (string-prefix-p "~/" path)
                              (concat "~/" (shell-quote-argument (substring path 2)))
                            (if (equal path "~") path (shell-quote-argument path)))))
              (push (cons quoted (shell-quote-argument there)) forms)
              (unless (equal quoted path)
                (push (cons path there) forms)))))))
    (seq-sort-by (lambda (form) (length (car form))) #'> (nreverse forms))))

(defun agent-workspace--place-whole-p (text start end)
  "Non-nil if TEXT's part from START to END is a whole path, or its start.
\"/x/demo\" is in \"cd /x/demo/src\" and in \"see /x/demo.\", not in
\"/x/demo-2\", \"/x/demo.git\" or \"/mnt/x/demo\".  \"~\" only in \"~/\"."
  (let ((name "[[:alnum:]_.~+@-]")
        (before (and (> start 0) (substring text (1- start) start)))
        (after (substring text end (min (length text) (+ end 2))))
        (home (eq (aref text start) ?~)))
    (and (not (and before (string-match-p (if home "[[:alnum:]_.~+@/-]" name) before)))
         (cond ((and home (= end (1+ start))) (string-prefix-p "/" after))
               ((string-prefix-p "." after) (not (string-match-p (concat "\\`\\." name) after)))
               (t (not (string-match-p "\\`[[:alnum:]_~+@\\-]" after)))))))

(defun agent-workspace--place-text (place text)
  "TEXT with each of PLACE's folders here as the one there.
PLACE nil: TEXT as it is.  With /x/demo there /srv/demo, \"cd /x/demo/src\"
is \"cd /srv/demo/src\"."
  (if-let* ((forms (and text (agent-workspace--place-forms place))))
      (let ((regexp (regexp-opt (mapcar #'car forms)))
            (case-fold-search nil)
            (parts nil)
            (from 0)
            (at 0))
        (while (setq at (string-match regexp text at))
          (if-let* ((form (seq-find (lambda (form)
                                      (let ((end (+ at (length (car form)))))
                                        (and (<= end (length text))
                                             (string= (car form) (substring text at end))
                                             (agent-workspace--place-whole-p text at end))))
                                    forms)))
              (progn (push (substring text from at) parts)
                     (push (cdr form) parts)
                     (setq at (+ at (length (car form)))
                           from at))
            (setq at (1+ at))))
        (apply #'concat (nreverse (cons (substring text from) parts))))
    text))

(defun agent-workspace-place-text (agent text)
  "TEXT with each folder here as the one there, where AGENT's session runs.
As in the messages it's sent: with ~/demo there /srv/demo, \"see ~/demo/a.el\"
is \"see /srv/demo/a.el\".  TEXT as it is for one that runs here."
  (let ((buffer (agent-workspace-agent-buffer agent)))
    (agent-workspace--place-text
     (and (buffer-live-p buffer) (buffer-local-value 'agent-workspace--session-place buffer)) text)))

(defun agent-workspace--place-path (place path)
  "PATH, a full path here, as it is in PLACE.
\"/x/demo/src/\" is \"/srv/demo/src/\"; one in none of its folders is the
same there."
  (let ((found nil))
    (pcase-dolist (`(,here . ,there) (plist-get place :folders))
      (dolist (here (list (directory-file-name here) (directory-file-name (file-truename here))))
        (when (and (or (equal path here) (string-prefix-p (concat here "/") path))
                   (> (length here) (length (car found))))
          (setq found (cons here (directory-file-name there))))))
    (if found (concat (cdr found) (substring path (length (car found)))) path)))

(defun agent-workspace--place-rule (place rule)
  "RULE, Claude Code's syntax, its folders here as those in PLACE.
A tool's path from the home folder is ~/PATH, any other //PATH: with
~/demo there /srv/demo, Read(~/demo/**) is Read(//srv/demo/**), and
Bash(make -C ~/demo:*) is Bash(make -C /srv/demo:*)."
  (pcase-let ((`(,tool . ,pattern) (agent-workspace--rule-parse rule)))
    (cond
     ((not pattern) rule)
     ((and (not (equal tool "Bash")) (string-match-p "\\`\\(?://\\|~/\\)" pattern))
      (let* ((path (if (string-prefix-p "~/" pattern) (expand-file-name pattern) (substring pattern 1)))
             (there (agent-workspace--place-path place path)))
        (if (equal there path) rule (format "%s(/%s)" tool there))))
     (t (format "%s(%s)" tool (agent-workspace--place-text place pattern))))))

(defun agent-workspace--place-rules (place rules)
  "RULES, (:tools RULES :deny RULES), their folders as in PLACE; nil: as here."
  (if (not place)
      rules
    (cl-loop for (key list) on rules by #'cddr
             append (list key (mapcar (lambda (rule) (agent-workspace--place-rule place rule)) list)))))

(defun agent-workspace--place-blocks (place blocks)
  "A message's content BLOCKS, their texts' folders as in PLACE."
  (vconcat (mapcar (lambda (block)
                     (if (equal (map-elt block 'type) "text")
                         (map-apply (lambda (key value)
                                      (cons key (if (eq key 'text) (agent-workspace--place-text place value) value)))
                                    block)
                       block))
                   blocks)))

;; ====== ITS SESSION ======

(defun agent-workspace--place-config (config place)
  "CONFIG, `agent-shell''s for a session, its agent run in PLACE.
PLACE nil: CONFIG as it is.  What's its session's alone is set in its
buffer each time its client is made: before anything is sent to it."
  (if (not place)
      config
    (let ((servers (seq-filter (lambda (server) (member (map-elt server 'type) '("http" "sse")))
                               (or (alist-get :mcp-servers config) (bound-and-true-p agent-shell-mcp-servers))))
          (maker (or (alist-get :client-maker config)
                     (error "Its kind has no command to run on another machine"))))
      (setf (alist-get :mcp-servers config) servers
            (alist-get :client-maker config)
            (lambda (buffer)
              (agent-workspace--place-in buffer place servers)
              ;; Your own prefix, a container's here, isn't for a program there.
              (when-let* ((client (let ((agent-shell-command-prefix nil)) (funcall maker buffer)))
                          (command (append (plist-get place :command) (list (alist-get :command client)))))
                (setf (alist-get :command-params client) (append (cdr command) (alist-get :command-params client))
                      (alist-get :command client) (car command))
                client)))
      config)))

(defun agent-workspace--place-in (buffer place servers)
  "The session BUFFER is one of an agent in PLACE, with SERVERS, its MCP servers.
Its folder is the one there, and `agent-shell' doesn't offer it files here."
  (with-current-buffer buffer
    (setq agent-workspace--session-place place)
    ;; With none of its own, a session has the servers of this variable.
    (setq-local agent-shell-mcp-servers servers)
    (setq-local agent-shell-text-file-capabilities nil)
    (setq-local agent-shell-path-resolver-function
                (lambda (path) (agent-workspace--place-path place path)))))

(defun agent-workspace--place-background (agent)
  "What counts the commands that AGENT left running where it runs, or nil.
Its place's :background-commands; nil: they're counted here."
  (when-let* ((buffer (agent-workspace-agent-buffer agent))
              ((buffer-live-p buffer)))
    (plist-get (buffer-local-value 'agent-workspace--session-place buffer) :background-commands)))

(defun agent-workspace--place-ended (agent)
  "Why AGENT's session ended by itself, in words, as its place says, or nil.
Its place's :ended; failing, that's all that's said: AGENT goes home."
  (when-let* ((buffer (agent-workspace-agent-buffer agent))
              ((buffer-live-p buffer))
              (ended (plist-get (buffer-local-value 'agent-workspace--session-place buffer) :ended)))
    (condition-case err
        (when-let* ((why (funcall ended)))
          (and (stringp why) (not (string-blank-p why)) why))
      (error (error-message-string err)))))

(provide 'agent-workspace-place)

;;; agent-workspace-place.el ends here
