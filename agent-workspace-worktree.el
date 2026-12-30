;;; agent-workspace-worktree.el --- Every agent's own git worktree, its branches  -*- lexical-binding: t; -*-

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

;; Every agent's own git worktree, and a branch there for each piece of its
;; work.
;;
;; Named after its agent alone: the folder .agent-shell/worktrees/NAME of its
;; project (ada).  Made when the agent is, on the branch agent/NAME; kept when
;; it's killed, put to sleep or its crew closed (the next start reuses it, on
;; the branch it's on); moved when it's renamed, not when its role changes.
;; One of its found elsewhere in .agent-shell/worktrees (on agent/NAME, or
;; locked with its name: ROLE-NAME, as they were named before) is moved to its
;; folder as its session starts.
;;
;; Each piece of work gets a branch of its own there (A BRANCH FOR EACH PIECE
;; OF WORK below); between them, the agent rests on agent/NAME.

;;; Code:

(require 'cl-lib)
(require 'generator)
(require 'seq)
(require 'subr-x)
(require 'ucs-normalize)
(require 'agent-workspace)
(require 'agent-workspace-core)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace-send "agent-workspace-session")
(declare-function agent-workspace--bd-ask "agent-workspace-issues")
(declare-function agent-workspace--bd-issue "agent-workspace-issues")
(declare-function agent-workspace--bd-why "agent-workspace-issues")
(declare-function agent-workspace-coordinator-merged "agent-workspace-coordinator")
(declare-function agent-workspace--repositories-given "agent-workspace-worktree-repositories")
(declare-function agent-workspace--repositories-move "agent-workspace-worktree-repositories")
(declare-function agent-workspace--repositories-move-blocker "agent-workspace-worktree-repositories")
(declare-function agent-workspace-agent-folder "agent-workspace-worktree-borrow")
(declare-function agent-workspace--borrow-enter "agent-workspace-worktree-borrow")
(declare-function agent-workspace--borrow-for "agent-workspace-worktree-borrow")
(declare-function agent-workspace--borrow-undo "agent-workspace-worktree-borrow")
(declare-function agent-workspace--folder-live "agent-workspace-worktree-borrow")
(defvar agent-workspace-claim-timeout)
(declare-function agent-workspace--repositories-changed-h "agent-workspace-worktree-repositories")
(declare-function agent-workspace--repositories-late "agent-workspace-worktree-repositories")
(declare-function agent-workspace--issue-branch-p "agent-workspace-worktree-repositories")
;; Steps (iter-defun), no defun to find.
(declare-function agent-workspace--branch-yours-steps "agent-workspace-worktree-borrow" t t)
(declare-function agent-workspace--repositories-check "agent-workspace-worktree-repositories" t t)
(declare-function agent-workspace--repositories-gone-steps "agent-workspace-worktree-repositories" t t)
(declare-function agent-workspace--repositories-held "agent-workspace-worktree-repositories" t t)
(declare-function agent-workspace--repositories-open "agent-workspace-worktree-repositories" t t)
(declare-function agent-workspace--repositories-plan-go "agent-workspace-worktree-repositories" t t)
(declare-function agent-workspace--repositories-tidy-steps "agent-workspace-worktree-repositories" t t)

;; ====== VARIABLES ======

(defcustom agent-workspace-worktrees-directory ".agent-shell/worktrees"
  "Where agents' worktrees go, in their project.

Where agents' worktrees go, in their project (.agent-shell/ is kept out
of git: see `agent-workspace--keep-out-of-git-steps')."
  :type 'string
  :group 'agent-workspace)

(defconst agent-workspace--slug-length 48
  "At most this many characters of a title (or a prompt) in a branch's name.")

(defvar agent-workspace--branch-next (make-hash-table :test #'eq :weakness 'key)
  "An agent given an issue while it worked:
\(ISSUE TYPE TITLE), its worktree put on the issue's branch as its next
turn starts (if it's still its issue).")

(defvar agent-workspace--branch-quiet (make-hash-table :test #'eq :weakness 'key)
  "An agent to texts sent to it that are no work of its own.

An agent to texts sent to it that are no work of its own (it's told of a
merge, given an event): the turns they start make no branch.")

;; ====== A WORKTREE ======

(defun agent-workspace-worktree-directory (project name)
  "The folder of the worktree of the agent NAME of PROJECT's crew: NAME.
Where it's made.  One made before may be in another until its session next
starts (`agent-workspace-agent-worktree' says where it is)."
  (file-name-as-directory
   (expand-file-name name (expand-file-name agent-workspace-worktrees-directory project))))

(defun agent-workspace--worktree-git-path (dir file)
  "Where FILE (HEAD, logs/HEAD) is in the worktree DIR's git folder, or nil.
Its .git file's gitdir: says (a main checkout, its .git a folder: nil),
read from its files, git not run: \"/p/.git/worktrees/ada/HEAD\"."
  (condition-case nil
      (when-let* ((gitdir (with-temp-buffer
                            (insert-file-contents (expand-file-name ".git" dir))
                            (and (looking-at "gitdir: \\(.*\\)") (match-string 1)))))
        (expand-file-name file (expand-file-name gitdir dir)))
    (error nil)))

(defun agent-workspace--worktree-file (dir file)
  "The text of FILE (HEAD, locked)
in the worktree DIR's git folder (its .git file's gitdir:), or nil: read
from its files, git not run (a mode line asks, a turn starts)."
  (condition-case nil
      (when-let* ((path (agent-workspace--worktree-git-path dir file)))
        (with-temp-buffer
          (insert-file-contents path)
          (buffer-string)))
    (error nil)))

(defun agent-workspace--worktree-head (dir)
  "The branch the worktree DIR is on, or nil.

The branch the worktree DIR is on, or nil (none, a commit checked out; or
not a worktree): read from its git files, git not run."
  (when-let* ((head (agent-workspace--worktree-file dir "HEAD")))
    (and (string-match "\\`ref: refs/heads/\\([^\n]+\\)" head)
         (match-string 1 head))))

(defconst agent-workspace--commit-regexp "[0-9a-f]\\{40\\}\\(?:[0-9a-f]\\{24\\}\\)?"
  "A commit's whole hash, as git's files have it (SHA-1's, or SHA-256's).")

(defun agent-workspace--main-head (project)
  "What PROJECT's main checkout is on, read from its .git/HEAD, or nil.
Its branch (\"main\"), or its commit when none is checked out, git not run.
nil: the file doesn't say (a .git file, the reftable format's HEAD)."
  (condition-case nil
      (with-temp-buffer
        (insert-file-contents (expand-file-name ".git/HEAD" project))
        (cond ((looking-at "ref: refs/heads/\\(.+\\)")
               ;; What git writes there when its refs are in a reftable.
               (unless (equal (match-string 1) ".invalid") (match-string 1)))
              ((looking-at (concat agent-workspace--commit-regexp "$")) (match-string 0))))
    (file-error nil)))

(defun agent-workspace--branch-commit (project branch)
  "The commit PROJECT's BRANCH is at, read from git's files, or nil.
git isn't run: its loose ref (.git/refs/heads/BRANCH), else its line in
.git/packed-refs.  BRANCH may be a commit's whole hash: itself.  nil: they
don't say (no such branch, a .git file, the reftable format, a symbolic ref)."
  (let ((case-fold-search nil)
        (loose (expand-file-name (concat ".git/refs/heads/" branch) project)))
    (if (string-match-p (concat "\\`" agent-workspace--commit-regexp "\\'") branch)
        branch
      (condition-case nil
          (with-temp-buffer
            ;; The loose one first: git packs a ref, then deletes its file.
            (condition-case nil
                (insert-file-contents loose)
              (file-error
               (insert-file-contents (expand-file-name ".git/packed-refs" project))
               (if (re-search-forward (concat "^" agent-workspace--commit-regexp " refs/heads/"
                                              (regexp-quote branch) "$")
                                      nil t)
                   (goto-char (match-beginning 0))
                 (goto-char (point-max)))))
            (and (looking-at agent-workspace--commit-regexp) (match-string 0)))
        (file-error nil)))))

(defun agent-workspace--worktree-branch-name (dir)
  "The agent's name the worktree DIR's branch says (agent/NAME: at rest).

The agent's name the worktree DIR's branch says (agent/NAME: at rest), or
nil: read from its git files, git not run."
  (when-let* ((branch (agent-workspace--worktree-head dir)))
    (and (string-match "\\`agent/\\(.+\\)" branch) (match-string 1 branch))))

(defun agent-workspace--worktree-agent-name (dir)
  "The name of the agent whose worktree DIR is, or nil:
its lock's reason says it (\"agent ada, crew of doom\"; \"agent ada
\(builder), crew of doom\" before), else its branch (agent/NAME, at
rest).  Read from its git files, git not run."
  (or (when-let* ((reason (agent-workspace--worktree-file dir "locked")))
        (and (string-match "\\`agent \\([^ ,\n]+\\)\\(?:,\\| (\\)" reason) (match-string 1 reason)))
      (agent-workspace--worktree-branch-name dir)))

(defun agent-workspace-branch (name)
  "The branch the agent NAME rests on, between pieces of work: agent/NAME."
  (concat "agent/" name))

(defun agent-workspace--git (&rest args)
  "Run git with ARGS in `default-directory':
its output, or a user error with what git said."
  (with-temp-buffer
    (let ((status (apply #'process-file "git" nil t nil args)))
      (unless (eql status 0)
        (user-error "Git %s: %s" (car args) (string-trim (buffer-string))))
      (string-trim (buffer-string)))))

(defun agent-workspace--git-lines (&rest args)
  "The lines git prints for ARGS in `default-directory'; none if it fails."
  (with-temp-buffer
    (when (eql 0 (apply #'process-file "git" nil '(t nil) nil args))
      (split-string (buffer-string) "\n" t))))

;; GIT, WAITED FOR OR NOT
;; What takes several git commands, each by what the last one said, is
;; written once, as steps: a generator that yields a command's arguments (in
;; the project; :in DIR before them, in DIR) and gets what it did, (STATUS .
;; OUTPUT). Another program's, :program before it (`agent-workspace--at-work-steps':
;; lsof, ps). `agent-workspace--git-run' runs them while Emacs waits;
;; `agent-workspace--git-go' in the background, where what they found may have
;; changed at each command: an agent whose branch they change is asked again
;; right before (`agent-workspace--branch-held-steps'), and its turn waits for
;; them (`agent-workspace--opening').

(defun agent-workspace--git-where (args project)
  "Where a step's ARGS run and the whole command, (DIR PROGRAM . ARGS).
\(:in \"/p/\" \"status\") is (\"/p/\" \"git\" \"status\"); without :in, in
PROJECT.
\(:program \"ps\" \"-A\") is (\"/\" \"ps\" \"-A\"): at work in no worktree."
  (pcase args
    (`(:program . ,command) (cons "/" command))
    (`(:in ,dir . ,args) `(,dir "git" . ,args))
    (_ `(,project "git" . ,args))))

(iter-defun agent-workspace--git-step (&rest args)
  "A step: git run with ARGS, its output; a user error with what it said."
  (pcase-let ((`(,status . ,output) (iter-yield args)))
    (unless (eql status 0)
      (user-error "Git %s: %s" (nth 2 (agent-workspace--git-where args nil)) output))
    output))

(defun agent-workspace--git-run (steps project)
  "Run STEPS in PROJECT, Emacs waiting for each: what they return."
  (let ((result nil))
    (condition-case end
        (while t
          (pcase-let ((`(,default-directory ,program . ,args)
                       (agent-workspace--git-where (iter-next steps result) project)))
            (setq result (with-temp-buffer
                           (let ((status (apply #'process-file program nil t nil args)))
                             (cons status (string-trim (buffer-string))))))))
      (iter-end-of-sequence (cdr end)))))

(defun agent-workspace--git-go (steps project then &optional known)
  "Run STEPS in PROJECT in the background, Emacs waiting for none.
THEN called at their end with WHY, nil or what failed, and what they
return.  KNOWN: what git said of PROJECT so far, for them, and what it
tells them added (`agent-workspace--git-known')."
  (cl-labels
      ((on (result)
         (condition-case end
             (run (let ((agent-workspace--git-known known))
                    (iter-next steps result)))
           (iter-end-of-sequence (funcall then nil (cdr end)))
           ;; git not started: what the steps undo at their end, now.
           (error (iter-close steps)
                  (funcall then (error-message-string end) nil))))
       (run (step)
         (pcase-let*
               ((`(,default-directory . ,command) (agent-workspace--git-where step project))
                (output (generate-new-buffer " *agent-workspace-git*" t))
                (process
                 (condition-case err
                     (make-process :name "agent-workspace-git" :buffer output :command command
                                   :connection-type 'pipe :noquery t :file-handler t
                                   :sentinel (lambda (process _event)
                                               (unless (process-live-p process)
                                                 (ended process output))))
                   (error (kill-buffer output)
                          (signal (car err) (cdr err))))))
           ;; Nothing to read, as when it's waited for.  Ended already: no
           ;; pipe to close.
           (condition-case nil (process-send-eof process) (error nil))))
       (ended (process output)
         (when (buffer-live-p output)
           (let ((result (cons (process-exit-status process)
                               (with-current-buffer output (string-trim (buffer-string))))))
             (kill-buffer output)
             ;; Out of the sentinel: an error there holds Emacs 2 s.
             (run-at-time 0 nil #'on result)))))
    ;; Never THEN before this returns.
    (run-at-time 0 nil #'on nil)))

(defvar agent-workspace--worktrees-turns (make-hash-table :test #'equal)
  "A project to what makes or removes its worktrees in the background.
Functions of no argument: the first goes, the others wait for it, in order.")

(defun agent-workspace--worktrees-go (steps project then &optional known)
  "`agent-workspace--git-go' for STEPS that make or remove a worktree.
One after another in PROJECT: git reads what it keeps of every worktree, and
fails on another's half written.  THEN and KNOWN: as that has them."
  (let* ((key (file-name-as-directory project))
         (others (gethash key agent-workspace--worktrees-turns))
         (turn (lambda ()
                 (agent-workspace--git-go
                  steps project
                  (lambda (why result)
                    (if-let* ((left (cdr (gethash key agent-workspace--worktrees-turns))))
                        (progn (puthash key left agent-workspace--worktrees-turns)
                               (funcall (car left)))
                      (remhash key agent-workspace--worktrees-turns))
                    (funcall then why result))
                  known))))
    (puthash key (append others (list turn)) agent-workspace--worktrees-turns)
    (unless others (funcall turn))))

(iter-defun agent-workspace--keep-out-of-git-steps (project)
  "The steps keeping PROJECT's .agent-shell/ out of git, if it isn't.
In the repository's info/exclude (every worktree shares it), so neither
the project nor an agent's branch gets a changed .gitignore."
  (unless (eql 0 (car (iter-yield (list :in project "check-ignore" "-q" ".agent-shell/worktrees"))))
    (let ((exclude (expand-file-name
                    "info/exclude"
                    (iter-yield-from
                     (agent-workspace--git-step :in project "rev-parse" "--path-format=absolute" "--git-common-dir")))))
      (make-directory (file-name-directory exclude) t)
      (write-region "\n# Agents' worktrees, transcripts (agent-shell)\n/.agent-shell/\n"
                    nil exclude t 'silent))))

(defun agent-workspace-no-crew-reason (&optional directory)
  "Why DIRECTORY's project (default: `default-directory''s)
can have no crew, or nil if it can: every agent needs a worktree,
branched from a commit."
  (let ((default-directory (file-name-as-directory (expand-file-name (or directory default-directory)))))
    (cond ((not (file-directory-p default-directory))
           "no such folder")
          ((not (agent-workspace-project))
           "not a git repository: every agent works in a git worktree of its own")
          ((not (eql 0 (process-file "git" nil nil nil "rev-parse" "--verify" "--quiet" "HEAD")))
           "no commit yet: an agent's worktree branches from one"))))

(defun agent-workspace-worktree-reason (agent &optional name)
  "Why AGENT's worktree is locked, naming it:
\"agent ada, crew of doom\".  NAME: the one it's getting."
  (format "agent %s, crew of %s"
          (or name (agent-workspace-agent-name agent))
          (file-name-nondirectory (directory-file-name (agent-workspace-agent-project agent)))))

(iter-defun agent-workspace--worktrees-steps (project)
  "The steps of `agent-workspace--worktrees' for PROJECT."
  (or (agent-workspace--git-said project :worktrees)
      (agent-workspace--git-know
       project :worktrees
       (agent-workspace--worktrees-read
        (iter-yield-from (agent-workspace--git-step :in project "worktree" "list" "--porcelain"))))))

(defun agent-workspace--worktrees (project)
  "PROJECT's worktrees as git lists them:
a plist each (:dir, :branch, :locked: its reason, or t).  Asked once
while an agent is made (`agent-workspace--git-known')."
  (agent-workspace--git-run (agent-workspace--worktrees-steps project) project))

(defun agent-workspace--worktrees-read (text)
  "The worktrees TEXT, git worktree list --porcelain's, lists.
As `agent-workspace--worktrees' has them."
  (let (worktrees current)
    (dolist (line (split-string text "\n"))
      (cond ((string-prefix-p "worktree " line)
             (when current (push current worktrees))
             (setq current (list :dir (file-name-as-directory (substring line 9)))))
            ((string-prefix-p "branch refs/heads/" line)
             (setq current (plist-put current :branch (substring line 18))))
            ((string-match "\\`locked\\(?: \\(.*\\)\\)?\\'" line)
             (setq current (plist-put current :locked (or (match-string 1 line) t))))))
    (when current (push current worktrees))
    (nreverse worktrees)))

(iter-defun agent-workspace--worktree-entry-steps (project dir)
  "The steps finding PROJECT's worktree DIR as git lists it, or nil."
  (let ((dir (file-name-as-directory (file-truename dir))))
    (seq-find (lambda (worktree) (equal (plist-get worktree :dir) dir))
              (iter-yield-from (agent-workspace--worktrees-steps project)))))

(defun agent-workspace--worktree-lock (agent)
  "AGENT's worktree locked with its reason (`agent-workspace-worktree-reason').

AGENT's worktree locked with its reason (`agent-workspace-worktree-reason'),
if it isn't: `git worktree prune' and `remove' leave it alone."
  (let ((default-directory (agent-workspace-agent-project agent))
        (dir (agent-workspace-agent-worktree agent)))
    (unless (agent-workspace--worktree-file dir "locked")
      (agent-workspace--git "worktree" "lock" "--reason" (agent-workspace-worktree-reason agent)
                            (directory-file-name dir)))))

(iter-defun agent-workspace--worktree-unlock-steps (project dir)
  "The steps unlocking PROJECT's worktree DIR, if it's locked."
  (when (plist-get (iter-yield-from (agent-workspace--worktree-entry-steps project dir)) :locked)
    (iter-yield-from (agent-workspace--git-step :in project "worktree" "unlock" (directory-file-name dir)))))

(defun agent-workspace--worktree-unlock (project dir)
  "PROJECT's worktree DIR unlocked, if it's locked."
  (agent-workspace--git-run (agent-workspace--worktree-unlock-steps project dir) project))

(defun agent-workspace--agent-worktrees (project name worktrees)
  "PROJECT's worktrees in its agents' folder.
Those of `agent-workspace-worktrees-directory' (never its main checkout,
nor one of yours elsewhere) that are the agent NAME's: on its branch
agent/NAME, or locked with its name.  Their folders.  WORKTREES: PROJECT's
\(`agent-workspace--worktrees')."
  (let ((under (file-name-as-directory
                (file-truename (expand-file-name agent-workspace-worktrees-directory project))))
        (branch (agent-workspace-branch name))
        ;; "agent ada (builder), crew of doom" before.
        (reasons (list (concat "agent " name ",") (concat "agent " name " ("))))
    (delq nil (mapcar (lambda (worktree)
                        (let ((locked (plist-get worktree :locked)))
                          (and (string-prefix-p under (plist-get worktree :dir))
                               (or (equal (plist-get worktree :branch) branch)
                                   (and (stringp locked)
                                        (seq-some (lambda (reason) (string-prefix-p reason locked)) reasons)))
                               (plist-get worktree :dir))))
                      worktrees))))

;; One made while Emacs waits (`agent-workspace-worktree-ensure'), or in the
;; background (`agent-workspace--worktree-make': an agent scaling adds, or
;; c), a checkout taking a second or more in a big repository. Meanwhile its
;; agent has none (its slot nil), waking.  Several (a crew's) are made one
;; after another, and those removed in the background with them
;; (`agent-workspace--worktrees-go').

;; Its folder is NAME.  Before, it was ROLE-NAME (builder-ada): one there still
;; is moved with all it holds, its worktrees of other repositories with it, as
;; its session next starts, never under one that runs. Until then it's found
;; where it is (its slot). One that can't move stays there, said once.

(defvar agent-workspace--worktree-stays (make-hash-table :test #'eq :weakness 'key)
  "Why an agent's worktree wasn't moved to its folder: an agent to words.
Not said again until it changes.")

(defun agent-workspace--worktree-elsewhere-p (agent)
  "Non-nil if AGENT's worktree is there, in another folder than its own."
  (when-let* ((dir (agent-workspace--worktree-live agent)))
    (not (equal (file-truename dir)
                (file-truename (agent-workspace-worktree-directory (agent-workspace-agent-project agent)
                                                                   (agent-workspace-agent-name agent)))))))

(defun agent-workspace--worktree-bring (agent old)
  "AGENT's worktree OLD moved to its folder: where it is then.
Not moved (a folder there already, git refusing): it stays OLD, said once."
  (let ((project (agent-workspace-agent-project agent))
        (name (agent-workspace-agent-name agent)))
    (setf (agent-workspace-agent-worktree agent) old)
    (if-let* ((why (or (agent-workspace-worktree-move-blocker agent name)
                       (condition-case err
                           (progn (agent-workspace-worktree-move agent name) nil)
                         (error (error-message-string err))))))
        (unless (equal why (gethash agent agent-workspace--worktree-stays))
          (puthash agent why agent-workspace--worktree-stays)
          (agent-workspace--branch-say
           agent (format "keeps its worktree %s: %s" (file-relative-name (directory-file-name old) project) why)))
      (remhash agent agent-workspace--worktree-stays))
    (agent-workspace-agent-worktree agent)))

(iter-defun agent-workspace--worktree-steps (agent)
  "The steps making AGENT's worktree (`agent-workspace-worktree-ensure').
What git said of the project is kept (`agent-workspace--git-known')."
  (let* ((project (agent-workspace-agent-project agent))
         (name (agent-workspace-agent-name agent))
         (dir (agent-workspace-worktree-directory project name))
         (folder (directory-file-name dir))
         (there (file-exists-p (expand-file-name ".git" dir)))
         ;; Another's: an agent builder-ada's folder, ada's before.
         (whose (and there (agent-workspace--worktree-agent-name dir)))
         (made (or (not there)
                   (not (member whose (list name nil)))
                   (agent-workspace--worktree-elsewhere-p agent)))
         worktrees)
    (when made
      (unless (and (file-exists-p (expand-file-name ".git" project))
                   (eql 0 (car (iter-yield '("rev-parse" "--verify" "--quiet" "HEAD")))))
        (user-error "%s: %s" (file-name-nondirectory (directory-file-name project))
                    (or (agent-workspace-no-crew-reason project) "git doesn't read its last commit")))
      (iter-yield-from (agent-workspace--keep-out-of-git-steps project))
      (iter-yield-from (agent-workspace--main-branch-steps project))
      (setq worktrees (iter-yield-from (agent-workspace--worktrees-steps project)))
      (let* ((here (file-name-as-directory (file-truename dir)))
             (others (remove here (agent-workspace--agent-worktrees project name worktrees)))
             (its (agent-workspace--worktree-live agent))
             (old (or (and its (car (member (file-name-as-directory (file-truename its)) others)))
                      (seq-find (lambda (dir) (file-exists-p (expand-file-name ".git" dir))) others)))
             ;; Its folder went (deleted by hand, the agents' folder with
             ;; it) while git still lists it: locked, it's never pruned.
             (gone (seq-filter (lambda (worktree)
                                 (let ((dir (plist-get worktree :dir)))
                                   (and (member dir (cons here others))
                                        (not (file-exists-p (expand-file-name ".git" dir))))))
                               worktrees)))
        (when (and there (not old) (not (member whose (list name nil))))
          (user-error "%s is there already: the worktree of %s" (file-relative-name folder project) whose))
        ;; The agents' folder first: git finds a worktree by its path's
        ;; parent.
        (make-directory (file-name-directory folder) t)
        (dolist (worktree gone)
          (when (plist-get worktree :locked)
            (iter-yield-from
             (agent-workspace--git-step "worktree" "unlock" (directory-file-name (plist-get worktree :dir))))))
        (when (or gone (not old))
          (iter-yield-from (agent-workspace--git-step "worktree" "prune")))
        (cond
         ;; Its worktree elsewhere (ROLE-NAME, as before): brought here, its
         ;; work with it.
         (old (setq dir (agent-workspace--worktree-bring agent old)
                    folder (directory-file-name dir)))
         ((not there)
          (iter-yield-from (agent-workspace--worktree-add-steps folder (agent-workspace-branch name)))))
        (let ((now (file-name-as-directory (file-truename dir))))
          (setq worktrees (cons (list :dir now :branch (agent-workspace--worktree-head dir) :locked t)
                                (seq-remove (lambda (worktree)
                                              (or (memq worktree gone)
                                                  (member (plist-get worktree :dir) (list now old))))
                                            worktrees))))))
    (unless (agent-workspace--worktree-file dir "locked")
      (iter-yield-from (agent-workspace--git-step "worktree" "lock" "--reason" (agent-workspace-worktree-reason agent)
                                                  folder)))
    (setf (agent-workspace-agent-worktree agent) dir
          (agent-workspace-agent-branch agent) (agent-workspace--worktree-head dir))
    (when made
      (agent-workspace--git-know project :worktrees worktrees))))

(iter-defun agent-workspace--worktree-add-steps (folder branch)
  "The steps adding a worktree, FOLDER, on BRANCH, made from HEAD if need be.
Failing (its checkout, a hook), nothing of it is left: FOLDER removed,
BRANCH deleted if it was made for it."
  (let* ((there (eql 0 (car (iter-yield (list "rev-parse" "--verify" "--quiet" (concat "refs/heads/" branch))))))
         (added (iter-yield (if there
                                (list "worktree" "add" folder branch)
                              (list "worktree" "add" "-b" branch folder "HEAD")))))
    (unless (eql 0 (car added))
      (when (file-exists-p (expand-file-name ".git" folder))
        (iter-yield (list "worktree" "remove" "--force" folder)))
      (unless there
        (iter-yield (list "branch" "-D" branch)))
      (user-error "Git worktree: %s" (cdr added)))))

(defun agent-workspace-worktree-ensure (agent)
  "AGENT's worktree, made if it isn't there yet.

AGENT's worktree, made if it isn't there yet (on agent/NAME, made from the
project's HEAD if there's none), else reused as it is, on the branch it's
on (moved to its folder if it's elsewhere in its agents' folder, or left
there if it can't be); locked with AGENT's name.  Its folder and branch are
set in AGENT; its folder returned.  Emacs waits for it; for the one being
made there in the background, or removed (an agent of its name forgotten),
if any."
  (let* ((project (agent-workspace-agent-project agent))
         (dir (agent-workspace-worktree-directory project (agent-workspace-agent-name agent))))
    (while (or (agent-workspace--making-in dir)
               (agent-workspace--removing-p project (agent-workspace-agent-name agent) dir))
      (accept-process-output nil 0.05))
    (agent-workspace--git-run (agent-workspace--worktree-steps agent) project)
    (agent-workspace-agent-worktree agent)))

(defun agent-workspace--worktree-for-session (agent)
  "AGENT's worktree as its session starts: the folder it runs in.
`agent-workspace-worktree-ensure''s, or one of yours it borrows
\(`agent-workspace--borrow-enter'), its own there meanwhile."
  (let ((own (agent-workspace--worktree-own-for-session agent)))
    (or (agent-workspace--borrow-enter agent) own)))

(defun agent-workspace--worktree-own-for-session (agent)
  "AGENT's own worktree as its session starts: its folder.
Brought there from another: what's open there closed first, opened again
after (changed `moved', or `unmoved': it stays)."
  (if (not (agent-workspace--worktree-elsewhere-p agent))
      (agent-workspace-worktree-ensure agent)
    (let ((was (agent-workspace-agent-worktree agent))
          (ended nil))
      (agent-workspace--run-hook agent-workspace--moving-handlers 'agent-workspace-moving-functions agent)
      (unwind-protect
          (prog1 (agent-workspace-worktree-ensure agent)
            (setq ended t))
        (agent-workspace--changed agent (if (and ended (not (equal was (agent-workspace-agent-worktree agent))))
                                            'moved
                                          'unmoved))))))

(defun agent-workspace--worktree-make (agent then)
  "AGENT's worktree made in the background (`agent-workspace-worktree-ensure').
THEN called at its end with WHY, nil or what failed, and what git said of
the project (`agent-workspace--git-known').  AGENT's is noted as being made
\(`agent-workspace--making-put'), until THEN says it no longer is."
  (let* ((project (agent-workspace-agent-project agent))
         (known (list :project (file-name-as-directory project))))
    (agent-workspace--worktrees-go (agent-workspace--worktree-steps agent) project
                                   (lambda (why _) (funcall then why known))
                                   known)))

(iter-defun agent-workspace--branch-p-steps (dir branch)
  "The steps saying whether BRANCH is a branch of DIR's repository."
  (eql 0 (car (iter-yield (list :in dir "rev-parse" "--verify" "--quiet" (concat "refs/heads/" branch))))))

(defun agent-workspace--branch-p (branch)
  "Non-nil if BRANCH is a branch of `default-directory''s repository."
  (agent-workspace--git-run (agent-workspace--branch-p-steps default-directory branch) default-directory))

(defun agent-workspace-worktree-move-blocker (agent name)
  "Why AGENT's worktree can't move to the folder of NAME, or nil:
a folder there already (a forgotten agent's, kept; its worktrees of
other repositories' too), or renamed, its resting branch agent/NAME there
already."
  (let* ((project (agent-workspace-agent-project agent))
         (old (agent-workspace-agent-worktree agent))
         (dir (agent-workspace-worktree-directory project name))
         (default-directory project))
    (cond ((and (file-exists-p dir)
                (not (and old (file-exists-p old) (equal (file-truename old) (file-truename dir)))))
           (format "%s is there already" (file-relative-name (directory-file-name dir) project)))
          ((agent-workspace--repositories-move-blocker agent name))
          ((and (not (equal name (agent-workspace-agent-name agent)))
                (agent-workspace--branch-p (agent-workspace-branch name)))
           (format "the branch %s is there already" (agent-workspace-branch name))))))

(defun agent-workspace-worktree-move (agent name)
  "AGENT's worktree moved to the folder of NAME.

AGENT's worktree moved to the folder of NAME, the branch it rests on
renamed after NAME (agent/NAME; those of its work keep their names, now
NAME's), its lock's reason too (AGENT renamed meanwhile); its worktrees
of other repositories with it (worktree-repositories.el).  NAME may be the one
it has: its worktree in another folder brought to its own.  The branch it's
on is kept.  Its session must not run.  git failing midway: what was done
put back, its worktree locked again, AGENT as it was, the error
signalled."
  (let* ((project (agent-workspace-agent-project agent))
         (old (agent-workspace-agent-worktree agent))
         (dir (agent-workspace-worktree-directory project name))
         (old-name (agent-workspace-agent-name agent))
         (old-rest (agent-workspace-branch old-name))
         (rest (agent-workspace-branch name))
         (noted (unless (equal old-name name) (agent-workspace--noted-branches project old-name)))
         (default-directory project)
         moved renamed)
    (condition-case err
        (progn
          (when (and old (file-exists-p old) (not (equal (file-truename old) (file-truename dir))))
            ;; git won't move a locked worktree.
            (agent-workspace--worktree-unlock project old)
            (agent-workspace--git "worktree" "move" (directory-file-name old) (directory-file-name dir))
            (setq moved t))
          (unless (equal old-name name)
            (when (agent-workspace--branch-p old-rest)
              (agent-workspace--git "branch" "-m" old-rest rest)
              (setq renamed t))
            (dolist (branch noted)
              (agent-workspace--branch-note project branch name)))
          ;; Last: failing, it puts back its own.
          (agent-workspace--repositories-move agent name))
      (error
        ;; Put back, its lock too: AGENT's slots are as they were.
       (when renamed (condition-case nil (agent-workspace--git "branch" "-m" rest old-rest) (error nil)))
        (dolist (branch noted)
          (condition-case nil (agent-workspace--branch-note project branch old-name) (error nil)))
        (when moved
          (condition-case nil
              (agent-workspace--git "worktree" "move" (directory-file-name dir) (directory-file-name old))
            (error nil)))
        (when (and old (file-exists-p old))
          (condition-case nil (agent-workspace--worktree-lock agent) (error nil)))
        (signal (car err) (cdr err))))
    (setf (agent-workspace-agent-worktree agent) dir
          (agent-workspace-agent-branch agent)
          (if (file-exists-p (expand-file-name ".git" dir))
              (agent-workspace--worktree-head dir)
            (let ((branch (agent-workspace-agent-branch agent)))
              (if (equal branch old-rest) rest branch)))
          (agent-workspace-agent-name agent) name)
    (when (file-exists-p dir)
      (agent-workspace--worktree-lock agent))))

;; ====== A BRANCH FOR EACH PIECE OF WORK ======
;; In the agent's own worktree, opened as the work starts: an issue given to
;; it (t, the room's offer, the coordinator, :issue as it's made: `agent-workspace-give'
;; in core.el), TYPE/ID-SLUG (fix/proj-18-minimaps-dividers-dont-line:
;; its title's first words, small ones dropped), from the main checkout's
;; branch as it is then. One of the issue's already there (TYPE/ID-..., any
;; type, any words: the issue given back, its title changed since) checked
;; out again, taken from the agent
;; at rest that has it. Given while it works, as its next turn starts (the
;; issue's prompt, queued). A prompt of yours while it
;; rests (on agent/NAME, holding nothing the main branch hasn't), a branch
;; named from its first words, where it is: the same commit, no file
;; changed. Its worktree with changes not committed can't take an issue's.
;;
;; Between pieces of work it rests on agent/NAME, at the main branch's tip,
;; brought there again as each turn starts (AT REST, AT MAIN'S TIP below):
;; nothing is merged from it (one holding work from before is left as it is,
;; and merged as it was). Merged (M), its branch is deleted and it rests. A
;; branch it leaves holding nothing the main branch hasn't (a question
;; asked, an investigation, one merged) is deleted. Each is noted as its
;; agent's in the repository's config (branch.BRANCH.agent-workspace-agent):
;; forgetting the agent finds them.

(defun agent-workspace-slug (text)
  "TEXT as words of a branch's name: lowercased, a leading \"Area:
\" dropped (\"Agent workspace: \"), apostrophes dropped, accents too,
every other run of characters but a-z and 0-9 one -, at most 48
characters, cut at a -.  \"\" when nothing's left."
  (let ((text (downcase (string-trim text))))
    (when (string-match "\\`[[:alnum:]][^:\n]\\{0,29\\}:[[:space:]]+" text)
      (let ((rest (substring text (match-end 0))))
        (when (string-match-p "[[:alnum:]]" rest)
          (setq text rest))))
    ;; Accents dropped: é decomposed, e and its mark, the mark gone.
    (setq text (replace-regexp-in-string "['\u2019\u0300-\u036f]" "" (ucs-normalize-NFD-string text)))
    (setq text (string-trim (replace-regexp-in-string "[^a-z0-9]+" "-" text) "-+" "-+"))
    (when (> (length text) agent-workspace--slug-length)
      (let ((cut (substring text 0 (1+ agent-workspace--slug-length))))
        (setq text (if (string-match "-[^-]*\\'" cut)
                       (substring cut 0 (match-beginning 0))
                     (substring text 0 agent-workspace--slug-length)))))
    (string-trim text "-+" "-+")))

(defconst agent-workspace--branch-words 4
  "How many of an issue title's words its branch's name takes.")

(defconst agent-workspace--small-words
  '("a" "an" "the" "and" "or" "of" "on" "in" "into" "to" "for" "its" "it" "is" "are" "be" "by"
    "with" "as" "at" "from" "that" "this" "not" "per" "one" "must" "always" "never" "than" "so")
  "Words an issue's branch leaves out of its title.")

(defun agent-workspace-branch-words (title)
  "TITLE's first words for a branch's name:
its slug's (`agent-workspace-slug'), small words dropped,
`agent-workspace--branch-words' of them
\(\"minimaps-dividers-dont-line\"); \"\" when none are left."
  (string-join (seq-take (seq-remove (lambda (word) (member word agent-workspace--small-words))
                                     (split-string (agent-workspace-slug (or title "")) "-" t))
                         agent-workspace--branch-words)
               "-"))

(defun agent-workspace-issue-branch (issue &optional type title)
  "The branch made for ISSUE (its id) of TYPE (bd's issue_type), titled TITLE:
TYPE/ID-SLUG, fix/ for a bug, feat/ for a feature, task/ when its type
isn't known, then its title's first words
\(`agent-workspace-branch-words'):
\"fix/proj-18-minimaps-dividers-dont-line\". No title, or none of
its words left: TYPE/ID."
  (let ((type (agent-workspace-slug (or type "")))
        (words (agent-workspace-branch-words title)))
    (concat (pcase type ("bug" "fix") ("feature" "feat") ("" "task") (_ type)) "/" issue
            (if (string-empty-p words) "" (concat "-" words)))))

(iter-defun agent-workspace--branches-steps (project)
  "The steps of `agent-workspace--branches' for PROJECT."
  (pcase-let ((`(,status . ,output)
               (iter-yield (list :in project "for-each-ref" "--format=%(refname)" "refs/heads/"))))
    (when (eql status 0)
      ;; A warning of git's comes with them.
      (seq-keep (lambda (ref) (and (string-prefix-p "refs/heads/" ref) (substring ref 11)))
                (split-string output "\n" t)))))

(defun agent-workspace--branches (project)
  "PROJECT's branches, their names."
  (agent-workspace--git-run (agent-workspace--branches-steps project) project))

(iter-defun agent-workspace--branch-note-steps (project branch name)
  "The steps of `agent-workspace--branch-note' for PROJECT's BRANCH and NAME.
Tried a few times: git's config is locked while another writes it, as an
agent given an issue at the same time does."
  (let ((tries 5))
    (while (and (> tries 0)
                (not (eql 0 (car (iter-yield (list :in project "config" (concat "branch." branch ".agent-workspace-agent")
                                                   name))))))
      (setq tries (1- tries)))))

(defun agent-workspace--branch-note (project branch name)
  "PROJECT's BRANCH noted as the work of the agent NAME.

PROJECT's BRANCH noted as the work of the agent NAME (git config
`branch.BRANCH.agent-workspace-agent'): forgetting NAME finds it."
  (agent-workspace--git-run (agent-workspace--branch-note-steps project branch name) project))

(iter-defun agent-workspace--branch-notes-steps (project &optional there)
  "The steps of `agent-workspace--branch-notes' for PROJECT and THERE."
  (let* ((there (or there (iter-yield-from (agent-workspace--branches-steps project))))
         (said (iter-yield (list :in project "config" "--get-regexp" "^branch\\..*\\.agent-workspace-agent$"))))
    (when (eql (car said) 0)
      (seq-keep (lambda (line)
                  (and (string-match "\\`branch\\.\\(.+\\)\\.agent-workspace-agent \\(.*\\)\\'" line)
                       (let ((branch (match-string 1 line))
                             (name (match-string 2 line)))
                         (and (member branch there) (cons branch name)))))
                (split-string (cdr said) "\n" t)))))

(defun agent-workspace--branch-notes (project &optional there)
  "PROJECT's branches noted as an agent's work, that are there.

PROJECT's branches noted as an agent's work, that are there (THERE: its
branches' names, if known): ((BRANCH . NAME)...), as git's config lists
them."
  (agent-workspace--git-run (agent-workspace--branch-notes-steps project there) project))

(defun agent-workspace--noted-branches (project name &optional notes)
  "PROJECT's branches noted as the agent NAME's work, that are there (NOTES:
`agent-workspace--branch-notes', if known)."
  (mapcar #'car (seq-filter (lambda (note) (equal (cdr note) name))
                            (or notes (agent-workspace--branch-notes project)))))

(iter-defun agent-workspace--branch-holder-steps (project branch)
  "The steps of `agent-workspace--branch-holder' for PROJECT's BRANCH."
  (plist-get (seq-find (lambda (worktree) (equal (plist-get worktree :branch) branch))
                       (iter-yield-from (agent-workspace--worktrees-steps project)))
             :dir))

(defun agent-workspace--branch-holder (project branch)
  "The folder of PROJECT's worktree BRANCH is checked out in.

The folder of PROJECT's worktree BRANCH is checked out in (its main
checkout's too), or nil."
  (agent-workspace--git-run (agent-workspace--branch-holder-steps project branch) project))

(iter-defun agent-workspace--agent-branches-steps (agent &optional there worktrees notes)
  "The steps of `agent-workspace-agent-branches'.
AGENT, THERE, WORKTREES and NOTES: as it takes them."
  (let* ((project (agent-workspace-agent-project agent))
         (name (agent-workspace-agent-name agent))
         (dir (agent-workspace--worktree-live agent))
         (here (and dir (file-name-as-directory (file-truename dir))))
         (there (or there (iter-yield-from (agent-workspace--branches-steps project))))
         (elsewhere (delq nil (mapcar (lambda (worktree)
                                        (and (not (equal (plist-get worktree :dir) here))
                                             (plist-get worktree :branch)))
                                      (or worktrees (iter-yield-from (agent-workspace--worktrees-steps project))))))
         (notes (or notes (iter-yield-from (agent-workspace--branch-notes-steps project there)))))
    (seq-filter (lambda (branch) (and (member branch there) (not (member branch elsewhere))))
                (delete-dups (delq nil (append (list (and dir (agent-workspace--worktree-head dir))
                                                     (agent-workspace-branch name))
                                               (mapcar #'car (seq-filter (lambda (note) (equal (cdr note) name))
                                                                         notes))))))))

(defun agent-workspace-agent-branches (agent &optional there worktrees notes)
  "AGENT's branches:
the one it's on, agent/NAME, and those of its work (noted as its); those
there, none checked out in another worktree (taken by another agent).
THERE, WORKTREES, NOTES: its project's branches,
`agent-workspace--worktrees' and `agent-workspace--branch-notes', if
known (git not run again for each agent)."
  (agent-workspace--git-run (agent-workspace--agent-branches-steps agent there worktrees notes)
                            (agent-workspace-agent-project agent)))

(iter-defun agent-workspace--ahead-p-steps (project branch main)
  "The steps saying whether PROJECT's BRANCH has commits MAIN hasn't.
None when git's files say both are at the same commit."
  (let ((commit (agent-workspace--branch-commit project branch)))
    (unless (and commit (equal commit (agent-workspace--branch-commit project main)))
      (not (eql 0 (car (iter-yield (list :in project "merge-base" "--is-ancestor" branch main))))))))

(defun agent-workspace--ahead-p (project branch main)
  "Non-nil if PROJECT's BRANCH has commits MAIN hasn't."
  (agent-workspace--git-run (agent-workspace--ahead-p-steps project branch main) project))

(defun agent-workspace--worktree-live (agent)
  "AGENT's worktree's folder, if it's there; else nil."
  (when-let* ((dir (agent-workspace-agent-worktree agent)))
    (and (file-exists-p (expand-file-name ".git" dir)) dir)))

(iter-defun agent-workspace--changes-steps (dir)
  "The steps of `agent-workspace--changes' for the worktree DIR."
  (split-string (iter-yield-from (agent-workspace--git-step :in dir "status" "--porcelain")) "\n" t))

(defun agent-workspace--changes (dir)
  "What the worktree DIR has not committed: git status's lines."
  (agent-workspace--git-run (agent-workspace--changes-steps dir) dir))

;; WORK THAT ISN'T IN ITS WORKTREE
;; An agent that runs on another machine may have left work there: a package
;; says so.  Until it's back its worktree stays as it is, on its branch, as
;; that work starts from there; and it isn't removed without asking.
(defvar agent-workspace-work-elsewhere-functions nil
  "Called with an agent, until one says that work of it isn't here.
Work that belongs in its worktree and is somewhere else, on another
machine.  Each returns where, in words that say it of the agent (\"its last
work may still be on buildbox\"), or nil: none.  Until it's nil, the
worktree isn't switched to another branch, brought to the main branch's
tip or removed without asking.  Called often, Emacs waiting: a file read,
never a machine asked.")

(defun agent-workspace--work-elsewhere (agent)
  "Where work of AGENT is that isn't in its worktree, in words, or nil.
As `agent-workspace-work-elsewhere-functions' say; one failing: that's said,
as such work isn't known not to be there."
  (condition-case err
      (run-hook-with-args-until-success 'agent-workspace-work-elsewhere-functions agent)
    (error (concat "whether it left work elsewhere isn't known: " (error-message-string err)))))

(iter-defun agent-workspace--branch-blocker-steps (agent &optional branch)
  "The steps of `agent-workspace-branch-blocker' for AGENT and BRANCH."
  (when-let* ((dir (agent-workspace--worktree-live agent)))
    (let ((head (agent-workspace--worktree-head dir)))
      (unless (and branch (equal head branch))
        (if-let* ((why (agent-workspace--work-elsewhere agent)))
            (format-message "%s's worktree stays on %s: %s" (agent-workspace-agent-name agent) (or head "no branch") why)
          (when (iter-yield-from (agent-workspace--changes-steps dir))
            (format "%s has changes not committed, on %s" (agent-workspace-agent-name agent)
                    (or head "no branch"))))))))

(defun agent-workspace-branch-blocker (agent &optional branch)
  "Why AGENT's worktree can't go to another branch now.

Why AGENT's worktree can't go to another branch now (but BRANCH, if it's
on it), or nil: changes it hasn't committed, or work of it that isn't here
\(`agent-workspace-work-elsewhere-functions')."
  (agent-workspace--git-run (agent-workspace--branch-blocker-steps agent branch) (agent-workspace-agent-project agent)))

(iter-defun agent-workspace--branch-drop-steps (project branch)
  "The steps of `agent-workspace--branch-drop' for PROJECT's BRANCH."
  (when (and (iter-yield-from (agent-workspace--branch-p-steps project branch))
             (not (iter-yield-from (agent-workspace--branch-holder-steps project branch)))
             (not (iter-yield-from (agent-workspace--ahead-p-steps
                                    project branch (iter-yield-from (agent-workspace--main-branch-steps project))))))
    (eql 0 (car (iter-yield (list :in project "branch" "-D" branch))))))

(defun agent-workspace--branch-drop (project branch)
  "PROJECT's BRANCH deleted if it holds nothing new and no worktree has it.
Nothing new: nothing the main branch hasn't.  Non-nil if it was."
  (agent-workspace--git-run (agent-workspace--branch-drop-steps project branch) project))

(iter-defun agent-workspace--branch-switch-steps (agent branch &optional start reset fresh)
  "The steps of `agent-workspace--branch-switch'.
AGENT, BRANCH, START, RESET and FRESH: as it takes them."
  (let* ((project (agent-workspace-agent-project agent))
         (dir (agent-workspace-agent-worktree agent))
         (name (agent-workspace-agent-name agent))
         (rest (agent-workspace-branch name))
         (old (agent-workspace--worktree-head dir))
         (switch (cond (reset (list "--no-track" "-C" branch start))
                       ((and (not fresh) (iter-yield-from (agent-workspace--branch-p-steps dir branch)))
                        (unless (equal old branch) (list branch)))
                       (start (list "--no-track" "-c" branch start))
                       (t (list "-c" branch)))))
    (when switch
      ;; Whoever switches it asks first (`agent-workspace-branch-blocker'), but
      ;; for one it only rests: work of it that isn't here starts from OLD.
      (when-let* ((why (and (not (equal old branch)) (agent-workspace--work-elsewhere agent))))
        (user-error "%s's worktree stays on %s: %s" name (or old "no branch") why))
      (iter-yield-from (apply #'agent-workspace--git-step :in dir "switch" "--quiet" switch)))
    (unless (equal branch rest)
      (iter-yield-from (agent-workspace--branch-note-steps project branch name)))
    ;; Which worktree has which branch: asked again.
    (agent-workspace--git-know project :worktrees nil)
    (when (and old (not (member old (list branch rest))))
      (iter-yield-from (agent-workspace--branch-drop-steps project old)))
    (agent-workspace--branch-sync agent branch)))

(defun agent-workspace--branch-switch (agent branch &optional start reset fresh)
  "AGENT's worktree switched to BRANCH:
made from START if it isn't there (RESET: made there even if it is; no
START: where it is), noted as AGENT's work (but agent/NAME).  FRESH:
BRANCH is known not to be there (`agent-workspace--fresh-branch'), git not
asked again.  The branch it leaves is deleted if it holds nothing the main
branch hasn't (never agent/NAME).  Its branch slot set, said."
  (agent-workspace--git-run (agent-workspace--branch-switch-steps agent branch start reset fresh)
                            (agent-workspace-agent-project agent)))

(defun agent-workspace--branch-sync (agent &optional branch)
  "AGENT's branch slot as its worktree is (BRANCH: the one it's on, known).

AGENT's branch slot as its worktree is (BRANCH: the one it's on, known),
or the one of yours it works in (`agent-workspace-agent-folder'), said to
`agent-workspace-change-functions' (`branch') if it changed.  Off
agent/NAME, no longer held (see AT REST, AT MAIN'S TIP)."
  (when-let* ((dir (agent-workspace--folder-live agent)))
    (let ((branch (or (and (equal dir (agent-workspace-agent-worktree agent)) branch)
                      (agent-workspace--worktree-head dir))))
      (unless (equal branch (agent-workspace-agent-branch agent))
        (setf (agent-workspace-agent-branch agent) branch)
        ;; Back on agent/NAME later, the next session or turn start says
        ;; whether it's held: nothing stale shown meanwhile.
        (unless (equal branch (agent-workspace-branch (agent-workspace-agent-name agent)))
          (agent-workspace--held-set agent nil))
        (agent-workspace--changed agent 'branch)))))

(iter-defun agent-workspace--rest-steps (agent)
  "The steps of `agent-workspace-rest' for AGENT."
  (let* ((project (agent-workspace-agent-project agent))
         (main (iter-yield-from (agent-workspace--main-branch-steps project)))
         (rest (agent-workspace-branch (agent-workspace-agent-name agent))))
    (if (and (iter-yield-from (agent-workspace--branch-p-steps project rest))
             (iter-yield-from (agent-workspace--ahead-p-steps project rest main)))
        (iter-yield-from (agent-workspace--branch-switch-steps agent rest))
      (iter-yield-from (agent-workspace--branch-switch-steps agent rest main t)))))

(defun agent-workspace-rest (agent)
  "AGENT's worktree back at rest, between pieces of work:
on agent/NAME, at the main checkout's branch's tip (made there if it's
gone; left as it is if it holds commits that branch hasn't: work from
before, kept).  Its worktree must have nothing uncommitted."
  (agent-workspace--git-run (agent-workspace--rest-steps agent) (agent-workspace-agent-project agent)))

(iter-defun agent-workspace--branch-elsewhere-steps (agent branch)
  "The steps saying where BRANCH is checked out, if not in AGENT's worktree.
\(DIR . OTHER), OTHER the agent of AGENT's crew whose worktree DIR is, or
nil (your own, the main checkout); nil if nowhere else."
  (let ((project (agent-workspace-agent-project agent))
        (its (lambda (other)
               (when-let* ((worktree (agent-workspace-agent-worktree other)))
                 (file-name-as-directory (file-truename worktree))))))
    (when-let* ((holder (iter-yield-from (agent-workspace--branch-holder-steps project branch)))
                ((not (equal holder (funcall its agent)))))
      (cons holder (seq-find (lambda (other) (equal (funcall its other) holder))
                             (agent-workspace-agents project))))))

(defun agent-workspace--branch-used (other branch)
  "Why BRANCH can't be taken from OTHER by what OTHER does now, or nil.
At work (working, its hand raised), whatever its issue: OTHER's worktree,
on BRANCH, is the folder its session works in; or its branch being changed
in the background already."
  (cond ((memq (agent-workspace-agent-state other) '(working hand))
         (format-message "%s is %s's: it's working on it" branch (agent-workspace-agent-name other)))
        ((agent-workspace--opening-p other)
         (format-message "%s is %s's: its worktree is changing branch" branch (agent-workspace-agent-name other)))))

(iter-defun agent-workspace--branch-held-steps (other branch)
  "The steps saying why BRANCH can't be taken from OTHER, or nil.
OTHER's worktree is on it: used (`agent-workspace--branch-used'), or changes
not committed there."
  (or (agent-workspace--branch-used other branch)
      (when-let* ((why (iter-yield-from (agent-workspace--branch-blocker-steps other))))
        (format-message "%s is %s's: %s" branch (agent-workspace-agent-name other) why))
      ;; Its turn started while git looked.
      (agent-workspace--branch-used other branch)))

;; ITS BRANCH CHANGING IN THE BACKGROUND
;; An agent whose worktree goes to another branch in the background (an issue
;; being given it, its branch taken by another agent) starts no turn there
;; meanwhile: a turn that starts waits for it, and then works on the branch it
;; was on, what gave it the issue seeing that it works. Nobody else changes
;; that branch (`agent-workspace--branch-used'); forgotten, renamed: once it's
;; done.

(defvar agent-workspace--opening (make-hash-table :test #'eq :weakness 'key)
  "An agent whose worktree's branch changes in the background, to (BRANCH).
BRANCH: the one it was on, for a turn that starts meanwhile; nil if
another agent takes it.")

(defvar agent-workspace--opening-waited nil
  "Non-nil while Emacs waits for a worktree's branch to change.
What goes on after it (`agent-workspace--opening-after') waits too.")

(defun agent-workspace--opening-p (agent)
  "Non-nil if AGENT's worktree's branch changes in the background."
  (and (gethash agent agent-workspace--opening) t))

(defun agent-workspace--opening-put (agent how)
  "Note that AGENT's worktree's branch changes in the background, or not.
HOW: `own', for an issue given it; `taken', by another agent; nil, no
longer."
  (if (not how)
      (remhash agent agent-workspace--opening)
    (puthash agent
             (list (when-let* (((eq how 'own))
                               (dir (agent-workspace--worktree-live agent)))
                     (agent-workspace--worktree-head dir)))
             agent-workspace--opening)))

(defun agent-workspace--opening-wait (agent)
  "Wait for AGENT's worktree's branch, if it changes in the background.
Return (BRANCH), as `agent-workspace--opening' had it; nil: it didn't."
  (when-let* ((entry (gethash agent agent-workspace--opening)))
    (let ((agent-workspace--opening-waited t))
      (while (agent-workspace--opening-p agent)
        (accept-process-output nil 0.02)))
    entry))

(defun agent-workspace--opening-after (function)
  "Call FUNCTION, once nothing waits for a worktree's branch to change.
Not in the middle of the turn that starts, or of what forgets the agent."
  (if agent-workspace--opening-waited
      (run-at-time 0.02 nil #'agent-workspace--opening-after function)
    (funcall function)))

(iter-defun agent-workspace--opening-steps (agent steps)
  "STEPS, which take AGENT's worktree's branch: its turn waits for them."
  (agent-workspace--opening-put agent 'taken)
  (unwind-protect (iter-yield-from steps)
    (agent-workspace--opening-put agent nil)))

(iter-defun agent-workspace--issue-held-steps (agent issue &optional type title labels)
  "The steps saying why AGENT can't have ISSUE's branch yet, or nil.
Another of its crew uses it.  ISSUE of TYPE, titled TITLE, with LABELS (see
`agent-workspace-issue-branch-open'): its branch in the project
\(`agent-workspace--branch-held-steps'), then in the other repositories LABELS
name (`agent-workspace--repositories-held').  It passes by itself, once
that agent is done there: no failure of AGENT's."
  (when (agent-workspace--worktree-live agent)
    (let* ((type (or type (and (fboundp 'agent-workspace-issue-type)
                               (agent-workspace-issue-type (agent-workspace-agent-project agent) issue))))
           (branch (iter-yield-from (agent-workspace--issue-branch-for-steps agent issue type title)))
           (other (and branch (cdr (iter-yield-from (agent-workspace--branch-elsewhere-steps agent branch))))))
      (or (and other (iter-yield-from (agent-workspace--branch-held-steps other branch)))
          (iter-yield-from (agent-workspace--repositories-held agent issue type title labels))))))

(iter-defun agent-workspace--branch-open-steps (agent branch &optional start)
  "The steps of `agent-workspace-branch-open' for AGENT, BRANCH and START."
  (unless (equal (agent-workspace--worktree-head (agent-workspace-agent-worktree agent)) branch)
    (when-let* ((why (iter-yield-from (agent-workspace--branch-blocker-steps agent branch))))
      (user-error "%s" why))
    (when-let* ((elsewhere (iter-yield-from (agent-workspace--branch-elsewhere-steps agent branch))))
      (let ((other (cdr elsewhere)))
        (unless other
          (user-error "%s" (iter-yield-from (agent-workspace--branch-yours-steps
                                             (agent-workspace-agent-project agent) branch))))
        (when-let* ((why (iter-yield-from (agent-workspace--branch-held-steps other branch))))
          (user-error "%s" why))
        (iter-yield-from (agent-workspace--opening-steps other (agent-workspace--rest-steps other)))))
    (iter-yield-from (agent-workspace--branch-switch-steps agent branch start))))

(defun agent-workspace-branch-open (agent branch &optional start)
  "AGENT's worktree on BRANCH, for its next work:
made from START if it isn't there, else checked out again.  Checked out
in another agent's worktree, that agent at rest (not working, nothing
uncommitted there), it's taken from it: that agent rests
\(`agent-workspace-rest').  A user error, nothing changed, if it can't
be: AGENT's worktree has changes not committed, or BRANCH is held."
  (agent-workspace--git-run (agent-workspace--branch-open-steps agent branch start)
                            (agent-workspace-agent-project agent)))

(iter-defun agent-workspace--issue-branch-there-steps (project issue type &optional title)
  "The steps finding the branch of PROJECT for ISSUE of TYPE, titled TITLE.
The one there already, as it'd be named now, else the issue's by its id,
whatever its type and words (TYPE/ID, TYPE/ID-...: its title changed
since, or named otherwise before); none, as it'd be named now
\(`agent-workspace-issue-branch')."
  (let* ((branch (agent-workspace-issue-branch issue type title))
         (there (iter-yield-from (agent-workspace--branches-steps project))))
    (or (car (member branch there))
        (seq-find (lambda (other)
                    (and (not (string-prefix-p "agent/" other))
                         (string-match-p (concat "\\`[^/]+/" (regexp-quote issue) "\\(?:-\\|\\'\\)") other)))
                  there)
        branch)))

(declare-function agent-workspace-mode-of "agent-workspace-session")

;; NO BRANCH FOR ONE THAT CAN'T EDIT
;; An agent that can't edit (its role denies Edit and Write: the scribe, the
;; investigator, the reviewer...; or in plan mode) never commits: no branch
;; is made for it, for a prompt or an issue, and it stays on agent/NAME. An
;; issue's branch already there (a builder's) is still checked out for it:
;; a reviewer reviews on it. Its role or mode changed, from its next turn.
(defun agent-workspace-edits-p (agent &optional issue)
  "Non-nil if AGENT can edit files (see NO BRANCH FOR ONE THAT CAN'T EDIT).
With ISSUE's role, if AGENT is a worker being given it."
  (let* ((role (agent-workspace--role-on agent issue))
         (deny (plist-get role :deny)))
    (not (or (and (member "Edit" deny) (member "Write" deny))
             (equal (if (agent-workspace-worker-p agent)
                        (agent-workspace-role-mode role (agent-workspace-role-kind role))
                      (agent-workspace-mode-of agent))
                    "plan")))))

(iter-defun agent-workspace--issue-branch-for-steps (agent issue type title)
  "The steps finding the branch AGENT works on ISSUE (of TYPE, titled TITLE) on.
The issue's (`agent-workspace--issue-branch-there-steps'); for an agent that
can't edit, only if it's there already, else nil (see NO BRANCH FOR ONE
THAT CAN'T EDIT)."
  (let* ((project (agent-workspace-agent-project agent))
         (branch (iter-yield-from (agent-workspace--issue-branch-there-steps project issue type title))))
    (when (or (agent-workspace-edits-p agent issue)
              (member branch (iter-yield-from (agent-workspace--branches-steps project))))
      branch)))

(iter-defun agent-workspace--issue-branch-go-steps (agent issue type title)
  "The steps putting AGENT's worktree on ISSUE's branch.

The steps putting AGENT's worktree on the branch of ISSUE, of TYPE, titled
TITLE (`agent-workspace--issue-branch-for-steps'), made from the main
checkout's branch if need be; none for it, or a worktree of yours that has it
borrowed (worktree-borrow.el): at rest, on agent/NAME.  Then its
worktrees of the other repositories ISSUE's labels name, on its branch
there (worktree-repositories.el): each checked first, nothing changed if one
can't be had."
  (let ((branch (iter-yield-from (agent-workspace--issue-branch-for-steps agent issue type title)))
        (project (agent-workspace-agent-project agent))
        (plan (iter-yield-from (agent-workspace--repositories-check agent issue type title))))
    (cond ((agent-workspace--borrow-for agent issue)
           ;; Its own waits for it: as it is, if it holds work.
           (unless (or (equal (agent-workspace--worktree-head (agent-workspace-agent-worktree agent))
                              (agent-workspace-branch (agent-workspace-agent-name agent)))
                       (iter-yield-from (agent-workspace--branch-blocker-steps agent)))
             (iter-yield-from (agent-workspace--rest-steps agent))))
          (branch
           (iter-yield-from (agent-workspace--branch-open-steps
                             agent branch (iter-yield-from (agent-workspace--main-branch-steps project)))))
          ((not (equal (agent-workspace--worktree-head (agent-workspace-agent-worktree agent))
                       (agent-workspace-branch (agent-workspace-agent-name agent))))
           (iter-yield-from (agent-workspace--rest-steps agent))))
    (when plan
      (iter-yield-from (agent-workspace--repositories-open agent plan)))))

(iter-defun agent-workspace--issue-branch-open-steps (agent issue type title)
  "The steps of `agent-workspace-issue-branch-open', ISSUE's labels noted.
AGENT, ISSUE, TYPE and TITLE: as it takes them."
  (when (agent-workspace--worktree-live agent)
    (let ((type (or type (and (fboundp 'agent-workspace-issue-type)
                              (agent-workspace-issue-type (agent-workspace-agent-project agent) issue)))))
      (if (agent-workspace--in-turn-p agent)
          (progn (puthash agent (list issue type title) agent-workspace--branch-next)
                 ;; For its prompt, which says where they'll be.
                 (iter-yield-from (agent-workspace--repositories-plan-go agent issue type title)))
        (remhash agent agent-workspace--branch-next)
        (iter-yield-from (agent-workspace--issue-branch-go-steps agent issue type title))))))

(defun agent-workspace-issue-branch-open (agent issue &optional type title)
  "AGENT given ISSUE.

AGENT given ISSUE (of TYPE, bd's issue_type; not given: as its issues
were last fetched, issues.el), titled TITLE: its worktree on the issue's
branch (`agent-workspace-issue-branch': TYPE/ID-SLUG), made from the main
checkout's branch as it is then, or checked out again (the issue given
back, whatever its branch's words); for an agent that can't edit, only one
there already (see NO BRANCH FOR ONE THAT CAN'T EDIT); its worktrees of the
other repositories ISSUE's labels name with it (worktree-repositories.el: its
labels asked of bd now).  Now, or if AGENT is working, as its next turn starts
\(the issue's prompt, queued).  A user error if it can't be now
\(`agent-workspace-branch-open').  Nothing without its worktree."
  (when (agent-workspace--worktree-live agent)
    (agent-workspace--opening-wait agent)
    (agent-workspace--repositories-given agent issue)
    (agent-workspace--git-run (agent-workspace--issue-branch-open-steps agent issue type title)
                              (agent-workspace-agent-project agent))))

(iter-defun agent-workspace--issue-branch-take-steps (agent issue type title labels)
  "The steps opening ISSUE's branch, claimed for AGENT: nil, else why it's held.
Another agent uses it still (`agent-workspace--issue-held-steps'): nothing
changed.  TYPE, TITLE and LABELS: ISSUE's."
  (or (iter-yield-from (agent-workspace--issue-held-steps agent issue type title labels))
      (progn (iter-yield-from (agent-workspace--issue-branch-open-steps agent issue type title))
             nil)))

(cl-defun agent-workspace--issue-branch-then (agent issue type title then &key take known before)
  "`agent-workspace-issue-branch-open' in the background, for AGENT.
ISSUE, TYPE and TITLE: as it takes them, ISSUE's labels known
\(`agent-workspace--issue-known').  THEN is called with WHY, nil or why it
couldn't be, and HELD, nil unless TAKE: why another agent uses the branch
still, nothing changed then (TAKE: (LABELS), ISSUE's, claimed for it by the
coordinator).
KNOWN: what git said of the project (`agent-workspace--git-known').
BEFORE: called with a function of no argument once the branch is open, not
when it couldn't be; THEN is called once BEFORE calls that one, which it
always does, in the background or not.  Until then the branch is still
changing for a turn that starts: it goes back to the one AGENT was on."
  (if-let* ((why (condition-case err
                     (progn (agent-workspace--repositories-given agent issue) nil)
                   (error (error-message-string err)))))
      (funcall then why nil)
    (agent-workspace--opening-soon
     agent
     (lambda ()
       (agent-workspace--opening-put agent 'own)
       (agent-workspace--git-go
        (if take
            (agent-workspace--issue-branch-take-steps agent issue type title (car take))
          (agent-workspace--issue-branch-open-steps agent issue type title))
        (agent-workspace-agent-project agent)
        (lambda (why held)
          (let ((end (lambda ()
                       (agent-workspace--opening-put agent nil)
                       (agent-workspace--repositories-late agent)
                       (agent-workspace--opening-after (lambda () (funcall then why (and take held)))))))
            (if (and before (not why) (not (and take held)))
                (funcall before end)
              (funcall end))))
        known)))))

(defun agent-workspace--opening-soon (agent function)
  "Call FUNCTION once AGENT's worktree's branch no longer changes: now, or then."
  (if (agent-workspace--opening-p agent)
      (run-at-time 0.05 nil #'agent-workspace--opening-soon agent function)
    (funcall function)))

(defun agent-workspace--issue-branch-undo (agent issue)
  "AGENT, ISSUE's branch opened for it, didn't get ISSUE: its worktree rests.
In the background (`agent-workspace-rest'), its worktrees of other
repositories tidied after.  As it is, if it isn't on that
branch, holds changes not committed, or AGENT is in a turn.  A worktree of
yours borrowed for ISSUE: no longer."
  (agent-workspace--borrow-undo agent issue)
  (when-let* ((dir (agent-workspace--worktree-live agent))
              ((not (agent-workspace--in-turn-p agent)))
              ((not (equal (agent-workspace-agent-issue agent) issue)))
              (head (agent-workspace--worktree-head dir))
              ((agent-workspace--issue-branch-p head issue)))
    (agent-workspace--opening-soon
     agent
     (lambda ()
       (agent-workspace--opening-put agent 'taken)
       (agent-workspace--git-go (agent-workspace--issue-branch-undo-steps agent) (agent-workspace-agent-project agent)
                                (lambda (_why _)
                                  (agent-workspace--opening-put agent nil)
                                  ;; Its worktrees of other repositories too.
                                  (agent-workspace--repositories-changed-h agent 'issue)))))))

(iter-defun agent-workspace--issue-branch-undo-steps (agent)
  "The steps of `agent-workspace--issue-branch-undo' for AGENT."
  (unless (iter-yield-from (agent-workspace--branch-blocker-steps agent))
    (iter-yield-from (agent-workspace--rest-steps agent))))

(iter-defun agent-workspace--pairs-held-steps (pairs)
  "The steps finding those of PAIRS whose agent can't have the issue's branch.
As `agent-workspace--pairs-held-then' has them."
  (let (held)
    (pcase-dolist (`(,issue . ,agent) pairs)
      ;; git not saying: it's found, and said, as the branch is opened.
      (when-let* ((why (condition-case nil
                           (iter-yield-from (agent-workspace--issue-held-steps
                                             agent (plist-get issue :id) (plist-get issue :type) (plist-get issue :title)
                                             (plist-get issue :labels)))
                         (error nil))))
        (push (list (plist-get issue :id) (agent-workspace-agent-name agent) why) held)))
    (nreverse held)))

(defun agent-workspace--pairs-held-then (project pairs then)
  "THEN called with those of PAIRS whose agent can't have the branch yet.
PAIRS: (ISSUE . AGENT) of PROJECT each, ISSUE a plist.  Another agent uses it
\(`agent-workspace--issue-held-steps'): (ID NAME WHY) each, NAME the agent's.
In the background."
  (agent-workspace--git-go (agent-workspace--pairs-held-steps pairs) project
                           (lambda (_why held) (funcall then held))))

(defun agent-workspace-branch-quiet (agent text)
  "TEXT, sent to AGENT, is no work of its own.

TEXT, sent to AGENT, is no work of its own (it's told of a merge, given
an event): the turn it starts makes no branch."
  (puthash agent (cons text (gethash agent agent-workspace--branch-quiet)) agent-workspace--branch-quiet))

(defun agent-workspace--branch-quiet-p (agent prompt)
  "Non-nil if PROMPT holds a text sent to AGENT that's no work of its own.

Non-nil if PROMPT holds a text sent to AGENT that's no work of its own
\(`agent-workspace-branch-quiet'): forgotten then."
  (when-let* ((texts (gethash agent agent-workspace--branch-quiet))
              (text (and (stringp prompt) (seq-find (lambda (text) (string-search text prompt)) texts))))
    (puthash agent (remove text texts) agent-workspace--branch-quiet)
    t))

(defconst agent-workspace--branch-folders
  '("agent" "fix" "feat" "task" "chore" "epic" "decision" "docs" "spike")
  "The folders of the branches the app makes.

The folders of the branches the app makes (agent/NAME, an issue's
TYPE/ID-...): never a prompt's branch's name, which would block them all.")

(defun agent-workspace--fresh-branch (project slug)
  "A name for a branch of PROJECT from SLUG that's free:
SLUG, else SLUG-2, SLUG-3... (\"work\" for an empty SLUG). Not free: a
branch's name, the folder of branches there (git can't have both: docs
and docs/x), or one of `agent-workspace--branch-folders'."
  (let* ((slug (if (string-empty-p slug) "work" slug))
         (there (agent-workspace--branches project))
         (taken (lambda (name)
                  (or (member name there)
                      (member name agent-workspace--branch-folders)
                      (seq-some (lambda (branch) (string-prefix-p (concat name "/") branch)) there)))))
    (if (funcall taken slug)
        (cl-loop for n from 2
                 for name = (format "%s-%d" slug n)
                 unless (funcall taken name) return name)
      slug)))

(defun agent-workspace--branch-say (agent text)
  "TEXT said of AGENT: in its room (once there's one), and as a message."
  (message "%s %s" (agent-workspace-agent-name agent) text)
  (when (fboundp 'agent-workspace-room-post)
    (agent-workspace-room-post (agent-workspace-agent-project agent)
                               :kind 'note :agent (agent-workspace-agent-name agent) :text text)))

;; AT REST, AT MAIN'S TIP
;; An agent at rest (on agent/NAME) is brought to the main checkout's
;; branch's tip as its session starts (made, woken, restarted: before its
;; agent reads CLAUDE.md, skills and settings there, kept for the whole
;; session), and as each of its turns starts, before its agent gets the
;; prompt: it reads what the main checkout has, and a branch made for its
;; prompt starts there. A fast-forward, local (nothing fetched). Its own
;; commits there (work from before) or changes not committed: it stays
;; where it is, said once (as its session starts or at a turn, not again
;; until that changes), and marked held (a ⚠ on its line and its minimap
;; lane, `held' in status) until a session or turn start finds it free, or
;; it leaves agent/NAME. An agent that can't edit never leaves agent/NAME
;; (NO BRANCH FOR ONE THAT CAN'T EDIT) and is never merged: this alone keeps
;; it current. Another branch (an issue's, a builder's a reviewer is on) is
;; never moved, nor anything for a prompt steered into a turn running.
;; Emacs waits for each git command here, seconds on a busy machine: what
;; git's files say (the main checkout's branch, both branches' commits) is
;; read from them, so a turn at main's tip runs none.
(defcustom agent-workspace-rest-follows-main t
  "Non-nil: an agent at rest follows the main checkout's branch.

Non-nil: an agent at rest follows the main checkout's branch, agent/NAME
fast-forwarded to its tip as its session starts and as each of its turns
starts (see AT REST, AT MAIN'S TIP).  nil: agent/NAME moves only as the
agent's branch is merged."
  :type 'boolean
  :group 'agent-workspace)

(defvar agent-workspace--rest-held (make-hash-table :test #'eq :weakness 'key)
  "An agent at rest left behind the main branch: what was said of it.

An agent at rest left behind the main branch: what was said of it
\(\"stays on agent/ada, behind main: it has changes not committed\"),
not said again at its next turns, and shown until it's free (see AT
REST, AT MAIN'S TIP).")

(defun agent-workspace--held (agent)
  "Why AGENT, at rest, is held behind the main branch, or nil.

Why AGENT, at rest, is held behind the main branch: \"stays on agent/ada,
behind main: it holds commits main hasn't\", as its session or last turn
started found it (see AT REST, AT MAIN'S TIP); nil once one finds it
free, or it leaves agent/NAME."
  (gethash agent agent-workspace--rest-held))

(defun agent-workspace--held-set (agent why)
  "AGENT held behind the main branch for WHY (a string), or not (nil).
Said to `agent-workspace-change-functions' (`held') if it changed."
  (unless (equal why (agent-workspace--held agent))
    (if why
        (puthash agent why agent-workspace--rest-held)
      (remhash agent agent-workspace--rest-held))
    (agent-workspace--changed agent 'held)))

(defun agent-workspace--rest-follow (agent dir head)
  "AGENT's worktree DIR, on HEAD, at the main checkout's branch's tip.

AGENT's worktree DIR, on HEAD, fast-forwarded to the main checkout's
branch's tip if HEAD is agent/NAME, behind it, holding nothing it hasn't
and no changes not committed; else left as it is, said once and marked
held until it's free (see AT REST, AT MAIN'S TIP).  A failure is said,
never signalled."
  (let ((why (and agent-workspace-rest-follows-main
                  (equal head (agent-workspace-branch (agent-workspace-agent-name agent)))
                  (condition-case err
                      (agent-workspace--rest-behind agent dir head)
                    (error (format "stays on %s: %s" head (error-message-string err)))))))
    (unless (equal why (agent-workspace--held agent))
      (agent-workspace--held-set agent why)
      (when why
        (agent-workspace--branch-say agent why)))))

(defun agent-workspace--rest-behind (agent dir head)
  "Why AGENT's worktree DIR stays on HEAD, behind the main branch, or nil.

Why AGENT's worktree DIR stays on HEAD (agent/NAME), behind the main
checkout's branch: \"stays on agent/ada, behind main: it has changes
not committed\".  nil: at its tip (fast-forwarded there now, if need
be), or ahead of it."
  (let* ((project (agent-workspace-agent-project agent))
         (main (agent-workspace-main-branch project))
         (at (agent-workspace--branch-commit project head))
         (tip (agent-workspace--branch-commit project main))
         (own (agent-workspace--ahead-p project head main))
         (why (cond ((if (and at tip (not own))
                         ;; Nothing of its own: behind, if not at the same commit.
                         (equal at tip)
                       (not (agent-workspace--ahead-p project main head)))
                     nil)
                    ((agent-workspace--work-elsewhere agent))
                    (own (format "it holds commits %s hasn't" main))
                    ((agent-workspace--changes dir) "it has changes not committed")
                    (t (let ((default-directory dir))
                         (condition-case err
                             (progn (agent-workspace--git "merge" "--ff-only" "--quiet" main) nil)
                           (user-error (error-message-string err))))))))
    (and why (format "stays on %s, behind %s: %s" head main why))))

(defun agent-workspace--turn-branch (agent prompt &optional steer)
  "AGENT's turn starts, with PROMPT.

AGENT's turn starts, with PROMPT (agent-shell's input-submitted, before
its agent gets it): at rest, its worktree brought to the main branch's
tip first (see AT REST, AT MAIN'S TIP).  Then on the branch of the issue
it was given while it worked; else, at rest (on agent/NAME, holding
nothing the main branch hasn't) and given work (not a / command, nor
something it's told: `agent-workspace-branch-quiet'), on a new branch
named from PROMPT's first words, where it is: not an agent that can't
edit (see NO BRANCH FOR ONE THAT CAN'T EDIT).  What can't be done is
said, never signalled.  STEER: PROMPT steered into the turn running:
nothing switched or moved (the issue's branch waits for its next turn),
PROMPT's quiet mark taken."
  (if steer
      (agent-workspace--branch-quiet-p agent prompt)
    (agent-workspace--turn-branch-1 agent prompt)))

(defun agent-workspace--turn-branch-1 (agent prompt)
  "`agent-workspace--turn-branch' for AGENT's turn that starts, with PROMPT."
  (when-let* (((agent-workspace--worktree-live agent))
              ;; One of yours, borrowed: on its issue's branch, never moved.
              (dir (agent-workspace--folder-live agent))
              (was (or (agent-workspace--opening-wait agent) t)))
    (condition-case err
        (let* ((project (agent-workspace-agent-project agent))
               (_ (agent-workspace--turn-branch-back agent (car-safe was)))
               (head (agent-workspace--worktree-head dir))
               (next (gethash agent agent-workspace--branch-next))
               (quiet (agent-workspace--branch-quiet-p agent prompt)))
          ;; At the main branch's tip first: a branch made for PROMPT starts there.
          (agent-workspace--rest-follow agent dir head)
          ;; Its slot as its worktree is (switched by hand meanwhile).
          (agent-workspace--branch-sync agent head)
          (cond
           ;; Given back meanwhile (killed): no longer its.
           ((and next (progn (remhash agent agent-workspace--branch-next)
                             (equal (car next) (agent-workspace-agent-issue agent))))
            (condition-case err
                (agent-workspace--git-run (apply #'agent-workspace--issue-branch-go-steps agent next) project)
              (user-error
               (agent-workspace--branch-say
                agent (format "stays on %s for %s: %s" (or head "no branch") (car next)
                              (error-message-string err))))))
           ((and (not quiet) (stringp prompt)
                 (agent-workspace-edits-p agent)
                 (not (string-prefix-p "/" (string-trim-left prompt)))
                 (equal head (agent-workspace-branch (agent-workspace-agent-name agent)))
                 (not (agent-workspace--ahead-p project head (agent-workspace-main-branch project)))
                 (not (agent-workspace--work-elsewhere agent)))
            (agent-workspace--branch-switch
             agent (agent-workspace--fresh-branch project (agent-workspace-slug prompt)) nil nil t))))
      (error (agent-workspace--branch-say agent (concat "got no branch of its own: " (error-message-string err)))))))

(defun agent-workspace--turn-branch-back (agent was)
  "AGENT's turn starts as its worktree got an issue's branch: back on WAS.
WAS: the branch it was on, or nil.  The issue's is opened as its next turn
starts, if it gets it."
  (cond ((member was (list nil (agent-workspace--worktree-head (agent-workspace-agent-worktree agent)))))
        ((equal was (agent-workspace-branch (agent-workspace-agent-name agent))) (agent-workspace-rest agent))
        (t (agent-workspace--branch-switch agent was))))

;; ====== ITS WORK ======

(iter-defun agent-workspace--main-branch-steps (project)
  "The steps of `agent-workspace-main-branch' for PROJECT."
  (or (agent-workspace--git-said project :main)
      (agent-workspace--git-know
       project :main
       ;; Its line without a space: a warning of git's comes with it.
       (cl-flet ((name (output)
                   (seq-find (lambda (line) (not (string-search " " line))) (split-string output "\n" t))))
         (or (agent-workspace--main-head project)
             (name (cdr (iter-yield (list :in project "branch" "--show-current"))))
             (name (iter-yield-from (agent-workspace--git-step :in project "rev-parse" "HEAD"))))))))

(defun agent-workspace-main-branch (project)
  "The branch PROJECT's main checkout is on (\"main\"), or its commit.
Read from its .git/HEAD.  git is asked when that doesn't say, once while an
agent is made (`agent-workspace--git-known')."
  (agent-workspace--git-run (agent-workspace--main-branch-steps project) project))

(iter-defun agent-workspace--worktree-work-steps (agent)
  "The steps of `agent-workspace-worktree-work' for AGENT."
  (let* ((project (agent-workspace-agent-project agent))
         (dir (agent-workspace-agent-worktree agent))
         (main (iter-yield-from (agent-workspace--main-branch-steps project)))
         (changes (and dir (file-directory-p dir)
                       (iter-yield-from (agent-workspace--changes-steps dir))))
         (commits nil))
    (dolist (branch (iter-yield-from (agent-workspace--agent-branches-steps agent)))
      (when-let* ((lines (split-string (iter-yield-from (agent-workspace--git-step
                                                         :in project "log" "--oneline" (concat main ".." branch)))
                                       "\n" t)))
        (push (cons branch lines) commits)))
    (append (list :changes changes :commits (nreverse commits))
            (when-let* ((where (agent-workspace--work-elsewhere agent)))
              (list :elsewhere where)))))

(defun agent-workspace-worktree-work (agent)
  "What AGENT's worktree holds that the main checkout hasn't:
a plist, :changes (git status's lines: not committed), :commits (each
of its branches with commits not on the main checkout's branch, the one
it's on first: (BRANCH LINE...), a line a commit; see
`agent-workspace-agent-branches'), and if work of it isn't in it, :elsewhere
\(where that is, in words: `agent-workspace-work-elsewhere-functions')."
  (let ((project (agent-workspace-agent-project agent)))
    (agent-workspace--with-git-known project
      (agent-workspace--git-run (agent-workspace--worktree-work-steps agent) project))))

(defun agent-workspace-branch-ahead (agent)
  "How many commits the branch AGENT is on has that the main checkout's hasn't."
  (length (cdr (assoc (agent-workspace-agent-branch agent)
                      (plist-get (agent-workspace-worktree-work agent) :commits)))))

;; REMOVED
;; Its worktree, then its branches, as `agent-workspace-forget' says: while
;; Emacs waits, or in the background (`agent-workspace--worktree-drop-go', in
;; core.el), what it holds looked at again right before.

(iter-defun agent-workspace--worktree-remove-steps (project dir &optional force)
  "The steps removing PROJECT's worktree DIR; FORCE: whatever it holds.
Failing, it's locked again, as it was."
  (let ((locked (plist-get (iter-yield-from (agent-workspace--worktree-entry-steps project dir)) :locked))
        (folder (directory-file-name dir)))
    (iter-yield-from (agent-workspace--worktree-unlock-steps project dir))
    (condition-case err
        (iter-yield-from (apply #'agent-workspace--git-step :in project "worktree" "remove"
                                (if force (list "--force" folder) (list folder))))
      (error
       (when locked
         (iter-yield `(:in ,project "worktree" "lock" ,@(and (stringp locked) (list "--reason" locked)) ,folder)))
       (signal (car err) (cdr err))))
    ;; Which worktree has which branch: as it's now.
    (let ((here (file-name-as-directory (file-truename dir))))
      (agent-workspace--git-know
       project :worktrees (seq-remove (lambda (worktree) (equal (plist-get worktree :dir) here))
                                      (agent-workspace--git-said project :worktrees))))))

(iter-defun agent-workspace--lone-commit-steps (dir &optional branch)
  "The steps saying whether the worktree DIR's HEAD holds a commit on no branch.
BRANCH, one that goes with its agent, isn't counted; nor may it hold one."
  (not (string-empty-p
        (iter-yield-from
         (apply #'agent-workspace--git-step :in dir
                `("rev-list" "--max-count=1" "HEAD" ,@(and branch (list (concat "refs/heads/" branch)))
                  "--not" ,@(and branch (list (concat "--exclude=" branch))) "--branches"))))))

(iter-defun agent-workspace--worktree-gone-steps (agent &optional force)
  "The steps removing AGENT's worktree, then its branches.
FORCE: whatever they hold.  Else nothing not committed (an error, git's),
nor a commit on no branch, nor work that isn't here yet, is lost, and its
branches with commits the main branch hasn't stay: they return them."
  (let* ((project (agent-workspace-agent-project agent))
         (dir (agent-workspace-agent-worktree agent))
         (branches (iter-yield-from (agent-workspace--agent-branches-steps agent)))
         (stay nil))
    (when (and dir (iter-yield-from (agent-workspace--worktree-entry-steps project dir)))
      (when-let* ((why (and (not force) (agent-workspace--work-elsewhere agent))))
        (user-error "Its work isn't all here: %s" why))
      (when (and (not force) (agent-workspace--worktree-live agent)
                 (not (agent-workspace--worktree-head dir))
                 (iter-yield-from (agent-workspace--lone-commit-steps dir)))
        (user-error "It has a commit no branch holds"))
      (iter-yield-from (agent-workspace--worktree-remove-steps project dir force)))
    (dolist (branch branches)
      (if force
          (when (iter-yield-from (agent-workspace--branch-p-steps project branch))
            (iter-yield-from (agent-workspace--git-step :in project "branch" "-D" branch)))
        (unless (iter-yield-from (agent-workspace--branch-drop-steps project branch))
          (push branch stay))))
    (nreverse stay)))

(defun agent-workspace--work-unknown-p (work shown)
  "Non-nil if WORK (`agent-workspace-worktree-work') holds more than SHOWN.
SHOWN: what it was known to hold, or nil: nothing."
  (or (and (plist-get work :elsewhere) (not (equal (plist-get work :elsewhere) (plist-get shown :elsewhere))))
      (seq-difference (plist-get work :changes) (plist-get shown :changes))
      (seq-difference (seq-mapcat #'cdr (plist-get work :commits))
                      (seq-mapcat #'cdr (plist-get shown :commits)))))

(iter-defun agent-workspace--worktree-leave-steps (agent how &optional shown)
  "The steps of what becomes of AGENT's worktrees as it's forgotten: HOW.
HOW: as `agent-workspace-forget' has it.  `remove': if its worktree holds no
more than SHOWN, what it was known to hold.  Its worktrees of other
repositories too (worktree-repositories.el).  They return a plist, :holds (the
work found, its worktree kept), :stay (the branches with work, in words) and
:why (what failed)."
  (let ((project (agent-workspace-agent-project agent))
        holds stay why)
    (condition-case err
        (pcase how
          ('remove
           (let ((work (iter-yield-from (agent-workspace--worktree-work-steps agent))))
             (if (agent-workspace--work-unknown-p work shown)
                 (setq holds work)
               (iter-yield-from (agent-workspace--worktree-gone-steps agent t)))))
          ('tidy (setq stay (iter-yield-from (agent-workspace--worktree-gone-steps agent)))))
      (error (setq why (error-message-string err))
             (agent-workspace--git-know project :worktrees nil)))
    ;; One of them kept says so itself.
    (when (and (eq how 'tidy) (not why))
      (setq stay (append stay (iter-yield-from (agent-workspace--repositories-gone-steps agent)))))
    (iter-yield-from (agent-workspace--repositories-tidy-steps agent t))
    (list :holds holds :stay stay :why why)))

(defun agent-workspace-worktree-remove (agent)
  "AGENT's worktree removed, and its branches deleted.

AGENT's worktree removed, and its branches deleted
\(`agent-workspace-agent-branches'), whatever they hold."
  (let ((project (agent-workspace-agent-project agent)))
    (agent-workspace--with-git-known project
      (agent-workspace--git-run (agent-workspace--worktree-gone-steps agent t) project))))

(defun agent-workspace--ask-about-work (agent work)
  "Ask whether to keep AGENT's worktree, which holds WORK.

Ask whether to keep AGENT's worktree, which holds WORK (see
`agent-workspace-worktree-work'), shown meanwhile: `keep' or `remove'."
  (let ((buffer (get-buffer-create (format "*%s's work*" (agent-workspace-agent-name agent)))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "%s's worktree, %s, on %s, %s.\n"
                        (agent-workspace-agent-name agent)
                        (abbreviate-file-name
                         ;; Being made still: none yet, its branch there before.
                         (or (agent-workspace-agent-worktree agent)
                             (agent-workspace-worktree-directory (agent-workspace-agent-project agent)
                                                                 (agent-workspace-agent-name agent))))
                        (or (agent-workspace-agent-branch agent) "no branch")
                        (if (or (plist-get work :changes) (plist-get work :commits))
                            "holds work the main checkout hasn't"
                          "hasn't all its work")))
        (when-let* ((where (plist-get work :elsewhere)))
          (insert "\nNot here:\n  " where "\n"))
        (when-let* ((changes (plist-get work :changes)))
          (insert "\nNot committed:\n" (mapconcat (lambda (line) (concat "  " line)) changes "\n") "\n"))
        (when-let* ((commits (plist-get work :commits)))
          (insert (format "\nNot on %s:\n" (agent-workspace-main-branch (agent-workspace-agent-project agent)))
                  (mapconcat (lambda (branch)
                               (concat "  " (car branch) "\n"
                                       (mapconcat (lambda (line) (concat "    " line)) (cdr branch) "\n")))
                             commits "\n")
                  "\n")))
      (special-mode))
    (unwind-protect
        (save-window-excursion
          (pop-to-buffer buffer)
          (if (eq (car (read-multiple-choice
                        (format "Forget %s: its worktree " (agent-workspace-agent-name agent))
                        '((?k "keep it" "Keep its worktree and branches, as they are")
                          (?r "remove it anyway" "Remove its worktree and delete its branches, losing this work"))))
                  ?r)
              'remove
            'keep))
      (kill-buffer buffer))))

(defun agent-workspace--worktree-tidy (agent)
  "AGENT's worktree removed, none of its work.
Not one with changes not committed (an error, git's), nor a commit on no
branch.  Its branches that hold nothing the main branch hasn't are deleted,
the others stay: return them."
  (let ((project (agent-workspace-agent-project agent)))
    (agent-workspace--with-git-known project
      (agent-workspace--git-run (agent-workspace--worktree-gone-steps agent) project))))

(defun agent-workspace-worktree-fate (agent &optional how work)
  "What becomes of AGENT's worktree as AGENT is forgotten:
HOW (`keep', `remove' or `tidy'), or if nil, `remove' when it holds nothing the
main checkout hasn't, and all its work is here, else what you choose, shown
what it holds: WORK
\(`agent-workspace-worktree-work'), if known."
  (or how
      (let ((work (or work (agent-workspace-worktree-work agent))))
        (if (or (plist-get work :changes) (plist-get work :commits) (plist-get work :elsewhere))
            (agent-workspace--ask-about-work agent work)
          'remove))))

;; ====== REVIEW AND MERGE ======

(declare-function magit-diff-range "ext:magit-diff")
(declare-function magit-log-other "ext:magit-log")
(declare-function magit-log-arguments "ext:magit-log")

(defun agent-workspace-read-branch (agent prompt)
  "One of AGENT's branches, read with PROMPT (a format: AGENT's name):
the one it's on, unless others of its hold commits the main checkout's
branch hasn't: then you're asked, the one it's on first."
  ;; Its slot as its worktree is (the agent renamed its branch since).
  (agent-workspace--branch-sync agent)
  (let* ((work (mapcar #'car (plist-get (agent-workspace-worktree-work agent) :commits)))
         (choices (delete-dups (delq nil (cons (agent-workspace-agent-branch agent) work)))))
    (cond ((cdr choices)
           (completing-read (format prompt (agent-workspace-agent-name agent)) choices nil t nil nil
                            (car choices)))
          (choices (car choices))
          (t (user-error "%s is on no branch" (agent-workspace-agent-name agent))))))

(defun agent-workspace-review (agent &optional branch)
  "Show what AGENT's BRANCH (default: the one it's on)
changed since it left the main checkout's branch (MAIN...BRANCH): in
magit, else as a diff."
  (interactive (let ((agent (agent-workspace-read-agent "Review the branch of: ")))
                 (list agent (agent-workspace-read-branch agent "Review %s's branch: "))))
  (agent-workspace--branch-sync agent)
  (agent-workspace-review-branch (agent-workspace-agent-project agent)
                                 (or branch (agent-workspace-agent-branch agent)
                                     (user-error "%s is on no branch" (agent-workspace-agent-name agent)))
                                 (agent-workspace-agent-name agent)))

(defun agent-workspace-review-branch (project branch name)
  "Show what PROJECT's BRANCH, the agent NAME's.

Show what PROJECT's BRANCH, the agent NAME's (one forgotten too: no agent
needed), changed since it left the main checkout's branch (MAIN...BRANCH):
in magit, else as a diff."
  (let ((range (concat (agent-workspace-main-branch project) "..." branch))
        (default-directory project))
    (if (require 'magit nil t)
        (magit-diff-range range)
      (let ((buffer (get-buffer-create (format "*%s's changes*" name))))
        (with-current-buffer buffer
          (let ((inhibit-read-only t))
            (erase-buffer)
            (process-file "git" nil t nil "diff" range))
          (diff-mode)
          (setq buffer-read-only t)
          (goto-char (point-min)))
        (pop-to-buffer buffer)))))

(defun agent-workspace-branch-commits (project branch name)
  "Show PROJECT's BRANCH's commits (the agent NAME's, forgotten maybe)
the main checkout's branch hasn't (MAIN..BRANCH): magit's log, else git
log's."
  (let ((range (concat (agent-workspace-main-branch project) ".." branch))
        (default-directory project))
    (if (require 'magit nil t)
        (apply #'magit-log-other (list range) (magit-log-arguments))
      (let ((buffer (get-buffer-create (format "*%s's commits*" name))))
        (with-current-buffer buffer
          (let ((inhibit-read-only t))
            (erase-buffer)
            (process-file "git" nil t nil "log" range))
          (special-mode)
          (setq default-directory project)
          (goto-char (point-min)))
        (pop-to-buffer buffer)))))

;; MERGED, ITS ISSUE CLOSED
;; A branch merged by the app (M on a bar, M in the branches view, a
;; forgotten agent's) closes the issue it's for, the last step of an issue's
;; way from filed to merged: its name is TYPE/ID or TYPE/ID-WORDS, the id the
;; first of its dash-separated beginnings bd knows. Only an open or
;; in-progress issue; a prompt's branch, agent/NAME, an issue closed
;; already, a merge stopped on conflicts: nothing. In the background: the
;; merge is said at once, the issue's closing once bd has answered. bd
;; failing: the merge stands, said. An epic isn't touched as its last child
;; closes.
(defcustom agent-workspace-close-on-merge t
  "Non-nil:
merging an issue's branch closes the issue (see MERGED, ITS ISSUE
CLOSED)."
  :type 'boolean
  :group 'agent-workspace)

(defun agent-workspace--merged-why (result)
  "Why bd, its RESULT (STATUS . OUTPUT), did nothing for a merged branch.
As `agent-workspace--bd-ask' has it: \"bd didn't answer in 10s\", or bd's words."
  (pcase result
    ('nil "Beads is no longer there")
    (`(timeout . ,_) (format "bd didn't answer in %ss" agent-workspace-claim-timeout))
    (`(0 . ,_) "bd's answer couldn't be read")
    (`(,_ . ,output) (agent-workspace--bd-why output))))

(defun agent-workspace--branch-issue (project branch callback)
  "Ask bd which issue PROJECT's BRANCH (TYPE/ID or TYPE/ID-WORDS) is for.
In the background; then CALLBACK with ISSUE and WHY.  ISSUE: (ID . STATUS),
as (\"demo-a1b\" . \"open\"), or nil: a prompt's branch, agent/NAME, no issue
bd knows, no Beads there.  WHY: nil, or why bd couldn't say (ISSUE nil)."
  (let ((parts (and (string-match "\\`\\([^/]+\\)/\\(.+\\)\\'" branch)
                    (not (equal (match-string 1 branch) "agent"))
                    (split-string (match-string 2 branch) "-"))))
    (cl-labels
        ((try (n)
           (if (> n (length parts))
               (funcall callback nil nil)
             (let ((id (string-join (seq-take parts n) "-")))
               (agent-workspace--bd-ask
                project nil (list "show" id "--json")
                (lambda (result)
                  (let ((status (alist-get 'status (agent-workspace--bd-issue result))))
                    (cond
                     (status (funcall callback (cons id status) nil))
                     ((null result) (funcall callback nil nil))
                     ;; "Issue fix-the not found": not its id, a longer one may be.
                     ((string-search (concat id " not found") (cdr result)) (try (1+ n)))
                     (t (funcall callback nil (agent-workspace--merged-why result)))))))))))
      (try 2))))

(defun agent-workspace--merged-close (project branch main &optional agent)
  "BRANCH merged into MAIN in PROJECT: the issue it's for closed.
In the background (see MERGED, ITS ISSUE CLOSED); then said, as a message
and in the room (as AGENT's, if given): \"merged BRANCH into MAIN: ID
closed\", or why it isn't.  Nothing said with no issue to close."
  (when agent-workspace-close-on-merge
    (cl-labels
        ((say (what)
           (message "Merged %s into %s%s" branch main what)
           (when (fboundp 'agent-workspace-room-post)
             (agent-workspace-room-post project :kind 'note
                                        :agent (and agent (agent-workspace-agent-name agent))
                                        :text (format "merged %s into %s%s" branch main what)))))
      (agent-workspace--branch-issue
       project branch
       (lambda (issue why)
         (if (not issue)
             (when why (say (format "; its issue not closed: %s" why)))
           (agent-workspace-coordinator-merged
            project (car issue) (format "Merged %s into %s" branch main)
            (lambda (state result)
              (pcase state
                ('closed (say (format ": %s closed" (car issue))))
                ('failed (say (format "; %s not closed: %s" (car issue)
                                      (agent-workspace--merged-why result)))))))))))))

(defun agent-workspace--merge-in (project branch)
  "BRANCH merged into PROJECT's main checkout.

BRANCH merged into PROJECT's main checkout, always with a merge commit
naming it (--no-ff: never a fast-forward, so its commits stay told apart
from yours).  Non-nil if it merged; stopped on conflicts, said, left to you
in the main checkout."
  (let ((default-directory project))
    (with-temp-buffer
      (or (eql 0 (process-file "git" nil t nil "merge" "--no-ff" "--no-edit" branch))
          (progn
            (message "Merging %s stopped: %s" branch (string-trim (buffer-string)))
            nil)))))

(defun agent-workspace-merge (agent &optional branch)
  "Merge AGENT's BRANCH (default: the one it's on)
into the main checkout's branch, always with a merge commit naming it
\(--no-ff: never a fast-forward, so its commits stay told apart from
yours).  Merged, the branch is deleted and AGENT rests on agent/NAME at
the merged tip (`agent-workspace-rest'): if it's on it, only while it
isn't working and its worktree has nothing uncommitted, else left for
later (M again), said.  agent/NAME itself (work from before) isn't
deleted: it rests there.  AGENT is told (if its session runs).  The
issue it's for closed, in the background (see MERGED, ITS ISSUE CLOSED).
A merge stopped on conflicts is left to you, in the main checkout.
Return non-nil if it merged."
  (interactive (let ((agent (agent-workspace-read-agent "Merge the branch of: ")))
                 (list agent (agent-workspace-read-branch agent "Merge %s's branch: "))))
  (agent-workspace--branch-sync agent)
  (let* ((project (agent-workspace-agent-project agent))
         (name (agent-workspace-agent-name agent))
         (branch (or branch (agent-workspace-agent-branch agent) (user-error "%s is on no branch" name)))
         (main (agent-workspace-main-branch project))
         (rest (agent-workspace-branch name))
         (dir (agent-workspace--worktree-live agent))
         (on (and dir (equal (agent-workspace--worktree-head dir) branch)))
         (default-directory project))
    (when (agent-workspace--merge-in project branch)
      (agent-workspace--merged-close project branch main agent)
      (let ((why (and on (if (memq (agent-workspace-agent-state agent) '(working hand))
                             (format "%s is working" name)
                           (agent-workspace-branch-blocker agent)))))
        (cond
         (why)
         ;; Back at rest: the branch it leaves, merged, deleted.
         (on (agent-workspace-rest agent))
         ;; agent/NAME, not checked out: at the tip, merged.
         ((equal branch rest)
          (unless (agent-workspace--branch-holder project rest)
            (agent-workspace--git "branch" "--force" rest main)))
         (t (agent-workspace--branch-drop project branch)))
        (let* ((gone (and (not why) (not (equal branch rest)) (not (agent-workspace--branch-p branch))))
               (said (cond
                      (why (format "; %s kept for now (M again later): %s" branch why))
                      ((equal branch rest) (format ": %s at its tip" rest))
                      ((and gone on) (format ": %s deleted, %s rests on %s" branch name rest))
                      (gone (format ": %s deleted" branch))
                      (t ""))))
          (when (agent-workspace--up-p agent)
            (agent-workspace-send
             agent (format "The user merged your branch %s into %s%s" branch main
                           (cond
                            ((and gone on)
                             (format " and deleted it: your worktree is back on %s, at %s's tip. Your \
next work gets a branch of its own." rest main))
                            ((and (not why) (equal branch rest))
                             (format ": it's at %s's tip now. Your next work gets a branch of its own." main))
                            (gone " and deleted it.")
                            (t ".")))
             :submit t :no-branch t))
          (message "Merged %s into %s%s" branch main said)
          t)))))

(defun agent-workspace-merge-kept (project branch)
  "Merge PROJECT's BRANCH, kept from an agent no longer in the crew.

Merge PROJECT's BRANCH, kept from an agent no longer in the crew, into
the main checkout's branch as `agent-workspace-merge' does (--no-ff, a
merge commit naming it, its issue closed), no agent told.  Merged, it's
deleted (unless a worktree has it: a forgotten agent's kept).  A merge
stopped on conflicts is left to you.  Return non-nil if it merged."
  (let ((main (agent-workspace-main-branch project)))
    (when (agent-workspace--merge-in project branch)
      (agent-workspace--merged-close project branch main)
      (message "Merged %s into %s%s" branch main
               (if (agent-workspace--branch-drop project branch) (format ": %s deleted" branch) ""))
      t)))

(provide 'agent-workspace-worktree)

;;; agent-workspace-worktree.el ends here
