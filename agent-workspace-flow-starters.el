;;; agent-workspace-flow-starters.el --- The starter flows, added to a project  -*- lexical-binding: t; -*-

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

;; The flows that ship with the package, starters/flows/NAME.yml (build,
;; build-with-approval, build-alone, investigate), each of the starter roles
;; alone, and adding one to a project.
;;
;; Unlike a starter role, a starter flow isn't in force by itself: a project
;; with a flow has its issues marked when they're in none (flows.el), so it
;; has one only when you add it: a copy in its .agent-workspace/flows/, yours
;; to change.  `agent-workspace-add-flow' (gf in the app) adds one; a crew
;; file names those its crew works by (flows:, crews.el), offered once the
;; crew is picked (new.el).
;;
;; You see the file before it's written, with the roles it needs that the
;; crew has no agent of; one of that name there already is replaced only on
;; your yes.  investigate sends its fix to the project's build flow, at your
;; step before the builder's: its name written in the copy, asked when
;; several could be, and one added first when there's none.  A build flow
;; ends in a merge, the coordinator's (coordinator-steps.el): once you agree,
;; the command that tests it is asked, and written in the copy as its suite.
;;
;; Agent workflow reads them, as a project's own: without it, none is
;; offered.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--app "agent-workspace-app")
(declare-function agent-workspace--flow-files "agent-workspace-flows")
(declare-function agent-workspace--flow-job "agent-workspace-flows")
(declare-function agent-workspace--flow-reached "agent-workspace-flows")
(declare-function agent-workspace--flow-ways "agent-workspace-flows")
(declare-function agent-workspace--flows-parsed "agent-workspace-flows")
(declare-function agent-workspace--flows-reader-p "agent-workspace-flows")
(declare-function agent-workspace--issues-refresh "agent-workspace-issues")
(declare-function agent-workspace--once-lasting-members "agent-workspace-once")
(declare-function agent-workspace-flows "agent-workspace-flows")
(declare-function agent-workspace--crew-worker-p "agent-workspace-workers")
(defvar agent-workspace-flows-directory)

;; ====== VARIABLES ======

(defvar agent-workspace-starter-flows-directory
  (expand-file-name "starters/flows/" agent-workspace--directory)
  "The starter flows, shipped with the package.")

;; ====== THE STARTERS ======

(defun agent-workspace-starter-flows ()
  "The starter flows: an alist of a name and its flow, by name.
Each a plist, as `agent-workspace-flows' gives a project's.  nil without
Agent workflow."
  (when (agent-workspace--flows-reader-p)
    (seq-sort-by #'car #'string< (car (agent-workspace--flows-parsed agent-workspace-starter-flows-directory :project nil)))))

(defun agent-workspace--flow-file (project name)
  "PROJECT's file of the flow NAME, or nil."
  (seq-find (lambda (file) (equal (file-name-base file) name))
            (mapcar #'car (agent-workspace--flow-files (expand-file-name agent-workspace-flows-directory project)))))

(defun agent-workspace--flow-names (project)
  "The flows a crew file of PROJECT may name: the starters, and its own."
  (sort (seq-uniq (mapcar (lambda (file) (file-name-base (car file)))
                          (append (agent-workspace--flow-files agent-workspace-starter-flows-directory)
                                  (and project
                                       (agent-workspace--flow-files
                                        (expand-file-name agent-workspace-flows-directory project))))))
        #'string<))

(defun agent-workspace--flow-crew-roles (project)
  "The roles PROJECT's crew has an agent of, awake or asleep, each once."
  (seq-uniq
   (seq-keep (lambda (member)
               (let ((agent (agent-workspace-agent (car member) project)))
                 (unless (and agent (eq (agent-workspace-agent-state agent) 'home))
                   (cdr member))))
             (agent-workspace--once-lasting-members project))))

(defun agent-workspace--flow-roles-lacking (project flow)
  "The roles of FLOW's steps that PROJECT's crew has no agent for.
None of that role, nor a worker that can take it."
  (seq-remove
   (lambda (role) (or (member role (agent-workspace--flow-crew-roles project))
                      (agent-workspace--crew-worker-p project role)))
   (seq-uniq (seq-keep (lambda (job)
                         (let ((role (plist-get (cdr job) :role)))
                           (and (not (equal role "user")) role)))
                       (plist-get flow :jobs)))))

;; ====== THE BUILD FLOW A FIX GOES TO ======

(defun agent-workspace--flow-build-start (flow)
  "FLOW's first step of the user's that leads on to a builder's, or nil.
Where a fix waits until the user opens it: open, in the build flows."
  (cl-loop for (job . spec) in (plist-get flow :jobs)
           when (and (null (plist-get spec :needs))
                     (equal (plist-get spec :role) "user")
                     (seq-some (lambda (next) (equal (plist-get (agent-workspace--flow-job flow next) :role) "builder"))
                               (agent-workspace--flow-reached flow job '(on))))
           return job))

(defun agent-workspace--build-flows (flows)
  "Those of FLOWS a fix can go to: ((NAME JOB)...), JOB where it waits.
Of the starters: ((\"build\" \"open\") (\"build-alone\" \"open\")...)."
  (cl-loop for (name . flow) in flows
           for job = (agent-workspace--flow-build-start flow)
           when job collect (list name job)))

(defun agent-workspace--flow-leads-to (flow)
  "The step of another flow that FLOW's outcomes lead to: (NAME JOB), or nil.
Of the starters' investigate: (\"build\" \"open\")."
  (cl-loop for (job . _) in (plist-get flow :jobs)
           thereis (cl-loop for (_ does . targets) in (agent-workspace--flow-ways flow job)
                            when (eq does 'flow) return (car targets))))

(defun agent-workspace--build-flow-read (project name starters)
  "PROJECT's build flow that the starter flow NAME sends its fix to.
\(FLOW JOB).  Several: which, asked.  None: one of STARTERS, the starter
flows, added first, if the user agrees; nil if not."
  (let ((builds (agent-workspace--build-flows (agent-workspace-flows project))))
    (cond
     ((cdr builds)
      (assoc (completing-read (format "%s sends its fix to the flow: " name) (mapcar #'car builds) nil t nil nil (caar builds))
             builds))
     (builds (car builds))
     ((y-or-n-p (format "%s sends its fix to a build flow, and the project has none.  Add one first? " name))
      (let* ((offered (agent-workspace--build-flows starters))
             ;; The first whose every role the crew has.
             (default (or (car (seq-find (lambda (build)
                                           (null (agent-workspace--flow-roles-lacking
                                                  project (cdr (assoc (car build) starters)))))
                                         offered))
                          (caar offered)))
             (build (completing-read (format-prompt "Build flow" default) (mapcar #'car offered) nil t nil nil default)))
        (and (agent-workspace--flow-add project build starters)
             (assoc build (agent-workspace--build-flows (agent-workspace-flows project)))))))))

;; ====== THE TESTS OF ITS MERGE ======

(defconst agent-workspace--flow-no-suite-regexp "^    # No tests run on the merge\\..*\n\\(?:    #.*\n\\)*"
  "The comment of a starter flow's merge step that has no suite.
The suite given goes in its place.")

(defun agent-workspace--flow-merge (flow)
  "FLOW's step that's a merge no agent does: (JOB . SPEC), or nil."
  (seq-find (lambda (job) (eq (plist-get (cdr job) :kind) 'merge)) (plist-get flow :jobs)))

(defun agent-workspace--flow-suite-yaml (suite)
  "SUITE, a command, as YAML's value: quoted unless it's plainly a string.
\"make test\" as it is; \"make test # all\" in single quotes."
  (if (let ((case-fold-search nil))
        (string-match-p "\\`[a-zA-Z./][a-zA-Z0-9_./=-]*[ /][a-zA-Z0-9_ ./=-]*\\'" suite))
      suite
    (concat "'" (string-replace "'" "''" suite) "'")))

(defun agent-workspace--flow-suite-read (name suite)
  "The command that tests the merge of the flow NAME, asked, or nil: none.
SUITE: the one its file has, to change, or nil."
  (let ((answer (string-trim (replace-regexp-in-string
                              "[\n\r]+" " "
                              (read-string (format "%s merges what's approved.  The command that runs the project's tests \
first (empty: none): " name)
                                           suite)))))
    (and (not (string-empty-p answer)) answer)))

;; ====== ADDING ONE ======

(defun agent-workspace--flow-starter-missing (name starters)
  "A user error: NAME is none of STARTERS, the starter flows.
One that ships but can't be read, by an Agent workflow from before the steps
that code does: that it's too old, and the problem."
  (let ((problem (seq-find (lambda (problem) (equal (file-name-base (or (nth 2 problem) "")) name))
                           (cdr (agent-workspace--flows-parsed agent-workspace-starter-flows-directory :project nil)))))
    (if problem
        (user-error "The starter flow %s can't be read: Agent workflow is too old for it, update it (%s)" name (cadr problem))
      (user-error "No starter flow %s: %s" name (string-join (mapcar #'car starters) ", ")))))

(defun agent-workspace--flow-starter-text (name leads target &optional suite)
  "The starter flow NAME's file's text, its fix sent to TARGET, (FLOW JOB).
LEADS: where it's sent as it ships, likewise; nil: it sends none.  SUITE:
the command that tests its merge; nil: none, as it ships."
  (with-temp-buffer
    (insert-file-contents (expand-file-name (concat name ".yml") agent-workspace-starter-flows-directory))
    (when leads
      (while (re-search-forward (concat "\\bflow " (regexp-quote (string-join leads " ")) "$") nil t)
        (replace-match (concat "flow " (string-join target " ")) t t)))
    (when suite
      (goto-char (point-min))
      (when (re-search-forward agent-workspace--flow-no-suite-regexp nil t)
        (replace-match (format "    with:\n      suite: %s\n" (agent-workspace--flow-suite-yaml suite)) t t)))
    (buffer-string)))

(defun agent-workspace--flow-roles-said (roles)
  "That the crew has no agent of ROLES, a sentence."
  (format "The crew has no %s: an issue waits at that step until it has one (c makes one)." (string-join roles ", no ")))

(defun agent-workspace--flow-agreed-p (prompt shown text lacking)
  "Non-nil if the user agrees to PROMPT, a yes or no question.
Asked with TEXT, the flow file SHOWN's to be, in a window, and the roles
the crew is LACKING."
  ;; Its window gone, the selected one's buffer would be current.
  (save-current-buffer
    (with-temp-buffer-window "*agent-workspace flow*"
        '(display-buffer-at-bottom (window-height . fit-window-to-buffer))
        (lambda (window _)
          (unwind-protect (y-or-n-p prompt)
            (when (window-live-p window) (quit-restore-window window 'kill))))
      (princ (concat shown "\n"
                     (if lacking (concat (agent-workspace--flow-roles-said lacking) "\n") "")
                     "\n" text)))))

(defun agent-workspace--flow-add (project name starters &optional why)
  "The starter flow NAME copied to PROJECT's flows, if the user agrees.
STARTERS: the starter flows (`agent-workspace-starter-flows').  What it is
shown first, after WHY, a sentence; nothing there is replaced without
asking.  Agreed, the command that tests its merge is asked, if it has one.
Its file; nil if the user declined."
  (let* ((flow (or (cdr (assoc name starters)) (agent-workspace--flow-starter-missing name starters)))
         (leads (agent-workspace--flow-leads-to flow))
         (target (and leads (agent-workspace--build-flow-read project name starters))))
    (if (and leads (not target))
        (progn (message "%s not added: it needs a build flow" name) nil)
      ;; Its file looked for now: adding a build flow first may take a while.
      (let* ((there (agent-workspace--flow-file project name))
             (file (or there (expand-file-name (concat name ".yml")
                                               (expand-file-name agent-workspace-flows-directory project))))
             (shown (file-relative-name file project))
             (merges (agent-workspace--flow-merge flow))
             ;; Its file's there: the one it has.
             (suite (and merges there
                         (plist-get (cdr (agent-workspace--flow-merge (cdr (assoc name (agent-workspace-flows project)))))
                                    :suite)))
             (text (agent-workspace--flow-starter-text name leads target suite))
             (lacking (agent-workspace--flow-roles-lacking project flow)))
        (cond
         ((and there (equal text (with-temp-buffer (insert-file-contents there) (buffer-string))))
          (message "%s is there already, as it ships" shown)
          there)
         ((not (agent-workspace--flow-agreed-p
                (concat (and why (concat why "  "))
                        (if there
                            (format "%s is there already, and differs.  Replace it? " shown)
                          (format "Add the flow %s? " name)))
                shown text lacking))
          (message "%s not added" name)
          nil)
         (t
          ;; Once agreed: one who declines isn't asked it.
          (when merges
            (setq text (agent-workspace--flow-starter-text name leads target (agent-workspace--flow-suite-read name suite))))
          (make-directory (file-name-directory file) t)
          (write-region text nil file nil 'silent)
          ;; Its bar on the stage, and the issues in no flow marked.
          (when (agent-workspace--app project)
            (agent-workspace--issues-refresh project))
          (message "%s %s, yours to change and commit%s" shown (if there "replaced" "added")
                   (if lacking (concat ".  " (agent-workspace--flow-roles-said lacking)) ""))
          file))))))

(defun agent-workspace--flow-starter-read (project)
  "A starter flow's name, read in the minibuffer, for PROJECT.
Each with what it's for, and whether PROJECT has one of its name."
  (let* ((flows (agent-workspace-starter-flows))
         (completion-extra-properties
          (list :annotation-function
                (lambda (name)
                  (concat (make-string (max 2 (- 22 (string-width name))) ?\s)
                          (plist-get (cdr (assoc name flows)) :description)
                          (if (agent-workspace--flow-file project name) " (in the project already)" ""))))))
    (completing-read "Add the flow: " (mapcar #'car flows) nil t)))

(defun agent-workspace--flows-need ()
  "A user error without Agent workflow, or with one too old to read flows."
  (unless (agent-workspace--flows-reader-p)
    (user-error "%s" "Flows need Agent workflow, which reads them: it isn't installed, or is too old")))

(defun agent-workspace-add-flow (name &optional project)
  "Add the starter flow NAME to PROJECT (default: the current one).

A copy of it in PROJECT's .agent-workspace/flows/, to change there and to
commit: its issues can be filed in it from then on.  You see it first, with
the roles it needs that the crew has no agent of, and are asked; a file of
its name there already is replaced only if you say so.  One that ends in a
merge no agent does: once you agree, the command that runs the project's
tests is asked, and written as the merge's suite; empty, none run on it.
investigate is given the name of the project's build flow.  Return its
file, or nil if you declined.  Interactively, NAME is asked."
  (interactive (progn (agent-workspace--flows-need)
                      (list (agent-workspace--flow-starter-read
                             (or (agent-workspace-project) (user-error "Not in a git repository"))))))
  (agent-workspace--flows-need)
  (agent-workspace--flow-add (or project (agent-workspace-project) (user-error "Not in a git repository")) name
                             (agent-workspace-starter-flows)))

;; ====== THOSE A CREW WORKS BY ======

(defun agent-workspace--crew-flows-offer (project crew)
  "Offer the starter flows that CREW, a crew file's, names and PROJECT lacks.
Each asked by itself.  Nothing is without Agent workflow.  The files added."
  (when-let* ((names (plist-get crew :flows))
              ((agent-workspace--flows-reader-p))
              (starters (agent-workspace-starter-flows)))
    (seq-keep (lambda (name)
                (and (assoc name starters)
                     ;; Added meanwhile, maybe: a build flow, for another.
                     (not (agent-workspace--flow-file project name))
                     (agent-workspace--flow-add
                      project name starters (format "The crew %s works by the flow %s." (plist-get crew :name) name))))
              names)))

(provide 'agent-workspace-flow-starters)

;;; agent-workspace-flow-starters.el ends here
