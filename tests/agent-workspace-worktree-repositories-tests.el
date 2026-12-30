;;; agent-workspace-worktree-repositories-tests.el --- Tests for Agent workspace: repositories  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-worktree-repositories.el: a role's other repositories, an
;; agent's worktree of each its issue's labels name
;; (.agent-shell/repositories/AGENT/NAME, on the issue's branch from the
;; repository's main branch, locked with its name); the next issue's branch
;; there; refused, nothing changed; taken from another agent at rest; only one
;; there already for an agent that can't edit; the issue's prompt naming them,
;; status listing them, {worktree:NAME} filled in; tidied once the issue is no
;; longer its (as its turn ends) and when it's forgotten, kept and said when it
;; holds work, or has some on another machine; moved with it, renamed.  In throwaway git repositories, the
;; issues the stand-in bd's.

;;; Code:

(require 'agent-workspace-test-helper)

;; Git as git is, not as your ~/.gitconfig has it; its commits made as a
;; test user.
(setenv "GIT_CONFIG_GLOBAL" "/dev/null")
(setenv "GIT_CONFIG_NOSYSTEM" "1")
(dolist (var '("GIT_AUTHOR_NAME" "GIT_COMMITTER_NAME")) (setenv var "Test"))
(dolist (var '("GIT_AUTHOR_EMAIL" "GIT_COMMITTER_EMAIL")) (setenv var "test@example.com"))

;; ====== HELPERS ======

(defun agent-workspace-test-repositories--git (&rest args)
  "Run git with ARGS in `default-directory'; its output."
  (with-temp-buffer
    (unless (eql 0 (apply #'call-process "git" nil t nil args))
      (error "git %S: %s" args (buffer-string)))
    (string-trim (buffer-string))))

(defun agent-workspace-test-repositories--repository (name &optional beads)
  "A git repository NAME in the temp folder, with a commit on main: its
folder (its true name).  BEADS: its issues the stand-in bd's."
  (let ((dir (file-name-as-directory (expand-file-name (concat "awr/" name) agent-workspace-test-tmp))))
    (when (file-exists-p dir) (delete-directory dir t))
    (make-directory dir t)
    (let ((default-directory dir))
      (agent-workspace-test-repositories--git "init" "-q" "-b" "main")
      (write-region "hello\n" nil (expand-file-name "README" dir))
      (agent-workspace-test-repositories--git "add" ".")
      (agent-workspace-test-repositories--git "commit" "-q" "-m" "first")
      (when beads (agent-workspace-test-stand-in-bd-init)))
    (file-name-as-directory (file-truename dir))))

(defun agent-workspace-test-repositories--issue (project title labels &optional type)
  "An issue of PROJECT (the stand-in bd's): TITLE, LABELS (\"ui,flow\"), TYPE.
Its id."
  (let ((default-directory project))
    (alist-get 'id (json-parse-string
                    (with-temp-buffer
                      (call-process "bd" nil t nil "create" "--title" title "--labels" labels
                                    "--type" (or type "task") "--json")
                      (buffer-string))
                    :object-type 'alist))))

(defun agent-workspace-test-repositories--head (dir)
  "The branch the worktree DIR is on."
  (let ((default-directory dir)) (agent-workspace-test-repositories--git "branch" "--show-current")))

(defun agent-workspace-test-repositories--rev (repository ref)
  "REF's commit in REPOSITORY."
  (let ((default-directory repository)) (agent-workspace-test-repositories--git "rev-parse" ref)))

(defun agent-workspace-test-repositories--branches (repository)
  "REPOSITORY's branches, sorted."
  (let ((default-directory repository))
    (sort (split-string (agent-workspace-test-repositories--git "for-each-ref" "--format=%(refname:short)"
                                                                "refs/heads/")
                        "\n" t)
          #'string<)))

(defun agent-workspace-test-repositories--commit (dir file text)
  "FILE in DIR now holds TEXT, committed."
  (let ((default-directory dir))
    (write-region text nil file)
    (agent-workspace-test-repositories--git "add" file)
    (agent-workspace-test-repositories--git "commit" "-q" "-m" file)))

(defun agent-workspace-test-repositories--locked (repository dir)
  "The reason REPOSITORY's worktree DIR is locked with, or nil."
  (plist-get (agent-workspace-test-worktree-entry repository dir) :locked))

(defmacro agent-workspace-test-repositories--with (name repositories &rest body)
  "BODY in a project NAME (`project') whose issues the stand-in bd keeps,
its crew empty, the stand-in repositories ui and flow (`ui', `flow'), the
role maintainer's other repositories REPOSITORIES (evaluated with them:
plists), what's said in `said' (newest first)."
  (declare (indent 2))
  `(agent-workspace-test-with-stand-in-bd
     (let* ((project (agent-workspace-test-repositories--repository ,name t))
            (ui (agent-workspace-test-repositories--repository (concat ,name "-ui")))
            (flow (agent-workspace-test-repositories--repository (concat ,name "-flow")))
            (deny nil)
            (agent-workspace-role-function
             (lambda (_project role)
               (list :name role :labels '("lib") :deny deny :repositories ,repositories)))
            (agent-workspace--crews (make-hash-table :test #'equal))
            (said nil))
       (ignore ui flow deny)
       (cl-letf (((symbol-function 'message)
                  (lambda (format &rest args) (when format (push (apply #'format format args) said)))))
         ,@body))))

(defun agent-workspace-test-repositories--lib (ui flow)
  "The maintainer's other repositories: UI for the label ui, FLOW for flow."
  (list (list :label "ui" :name (file-name-nondirectory (directory-file-name ui)) :path ui)
        (list :label "flow" :name (file-name-nondirectory (directory-file-name flow)) :path flow)))

(defun agent-workspace-test-repositories--agent (project name)
  "An agent NAME, a maintainer, of PROJECT's crew (a record: no session),
its worktree made."
  (let ((agent (agent-workspace--make-agent :name name :role "maintainer" :colour "cyan" :state 'desk
                                            :project project)))
    (puthash project (append (gethash project agent-workspace--crews) (list agent)) agent-workspace--crews)
    (agent-workspace-worktree-ensure agent)
    agent))

(defun agent-workspace-test-repositories--dir (agent repository)
  "AGENT's worktree of REPOSITORY (its folder), where it goes."
  (file-name-as-directory
   (expand-file-name (file-name-nondirectory (directory-file-name repository))
                     (agent-workspace--repositories-dir agent))))

;; ====== MADE FOR AN ISSUE ======

(ert-deftest agent-workspace-worktree-repositories/made-for-an-issue ()
  "An issue labelled ui: a worktree of the ui repository, in
.agent-shell/repositories/NAME/, on the issue's branch (its own
worktree's too) from ui's main, locked with the agent's name; none of
flow; ui's checkout and the project as they were.  Its prompt says where;
listed. An issue naming both: both; one naming neither: none, its prompt
as ever."
  (agent-workspace-test-repositories--with "made" (agent-workspace-test-repositories--lib ui flow)
    (let* ((grace (agent-workspace-test-repositories--agent project "grace"))
           (one (agent-workspace-test-repositories--issue project "Lexer: strings with escapes" "lib,ui" "bug"))
           (dir (agent-workspace-test-repositories--dir grace ui))
           (branch (format "fix/%s-strings-escapes" one)))
      (should (equal dir (expand-file-name (format ".agent-shell/repositories/grace/%s/"
                                                   (file-name-nondirectory (directory-file-name ui)))
                                           project)))
      ;; Your ui moved on since: its worktree from there.
      (agent-workspace-test-repositories--commit ui "yours" "mine\n")
      (agent-workspace-give grace one "Lexer: strings with escapes" "bug")
      (should (equal (agent-workspace-test-repositories--head dir) branch))
      (should (equal (agent-workspace-test-repositories--head (agent-workspace-agent-worktree grace)) branch))
      (should (equal (agent-workspace-test-repositories--rev ui branch) (agent-workspace-test-repositories--rev ui "main")))
      (should (file-exists-p (expand-file-name "yours" dir)))
      (should (string-prefix-p "agent grace, crew of made"
                               (agent-workspace-test-repositories--locked ui dir)))
      (should-not (file-exists-p (agent-workspace-test-repositories--dir grace flow)))
      ;; ui's checkout and the project as they were.
      (should (equal (agent-workspace-test-repositories--head ui) "main"))
      (let ((default-directory ui)) (should (equal (agent-workspace-test-repositories--git "status" "--porcelain") "")))
      (let ((default-directory project)) (should (equal (agent-workspace-test-repositories--git "status" "--porcelain") "")))
      ;; Its prompt says where; listed.
      (should (equal (agent-workspace--issue-prompt-to grace one "Lexer: strings with escapes")
                     (format "Work on %s: Lexer: strings with escapes\n\nIts changes to other repositories go in your worktrees of them, each on its branch: %s's at %s."
                             one (abbreviate-file-name (directory-file-name ui))
                             (abbreviate-file-name (directory-file-name dir)))))
      (should (equal (agent-workspace-agent-repositories grace)
                     (list (list :name (file-name-nondirectory (directory-file-name ui)) :repository ui
                                 :worktree dir :branch branch))))
      ;; Both.
      (let ((two (agent-workspace-test-repositories--issue project "Both" "ui,flow")))
        (agent-workspace-give grace two "Both" "task")
        (should (equal (agent-workspace-test-repositories--head dir) (format "task/%s-both" two)))
        (should (equal (agent-workspace-test-repositories--head (agent-workspace-test-repositories--dir grace flow))
                       (format "task/%s-both" two)))
        (should (string-search "; " (agent-workspace--issue-prompt-to grace two "Both"))))
      ;; Neither: its prompt as ever.
      (let ((three (agent-workspace-test-repositories--issue project "Docs" "lib")))
        (agent-workspace-give grace three "Docs" "task")
        (should (equal (agent-workspace--issue-prompt-to grace three "Docs") (format "Work on %s: Docs" three)))))))

(ert-deftest agent-workspace-worktree-repositories/the-next-issue-s-branch ()
  "The next issue naming it: its worktree on that issue's branch, from
main; the branch it leaves kept, said, with commits main hasn't, deleted
without.  The issue given back: its branch checked out again, its work
there."
  (agent-workspace-test-repositories--with "next" (agent-workspace-test-repositories--lib ui flow)
    (let* ((grace (agent-workspace-test-repositories--agent project "grace"))
           (one (agent-workspace-test-repositories--issue project "Lexer" "ui"))
           (two (agent-workspace-test-repositories--issue project "Parser" "ui"))
           (three (agent-workspace-test-repositories--issue project "Printer" "ui"))
           (dir (agent-workspace-test-repositories--dir grace ui)))
      (agent-workspace-give grace one "Lexer" "task")
      (agent-workspace-test-repositories--commit dir "lexer" "strings\n")
      (agent-workspace-give grace two "Parser" "task")
      (should (equal (agent-workspace-test-repositories--head dir) (format "task/%s-parser" two)))
      (should-not (file-exists-p (expand-file-name "lexer" dir)))
      (should (member (format "grace keeps task/%s-lexer of %s: it holds commits main hasn't"
                              one (file-name-nondirectory (directory-file-name ui)))
                      said))
      (agent-workspace-give grace three "Printer" "task")
      (should (equal (agent-workspace-test-repositories--branches ui)
                     (list "main" (format "task/%s-lexer" one) (format "task/%s-printer" three))))
      ;; Given back: its work there.
      (agent-workspace-give grace one "Lexer" "task")
      (should (equal (agent-workspace-test-repositories--head dir) (format "task/%s-lexer" one)))
      (should (file-exists-p (expand-file-name "lexer" dir))))))

(ert-deftest agent-workspace-worktree-repositories/refused-nothing-changed ()
  "Its worktree of ui with changes not committed, on another branch: the
issue refused, saying so, nothing changed (its own worktree's branch, its
issue).  A repository not there, or the project itself: refused."
  (agent-workspace-test-repositories--with "refused" (agent-workspace-test-repositories--lib ui flow)
    (let* ((grace (agent-workspace-test-repositories--agent project "grace"))
           (one (agent-workspace-test-repositories--issue project "Lexer" "ui"))
           (two (agent-workspace-test-repositories--issue project "Parser" "ui"))
           (dir (agent-workspace-test-repositories--dir grace ui)))
      (agent-workspace-give grace one "Lexer" "task")
      (write-region "half\n" nil (expand-file-name "wip" dir))
      (should (equal (cadr (should-error (agent-workspace-give grace two "Parser" "task") :type 'user-error))
                     (format "grace's worktree of %s has changes not committed, on task/%s-lexer"
                             (file-name-nondirectory (directory-file-name ui)) one)))
      (should (equal (agent-workspace-agent-issue grace) one))
      (should (equal (agent-workspace-test-repositories--head (agent-workspace-agent-worktree grace))
                     (format "task/%s-lexer" one)))
      (should (equal (agent-workspace-test-repositories--head dir) (format "task/%s-lexer" one))))
    (let* ((gone (expand-file-name "awr/gone/" agent-workspace-test-tmp))
           (agent-workspace-role-function
            (lambda (_project role)
              (list :name role :repositories (list (list :label "ui" :name "gone" :path gone)
                                                   (list :label "self" :name "refused" :path project)))))
           (ada (agent-workspace-test-repositories--agent project "ada"))
           (one (agent-workspace-test-repositories--issue project "Lexer" "ui"))
           (two (agent-workspace-test-repositories--issue project "Parser" "self")))
      (should (equal (cadr (should-error (agent-workspace-give ada one "Lexer" "task") :type 'user-error))
                     (format "%s: not a git repository (its role's repositories:)"
                             (abbreviate-file-name (directory-file-name gone)))))
      ;; No branch in use there, as the coordinator asks: the refusal above says it.
      (should-not (agent-workspace--git-run (agent-workspace--issue-held-steps ada one "task" "Lexer" '("ui")) project))
      (should (equal (cadr (should-error (agent-workspace-give ada two "Parser" "task") :type 'user-error))
                     (format "%s is the project: its own worktree has it (its role's repositories:)"
                             (abbreviate-file-name (directory-file-name project)))))
      (should (equal (agent-workspace-test-repositories--head (agent-workspace-agent-worktree ada)) "agent/ada")))))

(ert-deftest agent-workspace-worktree-repositories/given-while-it-works ()
  "Given an issue while it works: its worktrees as they are until its next
turn starts, then on the issue's branch, as its own."
  (agent-workspace-test-repositories--with "while" (agent-workspace-test-repositories--lib ui flow)
    (let* ((grace (agent-workspace-test-repositories--agent project "grace"))
           (one (agent-workspace-test-repositories--issue project "Lexer" "ui"))
           (dir (agent-workspace-test-repositories--dir grace ui)))
      (setf (agent-workspace-agent-state grace) 'working)
      (agent-workspace-give grace one "Lexer" "task")
      (should-not (file-exists-p dir))
      (setf (agent-workspace-agent-state grace) 'done)
      (agent-workspace--event grace `((:event . input-submitted) (:data (:prompt . ,(format "Work on %s: Lexer" one)))))
      (should (equal (agent-workspace-test-repositories--head dir) (format "task/%s-lexer" one))))))

(ert-deftest agent-workspace-worktree-repositories/taken-from-another ()
  "The issue handed on to another agent of the role: the branch taken from
the one at rest, its worktree of ui removed, its work on the branch.  One
at work keeps it: refused, saying why."
  (agent-workspace-test-repositories--with "taken" (agent-workspace-test-repositories--lib ui flow)
    (let* ((grace (agent-workspace-test-repositories--agent project "grace"))
           (ada (agent-workspace-test-repositories--agent project "ada"))
           (one (agent-workspace-test-repositories--issue project "Lexer" "ui"))
           (hers (agent-workspace-test-repositories--dir grace ui))
           (his (agent-workspace-test-repositories--dir ada ui))
           (branch (format "task/%s-lexer" one)))
      (agent-workspace-give grace one "Lexer" "task")
      (agent-workspace-test-repositories--commit hers "lexer" "strings\n")
      (setf (agent-workspace-agent-state grace) 'working)
      (should (equal (cadr (should-error (agent-workspace-give ada one "Lexer" "task") :type 'user-error))
                     (format "%s of %s is grace's: it's working on it" branch (file-name-nondirectory (directory-file-name ui)))))
      (setf (agent-workspace-agent-state grace) 'done)
      (agent-workspace-give ada one "Lexer" "task")
      (should-not (file-exists-p hers))
      (should-not (file-exists-p (agent-workspace--repositories-dir grace)))
      (should (equal (agent-workspace-test-repositories--head his) branch))
      (should (file-exists-p (expand-file-name "lexer" his))))))

(ert-deftest agent-workspace-worktree-repositories/taken-from-one-on-another-issue ()
  "The branch in the worktree of an agent at work on another issue: taken
from it.  Not with changes not committed there, a command still running
there, the system listing no process (what runs isn't known), that other issue waiting for its next turn, or no issue known."
  (agent-workspace-test-repositories--with "other-issue" (agent-workspace-test-repositories--lib ui flow)
    (let* ((grace (agent-workspace-test-repositories--agent project "grace"))
           (ada (agent-workspace-test-repositories--agent project "ada"))
           (one (agent-workspace-test-repositories--issue project "Lexer" "ui"))
           (two (agent-workspace-test-repositories--issue project "Parser" "none"))
           (hers (agent-workspace-test-repositories--dir grace ui))
           (held (format "task/%s-lexer of other-issue-ui is grace's: " one))
           (refused (lambda ()
                      (let ((why (cadr (should-error (agent-workspace-give ada one "Lexer" "task") :type 'user-error))))
                        (should (string-prefix-p held why))
                        (should (file-exists-p hers))
                        (string-remove-prefix held why)))))
      (agent-workspace-give grace one "Lexer" "task")
      (agent-workspace-test-repositories--commit hers "lexer" "strings\n")
      ;; Given the other while her turn on this one runs: still at work on it.
      (setf (agent-workspace-agent-state grace) 'working)
      (agent-workspace-give grace two "Parser" "task")
      (should (equal (funcall refused) "it's working on it"))
      ;; Her next turn, on the other.
      (setf (agent-workspace-agent-state grace) 'done)
      (agent-workspace--event grace `((:event . input-submitted) (:data (:prompt . ,(format "Work on %s: Parser" two)))))
      (setf (agent-workspace-agent-state grace) 'working)
      ;; None known: maybe this one, just handed on, her turn not over.
      (setf (agent-workspace-agent-issue grace) nil)
      (should (equal (funcall refused) "it's working on it"))
      (setf (agent-workspace-agent-issue grace) two)
      (write-region "half\n" nil (expand-file-name "wip" hers))
      (should (equal (funcall refused) "its worktree has changes not committed"))
      (delete-file (expand-file-name "wip" hers))
      (let ((process (let ((default-directory hers)) (start-process "awr-there" nil "sleep" "60"))))
        (unwind-protect
            (should (string-match-p (format "\\`a command still runs in its worktree (process %d: .*sleep 60)\\'"
                                            (process-id process))
                                    (funcall refused)))
          (delete-process process)))
      (cl-letf ((agent-workspace--at-work-ps '("true"))
                ((symbol-function 'list-system-processes) #'ignore))
        (should (string-match-p "\\`What runs in .* is unknown" (funcall refused)))
        (should (string-prefix-p held (or (agent-workspace--git-run (agent-workspace--issue-held-steps ada one "task" "Lexer" '("ui")) project) ""))))
      (agent-workspace-give ada one "Lexer" "task")
      (should-not (file-exists-p hers))
      (should (file-exists-p (expand-file-name "lexer" (agent-workspace-test-repositories--dir ada ui)))))))

(ert-deftest agent-workspace-worktree-repositories/taken-with-no-wait-for-lsof ()
  "Whether a command runs in another agent's worktree, asked in the
background: Emacs waits for neither git nor lsof nor ps."
  (agent-workspace-test-repositories--with "no-wait" (agent-workspace-test-repositories--lib ui flow)
    (let* ((grace (agent-workspace-test-repositories--agent project "grace"))
           (ada (agent-workspace-test-repositories--agent project "ada"))
           (one (agent-workspace-test-repositories--issue project "Lexer" "ui"))
           (hers (agent-workspace-test-repositories--dir grace ui))
           (process nil)
           (waited nil))
      (agent-workspace-give grace one "Lexer" "task")
      (setq process (let ((default-directory hers)) (start-process "awr-there" nil "sleep" "60")))
      (unwind-protect
          (let ((said 'none)
                (run (symbol-function 'process-file))
                (call (symbol-function 'call-process)))
            (cl-letf (((symbol-function 'process-file)
                       (lambda (&rest args) (push (car args) waited) (apply run args)))
                      ((symbol-function 'call-process)
                       (lambda (&rest args) (push (car args) waited) (apply call args))))
              (agent-workspace--git-go (agent-workspace--issue-held-steps ada one "task" "Lexer" '("ui")) project
                                       (lambda (why held) (setq said (or why held))))
              (should (agent-workspace-test-wait-for (lambda () (not (eq said 'none))) 30)))
            (should (string-match-p (format "a command still runs in its worktree (process %d: " (process-id process))
                                    (or said "")))
            (should-not waited))
        (delete-process process)))))

(ert-deftest agent-workspace-worktree-repositories/one-that-can-t-edit ()
  "An agent that can't edit: a worktree only where the issue's branch is
there already."
  (agent-workspace-test-repositories--with "no-edit" (agent-workspace-test-repositories--lib ui flow)
    (setq deny '("Edit" "Write"))
    (let* ((rex (agent-workspace-test-repositories--agent project "rex"))
           (one (agent-workspace-test-repositories--issue project "Lexer" "ui,flow"))
           (branch (format "task/%s-lexer" one)))
      (let ((default-directory ui)) (agent-workspace-test-repositories--git "branch" branch))
      (agent-workspace-give rex one "Lexer" "task")
      (should (equal (agent-workspace-test-repositories--head (agent-workspace-test-repositories--dir rex ui)) branch))
      (should-not (file-exists-p (agent-workspace-test-repositories--dir rex flow)))
      (should-not (member branch (agent-workspace-test-repositories--branches flow))))))

;; ====== A LABEL ADDED ======

(defun agent-workspace-test-repositories--add-label (project issue label)
  "LABEL added to PROJECT's ISSUE (the stand-in bd's)."
  (let ((default-directory project))
    (should (eql 0 (call-process "bd" nil nil nil "update" issue "--add-label" label)))))

(defun agent-workspace-test-repositories--fetched (project &optional started)
  "PROJECT's issues fetched, by a fetch started at STARTED (default: now):
given to the repositories' handler as the issue list gives them."
  (agent-workspace--repositories-fetched-h
   project
   (list :issues (let ((default-directory project))
                   (mapcar #'agent-workspace--issue
                           (json-parse-string (with-temp-buffer
                                                (call-process "bd" nil t nil "list" "--json" "--limit" "0")
                                                (buffer-string))
                                              :object-type 'alist :array-type 'list)))
         :started (or started (float-time)))))

(defmacro agent-workspace-test-repositories--telling (&rest body)
  "BODY with each agent's session running, what it's told in `told' (newest
first): (NAME TEXT) each."
  (declare (indent 0))
  `(let ((told nil))
     (cl-letf (((symbol-function 'agent-workspace-live-p) (lambda (_agent) t))
               ((symbol-function 'agent-workspace-send)
                (lambda (agent text &rest keys)
                  (should (plist-get keys :submit))
                  (should (plist-get keys :no-branch))
                  (push (list (agent-workspace-agent-name agent) text) told)
                  'queued)))
       ,@body)))

(ert-deftest agent-workspace-worktree-repositories/a-label-added ()
  "A label added to the issue it holds, naming another of its role's
repositories: as the issues are next fetched, its worktree of it made on
the issue's branch from that repository's main, locked, said; it told
where, once.  Not by a fetch started before it got the issue, nor while
the issue's branch waits for its next turn.  A label naming none: nothing
said.  The fetched-issues handler runs after the one that forgets an issue
no longer its."
  (should (memq 'agent-workspace--repositories-fetched-h
                (memq 'agent-workspace--issues-mine-h agent-workspace--issues-fetched-handlers)))
  (agent-workspace-test-repositories--with "added" (agent-workspace-test-repositories--lib ui flow)
    (agent-workspace-test-repositories--telling
      (let* ((grace (agent-workspace-test-repositories--agent project "grace"))
             (one (agent-workspace-test-repositories--issue project "Lexer" "ui"))
             (uis (agent-workspace-test-repositories--dir grace ui))
             (flows (agent-workspace-test-repositories--dir grace flow))
             (name (file-name-nondirectory (directory-file-name flow)))
             (branch (format "task/%s-lexer" one))
             (before (float-time)))
        (agent-workspace-give grace one "Lexer" "task")
        (agent-workspace-test-repositories--add-label project one "flow")
        ;; A fetch started before it got the issue: nothing.
        (agent-workspace-test-repositories--fetched project before)
        (should-not (file-exists-p flows))
        ;; Its issue's branch waiting for its next turn: nothing yet.
        (puthash grace (list one "task" "Lexer") agent-workspace--branch-next)
        (agent-workspace-test-repositories--fetched project)
        (should-not (file-exists-p flows))
        (remhash grace agent-workspace--branch-next)
        ;; Fetched: made, on the issue's branch from flow's main, locked.
        (agent-workspace-test-repositories--commit flow "yours" "mine\n")
        (agent-workspace-test-repositories--fetched project)
        (should (equal (agent-workspace-test-repositories--head flows) branch))
        (should (equal (agent-workspace-test-repositories--rev flow branch)
                       (agent-workspace-test-repositories--rev flow "main")))
        (should (string-prefix-p "agent grace, crew of added"
                                 (agent-workspace-test-repositories--locked flow flows)))
        (should (equal (agent-workspace-test-repositories--head flow) "main"))
        ;; Its worktree of ui as it was.
        (should (equal (agent-workspace-test-repositories--head uis) branch))
        (should (member (format "grace has its worktree of %s now: %s got the label flow" name one) said))
        (should (equal told
                       (list (list "grace"
                                   (format "Your issue %s got the label flow. Its changes to other repositories go in \
your worktrees of them, each on its branch: %s's at %s."
                                           one (abbreviate-file-name (directory-file-name flow))
                                           (abbreviate-file-name (directory-file-name flows)))))))
        ;; Once.
        (agent-workspace-test-repositories--fetched project)
        (should (= (length told) 1))
        ;; A label naming none of its repositories: nothing.
        (agent-workspace-test-repositories--add-label project one "docs")
        (agent-workspace-test-repositories--fetched project)
        (should (= (length told) 1))
        (should (equal (cdr (gethash grace agent-workspace--repositories-labels)) '("ui" "flow" "docs")))))))

(ert-deftest agent-workspace-worktree-repositories/a-label-added-refused ()
  "A label added whose worktree can't be had (its worktree of flow with
changes not committed, on another issue's branch): nothing changed, it
told why once; made at a fetch once that's fixed, it told where."
  (agent-workspace-test-repositories--with "added-no" (agent-workspace-test-repositories--lib ui flow)
    (agent-workspace-test-repositories--telling
      (let* ((grace (agent-workspace-test-repositories--agent project "grace"))
             (zero (agent-workspace-test-repositories--issue project "Printer" "flow"))
             (one (agent-workspace-test-repositories--issue project "Lexer" "ui"))
             (flows (agent-workspace-test-repositories--dir grace flow))
             (name (file-name-nondirectory (directory-file-name flow)))
             (why (format "grace's worktree of %s has changes not committed, on task/%s-printer" name zero)))
        (agent-workspace-give grace zero "Printer" "task")
        (write-region "half\n" nil (expand-file-name "wip" flows))
        (agent-workspace-give grace one "Lexer" "task")
        (agent-workspace-test-repositories--add-label project one "flow")
        (agent-workspace-test-repositories--fetched project)
        ;; Nothing changed: flow's worktree where it was, its work there.
        (should (equal (agent-workspace-test-repositories--head flows) (format "task/%s-printer" zero)))
        (should (file-exists-p (expand-file-name "wip" flows)))
        (should (equal (cdr (gethash grace agent-workspace--repositories-labels)) '("ui")))
        (should (member (format "grace gets no worktree of %s yet, for %s's label flow: %s" name one why) said))
        (should (equal told
                       (list (list "grace"
                                   (format "Your issue %s got the label flow, but you get no worktree of %s yet: %s. \
You get it once that changes, and you're told." one name why)))))
        ;; Told once.
        (agent-workspace-test-repositories--fetched project)
        (should (= (length told) 1))
        ;; Fixed: made at the next fetch, it told where.
        (delete-file (expand-file-name "wip" flows))
        (agent-workspace-test-repositories--fetched project)
        (should (equal (agent-workspace-test-repositories--head flows) (format "task/%s-lexer" one)))
        (should (= (length told) 2))
        (should (string-prefix-p (format "Your issue %s got the label flow. Its changes" one) (cadr (car told))))))))

;; ====== NO LONGER NEEDED ======

(ert-deftest agent-workspace-worktree-repositories/tidied-once-no-longer-its ()
  "Its issue no longer its (closed): its worktree holding nothing ui's main
hasn't removed, its branch deleted, said.  One holding commits main hasn't
kept, said once; merged since, removed at the next change.  In a turn:
as it ends."
  (agent-workspace-test-repositories--with "tidied" (agent-workspace-test-repositories--lib ui flow)
    (let* ((grace (agent-workspace-test-repositories--agent project "grace"))
           (name (file-name-nondirectory (directory-file-name ui)))
           (one (agent-workspace-test-repositories--issue project "Lexer" "ui"))
           (two (agent-workspace-test-repositories--issue project "Parser" "ui"))
           (dir (agent-workspace-test-repositories--dir grace ui)))
      (agent-workspace-give grace one "Lexer" "task")
      (agent-workspace--note-issue grace nil)
      (should-not (file-exists-p dir))
      (should-not (file-exists-p (agent-workspace--repositories-dir grace)))
      (should (equal (agent-workspace-test-repositories--branches ui) '("main")))
      (should-not (agent-workspace-test-worktree-entry ui dir))
      (should (member (format "grace removed its worktree of %s: task/%s-lexer holds nothing main hasn't" name one)
                      said))
      ;; Work in it: kept, said once.
      (agent-workspace-give grace two "Parser" "task")
      (agent-workspace-test-repositories--commit dir "lexer" "strings\n")
      (setq said nil)
      (agent-workspace--note-issue grace nil)
      (agent-workspace--note-issue grace nil)
      (should (file-exists-p dir))
      (should (equal said (list (format "grace keeps its worktree of %s, %s: task/%s-parser holds commits main hasn't"
                                        name (abbreviate-file-name (directory-file-name dir)) two))))
      ;; Merged since: removed at the next change, in a turn as it ends.
      (let ((default-directory ui)) (agent-workspace-test-repositories--git "merge" "-q" (format "task/%s-parser" two)))
      (agent-workspace--set-state grace 'working)
      (agent-workspace--note-issue grace nil)
      (should (file-exists-p dir))
      (agent-workspace--set-state grace 'done)
      (should-not (file-exists-p dir))
      (should (equal (agent-workspace-test-repositories--branches ui) '("main"))))))

(ert-deftest agent-workspace-worktree-repositories/work-that-isn-t-in-it ()
  "Work of its worktree of ui on another machine: that worktree stays, on its
branch, its issue given back, another naming it, another agent given it;
flow's, whose work is here, goes.  Once it's back, tidied after its next turn."
  (agent-workspace-test-repositories--with "machine" (agent-workspace-test-repositories--lib ui flow)
    (agent-workspace-test-repositories--telling
      (let* ((grace (agent-workspace-test-repositories--agent project "grace"))
             (ada (agent-workspace-test-repositories--agent project "ada"))
             (one (agent-workspace-test-repositories--issue project "Lexer" "ui,flow"))
             (two (agent-workspace-test-repositories--issue project "Parser" "none"))
             (branch (format "task/%s-lexer" one))
             (name (file-name-nondirectory (directory-file-name ui)))
             (dir (agent-workspace-test-repositories--dir grace ui))
             (where "its last work may still be on buildbox")
             (agent-workspace-repository-elsewhere-functions
              (list (lambda (agent worktree)
                      (and where (eq agent grace) (equal worktree dir) where)))))
        (agent-workspace-give grace one "Lexer" "task")
        (setq said nil)
        (agent-workspace--note-issue grace nil)
        (should (equal (agent-workspace-test-repositories--head dir) branch))
        (should-not (file-exists-p (agent-workspace-test-repositories--dir grace flow)))
        (should (member (format "grace keeps its worktree of %s, %s: %s" name
                                (abbreviate-file-name (directory-file-name dir)) where)
                        said))
        ;; Another agent, given the issue.
        (should (equal (cadr (should-error (agent-workspace-give ada one "Lexer" "task") :type 'user-error))
                       (format "%s of %s is grace's: %s" branch name where)))
        ;; A label added, of the issue it has next.
        (agent-workspace-give grace two "Parser" "task")
        (agent-workspace-test-repositories--add-label project two "ui")
        (agent-workspace-test-repositories--fetched project)
        (should (equal (agent-workspace-test-repositories--head dir) branch))
        (should (member (format "grace gets no worktree of %s yet, for %s's label ui: grace's worktree of %s stays on %s: %s"
                                name two name branch where)
                        said))
        ;; In a turn on that one, it no longer uses the first's branch.
        (setf (agent-workspace-agent-state grace) 'working)
        (should-not (agent-workspace--git-run
                     (agent-workspace--repository-held (list :name name :branch branch) dir grace) project))
        (setq where nil)
        (agent-workspace--set-state grace 'done)
        (should-not (file-exists-p dir))
        (should-not (member branch (agent-workspace-test-repositories--branches ui)))))))

(ert-deftest agent-workspace-worktree-repositories/whether-work-is-elsewhere-fails ()
  "A function that fails: such work isn't known not to be there."
  (let ((agent-workspace-repository-elsewhere-functions (list (lambda (_agent _dir) (error "No such file")))))
    (should (equal (agent-workspace--repository-elsewhere nil "/x/")
                   "whether it left work elsewhere isn't known: No such file"))))

(ert-deftest agent-workspace-worktree-repositories/forgotten ()
  "Forgotten: its worktrees holding nothing their main hasn't removed, one
with work kept, said; its own worktree as you chose."
  (agent-workspace-test-repositories--with "forgotten" (agent-workspace-test-repositories--lib ui flow)
    (let* ((grace (agent-workspace-test-repositories--agent project "grace"))
           (one (agent-workspace-test-repositories--issue project "Lexer" "ui,flow"))
           (uis (agent-workspace-test-repositories--dir grace ui))
           (flows (agent-workspace-test-repositories--dir grace flow)))
      (agent-workspace-give grace one "Lexer" "task")
      (agent-workspace-test-repositories--commit uis "lexer" "strings\n")
      (agent-workspace-forget grace 'remove)
      (should-not (agent-workspace-agents project))
      (should (file-exists-p uis))
      (should-not (file-exists-p flows))
      (should (equal (agent-workspace-test-repositories--branches flow) '("main")))
      (should (member (format "grace keeps its worktree of %s, %s: task/%s-lexer holds commits main hasn't"
                              (file-name-nondirectory (directory-file-name ui))
                              (abbreviate-file-name (directory-file-name uis)) one)
                      said)))))

;; ====== RENAMED ======

(ert-deftest agent-workspace-worktree-repositories/moved-with-it ()
  "Renamed: its worktrees moved to NEW, locked with its new name, the old
folder gone.  A folder there already: refused, before anything moves."
  (agent-workspace-test-repositories--with "moved" (agent-workspace-test-repositories--lib ui flow)
    (let* ((grace (agent-workspace-test-repositories--agent project "grace"))
           (one (agent-workspace-test-repositories--issue project "Lexer" "ui"))
           (old (agent-workspace-test-repositories--dir grace ui)))
      (agent-workspace-give grace one "Lexer" "task")
      (make-directory (agent-workspace-repositories-directory project "ken") t)
      (should (equal (agent-workspace-worktree-move-blocker grace "ken")
                     ".agent-shell/repositories/ken is there already"))
      (agent-workspace-worktree-move grace "ada")
      (let ((dir (agent-workspace-test-repositories--dir grace ui)))
        (should (string-search "/repositories/ada/" dir))
        (should-not (file-exists-p old))
        (should-not (file-exists-p (file-name-directory (directory-file-name old))))
        (should (equal (agent-workspace-test-repositories--head dir) (format "task/%s-lexer" one)))
        (should (string-prefix-p "agent ada, crew of" (agent-workspace-test-repositories--locked ui dir)))))))

(defun agent-workspace-test-repositories--as-before (project agent repository)
  "AGENT's worktree in PROJECT, and its of REPOSITORY, named as before.
ROLE-NAME, their locks naming the role.  The folder of REPOSITORY's."
  (let* ((name (agent-workspace-agent-name agent))
         (folder (format "%s-%s" (agent-workspace-agent-role agent) name))
         (own (expand-file-name (concat ".agent-shell/worktrees/" folder "/") project))
         (its (agent-workspace-test-repositories--dir agent repository))
         (its-old (expand-file-name (format ".agent-shell/repositories/%s/%s/" folder
                                            (file-name-nondirectory (directory-file-name its)))
                                    project)))
    (make-directory (file-name-directory (directory-file-name its-old)) t)
    (pcase-dolist (`(,default-directory ,from ,to) (list (list project (agent-workspace-agent-worktree agent) own)
                                                         (list repository its its-old)))
      (agent-workspace-test-repositories--git "worktree" "unlock" (directory-file-name from))
      (agent-workspace-test-repositories--git "worktree" "move" (directory-file-name from) (directory-file-name to))
      (agent-workspace-test-repositories--git "worktree" "lock" "--reason"
                                              (format "agent %s (%s), crew of x" name (agent-workspace-agent-role agent))
                                              (directory-file-name to)))
    (delete-directory (file-name-directory (directory-file-name its)))
    (setf (agent-workspace-agent-worktree agent) own)
    its-old))

(ert-deftest agent-workspace-worktree-repositories/named-as-before-moved ()
  "Its worktrees named as before (ROLE-NAME), changes not committed in both:
found there until its session starts, its issue's prompt naming them; all
moved then, on their branches, with their changes, the prompt naming where
they are now.  Started again from crew.json, likewise."
  (agent-workspace-test-repositories--with "as-before" (agent-workspace-test-repositories--lib ui flow)
    (let* ((grace (agent-workspace-test-repositories--agent project "grace"))
           (one (agent-workspace-test-repositories--issue project "Lexer" "ui"))
           (branch (format "task/%s-lexer" one))
           (own (agent-workspace-agent-worktree grace))
           (its (agent-workspace-test-repositories--dir grace ui)))
      (agent-workspace-give grace one "Lexer" "task")
      (dolist (saved '(nil t))
        (let ((own-old nil)
              (its-old (agent-workspace-test-repositories--as-before project grace ui)))
          (setq own-old (agent-workspace-agent-worktree grace))
          (write-region "wip\n" nil (expand-file-name "wip" own-old))
          (write-region "wip\n" nil (expand-file-name "wip" its-old))
          ;; At work as the new code loads.
          (should (equal (agent-workspace-repository-worktree grace (file-name-nondirectory (directory-file-name ui))) its-old))
          (should (equal (mapcar (lambda (worktree) (plist-get worktree :worktree)) (agent-workspace-agent-repositories grace))
                         (list its-old)))
          (agent-workspace--git-run (agent-workspace--repositories-plan-go grace one "task" "Lexer") project)
          (should (string-search (abbreviate-file-name (directory-file-name its-old))
                                 (agent-workspace--repositories-prompt grace one)))
          (when saved
            (setf (agent-workspace-agent-worktree grace) nil))
          (agent-workspace-worktree-ensure grace)
          (should (equal (agent-workspace-agent-worktree grace) own))
          (should-not (file-exists-p own-old))
          (should-not (file-exists-p (file-name-directory (directory-file-name its-old))))
          (dolist (dir (list own its))
            (should (equal (agent-workspace-test-repositories--head dir) branch))
            (should (file-exists-p (expand-file-name "wip" dir))))
          (should (string-prefix-p "agent grace, crew of" (agent-workspace-test-repositories--locked ui its)))
          (should (string-prefix-p "agent grace, crew of" (agent-workspace-test-repositories--locked project own)))
          (should (string-search (abbreviate-file-name (directory-file-name its))
                                 (agent-workspace--repositories-prompt grace one))))))))

(ert-deftest agent-workspace-worktree-repositories/named-as-before-failing-midway ()
  "git refusing to move its worktree of another repository, named as before:
both where they were, locked, their changes there, said; it goes on there."
  (agent-workspace-test-repositories--with "before-midway" (agent-workspace-test-repositories--lib ui flow)
    (let* ((grace (agent-workspace-test-repositories--agent project "grace"))
           (one (agent-workspace-test-repositories--issue project "Lexer" "ui"))
           (git (symbol-function 'agent-workspace--git)))
      (agent-workspace-give grace one "Lexer" "task")
      (let* ((its-old (agent-workspace-test-repositories--as-before project grace ui))
             (own-old (agent-workspace-agent-worktree grace)))
        (write-region "wip\n" nil (expand-file-name "wip" its-old))
        (cl-letf (((symbol-function 'agent-workspace--git)
                   (lambda (&rest args)
                     (if (and (equal (seq-take args 2) '("worktree" "move")) (equal default-directory ui))
                         (error "git worktree: refused")
                       (apply git args)))))
          (should (equal (agent-workspace-worktree-ensure grace) own-old)))
        (should (seq-some (lambda (text) (string-search "grace keeps its worktree .agent-shell/worktrees/maintainer-grace: git worktree: refused" text))
                          said))
        (should (equal (agent-workspace-test-repositories--dir grace ui) its-old))
        (should (file-exists-p (expand-file-name "wip" its-old)))
        (should (stringp (agent-workspace-test-repositories--locked ui its-old)))
        (should (stringp (agent-workspace-test-repositories--locked project own-old)))
        (should-not (file-exists-p (expand-file-name ".agent-shell/repositories/grace" project)))))))

;; ====== NAMED ======

(ert-deftest agent-workspace-worktree-repositories/named-in-its-role-and-status ()
  "{worktree:NAME} in its role's tools, deny and instructions: its worktree
of the repository NAME, there or to come, ~/ for the home folder; naming
none of its repositories, a tools entry left out, the instructions
keeping it.  Status lists its worktrees, with their repository and branch."
  (agent-workspace-test-repositories--with "named" (agent-workspace-test-repositories--lib ui flow)
    (let* ((name (file-name-nondirectory (directory-file-name ui)))
           (agent-workspace-role-function
            (lambda (_project role)
              (list :name role
                    :tools (list (format "Edit({worktree:%s}/**)" name)
                                 (format "Bash(git -C {worktree:%s} commit:*)" name)
                                 "Bash(ls {worktree:nope})")
                    :instructions "Work in {worktree:nope}."
                    :repositories (agent-workspace-test-repositories--lib ui flow))))
           (grace (agent-workspace-test-repositories--agent project "grace"))
           (dir (abbreviate-file-name (directory-file-name (agent-workspace-test-repositories--dir grace ui))))
           (one (agent-workspace-test-repositories--issue project "Lexer" "ui")))
      (let ((filled (agent-workspace-role-filled grace)))
        (should (equal (plist-get filled :tools)
                       (list (format "Edit(%s/**)" (agent-workspace--shell-quote dir))
                             (format "Bash(git -C %s commit:*)" (agent-workspace--shell-quote dir)))))
        (should (equal (plist-get filled :instructions) "Work in {worktree:nope}.")))
      (agent-workspace-give grace one "Lexer" "task")
      (should (equal (plist-get (agent-workspace--request-agent-status grace) :repositories)
                     (vector (list :name name :repository (directory-file-name ui)
                                   :worktree (directory-file-name (agent-workspace-test-repositories--dir grace ui))
                                   :branch (format "task/%s-lexer" one))))))))

(provide 'agent-workspace-worktree-repositories-tests)

;;; agent-workspace-worktree-repositories-tests.el ends here
