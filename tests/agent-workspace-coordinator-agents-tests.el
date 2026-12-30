;;; agent-workspace-coordinator-agents-tests.el --- Tests for Agent workspace: agents that join and leave  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-coordinator-agents.el: one added, in crew.json at once; one
;; removed, given no issue from the moment it's accepted, checked again on what
;; bd says then; refused or called off, why, its work still there; an issue
;; that becomes ready meanwhile; one you remove, asked as before; one woken.
;; Each reason that keeps one is checked on real worktrees through scaling too
;; (agent-workspace-scaling-act-tests.el).  Crews of stand-in agents, their
;; issues the stand-in bd's.

;;; Code:

(require 'agent-workspace-test-helper)
(require 'agent-workspace-coordinator-dispatch-helper)

;; ====== HELPERS ======

(defvar agent-workspace-test-agents--over nil
  "What came of the removals, the last first: (NAME STATE MORE) each.")

(defmacro agent-workspace-test-agents (name &rest body)
  "BODY in a new project NAME with two workers, ada and ken, their loops off.
Their worktrees hold nothing."
  (declare (indent 1))
  `(agent-workspace-test-dispatch--with-crew ,name
     (let ((agent-workspace-test-agents--over nil)
           (ada (agent-workspace-test-dispatch--create "ada"))
           (ken (agent-workspace-test-dispatch--create "ken")))
       (ignore ada ken)
       ,@body)))

(defun agent-workspace-test-agents--remove (agent &rest keys)
  "AGENT removed by the coordinator, with KEYS: why it's refused, or nil."
  (apply #'agent-workspace-coordinator-remove agent
         :then (lambda (agent state more)
                 (push (list (agent-workspace-agent-name agent) state more) agent-workspace-test-agents--over))
         keys))

;; Its removal's question alone: the coordinator's own go on to bd.
(defun agent-workspace-test-agents--remove-held (agent)
  "AGENT's removal accepted, up to its first question to bd, held back.
What its worktrees hold looked at by then.  A function that asks it."
  (let ((ask (symbol-function 'agent-workspace--removal-ask))
        (held nil))
    (cl-letf (((symbol-function 'agent-workspace--removal-ask) (lambda (&rest args) (setq held args))))
      (should-not (agent-workspace-test-agents--remove agent))
      (should (agent-workspace-test-dispatch--wait (lambda () held) 30)))
    (lambda () (apply ask held))))

(defun agent-workspace-test-agents--over ()
  "Wait for a removal to be over: what came of it, (STATE MORE)."
  (should (agent-workspace-test-dispatch--wait (lambda () agent-workspace-test-agents--over) 30))
  (should (= (length agent-workspace-test-agents--over) 1))
  (cdr (pop agent-workspace-test-agents--over)))

(defun agent-workspace-test-agents--there-p (agent)
  "Non-nil if AGENT is in its crew, its worktree there, and not leaving."
  (and (memq agent (agent-workspace-agents (agent-workspace-agent-project agent)))
       (file-directory-p (agent-workspace-agent-worktree agent))
       (not (agent-workspace-coordinator-leaving-p agent))))

(defun agent-workspace-test-agents--saved (project)
  "The names of the agents in PROJECT's crew.json."
  (mapcar (lambda (entry) (plist-get entry :name)) (plist-get (car (agent-workspace-crew-read project t)) :agents)))

;; ====== ONE ADDED, ONE WOKEN ======

(ert-deftest agent-workspace-coordinator-agents/one-added ()
  "In the crew and in crew.json at once, a name of its own, its loop as asked,
its worktree made in the background, then THEN called."
  (agent-workspace-test-agents "added"
    (let* ((made nil)
           (new (agent-workspace-coordinator-add project nil :worker t :loop t
                                                 :then (lambda (agent why) (push (list agent why) made)))))
      (should (memq new (agent-workspace-agents project)))
      (should-not made)
      (should (agent-workspace-agent-loop new))
      (should (member (agent-workspace-agent-name new) (agent-workspace-test-agents--saved project)))
      (should (agent-workspace-test-dispatch--wait (lambda () made) 20))
      (should (equal made (list (list new nil))))
      (should (file-directory-p (agent-workspace-agent-worktree new)))
      (should-not (agent-workspace-agent-loop
                   (agent-workspace-coordinator-add project nil :worker t :name "zed"))))))

(ert-deftest agent-workspace-coordinator-agents/one-woken ()
  "Asleep, it's started again; being removed, that's called off."
  (agent-workspace-test-agents "woken"
    (agent-workspace-sleep ken)
    (should-not (agent-workspace-test-agents--remove ken))
    (agent-workspace-coordinator-wake ken)
    (should (equal (agent-workspace-test-agents--over) '(busy "it's woken")))
    (should (agent-workspace-test-dispatch--wait (lambda () (eq (agent-workspace-agent-state ken) 'desk)) 20))
    (should (agent-workspace-test-agents--there-p ken))))

;; ====== ONE REMOVED ======

(ert-deftest agent-workspace-coordinator-agents/one-removed ()
  "Accepted, it's leaving at once, asked again refused; then it's gone, its
worktree and crew.json's entry too, its branch with work kept and named."
  (agent-workspace-test-agents "removed"
    (let ((dir (agent-workspace-agent-worktree ken)))
      (let ((default-directory dir))
        (agent-workspace-test-dispatch--run "git" "checkout" "-q" "-b" "feat/x")
        (agent-workspace-test-dispatch--run "git" "commit" "-q" "--allow-empty" "-m" "work"))
      (should-not (agent-workspace-test-agents--remove ken))
      (should (agent-workspace-coordinator-leaving-p ken))
      (should (memq ken (agent-workspace-agents project)))
      (should (equal (agent-workspace-test-agents--remove ken) "it's being removed already"))
      (should (equal (agent-workspace-test-agents--over) '(left ("feat/x"))))
      (should (equal (agent-workspace-agents project) (list ada)))
      (should-not (agent-workspace-coordinator-leaving-p ken))
      (should-not (file-exists-p dir))
      (should (equal (agent-workspace-test-agents--saved project) '("ada")))
      (should (equal (agent-workspace-test-agents--remove ken) "it isn't in the crew"))
      (should (equal (agent-workspace-test-agents--remove ada) "it's the crew's last agent")))))

(ert-deftest agent-workspace-coordinator-agents/refused-saying-why ()
  "One that isn't free: refused at once, why in words, nothing asked of bd,
its work there as it was."
  (agent-workspace-test-agents "refused"
    (let ((file (expand-file-name "work.txt" (agent-workspace-agent-worktree ken))))
      (write-region "mine\n" nil file nil 'silent)
      (cl-letf (((symbol-function 'agent-workspace--bd-ask) (lambda (&rest _) (error "Asked"))))
        (pcase-dolist (`(,why ,set ,undo)
                       (list (list "it holds an issue"
                                   (lambda () (setf (agent-workspace-agent-issue ken) "demo-1"))
                                   (lambda () (setf (agent-workspace-agent-issue ken) nil)))
                             (list "its hand is raised"
                                   (lambda () (setf (agent-workspace-agent-state ken) 'hand))
                                   (lambda () (setf (agent-workspace-agent-state ken) 'desk)))
                             (list "it isn't at rest"
                                   (lambda () (setf (agent-workspace-agent-state ken) 'working))
                                   (lambda () (setf (agent-workspace-agent-state ken) 'desk)))
                             (list "it's pinned"
                                   (lambda () (agent-workspace-pin ken t)) (lambda () (agent-workspace-pin ken nil)))
                             (list "it's held"
                                   (lambda () (agent-workspace-hold ken t)) (lambda () (agent-workspace-hold ken nil)))
                             (list "its step has just ended, and its chat is on screen"
                                   (lambda () (puthash ken (list :until (+ (float-time) 60) :timer (run-at-time 60 nil #'ignore))
                                                       agent-workspace--looks))
                                   (lambda () (agent-workspace--look-end ken)))
                             (list "it's taking an issue"
                                   (lambda () (agent-workspace--dispatch-put ken :busy t))
                                   (lambda () (agent-workspace--dispatch-put ken :busy nil)))
                             (list "its background work runs"
                                   (lambda () (puthash ken (list :commands 1) agent-workspace--background))
                                   (lambda () (remhash ken agent-workspace--background)))))
          (should-not (agent-workspace-coordinator-stays ken))
          (funcall set)
          (should (equal (agent-workspace-test-agents--remove ken) why))
          (should (equal (agent-workspace-coordinator-stays ken) why))
          (should-not (agent-workspace-coordinator-leaving-p ken))
          (funcall undo)))
      (should (agent-workspace-test-agents--there-p ken))
      (should (file-exists-p file))
      (should-not agent-workspace-test-agents--over))))

(ert-deftest agent-workspace-coordinator-agents/its-work-keeps-it ()
  "Changes not committed, then a commit no other branch holds: it stays, why
said, the file and the commit there, and it's given issues again."
  (agent-workspace-test-agents "work"
    (let* ((dir (agent-workspace-agent-worktree ken))
           (file (expand-file-name "work.txt" dir))
           (default-directory dir))
      (write-region "mine\n" nil file nil 'silent)
      (should-not (agent-workspace-test-agents--remove ken))
      (should (equal (agent-workspace-test-agents--over) '(work "its worktree has changes not committed")))
      (should (agent-workspace-test-agents--there-p ken))
      (should (file-exists-p file))
      (agent-workspace-test-dispatch--run "git" "add" "work.txt")
      (agent-workspace-test-dispatch--run "git" "commit" "-q" "-m" "work")
      (should-not (agent-workspace-test-agents--remove ken))
      (should (equal (agent-workspace-test-agents--over) '(work "its worktree has a commit no other branch holds")))
      (should (agent-workspace-test-agents--there-p ken))
      (should (string-search "work" (agent-workspace-test-dispatch--run "git" "log" "-1" "--format=%s")))
      (let ((id (agent-workspace-test-dispatch--issue project "hold: one" "build" 2)))
        (agent-workspace-loop-set ken t)
        (should (agent-workspace-test-dispatch--wait (lambda () (equal (agent-workspace-agent-issue ken) id))))))))

(ert-deftest agent-workspace-coordinator-agents/its-work-elsewhere-keeps-it ()
  "Work of it on another machine: it stays, saying where, its worktree there."
  (agent-workspace-test-agents "elsewhere"
    (let ((agent-workspace-work-elsewhere-functions
           (list (lambda (agent) (and (eq agent ken) "its last work may still be on buildbox")))))
      (should-not (agent-workspace-test-agents--remove ken))
      (should (equal (agent-workspace-test-agents--over) '(work "its last work may still be on buildbox")))
      (should (agent-workspace-test-agents--there-p ken))
      (should (file-directory-p (agent-workspace-agent-worktree ken))))))

(ert-deftest agent-workspace-coordinator-agents/ready-meanwhile-called-off ()
  "An issue that becomes ready while ken is being removed, before bd is asked:
not given to it while it's leaving, however often the coordinator looks; the
removal is called off, and then ken takes it."
  (agent-workspace-test-agents "called-off"
    (agent-workspace-loop-set ken t)
    (agent-workspace-test-dispatch--all-in (list ken) 'nap 20)
    (agent-workspace-test-dispatch--quiet ken)
    (let ((ask (agent-workspace-test-agents--remove-held ken)))
      (should (agent-workspace-coordinator-leaving-p ken))
      (let ((id (agent-workspace-test-dispatch--issue project "hold: one" "build" 2)))
        (should-not (plist-get (agent-workspace-coordinator-match
                                project (list (list :id id :labels '("build") :type "task")))
                               :pairs))
        (dotimes (_ 2) (agent-workspace-test-dispatch--changed project ken))
        (should-not (agent-workspace-agent-issue ken))
        (should (equal (agent-workspace-test-dispatch--status project id) "open"))
        (funcall ask)
        (should (equal (agent-workspace-test-agents--over) (list 'busy (format "%s is ready for a builder" id))))
        (should (agent-workspace-test-dispatch--wait (lambda () (equal (agent-workspace-agent-issue ken) id))))
        (should (agent-workspace-test-agents--there-p ken))))))

(ert-deftest agent-workspace-coordinator-agents/ready-meanwhile-another-s ()
  "An issue that becomes ready once bd said none was: ken goes, never given
it, and another builder gets it."
  (agent-workspace-test-agents "another"
    (dolist (agent (list ada ken)) (agent-workspace-loop-set agent t))
    (agent-workspace-test-dispatch--all-in (list ada ken) 'nap 20)
    (mapc #'agent-workspace-test-dispatch--quiet (list ada ken))
    (let ((ask (symbol-function 'agent-workspace--bd-ask))
          (id nil))
      (cl-letf (((symbol-function 'agent-workspace--bd-ask)
                 (lambda (&rest args)
                   ;; Its second question: what's in progress.
                   (when (and (not id) (equal (car (nth 2 args)) "list"))
                     (setq id (agent-workspace-test-dispatch--issue project "hold: one" "build" 2)))
                   (apply ask args))))
        (should-not (agent-workspace-test-agents--remove ken))
        (should (equal (agent-workspace-test-agents--over) '(left nil))))
      (should id)
      (should (equal (agent-workspace-agents project) (list ada)))
      (agent-workspace-test-dispatch--changed project)
      (should (agent-workspace-test-dispatch--wait (lambda () (equal (agent-workspace-agent-issue ada) id))))
      (should (equal (agent-workspace-test-dispatch--holder project id) '("in_progress" . "ada")))
      (should-not (agent-workspace-test-dispatch--prompts "ken")))))

(ert-deftest agent-workspace-coordinator-agents/called-off-by-what-it-does ()
  "Given an issue by you, put to work, or its issue claimed outside Emacs
while it's being removed: it stays."
  (agent-workspace-test-agents "does"
    (should-not (agent-workspace-test-agents--remove ken))
    (agent-workspace--set-state ken 'working)
    (should (equal (agent-workspace-test-agents--over) '(busy "it did something meanwhile")))
    (agent-workspace--set-state ken 'desk)
    (should-not (agent-workspace-test-agents--remove ken))
    (agent-workspace--note-issue ken "demo-9")
    (should (equal (agent-workspace-test-agents--over) '(busy "it did something meanwhile")))
    (agent-workspace--note-issue ken nil)
    ;; Claimed once nothing looks at the issues any more: only bd's answer to
    ;; the removal tells of it.
    (let ((id (agent-workspace-test-dispatch--issue project "hold: one" "review" 2))
          (ask (agent-workspace-test-agents--remove-held ken)))
      (agent-workspace-test-dispatch--quiet ken)
      (let ((default-directory project))
        (agent-workspace-test-dispatch--run "bd" "update" id "--assignee" "ken" "--status" "in_progress"))
      (should-not (agent-workspace-agent-issue ken))
      (funcall ask)
      (should (equal (agent-workspace-test-agents--over) '(busy "it holds an issue"))))
    (should (agent-workspace-test-agents--there-p ken))))

(ert-deftest agent-workspace-coordinator-agents/not-known-or-no-longer-wanted ()
  "Bd failing, an error, or the one who asked no longer wanting it: it stays,
and isn't leaving any more."
  (agent-workspace-test-agents "unknown"
    (cl-letf (((symbol-function 'agent-workspace--bd-ask)
               (lambda (_project _actor _args callback) (funcall callback '(1 . "Error: locked")) #'ignore)))
      (should-not (agent-workspace-test-agents--remove ken))
      ;; Asked in the background, once git, lsof and ps have answered.
      (pcase-let ((`(,state ,why) (agent-workspace-test-agents--over)))
        (should (eq state 'unknown))
        (should (string-prefix-p "what it holds isn't known: " why))))
    (should (agent-workspace-test-agents--there-p ken))
    (should-not (agent-workspace-test-agents--remove ken :wanted #'ignore))
    (should (equal (agent-workspace-test-agents--over) '(busy "it's no longer one too many")))
    (should (agent-workspace-test-agents--there-p ken))
    (should-not (agent-workspace-test-agents--remove ken :wanted (lambda () (error "Broken"))))
    (should (equal (agent-workspace-test-agents--over) '(failed "Broken")))
    (should (agent-workspace-test-agents--there-p ken))))

(ert-deftest agent-workspace-coordinator-agents/one-you-remove ()
  "Yours goes whatever holds it, you asked about its work first, and it's
given no issue while you are; you quitting, it stays."
  (agent-workspace-test-agents "yours"
    (agent-workspace-pin ken t)
    (let ((forget (symbol-function 'agent-workspace-forget))
          (leaving nil))
      (cl-letf (((symbol-function 'agent-workspace-forget)
                 (lambda (&rest _) (setq leaving (agent-workspace-coordinator-leaving-p ken)) (signal 'quit nil))))
        (should (eq (condition-case nil (agent-workspace-test-agents--remove ken :asked t) (quit 'quit)) 'quit)))
      (should leaving)
      (should (agent-workspace-test-agents--there-p ken))
      (cl-letf (((symbol-function 'agent-workspace-forget)
                 (lambda (agent worktree then)
                   (should-not worktree)
                   (funcall forget agent worktree then))))
        (should-not (agent-workspace-test-agents--remove ken :asked t)))
      ;; Out of the crew as it returns, git going on.
      (should (equal (agent-workspace-agents project) (list ada)))
      (should (eq (car (agent-workspace-test-agents--over)) 'left)))))

(ert-deftest agent-workspace-coordinator-agents/the-crew-closing ()
  "The crew closed while one is being removed: called off, it's still in
crew.json."
  (agent-workspace-test-agents "closing"
    (should-not (agent-workspace-test-agents--remove ken))
    (agent-workspace-close project)
    (should (equal (agent-workspace-test-agents--over) '(busy "the crew closes")))
    (should (member "ken" (agent-workspace-test-agents--saved project)))))

(provide 'agent-workspace-coordinator-agents-tests)

;;; agent-workspace-coordinator-agents-tests.el ends here
