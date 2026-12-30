;;; agent-workspace-coordinator-steps-tests.el --- Tests of the steps that code does  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Yorgos S.

;; Author: Yorgos S.  <https://github.com/smyrgeorge>
;; Assisted-by: Claude:claude-opus-5-6
;; URL: https://github.com/smyrgeorge/agent-workspace

;;; Commentary:

;; A flow's merge and its command done by the coordinator
;; (coordinator-steps.el): its claim, its queue, what comes of each result, its
;; questions, one too long or stopped, a restart in the middle, the branch
;; removed.  On the stand-in bd and real git; Agent workflow's merge stood in
;; for by git's own, or by the result a test gives, but in the tests that merge
;; with it, those of a merge in several repositories among them.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'agent-workspace)
(require 'agent-workspace-parts)
(require 'agent-workspace-test-helper)

;; Loaded before a test stands in for its merge: loaded in one, by the flows'
;; reader, it would put its own back.
(require 'agent-workflow-parts nil t)

(defvar agent-ui-trust-file)

(defvar agent-workspace-test-steps--merges nil "The merges asked for, the last first: (BRANCH . KEYS).")
(defvar agent-workspace-test-steps--results nil
  "What the next merges answer: a result each, or `hold': none comes.
No more: git merges.")
(defvar agent-workspace-test-steps--held nil "The callbacks of the merges held, the last first.")
(defvar agent-workspace-test-steps--stopped nil "The merges stopped.")
(defvar agent-workspace-test-steps--posts nil "The room's lines, the last first.")
(defvar agent-workspace-test-steps--logged nil "The log's entries, the last first.")
(defvar agent-workspace-test-steps--paused nil "Non-nil while the crew is paused.")
(defvar agent-workspace-test-steps--trusted t "Non-nil if every suite may run.")

(defconst agent-workspace-test-steps--flow
  '(("build" :name "build" :role "builder" :outcomes (("done" . continue)))
    ("review" :name "review" :needs ("build") :role "reviewer"
     :outcomes (("approved" . continue) ("changes" rerun "build")))
    ("merge" :name "merge" :needs ("review") :kind merge :suite "make test"
     :outcomes (("done" . end) ("failed" rerun "build"))))
  "The jobs of a flow that ends with a merge.")

(defconst agent-workspace-test-steps--file
  "description: Shipped.
jobs:
  build:
    role: builder
  review:
    needs: build
    role: reviewer
    outcomes:
      approved: continue
      changes: rerun build
  merge:
    needs: review
    uses: merge
    with:
      suite: make test
    outcomes:
      done: end
      failed: rerun build
"
  "Its file.")

(defun agent-workspace-test-steps--bd (actor &rest args)
  "Bd run with ARGS as ACTOR."
  (let ((process-environment (cons (concat "BEADS_ACTOR=" actor) process-environment)))
    (apply #'agent-workspace-test--call "bd" args)))

(defun agent-workspace-test-steps--json (&rest args)
  "Bd's JSON for ARGS, alists."
  (json-parse-string (with-output-to-string
                       (with-current-buffer standard-output
                         (apply #'call-process "bd" nil t nil (append args '("--json")))))
                     :object-type 'alist :array-type 'list))

(defun agent-workspace-test-steps--get (id key)
  "KEY of issue ID now."
  (alist-get key (car (agent-workspace-test-steps--json "show" id))))

(defun agent-workspace-test-steps--now (id)
  "Issue ID now: its status, assignee and labels sorted."
  (let ((issue (car (agent-workspace-test-steps--json "show" id))))
    (list (alist-get 'status issue) (alist-get 'assignee issue)
          (sort (copy-sequence (alist-get 'labels issue)) #'string<))))

(defun agent-workspace-test-steps--git (&rest args)
  "What git said, run with ARGS in `default-directory', and its status first."
  (with-temp-buffer
    (let ((status (apply #'call-process "git" nil t nil args)))
      (cons status (string-trim (buffer-string))))))

(defun agent-workspace-test-steps--commit (file text)
  "FILE with TEXT committed in `default-directory'."
  (write-region text nil file nil 'silent)
  (agent-workspace-test--call "git" "add" file)
  (agent-workspace-test--call "git" "commit" "-q" "-m" (concat "Change " file)))

(defun agent-workspace-test-steps--branch (branch file text)
  "BRANCH made from main, FILE with TEXT committed on it; main checked out."
  (agent-workspace-test--call "git" "checkout" "-q" "-b" branch "main")
  (agent-workspace-test-steps--commit file text)
  (agent-workspace-test--call "git" "checkout" "-q" "main"))

(defun agent-workspace-test-steps--branches ()
  "The project's branches, but main."
  (delete "main" (split-string (cdr (agent-workspace-test-steps--git "branch" "--format=%(refname:short)")) "\n" t)))

(defun agent-workspace-test-steps--merged ()
  "The merge commits of main, the last first."
  (split-string (cdr (agent-workspace-test-steps--git "log" "--merges" "--format=%s" "main")) "\n" t))

(defun agent-workspace-test-steps--merge (project branch callback &rest keys)
  "Agent workflow's merge of BRANCH into PROJECT, stood in for.
CALLBACK and KEYS: as `agent-workflow-merge-branch' takes them."
  (push (cons branch keys) agent-workspace-test-steps--merges)
  (let ((result (pop agent-workspace-test-steps--results)))
    (if (eq result 'hold)
        (push callback agent-workspace-test-steps--held)
      (run-at-time
       0 nil
       (lambda ()
         (funcall callback
                  (append (list :branch branch :into "main")
                          (or result
                              (let ((default-directory project))
                                (if (eql 0 (car (agent-workspace-test-steps--git "merge-base" "--is-ancestor" branch "main")))
                                    '(:result nothing)
                                  (agent-workspace-test--call "git" "merge" "-q" "--no-ff" "--no-edit" branch)
                                  (list :result 'merged
                                        :commit (cdr (agent-workspace-test-steps--git "rev-parse" "HEAD")))))))))))
    (list 'merging branch)))

(defmacro agent-workspace-test-steps (&rest body)
  "BODY in a project, `project', whose flow ship ends with a merge.
Its crew: ken, a builder at his desk.  `flows', its flows, may be changed."
  (declare (indent 0))
  `(agent-workspace-test-with-stand-in-bd
     (let* ((project (file-name-as-directory
                      (file-truename (make-temp-file (agent-workspace-test-tmp-file "steps-") t))))
            (default-directory project)
            (file (expand-file-name ".agent-workspace/flows/ship.yml" project))
            (flows (list (list "ship" :name "ship" :file file :jobs agent-workspace-test-steps--flow)))
            (agent-workspace--crews (make-hash-table :test #'equal))
            (agent-workspace--room-moves (make-hash-table :test #'equal))
            (agent-workspace--steps (make-hash-table :test #'equal))
            (agent-workspace--opening (make-hash-table :test #'eq))
            (agent-workspace--questions nil)
            (agent-workspace--steps-debounce 0.02)
            (agent-workspace--steps-retry 0.05)
            (agent-workspace-question-functions nil)
            (agent-workspace-test-steps--merges nil)
            (agent-workspace-test-steps--results nil)
            (agent-workspace-test-steps--held nil)
            (agent-workspace-test-steps--stopped nil)
            (agent-workspace-test-steps--posts nil)
            (agent-workspace-test-steps--logged nil)
            (agent-workspace-test-steps--paused nil)
            (agent-workspace-test-steps--trusted t)
            (trusted-p (symbol-function 'agent-ui-dashboard-trusted-p))
            (ken (agent-workspace--make-agent :name "ken" :role "builder" :project project :state 'desk)))
       (puthash project (list ken) agent-workspace--crews)
       (make-directory (file-name-directory file) t)
       (write-region agent-workspace-test-steps--file nil file nil 'silent)
       (agent-workspace-test--call "git" "init" "-q" "-b" "main")
       (agent-workspace-test-git-user)
       (agent-workspace-test-stand-in-bd-init)
       (agent-workspace-test-steps--commit "lexer.el" "one\n")
       (cl-letf (((symbol-function 'agent-workspace-flows) (lambda (&optional _) flows))
                 ;; The file's own reader: an Agent workflow from before the
                 ;; steps that code does finds errors in it.
                 ((symbol-function 'agent-workspace--flows-parsed) (lambda (&rest _) (list flows)))
                 ((symbol-function 'agent-workspace-roles) (lambda (&optional _) agent-workspace-test-flows--roles))
                 ((symbol-function 'agent-workspace-live-p) (lambda (_) t))
                 ((symbol-function 'agent-workspace-paused-p) (lambda (_) agent-workspace-test-steps--paused))
                 ((symbol-function 'agent-workspace--changed) #'ignore)
                 ((symbol-function 'agent-workspace--log-write)
                  (lambda (_project entry) (push entry agent-workspace-test-steps--logged)))
                 ((symbol-function 'agent-workspace-room-post)
                  (lambda (_project &rest entry) (push entry agent-workspace-test-steps--posts)))
                 ((symbol-function 'agent-ui-dashboard-trusted-p)
                  (lambda (&rest args) (or agent-workspace-test-steps--trusted (apply trusted-p args))))
                 ((symbol-function 'agent-workflow-merge-branch) #'agent-workspace-test-steps--merge)
                 ;; Agent workflow's own, when it's there.
                 ((symbol-function 'agent-workflow-main-branch)
                  (if (fboundp 'agent-workflow-main-branch) (symbol-function 'agent-workflow-main-branch) (lambda (_) "main")))
                 ((symbol-function 'agent-workflow-merge-stop)
                  (lambda (merging) (push merging agent-workspace-test-steps--stopped))))
         (unwind-protect (progn ,@body)
           (agent-workspace--steps-closing-h project))))))

(defun agent-workspace-test-steps--approved (title file text)
  "An issue TITLE, reviewed, at the merge, its branch changing FILE to TEXT.
Its id."
  (agent-workspace-test-steps--bd "sam" "create" "--title" title "--labels" "flow:ship,step:merge")
  (let ((id (alist-get 'id (car (agent-workspace-test-steps--json "list")))))
    ;; Bd lists the newest first.
    (agent-workspace-test-steps--branch (format "task/%s-%s" id (downcase title)) file text)
    id))

(defun agent-workspace-test-steps--look (project)
  "The coordinator looks for a step to do in PROJECT; wait until it rests."
  (agent-workspace--steps-soon project)
  (agent-workspace-test-steps--rest project))

(defun agent-workspace-test-steps--wait (predicate)
  "Wait until PREDICATE returns non-nil.  Its value, or nil."
  ;; The most it waits is for a hang: a merge in several repositories runs
  ;; dozens of processes, 5 s on a busy machine, over 20 on a busier one.
  ;; What a test waits to see killed must live far longer than this, or it
  ;; ends by itself in time, killed or not: sleep 600, not 60.
  (agent-workspace-test-wait-for predicate 90))

(defun agent-workspace-test-steps--rest (project)
  "Wait until the coordinator does nothing in PROJECT."
  (should (agent-workspace-test-steps--wait
           (lambda () (not (or (agent-workspace--steps-get project :look) (agent-workspace--steps-get project :works)
                               (agent-workspace--steps-get project :timer)))))))

(defun agent-workspace-test-steps--question (project)
  "PROJECT's one question."
  (should (= (length (agent-workspace-questions project)) 1))
  (car (agent-workspace-questions project)))

(defun agent-workspace-test-steps--labels (project)
  "The labels of the answers of PROJECT's one question."
  (mapcar (lambda (answer) (plist-get answer :label))
          (plist-get (agent-workspace-test-steps--question project) :answers)))

(defun agent-workspace-test-steps--answer (project label)
  "PROJECT's one question answered with LABEL: why it wasn't done, or nil."
  (let ((done nil))
    (agent-workspace-question-answer (plist-get (agent-workspace-test-steps--question project) :id) label
                                     (lambda (why) (setq done (list why))))
    (should (agent-workspace-test-steps--wait (lambda () done)))
    (car done)))

(defun agent-workspace-test-steps--rebuilt (id)
  "Issue ID, returned to build, built and approved again."
  (agent-workspace-test-steps--bd "ken" "update" id "--claim")
  (agent-workspace-test-steps--bd "ken" "update" id "--status" "open" "--assignee" "" "--remove-label" "build"
                                  "--add-label" "review")
  (agent-workspace-test-steps--bd "ada" "update" id "--claim")
  (agent-workspace-test-steps--bd "ada" "update" id "--status" "open" "--assignee" "" "--remove-label" "review"
                                  "--add-label" "step:merge"))

(defun agent-workspace-test-steps--said (text)
  "Non-nil if a line of the room has TEXT."
  (seq-some (lambda (post) (string-search text (plist-get post :text))) agent-workspace-test-steps--posts))

;; ====== MERGED ======

(ert-deftest agent-workspace-coordinator-steps/merged-closed-its-branch-removed ()
  "An approved issue: claimed, merged with its suite, closed, its branch gone."
  (agent-workspace-test-steps
    (let ((id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")))
      (agent-workspace-test-steps--look project)
      (should (agent-workspace-test-steps--wait (lambda () (not (agent-workspace-test-steps--branches)))))
      (should (equal (agent-workspace-test-steps--now id) '("closed" "coordinator" ("flow:ship" "step:merge"))))
      (should (string-match-p "\\`Merged task/demo-1-lexer into main ([0-9a-f]\\{10\\})\\'"
                              (agent-workspace-test-steps--get id 'close_reason)))
      (should (= (length (agent-workspace-test-steps--merged)) 1))
      (pcase-let ((`((,branch . ,keys)) agent-workspace-test-steps--merges))
        (should (equal branch "task/demo-1-lexer"))
        (should (equal (list (plist-get keys :suite) (plist-get keys :name) (plist-get keys :go)) '("make test" "demo-1" nil))))
      ;; Said as it starts and as it ends, in the room and in the log.
      (should (agent-workspace-test-steps--said "merging task/demo-1-lexer, for demo-1, once this passes: make test"))
      (should (agent-workspace-test-steps--said "demo-1, at merge: Merged task/demo-1-lexer into main"))
      (should (equal (mapcar (lambda (entry) (list (plist-get entry :kind) (or (plist-get entry :state) (plist-get entry :outcome))
                                                   (plist-get entry :does)))
                             (reverse agent-workspace-test-steps--logged))
                     '((step "started" merge) (step "done" merge) (move "done" end))))
      (should-not (agent-workspace-questions project)))))

(defun agent-workspace-test-steps--list (project)
  "PROJECT's issue list's lines, its issues as bd has them now, as text.
A line's blanks after its first word each one space."
  (mapcar (lambda (line)
            (let ((line (string-trim-right (substring-no-properties line))))
              (concat (make-string (- (length line) (length (string-trim-left line))) ?\s)
                      (string-join (split-string line) " "))))
          (agent-workspace--issues-lines
           project
           (agent-workspace--issues-parse project (list :all (agent-workspace-test-steps--json "list")
                                                        :ready (agent-workspace-test-steps--json "ready")
                                                        :done nil))
           60)))

(ert-deftest agent-workspace-coordinator-steps/shown-as-it-goes ()
  "While it merges: in progress, the coordinator's, on the minimap and in the
issue list, under automatic, its avatar on the row; there, no avatar, while
it only waits to be merged."
  (agent-workspace-test-steps
    (let ((id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")))
      (setq agent-workspace-test-steps--results '(hold))
      (should-not (agent-workspace-steps-going project))
      (should (equal (seq-take (member "▾ READY (1)" (agent-workspace-test-steps--list project)) 3)
                     '("▾ READY (1)" "  > automatic 1" "  t demo-1 Lexer")))
      (agent-workspace--steps-soon project)
      (should (agent-workspace-test-steps--wait (lambda () agent-workspace-test-steps--held)))
      (should (equal (agent-workspace-test-steps--now id) '("in_progress" "coordinator" ("flow:ship" "step:merge"))))
      (should (equal (seq-take (car (agent-workspace-steps-going project)) 6)
                     '(:id "demo-1" :title "demo-1 (Lexer)" :job "merge")))
      (let ((lane (car (last (agent-workspace-minimap-text project 60)))))
        (should (string-match-p "> │ ▶  demo-1 at merge\\'" lane))
        (should (equal (get-text-property 0 'help-echo lane) "The coordinator does the step merge of demo-1 (Lexer)")))
      (should (equal (seq-take (agent-workspace-test-steps--list project) 5)
                     '("▾ IN PROGRESS (1)" "  > automatic 1" "  ▌☻ t demo-1 Lexer" "" "▾ READY (0)"))))))

(ert-deftest agent-workspace-coordinator-steps/one-after-the-other ()
  "Two approved: the second is claimed once the first is over, P0 first."
  (agent-workspace-test-steps
    (let ((first (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n"))
          (second (agent-workspace-test-steps--approved "Parser" "parser.el" "one\n")))
      (setq agent-workspace-test-steps--results '(hold))
      (agent-workspace--steps-soon project)
      (should (agent-workspace-test-steps--wait (lambda () agent-workspace-test-steps--held)))
      ;; Looked again meanwhile: nothing more.
      (agent-workspace--steps-soon project)
      (agent-workspace-test-sleep 0.3)
      (should (equal (car (agent-workspace-test-steps--now first)) "in_progress"))
      (should (equal (car (agent-workspace-test-steps--now second)) "open"))
      (should (= (length agent-workspace-test-steps--merges) 1))
      (funcall (car agent-workspace-test-steps--held) '(:branch "task/demo-1-lexer" :into "main" :result nothing))
      (agent-workspace-test-steps--rest project)
      (should (equal (mapcar #'car agent-workspace-test-steps--merges) '("task/demo-2-parser" "task/demo-1-lexer")))
      (should (equal (list (car (agent-workspace-test-steps--now first)) (car (agent-workspace-test-steps--now second)))
                     '("closed" "closed"))))))

(ert-deftest agent-workspace-coordinator-steps/no-branch-passes ()
  "An issue with no branch, and one whose branch adds nothing: closed."
  (agent-workspace-test-steps
    (agent-workspace-test-steps--bd "sam" "create" "--title" "Talk" "--labels" "flow:ship,step:merge")
    (agent-workspace-test-steps--bd "sam" "create" "--title" "Walk" "--labels" "flow:ship,step:merge")
    (agent-workspace-test--call "git" "branch" "task/demo-2-walk")
    (agent-workspace-test-steps--look project)
    (should (equal (agent-workspace-test-steps--get "demo-1" 'close_reason) "demo-1 has no branch: nothing to merge"))
    (should (equal (agent-workspace-test-steps--get "demo-2" 'close_reason) "main has all of task/demo-2-walk: nothing to merge"))
    (should-not agent-workspace-test-steps--merges)
    (should (agent-workspace-test-steps--wait (lambda () (not (agent-workspace-test-steps--branches)))))))

(ert-deftest agent-workspace-coordinator-steps/on-to-the-next-step ()
  "Done leads on to a role's step: open, nobody's, its branch kept."
  (agent-workspace-test-steps
    (setq flows (list (list "ship" :name "ship" :file file
                            :jobs '(("merge" :name "merge" :kind merge :outcomes (("done" . continue)))
                                    ("check" :name "check" :needs ("merge") :role "tester" :outcomes (("done" . end)))))))
    (let ((id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")))
      (agent-workspace-test-steps--look project)
      (should (equal (agent-workspace-test-steps--now id) '("open" nil ("flow:ship" "test"))))
      (should (string-search "Merged task/demo-1-lexer into main" (agent-workspace-test-steps--get id 'notes)))
      (should (agent-workspace-test-steps--branches)))))

;; ====== WHICH ISSUES ======

(ert-deftest agent-workspace-coordinator-steps/moved-there-by-hand ()
  "An issue moved to the merge by hand is picked up as .beads changes.
One of another's waits."
  (agent-workspace-test-steps
    (agent-workspace-test-steps--bd "sam" "create" "--title" "Lexer" "--labels" "flow:ship,review")
    (agent-workspace-test-steps--bd "sam" "create" "--title" "Held" "--labels" "flow:ship,step:merge")
    (agent-workspace-test-steps--bd "ada" "update" "demo-2" "--claim")
    (agent-workspace-test-steps--look project)
    (should-not agent-workspace-test-steps--posts)
    (agent-workspace-test-steps--bd "sam" "update" "demo-1" "--remove-label" "review" "--add-label" "step:merge")
    ;; What the watch of .beads calls.
    (agent-workspace--dispatch-look-all project)
    (agent-workspace-test-steps--rest project)
    (should (equal (mapcar (lambda (id) (car (agent-workspace-test-steps--now id))) '("demo-1" "demo-2"))
                   '("closed" "in_progress")))
    (should (equal (cadr (agent-workspace-test-steps--now "demo-2")) "ada"))))

(ert-deftest agent-workspace-coordinator-steps/an-agent-moves-it-there ()
  "A move the coordinator makes for an agent: it looks at once."
  (agent-workspace-test-steps
    (agent-workspace-test-steps--bd "sam" "create" "--title" "Lexer" "--labels" "flow:ship,review")
    (agent-workspace-test-steps--bd "ada" "update" "demo-1" "--claim")
    (agent-workspace-coordinator-make
     (agent-workspace-coordinator-work-out
      project (agent-workspace--issue (car (agent-workspace-test-steps--json "show" "demo-1"))) "approved" :by "ada")
     (lambda (made) (agent-workspace-coordinator-say (plist-get made :move))))
    (should (agent-workspace-test-steps--wait (lambda () (equal (car (agent-workspace-test-steps--now "demo-1")) "closed"))))
    (agent-workspace-test-steps--rest project)))

(ert-deftest agent-workspace-coordinator-steps/moved-away-given-back ()
  "The coordinator's issue moved by hand to a role's step: open again, nobody's."
  (agent-workspace-test-steps
    (agent-workspace-test-steps--bd "sam" "create" "--title" "Lexer" "--labels" "flow:ship,build")
    (agent-workspace-test-steps--bd "coordinator" "update" "demo-1" "--claim")
    (agent-workspace-test-steps--look project)
    (should (equal (agent-workspace-test-steps--now "demo-1") '("open" nil ("build" "flow:ship"))))))

(ert-deftest agent-workspace-coordinator-steps/not-without-its-merge ()
  "Without Agent workflow's merge, or in a flow with none, nothing is asked.
A command needs no Agent workflow's."
  (agent-workspace-test-steps
    (let ((id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n"))
          (all flows))
      (cl-letf (((symbol-function 'agent-workflow-merge-branch) nil)
                ((symbol-function 'require) (lambda (&rest _) nil)))
        (should-not (agent-workspace--steps-p project))
        (setq flows (list agent-workspace-test-flows--shipped))
        (should (agent-workspace--steps-p project)))
      (setq flows agent-workspace-test-flows--data)
      (should-not (agent-workspace--steps-p project))
      (agent-workspace--steps-soon project)
      (should-not (agent-workspace--steps-get project :timer))
      (setq flows all)
      (should (equal (car (agent-workspace-test-steps--now id)) "open")))))

(ert-deftest agent-workspace-coordinator-steps/paused ()
  "A paused crew starts no step; the one going ends, and no other starts."
  (agent-workspace-test-steps
    (let ((first (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n"))
          (second (agent-workspace-test-steps--approved "Parser" "parser.el" "one\n")))
      (setq agent-workspace-test-steps--paused t)
      (agent-workspace-test-steps--look project)
      (should (equal (car (agent-workspace-test-steps--now first)) "open"))
      (setq agent-workspace-test-steps--paused nil
            agent-workspace-test-steps--results '(hold))
      (agent-workspace--steps-soon project)
      (should (agent-workspace-test-steps--wait (lambda () agent-workspace-test-steps--held)))
      (setq agent-workspace-test-steps--paused t)
      (funcall (car agent-workspace-test-steps--held) '(:branch "task/demo-1-lexer" :into "main" :result nothing))
      (agent-workspace-test-steps--rest project)
      (should (equal (car (agent-workspace-test-steps--now first)) "closed"))
      (should (equal (car (agent-workspace-test-steps--now second)) "open"))
      (setq agent-workspace-test-steps--paused nil)
      (agent-workspace-test-steps--look project)
      (should (equal (car (agent-workspace-test-steps--now second)) "closed")))))

;; ====== FAILED ======

(ert-deftest agent-workspace-coordinator-steps/a-conflict-returns-it ()
  "A conflict: back to build, nobody's, its files in the notes."
  (agent-workspace-test-steps
    (let ((id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")))
      (setq agent-workspace-test-steps--results '((:result conflict :files ("lexer.el" "a b.el"))))
      (agent-workspace-test-steps--look project)
      (should (equal (agent-workspace-test-steps--now id) '("open" nil ("build" "flow:ship"))))
      (should (equal (agent-workspace-test-steps--get id 'notes)
                     "task/demo-1-lexer conflicts with main in lexer.el, a b.el. Nothing was merged: merge main into \
the branch, and mend them there."))
      (should (agent-workspace-test-steps--said "demo-1 failed at merge: task/demo-1-lexer conflicts with main in lexer.el"))
      (should (agent-workspace-test-steps--branches))
      (should-not (agent-workspace-questions project)))))

(ert-deftest agent-workspace-coordinator-steps/a-failing-suite-returns-it ()
  "A suite failing: its status, its output's end, plain, and its log's path."
  (agent-workspace-test-steps
    (let ((id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")))
      (setq agent-workspace-test-steps--results
            (list (list :result 'suite-failed :status 2 :log "/tmp/demo-1.log"
                        :output (concat (mapconcat (lambda (n) (format "line %d" n)) (number-sequence 1 50) "\n")
                                        "\n\e[31mFAILED\e[0m lexer\r\n"))))
      (agent-workspace-test-steps--look project)
      (should (equal (agent-workspace-test-steps--now id) '("open" nil ("build" "flow:ship"))))
      (let ((notes (agent-workspace-test-steps--get id 'notes)))
        (should (string-prefix-p "task/demo-1-lexer merged with main doesn't pass make test: exit status 2. Nothing was merged.\n\
Log: /tmp/demo-1.log\nThe end of its output:\n\nline 22\n" notes))
        (should (string-suffix-p "line 50\nFAILED lexer" notes))))
    (should (equal (car (agent-workspace--steps-suite-told "b" "main" "make test" '(:status timeout :output "")))
                   "b merged with main doesn't pass make test: stopped, it took too long"))))

(ert-deftest agent-workspace-coordinator-steps/the-third-failure-asks ()
  "Two failures return the issue, counted from its history alone; at the third
you're asked: it stays, and goes back only as you say."
  (agent-workspace-test-steps
    (let ((id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n"))
          (failed '(:result conflict :files ("lexer.el"))))
      (dotimes (_ 2)
        (setq agent-workspace-test-steps--results (list failed))
        (agent-workspace-test-steps--look project)
        (should (equal (agent-workspace-test-steps--now id) '("open" nil ("build" "flow:ship"))))
        (agent-workspace-test-steps--rebuilt id)
        ;; Emacs started again in between: nothing else counts them.
        (clrhash agent-workspace--steps))
      (setq agent-workspace-test-steps--results (list failed failed))
      (agent-workspace-test-steps--look project)
      (should (equal (agent-workspace-test-steps--now id) '("in_progress" "coordinator" ("flow:ship" "step:merge"))))
      (should (string-search "demo-1 (Lexer), at merge: it failed 3 times. task/demo-1-lexer conflicts with main"
                             (plist-get (agent-workspace-test-steps--question project) :text)))
      (should (equal (agent-workspace-test-steps--labels project) '("Try again" "Return it anyway" "Leave it to me")))
      ;; Waiting for you, it isn't done again by itself.
      (agent-workspace-test-steps--look project)
      (should (= (length agent-workspace-test-steps--merges) 3))
      ;; Tried again, it fails again: asked again.
      (should-not (agent-workspace-test-steps--answer project "Try again"))
      (should (agent-workspace-test-steps--wait (lambda () (agent-workspace-questions project))))
      (agent-workspace-test-steps--rest project)
      (should (= (length agent-workspace-test-steps--merges) 4))
      (should-not (agent-workspace-test-steps--answer project "Return it anyway"))
      (should (equal (agent-workspace-test-steps--now id) '("open" nil ("build" "flow:ship"))))
      (should-not (agent-workspace-questions project))
      (agent-workspace-test-steps--rest project))))

(ert-deftest agent-workspace-coordinator-steps/no-way-for-failed-asks ()
  "A merge whose flow has no failed: you're asked at the first, with no way
to return it.  Left to you, it's blocked, and starts again once it's open."
  (agent-workspace-test-steps
    (setq flows (list (list "ship" :name "ship" :file file
                            :jobs '(("merge" :name "merge" :kind merge :outcomes (("done" . end)))))))
    (let ((id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")))
      (setq agent-workspace-test-steps--results '((:result conflict :files ("lexer.el"))))
      (agent-workspace-test-steps--look project)
      (should (equal (agent-workspace-test-steps--labels project) '("Try again" "Leave it to me")))
      (should-not (agent-workspace-test-steps--answer project "Leave it to me"))
      (should (equal (agent-workspace-test-steps--now id) '("blocked" nil ("flow:ship" "step:merge"))))
      (should (string-prefix-p "Left to the user, at merge: task/demo-1-lexer conflicts" (agent-workspace-test-steps--get id 'notes)))
      (agent-workspace-test-steps--look project)
      (should (= (length agent-workspace-test-steps--merges) 1))
      (agent-workspace-test-steps--bd "sam" "update" id "--status" "open")
      (agent-workspace-test-steps--look project)
      (should (equal (car (agent-workspace-test-steps--now id)) "closed")))))

;; ====== WAITING FOR YOU ======

(ert-deftest agent-workspace-coordinator-steps/your-files-in-the-way ()
  "A merge that waits for your files asks, however often: no failure.  The
next issue's step goes on meanwhile."
  (agent-workspace-test-steps
    (let ((id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n"))
          (waiting '(:result waiting :why "your checkout has changes of yours in its way" :files ("lexer.el"))))
      (setq agent-workspace-test-steps--results (list waiting waiting waiting waiting))
      (dotimes (n 3)
        (if (zerop n) (agent-workspace-test-steps--look project)
          (should-not (agent-workspace-test-steps--answer project "Try again"))
          (should (agent-workspace-test-steps--wait (lambda () (agent-workspace-questions project))))
          (agent-workspace-test-steps--rest project))
        (should (equal (agent-workspace-test-steps--labels project) '("Try again" "Leave it to me")))
        (should (string-search "can't be merged into main yet: your checkout has changes of yours in its way (lexer.el). What now?"
                               (plist-get (agent-workspace-test-steps--question project) :text))))
      (setq agent-workspace-test-steps--results nil)
      (let ((other (agent-workspace-test-steps--approved "Parser" "parser.el" "one\n")))
        (agent-workspace-test-steps--look project)
        (should (equal (car (agent-workspace-test-steps--now other)) "closed")))
      (should (equal (car (agent-workspace-test-steps--now id)) "in_progress"))
      (should-not (agent-workspace-test-steps--answer project "Try again"))
      (should (agent-workspace-test-steps--wait (lambda () (equal (car (agent-workspace-test-steps--now id)) "closed"))))
      (agent-workspace-test-steps--rest project))))

(ert-deftest agent-workspace-coordinator-steps/your-go ()
  "A branch that needs your go: merged with it, at the commit you were asked
about alone; or sent back, saying so."
  (agent-workspace-test-steps
    (let ((id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n"))
          (needs '(:result needs-go :files (".agent-workflow/roles/a.yml"))))
      (setq agent-workspace-test-steps--results (list needs 'hold))
      (agent-workspace-test-steps--look project)
      (should (string-search "(.agent-workflow/roles/a.yml). Merge it?"
                             (plist-get (agent-workspace-test-steps--question project) :text)))
      (should (equal (agent-workspace-test-steps--labels project) '("Merge it" "Send it back" "Leave it to me")))
      (should-not (agent-workspace-test-steps--answer project "Merge it"))
      (should (agent-workspace-test-steps--wait (lambda () agent-workspace-test-steps--held)))
      (should (plist-get (cdar agent-workspace-test-steps--merges) :go))
      ;; A commit more: your go isn't for it.
      (funcall (car agent-workspace-test-steps--held) (append '(:branch "task/demo-1-lexer" :into "main") needs))
      (agent-workspace-test-steps--rest project)
      (agent-workspace-test--call "git" "checkout" "-q" "task/demo-1-lexer")
      (agent-workspace-test-steps--commit "lexer.el" "three\n")
      (agent-workspace-test--call "git" "checkout" "-q" "main")
      (setq agent-workspace-test-steps--results (list needs))
      (let ((question (agent-workspace-test-steps--question project)))
        (agent-workspace--question-close question))
      (agent-workspace-test-steps--look project)
      (should-not (plist-get (cdar agent-workspace-test-steps--merges) :go))
      (should-not (agent-workspace-test-steps--answer project "Send it back"))
      (should (equal (agent-workspace-test-steps--now id) '("open" nil ("build" "flow:ship"))))
      (should (string-search "the user didn't agree to it" (agent-workspace-test-steps--get id 'notes))))))

(ert-deftest agent-workspace-coordinator-steps/an-untrusted-suite ()
  "A project you don't trust: its suite doesn't run before your yes, which is
for the flow's file as it is; its project trusted, the question closes."
  (agent-workspace-test-steps
    (let ((agent-ui-trust-file (agent-workspace-test-tmp-file "steps-trust.eld"))
          (agent-workspace-test-steps--trusted nil)
          (id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")))
      (when (file-exists-p agent-ui-trust-file) (delete-file agent-ui-trust-file))
      (agent-workspace-test-steps--look project)
      (should-not agent-workspace-test-steps--merges)
      (should (string-search "you haven't let run yet, from .agent-workspace/flows/ship.yml:\n\nmake test\n\nRun it?"
                             (plist-get (agent-workspace-test-steps--question project) :text)))
      (should (equal (agent-workspace-test-steps--labels project) '("Run it" "Leave it to me")))
      ;; Changed since: not what you said yes to.
      (write-region "# Changed.\n" nil file t 'silent)
      (should (string-search "ship.yml changed since this was asked" (agent-workspace-test-steps--answer project "Run it")))
      (should-not agent-workspace-test-steps--merges)
      (agent-workspace--question-close (agent-workspace-test-steps--question project))
      (agent-workspace-test-steps--look project)
      (should-not agent-workspace-test-steps--merges)
      (should-not (agent-workspace-test-steps--answer project "Run it"))
      (should (agent-workspace-test-steps--wait (lambda () (equal (car (agent-workspace-test-steps--now id)) "closed"))))
      (agent-workspace-test-steps--rest project)
      ;; The same file runs unasked now; another content is asked again, until
      ;; its project is trusted.
      (write-region "# Again.\n" nil file t 'silent)
      (let ((other (agent-workspace-test-steps--approved "Parser" "parser.el" "one\n")))
        (agent-workspace-test-steps--look project)
        (agent-workspace-test-steps--question project)
        (setq agent-workspace-test-steps--trusted t)
        (agent-workspace-test-steps--look project)
        (should-not (agent-workspace-questions project))
        (should (equal (car (agent-workspace-test-steps--now other)) "closed"))))))

(ert-deftest agent-workspace-coordinator-steps/broken-asks ()
  "A merge that breaks, or an error of ours: you're asked, no failure.
The issue moved by you meanwhile: the question closes."
  (agent-workspace-test-steps
    (let ((id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")))
      (setq agent-workspace-test-steps--results '((:result broken :why "git: no space left.")))
      (agent-workspace-test-steps--look project)
      (should (equal (plist-get (agent-workspace-test-steps--question project) :text)
                     "demo-1 (Lexer), at merge: task/demo-1-lexer wasn't merged: git: no space left. What now?"))
      (agent-workspace-test-steps--bd "sam" "update" id "--status" "open" "--assignee" "" "--remove-label" "step:merge"
                                      "--add-label" "build")
      (agent-workspace-test-steps--look project)
      (should-not (agent-workspace-questions project))
      (agent-workspace-test-steps--bd "sam" "update" id "--remove-label" "build" "--add-label" "step:merge")
      (cl-letf (((symbol-function 'agent-workflow-merge-branch) (lambda (&rest _) (error "Lost"))))
        (agent-workspace-test-steps--look project))
      (should (equal (plist-get (agent-workspace-test-steps--question project) :text)
                     "demo-1 (Lexer), at merge: Lost. What now?")))))

(ert-deftest agent-workspace-coordinator-steps/bd-failing-at-the-move ()
  "Merged, and bd fails to move the issue: tried again, no second merge."
  (agent-workspace-test-steps
    (let ((id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n"))
          (ask (symbol-function 'agent-workspace--bd-ask))
          (failing 2))
      (cl-letf (((symbol-function 'agent-workspace--bd-ask)
                 (lambda (project actor args callback)
                   (if (and (equal (car args) "close") (>= (cl-decf failing) 0))
                       (progn (run-at-time 0 nil callback '(1 . "Error: disk I/O error")) #'ignore)
                     (funcall ask project actor args callback)))))
        (agent-workspace-test-steps--look project))
      (should (equal (car (agent-workspace-test-steps--now id)) "closed"))
      (should (= (length agent-workspace-test-steps--merges) 1)))))

;; ====== STARTED AGAIN ======

(ert-deftest agent-workspace-coordinator-steps/restarted-in-the-middle ()
  "Emacs stopped in the middle of a merge, before it and after it was made:
its step runs again as the crew starts, nothing merged twice."
  (agent-workspace-test-steps
    (let ((id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")))
      (dolist (made '(nil t))
        (setq agent-workspace-test-steps--results '(hold) agent-workspace-test-steps--held nil)
        (agent-workspace--steps-changed-h ken 'created)
        (should (agent-workspace-test-steps--wait (lambda () agent-workspace-test-steps--held)))
        (should (equal (agent-workspace-test-steps--now id) '("in_progress" "coordinator" ("flow:ship" "step:merge"))))
        ;; Made, and Emacs stopped before its issue was moved.
        (when made (agent-workspace-test--call "git" "merge" "-q" "--no-ff" "--no-edit" "task/demo-1-lexer"))
        (agent-workspace--steps-closing-h project)
        (should (equal (car agent-workspace-test-steps--stopped) '(merging "task/demo-1-lexer")))
        ;; What it says as it's stopped is of nothing any more.
        (funcall (car agent-workspace-test-steps--held) '(:branch "task/demo-1-lexer" :result stopped :why "stopped"))
        (should-not (agent-workspace--steps-get project :works)))
      (agent-workspace--steps-changed-h ken 'created)
      ;; No agent loops, and no app is open: .beads is watched all the same.
      (should (gethash project agent-workspace--beads-watches))
      (agent-workspace-test-steps--rest project)
      (should (equal (car (agent-workspace-test-steps--now id)) "closed"))
      (should (= (length (agent-workspace-test-steps--merged)) 1))
      (should-not (agent-workspace-questions project))
      (agent-workspace--beads-unwatch project))))

;; ====== A COMMAND ======

(defun agent-workspace-test-steps--runs (project file script &optional next)
  "The flow ship of PROJECT, in FILE, with a command: publish, after review.
SCRIPT: what scripts/publish.sh does.  NEXT: the jobs after it; none, it
ends the flow."
  (make-directory (expand-file-name "scripts" project) t)
  (write-region (concat "#!/bin/sh\n" script "\n") nil (expand-file-name "scripts/publish.sh" project) nil 'silent)
  (set-file-modes (expand-file-name "scripts/publish.sh" project) #o755)
  (list (list "ship" :name "ship" :file file
              :jobs `(,@(seq-take agent-workspace-test-steps--flow 2)
                      ("publish" :name "publish" :needs ("review") :kind run :command "scripts/publish.sh"
                       :outcomes (("done" . ,(if next 'continue 'end)) ("failed" rerun "build")))
                      ,@next))))

(defun agent-workspace-test-steps--publish (title)
  "An issue TITLE, reviewed, at the command."
  (agent-workspace-test-steps--bd "sam" "create" "--title" title "--labels" "flow:ship,step:publish"))

(defun agent-workspace-test-steps--lines (file)
  "The lines of FILE, nil if it isn't there."
  (when (file-exists-p file)
    (split-string (with-temp-buffer (insert-file-contents file) (buffer-string)) "\n" t)))

(defconst agent-workspace-test-steps--tells
  "echo \"$AGENT_WORKSPACE_ISSUE|$AGENT_WORKSPACE_BRANCH|$AGENT_WORKSPACE_PROJECT|$AGENT_WORKSPACE_STEP|$(pwd -P)\" >> ran"
  "A script that notes its environment and its folder in the file ran.")

(ert-deftest agent-workspace-coordinator-steps/a-command-done ()
  "A command: run once, in the main checkout, told of its issue in its
environment, its branch's name no part of a command; exit 0 closes it."
  (agent-workspace-test-steps
    (setq flows (agent-workspace-test-steps--runs project file agent-workspace-test-steps--tells))
    (agent-workspace-test-steps--publish "Lexer")
    (agent-workspace-test-steps--publish "Talk")
    (agent-workspace-test-steps--branch "task/demo-1-$(echo>pwned)" "lexer.el" "two\n")
    (agent-workspace-test-steps--look project)
    (agent-workspace-test-steps--look project)
    (let ((dir (directory-file-name project)))
      (should (equal (agent-workspace-test-steps--lines "ran")
                     (list (format "demo-1|task/demo-1-$(echo>pwned)|%s|publish|%s" dir dir)
                           (format "demo-2||%s|publish|%s" dir dir)))))
    (should-not (file-exists-p "pwned"))
    (should (equal (agent-workspace-test-steps--now "demo-1") '("closed" "coordinator" ("flow:ship" "step:publish"))))
    (should (equal (agent-workspace-test-steps--get "demo-1" 'close_reason) "Ran scripts/publish.sh: it passed"))
    (should (agent-workspace-test-steps--said "running scripts/publish.sh, for demo-1"))
    (should (agent-workspace-test-steps--said "demo-1, at publish: Ran scripts/publish.sh: it passed"))
    ;; Closed, its branch not merged: kept.
    (should (equal (agent-workspace-test-steps--branches) '("task/demo-1-$(echo>pwned)")))
    (should-not (agent-workspace-questions project))))

(ert-deftest agent-workspace-coordinator-steps/a-command-after-the-merge ()
  "A merge, then a command that ends the flow: told the branch still, which
goes as the issue is closed."
  (agent-workspace-test-steps
    (setq flows (list (list "ship" :name "ship" :file file
                            :jobs '(("merge" :name "merge" :kind merge :outcomes (("done" . continue)))
                                    ("load" :name "load" :needs ("merge") :kind run
                                     :command "git merge-base --is-ancestor $AGENT_WORKSPACE_BRANCH main"
                                     :outcomes (("done" . end)))))))
    (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")
    (agent-workspace-test-steps--look project)
    (should (equal (agent-workspace-test-steps--now "demo-1") '("closed" "coordinator" ("flow:ship" "step:load"))))
    (should (agent-workspace-test-steps--wait (lambda () (not (agent-workspace-test-steps--branches)))))))

(ert-deftest agent-workspace-coordinator-steps/a-command-its-branch-elsewhere ()
  "An issue with no branch in the project, but one in a repository that its
labels name: the command is told that one."
  (agent-workspace-test-steps
    (setq flows (agent-workspace-test-steps--runs project file agent-workspace-test-steps--tells))
    (let ((other (file-name-as-directory (make-temp-file (agent-workspace-test-tmp-file "steps-other-") t))))
      (let ((default-directory other))
        (agent-workspace-test--call "git" "init" "-q" "-b" "main")
        (agent-workspace-test-git-user)
        (agent-workspace-test-steps--commit "a.el" "one\n")
        (agent-workspace-test--call "git" "branch" "fix/demo-1-parser")
        (agent-workspace-test--call "git" "branch" "fix/demo-2-parser"))
      (cl-letf (((symbol-function 'agent-workspace-roles)
                 (lambda (&optional _) `(("builder" :labels ("build") :repositories ((:label "lib" :name "lib" :path ,other)))))))
        (agent-workspace-test-steps--bd "sam" "create" "--title" "Lexer" "--labels" "flow:ship,step:publish,lib")
        (agent-workspace-test-steps--publish "Talk")
        (agent-workspace-test-steps--look project))
      (should (equal (mapcar (lambda (line) (seq-take (split-string line "|") 2)) (agent-workspace-test-steps--lines "ran"))
                     '(("demo-1" "fix/demo-1-parser") ("demo-2" "")))))))

(ert-deftest agent-workspace-coordinator-steps/a-command-fails-thrice ()
  "Exit 1: back to build, why in the notes, its output in its log; the third
time, you're asked."
  (agent-workspace-test-steps
    (setq flows (agent-workspace-test-steps--runs project file "seq 1 50; echo 'no network' >&2; exit 1"))
    (agent-workspace-test-steps--publish "Lexer")
    (dolist (n '(1 2))
      (agent-workspace-test-steps--look project)
      (should (equal (agent-workspace-test-steps--now "demo-1") '("open" nil ("build" "flow:ship"))))
      (when (= n 1)
        (let ((notes (agent-workspace-test-steps--get "demo-1" 'notes))
              (log (expand-file-name ".agent-shell/agent-workspace/steps/demo-1.publish.log" project)))
          (should (string-prefix-p (format "scripts/publish.sh failed: exit status 1.\nLog: %s\nThe end of its output:\n\n22\n" log)
                                   notes))
          (should (string-suffix-p "50\nno network" notes))
          (should (= (length (agent-workspace-test-steps--lines log)) 51)))
        (should (agent-workspace-test-steps--said "demo-1 failed at publish: scripts/publish.sh: exit status 1")))
      (agent-workspace-test-steps--bd "ada" "update" "demo-1" "--claim")
      (agent-workspace-test-steps--bd "ada" "update" "demo-1" "--status" "open" "--assignee" "" "--remove-label" "build"
                                      "--add-label" "step:publish"))
    (agent-workspace-test-steps--look project)
    (should (equal (agent-workspace-test-steps--now "demo-1") '("in_progress" "coordinator" ("flow:ship" "step:publish"))))
    (should (string-search "demo-1 (Lexer), at publish: it failed 3 times. scripts/publish.sh failed: exit status 1."
                           (plist-get (agent-workspace-test-steps--question project) :text)))
    (should (equal (agent-workspace-test-steps--labels project) '("Try again" "Return it anyway" "Leave it to me")))))

(ert-deftest agent-workspace-coordinator-steps/a-command-broken-asks ()
  "Any other status, a signal (1 its number too), a script not there: you're
asked, however often, and no failure is counted."
  (agent-workspace-test-steps
    (agent-workspace-test-steps--publish "Lexer")
    (pcase-dolist (`(,script ,how) '(("echo 'no Emacs'; exit 3" "exit status 3") ("exit 2" "exit status 2")
                                     ("kill -HUP $$; sleep 5" "killed by signal 1") (nil "exit status 127")))
      (setq flows (agent-workspace-test-steps--runs project file (or script "")))
      (unless script (delete-file "scripts/publish.sh"))
      (if (agent-workspace-questions project)
          (progn (should-not (agent-workspace-test-steps--answer project "Try again"))
                 (should (agent-workspace-test-steps--wait (lambda () (agent-workspace-questions project))))
                 (agent-workspace-test-steps--rest project))
        (agent-workspace-test-steps--look project))
      (should (string-prefix-p (format "demo-1 (Lexer), at publish: scripts/publish.sh broke: %s.\nLog: " how)
                               (plist-get (agent-workspace-test-steps--question project) :text)))
      (should (equal (agent-workspace-test-steps--labels project) '("Try again" "Leave it to me"))))
    (should (equal (agent-workspace-test-steps--now "demo-1") '("in_progress" "coordinator" ("flow:ship" "step:publish"))))
    ;; The next failure is its first: it returns the issue.
    (setq flows (agent-workspace-test-steps--runs project file "exit 1"))
    (should-not (agent-workspace-test-steps--answer project "Try again"))
    (should (agent-workspace-test-steps--wait
             (lambda () (equal (agent-workspace-test-steps--now "demo-1") '("open" nil ("build" "flow:ship"))))))
    (agent-workspace-test-steps--rest project)))

(ert-deftest agent-workspace-coordinator-steps/a-command-with-no-log ()
  "Its log can't be written: what it did counts all the same."
  (agent-workspace-test-steps
    (setq flows (agent-workspace-test-steps--runs project file "exit 0"))
    (make-directory ".agent-shell/agent-workspace" t)
    (write-region "" nil ".agent-shell/agent-workspace/steps" nil 'silent)
    (agent-workspace-test-steps--publish "Lexer")
    (agent-workspace-test-steps--look project)
    (should (equal (car (agent-workspace-test-steps--now "demo-1")) "closed"))))

(ert-deftest agent-workspace-coordinator-steps/a-command-restarted-in-the-middle ()
  "Emacs stopped in the middle of a command: it's killed, what it started
too, and runs again as the crew starts."
  (agent-workspace-test-steps
    (setq flows (agent-workspace-test-steps--runs
                 project file "echo $$ >> ran; [ -e again ] && exit 0; sleep 600 & echo $! > child; wait"))
    (agent-workspace-test-steps--publish "Lexer")
    (agent-workspace--steps-changed-h ken 'created)
    (should (agent-workspace-test-steps--wait (lambda () (agent-workspace-test-steps--lines "child"))))
    (should (equal (agent-workspace-test-steps--now "demo-1") '("in_progress" "coordinator" ("flow:ship" "step:publish"))))
    (agent-workspace--steps-closing-h project)
    (dolist (pid (list (car (agent-workspace-test-steps--lines "ran")) (car (agent-workspace-test-steps--lines "child"))))
      (should (agent-workspace-test-steps--wait
               (lambda () (member (alist-get 'state (process-attributes (string-to-number pid))) '(nil "Z"))))))
    ;; What it says as it's killed is of nothing any more.
    (agent-workspace-test-sleep 0.2)
    (should-not (agent-workspace-questions project))
    (should (equal (car (agent-workspace-test-steps--now "demo-1")) "in_progress"))
    (write-region "" nil "again" nil 'silent)
    (agent-workspace--steps-changed-h ken 'created)
    (agent-workspace-test-steps--rest project)
    (should (= (length (agent-workspace-test-steps--lines "ran")) 2))
    (should (equal (car (agent-workspace-test-steps--now "demo-1")) "closed"))
    (agent-workspace--beads-unwatch project)))

(ert-deftest agent-workspace-coordinator-steps/a-merge-then-a-command ()
  "A merge and a command of two issues: one after the other."
  (agent-workspace-test-steps
    (setq flows (agent-workspace-test-steps--runs project file agent-workspace-test-steps--tells
                                                  '(("merge" :name "merge" :needs ("publish") :kind merge
                                                     :outcomes (("done" . end))))))
    (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")
    (agent-workspace-test-steps--publish "Parser")
    (setq agent-workspace-test-steps--results '(hold))
    (agent-workspace--steps-soon project)
    (should (agent-workspace-test-steps--wait (lambda () agent-workspace-test-steps--held)))
    (agent-workspace--steps-soon project)
    (agent-workspace-test-sleep 0.3)
    (should-not (file-exists-p "ran"))
    (should (equal (car (agent-workspace-test-steps--now "demo-2")) "open"))
    (funcall (car agent-workspace-test-steps--held) '(:branch "task/demo-1-lexer" :into "main" :result nothing))
    (agent-workspace-test-steps--rest project)
    (should (= (length (agent-workspace-test-steps--lines "ran")) 1))
    ;; And on from its command to its own merge.
    (should (equal (agent-workspace-test-steps--now "demo-2") '("closed" "coordinator" ("flow:ship" "step:merge"))))))

(ert-deftest agent-workspace-coordinator-steps/an-untrusted-command ()
  "A project you don't trust: its command doesn't run before your yes."
  (agent-workspace-test-steps
    (let ((agent-ui-trust-file (agent-workspace-test-tmp-file "steps-trust-run.eld"))
          (agent-workspace-test-steps--trusted nil))
      (when (file-exists-p agent-ui-trust-file) (delete-file agent-ui-trust-file))
      (setq flows (agent-workspace-test-steps--runs project file agent-workspace-test-steps--tells))
      (agent-workspace-test-steps--publish "Lexer")
      (agent-workspace-test-steps--look project)
      (should-not (file-exists-p "ran"))
      (should (string-search "it runs a command that you haven't let run yet, from .agent-workspace/flows/ship.yml:\n\n\
scripts/publish.sh\n\nRun it?" (plist-get (agent-workspace-test-steps--question project) :text)))
      (should-not (agent-workspace-test-steps--answer project "Run it"))
      (should (agent-workspace-test-steps--wait (lambda () (equal (car (agent-workspace-test-steps--now "demo-1")) "closed"))))
      (agent-workspace-test-steps--rest project)
      (should (= (length (agent-workspace-test-steps--lines "ran")) 1)))))

;; ====== TOO LONG, OR STOPPED ======

(defun agent-workspace-test-steps--gone (&rest files)
  "Wait until no process whose id is a line of FILES runs."
  (dolist (pid (seq-mapcat #'agent-workspace-test-steps--lines files))
    (should (agent-workspace-test-steps--wait
             (lambda () (member (alist-get 'state (process-attributes (string-to-number pid))) '(nil "Z")))))))

(defun agent-workspace-test-steps--asked (project)
  "Wait until PROJECT's crew asks something: the question's text."
  (should (agent-workspace-test-steps--wait (lambda () (agent-workspace-questions project))))
  (plist-get (agent-workspace-test-steps--question project) :text))

(ert-deftest agent-workspace-coordinator-steps/a-long-merge-asks ()
  "A merge longer than the limit asks, and goes on; you keep waiting: asked
again.  It ends by itself: the question closes, no failure, done as ever."
  (agent-workspace-test-steps
    (let ((agent-workspace-step-limit 0.003)
          (id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")))
      (setq agent-workspace-test-steps--results '(hold))
      (agent-workspace--steps-soon project)
      (dotimes (_ 2)
        (should (equal (agent-workspace-test-steps--asked project)
                       (format "demo-1 (Lexer), at merge: it has run for <1m, and the steps that need %s wait. Keep waiting, or stop it?"
                               (file-name-nondirectory (directory-file-name project)))))
        (should (equal (agent-workspace-test-steps--labels project) '("Keep waiting" "Stop it")))
        (should (agent-workspace-steps-going project))
        (should-not (agent-workspace-test-steps--answer project "Keep waiting"))
        (should-not (agent-workspace-questions project)))
      (agent-workspace-test-steps--asked project)
      (should-not agent-workspace-test-steps--stopped)
      ;; Its suite isn't ended by Agent workflow's own limit before.
      (should (>= (plist-get (cdar agent-workspace-test-steps--merges) :timeout) (* 30 24 60 60)))
      (funcall (car agent-workspace-test-steps--held) '(:branch "task/demo-1-lexer" :into "main" :result nothing))
      (agent-workspace-test-steps--rest project)
      (should (equal (car (agent-workspace-test-steps--now id)) "closed"))
      (agent-workspace-test-sleep 0.4)
      (should-not (agent-workspace-questions project)))))

(ert-deftest agent-workspace-coordinator-steps/no-limit ()
  "The limit nil, or not reached: nothing is asked."
  (agent-workspace-test-steps
    (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")
    (dolist (limit '(nil 60))
      (let ((agent-workspace-step-limit limit))
        (setq agent-workspace-test-steps--results '(hold) agent-workspace-test-steps--held nil)
        (agent-workspace--steps-soon project)
        (should (agent-workspace-test-steps--wait (lambda () agent-workspace-test-steps--held)))
        (agent-workspace-test-sleep 0.2)
        (should-not (agent-workspace-questions project))
        (should (eq (and (plist-get (car (agent-workspace--steps-get project :works)) :timer) t) (and limit t)))
        (agent-workspace--steps-closing-h project)))))

(ert-deftest agent-workspace-coordinator-steps/a-merge-stopped ()
  "A long merge stopped from its question: its issue waits with another, no
failure counted, and the next one's merge begins."
  (agent-workspace-test-steps
    (let ((agent-workspace-step-limit 0.003)
          (id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n"))
          (other (agent-workspace-test-steps--approved "Parser" "parser.el" "one\n")))
      (setq agent-workspace-test-steps--results '(hold))
      (agent-workspace--steps-soon project)
      (agent-workspace-test-steps--asked project)
      (should-not (agent-workspace-test-steps--answer project "Stop it"))
      (should (equal agent-workspace-test-steps--stopped '((merging "task/demo-1-lexer"))))
      (should-not (agent-workspace-questions project))
      (setq agent-workspace-step-limit nil)
      (funcall (car agent-workspace-test-steps--held)
               '(:branch "task/demo-1-lexer" :into "main" :result stopped :why "stopped"))
      (agent-workspace-test-steps--rest project)
      (should (equal (plist-get (agent-workspace-test-steps--question project) :text)
                     "demo-1 (Lexer), at merge: stopped after <1m, nothing was merged. What now?"))
      (should (equal (agent-workspace-test-steps--labels project) '("Try again" "Leave it to me")))
      (should (equal (agent-workspace-test-steps--now id) '("in_progress" "coordinator" ("flow:ship" "step:merge"))))
      (should (equal (car (agent-workspace-test-steps--now other)) "closed"))
      (should-not (seq-some (lambda (entry) (equal (plist-get entry :state) "failed")) agent-workspace-test-steps--logged))
      (should-not (agent-workspace-test-steps--answer project "Try again"))
      (should (agent-workspace-test-steps--wait (lambda () (equal (car (agent-workspace-test-steps--now id)) "closed"))))
      (agent-workspace-test-steps--rest project))))

(ert-deftest agent-workspace-coordinator-steps/too-late-to-stop ()
  "A merge that's moving the main branch isn't stopped: it's done."
  (agent-workspace-test-steps
    (let ((agent-workspace-step-limit 0.003)
          (id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")))
      (setq agent-workspace-test-steps--results '(hold))
      (cl-letf (((symbol-function 'agent-workflow-merge-stop) #'ignore))
        (agent-workspace--steps-soon project)
        (agent-workspace-test-steps--asked project)
        (should (string-search "too late" (agent-workspace-test-steps--answer project "Stop it")))
        (should (equal (agent-workspace-test-steps--labels project) '("Keep waiting" "Stop it"))))
      (funcall (car agent-workspace-test-steps--held) '(:branch "task/demo-1-lexer" :into "main" :result merged :commit "0123"))
      (agent-workspace-test-steps--rest project)
      (should (equal (car (agent-workspace-test-steps--now id)) "closed"))
      (should-not (agent-workspace-questions project)))))

(ert-deftest agent-workspace-coordinator-steps/a-command-stopped-from-the-flow ()
  "S on its issue in the flow's pane, confirmed: the command ends, with what
it started, its issue waits with a question, and the next one's begins."
  (agent-workspace-test-steps
    (setq flows (agent-workspace-test-steps--runs
                 project file "[ $AGENT_WORKSPACE_ISSUE = demo-2 ] && exit 0; echo $$ > pids; echo begun; sleep 600 & echo $! >> pids; wait"))
    (agent-workspace-test-steps--publish "Lexer")
    (agent-workspace-test-steps--publish "Parser")
    (cl-flet ((stop (id answer)
                (with-temp-buffer
                  (agent-workspace-flow-mode)
                  (setq agent-workspace--flow-pane-of project)
                  (let ((inhibit-read-only t))
                    (insert (propertize id 'agent-workspace-flow-spot (list 'issue id))))
                  (goto-char (point-min))
                  (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) answer)))
                    (agent-workspace-flow-stop)))))
      (should-error (stop "demo-1" t) :type 'user-error)
      (agent-workspace--steps-soon project)
      (should (agent-workspace-test-steps--wait (lambda () (= (length (agent-workspace-test-steps--lines "pids")) 2))))
      (should-error (stop "demo-2" t) :type 'user-error)
      (stop "demo-1" nil)
      (should (plist-get (car (agent-workspace--steps-get project :works)) :stop))
      (stop "demo-1" t))
    (agent-workspace-test-steps--gone "pids")
    (should (string-match-p "\\`demo-1 (Lexer), at publish: scripts/publish.sh was stopped after <1m\\.\nLog: .*\n.*\n\nbegun\n\nWhat now\\?\\'"
                            (agent-workspace-test-steps--asked project)))
    (agent-workspace-test-steps--rest project)
    (should (equal (agent-workspace-test-steps--labels project) '("Try again" "Leave it to me")))
    (should (equal (agent-workspace-test-steps--now "demo-1") '("in_progress" "coordinator" ("flow:ship" "step:publish"))))
    (should (equal (car (agent-workspace-test-steps--now "demo-2")) "closed"))
    (should-not (seq-some (lambda (entry) (equal (plist-get entry :state) "failed")) agent-workspace-test-steps--logged))))

(ert-deftest agent-workspace-coordinator-steps/its-stop-key ()
  "S in the flow's pane, the issue list and the reader, and in their ? menu."
  (dolist (map (list agent-workspace-flow-mode-map agent-workspace-issues-mode-map agent-workspace-reader-mode-map))
    (should (eq (lookup-key map "S") 'agent-workspace-flow-stop))
    (should (member '((("S" . agent-workspace-flow-stop)) "stop its merge or its command")
                    (cdr (assoc "Here" (agent-workspace--help-groups map)))))))

;; ====== SEVERAL AT ONCE ======

(defconst agent-workspace-test-steps--holds
  '(("lib" "lib") ("other" "other") ("both" "lib" "other") ("htob" "other" "lib") ("own" "project") ("any")
    ("changed" "changed") ("mine" "project" "changed"))
  "The steps of `agent-workspace-test-steps-several', each with what it holds.")

(defmacro agent-workspace-test-steps-several (&rest body)
  "BODY as in `agent-workspace-test-steps', its flow's steps several commands.
Each holds what `agent-workspace-test-steps--holds' says, of the
repositories lib and other, in `repositories', a folder; the step merge
merges.  A command notes its issue in ran, +ID, then waits for the file
go-ID, and notes -ID."
  (declare (indent 0))
  `(agent-workspace-test-steps
     (let ((repositories (file-name-as-directory (make-temp-file (agent-workspace-test-tmp-file "steps-several-") t))))
       (dolist (name '("lib" "other")) (make-directory (expand-file-name name repositories)))
       (agent-workspace-test-steps--runs
        project file "echo +$AGENT_WORKSPACE_ISSUE >> ran; echo $$ >> pids
until [ -e go-$AGENT_WORKSPACE_ISSUE ]; do sleep 0.05; done; echo -$AGENT_WORKSPACE_ISSUE >> ran")
       (setq flows (list (list "ship" :name "ship" :file file
                               :jobs (append (seq-take agent-workspace-test-steps--flow 2)
                                             '(("merge" :name "merge" :needs ("review") :kind merge :outcomes (("done" . end))))
                                             (mapcar (pcase-lambda (`(,job . ,holds))
                                                       `(,job :name ,job :needs ("review") :kind run :command "scripts/publish.sh"
                                                              ,@(and holds (list :holds holds)) :outcomes (("done" . end))))
                                                     agent-workspace-test-steps--holds)))))
       (cl-letf (((symbol-function 'agent-workspace-roles)
                  (lambda (&optional _)
                    `(("keeper" :labels ("keep")
                       :repositories ,(mapcar (lambda (name)
                                                (list :label name :name name :path (expand-file-name name repositories)))
                                              '("lib" "other")))
                      ,@agent-workspace-test-flows--roles))))
         ,@body))))

(defun agent-workspace-test-steps--at-each (&rest steps)
  "An issue at each of STEPS, in their order: demo-1, demo-2..."
  (dolist (step steps)
    (agent-workspace-test-steps--bd "sam" "create" "--title" (capitalize step) "--labels" (concat "flow:ship,step:" step))))

(defun agent-workspace-test-steps--ran (&rest lines)
  "Wait until the commands noted LINES in ran, those together in any order.
A list among LINES: together.  Then nothing more for a while."
  (let ((count (length (flatten-tree lines))))
    (should (agent-workspace-test-steps--wait (lambda () (>= (length (agent-workspace-test-steps--lines "ran")) count))))
    (agent-workspace-test-sleep 0.3)
    (let ((ran (agent-workspace-test-steps--lines "ran")))
      (should (= (length ran) count))
      (dolist (line lines)
        (let ((some (ensure-list line)))
          (should (equal (sort (take (length some) ran) #'string<) (sort (copy-sequence some) #'string<)))
          (setq ran (nthcdr (length some) ran)))))))

(defun agent-workspace-test-steps--go (&rest ids)
  "The commands of the issues IDS end."
  (dolist (id ids) (write-region "" nil (concat "go-" id) nil 'silent)))

(defun agent-workspace-test-steps--going (project)
  "The ids of the issues whose steps go in PROJECT, sorted."
  (sort (mapcar (lambda (step) (plist-get step :id)) (agent-workspace-steps-going project)) #'string<))

(ert-deftest agent-workspace-coordinator-steps/different-repositories-together ()
  "Two commands that hold different repositories run at once, each shown: on
the minimap, in the issue list and in the room."
  (agent-workspace-test-steps-several
    (agent-workspace-test-steps--at-each "lib" "other")
    (agent-workspace--steps-soon project)
    (agent-workspace-test-steps--ran '("+demo-1" "+demo-2"))
    (should (equal (agent-workspace-test-steps--going project) '("demo-1" "demo-2")))
    (let ((lane (car (last (agent-workspace-minimap-text project 80))))
          (list (agent-workspace-test-steps--list project)))
      (should (string-match-p "> │ ▶  demo-1 at lib, demo-2 at other\\'" lane))
      (should (string-match-p "\\`.* lib of demo-1.*\n.* other of demo-2" (get-text-property 0 'help-echo lane)))
      (should (member "  > automatic 2" list))
      (should (= (seq-count (lambda (line) (string-prefix-p "  ▌☻ " line)) list) 2)))
    (should (agent-workspace-test-steps--said "running scripts/publish.sh, for demo-1"))
    (should (agent-workspace-test-steps--said "running scripts/publish.sh, for demo-2"))
    ;; The one begun last ends first: the other goes on.
    (agent-workspace-test-steps--go "demo-2")
    (should (agent-workspace-test-steps--wait (lambda () (equal (agent-workspace-test-steps--going project) '("demo-1")))))
    (should (equal (car (agent-workspace-test-steps--now "demo-2")) "closed"))
    (agent-workspace-test-steps--go "demo-1")
    (agent-workspace-test-steps--rest project)
    (should (equal (car (agent-workspace-test-steps--now "demo-1")) "closed"))
    (should-not (agent-workspace-steps-going project))))

(ert-deftest agent-workspace-coordinator-steps/one-repository-in-order ()
  "Commands that hold the same repository: one after the other, in bd ready's
order, each claimed only as it starts."
  (agent-workspace-test-steps-several
    (agent-workspace-test-steps--at-each "lib" "lib")
    (agent-workspace-test-steps--bd "sam" "create" "--title" "Urgent" "--labels" "flow:ship,step:lib" "--priority" "0")
    (let ((order (mapcar (lambda (issue) (alist-get 'id issue)) (agent-workspace-test-steps--json "ready")))
          (ran nil))
      (should (equal (car order) "demo-3"))
      (agent-workspace--steps-soon project)
      (dolist (id order)
        (apply #'agent-workspace-test-steps--ran (setq ran (append ran (list (concat "+" id)))))
        (should (equal (car (agent-workspace-test-steps--now id)) "in_progress"))
        (dolist (later (cdr (member id order)))
          (should (equal (car (agent-workspace-test-steps--now later)) "open")))
        (agent-workspace-test-steps--go id)
        (setq ran (append ran (list (concat "-" id)))))
      (agent-workspace-test-steps--rest project)
      (should (equal (agent-workspace-test-steps--lines "ran") ran)))))

(ert-deftest agent-workspace-coordinator-steps/a-merge-beside-a-command ()
  "A merge holds the project's own repository: a command on another runs
beside it, one that holds project waits."
  (agent-workspace-test-steps-several
    (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")
    (agent-workspace-test-steps--at-each "own" "lib")
    (let ((agent-workspace-steps-at-once 3))
      (setq agent-workspace-test-steps--results '(hold))
      (agent-workspace--steps-soon project)
      (agent-workspace-test-steps--ran "+demo-3")
      (should (agent-workspace-test-steps--wait (lambda () agent-workspace-test-steps--held)))
      (should (equal (agent-workspace-test-steps--going project) '("demo-1" "demo-3")))
      (funcall (car agent-workspace-test-steps--held) '(:branch "task/demo-1-lexer" :into "main" :result nothing))
      (agent-workspace-test-steps--ran "+demo-3" "+demo-2")
      (agent-workspace-test-steps--go "demo-2" "demo-3")
      (agent-workspace-test-steps--rest project))))

(ert-deftest agent-workspace-coordinator-steps/one-that-hangs-or-asks ()
  "A command that hangs, you asked whether to stop it, holds back no other
repository's; one that broke and asks you, not even its own's."
  (agent-workspace-test-steps-several
    (let ((agent-workspace-step-limit 0.003))
      (agent-workspace-test-steps--at-each "lib" "other" "other")
      (agent-workspace-test-steps--go "demo-2" "demo-3")
      (agent-workspace--steps-soon project)
      (should (agent-workspace-test-steps--wait
               (lambda () (and (equal (agent-workspace-test-steps--going project) '("demo-1"))
                               (seq-every-p (lambda (id) (equal (car (agent-workspace-test-steps--now id)) "closed"))
                                            '("demo-2" "demo-3"))))))
      (should (string-search "demo-1 (Lib), at lib: it has run for <1m, and the steps that need lib wait."
                             (agent-workspace-test-steps--asked project))))
    (agent-workspace-test-steps--go "demo-1")
    (agent-workspace-test-steps--rest project)
    (should-not (agent-workspace-questions project))
    (agent-workspace-test-steps--runs project file "[ $AGENT_WORKSPACE_ISSUE = demo-4 ] && exit 3; exit 0")
    (agent-workspace-test-steps--at-each "lib" "lib")
    (agent-workspace-test-steps--look project)
    (should (equal (plist-get (agent-workspace-test-steps--question project) :issue) "demo-4"))
    (should (equal (car (agent-workspace-test-steps--now "demo-5")) "closed"))))

(ert-deftest agent-workspace-coordinator-steps/no-holds-runs-alone ()
  "A command that doesn't say what it holds: nothing beside it, and those
after it wait for it even as it waits."
  (agent-workspace-test-steps-several
    (let ((agent-workspace-steps-at-once 5))
      (agent-workspace-test-steps--at-each "lib" "any" "other")
      (agent-workspace--steps-soon project)
      (agent-workspace-test-steps--ran "+demo-1")
      (agent-workspace-test-steps--go "demo-1")
      (agent-workspace-test-steps--ran "+demo-1" "-demo-1" "+demo-2")
      (agent-workspace-test-steps--go "demo-2")
      (agent-workspace-test-steps--ran "+demo-1" "-demo-1" "+demo-2" "-demo-2" "+demo-3")
      (agent-workspace-test-steps--go "demo-3")
      (agent-workspace-test-steps--rest project))))

(ert-deftest agent-workspace-coordinator-steps/two-repositories-each ()
  "Two that hold the same two repositories, named in another order: both
finish, one after the other."
  (agent-workspace-test-steps-several
    (agent-workspace-test-steps--at-each "both" "htob")
    (agent-workspace-test-steps--go "demo-1" "demo-2")
    (agent-workspace-test-steps--look project)
    (should (equal (agent-workspace-test-steps--lines "ran") '("+demo-1" "-demo-1" "+demo-2" "-demo-2")))
    (should (equal (mapcar (lambda (id) (car (agent-workspace-test-steps--now id))) '("demo-1" "demo-2"))
                   '("closed" "closed")))))

(ert-deftest agent-workspace-coordinator-steps/not-overtaken ()
  "One that waits for two repositories: a later one that needs the free one
waits for it, and one that needs neither doesn't."
  (agent-workspace-test-steps-several
    (let ((agent-workspace-steps-at-once 5))
      (agent-workspace-test-steps--at-each "lib" "both" "other" "own")
      (agent-workspace--steps-soon project)
      (agent-workspace-test-steps--ran '("+demo-1" "+demo-4"))
      (agent-workspace-test-steps--go "demo-1")
      (agent-workspace-test-steps--ran '("+demo-1" "+demo-4") "-demo-1" "+demo-2")
      (agent-workspace-test-steps--go "demo-2")
      (agent-workspace-test-steps--ran '("+demo-1" "+demo-4") "-demo-1" "+demo-2" "-demo-2" "+demo-3")
      (agent-workspace-test-steps--go "demo-3" "demo-4")
      (agent-workspace-test-steps--rest project))))

(ert-deftest agent-workspace-coordinator-steps/as-many-at-once ()
  "Two at once by default, whatever they hold; as many as you set, 1 at least."
  (agent-workspace-test-steps-several
    (agent-workspace-test-steps--at-each "lib" "other" "own")
    (should (= (default-value 'agent-workspace-steps-at-once) 2))
    (agent-workspace--steps-soon project)
    (agent-workspace-test-steps--ran '("+demo-1" "+demo-2"))
    (let ((agent-workspace-steps-at-once 3))
      (agent-workspace--steps-soon project)
      (agent-workspace-test-steps--ran '("+demo-1" "+demo-2") "+demo-3")
      (agent-workspace-test-steps--go "demo-1" "demo-2" "demo-3")
      (agent-workspace-test-steps--rest project))
    (delete-file "ran")
    (let ((agent-workspace-steps-at-once 0))
      (agent-workspace-test-steps--at-each "lib" "other")
      (agent-workspace--steps-soon project)
      (agent-workspace-test-steps--ran "+demo-4")
      (agent-workspace-test-steps--go "demo-4" "demo-5")
      (agent-workspace-test-steps--rest project)
      (should (equal (agent-workspace-test-steps--lines "ran") '("+demo-4" "-demo-4" "+demo-5" "-demo-5"))))))

(defun agent-workspace-test-steps--crew-files (project mine ours)
  "PROJECT's crew.json's coordinator now MINE, its committed one's OURS.
JSON text each, nil: no such file.  Both read again, as gR does."
  (pcase-dolist (`(,file . ,settings) `((,agent-workspace-crew-file . ,mine)
                                        (,agent-workspace-project-crew-file . ,ours)))
    (let ((file (expand-file-name file project)))
      (if (not settings) (delete-file file)
        (make-directory (file-name-directory file) t)
        (write-region (format "{\"agents\": [], \"settings\": {\"coordinator\": %s}}" settings) nil file nil 'silent))))
  (agent-workspace--crew-settings-load project (car (agent-workspace-crew-read project)))
  (agent-workspace--steps-limit-check project))

(ert-deftest agent-workspace-coordinator-steps/the-project-s-limit ()
  "Your crew.json's steps_at_once over the committed one's, over the Emacs
setting, a project its own.  A mistake is said with its file, the next
one's instead."
  (agent-workspace-test-steps
    (let ((other (file-name-as-directory (make-temp-file (agent-workspace-test-tmp-file "steps-limit-") t)))
          (agent-workspace-steps-at-once 3)
          (said nil))
      (cl-letf (((symbol-function 'display-warning) (lambda (_ message &rest _) (push message said))))
        (should (equal (agent-workspace--steps-limit project) '(3)))
        (agent-workspace-test-steps--crew-files other nil "{\"steps_at_once\": 7}")
        (pcase-dolist (`(,mine ,ours ,limit . ,problems)
                       '((nil "{\"steps_at_once\": 4}" (4 . ".agent-workspace/crew.json"))
                         ("{\"steps_at_once\": 1}" "{\"steps_at_once\": 4}" (1 . "crew.json"))
                         ("{}" "{}" (3))
                         ("{\"steps_at_once\": 0}" "{\"steps_at_once\": 4}" (4 . ".agent-workspace/crew.json")
                          "crew.json: its settings' coordinator: steps_at_once 0 isn't a whole number above 0: ignored")
                         ("{\"steps_at_once\": null}" "{\"steps_at_once\": \"4\", \"steps\": 5}" (3)
                          "crew.json: its settings' coordinator: steps_at_once null isn't a whole number above 0: ignored"
                          ".agent-workspace/crew.json: its settings' coordinator: steps_at_once \"4\" isn't a whole number above 0: ignored"
                          ".agent-workspace/crew.json: its settings' coordinator: unknown key \"steps\": ignored")))
          (setq said nil)
          (agent-workspace-test-steps--crew-files project mine ours)
          (should (equal (agent-workspace--steps-limit project) limit))
          (should (equal (reverse said) problems))
          (should (equal (agent-workspace--steps-limit other) '(7 . ".agent-workspace/crew.json"))))))))

(ert-deftest agent-workspace-coordinator-steps/the-project-s-limit-changed ()
  "As many run at once as crew.json says, one more waits; a higher limit
read again starts it, a lower one stops none."
  (agent-workspace-test-steps-several
    (agent-workspace-test-steps--crew-files project nil "{\"steps_at_once\": 1}")
    (agent-workspace-test-steps--at-each "lib" "other" "own")
    (agent-workspace--steps-soon project)
    (agent-workspace-test-steps--ran "+demo-1")
    (agent-workspace-test-steps--crew-files project nil "{\"steps_at_once\": 2}")
    (agent-workspace-test-steps--ran "+demo-1" "+demo-2")
    ;; Yours, wrong, hides nothing: the committed one's, raised, starts one.
    (cl-letf (((symbol-function 'display-warning) #'ignore))
      (agent-workspace-test-steps--crew-files project "{\"steps_at_once\": \"x\"}" "{\"steps_at_once\": 2}")
      (agent-workspace-test-steps--crew-files project "{\"steps_at_once\": \"x\"}" "{\"steps_at_once\": 3}"))
    (agent-workspace-test-steps--ran "+demo-1" "+demo-2" "+demo-3")
    (agent-workspace-test-steps--crew-files project "{\"steps_at_once\": 1}" nil)
    (agent-workspace-test-steps--ran "+demo-1" "+demo-2" "+demo-3")
    (should (equal (agent-workspace-test-steps--going project) '("demo-1" "demo-2" "demo-3")))
    (agent-workspace-test-steps--go "demo-1" "demo-2" "demo-3")
    (agent-workspace-test-steps--rest project)))

(ert-deftest agent-workspace-coordinator-steps/one-of-several-stopped ()
  "S stops the command of its issue alone.  The crew closed, those that go
are all stopped, and each runs again as it starts."
  (agent-workspace-test-steps-several
    (agent-workspace-test-steps--at-each "lib" "other" "own")
    (agent-workspace--steps-soon project)
    (agent-workspace-test-steps--ran '("+demo-1" "+demo-2"))
    (cl-letf (((symbol-function 'agent-workspace--flow-move-here) (lambda () (cons project "demo-2")))
              ((symbol-function 'y-or-n-p) #'always))
      (agent-workspace-flow-stop))
    ;; Stopped, it leaves its place to the next.
    (agent-workspace-test-steps--ran '("+demo-1" "+demo-2") "+demo-3")
    (should (equal (agent-workspace-test-steps--going project) '("demo-1" "demo-3")))
    (should (equal (plist-get (agent-workspace-test-steps--question project) :issue) "demo-2"))
    (agent-workspace--steps-closing-h project)
    (agent-workspace-test-steps--gone "pids")
    (should-not (agent-workspace-steps-going project))
    (should (equal (mapcar (lambda (id) (car (agent-workspace-test-steps--now id))) '("demo-1" "demo-2" "demo-3"))
                   '("in_progress" "in_progress" "in_progress")))
    (delete-file "ran")
    (agent-workspace-test-steps--go "demo-1" "demo-2" "demo-3")
    (agent-workspace--steps-changed-h ken 'created)
    (agent-workspace-test-steps--rest project)
    (should (equal (sort (agent-workspace-test-steps--lines "ran") #'string<)
                   '("+demo-1" "+demo-2" "+demo-3" "-demo-1" "-demo-2" "-demo-3")))
    (dolist (id '("demo-1" "demo-2" "demo-3"))
      (should (equal (car (agent-workspace-test-steps--now id)) "closed")))
    (agent-workspace--beads-unwatch project)))

(ert-deftest agent-workspace-coordinator-steps/what-each-holds ()
  "A merge: the project's own too; a command with no holds, or of a name no
role has: everything.  A repository by two names is one."
  (agent-workspace-test-steps-several
    (let* ((lib (file-name-as-directory (file-truename (expand-file-name "lib" repositories))))
           (roles (agent-workspace-roles))
           (holds (lambda (&rest spec) (car (agent-workspace--steps-takes project spec)))))
      (make-symbolic-link lib (expand-file-name "alias" repositories))
      (cl-letf (((symbol-function 'agent-workspace-roles)
                 (lambda (&optional _)
                   (cons `("linker" :repositories ((:label "a" :name "alias" :path ,(expand-file-name "alias" repositories))
                                                   (:label "p" :name "self" :path ".")))
                         roles))))
        (should (equal (funcall holds :kind 'merge) (list project)))
        (should (equal (funcall holds :kind 'merge :holds '("lib" "project")) (list project lib)))
        (should (equal (funcall holds :kind 'run :holds '("alias" "lib")) (list lib)))
        (should (equal (funcall holds :kind 'run :holds '("self")) (list project)))
        ;; In several repositories: where there's something to merge; not known,
        ;; each it may merge in, by the issue's labels.
        (let ((spec '(:kind merge :repositories (("lib" . "make") ("other"))))
              (issue '(:id "demo-1" :labels ("lib"))))
          (should (equal (agent-workspace--steps-takes project spec issue) (list (list project lib))))
          (should (equal (agent-workspace--steps-takes
                          project spec issue (list :places (list (list :dir lib :ahead t) (list :dir project))))
                         (list (list lib))))
          (should (equal (agent-workspace--steps-takes
                          project (append spec '(:holds ("project"))) issue (list :places (list (list :dir lib :ahead t))))
                         (list (list lib project))))
          (should (equal (agent-workspace--steps-takes project spec issue '(:places nil :left nil)) '(nil)))
          ;; Nothing to merge: not its holds: either.
          (should (equal (agent-workspace--steps-takes
                          project (append spec '(:holds ("other"))) issue (list :places (list (list :dir lib))))
                         '(nil)))
          (should (equal (agent-workspace--steps-takes project spec issue 'unknown) '(t))))
        ;; What the issue changed: as found, else as its labels say.
        (let ((issue '(:id "demo-1" :labels ("lib"))))
          (pcase-dolist (`(,names ,found ,takes)
                         `((("changed") (:changed (,lib)) ((,lib)))
                           (("project" "changed") (:changed nil) ((,project)))
                           (("changed") (:changed nil) (nil))
                           (("changed") nil ((,lib)))
                           (("changed") unknown (t))))
            (should (equal (agent-workspace--steps-takes project (list :kind 'run :holds names) issue found) takes))))
        (should (eq (funcall holds :kind 'run) t))
        (should (eq (funcall holds :kind 'run :holds '("lib" "gone")) t))))))

;; ====== WHAT AN ISSUE CHANGED, AND WHAT THE TESTS READ ======

(defun agent-workspace-test-steps--changed (repositories &rest changes)
  "The issues of CHANGES, (ID NAME...) each, have a branch in each NAME.
A repository of the folder REPOSITORIES, made one if it isn't yet."
  (pcase-dolist (`(,id . ,names) changes)
    (dolist (name names)
      (let ((default-directory (file-name-as-directory (expand-file-name name repositories))))
        (unless (file-exists-p ".git")
          (agent-workspace-test--call "git" "init" "-q" "-b" "main")
          (agent-workspace-test-git-user)
          (agent-workspace-test-steps--commit "a.el" "one\n"))
        (agent-workspace-test--call "git" "branch" (concat "task/" id "-changed"))))))

(defun agent-workspace-test-steps--waits (project)
  "The issues that wait for a step in PROJECT, and what for: (ID AFTER) each."
  (cl-letf (((symbol-function 'agent-workspace-issues-data)
             (lambda (_) (list :doing (mapcar #'agent-workspace--issue (agent-workspace-test-steps--json "list"))
                               :ready (mapcar #'agent-workspace--issue (agent-workspace-test-steps--json "ready"))))))
    (mapcar (lambda (wait) (list (plist-get (plist-get wait :issue) :id) (plist-get wait :after)))
            (agent-workspace-steps-waiting project))))

(ert-deftest agent-workspace-coordinator-steps/what-the-issue-changed ()
  "Commands that hold changed: together when their issues changed different
repositories, one after the other in the same one, which it's said to wait
for.  One whose issue changed none runs beside them."
  (agent-workspace-test-steps-several
    (let ((agent-workspace-steps-at-once 5))
      (agent-workspace-test-steps--at-each "changed" "changed" "changed" "changed" "mine")
      (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "other") '("demo-3" "lib"))
      (agent-workspace--steps-soon project)
      (agent-workspace-test-steps--ran '("+demo-1" "+demo-2" "+demo-4" "+demo-5"))
      (should (equal (agent-workspace-test-steps--waits project) '(("demo-3" ("demo-1")))))
      (should-not (plist-get (agent-workspace--steps-work project "demo-4") :holds))
      (should (equal (plist-get (agent-workspace--steps-work project "demo-5") :holds) (list project)))
      (agent-workspace-test-steps--go "demo-1")
      (agent-workspace-test-steps--ran '("+demo-1" "+demo-2" "+demo-4" "+demo-5") "-demo-1" "+demo-3")
      (agent-workspace-test-steps--go "demo-2" "demo-3" "demo-4" "demo-5")
      (agent-workspace-test-steps--rest project))))

(ert-deftest agent-workspace-coordinator-steps/what-the-tests-read ()
  "Two steps whose tests read one repository run together; one that changes it
waits for both, and isn't overtaken by a third that reads it."
  (agent-workspace-test-steps-several
    (let ((agent-workspace-steps-at-once 5))
      (agent-workspace-test-steps--crew-files project nil "{\"reads\": {\"other\": [\"lib\"], \"project\": [\"lib\", \"project\"]}}")
      (agent-workspace-test-steps--at-each "changed")
      (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")
      (agent-workspace-test-steps--at-each "changed" "changed" "lib" "own")
      (agent-workspace-test-steps--changed repositories '("demo-1" "other") '("demo-3" "lib") '("demo-4" "other"))
      (setq agent-workspace-test-steps--results '(hold))
      (agent-workspace--steps-soon project)
      (agent-workspace-test-steps--ran "+demo-1")
      (should (agent-workspace-test-steps--wait (lambda () agent-workspace-test-steps--held)))
      (should (equal (agent-workspace-test-steps--going project) '("demo-1" "demo-2")))
      (should (equal (agent-workspace-test-steps--waits project)
                     '(("demo-3" ("demo-1" "demo-2")) ("demo-4" ("demo-1")) ("demo-5" ("demo-1" "demo-2")) ("demo-6" ("demo-2")))))
      (funcall (car agent-workspace-test-steps--held) '(:branch "task/demo-2-lexer" :into "main" :result nothing))
      ;; demo-6 names the project outright: it reads nothing, so waits for no more.
      (agent-workspace-test-steps--ran "+demo-1" "+demo-6")
      (agent-workspace-test-steps--go "demo-1")
      (agent-workspace-test-steps--ran "+demo-1" "+demo-6" "-demo-1" "+demo-3")
      (should (equal (agent-workspace-test-steps--waits project) '(("demo-4" ("demo-3")) ("demo-5" ("demo-3")))))
      (agent-workspace-test-steps--go "demo-3" "demo-4" "demo-5" "demo-6")
      (agent-workspace-test-steps--rest project)
      (should (equal (seq-filter (lambda (line) (string-match-p "[345]" line)) (agent-workspace-test-steps--lines "ran"))
                     '("+demo-3" "-demo-3" "+demo-4" "-demo-4" "+demo-5" "-demo-5"))))))

(ert-deftest agent-workspace-coordinator-steps/nothing-to-merge-holds-none ()
  "A merge with nothing to merge passes beside a step that holds what its
holds: names; one with something to merge waits for it."
  (agent-workspace-test-steps-several
    (let ((agent-workspace-steps-at-once 5))
      ;; A copy: the merge's job is the one every test here has.
      (setq flows (copy-tree flows))
      (nconc (cdr (assoc "merge" (plist-get (cdar flows) :jobs))) (list :holds '("lib")))
      (agent-workspace-test-steps--at-each "lib" "merge" "own")
      (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")
      (agent-workspace--steps-soon project)
      (agent-workspace-test-steps--ran '("+demo-1" "+demo-3"))
      (should (agent-workspace-test-steps--closed-p "demo-2"))
      (should (equal (agent-workspace-test-steps--waits project) '(("demo-4" ("demo-1" "demo-3")))))
      (agent-workspace-test-steps--go "demo-1" "demo-3")
      (agent-workspace-test-steps--rest project)
      (should (equal (agent-workspace-test-steps--merged) '("Merge branch 'task/demo-4-lexer'"))))))

(ert-deftest agent-workspace-coordinator-steps/not-known-runs-alone ()
  "A repository git can't read, or a mistake in what the tests read: the step
runs alone, nothing beside it."
  (agent-workspace-test-steps-several
    (let ((agent-workspace-steps-at-once 5))
      (agent-workspace-test-steps--at-each "changed" "own" "changed" "own")
      (agent-workspace-test-steps--changed repositories '("demo-3" "other"))
      ;; There, but no repository git can read.
      (make-directory (expand-file-name "lib/.git" repositories))
      (agent-workspace--steps-soon project)
      (agent-workspace-test-steps--ran "+demo-1")
      (should (eq (plist-get (agent-workspace--steps-work project "demo-1") :holds) t))
      (delete-directory (expand-file-name "lib/.git" repositories))
      (cl-letf (((symbol-function 'display-warning) #'ignore))
        (agent-workspace-test-steps--crew-files project nil "{\"reads\": {\"gone\": [\"lib\"]}}"))
      (agent-workspace-test-steps--go "demo-1")
      (agent-workspace-test-steps--ran "+demo-1" "-demo-1" "+demo-2")
      (agent-workspace-test-steps--go "demo-2")
      (agent-workspace-test-steps--ran "+demo-1" "-demo-1" "+demo-2" "-demo-2" "+demo-3")
      (should (eq (plist-get (agent-workspace--steps-work project "demo-3") :holds) t))
      (agent-workspace-test-steps--go "demo-3" "demo-4")
      (agent-workspace-test-steps--rest project))))

(ert-deftest agent-workspace-coordinator-steps/a-branch-made-meanwhile ()
  "A branch made after the look, before the issue is claimed: the step waits
its turn, as the coordinator's own, with what it holds now."
  (agent-workspace-test-steps-several
    (agent-workspace-test-steps--at-each "lib" "changed")
    (let ((claim (symbol-function 'agent-workspace-coordinator-claim)))
      (cl-letf (((symbol-function 'agent-workspace-coordinator-claim)
                 (lambda (project id &rest args)
                   (when (equal id "demo-2") (agent-workspace-test-steps--changed repositories '("demo-2" "lib")))
                   (apply claim project id args))))
        (agent-workspace--steps-soon project)
        (should (agent-workspace-test-steps--wait
                 (lambda () (and (equal (car (agent-workspace-test-steps--now "demo-2")) "in_progress")
                                 (equal (agent-workspace-test-steps--going project) '("demo-1"))
                                 (not (agent-workspace--steps-work project "demo-2"))))))
        (agent-workspace-test-steps--ran "+demo-1")
        (should (equal (agent-workspace-test-steps--waits project) '(("demo-2" ("demo-1")))))
        (agent-workspace-test-steps--go "demo-1" "demo-2")
        (agent-workspace-test-steps--rest project)
        (should (equal (agent-workspace-test-steps--lines "ran") '("+demo-1" "-demo-1" "+demo-2" "-demo-2")))))))

(ert-deftest agent-workspace-coordinator-steps/which-file-s-reads ()
  "Your crew.json's reads instead of the committed one's, whole.  A mistake is
said with its file: in the one that counts, what's read isn't known."
  (agent-workspace-test-steps-several
    (let* ((said nil)
           (dir (lambda (name) (file-name-as-directory (file-truename (expand-file-name name repositories)))))
           (lib (funcall dir "lib"))
           (other (funcall dir "other"))
           (then ": until it's mended, a step that changes a repository runs alone"))
      (cl-letf (((symbol-function 'display-warning) (lambda (_ message &rest _) (push message said))))
        (pcase-dolist (`(,mine ,ours ,reads . ,problems)
                       `((nil "{\"steps_at_once\": 4}" nil)
                         (nil "{\"reads\": {\"other\": [\"lib\"], \"project\": [\"lib\", \"other\"]}}"
                              ((,other ,lib) (,project ,lib ,other)))
                         ("{\"reads\": {\"other\": [\"project\"]}}" "{\"reads\": {\"lib\": [\"other\"]}}" ((,other ,project)))
                         ("{\"reads\": {}}" "{\"reads\": {\"lib\": [\"other\"]}}" nil)
                         ("{\"reads\": {}}" "{\"reads\": [\"lib\"]}" nil
                          ".agent-workspace/crew.json: its settings' coordinator: reads [\"lib\"] isn't an object, each repository with those its tests read (\"app\": [\"lib\"]): ignored")
                         ("{\"reads\": null}" "{\"reads\": {\"lib\": [\"other\"]}}" unknown
                          ,(concat "crew.json: its settings' coordinator: reads null isn't an object, each repository with those its tests read (\"app\": [\"lib\"])" then))
                         (nil "{\"reads\": {\"lib\": \"other\", \"gone\": [], \"other\": [\"lob\"]}}" unknown
                              ,(concat ".agent-workspace/crew.json: its settings' coordinator: reads: lib's \"other\" isn't an array of repositories' names" then)
                              ,(concat ".agent-workspace/crew.json: its settings' coordinator: reads: \"gone\": no such repository (project, lib, other)" then)
                              ,(concat ".agent-workspace/crew.json: its settings' coordinator: reads: \"lob\": no such repository (project, lib, other)" then))))
          (setq said nil)
          (agent-workspace-test-steps--crew-files project mine ours)
          (ert-info ((format "%s over %s" mine ours))
            (should (equal (agent-workspace--steps-reads project) reads))
            (should (equal (reverse said) problems))))))))

(ert-deftest agent-workspace-coordinator-steps/who-a-long-one-keeps ()
  "The steps said to wait for one that's long: those that need what it holds,
or change what it reads; none when it has no repository."
  (pcase-dolist (`(,holds ,reads ,told)
                 '((t nil ", and the steps after it wait")
                   (("/d/lib/" "/d/app/") nil ", and the steps that need lib or app wait")
                   (("/d/app/") ("/d/lib/" "/d/ui/") ", and the steps that need app or change lib or ui wait")
                   (nil nil "")))
    (should (equal (agent-workspace--steps-keeps-told (list :holds holds :reads reads)) told))))

(ert-deftest agent-workspace-coordinator-steps/asked-during-a-look ()
  "A step that ends while the issues are listed: the question it asks isn't
closed by a list from before it, nor does its step run again."
  (agent-workspace-test-steps-several
    (agent-workspace-test-steps--runs project file "echo x >> ran; until [ -e end ]; do sleep 0.05; done; exit 3")
    (agent-workspace-test-steps--at-each "lib")
    (agent-workspace--steps-soon project)
    (should (agent-workspace-test-steps--wait (lambda () (agent-workspace-test-steps--lines "ran"))))
    (let ((ask (symbol-function 'agent-workspace--bd-ask))
          (listed nil))
      (cl-letf (((symbol-function 'agent-workspace--bd-ask)
                 (lambda (project actor args callback)
                   (funcall ask project actor args
                            (if (and (equal (car args) "list") (not listed))
                                (lambda (result) (setq listed (lambda () (funcall callback result))))
                              callback)))))
        (agent-workspace--steps-soon project)
        (should (agent-workspace-test-steps--wait (lambda () listed)))
        (write-region "" nil "end" nil 'silent)
        (agent-workspace-test-steps--asked project)
        (funcall listed)
        (agent-workspace-test-steps--rest project)))
    (should (equal (plist-get (agent-workspace-test-steps--question project) :issue) "demo-1"))
    (should (= (length (agent-workspace-test-steps--lines "ran")) 1))))

;; ====== ITS BRANCH ======

(ert-deftest agent-workspace-coordinator-steps/its-branch-an-agent-has ()
  "The merged branch is checked out in ken's worktree: he rests, it's deleted.
At work, once his turn ends."
  (agent-workspace-test-steps
    (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")
    (let ((dir (file-name-as-directory (concat (directory-file-name project) "-ken"))))
      (agent-workspace-test--call "git" "worktree" "add" "-q" dir "task/demo-1-lexer")
      (setf (agent-workspace-agent-worktree ken) dir
            (agent-workspace-agent-state ken) 'working)
      (agent-workspace-test-steps--look project)
      (should (agent-workspace-test-steps--wait (lambda () (agent-workspace--steps-get project :left))))
      (should (member "task/demo-1-lexer" (agent-workspace-test-steps--branches)))
      (setf (agent-workspace-agent-state ken) 'done)
      (agent-workspace--steps-state-h ken 'working 'done)
      (should (agent-workspace-test-steps--wait (lambda () (equal (agent-workspace-test-steps--branches) '("agent/ken")))))
      (should (equal (agent-workspace--worktree-head dir) "agent/ken"))
      (should-not (agent-workspace--steps-get project :left))
      (should (agent-workspace-test-steps--wait (lambda () (not (agent-workspace--opening-p ken))))))))

(ert-deftest agent-workspace-coordinator-steps/its-branch-with-more ()
  "A branch with a commit the merge hadn't is kept."
  (agent-workspace-test-steps
    (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")
    (setq agent-workspace-test-steps--results '((:result merged :commit "0123456789abcdef")))
    (agent-workspace-test-steps--look project)
    (should (equal (car (agent-workspace-test-steps--now "demo-1")) "closed"))
    (agent-workspace-test-sleep 0.3)
    (should (equal (agent-workspace-test-steps--branches) '("task/demo-1-lexer")))))

;; ====== ITS NAME ======

(ert-deftest agent-workspace-coordinator-steps/its-name-is-its-own ()
  "No agent is named coordinator."
  (should-not (agent-workspace-name-valid-p "coordinator"))
  (should (string-search "coordinator is the coordinator"
                         (cadr (should-error (agent-workspace--check-name "coordinator" "/p/") :type 'user-error)))))

;; ====== WITH AGENT WORKFLOW ======

(ert-deftest agent-workspace-coordinator-steps/with-agent-workflow ()
  "Agent workflow's own merge: one whose suite fails, returned, its log there;
one that passes, merged, closed and removed, your checkout forward."
  (skip-unless (fboundp 'agent-workflow-merge-branch))
  (let ((merge (symbol-function 'agent-workflow-merge-branch))
        (stop (symbol-function 'agent-workflow-merge-stop)))
    (agent-workspace-test-steps
      (cl-letf (((symbol-function 'agent-workflow-merge-branch) merge)
                ((symbol-function 'agent-workflow-merge-stop) stop)
                ((plist-get (cdr (assoc "merge" (plist-get (cdar flows) :jobs))) :suite) "cat lexer.el; ! grep bad lexer.el"))
        (let ((bad (agent-workspace-test-steps--approved "Bad" "lexer.el" "bad\n"))
              (good (agent-workspace-test-steps--approved "Good" "lexer.el" "good\n")))
          (agent-workspace--steps-soon project)
          (should (agent-workspace-test-steps--wait (lambda () (equal (car (agent-workspace-test-steps--now good)) "closed"))))
          (agent-workspace-test-steps--rest project)
          (should (equal (agent-workspace-test-steps--now bad) '("open" nil ("build" "flow:ship"))))
          (let ((notes (agent-workspace-test-steps--get bad 'notes)))
            (should (string-search "exit status 1" notes))
            (should (string-match "^Log: \\(.+\\)$" notes))
            (should (file-readable-p (match-string 1 notes)))
            (should (string-suffix-p "bad\nbad" notes)))
          (should (agent-workspace-test-steps--wait
                   (lambda () (equal (agent-workspace-test-steps--branches) '("task/demo-1-bad")))))
          (should (equal (agent-workspace-test-steps--merged) '("Merge task/demo-2-good (demo-2)")))
          (should (equal (with-temp-buffer (insert-file-contents "lexer.el") (buffer-string)) "good\n")))))))

(ert-deftest agent-workspace-coordinator-steps/with-agent-workflow-stopped ()
  "Agent workflow's own merge stopped in its suite: no process of it and no
trial worktree left, nothing merged."
  (skip-unless (fboundp 'agent-workflow-merge-branch))
  (let ((merge (symbol-function 'agent-workflow-merge-branch))
        (stop (symbol-function 'agent-workflow-merge-stop)))
    (agent-workspace-test-steps
      (let* ((agent-workspace-step-limit 0.003)
             (pids (expand-file-name "pids" project))
             (suite (format "echo $$ > %s; sleep 600 & echo $! >> %s; wait" pids pids)))
        (cl-letf (((symbol-function 'agent-workflow-merge-branch) merge)
                  ((symbol-function 'agent-workflow-merge-stop) stop)
                  ((plist-get (cdr (assoc "merge" (plist-get (cdar flows) :jobs))) :suite) suite))
          (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")
          (agent-workspace--steps-soon project)
          (should (agent-workspace-test-steps--wait (lambda () (= (length (agent-workspace-test-steps--lines pids)) 2))))
          (should (= (length (split-string (cdr (agent-workspace-test-steps--git "worktree" "list")) "\n")) 2))
          (agent-workspace-test-steps--asked project)
          (should-not (agent-workspace-test-steps--answer project "Stop it"))
          (should (string-search "nothing was merged. What now?" (agent-workspace-test-steps--asked project)))
          (agent-workspace-test-steps--gone pids)
          (should (= (length (split-string (cdr (agent-workspace-test-steps--git "worktree" "list")) "\n")) 1))
          (should-not (agent-workspace-test-steps--merged))
          (should (equal (car (agent-workspace-test-steps--now "demo-1")) "in_progress")))))))

;; ====== ON ANOTHER MACHINE ======

(defvar agent-workspace-test-steps--there nil
  "What was asked to run on another machine, the last first: its arguments.")

(defun agent-workspace-test-steps--there (script)
  "An `agent-workspace-runs-on-function' whose machine does SCRIPT.
The command itself runs nowhere."
  (lambda (&rest args)
    (push args agent-workspace-test-steps--there)
    script))

(defmacro agent-workspace-test-steps-on (job flows-of &rest body)
  "BODY as in `agent-workspace-test-steps', JOB run on a machine: heavy.
FLOWS-OF: its flows, or nil for those there.  The commands note that they ran
here in the file ran."
  (declare (indent 2))
  `(agent-workspace-test-steps
     (let ((agent-workspace-test-steps--there nil)
           (agent-workspace-runs-on-function nil))
       (setq flows (list (agent-workspace-test-flows-on (car (or ,flows-of flows)) ,job "heavy")))
       ,@body
       (should-not (file-exists-p "ran")))))

(ert-deftest agent-workspace-coordinator-steps/a-command-on-a-machine ()
  "A command with a runs-on: what runs there says how it ended.  1 returns
the issue; its machine's failure asks, no failure counted; 0 is done."
  (agent-workspace-test-steps-on "publish" (agent-workspace-test-steps--runs project file "echo >> ran")
    (agent-workspace-test-steps--publish "Lexer")
    (pcase-dolist (`(,status ,how) '((125 "it couldn't be run there (exit status 125)")
                                     (124 "it took too long there (exit status 124)")
                                     (130 "it was stopped there (exit status 130)")
                                     (3 "exit status 3")))
      (setq agent-workspace-runs-on-function
            (agent-workspace-test-steps--there (format "echo no machine; exit %d" status)))
      (if (agent-workspace-questions project)
          (progn (should-not (agent-workspace-test-steps--answer project "Try again"))
                 (agent-workspace-test-steps--asked project)
                 (agent-workspace-test-steps--rest project))
        (agent-workspace-test-steps--look project))
      (let ((text (plist-get (agent-workspace-test-steps--question project) :text)))
        (should (string-prefix-p (format "demo-1 (Lexer), at publish: scripts/publish.sh on heavy broke: %s.\nLog: " how) text))
        (should (string-suffix-p "\n\nno machine\n\nWhat now?" text)))
      (should (equal (agent-workspace-test-steps--labels project) '("Try again" "Leave it to me")))
      (should (equal (agent-workspace-test-steps--now "demo-1") '("in_progress" "coordinator" ("flow:ship" "step:publish")))))
    (should (equal (car agent-workspace-test-steps--there)
                   (list "scripts/publish.sh" "heavy" project
                         '("AGENT_WORKSPACE_ISSUE" "AGENT_WORKSPACE_BRANCH" "AGENT_WORKSPACE_STEP"))))
    (should (agent-workspace-test-steps--said "running scripts/publish.sh on heavy, for demo-1"))
    (should-not (seq-some (lambda (entry) (equal (plist-get entry :state) "failed")) agent-workspace-test-steps--logged))
    (setq agent-workspace-runs-on-function (agent-workspace-test-steps--there "echo $AGENT_WORKSPACE_ISSUE $PWD; exit 1"))
    (should-not (agent-workspace-test-steps--answer project "Try again"))
    (agent-workspace-test-steps--rest project)
    (should (equal (agent-workspace-test-steps--now "demo-1") '("open" nil ("build" "flow:ship"))))
    (let ((notes (agent-workspace-test-steps--get "demo-1" 'notes)))
      (should (string-search "scripts/publish.sh on heavy failed: exit status 1." notes))
      (should (string-search (concat "demo-1 " (directory-file-name project)) notes)))
    (setq agent-workspace-runs-on-function (agent-workspace-test-steps--there "exit 0"))
    (agent-workspace-test-steps--publish "Parser")
    (agent-workspace-test-steps--look project)
    (should (equal (agent-workspace-test-steps--get "demo-2" 'close_reason) "Ran scripts/publish.sh on heavy: it passed"))))

(ert-deftest agent-workspace-coordinator-steps/a-merge-on-a-machine ()
  "A merge with a runs-on: its suite's command is the one that has it run
there.  It fails there: returned.  Its machine does: you're asked."
  (agent-workspace-test-steps-on "merge" nil
    (setq agent-workspace-runs-on-function (agent-workspace-test-steps--there "run it there"))
    (let ((id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")))
      (pcase-dolist (`(,status ,how) '((125 "it couldn't be run there (exit status 125)")
                                       (124 "it took too long there (exit status 124)")
                                       (130 "it was stopped there (exit status 130)")))
        (setq agent-workspace-test-steps--results
              `((:result suite-failed :status ,status :log "/log" :output "buildbox can't be reached\n")))
        (when (agent-workspace-questions project)
          (should-not (agent-workspace-test-steps--answer project "Try again")))
        (agent-workspace-test-steps--look project)
        (should (equal (plist-get (agent-workspace-test-steps--question project) :text)
                       (format "demo-1 (Lexer), at merge: make test on heavy broke on task/demo-1-lexer merged with main: %s. \
Nothing was merged.\nLog: /log\nThe end of its output:\n\nbuildbox can't be reached\n\nWhat now?" how)))
        (should (equal (agent-workspace-test-steps--labels project) '("Try again" "Leave it to me")))
        (should (equal (agent-workspace-test-steps--now id) '("in_progress" "coordinator" ("flow:ship" "step:merge")))))
      (should (equal (car agent-workspace-test-steps--there) (list "make test" "heavy" project '("BRANCH" "MAIN_BRANCH"))))
      (let ((keys (cdar agent-workspace-test-steps--merges)))
        (should (equal (plist-get keys :suite) "run it there"))
        (should (> (plist-get keys :grace) 30)))
      (should (agent-workspace-test-steps--said "once this passes: make test on heavy"))
      (should-not (seq-some (lambda (entry) (equal (plist-get entry :state) "failed")) agent-workspace-test-steps--logged))
      (setq agent-workspace-test-steps--results '((:result suite-failed :status 1 :output "bad\n")))
      (should-not (agent-workspace-test-steps--answer project "Try again"))
      (agent-workspace-test-steps--rest project)
      (should (equal (agent-workspace-test-steps--now id) '("open" nil ("build" "flow:ship"))))
      (should (string-search "doesn't pass make test on heavy: exit status 1. Nothing was merged."
                             (agent-workspace-test-steps--get id 'notes)))
      (agent-workspace-test-steps--rebuilt id)
      (agent-workspace-test-steps--look project)
      (should (equal (car (agent-workspace-test-steps--now id)) "closed")))))

(ert-deftest agent-workspace-coordinator-steps/statuses-of-a-suite-here ()
  "A suite that runs here and ends with 124 or 125 failed: returned."
  (agent-workspace-test-steps
    (let ((id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")))
      (setq agent-workspace-test-steps--results '((:result suite-failed :status 125 :output "")))
      (agent-workspace-test-steps--look project)
      (should (equal (agent-workspace-test-steps--now id) '("open" nil ("build" "flow:ship"))))
      (should-not (plist-member (cdar agent-workspace-test-steps--merges) :grace)))))

(ert-deftest agent-workspace-coordinator-steps/no-machine-here ()
  "Nothing here runs a command on another machine, or it can't: you're asked,
nothing begun, and nothing run here.  A merge with nothing to test merges."
  (let ((asks (lambda (project text)
                (agent-workspace-test-steps--look project)
                (should (string-prefix-p text (plist-get (agent-workspace-test-steps--question project) :text)))
                (should (equal (agent-workspace-test-steps--labels project) '("Try again" "Leave it to me")))
                (should (equal (car (agent-workspace-test-steps--now "demo-1")) "in_progress"))
                (should-not (seq-some (lambda (entry) (equal (plist-get entry :state) "started")) agent-workspace-test-steps--logged))
                (agent-workspace--question-close (agent-workspace-test-steps--question project)))))
    (agent-workspace-test-steps-on "publish" (agent-workspace-test-steps--runs project file "echo >> ran")
      (agent-workspace-test-steps--publish "Lexer")
      (funcall asks project "demo-1 (Lexer), at publish: scripts/publish.sh runs on a machine with the label heavy, and nothing in this Emacs runs")
      (setq agent-workspace-runs-on-function (lambda (&rest _) (user-error "No server here")))
      (funcall asks project "demo-1 (Lexer), at publish: No server here. What now?"))
    (agent-workspace-test-steps-on "merge" nil
      (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")
      (funcall asks project "demo-1 (Lexer), at merge: make test runs on a machine with the label heavy, and nothing in this Emacs runs")
      (should-not agent-workspace-test-steps--merges)
      (setq flows (list (list "ship" :name "ship" :file file
                              :jobs '(("merge" :name "merge" :kind merge :runs-on "heavy" :outcomes (("done" . end)))))))
      (agent-workspace-test-steps--look project)
      (should (equal (car (agent-workspace-test-steps--now "demo-1")) "closed")))))

(ert-deftest agent-workspace-coordinator-steps/an-untrusted-command-on-a-machine ()
  "The question whether a command may run says on which machine."
  (agent-workspace-test-steps-on "publish" (agent-workspace-test-steps--runs project file "echo >> ran")
    (let ((agent-ui-trust-file (agent-workspace-test-tmp-file "steps-trust-on.eld"))
          (agent-workspace-test-steps--trusted nil))
      (when (file-exists-p agent-ui-trust-file) (delete-file agent-ui-trust-file))
      (setq agent-workspace-runs-on-function (agent-workspace-test-steps--there "exit 0"))
      (agent-workspace-test-steps--publish "Lexer")
      (agent-workspace-test-steps--look project)
      (should-not agent-workspace-test-steps--there)
      (should (string-search "it runs a command, on a remote machine with the label heavy, that you haven't let run yet, from \
.agent-workspace/flows/ship.yml:\n\nscripts/publish.sh\n\nRun it?"
                             (plist-get (agent-workspace-test-steps--question project) :text)))
      (should-not (agent-workspace-test-steps--answer project "Run it"))
      (agent-workspace-test-steps--rest project)
      (should (equal (car (agent-workspace-test-steps--now "demo-1")) "closed")))))

(defconst agent-workspace-test-steps--stops
  "trap 'sleep 0.3; echo stopped >> stops; exit 130' TERM; echo begun >> stops; while :; do sleep 0.1; done"
  "What runs a command on a machine, and stops it there once told to end.")

(ert-deftest agent-workspace-coordinator-steps/a-command-on-a-machine-stopped ()
  "Stopped, it's told to end, and has the time to stop the command there.
One that doesn't end is killed.  No failure."
  (agent-workspace-test-steps-on "publish" (agent-workspace-test-steps--runs project file "echo >> ran")
    (agent-workspace-test-steps--publish "Lexer")
    (pcase-dolist (`(,script ,grace ,lines) `((,agent-workspace-test-steps--stops 60 ("begun" "stopped"))
                                              ("trap '' TERM; echo begun >> stops; while :; do sleep 0.1; done" 0.2 ("begun"))))
      (let ((agent-workspace--steps-grace grace))
        (setq agent-workspace-runs-on-function (agent-workspace-test-steps--there script))
        (if (agent-workspace-questions project)
            (should-not (agent-workspace-test-steps--answer project "Try again"))
          (agent-workspace--steps-soon project))
        (should (agent-workspace-test-steps--wait (lambda () (agent-workspace-test-steps--lines "stops"))))
        (should-not (agent-workspace--steps-stop (agent-workspace--steps-work project "demo-1")))
        (should (string-prefix-p "demo-1 (Lexer), at publish: scripts/publish.sh on heavy was stopped after <1m."
                                 (agent-workspace-test-steps--asked project)))
        (should (equal (agent-workspace-test-steps--lines "stops") lines))
        (agent-workspace-test-steps--rest project)
        (delete-file "stops")))
    (should (equal (car (agent-workspace-test-steps--now "demo-1")) "in_progress"))
    (should-not (seq-some (lambda (entry) (equal (plist-get entry :state) "failed")) agent-workspace-test-steps--logged))))

(ert-deftest agent-workspace-coordinator-steps/on-a-machine-with-agent-workflow ()
  "Agent workflow's own merge, its suite's command in the merge's worktree:
its status there is the suite's; stopped, it stops the suite there first."
  (skip-unless (and (fboundp 'agent-workflow-merge-branch) (agent-workspace-test-flows-runs-on-p)))
  (let ((merge (symbol-function 'agent-workflow-merge-branch))
        (stop (symbol-function 'agent-workflow-merge-stop)))
    (agent-workspace-test-steps-on "merge" nil
      (cl-letf (((symbol-function 'agent-workflow-merge-branch) merge)
                ((symbol-function 'agent-workflow-merge-stop) stop))
        (let ((stops (expand-file-name "stops" project))
              (id (agent-workspace-test-steps--approved "Lexer" "lexer.el" "two\n")))
          (setq agent-workspace-runs-on-function (agent-workspace-test-steps--there "cat lexer.el; echo $BRANCH; exit 125"))
          (agent-workspace-test-steps--look project)
          (should (string-suffix-p "\n\ntwo\ntask/demo-1-lexer\n\nWhat now?"
                                   (plist-get (agent-workspace-test-steps--question project) :text)))
          (setq agent-workspace-runs-on-function
                (agent-workspace-test-steps--there (string-replace "stops" stops agent-workspace-test-steps--stops)))
          (should-not (agent-workspace-test-steps--answer project "Try again"))
          (should (agent-workspace-test-steps--wait (lambda () (agent-workspace-test-steps--lines stops))))
          (should-not (agent-workspace--steps-stop (agent-workspace--steps-work project id)))
          (should (string-search "nothing was merged. What now?" (agent-workspace-test-steps--asked project)))
          (should (equal (agent-workspace-test-steps--lines stops) '("begun" "stopped")))
          (agent-workspace-test-steps--rest project)
          (should-not (agent-workspace-test-steps--merged))
          (setq agent-workspace-runs-on-function (agent-workspace-test-steps--there "grep two lexer.el"))
          (should-not (agent-workspace-test-steps--answer project "Try again"))
          (should (agent-workspace-test-steps--wait (lambda () (equal (car (agent-workspace-test-steps--now id)) "closed"))))
          (agent-workspace-test-steps--rest project)
          (should (equal (agent-workspace-test-steps--merged) '("Merge task/demo-1-lexer (demo-1)"))))))))

;; ====== IN SEVERAL REPOSITORIES ======

(defmacro agent-workspace-test-steps-nested (&rest body)
  "BODY as in `agent-workspace-test-steps', the merge Agent workflow's own.
It merges in lib and other too, repositories nested in the project, their
folders in `lib' and `other', which the labels lib and other name; the label
extra names the repository extra, which the flow doesn't.  Each one's suite
notes NAME:ISSUE in ran, waits while there's a file hold-NAME, and fails if
there's a file fail-NAME, all in the project."
  (declare (indent 0))
  `(progn
     (skip-unless (progn (require 'agent-workflow nil t) (fboundp 'agent-workflow-merge-branches)))
     (let ((merge (symbol-function 'agent-workflow-merge-branch))
           (stop (symbol-function 'agent-workflow-merge-stop)))
       (agent-workspace-test-steps
         (let ((lib (expand-file-name "lib/" project))
               (other (expand-file-name "other/" project))
               (suite (lambda (name)
                        (format "cd %s; echo %s:${BRANCH#*/} >> ran; while [ -e hold-%s ]; do sleep 0.05; done; [ ! -e fail-%s ]"
                                project name name name))))
           (dolist (name '("lib" "other" "extra"))
             (let ((default-directory (file-name-as-directory (expand-file-name name project))))
               (make-directory default-directory)
               (agent-workspace-test--call "git" "init" "-q" "-b" "main")
               (agent-workspace-test-git-user)
               (agent-workspace-test-steps--commit "a.el" "one\n")))
           (agent-workspace-test-steps--several flows (funcall suite "project")
                                                (mapcar (lambda (name) (cons name (funcall suite name))) '("lib" "other")))
           (cl-letf (((symbol-function 'agent-workflow-merge-branch) merge)
                     ((symbol-function 'agent-workflow-merge-stop) stop)
                     ((symbol-function 'agent-workspace-roles)
                      (lambda (&optional _)
                        `(("keeper" :labels ("keep")
                           :repositories ,(mapcar (lambda (name) (list :label name :name name :path name))
                                                  '("lib" "other" "extra")))
                          ,@agent-workspace-test-flows--roles))))
             (ignore lib other)
             ,@body))))))

(defun agent-workspace-test-steps--several (flows suite repositories &optional outcomes after)
  "The merge of FLOWS tests the project with SUITE, and merges REPOSITORIES.
OUTCOMES: its own, by default the end, and back to build once it failed.
AFTER: the jobs after it."
  (setcdr (car flows)
          (plist-put (copy-sequence (cdar flows)) :jobs
                     (append (seq-take agent-workspace-test-steps--flow 2)
                             `(("merge" :name "merge" :needs ("review") :kind merge :suite ,suite :repositories ,repositories
                                :outcomes ,(or outcomes '(("done" . end) ("failed" rerun "build"))))
                               ,@after)))))

(defun agent-workspace-test-steps--in (labels &rest places)
  "An issue at the merge, LABELS its others, with a branch that changes PLACES.
Each a folder: its file a.el there says two.  Always a branch in the
project, as its agent had.  Its id."
  (agent-workspace-test-steps--bd "sam" "create" "--title" "Lexer" "--labels" (concat "flow:ship,step:merge," labels))
  (let* ((id (alist-get 'id (car (agent-workspace-test-steps--json "list"))))
         (branch (format "task/%s-lexer" id)))
    (agent-workspace-test--call "git" "branch" branch "main")
    (dolist (place places)
      (let ((default-directory place))
        (when (equal place (agent-workspace--root default-directory))
          (agent-workspace-test--call "git" "branch" "-q" "-f" branch "main"))
        (if (eql 0 (car (agent-workspace-test-steps--git "rev-parse" "--verify" "--quiet" (concat "refs/heads/" branch))))
            (agent-workspace-test--call "git" "checkout" "-q" branch)
          (agent-workspace-test--call "git" "checkout" "-q" "-b" branch "main"))
        (agent-workspace-test-steps--commit "a.el" (format "%s\n" id))
        (agent-workspace-test--call "git" "checkout" "-q" "main")))
    id))

(defun agent-workspace-test-steps--merges-of (&rest places)
  "How many merges the main branch of each of PLACES has."
  (mapcar (lambda (place) (let ((default-directory place)) (length (agent-workspace-test-steps--merged)))) places))

(defun agent-workspace-test-steps--left-in (&rest places)
  "The branches of each of PLACES, but main."
  (mapcar (lambda (place) (let ((default-directory place)) (agent-workspace-test-steps--branches))) places))

(defun agent-workspace-test-steps--closed-p (id)
  "Wait until the issue ID is closed."
  (agent-workspace-test-steps--wait (lambda () (equal (car (agent-workspace-test-steps--now id)) "closed"))))

(ert-deftest agent-workspace-coordinator-steps/merged-in-each-repository ()
  "A branch in the project and one in a repository nested in it: each tested
by its own command, both merged, the issue closed and both branches gone."
  (agent-workspace-test-steps-nested
    (let ((id (agent-workspace-test-steps--in "lib" project lib)))
      (agent-workspace-test-steps--look project)
      (should (equal (car (agent-workspace-test-steps--now id)) "closed"))
      (should (equal (agent-workspace-test-steps--merges-of project lib other) '(1 1 0)))
      (should (equal (sort (agent-workspace-test-steps--lines "ran") #'string<) '("lib:demo-1-lexer" "project:demo-1-lexer")))
      (should (string-match-p "\\`Merged task/demo-1-lexer of lib into main ([0-9a-f]\\{10\\}), \
task/demo-1-lexer of the project into main ([0-9a-f]\\{10\\})\\'"
                              (agent-workspace-test-steps--get id 'close_reason)))
      (should (agent-workspace-test-steps--wait
               (lambda () (equal (agent-workspace-test-steps--left-in project lib) '(nil nil))))))))

(ert-deftest agent-workspace-coordinator-steps/merged-in-a-nested-one-alone ()
  "Changes in the nested repository alone, the project's branch adding none:
merged there, by its own command, the project not held, both branches gone."
  (agent-workspace-test-steps-nested
    (write-region "" nil "hold-lib" nil 'silent)
    (let ((id (agent-workspace-test-steps--in "lib" lib)))
      (agent-workspace--steps-soon project)
      (should (agent-workspace-test-steps--wait (lambda () (agent-workspace-test-steps--lines "ran"))))
      (should (equal (plist-get (agent-workspace--steps-work project id) :holds) (list lib)))
      (delete-file "hold-lib")
      (agent-workspace-test-steps--rest project)
      (should (equal (car (agent-workspace-test-steps--now id)) "closed"))
      (should (equal (agent-workspace-test-steps--merges-of project lib) '(0 1)))
      (should (equal (agent-workspace-test-steps--lines "ran") '("lib:demo-1-lexer")))
      (should (agent-workspace-test-steps--wait
               (lambda () (equal (agent-workspace-test-steps--left-in project lib) '(nil nil))))))))

(ert-deftest agent-workspace-coordinator-steps/nothing-to-merge-anywhere ()
  "No repository with something to merge: passes, holding none."
  (agent-workspace-test-steps-nested
    (let ((id (agent-workspace-test-steps--in "lib")))
      (let ((default-directory lib)) (agent-workspace-test--call "git" "branch" "task/demo-1-lexer"))
      (agent-workspace-test-steps--look project)
      (should (equal (agent-workspace-test-steps--get id 'close_reason)
                     "main has all of task/demo-1-lexer of lib, main has all of task/demo-1-lexer of the project: \
nothing to merge"))
      (should-not (agent-workspace-test-steps--lines "ran"))
      (should (agent-workspace-test-steps--wait
               (lambda () (equal (agent-workspace-test-steps--left-in project lib) '(nil nil))))))))

(ert-deftest agent-workspace-coordinator-steps/two-nested-ones-at-once ()
  "Two issues, each in a nested repository of its own: merged side by side.  A
third in the first one's waits for it, and is said to."
  (agent-workspace-test-steps-nested
    (dolist (name '("lib" "other")) (write-region "" nil (concat "hold-" name) nil 'silent))
    (agent-workspace-test-steps--in "lib" lib)
    (agent-workspace-test-steps--in "other" other)
    (agent-workspace-test-steps--in "lib" lib)
    (let ((agent-workspace-steps-at-once 5))
      (agent-workspace--steps-soon project)
      (should (agent-workspace-test-steps--wait (lambda () (= (length (agent-workspace-test-steps--lines "ran")) 2))))
      (should (equal (agent-workspace-test-steps--going project) '("demo-1" "demo-2")))
      (should (equal (car (agent-workspace-test-steps--now "demo-3")) "open"))
      (cl-letf (((symbol-function 'agent-workspace-issues-data)
                 (lambda (_) (list :ready (mapcar #'agent-workspace--issue (agent-workspace-test-steps--json "ready"))))))
        (should (equal (mapcar (lambda (wait) (list (plist-get (plist-get wait :issue) :id) (plist-get wait :after)))
                               (agent-workspace-steps-waiting project))
                       '(("demo-3" ("demo-1"))))))
      (dolist (name '("lib" "other")) (delete-file (concat "hold-" name)))
      (dolist (id '("demo-1" "demo-2")) (should (agent-workspace-test-steps--closed-p id)))
      (agent-workspace-test-steps--rest project)
      (should (equal (agent-workspace-test-steps--merges-of project other) '(0 1))))))

(ert-deftest agent-workspace-coordinator-steps/one-fails-none-merges ()
  "The tests of one fail: none is merged, and the issue's notes say whose.  So
for a conflict."
  (agent-workspace-test-steps-nested
    (write-region "" nil "fail-lib" nil 'silent)
    (let ((id (agent-workspace-test-steps--in "lib" project lib)))
      (agent-workspace-test-steps--look project)
      (should (equal (agent-workspace-test-steps--now id) '("open" nil ("build" "flow:ship" "lib"))))
      (should (equal (agent-workspace-test-steps--merges-of project lib) '(0 0)))
      (should (string-match-p "\\`task/demo-1-lexer of lib merged with main doesn't pass .*: exit status 1\\. \
Nothing was merged in any repository\\.\nLog: "
                              (agent-workspace-test-steps--get id 'notes)))
      (delete-file "fail-lib")
      (let ((default-directory lib)) (agent-workspace-test-steps--commit "a.el" "mine\n"))
      (agent-workspace-test-steps--rebuilt id)
      (agent-workspace-test-steps--look project)
      (should (equal (car (agent-workspace-test-steps--now id)) "open"))
      (should (equal (agent-workspace-test-steps--merges-of project lib) '(0 0)))
      (should (string-search "task/demo-1-lexer of lib conflicts with main in a.el. Nothing was merged in any repository: \
merge main into the branch, and mend them there."
                             (agent-workspace-test-steps--get id 'notes))))))

(ert-deftest agent-workspace-coordinator-steps/on-a-machine-in-each-repository ()
  "A merge in several repositories with a runs-on: each one's own command is
run there, none here.  The machine fails for one: you're asked, none merges."
  (skip-unless (and (require 'agent-workflow nil t) (agent-workspace-test-flows-runs-on-p)))
  (agent-workspace-test-steps-nested
    (setq flows (list (agent-workspace-test-flows-on (car flows) "merge" "heavy")))
    (let* ((status 125) asked
           (agent-workspace-runs-on-function
            (lambda (command &rest args)
              (push (cons command args) asked)
              (if (equal command (funcall suite "lib")) (format "exit %d" status) "exit 0")))
           (each (mapcar (lambda (name) (list (funcall suite name) "heavy" project '("BRANCH" "MAIN_BRANCH")))
                         '("lib" "project")))
           (id (agent-workspace-test-steps--in "lib" project lib)))
      (cl-flet ((asked-for () (sort (copy-sequence asked) (lambda (a b) (string< (car a) (car b))))))
        (agent-workspace-test-steps--look project)
        (let ((text (plist-get (agent-workspace-test-steps--question project) :text)))
          (should (string-search "broke on task/demo-1-lexer of lib merged with main: \
it couldn't be run there (exit status 125). Nothing was merged in any repository." text)))
        (should (equal (asked-for) each))
        (should (equal (agent-workspace-test-steps--now id) '("in_progress" "coordinator" ("flow:ship" "lib" "step:merge"))))
        (should (equal (agent-workspace-test-steps--merges-of project lib) '(0 0)))
        (setq status 0 asked nil)
        (should-not (agent-workspace-test-steps--answer project "Try again"))
        (should (agent-workspace-test-steps--closed-p id))
        (agent-workspace-test-steps--rest project)
        (should (equal (asked-for) each))
        (should (equal (agent-workspace-test-steps--merges-of project lib) '(1 1)))
        (should-not (agent-workspace-test-steps--lines "ran"))))))

(ert-deftest agent-workspace-coordinator-steps/your-files-in-the-way-of-one ()
  "Your changed file in one: the question names it, none is merged, and Try
again merges all."
  (agent-workspace-test-steps-nested
    (let ((id (agent-workspace-test-steps--in "lib" project lib)))
      (write-region "mine\n" nil (expand-file-name "a.el" lib) nil 'silent)
      (agent-workspace-test-steps--look project)
      (should (string-search "task/demo-1-lexer of lib can't be merged into main yet: your checkout has changes in a.el"
                             (plist-get (agent-workspace-test-steps--question project) :text)))
      (should (equal (agent-workspace-test-steps--merges-of project lib) '(0 0)))
      (let ((default-directory lib)) (agent-workspace-test--call "git" "checkout" "-q" "a.el"))
      (should-not (agent-workspace-test-steps--answer project "Try again"))
      (should (agent-workspace-test-steps--closed-p id))
      (agent-workspace-test-steps--rest project)
      (should (equal (agent-workspace-test-steps--merges-of project lib) '(1 1))))))

(ert-deftest agent-workspace-coordinator-steps/one-landed-one-not ()
  "One landed, then a file of yours came in the way of the other: the question
says which did, and Try again merges the rest, both branches gone."
  (agent-workspace-test-steps-nested
    (let ((id (agent-workspace-test-steps--in "lib" project lib))
          (hook (expand-file-name ".git/hooks/post-merge" lib)))
      ;; As lib's checkout moves: the file of the project is changed.
      (make-directory (file-name-directory hook) t)
      (write-region (format "#!/bin/sh\n[ \"$(git rev-parse --show-toplevel)/\" = %s ] && echo mine > %sa.el\nexit 0\n" lib project)
                    nil hook nil 'silent)
      (set-file-modes hook #o755)
      (agent-workspace-test-steps--look project)
      (let ((text (plist-get (agent-workspace-test-steps--question project) :text)))
        (should (string-match-p "Merged task/demo-1-lexer of lib into main ([0-9a-f]\\{10\\}), \
but task/demo-1-lexer of the project couldn't be: your checkout has changes in a\\.el" text)))
      (should (equal (agent-workspace-test-steps--labels project) '("Try again" "Leave it to me")))
      (should (equal (agent-workspace-test-steps--merges-of project lib) '(0 1)))
      (delete-file "a.el")
      (should-not (agent-workspace-test-steps--answer project "Try again"))
      (should (agent-workspace-test-steps--closed-p id))
      (should (equal (agent-workspace-test-steps--merges-of project lib) '(1 1)))
      (should (agent-workspace-test-steps--wait
               (lambda () (equal (agent-workspace-test-steps--left-in project lib) '(nil nil))))))))

(ert-deftest agent-workspace-coordinator-steps/restarted-between-two ()
  "Emacs stopped once one was merged: the step runs again, and merges the rest."
  (agent-workspace-test-steps-nested
    (write-region "" nil "hold-project" nil 'silent)
    (let ((id (agent-workspace-test-steps--in "lib" project lib)))
      (agent-workspace--steps-soon project)
      (should (agent-workspace-test-steps--wait (lambda () (= (length (agent-workspace-test-steps--lines "ran")) 2))))
      (agent-workspace--steps-closing-h project)
      (should (equal (car (agent-workspace-test-steps--now id)) "in_progress"))
      (let ((default-directory lib))
        (agent-workspace-test--call "git" "merge" "-q" "--no-ff" "--no-edit" "task/demo-1-lexer"))
      (delete-file "hold-project")
      (delete-file "ran")
      (agent-workspace--steps-changed-h ken 'created)
      (agent-workspace-test-steps--rest project)
      (should (equal (car (agent-workspace-test-steps--now id)) "closed"))
      (should (equal (agent-workspace-test-steps--merges-of project lib) '(1 1)))
      (should (equal (agent-workspace-test-steps--lines "ran") '("project:demo-1-lexer")))
      (should-not (agent-workspace-questions project))
      (agent-workspace--beads-unwatch project))))

(ert-deftest agent-workspace-coordinator-steps/untrusted-in-several ()
  "A flow's file you don't trust: the question shows each one's command."
  (agent-workspace-test-steps-nested
    (let ((agent-ui-trust-file (agent-workspace-test-tmp-file "steps-trust-several.eld"))
          (agent-workspace-test-steps--trusted nil))
      (when (file-exists-p agent-ui-trust-file) (delete-file agent-ui-trust-file))
      (agent-workspace-test-steps--several flows "make test" '(("lib" . "make check") ("other")))
      (agent-workspace-test-steps--in "lib" lib)
      (agent-workspace-test-steps--look project)
      (should (string-search "it runs commands that you haven't let run yet, from .agent-workspace/flows/ship.yml:\n\n\
project: make test\nlib: make check\n\nRun them?"
                             (plist-get (agent-workspace-test-steps--question project) :text)))
      (should (equal (agent-workspace-test-steps--merges-of lib) '(0))))))

(ert-deftest agent-workspace-coordinator-steps/your-go-in-one-repository ()
  "A branch that changes .agent-workflow/ in lib: asked of lib, and your go is
for lib at that commit, not for the project's."
  (agent-workspace-test-steps-nested
    (let ((id (agent-workspace-test-steps--in "lib" project lib)))
      (dolist (place (list project lib))
        (let ((default-directory place))
          (agent-workspace-test--call "git" "checkout" "-q" "task/demo-1-lexer")
          (make-directory ".agent-workflow")
          (agent-workspace-test-steps--commit ".agent-workflow/a.yml" "a\n")
          (agent-workspace-test--call "git" "checkout" "-q" "main")))
      (let ((asked nil))
        (agent-workspace-test-steps--look project)
        (dotimes (_ 2)
          (push (plist-get (agent-workspace-test-steps--question project) :text) asked)
          (should (equal (agent-workspace-test-steps--merges-of project lib) '(0 0)))
          (should-not (agent-workspace-test-steps--answer project "Merge it"))
          (should (agent-workspace-test-steps--wait
                   (lambda () (or (agent-workspace-questions project)
                                  (equal (car (agent-workspace-test-steps--now id)) "closed")))))
          (agent-workspace-test-steps--rest project))
        (dolist (text '("task/demo-1-lexer of lib changes what lib's workflows run (.agent-workflow/a.yml). Merge it?"
                        "task/demo-1-lexer of the project changes what the project's workflows run (.agent-workflow/a.yml)"))
          (should (= (seq-count (lambda (one) (string-search text one)) asked) 1))))
      (should (equal (car (agent-workspace-test-steps--now id)) "closed"))
      (should (equal (agent-workspace-test-steps--merges-of project lib) '(1 1)))
      (should-not (agent-workspace--steps-get project :go)))))

(ert-deftest agent-workspace-coordinator-steps/a-repository-the-flow-doesnt-name ()
  "A branch in a repository that the labels name and the merge doesn't: not
merged nor deleted, and what the step did names it.  Without repositories:,
the merge is the project's alone, as before."
  (agent-workspace-test-steps-nested
    (let* ((extra (expand-file-name "extra/" project))
           (id (agent-workspace-test-steps--in "extra,lib" lib extra)))
      (agent-workspace-test-steps--look project)
      (should (string-suffix-p ". Not merged, as its flow's step doesn't name the repository: task/demo-1-lexer of extra"
                               (agent-workspace-test-steps--get id 'close_reason)))
      (should (equal (agent-workspace-test-steps--merges-of lib extra) '(1 0)))
      (agent-workspace-test-steps--several flows nil nil)
      (let ((id (agent-workspace-test-steps--in "lib" project lib)))
        (agent-workspace-test-steps--look project)
        (should (string-match-p "\\`Merged task/demo-2-lexer into main ([0-9a-f]\\{10\\})\\'"
                                (agent-workspace-test-steps--get id 'close_reason)))
        (should (equal (agent-workspace-test-steps--merges-of project lib) '(1 1))))
      (should (agent-workspace-test-steps--wait
               (lambda () (equal (agent-workspace-test-steps--left-in project lib extra)
                                 '(nil ("task/demo-2-lexer") ("task/demo-1-lexer")))))))))

(ert-deftest agent-workspace-coordinator-steps/a-repository-not-there ()
  "A repository that the step and the labels name, gone: you're asked, and the
project's branch isn't merged without it."
  (agent-workspace-test-steps-nested
    (agent-workspace-test-steps--in "lib" project)
    (delete-directory lib t)
    (agent-workspace-test-steps--look project)
    (should (string-match-p "at merge: its branches can't be looked for: .*lib: no git repository there\\. What now\\?"
                            (plist-get (agent-workspace-test-steps--question project) :text)))
    (should (equal (agent-workspace-test-steps--merges-of project) '(0)))))

(ert-deftest agent-workspace-coordinator-steps/a-command-after-several ()
  "Merged in several, then a command that ends the flow: told the branch, all
of them gone as the issue is closed."
  (agent-workspace-test-steps-nested
    (agent-workspace-test-steps--several
     flows nil '(("lib")) '(("done" . continue))
     '(("load" :name "load" :needs ("merge") :kind run :command "echo load:$AGENT_WORKSPACE_BRANCH >> ran"
        :outcomes (("done" . end)))))
    (let ((id (agent-workspace-test-steps--in "lib" lib)))
      (agent-workspace-test-steps--look project)
      (should (equal (car (agent-workspace-test-steps--now id)) "closed"))
      (should (equal (agent-workspace-test-steps--lines "ran") '("load:task/demo-1-lexer")))
      (should (equal (agent-workspace-test-steps--merges-of lib) '(1)))
      (should (agent-workspace-test-steps--wait
               (lambda () (equal (agent-workspace-test-steps--left-in project lib) '(nil nil))))))))

(ert-deftest agent-workspace-coordinator-steps/a-nested-branch-an-agent-has ()
  "Merged branches that ken's worktrees are on, the project's and lib's: gone
once his turn ends, the worktree of lib with them.  One with a commit the
merge hadn't is kept."
  (agent-workspace-test-steps-nested
    (let ((own (expand-file-name ".agent-shell/worktrees/ken/" project))
          (its (expand-file-name ".agent-shell/repositories/ken/lib/" project)))
      (cl-flet ((worktree (dir branch)
                  (make-directory (file-name-directory (directory-file-name dir)) t)
                  (agent-workspace-test--call "git" "worktree" "add" "-q" "--lock" dir branch)))
        (let ((id (agent-workspace-test-steps--in "lib" project lib)))
          (worktree own "task/demo-1-lexer")
          (let ((default-directory lib)) (worktree its "task/demo-1-lexer"))
          (setf (agent-workspace-agent-worktree ken) own
                (agent-workspace-agent-state ken) 'working)
          (agent-workspace-test-steps--look project)
          (should (equal (car (agent-workspace-test-steps--now id)) "closed"))
          (should (agent-workspace-test-steps--wait (lambda () (= (length (agent-workspace--steps-get project :left)) 2))))
          (should (equal (agent-workspace-test-steps--left-in project lib) '(("task/demo-1-lexer") ("task/demo-1-lexer"))))
          (setf (agent-workspace-agent-state ken) 'done)
          (agent-workspace--steps-state-h ken 'working 'done)
          (should (agent-workspace-test-steps--wait
                   (lambda () (equal (agent-workspace-test-steps--left-in project lib) '(("agent/ken") nil)))))
          (should-not (file-exists-p its))
          (should-not (agent-workspace--steps-get project :left)))
        (should (agent-workspace-test-steps--wait (lambda () (not (agent-workspace--opening-p ken)))))
        ;; A commit more in lib, made once it was merged.
        (write-region "" nil "hold-lib" nil 'silent)
        (let ((id (agent-workspace-test-steps--in "lib" lib)))
          (let ((default-directory lib)) (worktree its "task/demo-2-lexer"))
          (agent-workspace--steps-soon project)
          (should (agent-workspace-test-steps--wait (lambda () (member "lib:demo-2-lexer" (agent-workspace-test-steps--lines "ran")))))
          (let ((default-directory its)) (agent-workspace-test-steps--commit "b.el" "more\n"))
          (delete-file "hold-lib")
          (should (agent-workspace-test-steps--closed-p id))
          (agent-workspace-test-steps--rest project)
          (agent-workspace-test-sleep 0.3)
          (should (equal (agent-workspace-test-steps--left-in lib) '(("task/demo-2-lexer"))))
          (should (file-exists-p its)))))))

(provide 'agent-workspace-coordinator-steps-tests)

;;; agent-workspace-coordinator-steps-tests.el ends here
