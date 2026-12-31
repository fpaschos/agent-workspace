;;; agent-workspace-coordinator-steps-helper.el --- Shared by the tests of the steps that code does  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Yorgos S.

;; Author: Yorgos S.  <https://github.com/smyrgeorge>
;; Assisted-by: Claude:claude-opus-5-6
;; URL: https://github.com/smyrgeorge/agent-workspace

;;; Commentary:

;; What the tests of the coordinator's steps share (coordinator-steps-tests.el,
;; coordinator-batches-tests.el): a project on the stand-in bd and real git,
;; its flows, merges stood in for, commands that wait until they're told to
;; end, and what the coordinator did.  No tests here.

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

;; ====== COMMANDS ======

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

(defun agent-workspace-test-steps--gone (&rest files)
  "Wait until no process whose id is a line of FILES runs."
  (dolist (pid (seq-mapcat #'agent-workspace-test-steps--lines files))
    (should (agent-workspace-test-steps--wait
             (lambda () (member (alist-get 'state (process-attributes (string-to-number pid))) '(nil "Z")))))))

(defun agent-workspace-test-steps--asked (project)
  "Wait until PROJECT's crew asks something: the question's text."
  (should (agent-workspace-test-steps--wait (lambda () (agent-workspace-questions project))))
  (plist-get (agent-workspace-test-steps--question project) :text))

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

;; ====== THE PACKAGE LOADED AGAIN ======

(defmacro agent-workspace-test-steps-new-version (&rest body)
  "The coordinator's steps loaded again, as a new version, for BODY.
Its functions that a merge's or a command's end calls take other arguments."
  (declare (indent 0))
  `(progn
     (load "agent-workspace-coordinator-steps" nil t)
     (let ((run-over (symbol-function 'agent-workspace--steps-run-over))
           (merge-over (symbol-function 'agent-workspace--steps-merge-over)))
       (cl-letf (((symbol-function 'agent-workspace--steps-run-over)
                  (lambda (ended run) (apply run-over run (mapcar (lambda (key) (plist-get ended key)) '(:works :command :status :output)))))
                 ((symbol-function 'agent-workspace--steps-merge-over)
                  (lambda (over works run) (funcall merge-over run works over)))
                 ((symbol-function 'agent-workspace--steps-ended)
                  (lambda (run ended)
                    (pcase-let (((map :does :works :result :place) ended))
                      ;; By their functions: the compiler knows them as they are.
                      (if (eq does 'run) (funcall (symbol-function 'agent-workspace--steps-run-over) ended run)
                        (funcall (symbol-function 'agent-workspace--steps-merge-over)
                                 (if place (agent-workspace--steps-as-several place result) result) works run))))))
         ,@body))))

(defmacro agent-workspace-test-steps-unreadable (times &rest body)
  "BODY, the next TIMES that a step ends unreadable to a version just loaded."
  (declare (indent 1))
  `(let ((left ,times)
         (ended (symbol-function 'agent-workspace--steps-ended)))
     (cl-letf (((symbol-function 'agent-workspace--steps-ended)
                (lambda (&rest args)
                  (if (< (cl-decf left) 0) (apply ended args)
                    (cl-incf agent-workspace--steps-loads)
                    (signal 'wrong-type-argument '(listp "scripts/publish.sh"))))))
       ,@body)))

(provide 'agent-workspace-coordinator-steps-helper)

;;; agent-workspace-coordinator-steps-helper.el ends here
