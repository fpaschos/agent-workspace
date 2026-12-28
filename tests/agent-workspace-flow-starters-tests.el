;;; agent-workspace-flow-starters-tests.el --- Tests for Agent workspace: starter flows  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-flow-starters.el: the starter flows as they ship, read by
;; Agent workflow (skipped without it); one added to a project, seen and
;; agreed first, nothing replaced unasked, the roles the crew lacks said; the
;; tests of its merge asked; one from before the merge step, still followed;
;; investigate's fix sent to the project's build flow; those a crew file
;; names offered; what each flow's agents are told, their commands run on
;; the stand-in bd.

;;; Code:

(require 'agent-workspace-test-helper)

;; ====== HELPERS ======

(defun agent-workspace-test-flow-starters--agent (project name role)
  "An agent NAME of ROLE in PROJECT's crew (a record: no session)."
  (let ((agent (agent-workspace--make-agent :name name :role role :project project :state 'desk)))
    (puthash project (append (gethash project agent-workspace--crews) (list agent)) agent-workspace--crews)
    agent))

(defmacro agent-workspace-test-flow-starters (answers &rest body)
  "BODY in a new project, `project', the starters as they ship, no agent.
ANSWERS: what the user answers, in order, t or nil to a yes or no, a string
to a choice; one asked more, or fewer, fails.  `asked': the questions, each
with what its window showed, the last first; `offered': what the last
command asked had already; `said': the messages.  The coordinator does no
step: an issue that comes to its merge stays there, for the test to look at."
  (declare (indent 1))
  `(progn
     (skip-unless (and (locate-library "agent-workflow") (locate-library "yaml")
                       ;; One that doesn't know a merge step reads no build flow.
                       (agent-workspace-test-flows-code-steps-p)))
     (let* ((project (file-name-as-directory
                      (file-truename (make-temp-file (agent-workspace-test-tmp-file "flow-starters-") t))))
            (default-directory project)
            (agent-workspace--crews (make-hash-table :test #'equal))
            (agent-workspace--logs (make-hash-table :test #'equal))
            (agent-workspace--roles-cache (make-hash-table :test #'equal))
            (agent-workspace--crew-specs-cache (make-hash-table :test #'equal))
            (agent-workspace--flows-cache (make-hash-table :test #'equal))
            (agent-workspace-agents-talk t)
            (answers ,answers)
            (asked nil)
            (offered nil)
            (said nil))
       (ignore said offered)
       (agent-workspace-test--call "git" "init" "-q")
       (cl-flet ((answer (prompt)
                   (should answers)
                   (push (cons prompt (when-let* ((buffer (get-buffer "*agent-workspace flow*")))
                                        (with-current-buffer buffer (buffer-string))))
                         asked)
                   (pop answers)))
         (cl-letf (((symbol-function 'agent-workspace--steps-soon) #'ignore)
                   ((symbol-function 'y-or-n-p) #'answer)
                   ((symbol-function 'completing-read) (lambda (prompt &rest _) (answer prompt)))
                   ((symbol-function 'read-string)
                    (lambda (prompt &optional initial &rest _) (setq offered initial) (answer prompt)))
                   ((symbol-function 'message)
                    (lambda (format &rest args) (when format (push (apply #'format format args) said)) nil)))
           ,@body))
       (should-not answers))))

(defun agent-workspace-test-flow-starters--text (project name)
  "PROJECT's flow NAME's file's text, or nil."
  (let ((file (expand-file-name (concat ".agent-workspace/flows/" name ".yml") project)))
    (when (file-exists-p file)
      (with-temp-buffer (insert-file-contents file) (buffer-string)))))

(defun agent-workspace-test-flow-starters--shipped (name)
  "The starter flow NAME's text, as it ships."
  (with-temp-buffer
    (insert-file-contents (expand-file-name (concat name ".yml") agent-workspace-starter-flows-directory))
    (buffer-string)))

(defun agent-workspace-test-flow-starters--outcome (project flow job outcome)
  "What OUTCOME of JOB of PROJECT's FLOW does, as read."
  (cdr (assoc outcome (plist-get (agent-workspace--flow-job (cdr (assoc flow (agent-workspace-flows project))) job)
                                 :outcomes))))

(defconst agent-workspace-test-flow-starters--before
  "name: build
description: A change to the project, built, then reviewed and merged by the reviewer.
jobs:
  open:
    role: user
  build:
    needs: open
    role: builder
  review:
    needs: build
    role: reviewer
    outcomes:
      merged: end
      changes: rerun build
"
  "The starter build as it was before the merge step, in a project since.")

(defun agent-workspace-test-flow-starters--put (project text)
  "PROJECT's flow build, TEXT."
  (let ((file (expand-file-name ".agent-workspace/flows/build.yml" project)))
    (make-directory (file-name-directory file) t)
    (write-region text nil file nil 'silent)))

;; ====== AS THEY SHIP ======

(ert-deftest agent-workspace-flow-starters/as-they-ship ()
  "The four read without a problem, with the starter roles alone, each with
its description; the build flows open at the user's step, a fix's."
  (agent-workspace-test-flow-starters nil
    (should (agent-workspace--flows-reader-p))
    (let ((read (agent-workspace--flows-parsed agent-workspace-starter-flows-directory
                                               :roles (mapcar #'car (agent-workspace-roles project)) :project project)))
      (should-not (cdr read))
      (should (equal (sort (mapcar #'car (car read)) #'string<)
                     '("build" "build-alone" "build-with-approval" "investigate")))
      (should (equal (mapcar #'car (agent-workspace-starter-flows))
                     '("build" "build-alone" "build-with-approval" "investigate")))
      (dolist (flow (car read))
        (should (plist-get (cdr flow) :description)))
      ;; Each build flow ends in a merge the coordinator does, untested.
      (dolist (name '("build" "build-alone" "build-with-approval"))
        (ert-info (name)
          (pcase-let ((`(,job . ,spec) (agent-workspace--flow-merge (cdr (assoc name (car read))))))
            (should (equal job "merge"))
            (should (agent-workspace--steps-doer spec))
            (should-not (plist-get spec :suite))
            (should (equal (plist-get spec :outcomes) '(("done" . end) ("failed" rerun "build")))))
          (should (string-match-p agent-workspace--flow-no-suite-regexp
                                  (agent-workspace-test-flow-starters--shipped name)))))
      (should-not (agent-workspace--flow-merge (cdr (assoc "investigate" (car read)))))
      (should (equal (agent-workspace--build-flows (agent-workspace-starter-flows))
                     '(("build" "open") ("build-alone" "open") ("build-with-approval" "open")))))
    ;; None in force by itself.
    (should-not (agent-workspace-flows project))
    (should (string-search "no flow files" (agent-workspace-flows-why-none project)))
    (should-not (agent-workspace--flow-missing project '(:id "p-1" :status open :type "task" :labels ("build"))))))

;; ====== ADDED ======

(ert-deftest agent-workspace-flow-starters/added ()
  "Seen, with the roles the crew has no agent of, then copied as it ships;
there already, as it ships: nothing asked."
  (agent-workspace-test-flow-starters '(t "")
    (agent-workspace-test-flow-starters--agent project "ken" "builder")
    (let ((file (agent-workspace-add-flow "build" project)))
      (should (equal file (expand-file-name ".agent-workspace/flows/build.yml" project))))
    (should (string-search "runs the project's tests" (caar asked)))
    (should (equal (car (nth 1 asked)) "Add the flow build? "))
    (should (string-search (agent-workspace-test-flow-starters--shipped "build") (cdr (nth 1 asked))))
    (should (string-search "The crew has no reviewer: " (cdr (nth 1 asked))))
    (should (string-search "The crew has no reviewer: " (car said)))
    (should-not (get-buffer-window "*agent-workspace flow*"))
    ;; Where it was asked: still the current buffer.
    (should (equal default-directory project))
    (should (equal (agent-workspace-test-flow-starters--text project "build")
                   (agent-workspace-test-flow-starters--shipped "build")))
    (should (equal (mapcar #'car (agent-workspace-flows project)) '("build")))
    (should-not (agent-workspace-flow-problems project))
    (should (agent-workspace-add-flow "build" project))
    (should (string-search "there already, as it ships" (car said)))))

(ert-deftest agent-workspace-flow-starters/declined ()
  "Declined, nothing is written; one there isn't: which there are."
  (agent-workspace-test-flow-starters '(nil)
    (should-not (agent-workspace-add-flow "build" project))
    (should-not (file-exists-p (expand-file-name ".agent-workspace" project)))
    (should (string-search "No starter flow nope: build, build-alone"
                           (cadr (should-error (agent-workspace-add-flow "nope" project) :type 'user-error))))))

(ert-deftest agent-workspace-flow-starters/an-agent-workflow-too-old ()
  "One that can't read the merge step: build refused, saying so and why;
investigate, which has none, still there."
  (agent-workspace-test-flow-starters nil
    (let ((read (agent-workspace--flows-parsed agent-workspace-starter-flows-directory :project nil)))
      (cl-letf (((symbol-function 'agent-workspace--flows-parsed)
                 (lambda (&rest _)
                   (cons (list (assoc "investigate" (car read)))
                         '((error "build.yml:20: uses: not in a flow" "/s/build.yml" 20 "uses: not in a flow"))))))
        (should (equal (mapcar #'car (agent-workspace-starter-flows)) '("investigate")))
        (should (string-search "be read: Agent workflow is too old for it, update it (build.yml:20: uses: not in a flow)"
                               (cadr (should-error (agent-workspace-add-flow "build" project) :type 'user-error))))
        (should (string-search "No starter flow nope: investigate"
                               (cadr (should-error (agent-workspace-add-flow "nope" project) :type 'user-error))))))))

(ert-deftest agent-workspace-flow-starters/never-replaced-unasked ()
  "One of its name that differs, NAME.yaml too: asked, kept on no, replaced
in its own file on yes."
  (dolist (extension '("yml" "yaml"))
    (agent-workspace-test-flow-starters '(nil t "")
      (let ((file (expand-file-name (concat ".agent-workspace/flows/build." extension) project))
            (mine "name: build\ndescription: Mine.\njobs:\n  build:\n    role: builder\n"))
        (make-directory (file-name-directory file) t)
        (write-region mine nil file nil 'silent)
        (cl-flet ((text () (with-temp-buffer (insert-file-contents file) (buffer-string))))
          (should-not (agent-workspace-add-flow "build" project))
          (should (string-search (concat "build." extension " is there already, and differs.  Replace it? ") (caar asked)))
          (should (equal (text) mine))
          (should (equal (agent-workspace-add-flow "build" project) file))
          (should (equal (text) (agent-workspace-test-flow-starters--shipped "build"))))
        (should (= 1 (length (directory-files (file-name-directory file) nil "\\`build\\."))))))))

(ert-deftest agent-workspace-flow-starters/the-tests-of-its-merge ()
  "The command given is the merge's suite as it's read back, whatever is in
it; the rest as it ships.  There already with it: nothing asked.  Changed
since: the file shown has it, and so has the question.  None is asked of a
flow without a merge."
  (dolist (suite '("make test" "true" "tests/run.sh all" "npm test -- --ci # all: 'it' and \"her\"" "- x" "FOO=1 ./t && echo \\1 {a: b}"))
    (ert-info (suite)
      (agent-workspace-test-flow-starters (list t (concat " " suite "\n") t "")
        (agent-workspace-add-flow "build-with-approval" project)
        (should-not offered)
        (should-not (agent-workspace-flow-problems project))
        (cl-flet ((read-back () (plist-get (cdr (agent-workspace--flow-merge
                                                 (cdr (assoc "build-with-approval" (agent-workspace-flows project)))))
                                           :suite)))
          (should (equal (read-back) suite))
          (should-not (string-search "No tests run" (agent-workspace-test-flow-starters--text project "build-with-approval")))
          (agent-workspace-add-flow "build-with-approval" project)
          (should (string-search "there already" (car said)))
          (write-region "# Mine.\n" nil (expand-file-name ".agent-workspace/flows/build-with-approval.yml" project) t 'silent)
          (agent-workspace-add-flow "build-with-approval" project)
          (should (equal offered suite))
          (should (string-search "      suite: " (cdr (nth 1 asked))))
          (should-not (read-back))
          (should (equal (agent-workspace-test-flow-starters--text project "build-with-approval")
                         (agent-workspace-test-flow-starters--shipped "build-with-approval"))))))))

(ert-deftest agent-workspace-flow-starters/the-roles-a-crew-lacks ()
  "An agent asleep counts, one gone home doesn't; the user's steps need none."
  (agent-workspace-test-flow-starters nil
    (let ((flow (lambda (name) (cdr (assoc name (agent-workspace-starter-flows)))))
          (ken (agent-workspace-test-flow-starters--agent project "ken" "builder")))
      (setf (agent-workspace-agent-state ken) 'asleep)
      (should-not (agent-workspace--flow-roles-lacking project (funcall flow "build-alone")))
      (should (equal (agent-workspace--flow-roles-lacking project (funcall flow "build")) '("reviewer")))
      (setf (agent-workspace-agent-state ken) 'home)
      (should (equal (agent-workspace--flow-roles-lacking project (funcall flow "build")) '("builder" "reviewer"))))))

(ert-deftest agent-workspace-flow-starters/without-agent-workflow ()
  "Without it: refused, saying so; a crew's flows neither offered nor
checked."
  (agent-workspace-test-flow-starters nil
    (cl-letf (((symbol-function 'agent-workspace--flows-reader-p) #'ignore))
      (should (string-search "isn't installed"
                             (cadr (should-error (agent-workspace-add-flow "build" project) :type 'user-error))))
      (let ((own (expand-file-name ".agent-workspace/crews/" project)))
        (make-directory own t)
        (write-region "---\ndescription: d\nagents: builder\nflows: nope\n---\n" nil (expand-file-name "duo.md" own) nil 'silent))
      (should-not (agent-workspace-crew-spec-problems project))
      (dolist (name '("full" "duo"))
        (should-not (agent-workspace--crew-flows-offer project (agent-workspace--crew-spec project name)))))))

;; ====== WHERE A FIX GOES ======

(ert-deftest agent-workspace-flow-starters/a-fix-to-the-build-flow ()
  "Investigate, with any of the three build flows: its fix sent to that one,
at open, blocked there."
  (dolist (build '("build" "build-with-approval" "build-alone"))
    (ert-info (build)
      (agent-workspace-test-flow-starters '(t "" t)
        (agent-workspace-add-flow build project)
        (agent-workspace-add-flow "investigate" project)
        (should-not (agent-workspace-flow-problems project))
        (should (equal (agent-workspace-test-flow-starters--outcome project "investigate" "investigate" "fix")
                       `(flow (,build "open"))))
        (should (equal (cdr (assoc "open" (agent-workspace-flow-starts project build)))
                       (list :labels (list (concat "flow:" build) "step:open") :role-labels nil :status "blocked")))
        (let ((told (agent-workspace--flow-told
                     (agent-workspace-test-flow-starters--agent project "ivy" "investigator")
                     '(:id "p-1" :status in_progress :type "bug" :labels ("investigation" "flow:investigate")) nil)))
          (should (string-search (format "an issue at open of the flow %s. Look first" build) told)))))))

(ert-deftest agent-workspace-flow-starters/a-fix-to-one-of-several ()
  "Several build flows: which, asked; one of the project's own too, at its
own first step."
  (agent-workspace-test-flow-starters '(t "" "ticket" t)
    (agent-workspace-add-flow "build" project)
    (write-region (concat "description: A ticket.\njobs:\n  accept:\n    role: user\n"
                          "  design:\n    needs: accept\n    role: designer\n"
                          "  build:\n    needs: design\n    role: builder\n")
                  nil (expand-file-name ".agent-workspace/flows/ticket.yml" project) nil 'silent)
    (agent-workspace-add-flow "investigate" project)
    (should (equal (car (nth 1 asked)) "investigate sends its fix to the flow: "))
    (should (equal (agent-workspace-test-flow-starters--outcome project "investigate" "investigate" "fix")
                   '(flow ("ticket" "accept"))))
    (should-not (agent-workspace-flow-problems project))))

(ert-deftest agent-workspace-flow-starters/a-build-flow-first ()
  "No build flow: one offered first; declined, either way, nothing written."
  (agent-workspace-test-flow-starters '(t "build-alone" t "make test" t)
    (should (agent-workspace-add-flow "investigate" project))
    (should (equal (sort (mapcar #'car (agent-workspace-flows project)) #'string<) '("build-alone" "investigate")))
    (should (equal (agent-workspace-test-flow-starters--outcome project "investigate" "investigate" "fix")
                   '(flow ("build-alone" "open")))))
  (dolist (answers '((nil) (t "build" nil)))
    (agent-workspace-test-flow-starters (copy-sequence answers)
      (should-not (agent-workspace-add-flow "investigate" project))
      (should (string-search "investigate not added" (car said)))
      (should-not (agent-workspace-flows project)))))

;; ====== THOSE A CREW NAMES ======

(ert-deftest agent-workspace-flow-starters/a-crew-s-offered ()
  "Each starter crew's: offered while the project lacks it; one of its name
there, whatever it says: nothing."
  (agent-workspace-test-flow-starters '(t "")
    (should (equal (mapcar (lambda (crew) (plist-get (cdr crew) :flows)) (agent-workspace-crew-specs project))
                   '(("build-alone") ("build") ("build"))))
    (should-not (agent-workspace-crew-spec-problems project))
    (let ((full (agent-workspace--crew-spec project "full")))
      (should (= 1 (length (agent-workspace--crew-flows-offer project full))))
      (should (equal (car (nth 1 asked)) "The crew full works by the flow build.  Add the flow build? "))
      (write-region "jobs: {}\n" nil (expand-file-name ".agent-workspace/flows/build.yml" project) nil 'silent)
      (should-not (agent-workspace--crew-flows-offer project full)))))

(ert-deftest agent-workspace-flow-starters/a-crew-s-unknown ()
  "A crew's flow there isn't: listed with its line, the crew kept; known once
its file is there, read again."
  (agent-workspace-test-flow-starters nil
    (cl-letf (((symbol-function 'display-warning) #'ignore))
      (let ((own (expand-file-name ".agent-workspace/crews/" project)))
        (make-directory own t)
        (write-region "---\ndescription: d\nagents: builder\nflows:\n  - build\n  - ticket\n---\n"
                      nil (expand-file-name "duo.md" own) nil 'silent))
      (let ((problems (agent-workspace-check-roles project)))
        (should (equal (mapcar #'car problems) '(warning)))
        (should (string-search "duo.md:6: flows ticket: no such flow (build, build-alone, build-with-approval, investigate)"
                               (cadr (car problems)))))
      (should (equal (plist-get (agent-workspace--crew-spec project "duo") :flows) '("build" "ticket")))
      (make-directory (expand-file-name ".agent-workspace/flows" project) t)
      (write-region "description: d\njobs:\n  build:\n    role: builder\n" nil
                    (expand-file-name ".agent-workspace/flows/ticket.yml" project) nil 'silent)
      (should-not (agent-workspace-crew-spec-problems project)))))

;; ====== FOLLOWED ======

(defvar agent-workspace-test-flow-starters--minute 0 "The minutes past 9:00 of the last bd command run.")

(defun agent-workspace-test-flow-starters--bd (actor &rest args)
  "Bd run with ARGS as ACTOR, a minute after the one before.
Its history says the second: in one, who did which step isn't told."
  (let ((process-environment
         (append (list (concat "BEADS_ACTOR=" actor)
                       (format-time-string "STAND_IN_BD_NOW=%FT%TZ"
                                           (+ (float-time (date-to-time "2026-12-24T09:00:00Z"))
                                              (* 60 (cl-incf agent-workspace-test-flow-starters--minute)))
                                           t))
                 process-environment)))
    (apply #'agent-workspace-test--call "bd" args)))

(defun agent-workspace-test-flow-starters--follow (agent id outcome)
  "AGENT claims issue ID, and does what it's told for OUTCOME.
Return what it was told."
  (let ((name (agent-workspace-agent-name agent)))
    (agent-workspace-test-flow-starters--bd name "update" id "--claim")
    (let ((told (agent-workspace--issue-prompt-to agent id)))
      (should (string-match (format "^- %s: .*agent-workspace finish %s --outcome %s --notes" (regexp-quote outcome) id outcome)
                            told))
      (let ((reply nil)
            (process-environment
             (cons (format-time-string "STAND_IN_BD_NOW=%FT%TZ"
                                       (+ (float-time (date-to-time "2026-12-24T09:00:00Z"))
                                          (* 60 (cl-incf agent-workspace-test-flow-starters--minute)))
                                       t)
                   process-environment)))
        (agent-workspace-finish agent outcome (lambda (got) (setq reply got)) :id id :notes "...")
        (should (agent-workspace-test-wait-for (lambda () reply)))
        (should (eq (plist-get reply :ok) t)))
      told)))

(defun agent-workspace-test-flow-starters--issue (id)
  "Issue ID now: its status, its assignee, its labels sorted."
  (let ((issue (car (json-parse-string (with-output-to-string
                                         (with-current-buffer standard-output
                                           (call-process "bd" nil t nil "show" id "--json")))
                                       :object-type 'alist :array-type 'list))))
    (list (alist-get 'status issue) (alist-get 'assignee issue) (sort (copy-sequence (alist-get 'labels issue)) #'string<))))

(ert-deftest agent-workspace-flow-starters/built-to-merged ()
  "Full's flow accepted, an issue filed as it says: from the builder to the
reviewers, back once for changes, then approved: at the merge, nobody's, for
the coordinator, the reviewer told to merge nothing."
  (agent-workspace-test-with-stand-in-bd
    (agent-workspace-test-flow-starters '(t "make test")
      (agent-workspace-test-stand-in-bd-init)
      (let ((ken (agent-workspace-test-flow-starters--agent project "ken" "builder"))
            (ada (agent-workspace-test-flow-starters--agent project "ada" "reviewer")))
        (agent-workspace--crew-flows-offer project (agent-workspace--crew-spec project "full"))
        (let ((start (cdr (assoc "build" (agent-workspace-flow-starts project "build")))))
          (should (equal (plist-get start :status) "open"))
          (agent-workspace-test-flow-starters--bd "sam" "create" "--title" "Lexer" "--labels" (string-join (plist-get start :labels) ",")))
        (agent-workspace-test-flow-starters--follow ken "demo-1" "done")
        (should (equal (agent-workspace-test-flow-starters--issue "demo-1") '("open" nil ("flow:build" "review"))))
        (agent-workspace-test-flow-starters--follow ada "demo-1" "changes")
        (should (equal (cons 'labels (last (agent-workspace-test-flow-starters--issue "demo-1")))
                       '(labels ("build" "flow:build"))))
        (agent-workspace-test-flow-starters--follow ken "demo-1" "done")
        (let ((told (agent-workspace-test-flow-starters--follow ada "demo-1" "approved")))
          (should (string-search "\n- approved: on to merge, " told))
          (should (string-search "coordinator" told))
          (should-not (string-search "\n\nmerge, " told))
          (should-not (string-search "\n- merged: " told)))
        (should (equal (agent-workspace-test-flow-starters--issue "demo-1") '("open" nil ("flow:build" "step:merge"))))
        (should (equal (agent-workspace--steps-at project '(:id "demo-1" :labels ("flow:build" "step:merge")))
                       (cons (cdr (assoc "build" (agent-workspace-flows project))) "merge")))))))

(ert-deftest agent-workspace-flow-starters/one-from-before-the-merge-step ()
  "A project's build from before: kept as it is, read without a problem, its
reviewer told to report merged, which closes the issue; the coordinator has
no step in it."
  (agent-workspace-test-with-stand-in-bd
    (agent-workspace-test-flow-starters nil
      (agent-workspace-test-stand-in-bd-init)
      (let ((ada (agent-workspace-test-flow-starters--agent project "ada" "reviewer")))
        (agent-workspace-test-flow-starters--put project agent-workspace-test-flow-starters--before)
        (should-not (agent-workspace--crew-flows-offer project (agent-workspace--crew-spec project "full")))
        (should-not (agent-workspace-flow-problems project))
        (should-not (agent-workspace--steps-p project))
        (agent-workspace-test-flow-starters--bd "sam" "create" "--title" "Lexer" "--labels" "review,flow:build")
        (should (string-search "\n- merged: when nothing is left to do"
                               (agent-workspace-test-flow-starters--follow ada "demo-1" "merged")))
        (should (equal (car (agent-workspace-test-flow-starters--issue "demo-1")) "closed"))
        (should (equal (agent-workspace-test-flow-starters--text project "build")
                       agent-workspace-test-flow-starters--before))))))

(ert-deftest agent-workspace-flow-starters/merged-once-approved ()
  "Build with approval: the reviewer's review leads to the user's step, not
to the merge; approved, it's the coordinator's, and nobody's meanwhile."
  (agent-workspace-test-with-stand-in-bd
    (agent-workspace-test-flow-starters '(t "")
      (agent-workspace-test-stand-in-bd-init)
      (let ((ada (agent-workspace-test-flow-starters--agent project "ada" "reviewer")))
        (agent-workspace-add-flow "build-with-approval" project)
        (agent-workspace-test-flow-starters--bd "sam" "create" "--title" "Lexer" "--labels" "review,flow:build-with-approval,step:review")
        (let ((told (agent-workspace-test-flow-starters--follow ada "demo-1" "ok")))
          (should (string-search "\n- ok: on to approve, the user's step: it waits there for them, no longer yours" told))
          (should-not (string-search "\n\nmerge, your step" told))
          (should (string-search "Do only the work of the step it's at: what's a later step's (the merge, say) waits" told))
          (should-not (string-search "\n- merged: " told)))
        (should (equal (agent-workspace-test-flow-starters--issue "demo-1")
                       '("blocked" nil ("flow:build-with-approval" "review" "step:approve"))))
        ;; Held at the user's step: their answer, then the merge, not its own.
        (agent-workspace-test-flow-starters--bd "sam" "update" "demo-1" "--status" "open")
        (let ((told (agent-workspace-test-flow-starters--follow ada "demo-1" "approved")))
          (should (string-search "\n\napprove, the user's step: ask them which outcome it is" told))
          (should-not (string-search "\n\nmerge, your step" told)))
        (should (equal (agent-workspace-test-flow-starters--issue "demo-1")
                       '("open" nil ("flow:build-with-approval" "step:merge"))))))))

(provide 'agent-workspace-flow-starters-tests)

;;; agent-workspace-flow-starters-tests.el ends here
