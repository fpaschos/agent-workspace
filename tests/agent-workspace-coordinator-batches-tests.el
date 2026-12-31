;;; agent-workspace-coordinator-batches-tests.el --- Tests of a step done once for several issues  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Yorgos S.

;; Author: Yorgos S.  <https://github.com/smyrgeorge>
;; Assisted-by: Claude:claude-opus-5-6
;; URL: https://github.com/smyrgeorge/agent-workspace

;;; Commentary:

;; A flow's command with a batch: (coordinator-batches.el): which issues one
;; run is for, what it's told, one that fails split in halves, one that breaks
;; or is stopped, an issue that leaves it, a restart in the middle, and where
;; it's shown.  On the stand-in bd and real git, its commands real.  Then a
;; merge with a batch:, git's own, Agent workflow's stood in for (its suite
;; too), and once with Agent workflow itself.

;;; Code:

(require 'agent-workspace-coordinator-steps-helper)

(defmacro agent-workspace-test-batches (&rest body)
  "BODY as in `agent-workspace-test-steps-several', its flow's commands batches.
publish holds what the issue changed, for 4 issues at most, check likewise,
for 2; lib and own hold a repository, own for 4 issues; any holds nothing it
says, for 4.  Each notes in ran the ids it's for, then its issue's own
variables, unset if they are.  It ends once the file go is there (it is, at
first): as failed if one of its issues, say demo-1, has a file bad-demo-1,
as broken if one has broken-demo-1."
  (declare (indent 0))
  `(agent-workspace-test-steps-several
     (agent-workspace-test-steps--runs
      project file "ids=$(printf '%s\\n' \"$AGENT_WORKSPACE_BATCH\" | while read -r id branch; do printf '%s ' \"$id\"; done)
echo \"${ids% }|${AGENT_WORKSPACE_ISSUE-unset}|${AGENT_WORKSPACE_BRANCH-unset}\" >> ran; echo $$ >> pids
until [ -e go ]; do sleep 0.05; done
for id in $ids; do
  [ -e broken-$id ] && exit 3
  [ -e bad-$id ] && { echo \"$id is bad\"; exit 1; }
done; exit 0")
     (write-region "" nil "go" nil 'silent)
     (setq flows
           (list (list "ship" :name "ship" :file file
                       :jobs (append (seq-take agent-workspace-test-steps--flow 2)
                                     (mapcar (pcase-lambda (`(,job ,batch . ,holds))
                                               `(,job :name ,job :needs ("review") :kind run :command "scripts/publish.sh"
                                                      ,@(and holds (list :holds holds)) ,@(and batch (list :batch batch))
                                                      :outcomes (("done" . end) ("failed" rerun "build"))))
                                             '(("publish" 4 "changed") ("check" 2 "changed") ("lib" nil "lib")
                                               ("own" 4 "project") ("any" 4)))))))
     (let ((agent-workspace-steps-at-once 5))
       ,@body)))

(defun agent-workspace-test-batches--ran ()
  "The ids each command ran for, in order: (\"demo-1 demo-2\" \"demo-3\")."
  (mapcar (lambda (line) (car (split-string line "|"))) (agent-workspace-test-steps--lines "ran")))

(defun agent-workspace-test-batches--begun (project count)
  "Wait until COUNT commands of PROJECT began, and hold them: they don't end."
  (when (file-exists-p "go") (delete-file "go"))
  (agent-workspace--steps-soon project)
  (should (agent-workspace-test-steps--wait (lambda () (= (length (agent-workspace-test-batches--ran)) count))))
  ;; No other begins.
  (agent-workspace-test-sleep 0.3)
  (should (= (length (agent-workspace-test-batches--ran)) count)))

(defun agent-workspace-test-batches--end (project)
  "The commands of PROJECT end; wait until the coordinator does nothing."
  (write-region "" nil "go" nil 'silent)
  (agent-workspace-test-steps--rest project))

(defun agent-workspace-test-batches--states (&rest ids)
  "The status of each issue of IDS, in one string."
  (mapconcat (lambda (id) (car (agent-workspace-test-steps--now id))) ids " "))

(defun agent-workspace-test-batches--failed ()
  "The issues whose step the log says failed, the first one first."
  (cl-loop for entry in (reverse agent-workspace-test-steps--logged)
           when (equal (plist-get entry :state) "failed") collect (plist-get entry :issue)))

;; ====== WHICH ISSUES ======

(ert-deftest agent-workspace-coordinator-batches/one-run-for-three ()
  "Three issues that wait at one step and changed the same repository: one
run, told of each in the queue's order, with its branch; each moves on, its
notes saying which others it ran with.  Their own variables aren't set, though
Emacs's environment has them."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib" "other") '("demo-3" "lib"))
    (let ((process-environment (append '("AGENT_WORKSPACE_ISSUE=old" "AGENT_WORKSPACE_BRANCH=old") process-environment))
          (told nil)
          (process (symbol-function 'agent-workspace--steps-process)))
      (cl-letf (((symbol-function 'agent-workspace--steps-process)
                 (lambda (project command environment then)
                   (push environment told)
                   (funcall process project command environment then))))
        (agent-workspace-test-steps--look project))
      (should (equal (agent-workspace-test-steps--lines "ran") '("demo-1 demo-2 demo-3|unset|unset")))
      (should (= (length told) 1))
      ;; No branch in the project, nor a label that names lib: none's told.
      (should (member "AGENT_WORKSPACE_BATCH=demo-1 \ndemo-2 \ndemo-3 " (car told))))
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2" "demo-3") "closed closed closed"))
    (should (equal (mapcar (lambda (id) (agent-workspace-test-steps--get id 'close_reason)) '("demo-1" "demo-2" "demo-3"))
                   '("Ran scripts/publish.sh, with demo-2 and demo-3: it passed"
                     "Ran scripts/publish.sh, with demo-1 and demo-3: it passed"
                     "Ran scripts/publish.sh, with demo-1 and demo-2: it passed")))
    ;; One line in the room, one for each in the log.
    (should (agent-workspace-test-steps--said "running scripts/publish.sh, for demo-1, demo-2 and demo-3 together"))
    (should (equal (cl-loop for entry in (reverse agent-workspace-test-steps--logged)
                            when (equal (plist-get entry :state) "started") collect (plist-get entry :issue))
                   '("demo-1" "demo-2" "demo-3")))
    (should-not (agent-workspace-questions project))))

(ert-deftest agent-workspace-coordinator-batches/one-alone ()
  "One issue starts at once, its environment as ever, the batch's line beside."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "own")
    (agent-workspace-test--call "git" "branch" "task/demo-1-own")
    (write-region "#!/bin/sh\necho \"$AGENT_WORKSPACE_ISSUE|$AGENT_WORKSPACE_BRANCH|$AGENT_WORKSPACE_BATCH\" >> ran\n"
                  nil "scripts/publish.sh" nil 'silent)
    (agent-workspace-test-steps--look project)
    (should (equal (agent-workspace-test-steps--lines "ran") '("demo-1|task/demo-1-own|demo-1 task/demo-1-own")))
    (should (equal (agent-workspace-test-steps--get "demo-1" 'close_reason) "Ran scripts/publish.sh: it passed"))))

(ert-deftest agent-workspace-coordinator-batches/which-join ()
  "Not in the batch: an issue of another repository, one at another step, one
that changed none, and one that needs what a step going keeps."
  (agent-workspace-test-batches
    ;; 5 needs other, which 2 has; 6 changed none; 7 is at another step.
    (agent-workspace-test-steps--at-each "publish" "publish" "publish" "publish" "publish" "publish" "check")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "other") '("demo-3" "lib")
                                         '("demo-5" "lib" "other") '("demo-7" "lib") '("demo-4" "other"))
    (agent-workspace-test-batches--begun project 3)
    (should (equal (sort (agent-workspace-test-batches--ran) #'string<) '("demo-1 demo-3" "demo-2 demo-4" "demo-6")))
    (should (equal (agent-workspace-test-steps--waits project)
                   '(("demo-5" ("demo-1" "demo-3" "demo-2" "demo-4")) ("demo-7" ("demo-1" "demo-3")))))
    (agent-workspace-test-batches--end project)
    (should (equal (nthcdr 3 (agent-workspace-test-batches--ran)) '("demo-5" "demo-7")))))

(ert-deftest agent-workspace-coordinator-batches/not-past-one-that-waits ()
  "An issue that needs what an earlier one waits for doesn't join, though the
step's command could take it; nor does one join a run that's going."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "lib" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-3" "lib") '("demo-4" "lib"))
    (agent-workspace-test-batches--begun project 1)
    (should (equal (agent-workspace-test-batches--ran) '("demo-1")))
    (agent-workspace-test-steps--at-each "publish")
    (agent-workspace-test-batches--begun project 1)
    (agent-workspace-test-batches--end project)
    ;; demo-2's step takes one issue: it's told of itself alone.
    (should (equal (agent-workspace-test-batches--ran) '("demo-1" "demo-2" "demo-3 demo-4")))))

(ert-deftest agent-workspace-coordinator-batches/at-most ()
  "No more than batch: says; the rest make the next one.  One place of those
that run at once, whatever its issues."
  (agent-workspace-test-batches
    (let ((agent-workspace-steps-at-once 2))
      (agent-workspace-test-steps--at-each "check" "check" "check" "own" "own" "own")
      (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib"))
      (dolist (id '("demo-4" "demo-5" "demo-6")) (agent-workspace-test--call "git" "branch" (concat "task/" id "-own")))
      (agent-workspace-test-batches--begun project 2)
      (should (equal (sort (agent-workspace-test-batches--ran) #'string<) '("demo-1 demo-2" "demo-4 demo-5 demo-6")))
      (agent-workspace-test-batches--end project)
      (should (equal (nth 2 (agent-workspace-test-batches--ran)) "demo-3")))))

(ert-deftest agent-workspace-coordinator-batches/holds-what-they-all-do ()
  "A batch holds and reads what each of its issues does, till the last is over.
A command that runs alone takes others all the same."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--crew-files project nil "{\"reads\": {\"other\": [\"project\"]}}")
    (agent-workspace-test-steps--at-each "publish" "publish" "own")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib" "other"))
    (agent-workspace-test-batches--begun project 1)
    (let ((run (car (agent-workspace--batch-runs project)))
          (dir (lambda (name) (file-name-as-directory (file-truename (expand-file-name name repositories))))))
      (should (equal (sort (copy-sequence (plist-get run :holds)) #'string<) (list (funcall dir "lib") (funcall dir "other"))))
      (should (equal (plist-get run :reads) (list project))))
    (should (equal (agent-workspace-test-steps--waits project) '(("demo-3" ("demo-1" "demo-2")))))
    (agent-workspace-test-batches--end project)
    (delete-file "ran")
    (agent-workspace-test-steps--at-each "any" "any")
    (agent-workspace-test-steps--changed repositories '("demo-4" "lib") '("demo-5" "lib"))
    (agent-workspace-test-steps--look project)
    (should (equal (agent-workspace-test-batches--ran) '("demo-4 demo-5")))))

(ert-deftest agent-workspace-coordinator-batches/one-leaves-before-it-runs ()
  "An issue moved by hand before the command starts leaves the batch, and the
others run; so does one that changed another repository meanwhile, which
waits its turn.  All but one gone, that one runs alone."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish" "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib") '("demo-4" "lib"))
    (let ((claim (symbol-function 'agent-workspace-coordinator-claim)))
      (cl-letf (((symbol-function 'agent-workspace-coordinator-claim)
                 (lambda (project id &rest args)
                   (pcase id
                     ("demo-1" (agent-workspace-test-steps--bd "sam" "update" id "--remove-label" "step:publish" "--add-label" "build"))
                     ("demo-3" (agent-workspace-test-steps--changed repositories '("demo-3" "other"))))
                   (apply claim project id args))))
        (agent-workspace-test-steps--look project)))
    (should (equal (agent-workspace-test-batches--ran) '("demo-2 demo-4" "demo-3")))
    (should (equal (agent-workspace-test-steps--now "demo-1") '("open" nil ("build" "flow:ship"))))
    (should (equal (agent-workspace-test-batches--states "demo-2" "demo-3" "demo-4") "closed closed closed"))
    ;; Two, one another's as it's claimed.
    (delete-file "ran")
    (agent-workspace-test-steps--at-each "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-5" "lib") '("demo-6" "lib"))
    (let ((claim (symbol-function 'agent-workspace-coordinator-claim)))
      (cl-letf (((symbol-function 'agent-workspace-coordinator-claim)
                 (lambda (project id &rest args)
                   (when (equal id "demo-5") (agent-workspace-test-steps--bd "ada" "update" id "--claim"))
                   (apply claim project id args))))
        (agent-workspace-test-steps--look project)))
    (should (equal (agent-workspace-test-steps--lines "ran") '("demo-6|demo-6|")))
    (should (equal (cadr (agent-workspace-test-steps--now "demo-5")) "ada"))))

;; What each step's command is told, by the step: publish and check hold the
;; same, so only their names tell them apart.
(ert-deftest agent-workspace-coordinator-batches/one-moved-to-another-batch-step ()
  "An issue moved by hand, before the command starts, to another step with a
batch: that holds the same, leaves too, the batch's first issue or a later
one: each gets the command of the step it's at, and is moved on from there."
  (dolist (moved '("demo-1" "demo-2"))
    (agent-workspace-test-batches
      (agent-workspace-test-steps--at-each "publish" "publish")
      (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib"))
      (let ((claim (symbol-function 'agent-workspace-coordinator-claim))
            (process (symbol-function 'agent-workspace--steps-process))
            (told nil))
        (cl-letf (((symbol-function 'agent-workspace-coordinator-claim)
                   (lambda (project id &rest args)
                     (when (equal id moved)
                       (agent-workspace-test-steps--bd "sam" "update" id "--remove-label" "step:publish" "--add-label" "step:check"))
                     (apply claim project id args)))
                  ((symbol-function 'agent-workspace--steps-process)
                   (lambda (project command environment then)
                     (push (seq-filter (lambda (line) (string-match-p "\\`AGENT_WORKSPACE_\\(ISSUE\\|STEP\\)=" line)) environment) told)
                     (funcall process project command environment then))))
          (agent-workspace-test-steps--look project))
        (let ((other (if (equal moved "demo-1") "demo-2" "demo-1")))
          (should (equal (agent-workspace-test-batches--ran) (list other moved)))
          (should (equal (mapcar (lambda (lines) (sort (copy-sequence lines) #'string<)) (reverse told))
                         (list (list (concat "AGENT_WORKSPACE_ISSUE=" other) "AGENT_WORKSPACE_STEP=publish")
                               (list (concat "AGENT_WORKSPACE_ISSUE=" moved) "AGENT_WORKSPACE_STEP=check"))))))
      (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2") "closed closed")))))

;; ====== LABELLED no-batch ======

(defun agent-workspace-test-batches--alone (id)
  "Issue ID labelled no-batch."
  (agent-workspace-test-steps--bd "sam" "update" id "--add-label" "no-batch"))

(ert-deftest agent-workspace-coordinator-batches/no-batch-first ()
  "Labelled no-batch and first, an issue runs alone; those behind go together
after it.  Without the label again, it goes with them."
  (dolist (labelled '(t nil))
    (agent-workspace-test-batches
      (agent-workspace-test-steps--at-each "publish" "publish" "publish")
      (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib"))
      (agent-workspace-test-batches--alone "demo-1")
      (unless labelled (agent-workspace-test-steps--bd "sam" "update" "demo-1" "--remove-label" "no-batch"))
      (agent-workspace-test-steps--look project)
      (should (equal (agent-workspace-test-batches--ran) (if labelled '("demo-1" "demo-2 demo-3") '("demo-1 demo-2 demo-3"))))
      (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2" "demo-3") "closed closed closed")))))

(ert-deftest agent-workspace-coordinator-batches/no-batch-behind ()
  "Labelled no-batch behind one that starts, an issue doesn't join: it runs
alone at its turn, before those behind it."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish" "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib") '("demo-4" "lib"))
    (agent-workspace-test-batches--alone "demo-2")
    (agent-workspace-test-steps--look project)
    (should (equal (agent-workspace-test-batches--ran) '("demo-1" "demo-2" "demo-3 demo-4")))))

(ert-deftest agent-workspace-coordinator-batches/no-batch-since-it-was-queued ()
  "Labelled no-batch while it waits, or as its batch is claimed, an issue runs
alone, and the others without it."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib"))
    (agent-workspace-test-batches--begun project 1)
    (agent-workspace-test-steps--at-each "publish" "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-4" "lib") '("demo-5" "lib") '("demo-6" "lib"))
    ;; Looked for, and waiting: no other begins.
    (agent-workspace-test-batches--begun project 1)
    (agent-workspace-test-batches--alone "demo-4")
    (agent-workspace-test-batches--end project)
    (should (equal (agent-workspace-test-batches--ran) '("demo-1 demo-2 demo-3" "demo-4" "demo-5 demo-6"))))
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib"))
    (let ((claim (symbol-function 'agent-workspace-coordinator-claim)))
      (cl-letf (((symbol-function 'agent-workspace-coordinator-claim)
                 (lambda (project id &rest args)
                   (when (equal id "demo-2") (agent-workspace-test-batches--alone id))
                   (apply claim project id args))))
        (agent-workspace-test-steps--look project)))
    (should (equal (agent-workspace-test-batches--ran) '("demo-1 demo-3" "demo-2")))))

(ert-deftest agent-workspace-coordinator-batches/no-batch-while-it-runs ()
  "Labelled no-batch while its batch runs, an issue stays in it, its runs on
halves too."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib"))
    (write-region "" nil "bad-demo-3" nil 'silent)
    (agent-workspace-test-batches--begun project 1)
    (agent-workspace-test-batches--alone "demo-1")
    (agent-workspace-test-batches--end project)
    (should (equal (agent-workspace-test-batches--ran) '("demo-1 demo-2 demo-3" "demo-1 demo-2" "demo-3")))
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2" "demo-3") "closed closed open"))))

(ert-deftest agent-workspace-coordinator-batches/no-batch-stays ()
  "The label stays on the issue from step to step, and counts at each; one
that fails alone is returned with it."
  (agent-workspace-test-batches
    (setf (alist-get "done" (plist-get (cdr (assoc "publish" (plist-get (cdar flows) :jobs))) :outcomes) nil nil #'equal)
          'continue)
    (setf (plist-get (cdr (assoc "check" (plist-get (cdar flows) :jobs))) :needs) '("publish"))
    (agent-workspace-test-steps--at-each "publish" "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib"))
    (agent-workspace-test-batches--alone "demo-1")
    (agent-workspace-test-batches--alone "demo-3")
    (write-region "" nil "bad-demo-3" nil 'silent)
    (agent-workspace-test-steps--look project)
    (should-not (seq-some (lambda (ran) (string-search " " ran)) (agent-workspace-test-batches--ran)))
    (should (= (seq-count (lambda (ran) (equal ran "demo-1")) (agent-workspace-test-batches--ran)) 2))
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2") "closed closed"))
    (should (member "no-batch" (agent-workspace-test-steps--get "demo-1" 'labels)))
    (should (equal (agent-workspace-test-steps--now "demo-3") '("open" nil ("build" "flow:ship" "no-batch"))))))

;; ====== ONE THAT FAILS ======

(ert-deftest agent-workspace-coordinator-batches/one-bad-of-four ()
  "Four, one of them bad: the first half passes, the second fails and is
halved, and the bad one alone returns to its builder, why in its notes."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish" "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib") '("demo-4" "lib"))
    (write-region "" nil "bad-demo-3" nil 'silent)
    (agent-workspace-test-steps--look project)
    (should (equal (agent-workspace-test-steps--lines "ran")
                   '("demo-1 demo-2 demo-3 demo-4|unset|unset" "demo-1 demo-2|unset|unset" "demo-3 demo-4|unset|unset"
                     "demo-3|demo-3|" "demo-4|demo-4|")))
    (should (equal (agent-workspace-test-steps--now "demo-3") '("open" nil ("build" "flow:ship"))))
    (should (string-match-p "scripts/publish.sh failed: exit status 1\\.\nLog: .*demo-3\\.publish\\.log\n.*\n\ndemo-3 is bad"
                            (agent-workspace-test-steps--get "demo-3" 'notes)))
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2" "demo-4") "closed closed closed"))
    (should (equal (agent-workspace-test-steps--get "demo-1" 'close_reason) "Ran scripts/publish.sh, with demo-2: it passed"))
    (should (equal (agent-workspace-test-batches--failed) '("demo-3")))
    (should (agent-workspace-test-steps--said
             "demo-1, demo-2, demo-3 and demo-4 failed together at publish: scripts/publish.sh: exit status 1. It runs again for demo-1 and demo-2, then for demo-3 and demo-4"))
    (should (agent-workspace-test-steps--said "running scripts/publish.sh again, for demo-3 and demo-4 together"))
    (should-not (agent-workspace-questions project))))

(ert-deftest agent-workspace-coordinator-batches/failed-once ()
  "A batch that fails once, its halves passing: none returned, no failure.
What it holds is kept until the last half ends."
  (agent-workspace-test-batches
    (write-region (concat "#!/bin/sh\necho \"$AGENT_WORKSPACE_BATCH\" | cut -d' ' -f1 | tr '\\n' ' ' >> ran; echo >> ran\n"
                          "[ -e flaky ] || { touch flaky; exit 1; }\n"
                          "case $AGENT_WORKSPACE_ISSUE in demo-3) until [ -e last ]; do sleep 0.05; done; esac\n")
                  nil "scripts/publish.sh" nil 'silent)
    (agent-workspace-test-steps--at-each "publish" "publish" "publish" "lib")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib"))
    (agent-workspace--steps-soon project)
    ;; The first half has moved on while the second runs.
    (should (agent-workspace-test-steps--wait
             (lambda () (and (equal (agent-workspace-test-steps--going project) '("demo-3"))
                             (equal (agent-workspace-test-batches--states "demo-1" "demo-2") "closed closed")))))
    (should (equal (agent-workspace-test-batches--states "demo-3" "demo-4") "in_progress open"))
    (write-region "" nil "last" nil 'silent)
    (agent-workspace-test-steps--rest project)
    (should (equal (mapcar #'string-trim (agent-workspace-test-steps--lines "ran"))
                   '("demo-1 demo-2 demo-3" "demo-1 demo-2" "demo-3" "demo-4")))
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2" "demo-3" "demo-4") "closed closed closed closed"))
    (should-not (agent-workspace-test-batches--failed))
    (should-not (agent-workspace-questions project))))

(ert-deftest agent-workspace-coordinator-batches/moved-between-two-runs ()
  "An issue moved by hand while the other half ran: the command isn't run
again for it."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib"))
    (write-region "" nil "bad-demo-1" nil 'silent)
    (let ((process (symbol-function 'agent-workspace--steps-process)))
      (cl-letf (((symbol-function 'agent-workspace--steps-process)
                 (lambda (project command environment then)
                   (when (member "AGENT_WORKSPACE_ISSUE=demo-1" environment)
                     (agent-workspace-test-steps--bd "sam" "update" "demo-2" "--status" "open" "--assignee" ""
                                                     "--remove-label" "step:publish" "--add-label" "build"))
                   (funcall process project command environment then))))
        (agent-workspace-test-steps--look project)))
    (should (equal (agent-workspace-test-batches--ran) '("demo-1 demo-2" "demo-1")))
    (should (equal (agent-workspace-test-steps--now "demo-2") '("open" nil ("build" "flow:ship"))))))

(ert-deftest agent-workspace-coordinator-batches/moved-between-two-runs-to-another-flow ()
  "An issue moved by hand while the other half ran, to another flow's step of
the same name: it's that flow's command that runs for it."
  (agent-workspace-test-batches
    (let* ((flow (cdar flows))
           (jobs (mapcar (lambda (job)
                           (if (equal (car job) "publish")
                               (cons "publish" (plist-put (copy-sequence (cdr job)) :command "scripts/publish.sh other"))
                             job))
                         (plist-get flow :jobs)))
           (process (symbol-function 'agent-workspace--steps-process))
           (commands nil))
      (setq flows (append flows (list (cons "other" (plist-put (plist-put (copy-sequence flow) :name "other") :jobs jobs)))))
      (agent-workspace-test-steps--at-each "publish" "publish")
      (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib"))
      (write-region "" nil "bad-demo-1" nil 'silent)
      (cl-letf (((symbol-function 'agent-workspace--steps-process)
                 (lambda (project command environment then)
                   (push command commands)
                   (when (member "AGENT_WORKSPACE_ISSUE=demo-1" environment)
                     (agent-workspace-test-steps--bd "sam" "update" "demo-2" "--remove-label" "flow:ship" "--add-label" "flow:other"))
                   (funcall process project command environment then))))
        (agent-workspace-test-steps--look project))
      (should (equal (agent-workspace-test-batches--ran) '("demo-1 demo-2" "demo-1" "demo-2")))
      (should (equal (reverse commands) '("scripts/publish.sh" "scripts/publish.sh" "scripts/publish.sh other")))
      (should (equal (agent-workspace-test-batches--states "demo-2") "closed")))))

;; ====== YOU'RE ASKED ======

(ert-deftest agent-workspace-coordinator-batches/broken-asks-once ()
  "A broken command asks once, naming each issue; Try again runs it for all,
Leave it to me leaves them all to you.  One moved meanwhile is dropped."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib"))
    (write-region "" nil "broken-demo-2" nil 'silent)
    (agent-workspace-test-steps--look project)
    (let ((question (agent-workspace-test-steps--question project)))
      (should (string-prefix-p "demo-1 (Publish), demo-2 (Publish) and demo-3 (Publish), at publish: scripts/publish.sh broke: exit status 3."
                               (plist-get question :text)))
      (should (equal (plist-get question :issues) '("demo-1" "demo-2" "demo-3")))
      (should (equal (plist-get question :issue) "demo-1")))
    (should (equal (agent-workspace-test-steps--labels project) '("Try again" "Leave it to me")))
    ;; It isn't looked at again before you answer.
    (agent-workspace-test-steps--look project)
    (should (equal (agent-workspace-test-batches--ran) '("demo-1 demo-2 demo-3")))
    (should-not (agent-workspace-test-steps--answer project "Try again"))
    (should (agent-workspace-test-steps--wait (lambda () (agent-workspace-questions project))))
    (agent-workspace-test-steps--rest project)
    (should (= (length (agent-workspace-test-batches--ran)) 2))
    (should (= (length (split-string (cadr (agent-workspace-test-batches--ran)) " ")) 3))
    (agent-workspace-test-steps--bd "sam" "update" "demo-1" "--status" "open" "--assignee" "" "--remove-label" "step:publish"
                                    "--add-label" "build")
    (agent-workspace-test-steps--look project)
    (should (equal (sort (copy-sequence (plist-get (agent-workspace-test-steps--question project) :issues)) #'string<)
                   '("demo-2" "demo-3")))
    (should-not (agent-workspace-test-steps--answer project "Leave it to me"))
    (agent-workspace-test-steps--rest project)
    (should-not (agent-workspace-questions project))
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2" "demo-3") "open blocked blocked"))
    (should (string-search "Left to the user, at publish: scripts/publish.sh broke" (agent-workspace-test-steps--get "demo-3" 'notes)))
    (should-not (agent-workspace-test-batches--failed))))

(ert-deftest agent-workspace-coordinator-batches/broken-in-a-half ()
  "A half that breaks asks once about it and those still to run, not about
those that passed."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish" "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib") '("demo-4" "lib"))
    (write-region (concat "#!/bin/sh\necho x >> ran\ncase $(wc -l < ran | tr -d ' ') in 1|3) exit 1;; 2) exit 0;; *) exit 3;; esac\n")
                  nil "scripts/publish.sh" nil 'silent)
    (agent-workspace-test-steps--look project)
    (should (equal (plist-get (agent-workspace-test-steps--question project) :issues) '("demo-3" "demo-4")))
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2" "demo-3" "demo-4")
                   "closed closed in_progress in_progress"))
    (should-not (agent-workspace-test-batches--failed))))

(ert-deftest agent-workspace-coordinator-batches/not-trusted-asks-once ()
  "A flow's file not trusted yet: asked once for all, then run for all."
  (agent-workspace-test-batches
    (let ((agent-ui-trust-file (agent-workspace-test-tmp-file "batches-trust.eld"))
          (agent-workspace-test-steps--trusted nil))
      (when (file-exists-p agent-ui-trust-file) (delete-file agent-ui-trust-file))
      (agent-workspace-test-steps--at-each "publish" "publish")
      (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib"))
      (agent-workspace-test-steps--look project)
      (should-not (agent-workspace-test-batches--ran))
      (should (string-prefix-p "demo-1 (Publish) and demo-2 (Publish), at publish: it runs a command that you haven't let run yet"
                               (plist-get (agent-workspace-test-steps--question project) :text)))
      (should-not (agent-workspace-test-steps--answer project "Run it"))
      (should (agent-workspace-test-steps--wait
               (lambda () (equal (agent-workspace-test-batches--states "demo-1" "demo-2") "closed closed"))))
      (agent-workspace-test-steps--rest project)
      (should (= (length (agent-workspace-test-batches--ran)) 1)))))

(ert-deftest agent-workspace-coordinator-batches/stopped ()
  "S on any issue of a batch, confirmed, stops it for all, whom it names:
you're asked once, and each is still at its step."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib"))
    (agent-workspace-test-batches--begun project 1)
    (let ((asked nil))
      (cl-letf (((symbol-function 'agent-workspace--flow-move-here) (lambda () (cons project "demo-2")))
                ((symbol-function 'y-or-n-p) (lambda (text) (setq asked text) t)))
        (agent-workspace-flow-stop))
      (should (string-prefix-p "Stop demo-1, demo-2 and demo-3 at publish, running for " asked)))
    (agent-workspace-test-steps--rest project)
    (agent-workspace-test-steps--gone "pids")
    (let ((question (agent-workspace-test-steps--question project)))
      (should (string-search "at publish: scripts/publish.sh was stopped after <1m." (plist-get question :text)))
      (should (equal (plist-get question :issues) '("demo-1" "demo-2" "demo-3"))))
    (dolist (id '("demo-1" "demo-2" "demo-3"))
      (should (equal (agent-workspace-test-steps--now id) '("in_progress" "coordinator" ("flow:ship" "step:publish")))))
    (should-not (agent-workspace-test-batches--failed))))

(ert-deftest agent-workspace-coordinator-batches/stopped-between-two-runs ()
  "Stopped after it failed, before it runs again: it doesn't, and you're asked
once about all of them."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib"))
    (write-region "" nil "bad-demo-1" nil 'silent)
    (let ((look (symbol-function 'agent-workspace--batch-look)))
      (cl-letf (((symbol-function 'agent-workspace--batch-look)
                 (lambda (run works then)
                   (unless (plist-get run :stopped) (should-not (agent-workspace--steps-stop run)))
                   (funcall look run works then))))
        (agent-workspace-test-steps--look project)))
    (should (equal (agent-workspace-test-batches--ran) '("demo-1 demo-2")))
    (let ((question (agent-workspace-test-steps--question project)))
      (should (string-search "scripts/publish.sh was stopped after <1m, before it ran again" (plist-get question :text)))
      (should (equal (plist-get question :issues) '("demo-1" "demo-2"))))
    (should-not (agent-workspace-test-batches--failed))))

(ert-deftest agent-workspace-coordinator-batches/too-long-asks-once ()
  "One that takes long asks once for all; Stop it stops it, though it fails
just as it's told to: it isn't run again in halves."
  (agent-workspace-test-batches
    (write-region "#!/bin/sh\necho x >> ran\nuntil [ -e go ]; do sleep 0.05; done; exit 1\n" nil "scripts/publish.sh" nil 'silent)
    (let ((agent-workspace-step-limit 0.003))
      (agent-workspace-test-steps--at-each "publish" "publish")
      (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib"))
      (delete-file "go")
      (agent-workspace--steps-soon project)
      (should (string-prefix-p "demo-1 (Publish) and demo-2 (Publish), at publish: it has run for <1m, and the steps that need lib wait."
                               (agent-workspace-test-steps--asked project)))
      ;; It ends by itself as it's stopped.
      (plist-put (car (agent-workspace--batch-runs project)) :stop
                 (lambda () (write-region "" nil "go" nil 'silent) t))
      (should-not (agent-workspace-test-steps--answer project "Stop it")))
    (agent-workspace-test-steps--rest project)
    (should (string-search "was stopped after" (agent-workspace-test-steps--asked project)))
    (should (= (length (agent-workspace-test-steps--lines "ran")) 1))
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2") "in_progress in_progress"))))

(ert-deftest agent-workspace-coordinator-batches/restarted-in-the-middle ()
  "Emacs stopped in the middle of a batch: each issue is the coordinator's
still, at its step, and the command runs again for all as the crew starts."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib"))
    (agent-workspace-test-batches--begun project 1)
    (agent-workspace--steps-closing-h project)
    (agent-workspace-test-steps--gone "pids")
    (should-not (agent-workspace-steps-going project))
    (dolist (id '("demo-1" "demo-2" "demo-3"))
      (should (equal (agent-workspace-test-steps--now id) '("in_progress" "coordinator" ("flow:ship" "step:publish")))))
    (write-region "" nil "go" nil 'silent)
    (agent-workspace--steps-changed-h ken 'created)
    (agent-workspace-test-steps--rest project)
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2" "demo-3") "closed closed closed"))
    (should (equal (sort (split-string (cadr (agent-workspace-test-batches--ran)) " ") #'string<) '("demo-1" "demo-2" "demo-3")))
    (should-not (agent-workspace-questions project))
    (agent-workspace--beads-unwatch project)))

(ert-deftest agent-workspace-coordinator-batches/on-another-machine ()
  "At a step with a runs-on:, its variable goes along; an issue's own only when
the run is for one."
  (agent-workspace-test-batches
    (setq flows (copy-tree flows))
    (nconc (cdr (assoc "publish" (plist-get (cdar flows) :jobs))) (list :runs-on "heavy"))
    (let* ((asked nil)
           (agent-workspace-runs-on-function (lambda (command _label _project variables) (push variables asked) command)))
      (agent-workspace-test-steps--at-each "publish" "publish")
      (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib"))
      (write-region "" nil "bad-demo-2" nil 'silent)
      (agent-workspace-test-steps--look project)
      (should (equal (reverse asked)
                     '(("AGENT_WORKSPACE_BATCH" "AGENT_WORKSPACE_STEP")
                       ("AGENT_WORKSPACE_ISSUE" "AGENT_WORKSPACE_BRANCH" "AGENT_WORKSPACE_BATCH" "AGENT_WORKSPACE_STEP")
                       ("AGENT_WORKSPACE_ISSUE" "AGENT_WORKSPACE_BRANCH" "AGENT_WORKSPACE_BATCH" "AGENT_WORKSPACE_STEP"))))
      (should (agent-workspace-test-steps--said "running scripts/publish.sh on heavy, for demo-1 and demo-2 together")))))

;; ====== SHOWN ======

(ert-deftest agent-workspace-coordinator-batches/shown-together ()
  "While it runs: each issue in progress, saying which it runs with, in the
flow's pane and the issue list; the coordinator's lane counts them, and says
on hover what each repository has, and what waits for it."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish" "publish" "lib" "own")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib"))
    (agent-workspace-test-batches--begun project 2)
    (should (equal (mapcar (lambda (step) (list (plist-get step :id) (plist-get step :with))) (agent-workspace-steps-going project))
                   '(("demo-1" ("demo-2" "demo-3")) ("demo-2" ("demo-1" "demo-3")) ("demo-3" ("demo-1" "demo-2")) ("demo-5" nil))))
    ;; What runs, a batch once.
    (should (equal (mapcar (lambda (run) (mapcar (lambda (key) (plist-get run key)) '(:job :does :issues :now :failed :halves :again)))
                           (agent-workspace-steps-runs project))
                   '(("publish" run ("demo-1" "demo-2" "demo-3") ("demo-1" "demo-2" "demo-3") nil nil nil)
                     ("own" run ("demo-5") ("demo-5") nil nil nil))))
    (let ((list (agent-workspace-test-steps--list project)))
      (should (member "  > automatic 4" list))
      (should (seq-some (lambda (line) (string-match-p "demo-1 Publish .*with demo-2 demo-3" line)) list))
      (should (seq-some (lambda (line) (string-match-p "demo-5 Own\\'" line)) list)))
    (cl-letf (((symbol-function 'agent-workspace-issues-data)
               (lambda (_) (list :prefix "demo-" :ready (mapcar #'agent-workspace--issue (agent-workspace-test-steps--json "ready"))))))
      (pcase-let ((`(,glyph ,_ ,words ,hover) (agent-workspace--coordinator-now project 40)))
        (should (eq glyph 'working))
        (should (equal words "3 at publish, 5 at own"))
        (should (equal hover (format "lib: 1, 2, 3 at publish; 4 waits\n%s: 5 at own"
                                     (file-name-nondirectory (directory-file-name project)))))))
    (agent-workspace-test-batches--end project)))

(ert-deftest agent-workspace-coordinator-batches/a-split-kept-until-its-last-half ()
  "A batch that failed says of how many issues, and the halves still to run,
until its last half is over, a half that fails in its turn too."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish" "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib") '("demo-4" "lib"))
    (write-region "" nil "bad-demo-1" nil 'silent)
    (let ((seen nil) (changed 0)
          (go (symbol-function 'agent-workspace--steps-run-go))
          (tell (symbol-function 'agent-workspace--coordinator-changed)))
      (cl-letf (((symbol-function 'agent-workspace--steps-run-go)
                 (lambda (run &rest args)
                   (let ((its (car (agent-workspace-steps-runs project))))
                     (push (mapcar (lambda (key) (plist-get its key)) '(:now :failed :halves)) seen))
                   (apply go run args)))
                ((symbol-function 'agent-workspace--coordinator-changed)
                 (lambda (project) (cl-incf changed) (funcall tell project))))
        (agent-workspace-test-steps--look project))
      (should (equal (reverse seen)
                     '((("demo-1" "demo-2" "demo-3" "demo-4") nil nil)
                       (("demo-1" "demo-2") 4 (("demo-3" "demo-4")))
                       (("demo-1") 4 (("demo-2") ("demo-3" "demo-4")))
                       (("demo-2") 4 (("demo-3" "demo-4")))
                       (("demo-3" "demo-4") 4 nil))))
      (should (> changed 4)))
    (should-not (agent-workspace-steps-runs project))
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2" "demo-3" "demo-4") "open closed closed closed"))))

(ert-deftest agent-workspace-coordinator-batches/its-failure-over-before-it-is ()
  "Its last half over, the failure isn't said any more, though an issue of it
is being moved on, or another runs again after them."
  (let* ((work (lambda (id) (list :project "/p/" :id id :job "merge" :since 1.0 :does 'merge)))
         (works (mapcar work '("a" "b" "c")))
         (batch (list :project "/p/" :works works :halves (list (list (nth 1 works)) (list (nth 2 works)))
                      :failed (seq-take works 2) :holds '("/p/")))
         (now (lambda () (mapcar (lambda (key) (plist-get (agent-workspace--batch-going batch) key))
                                 '(:issues :now :failed :halves :again)))))
    (cl-letf (((symbol-function 'agent-workspace--steps-get) (lambda (_ key) (and (eq key :works) works))))
      (should (equal (funcall now) '(("a" "b" "c") ("b") 2 nil ("c"))))
      (plist-put batch :halves (cdr (plist-get batch :halves)))
      (should (equal (funcall now) '(("a" "b" "c") ("c") nil nil nil)))
      (plist-put batch :halves nil)
      (should (equal (funcall now) '(("a" "b" "c") ("a" "b" "c") nil nil nil))))))

(ert-deftest agent-workspace-coordinator-batches/its-row-s-others ()
  "The others in an issue's row: two at most, then how many more."
  (should (equal (substring-no-properties (agent-workspace--issue-with '("demo-2") "demo-")) "with 2"))
  (let ((with (agent-workspace--issue-with '("demo-2" "demo-3" "demo-4" "demo-5") "demo-")))
    (should (equal (substring-no-properties with) "with 2 3 +2"))
    (should (string-search "demo-4, demo-5" (get-text-property 0 'help-echo with)))))

;; ====== THE PACKAGE LOADED AGAIN ======

(ert-deftest agent-workspace-coordinator-batches/loaded-again-as-it-runs ()
  "A new version loaded as a batch's command runs: those at fault return, the
others are done, halved as ever, and nobody is asked."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib") '("demo-3" "lib"))
    (write-region "" nil "bad-demo-2" nil 'silent)
    (agent-workspace-test-batches--begun project 1)
    (agent-workspace-test-steps-new-version
      (agent-workspace-test-batches--end project))
    (should (equal (agent-workspace-test-batches--ran) '("demo-1 demo-2 demo-3" "demo-1 demo-2" "demo-1" "demo-2" "demo-3")))
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2" "demo-3") "closed open closed"))
    (should-not (agent-workspace-questions project))))

(ert-deftest agent-workspace-coordinator-batches/loaded-again-its-end-unreadable ()
  "What the new version can't read of a batch: all of it runs again, once,
then you're asked once about all."
  (agent-workspace-test-batches
    (agent-workspace-test-steps--at-each "publish" "publish")
    (agent-workspace-test-steps--changed repositories '("demo-1" "lib") '("demo-2" "lib"))
    (agent-workspace-test-steps-unreadable 2
      (agent-workspace-test-steps--look project)
      (let ((question (agent-workspace-test-steps--question project)))
        (should (string-search ", at publish: agent-workspace was loaded again while it ran" (plist-get question :text)))
        (should (equal (sort (copy-sequence (plist-get question :issues)) #'string<) '("demo-1" "demo-2"))))
      ;; The coordinator's own come as bd lists them: the newest first.
      (should (equal (agent-workspace-test-batches--ran) '("demo-1 demo-2" "demo-2 demo-1")))
      (should-not (agent-workspace-test-steps--answer project "Try again"))
      (agent-workspace-test-steps--rest project))
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2") "closed closed"))))

;; ====== A MERGE ======

(defvar agent-workspace-test-merges--suites nil "The branches each suite ran for, the last run first.")
(defvar agent-workspace-test-merges--bad nil "The branches whose suite fails.")

(defun agent-workspace-test-merges--try (project branches)
  "What `agent-workflow-merge-batch' does with BRANCHES of PROJECT: its result.
Made in its checkout, taken back if it isn't to land.  Its suite fails for
those in `agent-workspace-test-merges--bad'."
  (let* ((default-directory project)
         (git (lambda (&rest args) (cdr (apply #'agent-workspace-test-steps--git args))))
         (from (funcall git "rev-parse" "main"))
         (made nil)
         (own (mapcar (lambda (branch)
                        (cond ((eql 0 (car (agent-workspace-test-steps--git "merge-base" "--is-ancestor" branch from))) '(:result nothing))
                              ((eql 0 (car (agent-workspace-test-steps--git "merge" "-q" "--no-ff" "--no-edit" branch)))
                               (push branch made)
                               (list :result 'merged :commit (funcall git "rev-parse" "HEAD")))
                              (t (prog1 (list :result 'conflict :with (reverse made)
                                              :files (split-string (funcall git "diff" "--name-only" "--diff-filter=U") "\n" t))
                                   (funcall git "merge" "--abort")))))
                      branches))
         (cannot (seq-find (lambda (one) (eq (plist-get one :result) 'conflict)) own))
         (whole (cond (cannot (append cannot '(:branch "one")))
                      ((not made) '(:result nothing))
                      ((progn (push (reverse made) agent-workspace-test-merges--suites)
                              (seq-intersection made agent-workspace-test-merges--bad))
                       '(:result suite-failed :status 1 :output "bad\n"))
                      (t (list :result 'merged :commit (funcall git "rev-parse" "HEAD"))))))
    (unless (eq (plist-get whole :result) 'merged) (funcall git "reset" "-q" "--hard" from))
    (append whole
            (list :into "main"
                  :merges (cl-mapcar (lambda (branch one)
                                       (append (if (and (eq (plist-get one :result) 'merged) (not (eq (plist-get whole :result) 'merged)))
                                                   '(:result held :why "nothing was merged")
                                                 one)
                                               (list :branch branch :into "main")))
                                     branches own)))))

(defmacro agent-workspace-test-merges (&rest body)
  "BODY as in `agent-workspace-test-steps', its flow's merge for 4 issues.
A merge asked for is in `agent-workspace-test-steps--merges', its branches
first, a name alone for one issue's.  `agent-workspace-test-steps--results':
what the next answer, instead of what git makes of them."
  (declare (indent 0))
  `(agent-workspace-test-steps
     (let ((agent-workspace-test-merges--suites nil)
           (agent-workspace-test-merges--bad nil))
       (setq flows (copy-tree flows))
       (nconc (cdr (assoc "merge" (plist-get (cdar flows) :jobs))) (list :batch 4))
       (cl-flet ((answer (asked branches callback)
                   (push asked agent-workspace-test-steps--merges)
                   (let ((result (pop agent-workspace-test-steps--results)))
                     (if (eq result 'hold) (push callback agent-workspace-test-steps--held)
                       (run-at-time 0 nil (lambda () (funcall callback (or result (agent-workspace-test-merges--try project branches)))))))
                   'merging))
         (cl-letf (((symbol-function 'agent-workflow-merge-batch)
                    (lambda (_project branches callback &rest keys)
                      (let ((names (mapcar (lambda (branch) (plist-get branch :branch)) branches)))
                        (answer (cons names (append (list :branches branches) keys)) names callback))))
                   ((symbol-function 'agent-workflow-merge-branch)
                    (lambda (_project branch callback &rest keys)
                      (answer (cons branch keys) (list branch)
                              (lambda (result)
                                ;; Its own, as one merge answers.
                                (funcall callback (if (memq (plist-get result :result) '(suite-failed stopped)) result
                                                    (or (car (plist-get result :merges)) result))))))))
           ,@body)))))

(defun agent-workspace-test-merges--asked ()
  "The branches of each merge asked for, in order, by their issues' numbers.
\((1 2) 3): demo-1's and demo-2's together, then demo-3's alone."
  (let ((number (lambda (branch) (string-to-number (nth 1 (split-string branch "-"))))))
    (mapcar (lambda (asked) (if (consp (car asked)) (mapcar number (car asked)) (funcall number (car asked))))
            (reverse agent-workspace-test-steps--merges))))

(defun agent-workspace-test-merges--parents ()
  "The second parent of each merge of main, the first merge first."
  (split-string (cdr (agent-workspace-test-steps--git "log" "--first-parent" "--merges" "--reverse" "--format=%P" "main")) "\n" t))

(ert-deftest agent-workspace-coordinator-batches/merged-together ()
  "Three with something to merge: one run of the suite, a merge commit each,
its own in each one's notes, and the branches gone.  One with nothing to
merge isn't among them: it passes by itself."
  (agent-workspace-test-merges
    (agent-workspace-test-steps--bd "sam" "create" "--title" "None" "--labels" "flow:ship,step:merge")
    (dolist (name '("a" "b" "c")) (agent-workspace-test-steps--approved name (concat name ".el") "new\n"))
    (let ((tips (mapcar (lambda (branch) (cdr (agent-workspace-test-steps--git "rev-parse" branch)))
                        '("task/demo-2-a" "task/demo-3-b" "task/demo-4-c"))))
      (agent-workspace-test-steps--look project)
      (should (equal (agent-workspace-test-merges--asked) '((2 3 4))))
      (should (= (length agent-workspace-test-merges--suites) 1))
      (should (equal (mapcar (lambda (parents) (nth 1 (split-string parents " "))) (agent-workspace-test-merges--parents)) tips)))
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2" "demo-3" "demo-4") "closed closed closed closed"))
    (should (equal (agent-workspace-test-steps--get "demo-1" 'close_reason) "demo-1 has no branch: nothing to merge"))
    (let ((commits (split-string (cdr (agent-workspace-test-steps--git "log" "--first-parent" "--merges" "--reverse" "--format=%H" "main")) "\n")))
      (should (equal (mapcar (lambda (id) (agent-workspace-test-steps--get id 'close_reason)) '("demo-2" "demo-3" "demo-4"))
                     (cl-mapcar (lambda (branch commit others) (format "Merged %s into main (%s), with %s" branch (substring commit 0 10) others))
                                '("task/demo-2-a" "task/demo-3-b" "task/demo-4-c") commits
                                '("demo-3 and demo-4" "demo-2 and demo-4" "demo-2 and demo-3")))))
    (let ((keys (cdar agent-workspace-test-steps--merges)))
      (should (equal (plist-get keys :suite) "make test"))
      (should (equal (mapcar (lambda (branch) (plist-get branch :name)) (plist-get keys :branches)) '("demo-2" "demo-3" "demo-4"))))
    (should (agent-workspace-test-steps--said "merging task/demo-2-a, task/demo-3-b, task/demo-4-c, for demo-2, demo-3 and demo-4 together, once this passes: make test"))
    (should (agent-workspace-test-steps--wait (lambda () (not (agent-workspace-test-steps--branches)))))
    (should-not (agent-workspace-questions project))))

(ert-deftest agent-workspace-coordinator-batches/merge-no-batch ()
  "Labelled no-batch, an issue merges alone at its turn: first, then those
behind it together; or behind one that starts, which it doesn't join."
  (pcase-dolist (`(,id . ,asked) '(("demo-1" 1 (2 3)) ("demo-2" 1 2 3)))
    (agent-workspace-test-merges
      (dolist (name '("a" "b" "c")) (agent-workspace-test-steps--approved name (concat name ".el") "new\n"))
      (agent-workspace-test-batches--alone id)
      (agent-workspace-test-steps--look project)
      (should (equal (agent-workspace-test-merges--asked) asked))
      (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2" "demo-3") "closed closed closed"))
      (should (member "no-batch" (agent-workspace-test-steps--get id 'labels))))))

(ert-deftest agent-workspace-coordinator-batches/merge-halved ()
  "A suite that fails for several is halved: the one at fault alone returns."
  (agent-workspace-test-merges
    (dolist (name '("a" "b" "c")) (agent-workspace-test-steps--approved name (concat name ".el") "new\n"))
    (setq agent-workspace-test-merges--bad '("task/demo-2-b"))
    (agent-workspace-test-steps--look project)
    (should (equal (agent-workspace-test-merges--asked) '((1 2 3) (1 2) 1 2 3)))
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-3") "closed closed"))
    (should (equal (agent-workspace-test-steps--now "demo-2") '("open" nil ("build" "flow:ship"))))
    (should (string-search "task/demo-2-b merged with main doesn't pass make test: exit status 1. Nothing was merged."
                           (agent-workspace-test-steps--get "demo-2" 'notes)))
    (should (equal (agent-workspace-test-batches--failed) '("demo-2")))
    (should (= (length (agent-workspace-test-merges--parents)) 2))
    (should (agent-workspace-test-steps--said
             "demo-1, demo-2 and demo-3 failed together at merge: make test: exit status 1. It runs again for demo-1 and demo-2, then for demo-3"))
    (should (agent-workspace-test-steps--said "merging task/demo-3-c again, for demo-3, once this passes: make test"))))

(ert-deftest agent-workspace-coordinator-batches/loaded-again-as-they-merge ()
  "A new version loaded as several are merged: merged, or halved, as ever."
  (agent-workspace-test-merges
    (dolist (name '("a" "b")) (agent-workspace-test-steps--approved name (concat name ".el") "new\n"))
    (setq agent-workspace-test-merges--bad '("task/demo-2-b")
          agent-workspace-test-steps--results '(hold))
    (agent-workspace--steps-soon project)
    (should (agent-workspace-test-steps--wait (lambda () agent-workspace-test-steps--held)))
    (agent-workspace-test-steps-new-version
      (funcall (car agent-workspace-test-steps--held)
               (agent-workspace-test-merges--try project '("task/demo-1-a" "task/demo-2-b")))
      (agent-workspace-test-steps--rest project))
    (should (equal (agent-workspace-test-merges--asked) '((1 2) 1 2)))
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2") "closed open"))
    (should-not (agent-workspace-questions project))))

(ert-deftest agent-workspace-coordinator-batches/merge-conflicts-with-main ()
  "A branch that conflicts with main returns its issue; the others merge."
  (agent-workspace-test-merges
    (agent-workspace-test-steps--approved "a" "lexer.el" "theirs\n")
    (dolist (name '("b" "c")) (agent-workspace-test-steps--approved name (concat name ".el") "new\n"))
    (agent-workspace-test-steps--commit "lexer.el" "yours\n")
    (agent-workspace-test-steps--look project)
    (should (equal (agent-workspace-test-merges--asked) '((1 2 3) (2 3))))
    (should (equal agent-workspace-test-merges--suites '(("task/demo-2-b" "task/demo-3-c"))))
    (should (equal (agent-workspace-test-steps--now "demo-1") '("open" nil ("build" "flow:ship"))))
    (should (string-search "task/demo-1-a conflicts with main in lexer.el. Nothing was merged" (agent-workspace-test-steps--get "demo-1" 'notes)))
    (should (equal (agent-workspace-test-batches--states "demo-2" "demo-3") "closed closed"))))

(ert-deftest agent-workspace-coordinator-batches/merge-conflicts-with-another ()
  "A branch that conflicts with an earlier one is tried again after that one:
returned if it landed, as it conflicts with main then, merged if it didn't."
  (dolist (bad '(nil ("task/demo-1-a")))
    (agent-workspace-test-merges
      (agent-workspace-test-steps--approved "a" "lexer.el" "a\n")
      (agent-workspace-test-steps--approved "b" "lexer.el" "b\n")
      (agent-workspace-test-steps--approved "c" "c.el" "new\n")
      (setq agent-workspace-test-merges--bad bad)
      (agent-workspace-test-steps--look project)
      (should (equal (agent-workspace-test-merges--asked) (if bad '((1 2 3) (1 3) 1 3 2) '((1 2 3) (1 3) 2))))
      (should (agent-workspace-test-steps--said "demo-2, at merge: task/demo-2-b conflicts with main, or with a branch merged before it: lexer.el. It's tried again after those"))
      (let ((built '("open" nil ("build" "flow:ship"))))
        (should (equal (equal (agent-workspace-test-steps--now "demo-1") built) (and bad t)))
        (should (equal (equal (agent-workspace-test-steps--now "demo-2") built) (not bad))))
      (should (equal (agent-workspace-test-batches--failed) (if bad '("demo-1") '("demo-2"))))
      (should (equal (agent-workspace-test-batches--states "demo-3") "closed")))))

(ert-deftest agent-workspace-coordinator-batches/merge-asks-about-its-own ()
  "A branch that needs your go, and one that a file of yours is in the way of:
you're asked about each by itself, and the others merge."
  (agent-workspace-test-merges
    (dolist (name '("a" "b" "c" "d")) (agent-workspace-test-steps--approved name (concat name ".el") "new\n"))
    (setq agent-workspace-test-steps--results
          '((:result needs-go :branch "task/demo-1-a" :into "main"
                     :merges ((:result needs-go :files (".agent-workflow/a.sh") :into "main") (:result held :why "x")
                              (:result waiting :files ("c.el") :why "your checkout has changes in c.el" :into "main") (:result held :why "x")))))
    (agent-workspace-test-steps--look project)
    (should (equal (agent-workspace-test-merges--asked) '((1 2 3 4) (2 4))))
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2" "demo-3" "demo-4") "in_progress closed in_progress closed"))
    (let ((questions (sort (copy-sequence (agent-workspace-questions project))
                           (lambda (a b) (string< (plist-get a :issue) (plist-get b :issue))))))
      (should (equal (mapcar (lambda (question) (plist-get question :issues)) questions) '(("demo-1") ("demo-3"))))
      (should (string-search "changes what the project's workflows run (.agent-workflow/a.sh). Merge it?" (plist-get (car questions) :text)))
      (should (string-search "your checkout has changes in c.el" (plist-get (cadr questions) :text)))
      ;; Your go is its own, at its commit.
      (let ((done nil))
        (agent-workspace-question-answer (plist-get (car questions) :id) "Merge it" (lambda (why) (setq done (list why))))
        (should (agent-workspace-test-steps--wait (lambda () done)))
        (should (equal done '(nil)))))
    (agent-workspace-test-steps--rest project)
    (should (plist-get (cdar agent-workspace-test-steps--merges) :go))
    (should (equal (agent-workspace-test-batches--states "demo-1" "demo-3") "closed in_progress"))
    (should-not (agent-workspace-test-batches--failed))))

(ert-deftest agent-workspace-coordinator-batches/merge-asks-once ()
  "What keeps them all from merging is asked once: main checked out elsewhere,
the suite's machine that failed, a merge that couldn't be made."
  (pcase-dolist (`(,on ,text . ,result)
                 '((nil "main is checked out in /x"
                        :result waiting :branch "task/demo-1-a" :why "main is checked out in /x"
                        :merges ((:result waiting :why "main is checked out in /x" :into "main")
                                 (:result waiting :why "main is checked out in /x" :into "main")))
                   ("heavy" "make test on heavy broke on task/demo-1-a, task/demo-2-b merged with main: it couldn't be run there"
                    :result suite-failed :status 125 :into "main" :merges ((:result held) (:result held)))
                   (nil "task/demo-1-a, task/demo-2-b weren't merged: no space left"
                        :result broken :why "no space left" :merges ((:result held) (:result held)))))
    (agent-workspace-test-merges
      (let ((agent-workspace-runs-on-function (lambda (command &rest _) command)))
        (when on (nconc (cdr (assoc "merge" (plist-get (cdar flows) :jobs))) (list :runs-on on)))
        (dolist (name '("a" "b")) (agent-workspace-test-steps--approved name (concat name ".el") "new\n"))
        (setq agent-workspace-test-steps--results (list result))
        (agent-workspace-test-steps--look project)
        (let ((question (agent-workspace-test-steps--question project)))
          (should (string-prefix-p "demo-1 (a) and demo-2 (b), at merge: " (plist-get question :text)))
          (should (string-search text (plist-get question :text)))
          (should (equal (plist-get question :issues) '("demo-1" "demo-2"))))
        (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2") "in_progress in_progress"))
        (should-not (agent-workspace-test-steps--answer project "Try again"))
        (agent-workspace-test-steps--rest project)
        (should (equal (mapcar (lambda (asked) (sort (copy-sequence asked) #'<)) (agent-workspace-test-merges--asked)) '((1 2) (1 2))))
        (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2") "closed closed"))))))

(ert-deftest agent-workspace-coordinator-batches/merge-on-another-machine ()
  "The suite's variables that go along: BRANCHES, and BRANCH only for one."
  (agent-workspace-test-merges
    (nconc (cdr (assoc "merge" (plist-get (cdar flows) :jobs))) (list :runs-on "heavy"))
    (let* ((asked nil)
           (agent-workspace-runs-on-function (lambda (command _label _project variables) (push variables asked) command)))
      (dolist (name '("a" "b")) (agent-workspace-test-steps--approved name (concat name ".el") "new\n"))
      (setq agent-workspace-test-merges--bad '("task/demo-2-b"))
      (agent-workspace-test-steps--look project)
      (should (equal (reverse asked) '(("BRANCHES" "MAIN_BRANCH") ("BRANCH" "BRANCHES" "MAIN_BRANCH") ("BRANCH" "BRANCHES" "MAIN_BRANCH")))))))

(ert-deftest agent-workspace-coordinator-batches/merge-stopped ()
  "Stopped: you're asked once, and each issue is still at its step."
  (agent-workspace-test-merges
    (dolist (name '("a" "b")) (agent-workspace-test-steps--approved name (concat name ".el") "new\n"))
    (setq agent-workspace-test-steps--results '(hold))
    (agent-workspace--steps-soon project)
    (should (agent-workspace-test-steps--wait (lambda () agent-workspace-test-steps--held)))
    (should (equal (agent-workspace-test-steps--going project) '("demo-1" "demo-2")))
    (should-not (agent-workspace--steps-stop (car (agent-workspace--batch-runs project))))
    (should (equal agent-workspace-test-steps--stopped '(merging)))
    (funcall (car agent-workspace-test-steps--held) '(:result stopped :why "stopped" :merges ((:result held) (:result held))))
    (agent-workspace-test-steps--rest project)
    (let ((question (agent-workspace-test-steps--question project)))
      (should (string-search "demo-1 (a) and demo-2 (b), at merge: stopped after <1m, nothing was merged." (plist-get question :text)))
      (should (equal (plist-get question :issues) '("demo-1" "demo-2"))))
    (dolist (id '("demo-1" "demo-2"))
      (should (equal (agent-workspace-test-steps--now id) '("in_progress" "coordinator" ("flow:ship" "step:merge")))))
    (should-not (agent-workspace-test-steps--merged))))

(ert-deftest agent-workspace-coordinator-batches/merge-of-one ()
  "One issue: the merge of one branch, as without a batch:.  One in several
repositories is of one issue, whatever it says."
  (agent-workspace-test-merges
    (agent-workspace-test-steps--approved "a" "a.el" "new\n")
    (agent-workspace-test-steps--look project)
    (should (equal (agent-workspace-test-merges--asked) '(1)))
    (should (string-match-p "\\`Merged task/demo-1-a into main ([0-9a-f]+)\\'" (agent-workspace-test-steps--get "demo-1" 'close_reason))))
  (should (= (agent-workspace--steps-most-issues '(:kind merge :batch 4)) 4))
  (should (= (agent-workspace--steps-most-issues '(:kind merge :batch 4 :repositories (("lib")))) 1))
  (should (= (agent-workspace--steps-most-issues '(:kind merge)) 1)))

(ert-deftest agent-workspace-coordinator-batches/merged-by-agent-workflow ()
  "Agent workflow's own merges: one with a conflict with main and one whose
suite fails returned, one with a file of yours in its way and one that needs a
go asked about, the others merged; then two stopped in their suite."
  ;; Whole, before what it stands in for: loaded later, it would take its place.
  (skip-unless (and (require 'agent-workflow-parts nil t) (fboundp 'agent-workflow-merge-batch)))
  (let ((one (symbol-function 'agent-workflow-merge-branch))
        (stop (symbol-function 'agent-workflow-merge-stop)))
    (agent-workspace-test-steps
      (cl-letf (((symbol-function 'agent-workflow-merge-branch) one)
                ((symbol-function 'agent-workflow-merge-stop) stop))
        (setq flows (copy-tree flows))
        (let ((job (cdr (assoc "merge" (plist-get (cdar flows) :jobs))))
              (git (lambda (&rest args) (cdr (apply #'agent-workspace-test-steps--git args)))))
          (nconc job (list :batch 6))
          (plist-put job :suite (format "echo $BRANCHES >> %s; ! test -e bad.el" (expand-file-name "ran" project)))
          (make-directory ".agent-workflow")
          (agent-workspace-test-steps--commit ".agent-workflow/check.sh" "one\n")
          (agent-workspace-test-steps--approved "a" "a.el" "new\n")
          (agent-workspace-test-steps--approved "b" "lexer.el" "theirs\n")
          (agent-workspace-test-steps--approved "c" "bad.el" "new\n")
          (agent-workspace-test-steps--approved "d" ".agent-workflow/check.sh" "two\n")
          (agent-workspace-test-steps--approved "e" "e.el" "new\n")
          (agent-workspace-test-steps--approved "f" "f.el" "new\n")
          (agent-workspace-test-steps--commit "lexer.el" "yours\n")
          (write-region "mine\n" nil "e.el" nil 'silent)
          (let ((tips (mapcar (lambda (branch) (funcall git "rev-parse" branch)) '("task/demo-1-a" "task/demo-6-f"))))
            (agent-workspace-test-steps--look project)
            (should (equal (mapcar (lambda (parents) (nth 1 (split-string parents " "))) (agent-workspace-test-merges--parents)) tips)))
          (should (equal (agent-workspace-test-steps--lines "ran")
                         '("task/demo-1-a task/demo-3-c task/demo-6-f" "task/demo-1-a task/demo-3-c" "task/demo-1-a" "task/demo-3-c"
                           "task/demo-6-f")))
          (should (equal (agent-workspace-test-batches--states "demo-1" "demo-2" "demo-3" "demo-4" "demo-5" "demo-6")
                         "closed open open in_progress in_progress closed"))
          (should (equal (sort (seq-mapcat (lambda (question) (copy-sequence (plist-get question :issues))) (agent-workspace-questions project)) #'string<)
                         '("demo-4" "demo-5")))
          ;; Stopped.
          (plist-put job :suite (format "echo $$ >> %s; exec sleep 600" (expand-file-name "pids" project)))
          (agent-workspace-test-steps--approved "g" "g.el" "new\n")
          (agent-workspace-test-steps--approved "h" "h.el" "new\n")
          (let ((main (funcall git "rev-parse" "main")))
            (agent-workspace--steps-soon project)
            (should (agent-workspace-test-steps--wait (lambda () (agent-workspace-test-steps--lines "pids"))))
            (should-not (agent-workspace--steps-stop (car (agent-workspace--batch-runs project))))
            (agent-workspace-test-steps--rest project)
            (agent-workspace-test-steps--gone "pids")
            (should (equal (funcall git "rev-parse" "main") main))
            (should (= (length (split-string (funcall git "worktree" "list") "\n")) 1))
            (dolist (id '("demo-7" "demo-8"))
              (should (equal (agent-workspace-test-steps--now id) '("in_progress" "coordinator" ("flow:ship" "step:merge")))))))))))

(provide 'agent-workspace-coordinator-batches-tests)

;;; agent-workspace-coordinator-batches-tests.el ends here
