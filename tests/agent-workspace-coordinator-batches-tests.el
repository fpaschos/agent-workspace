;;; agent-workspace-coordinator-batches-tests.el --- Tests of a command run once for several issues  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Yorgos S.

;; Author: Yorgos S.  <https://github.com/smyrgeorge>
;; Assisted-by: Claude:claude-opus-5-6
;; URL: https://github.com/smyrgeorge/agent-workspace

;;; Commentary:

;; A flow's command with a batch: (coordinator-batches.el): which issues one
;; run is for, what it's told, one that fails split in halves, one that breaks
;; or is stopped, an issue that leaves it, a restart in the middle, and where
;; it's shown.  On the stand-in bd and real git, its commands real.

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
    (should (equal (mapcar (lambda (row) (list (plist-get row :what) (plist-get row :issues) (plist-get row :why)))
                           (seq-take (agent-workspace--flow-coordinator-rows project (float-time) "demo-") 4))
                   '(("running" ("demo-1") "at publish, for <1m, with 2, 3")
                     ("running" ("demo-2") "at publish, for <1m, with 1, 3")
                     ("running" ("demo-3") "at publish, for <1m, with 1, 2")
                     ("running" ("demo-5") "at own, for <1m"))))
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

(ert-deftest agent-workspace-coordinator-batches/its-row-s-others ()
  "The others in an issue's row: two at most, then how many more."
  (should (equal (substring-no-properties (agent-workspace--issue-with '("demo-2") "demo-")) "with 2"))
  (let ((with (agent-workspace--issue-with '("demo-2" "demo-3" "demo-4" "demo-5") "demo-")))
    (should (equal (substring-no-properties with) "with 2 3 +2"))
    (should (string-search "demo-4, demo-5" (get-text-property 0 'help-echo with)))))

(provide 'agent-workspace-coordinator-batches-tests)

;;; agent-workspace-coordinator-batches-tests.el ends here
