;;; agent-workspace-coordinator-unfinished-tests.el --- Tests for Agent workspace: no outcome reported  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-coordinator-unfinished.el and
;; agent-workspace-coordinator-questions.el: an agent that ends its turn
;; holding an issue, no outcome reported, is reminded once, then you're asked;
;; not while it waits for something; each answer does what it says; the
;; question closes by itself as its issue moves.  Issues on the stand-in bd,
;; the agents' states set; one test with a stand-in agent.  run.sh: slow
;; (stand-in sessions)

;;; Code:

(require 'agent-workspace-test-helper)

(setenv "GIT_CONFIG_GLOBAL" "/dev/null")
(setenv "GIT_CONFIG_NOSYSTEM" "1")

;; ====== HELPERS ======

(defvar agent-workspace-test-unfinished--sent nil "What the agents were sent, (NAME . TEXT) each, the latest first.")
(defvar agent-workspace-test-unfinished--posts nil "The room's entries posted, the latest first.")
(defvar agent-workspace-test-unfinished--logged nil "The log's entries, the last first.")
(defvar agent-workspace-test-unfinished--heard nil "The question hook's calls, (WHAT ID ANSWERED), the latest first.")

(defun agent-workspace-test-unfinished--bd (actor &rest args)
  "Bd run with ARGS as ACTOR."
  (let ((process-environment (cons (concat "BEADS_ACTOR=" actor) process-environment)))
    (apply #'agent-workspace-test--call "bd" args)))

(defun agent-workspace-test-unfinished--now ()
  "Issue demo-1 now: its status, assignee and labels sorted."
  (let ((issue (car (json-parse-string (with-output-to-string
                                         (with-current-buffer standard-output
                                           (call-process "bd" nil t nil "show" "demo-1" "--json")))
                                       :object-type 'alist :array-type 'list))))
    (list (alist-get 'status issue) (alist-get 'assignee issue)
          (sort (copy-sequence (alist-get 'labels issue)) #'string<))))

(defmacro agent-workspace-test-unfinished (flows &rest body)
  "BODY in a project, `project', with FLOWS.
Its crew: ken, a builder, ada, a reviewer.  demo-1, at build in the flow
ticket, is ken's, in progress."
  (declare (indent 1))
  `(agent-workspace-test-with-stand-in-bd
     (let* ((project (file-name-as-directory
                      (file-truename (make-temp-file (agent-workspace-test-tmp-file "unfinished-") t))))
            (default-directory project)
            (agent-workspace-agents-talk t)
            (agent-workspace--crews (make-hash-table :test #'equal))
            (agent-workspace--room-moves (make-hash-table :test #'equal))
            (agent-workspace--unfinished (make-hash-table :test #'eq))
            (agent-workspace--questions nil)
            (agent-workspace--unfinished-every 0.05)
            (agent-workspace--unfinished-retry 0.05)
            (agent-workspace-state-change-functions nil)
            (agent-workspace-test-unfinished--sent nil)
            (agent-workspace-test-unfinished--posts nil)
            (agent-workspace-test-unfinished--logged nil)
            (agent-workspace-test-unfinished--heard nil)
            (agent-workspace-question-functions
             (list (lambda (question what)
                     (push (list what (plist-get question :id) (plist-get question :answered))
                           agent-workspace-test-unfinished--heard)))))
       (cl-flet ((agent (name role) (agent-workspace--make-agent :name name :role role :project project :state 'working)))
         (let ((ken (agent "ken" "builder")) (ada (agent "ada" "reviewer")))
           (ignore ken ada)
           (puthash project (list ken ada) agent-workspace--crews)
           (agent-workspace-test--call "git" "init" "-q")
           (agent-workspace-test-git-user)
           (agent-workspace-test-stand-in-bd-init)
           (agent-workspace-test-unfinished--bd "sam" "create" "--title" "Lexer" "--labels" "flow:ticket,build")
           (agent-workspace-test-unfinished--bd "ken" "update" "demo-1" "--claim")
           (cl-letf (((symbol-function 'agent-workspace-flows) (lambda (&optional _) ,flows))
                     ((symbol-function 'agent-workspace-roles) (lambda (&optional _) agent-workspace-test-flows--roles))
                     ((symbol-function 'agent-workspace-live-p) (lambda (_) t))
                     ((symbol-function 'agent-workspace--changed) #'ignore)
                     ((symbol-function 'agent-workspace--run-hook)
                      (lambda (handlers _hook &rest args)
                        ;; Its own alone, of a state's.
                        (when (memq 'agent-workspace--unfinished-state-h handlers)
                          (apply #'agent-workspace--unfinished-state-h args))))
                     ((symbol-function 'agent-workspace--branch-sync) #'ignore)
                     ((symbol-function 'agent-workspace--log-open) #'ignore)
                     ((symbol-function 'agent-workspace--log-write)
                      (lambda (_project entry) (push entry agent-workspace-test-unfinished--logged)))
                     ((symbol-function 'agent-workspace--issues-refresh-soon) #'ignore)
                     ((symbol-function 'agent-workspace-room-post)
                      (lambda (_project &rest entry) (push entry agent-workspace-test-unfinished--posts)))
                     ((symbol-function 'agent-workspace-send)
                      (lambda (agent text &rest _)
                        (push (cons (agent-workspace-agent-name agent) text) agent-workspace-test-unfinished--sent)
                        'sent)))
             ,@body))))))

(defun agent-workspace-test-unfinished--idle (agent)
  "Wait until AGENT's turn's end was looked at."
  (should (agent-workspace-test-wait-for
           (lambda () (not (or (agent-workspace--unfinished-get agent :due) (agent-workspace--unfinished-get agent :asking)
                               (agent-workspace--unfinished-get agent :timer)))))))

(defun agent-workspace-test-unfinished--turn (agent &optional cancelled wait)
  "AGENT works a turn, which ends, CANCELLED or not.
Looked at, unless WAIT."
  (agent-workspace--set-state agent 'working)
  (agent-workspace--turn-over agent cancelled)
  (unless wait (agent-workspace-test-unfinished--idle agent)))

(defun agent-workspace-test-unfinished--asked (project)
  "PROJECT's one question."
  (should (= (length (agent-workspace-questions project)) 1))
  (car (agent-workspace-questions project)))

(defun agent-workspace-test-unfinished--answer (project prefix)
  "PROJECT's question answered with the label that starts with PREFIX.
What THEN was called with, in a list."
  (let* ((question (agent-workspace-test-unfinished--asked project))
         (label (seq-find (lambda (label) (string-prefix-p prefix label))
                          (mapcar (lambda (answer) (plist-get answer :label)) (plist-get question :answers))))
         (done nil))
    (should label)
    (agent-workspace-question-answer (plist-get question :id) label (lambda (why) (setq done (list why))))
    (should (agent-workspace-test-wait-for (lambda () done)))
    done))

;; ====== REMINDED ONCE, THEN YOU'RE ASKED ======

(ert-deftest agent-workspace-coordinator-unfinished/reminded-once-then-asked ()
  "The first turn that ends so: one message, its step's commands in it. The
second: a question, no message. The third: neither."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (agent-workspace-test-unfinished--turn ken)
    (should (= (length agent-workspace-test-unfinished--sent) 1))
    (pcase-let ((`(,name . ,text) (car agent-workspace-test-unfinished--sent)))
      (should (equal name "ken"))
      (should (string-search "demo-1 (Lexer), at build, with no outcome reported" text))
      (should (string-search " finish demo-1 --outcome done --notes" text))
      (should (string-search " finish demo-1 --outcome hand-back --notes" text))
      (should (string-search "raise your hand" text)))
    (should-not (agent-workspace-questions project))
    (agent-workspace-test-unfinished--turn ken)
    (should (= (length agent-workspace-test-unfinished--sent) 1))
    (let ((question (agent-workspace-test-unfinished--asked project)))
      (should (equal (list (plist-get question :issue) (plist-get question :agent)) '("demo-1" "ken")))
      (should (string-match-p "\\`ken (builder) holds demo-1 (Lexer), at build, for [^,]+, with no outcome reported"
                              (plist-get question :text)))
      (should (equal (mapcar (lambda (answer) (plist-get answer :label)) (plist-get question :answers))
                     '("done: on to review, for the reviewers" "Give it back" "Remind it" "Leave it")))
      (should (equal agent-workspace-test-unfinished--heard (list (list 'opened (plist-get question :id) nil)))))
    (agent-workspace-test-unfinished--turn ken)
    (should (= (length agent-workspace-test-unfinished--sent) 1))
    (agent-workspace-test-unfinished--asked project)
    ;; In the log, once each.
    (should (equal (mapcar (lambda (entry) (mapcar (lambda (key) (plist-get entry key)) '(:kind :action :agent :issue :step)))
                           (reverse agent-workspace-test-unfinished--logged))
                   '((coordinator reminded "ken" "demo-1" "build") (coordinator asked "ken" "demo-1" "build"))))))

(ert-deftest agent-workspace-coordinator-unfinished/in-no-flow ()
  "In no flow, the commands are its role's; its loop is off."
  (agent-workspace-test-unfinished nil
    (should-not (agent-workspace-agent-loop ken))
    (agent-workspace-test-unfinished--turn ken)
    (should (string-search "on to reviewer, to the reviewers" (cdar agent-workspace-test-unfinished--sent)))
    (agent-workspace-test-unfinished--turn ken)
    (should-not (car (agent-workspace-test-unfinished--answer project "done: on to reviewer")))
    (should (equal (agent-workspace-test-unfinished--now) '("open" nil ("flow:ticket" "review"))))))

(ert-deftest agent-workspace-coordinator-unfinished/another-issue-starts-again ()
  "Reminded of one issue, it's reminded of the next one too."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (agent-workspace-test-unfinished--turn ken)
    (agent-workspace-test-unfinished--bd "ken" "close" "demo-1")
    (agent-workspace-test-unfinished--bd "sam" "create" "--title" "Parser" "--labels" "flow:ticket,build")
    (agent-workspace-test-unfinished--bd "ken" "update" "demo-2" "--claim")
    (agent-workspace-test-unfinished--turn ken)
    (should (= (length agent-workspace-test-unfinished--sent) 2))
    (should (string-search "demo-2 (Parser)" (cdar agent-workspace-test-unfinished--sent)))
    (should-not (agent-workspace-questions project))))

(ert-deftest agent-workspace-coordinator-unfinished/handing-to-any ()
  "In no flow, a role that hands to any: told each role, each flow's step an
issue may start at, and duplicate, with its command.  You're asked with a
button for each but duplicate, which its agent alone can name the other of;
a step's puts the issue in its flow, there."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (cl-letf (((symbol-function 'agent-workspace-roles)
               (lambda (&optional _) (cons '("router" :labels ("triage") :hands-to ("any")) agent-workspace-test-flows--roles))))
      (setf (agent-workspace-agent-role ken) "router")
      (agent-workspace-test-unfinished--bd "ken" "update" "demo-1" "--remove-label" "flow:ticket" "--remove-label" "build"
                                           "--add-label" "triage")
      (agent-workspace-test-unfinished--turn ken)
      (let* ((told (cdar agent-workspace-test-unfinished--sent))
             (lines (cl-loop for line in (split-string told "\n") when (string-prefix-p "- " line) collect line)))
        ;; A line each: a step's flow and its step aren't two steps.
        (should (equal (mapcar (lambda (line) (substring line 2 (string-search ":" line))) lines)
                       '("reviewer" "alert/investigate" "ticket/open" "ticket/build" "ticket/check" "ticket/ready"
                         "verify/reproduce" "workspace-change/build" "audit/scan" "duplicate" "hand-back")))
        (should-not (string-search "--to" told))
        (should (string-search "\n- ticket/build: into the flow ticket, at build, to the builders, when it belongs there: " told))
        (should (string-search "\n- ticket/open: into the flow ticket, at open, the user's step" told))
        (should (string-search " finish demo-1 --outcome ticket/build --notes" told))
        (should (string-search " finish demo-1 --outcome duplicate --filed OTHER-ID --notes" told)))
      (agent-workspace-test-unfinished--turn ken)
      (let* ((question (agent-workspace-test-unfinished--asked project))
             (labels (mapcar (lambda (answer) (plist-get answer :label)) (plist-get question :answers))))
        (should (member "reviewer: on to reviewer, for the reviewers" labels))
        (should (member "ticket/build: in the flow ticket, at build" labels))
        (should-not (seq-some (lambda (label) (string-prefix-p "duplicate" label)) labels))
        (should (string-search ". duplicate needs the issue that stays open, which its agent names. What now?"
                               (plist-get question :text))))
      (should (equal (agent-workspace-test-unfinished--answer project "ticket/build:") '(nil)))
      (should (equal (agent-workspace-test-unfinished--now) '("open" nil ("build" "flow:ticket"))))
      (should-not (agent-workspace-questions project)))))

;; ====== NOT REMINDED ======

(defmacro agent-workspace-test-unfinished--held (bindings &rest body)
  "Ken's turn over while BINDINGS (`cl-letf's) hold: nothing said.
Then, without them, he's reminded; BODY before that."
  (declare (indent 1))
  `(agent-workspace-test-unfinished agent-workspace-test-flows--data
     (cl-letf ,bindings
       (agent-workspace-test-unfinished--turn ken nil t)
       (agent-workspace-test-wait-for #'ignore 0.5)
       (should-not agent-workspace-test-unfinished--sent)
       (should-not (agent-workspace-questions project))
       ,@body)
     (agent-workspace-test-unfinished--idle ken)
     (should (= (length agent-workspace-test-unfinished--sent) 1))))

(ert-deftest agent-workspace-coordinator-unfinished/not-while-a-message-is-queued ()
  "A prompt queued in its session, or an event in the inbox: not reminded."
  (agent-workspace-test-unfinished--held (((symbol-function 'agent-workspace--queued-p) (lambda (_) t))))
  (agent-workspace-test-unfinished--held
      (((symbol-function 'agent-workspace--inbox-waiting) (lambda (_) '((:id 1 :to "ken" :text "Hello"))))))
  ;; Another's holds nothing.
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (cl-letf (((symbol-function 'agent-workspace--inbox-waiting) (lambda (_) '((:id 1 :to "ada" :text "Hello")))))
      (agent-workspace-test-unfinished--turn ken)
      (should agent-workspace-test-unfinished--sent))))

(ert-deftest agent-workspace-coordinator-unfinished/not-while-its-background-work-runs ()
  "A command of its running: not reminded, until it's over."
  (agent-workspace-test-unfinished--held (((symbol-function 'agent-workspace--background-p) (lambda (_) t)))))

(ert-deftest agent-workspace-coordinator-unfinished/not-while-an-issue-is-claimed-for-it ()
  "An issue being claimed for it: bd may have it as its own already, before
it's started on it: not reminded of it."
  (agent-workspace-test-unfinished--held
      ((agent-workspace--dispatch-runs (let ((runs (make-hash-table :test #'eq)))
                                     (puthash ken (list :busy t) runs)
                                     runs)))))

(ert-deftest agent-workspace-coordinator-unfinished/not-while-its-crew-is-paused ()
  "Its crew paused: not reminded.  Asleep by then, its turn's end not looked
at: you're asked once it's back, as its session remembers nothing."
  (agent-workspace-test-unfinished--held (((symbol-function 'agent-workspace-paused-p) (lambda (_) t))))
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (cl-letf (((symbol-function 'agent-workspace-paused-p) (lambda (_) t)))
      (agent-workspace-test-unfinished--turn ken nil t)
      (agent-workspace--set-state ken 'asleep))
    (agent-workspace--set-state ken 'waking)
    (agent-workspace--set-state ken 'desk)
    (agent-workspace-test-unfinished--idle ken)
    (should-not agent-workspace-test-unfinished--sent)
    (should (string-search "its session started again since"
                           (plist-get (agent-workspace-test-unfinished--asked project) :text)))))

(ert-deftest agent-workspace-coordinator-unfinished/not-while-you-type ()
  "Text typed at its prompt: not reminded."
  (agent-workspace-test-unfinished--held (((symbol-function 'agent-workspace--typed-p) (lambda (_) t)))))

(ert-deftest agent-workspace-coordinator-unfinished/not-with-its-hand-raised ()
  "A question on its canvas, asked as its turn ends, a question or a
permission waiting in its session: its hand is raised, not reminded."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (cl-letf (((symbol-function 'agent-workspace--canvas-hand-p) (lambda (_) t)))
      (agent-workspace--raise-hand ken '(:kind question :title "Which?"))
      (agent-workspace--turn-over ken))
    (should (eq (agent-workspace-agent-state ken) 'hand))
    (dolist (kind '(question permission))
      (agent-workspace--set-state ken 'working)
      (agent-workspace--raise-hand ken (list :kind kind :title "npm install")))
    (agent-workspace-test-wait-for #'ignore 0.3)
    (should-not agent-workspace-test-unfinished--sent)
    ;; Raised between its turn's end and its look.
    (agent-workspace-test-unfinished--turn ken nil t)
    (agent-workspace--raise-hand ken '(:kind question :title "Which?"))
    (agent-workspace-test-wait-for #'ignore 0.3)
    (should-not agent-workspace-test-unfinished--sent)))

(ert-deftest agent-workspace-coordinator-unfinished/not-after-an-error-nor-interrupted ()
  "Stopped on an error, or interrupted by you: not reminded; its next turn's
end is."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (agent-workspace--set-state ken 'stuck)
    (agent-workspace-test-unfinished--idle ken)
    (agent-workspace-test-unfinished--turn ken 'cancelled)
    (agent-workspace-test-wait-for #'ignore 0.3)
    (should-not agent-workspace-test-unfinished--sent)
    (agent-workspace-test-unfinished--turn ken)
    (should (= (length agent-workspace-test-unfinished--sent) 1))))

(ert-deftest agent-workspace-coordinator-unfinished/not-once-it-reported ()
  "An outcome reported: the issue moved, nothing said; one it keeps the issue
at: that step's; one that's yours to follow: nothing said."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (cl-flet ((finish (agent outcome)
                (let ((reply nil))
                  (agent-workspace-finish agent outcome (lambda (got) (setq reply got)) :id "demo-1" :notes "Built")
                  (should (agent-workspace-test-wait-for (lambda () reply)))
                  (should (eq (plist-get reply :ok) t)))))
      (let ((agent-workspace-agents-talk nil))
        (dotimes (_ 2)
          (agent-workspace--set-state ken 'working)
          (finish ken "done")
          (agent-workspace-test-unfinished--turn ken))
        (should (equal (car (agent-workspace-test-unfinished--now)) "in_progress")))
      (finish ken "done")
      (agent-workspace-test-unfinished--turn ken)
      (should-not agent-workspace-test-unfinished--sent)
      (should-not (agent-workspace-questions project))
      ;; It keeps it, at merge: reminded there anew.
      (agent-workspace-test-unfinished--bd "sam" "create" "--title" "Parser" "--labels"
                                           "flow:workspace-change,review,step:review")
      (agent-workspace-test-unfinished--bd "ada" "update" "demo-2" "--claim")
      (agent-workspace-test-unfinished--turn ada)
      (let ((reply nil))
        (agent-workspace-finish ada "ok" (lambda (got) (setq reply got)) :id "demo-2")
        (should (agent-workspace-test-wait-for (lambda () reply)))
        (should (equal (plist-get reply :to) "merge")))
      (agent-workspace-test-unfinished--turn ada)
      (should (= (length agent-workspace-test-unfinished--sent) 2))
      (should (string-search "demo-2 (Parser), at merge" (cdar agent-workspace-test-unfinished--sent)))
      (should-not (agent-workspace-questions project)))))

(ert-deftest agent-workspace-coordinator-unfinished/bd-asked-again ()
  "Bd failing once: asked again, then it's reminded, once."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (let ((ask (symbol-function 'agent-workspace--bd-ask)) (failed nil))
      (cl-letf (((symbol-function 'agent-workspace--bd-ask)
                 (lambda (project actor args callback)
                   (if failed (funcall ask project actor args callback)
                     (setq failed t)
                     (funcall callback '(1 . "broken"))))))
        (agent-workspace-test-unfinished--turn ken)
        (should (= (length agent-workspace-test-unfinished--sent) 1))))))

;; ====== THE ISSUE LEFT IT, AND CAME BACK ======

(defun agent-workspace-test-unfinished--round-trip ()
  "Demo-1 moved by bd alone: to ada, at review, then back to ken, at build."
  (agent-workspace-test-unfinished--bd "sam" "update" "demo-1" "--status" "open" "--assignee" ""
                                       "--remove-label" "build" "--add-label" "review")
  (agent-workspace-test-unfinished--bd "ada" "update" "demo-1" "--claim")
  (agent-workspace-test-unfinished--bd "ada" "update" "demo-1" "--status" "open" "--assignee" ""
                                       "--remove-label" "review" "--add-label" "build")
  (agent-workspace-test-unfinished--bd "ken" "update" "demo-1" "--claim"))

(ert-deftest agent-workspace-coordinator-unfinished/back-by-bd-reminded-anew ()
  "Reminded, the issue gone and back by bd: reminded again, not asked of you.
Given back and claimed again at the same step: likewise."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (agent-workspace-test-unfinished--turn ken)
    (agent-workspace-test-unfinished--round-trip)
    (agent-workspace-test-unfinished--turn ken)
    (should (= (length agent-workspace-test-unfinished--sent) 2))
    (should-not (agent-workspace-questions project))
    (agent-workspace-test-unfinished--bd "ken" "update" "demo-1" "--status" "open" "--assignee" "")
    (agent-workspace-test-unfinished--bd "ken" "update" "demo-1" "--claim")
    (agent-workspace-test-unfinished--turn ken)
    (should (= (length agent-workspace-test-unfinished--sent) 3))
    (should-not (agent-workspace-questions project))
    ;; Written on, still its: nothing forgotten.
    (agent-workspace-test-unfinished--bd "ken" "update" "demo-1" "--append-notes" "Half done")
    (agent-workspace-test-unfinished--bd "ken" "update" "demo-1" "--claim")
    (agent-workspace-test-unfinished--turn ken)
    (should (= (length agent-workspace-test-unfinished--sent) 3))
    (agent-workspace-test-unfinished--asked project)))

(ert-deftest agent-workspace-coordinator-unfinished/back-by-bd-no-longer-left ()
  "Left by you, the issue gone and back by bd: reminded, then you're asked.
Your question of before, not closed by a fetch: closed."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (dotimes (_ 2) (agent-workspace-test-unfinished--turn ken))
    (agent-workspace-test-unfinished--answer project "Leave it")
    (agent-workspace-test-unfinished--round-trip)
    (agent-workspace-test-unfinished--turn ken)
    (should (= (length agent-workspace-test-unfinished--sent) 2))
    (agent-workspace-test-unfinished--turn ken)
    (agent-workspace-test-unfinished--asked project)
    (agent-workspace-test-unfinished--round-trip)
    (agent-workspace-test-unfinished--turn ken)
    (should (= (length agent-workspace-test-unfinished--sent) 3))
    (should-not (agent-workspace-questions project))))

(ert-deftest agent-workspace-coordinator-unfinished/back-by-bd-no-longer-reported ()
  "Reported, yours to follow, the issue gone and back by bd: reminded.
Reported anew then: nothing more said."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (let ((agent-workspace-agents-talk nil))
      (cl-flet ((finish ()
                  (let ((reply nil))
                    (agent-workspace-finish ken "done" (lambda (got) (setq reply got)) :id "demo-1" :notes "Built")
                    (should (agent-workspace-test-wait-for (lambda () reply)))
                    (should (eq (plist-get reply :ok) t)))))
        (finish)
        (agent-workspace-test-unfinished--turn ken)
        (should-not agent-workspace-test-unfinished--sent)
        (agent-workspace-test-unfinished--round-trip)
        (agent-workspace-test-unfinished--turn ken)
        (should (= (length agent-workspace-test-unfinished--sent) 1))
        (agent-workspace-test-unfinished--round-trip)
        (finish)
        (dotimes (_ 2) (agent-workspace-test-unfinished--turn ken))
        (should (= (length agent-workspace-test-unfinished--sent) 1))
        (should-not (agent-workspace-questions project))))))

(ert-deftest agent-workspace-coordinator-unfinished/an-old-answer-of-bd ()
  "Bd asked as a turn ends, answering once the next one ended: that answer
isn't used, and bd is asked again."
  (dolist (closed '(t nil))
    (agent-workspace-test-unfinished agent-workspace-test-flows--data
      (let ((ask (symbol-function 'agent-workspace--bd-ask)) (held nil) (first t))
        (cl-letf (((symbol-function 'agent-workspace--bd-ask)
                   (lambda (project actor args callback)
                     (if (not first) (funcall ask project actor args callback)
                       (setq first nil)
                       (funcall ask project actor args
                                (lambda (result) (setq held (lambda () (funcall callback result)))))))))
          (agent-workspace-test-unfinished--turn ken nil t)
          (should (agent-workspace-test-wait-for (lambda () held)))
          (agent-workspace--set-state ken 'working)
          (when closed (agent-workspace-test-unfinished--bd "ken" "close" "demo-1"))
          (agent-workspace--turn-over ken nil)
          (funcall held)
          (agent-workspace-test-unfinished--idle ken)
          (should (= (length agent-workspace-test-unfinished--sent) (if closed 0 1)))
          (should-not (agent-workspace-questions project)))))))

;; ====== ITS STEP BY ITS HISTORY ALONE ======

(ert-deftest agent-workspace-coordinator-unfinished/a-step-its-history-alone-says ()
  "At publish, by its history: its labels alone say its role, whose first
step is review.  The question stands as the issues are fetched, and its
answers do what they say; the issue at another step, it closes."
  (pcase-dolist (`(,answer . ,now) '(("conflict" "open" ("build" "flow:ticket")) ("Give it back" "open" ("flow:ticket" "review"))
                                     (nil)))
    (agent-workspace-test-unfinished agent-workspace-test-flows--data
      (agent-workspace-test-unfinished--bd "sam" "create" "--title" "Parser" "--labels" "flow:ticket,step:approve")
      (let ((process-environment (cons "STAND_IN_BD_NOW=2036-12-24T09:00:00Z" process-environment)))
        (agent-workspace-test-unfinished--bd "sam" "update" "demo-2" "--remove-label" "step:approve" "--add-label" "review"))
      (let ((process-environment (cons "STAND_IN_BD_NOW=2036-12-24T09:10:00Z" process-environment)))
        (agent-workspace-test-unfinished--bd "ada" "update" "demo-2" "--claim"))
      (dotimes (_ 2) (agent-workspace-test-unfinished--turn ada))
      (should (string-search "demo-2 (Parser), at publish"
                             (plist-get (agent-workspace-test-unfinished--asked project) :text)))
      (cl-flet ((fetched (labels)
                  (agent-workspace--questions-fetched-h
                   project `(:started ,(1+ (float-time))
                             :issues ((:id "demo-2" :status in_progress :assignee "ada" :labels ,labels))))))
        (fetched '("flow:ticket" "review"))
        (agent-workspace-test-unfinished--asked project)
        (if (not answer)
            (progn (fetched '("flow:ticket" "review" "step:ready"))
                   (should-not (agent-workspace-questions project)))
          (should (equal (agent-workspace-test-unfinished--answer project answer) '(nil)))
          (let ((issue (car (json-parse-string (shell-command-to-string "bd show demo-2 --json")
                                               :object-type 'alist :array-type 'list))))
            (should (equal (alist-get 'status issue) (car now)))
            (should-not (alist-get 'assignee issue))
            (should (seq-every-p (lambda (label) (member label (alist-get 'labels issue))) (cadr now)))))))))

;; ====== ITS ANSWERS ======

(ert-deftest agent-workspace-coordinator-unfinished/an-outcome-moves-it ()
  "One of its step's outcomes: the issue moved, as you, and the question
closed, answered."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (dotimes (_ 2) (agent-workspace-test-unfinished--turn ken))
    (let ((id (plist-get (agent-workspace-test-unfinished--asked project) :id)))
      (should (equal (agent-workspace-test-unfinished--answer project "done:") '(nil)))
      (should (equal (agent-workspace-test-unfinished--now) '("open" nil ("flow:ticket" "review" "step:review"))))
      (should-not (agent-workspace-questions project))
      ;; Once.
      (should (equal agent-workspace-test-unfinished--heard
                     (list (list 'closed id "done: on to review, for the reviewers") (list 'opened id nil))))
      (should (seq-find (lambda (post) (and (equal (plist-get post :agent) "you")
                                            (string-prefix-p "handed demo-1 to the reviewers" (plist-get post :text))))
                        agent-workspace-test-unfinished--posts))
      (should-error (agent-workspace-question-answer id "Leave it") :type 'user-error))))

(ert-deftest agent-workspace-coordinator-unfinished/given-back ()
  "Give it back: open and nobody's, at its step."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (dotimes (_ 2) (agent-workspace-test-unfinished--turn ken))
    (should (equal (agent-workspace-test-unfinished--answer project "Give it back") '(nil)))
    (should (equal (agent-workspace-test-unfinished--now) '("open" nil ("build" "flow:ticket"))))
    (should-not (agent-workspace-questions project))))

(ert-deftest agent-workspace-coordinator-unfinished/reminded-again ()
  "Remind it: the message again; its next turn ending so, you're asked again."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (dotimes (_ 2) (agent-workspace-test-unfinished--turn ken))
    (should (equal (agent-workspace-test-unfinished--answer project "Remind it") '(nil)))
    (should (= (length agent-workspace-test-unfinished--sent) 2))
    (should-not (agent-workspace-questions project))
    (agent-workspace-test-unfinished--turn ken)
    (should (= (length agent-workspace-test-unfinished--sent) 2))
    (agent-workspace-test-unfinished--asked project)))

(ert-deftest agent-workspace-coordinator-unfinished/left ()
  "Leave it: nothing changed, and nothing more said of it."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (dotimes (_ 2) (agent-workspace-test-unfinished--turn ken))
    (should (equal (agent-workspace-test-unfinished--answer project "Leave it") '(nil)))
    (agent-workspace-test-unfinished--turn ken)
    (should (= (length agent-workspace-test-unfinished--sent) 1))
    (should-not (agent-workspace-questions project))
    (should (equal (seq-take (agent-workspace-test-unfinished--now) 2) '("in_progress" "ken")))))

(ert-deftest agent-workspace-coordinator-unfinished/an-answer-that-fails ()
  "The issue another's meanwhile: not moved, the room says why, and the
question stays open, to be answered again."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (dotimes (_ 2) (agent-workspace-test-unfinished--turn ken))
    (agent-workspace-test-unfinished--bd "sam" "update" "demo-1" "--assignee" "bob")
    (should (string-search "it moved meanwhile" (car (agent-workspace-test-unfinished--answer project "done:"))))
    (should (string-search "not done: demo-1 isn't as it was" (plist-get (car agent-workspace-test-unfinished--posts) :text)))
    (should (equal (seq-take (agent-workspace-test-unfinished--now) 2) '("in_progress" "bob")))
    (should-not (plist-get (agent-workspace-test-unfinished--asked project) :answering))))

;; ====== IT CLOSES BY ITSELF ======

(ert-deftest agent-workspace-coordinator-unfinished/closes-as-the-issue-moves ()
  "As the issues are fetched: closed once the issue is another's, at another
step, or gone; not by a fetch that failed, or started before it was asked.
Finished by its agent, or its agent out of the crew: closed too."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (let ((mine '(:id "demo-1" :status in_progress :assignee "ken" :labels ("flow:ticket" "build"))))
      (cl-flet ((ask () (agent-workspace--unfinished-question ken mine nil
                                                              (agent-workspace--unfinished-at project mine nil "ken") nil))
                (fetched (issue &rest more)
                  (agent-workspace--questions-fetched-h
                   project (append more (list :started (1+ (float-time)) :issues (and issue (list issue)))))))
        (ask)
        (fetched mine)
        (fetched nil :error "bd didn't answer")
        (fetched nil :started 1.0)
        (agent-workspace-test-unfinished--asked project)
        (dolist (moved '(nil
                         (:id "demo-1" :status in_progress :assignee "bob" :labels ("flow:ticket" "build"))
                         (:id "demo-1" :status open :assignee "ken" :labels ("flow:ticket" "build"))
                         (:id "demo-1" :status in_progress :assignee "ken" :labels ("flow:ticket" "review" "step:review"))))
          (fetched moved)
          (should-not (agent-workspace-questions project))
          (should (equal (car (car agent-workspace-test-unfinished--heard)) 'closed))
          (should-not (nth 2 (car agent-workspace-test-unfinished--heard)))
          (ask))
        (let ((reply nil))
          (agent-workspace-finish ken "done" (lambda (got) (setq reply got)) :id "demo-1")
          (should (agent-workspace-test-wait-for (lambda () reply)))
          (should-not (agent-workspace-questions project)))
        (ask)
        (setf (agent-workspace-agent-name ken) "kim")
        (agent-workspace--questions-renamed-h ken "ken")
        (agent-workspace--questions-changed-h ken 'forgotten)
        (should-not (agent-workspace-questions project))))))

(ert-deftest agent-workspace-coordinator-unfinished/a-crew-started-again ()
  "Emacs started again, its question gone: worked out again once ken is at
his desk, no turn begun."
  (agent-workspace-test-unfinished agent-workspace-test-flows--data
    (let ((agent-workspace--crew-loading t))
      (agent-workspace--unfinished-changed-h ken 'created)
      (agent-workspace--unfinished-changed-h ada 'created))
    (dolist (agent (list ken ada))
      (agent-workspace--set-state agent 'waking)
      (agent-workspace--set-state agent 'desk)
      (agent-workspace-test-unfinished--idle agent))
    (should-not agent-workspace-test-unfinished--sent)
    (should (equal (plist-get (agent-workspace-test-unfinished--asked project) :agent) "ken"))))

;; ====== IN THE ROOM ======

(ert-deftest agent-workspace-coordinator-unfinished/in-the-room ()
  "Its line has a button for each answer, which answers it; then the answer
you gave; none once it closed by itself."
  (let ((agent-workspace--questions nil) (given nil)
        (agent-workspace-question-functions nil))
    (cl-letf (((symbol-function 'agent-workspace-room-post) #'ignore))
      (let* ((question (agent-workspace-question-open
                        "/p/" "What now?"
                        (list (list :label "Yes" :help "Do it" :do (lambda (end) (push 'yes given) (funcall end nil)))
                              (list :label "No" :do (lambda (_end) (user-error "It can't"))))))
             (entry (list :kind 'question :text "What now?" :question (plist-get question :id)))
             (line (agent-workspace--room-question-line entry)))
        (should (equal (string-trim (substring-no-properties line)) "[Yes] [No]"))
        (should (equal (get-text-property (string-search "[Yes]" line) 'help-echo line) "Do it"))
        (should (eq (agent-workspace-room-group entry) 'hand))
        (should (string-search "[Yes] [No]" (string-join (agent-workspace--room-entry-lines "/p/" entry 80) "\n")))
        (should-error (agent-workspace-question-answer (plist-get question :id) "No") :type 'user-error)
        (should-error (agent-workspace-question-answer (plist-get question :id) "Maybe") :type 'user-error)
        (funcall (lookup-key (get-text-property (string-search "[Yes]" line) 'keymap line) (kbd "RET")))
        (should (equal given '(yes)))
        (should-not (agent-workspace--room-question-line entry))
        (should (string-search "→ Yes (you)" (agent-workspace--room-question-line (append entry '(:answered "Yes")))))))))

;; ====== WITH AN AGENT ======

(ert-deftest agent-workspace-coordinator-unfinished/end-to-end ()
  "A stand-in agent that only answers: one reminder in its session, then the
question, its buttons in the feed; given back, they're gone."
  (agent-workspace-test-with-stand-in-bd
    (agent-workspace-test-with-reset
      (let* ((project (file-name-as-directory
                       (file-truename (make-temp-file (agent-workspace-test-tmp-file "unfinished-e2e-") t))))
             (default-directory project)
             (log (agent-workspace-test-tmp-file "unfinished-e2e.log"))
             (process-environment (cons (concat "MOCK_ACP_LOG=" log) process-environment))
             (agent-workspace--crews (make-hash-table :test #'equal))
             (agent-workspace--apps (make-hash-table :test #'equal))
             (agent-workspace--questions nil)
             (agent-workspace-kind 'mock)
             (agent-workspace-loop nil))
        (agent-workspace-test--call "git" "init" "-q" "-b" "main")
        (agent-workspace-test-git-user)
        (write-region "hello\n" nil "README")
        (agent-workspace-test--call "git" "add" "README")
        (agent-workspace-test--call "git" "commit" "-q" "-m" "first")
        (agent-workspace-test-stand-in-bd-init)
        (agent-workspace-test-unfinished--bd "sam" "create" "--title" "Lexer" "--labels" "build")
        (agent-workspace-test-unfinished--bd "ken" "update" "demo-1" "--claim")
        (unwind-protect
            (let ((ken (agent-workspace-create :role "builder" :name "ken" :prompt "go")))
              (should (agent-workspace-test-wait-for (lambda () (agent-workspace-questions project)) 30))
              (let ((prompts (cl-loop for entry in (agent-workspace-test-json-lines log)
                                      when (equal (plist-get entry :method) "session/prompt")
                                      collect (mapconcat (lambda (block) (or (plist-get block :text) ""))
                                                         (plist-get (plist-get entry :params) :prompt) ""))))
                (should (= (length prompts) 2))
                (should (string-search " finish demo-1 --outcome hand-back" (nth 1 prompts))))
              (should (memq (agent-workspace-agent-state ken) '(desk done)))
              (should (equal (agent-workspace-test-unfinished--answer project "Give it back") '(nil)))
              (should (equal (agent-workspace-test-unfinished--now) '("open" nil ("build")))))
          (agent-workspace-close-all))))))

(provide 'agent-workspace-coordinator-unfinished-tests)

;;; agent-workspace-coordinator-unfinished-tests.el ends here
