;;; agent-workspace-coordinator-queue-tests.el --- Tests for Agent workspace: the coordinator's queue  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-coordinator-queue.el: what waits for each role and who is
;; there for it.  The ready issues that a free agent would be given, by their
;; step in their flow, not those of nobody's role (an epic, a step of yours, a
;; script, a merge); since when, once read; those in progress and whose; the
;; agents free, starting, about to be free, to be started again, idle, being removed.  Not known:
;; why.  What scaling makes of it is agent-workspace-scaling-decide-tests.el's.

;;; Code:

(require 'agent-workspace-test-helper)

;; ====== HELPERS ======

(defconst agent-workspace-test-queue--now 1000000.0
  "The time the tests ask at.")

(defun agent-workspace-test-queue--agent (name role state &optional issue)
  "A worker NAME in STATE, its loop on, holding ISSUE, of ROLE (nil: none)."
  (let ((agent (agent-workspace--make-agent :name name :role role :state state :issue issue :project "/p/" :loop t)))
    (agent-workspace--worker-set agent t)
    agent))

(defun agent-workspace-test-queue--issue (id labels &optional assignee type)
  "Issue ID with LABELS, ASSIGNEE's, of TYPE, as the issue list has it.
Its :role is by its labels alone."
  (list :id id :labels labels :assignee assignee :type (or type "task") :created "1970-01-01T00:00:00Z"
        :role (agent-workspace--issue-role "/p/" labels)))

(defmacro agent-workspace-test-queue (flows &rest body)
  "BODY with the tests' roles and FLOWS, no agent idle yet."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'agent-workspace-roles) (lambda (&optional _) agent-workspace-test-flows--roles))
             ((symbol-function 'agent-workspace-flows) (lambda (&optional _) ,flows))
             ((symbol-function 'agent-workspace--dispatch-active-p) #'agent-workspace-agent-loop)
             ((symbol-function 'make-process) (lambda (&rest args) (error "Run: %S" args)))
             ((symbol-function 'call-process) (lambda (&rest args) (error "Run: %S" args)))
             (agent-workspace--removals (make-hash-table :test #'eq))
             (agent-workspace--queue-rested (make-hash-table :test #'eq))
             (agent-workspace--queue-ending (make-hash-table :test #'eq)))
     ,@body))

(defun agent-workspace-test-queue--role (queue role)
  "ROLE's part of QUEUE, its agents by their names, its issues by their ids."
  (let ((its (seq-find (lambda (one) (equal (plist-get one :role) role)) (plist-get queue :roles))))
    (append (cl-loop for key in '(:ready :doing)
                     append (list key (mapcar (lambda (issue) (plist-get issue :id)) (plist-get its key))))
            (list :agents (mapcar #'agent-workspace-agent-name (plist-get its :agents))))))

(defun agent-workspace-test-queue--workers (queue)
  "QUEUE's workers by what they do, by their names."
  (append (cl-loop for key in '(:workers :free :starting :startable)
                   append (list key (mapcar #'agent-workspace-agent-name (plist-get queue key))))
          (list :idle (mapcar (lambda (idle) (agent-workspace-agent-name (car idle))) (plist-get queue :idle)))))

;; ====== THE QUEUE ======

(ert-deftest agent-workspace-coordinator-queue/what-waits-and-who-is-there ()
  "A role's: its ready issues nobody has, those in progress and whose, those
busy with one; another role's apart.  Then the workers by what they do, of
all roles; not an agent with a role of its own, nor one made for one job."
  (agent-workspace-test-queue nil
    (let* ((job (agent-workspace--make-agent :name "job" :role "builder" :state 'working :project "/p/"))
           (rob (agent-workspace--make-agent :name "rob" :role "reviewer" :state 'desk :project "/p/"))
           (agents (list (agent-workspace-test-queue--agent "ada" "builder" 'working "b-1")
                         (agent-workspace-test-queue--agent "bob" nil 'nap)
                         (agent-workspace-test-queue--agent "cid" nil 'stuck)
                         (agent-workspace-test-queue--agent "dan" nil 'asleep)
                         (agent-workspace-test-queue--agent "eve" nil 'waking)
                         (agent-workspace-test-queue--agent "ivy" nil 'desk)
                         ;; An issue assigned to it is on its way to it.
                         (agent-workspace-test-queue--agent "kim" nil 'desk)
                         rob job))
           (ivy (nth 5 agents))
           (data (list :ready (list (agent-workspace-test-queue--issue "b-2" '("build"))
                                    (agent-workspace-test-queue--issue "r-1" '("review"))
                                    (agent-workspace-test-queue--issue "b-3" '("build") "")
                                    (agent-workspace-test-queue--issue "b-4" '("build") "kim")
                                    ;; ada just took it.
                                    (agent-workspace-test-queue--issue "b-1" '("build"))
                                    (agent-workspace-test-queue--issue "n-1" '("none")))
                       :doing (list (agent-workspace-test-queue--issue "b-5" '("build") "you"))
                       :updated '(("b-2" . "new") ("b-3" . "new"))))
           (history (make-hash-table :test #'equal)))
      (puthash (nth 1 agents) 200.0 agent-workspace--queue-rested)
      (puthash (nth 3 agents) 100.0 agent-workspace--queue-rested)
      (puthash "b-2" (list :updated "new") history)
      (puthash "b-3" (list :updated "old") history)
      (cl-letf (((symbol-function 'agent-workspace-once-p) (lambda (agent) (eq agent job))))
        (cl-flet ((queue () (agent-workspace--queue-of "/p/" data agents nil history agent-workspace-test-queue--now)))
          (let ((queue (queue)))
            (should (equal (agent-workspace-test-queue--role queue "builder")
                           '(:ready ("b-2" "b-3") :doing ("b-5") :agents ("ada"))))
            (should (equal (agent-workspace-test-queue--role queue "reviewer")
                           '(:ready ("r-1") :doing nil :agents ("rob"))))
            (should (equal (agent-workspace-test-queue--workers queue)
                           '(:workers ("ada" "bob" "cid" "dan" "eve" "ivy" "kim") :free ("bob" "ivy") :starting ("eve")
                             :startable ("dan" "cid") :idle ("dan" "bob" "ivy"))))
            ;; In the order they're given out, whatever their role.
            (should (equal (mapcar (lambda (issue) (cons (plist-get issue :id) (plist-get issue :role)))
                                   (plist-get queue :ready))
                           '(("b-2" . "builder") ("r-1" . "reviewer") ("b-3" . "builder"))))
            (let ((builder (car (plist-get queue :roles))))
              (should (equal (plist-get builder :labels) '("build")))
              (should (equal (mapcar #'car (plist-get builder :since)) '("b-2")))
              (should (equal (plist-get (car (plist-get builder :doing)) :assignee) "you")))
            (should (equal (plist-get queue :agents) agents))
            (should (equal (mapcar #'agent-workspace-agent-name (plist-get queue :running))
                           '("ada" "bob" "eve" "ivy" "kim" "rob" "job"))))
          ;; Being removed: there, but not to be given an issue.
          (puthash ivy (list :going nil) agent-workspace--removals)
          (let ((workers (agent-workspace-test-queue--workers (queue))))
            (should (equal (plist-get workers :free) '("bob")))
            (should (member "ivy" (plist-get workers :workers)))))))))

(ert-deftest agent-workspace-coordinator-queue/about-to-be-free ()
  "A worker whose issue went in the middle of its turn, for a short time: as
it goes on, and as it's just over, its background looked for.  Free then, it's
free alone.  Not one holding an issue, its loop off, its hand raised, asleep,
being removed, or that something waits for; nor one in another turn."
  (agent-workspace-test-queue nil
    (let* ((agent-workspace--given (make-hash-table :test #'eq))
           (time 1000.0)
           (idle t) (queued nil)
           (ken nil)
           (data nil)
           (begin (lambda ()
                    ;; At work on b-1, then its issue handed on.
                    (setq time 1000.0
                          ken (agent-workspace-test-queue--agent "ken" "builder" 'working "b-1"))
                    (agent-workspace--note-issue ken nil)))
           (known (lambda ()
                    (let ((queue (agent-workspace--queue-of "/p/" data (list ken) nil nil time)))
                      (list (mapcar #'cdr (plist-get queue :ending)) (length (plist-get queue :free)))))))
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) time))
                ((symbol-function 'agent-workspace--idle-p) (lambda (_) idle))
                ((symbol-function 'agent-workspace--queued-p) (lambda (_) queued))
                ((symbol-function 'agent-workspace--issue-left) #'ignore)
                ((symbol-function 'agent-workspace-once-p) #'ignore)
                (agent-workspace--state-change-handlers nil)
                (agent-workspace--change-handlers '(agent-workspace--queue-changed-h)))
        (setq ken (agent-workspace-test-queue--agent "ken" "builder" 'working "b-1"))
        (should (equal (funcall known) '(nil 0)))
        (funcall begin)
        (should (equal (funcall known) '((1030.0) 0)))
        ;; Its time doesn't begin again, and ends.
        (setq time 1029.0)
        (agent-workspace--note-issue ken nil)
        (should (equal (funcall known) '((1030.0) 0)))
        (setq time 1030.0)
        (should (equal (funcall known) '(nil 0)))
        ;; Its turn over: what it left in the background looked for, then free.
        (funcall begin)
        (setq idle nil)
        (agent-workspace--set-state ken 'done)
        (should (equal (funcall known) '((1030.0) 0)))
        (setq idle t)
        (should (equal (funcall known) '(nil 1)))
        ;; Another turn isn't that one's end.
        (agent-workspace--set-state ken 'working)
        (should (equal (funcall known) '(nil 0)))
        ;; The issues fetched before have its issue in progress still, turn
        ;; over or not; fetched since, it holds that one.
        (funcall begin)
        (setq data (list :started 999.0 :doing (list (agent-workspace-test-queue--issue "b-1" '("build") "ken"))))
        (should (equal (funcall known) '((1030.0) 0)))
        (agent-workspace--set-state ken 'done)
        (should (equal (funcall known) '((1030.0) 0)))
        (plist-put data :started 1001.0)
        (should (equal (funcall known) '(nil 0)))
        ;; One assigned to it is on its way to it.
        (setq data (list :started 999.0 :ready (list (agent-workspace-test-queue--issue "b-2" '("build") "ken"))))
        (should (equal (funcall known) '(nil 0)))
        (setq data nil)
        (dolist (state '(hand waiting stuck asleep))
          (funcall begin)
          (agent-workspace--set-state ken state)
          (should-not (car (funcall known)))
          (agent-workspace--set-state ken 'working)
          (should-not (car (funcall known))))
        (dolist (kept (list (lambda () (setf (agent-workspace-agent-loop ken) nil))
                            (lambda () (setq queued t))
                            (lambda () (puthash ken '("b-9" "Given" nil) agent-workspace--given))
                            (lambda () (puthash ken (list :going nil) agent-workspace--removals))
                            (lambda () (agent-workspace--note-issue ken "b-3"))))
          (setq queued nil)
          (funcall begin)
          (should (car (funcall known)))
          (funcall kept)
          (should-not (car (funcall known))))))))

(ert-deftest agent-workspace-coordinator-queue/what-no-agent-does ()
  "An issue at a step that code does, a script or a merge, or at one of yours,
and an epic, are in no role's queue, whatever labels they have: no agent is
added for them.  At its role's step, an issue is in that role's."
  (agent-workspace-test-queue (cons agent-workspace-test-flows--shipped agent-workspace-test-flows--data)
    (cl-letf (((symbol-function 'agent-workspace-once-p) #'ignore))
      (let* ((ready (lambda (&rest issues)
                      (agent-workspace--queue-of "/p/" (list :ready issues) nil nil nil agent-workspace-test-queue--now)))
             (code (funcall ready
                            (agent-workspace-test-queue--issue "s-1" '("flow:shipped" "step:publish"))
                            (agent-workspace-test-queue--issue "s-2" '("flow:shipped" "step:merge"))
                            (agent-workspace-test-queue--issue "s-3" '("flow:shipped" "step:merge" "build"))
                            (agent-workspace-test-queue--issue "t-1" '("flow:ticket" "step:approve"))
                            (agent-workspace-test-queue--issue "e-1" '("build") nil "epic")))
             (build (funcall ready (agent-workspace-test-queue--issue "s-4" '("flow:shipped" "step:build" "build")))))
        (dolist (role '("builder" "reviewer" "tester"))
          (should-not (plist-get (agent-workspace-test-queue--role code role) :ready)))
        (should (equal (plist-get (agent-workspace-test-queue--role build "builder") :ready) '("s-4")))
        (cl-flet ((actions (queue)
                    (mapcar (lambda (decision) (plist-get decision :action))
                            (let ((options '(:add-after-minutes 0 :down-to-one-after-minutes 15
                                             :down-to-zero-after-minutes 60 :max-per-role 3 :max-agents 8)))
                              (cl-letf (((symbol-function 'agent-workspace-coordinator-queue) (lambda (&rest _) queue))
                                        ((symbol-function 'agent-workspace-agents) #'ignore))
                                (agent-workspace--scaling-decide
                                 (agent-workspace--scaling-facts "/p/" options agent-workspace-test-queue--now)
                                 options agent-workspace-test-queue--now))))))
          ;; The pool's last.
          (should (equal (actions code) '(stay stay stay stay stay)))
          (should (equal (actions build) '(add stay stay stay stay))))))))

(ert-deftest agent-workspace-coordinator-queue/not-known ()
  "Its app not open, its issues not fetched or bd failing: why, each role's
name alone, and the crew, but those gone home."
  (agent-workspace-test-queue nil
    (let* ((app nil)
           (issues (generate-new-buffer " issues"))
           (ada (agent-workspace-test-queue--agent "ada" "builder" 'desk))
           (crew (list ada (agent-workspace-test-queue--agent "rex" "builder" 'home))))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-workspace--app) (lambda (&rest _) app))
                    ((symbol-function 'agent-workspace--issues-buffer) (lambda (&rest _) issues))
                    ((symbol-function 'agent-workspace-issues-data) #'ignore)
                    ((symbol-function 'agent-workspace-agents) (lambda (&rest _) crew)))
            (cl-flet ((why ()
                        (let ((queue (agent-workspace-coordinator-queue "/p/")))
                          (should (equal (plist-get queue :agents) (list ada)))
                          (should (equal (car (plist-get queue :roles)) '(:role "builder")))
                          (plist-get queue :unknown))))
              (should (equal (why) "its app isn't open in Emacs"))
              (setq app t)
              (should (equal (why) "its issues aren't fetched yet"))
              (with-current-buffer issues (setq agent-workspace--issues-data '(:error "bd")))
              (should (equal (why) "bd didn't give its issues"))))
        (kill-buffer issues)))))

(provide 'agent-workspace-coordinator-queue-tests)

;;; agent-workspace-coordinator-queue-tests.el ends here
