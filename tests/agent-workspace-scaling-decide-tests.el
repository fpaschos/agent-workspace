;;; agent-workspace-scaling-decide-tests.el --- Tests for Agent workspace: which role needs a worker  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-scaling-decide.el: whether each role gets a worker, whether
;; the pool loses one, and why.  The rules, from figures and a time: an issue a
;; free worker can take adds nobody; a role's first worker, one more after a
;; wait, not for a short burst, not for a role that isn't the bottleneck, whose
;; work is held up after it, or that one more doesn't help; a role's own time;
;; the pool's min; an idle worker that goes; each limit reached and not, named,
;; the last place too; the roles left out.  Then what it knows: the queue a new
;; worker would take from, a wait only once its history is read, idle since
;; when, where a role's work goes on to; nothing run and nobody started or
;; removed.

;;; Code:

(require 'agent-workspace-test-helper)

;; ====== HELPERS ======

(defconst agent-workspace-test-decide--now 1000000.0
  "The time the tests decide at.")

(defun agent-workspace-test-decide--ago (minutes)
  "MINUTES before the tests' time."
  (- agent-workspace-test-decide--now (* 60 minutes)))

(defun agent-workspace-test-decide--in (minutes)
  "MINUTES after the tests' time."
  (+ agent-workspace-test-decide--now (* 60 minutes)))

(defun agent-workspace-test-decide--row (role &rest keys)
  "ROLE's figures: one worker busy with it, nothing ready, with KEYS instead.
:waited MINUTES for :since; :left as :running and :ready make it, unless
said."
  (let ((running (if (plist-member keys :running) (plist-get keys :running) 1))
        (ready (or (plist-get keys :ready) 0))
        (waited (plist-get keys :waited)))
    (append keys
            (list :role role :labels (list role) :running running :ready ready :left (+ ready running) :pace 1800
                  :since (and waited (agent-workspace-test-decide--ago waited))))))

(defun agent-workspace-test-decide--facts (rows options)
  "The facts of ROWS, a crew of workers alone, and what OPTIONS say of it.
Beside the workers busy with ROWS' issues: :free and :starting, how many;
:ending, in how many minutes each about to be free no longer counts;
:startable, names; :rests, the idle ones that aren't pinned, the longest
idle first: \((\"ken\" . 20) (\"ada\" . 4)), in minutes; :pinned, how many
idle ones are.  :crew and :crew-up, how many agents it has, and that run;
:places, how many workers there may be; :order, the ready issues' roles;
:tried, when the pool's next try may be."
  (cl-flet ((all (key) (apply #'+ (mapcar (lambda (row) (or (plist-get row key) 0)) rows))))
    (let* ((get (apply-partially #'plist-get options))
           (busy (all :running))
           (startable (funcall get :startable))
           (rests (funcall get :rests))
           (pinned (or (funcall get :pinned) 0))
           (free (or (funcall get :free) 0))
           (up (+ busy (max free (- (+ (length rests) pinned) (length startable))) (or (funcall get :starting) 0)
                  (length (funcall get :ending))))
           (count (or (funcall get :count) (+ up (length startable))))
           (counts (mapcar (lambda (row) (cons (plist-get row :role) (plist-get row :running))) rows)))
      (list :roles rows
            :agents (or (funcall get :crew) count)
            :ready (or (funcall get :order)
                       (apply #'append (mapcar (lambda (row) (make-list (plist-get row :ready) (plist-get row :role))) rows)))
            :pool (list :places (or (funcall get :places) (funcall get :max-agents) 8) :busy busy
                        :agents (or (funcall get :crew) count) :up (or (funcall get :crew-up) (funcall get :crew) up)
                        :counts counts :working counts
                        :max (seq-keep (lambda (row) (and (plist-get row :max) (cons (plist-get row :role) (plist-get row :max))))
                                       rows)
                        :options options)
            :workers (list :count count :free free :starting (or (funcall get :starting) 0) :startable startable
                           :ending (mapcar #'agent-workspace-test-decide--in (funcall get :ending))
                           :idle (+ (length rests) pinned) :pinned pinned
                           :going (mapcar (pcase-lambda (`(,name . ,minutes))
                                            (cons name (agent-workspace-test-decide--ago minutes)))
                                          rests)
                           :tried-until (funcall get :tried))))))

(defun agent-workspace-test-decide--decided (rows &rest options)
  "What's decided of ROWS with OPTIONS over the tests' own, a decision each.
The pool's last.  The tests' own: 15 and 60 minutes idle, not the defaults,
so that which of the two a worker went by shows.  OPTIONS: scaling's, and
those of `agent-workspace-test-decide--facts'."
  (let ((options (append options '(:add-after-minutes 10 :down-to-one-after-minutes 15 :down-to-zero-after-minutes 60
                                   :max-per-role 3 :max-agents 8))))
    (agent-workspace--scaling-decide (agent-workspace-test-decide--facts rows options) options
                                     agent-workspace-test-decide--now)))

(defun agent-workspace-test-decide--all (rows &rest options)
  "`agent-workspace-test-decide--decided' of ROWS with OPTIONS, the roles' alone."
  (butlast (apply #'agent-workspace-test-decide--decided rows options)))

(defun agent-workspace-test-decide--actions (rows &rest options)
  "The actions `agent-workspace-test-decide--all' gives ROWS with OPTIONS.
Each decision has its reason, on the way."
  (mapcar (lambda (decision)
            (should (stringp (plist-get decision :why)))
            (should-not (string-empty-p (plist-get decision :why)))
            (plist-get decision :action))
          (apply #'agent-workspace-test-decide--all rows options)))

(defun agent-workspace-test-decide--said (decision)
  "DECISION in short: (ACTION LIMIT WHY)."
  (list (plist-get decision :action) (plist-get decision :limit) (plist-get decision :why)))

(defun agent-workspace-test-decide--one (row &rest options)
  "What's decided of ROW alone with OPTIONS: (ACTION LIMIT WHY)."
  (agent-workspace-test-decide--said (car (apply #'agent-workspace-test-decide--all (list row) options))))

(defun agent-workspace-test-decide--pool (busy &rest options)
  "The pool's decision with BUSY builders at work and OPTIONS.
OPTIONS as `agent-workspace-test-decide--decided' takes them, and :row, more
of the builders' figures."
  (car (last (apply #'agent-workspace-test-decide--decided
                    (list (apply #'agent-workspace-test-decide--row "builder" :running busy (plist-get options :row)))
                    options))))

;; ====== A FREE WORKER FIRST ======

(ert-deftest agent-workspace-scaling-decide/a-free-worker-adds-nobody ()
  "An issue a free worker can take, or one that starts, adds nobody, whatever
its role and however long it waited; those they can't all take do.  Each takes
one, in the order they're given out."
  (cl-flet ((roles (&rest options)
              (apply #'agent-workspace-test-decide--all
                     (list (agent-workspace-test-decide--row "builder" :running 0 :ready 1 :waited 300)
                           (agent-workspace-test-decide--row "reviewer" :running 0 :ready 1 :waited 300))
                     options)))
    (should (equal (mapcar #'agent-workspace-test-decide--said (roles :free 2))
                   '((stay nil "1 issue is ready, and 1 worker is free to take the next")
                     (stay nil "1 issue is ready, and 1 worker is free to take the next"))))
    (should (equal (mapcar #'agent-workspace-test-decide--said (roles :free 1 :starting 1))
                   '((stay nil "1 issue is ready, and 1 worker is free to take the next")
                     (stay nil "1 issue is ready, and a worker is starting already"))))
    (should (equal (mapcar (lambda (one) (plist-get one :action)) (roles :free 1)) '(stay add)))
    (should (equal (mapcar (lambda (one) (plist-get one :action)) (roles :free 1 :order '("reviewer" "builder")))
                   '(add stay))))
  ;; Its role left out: a free one takes it all the same.
  (should (string-search "1 worker is free"
                         (nth 2 (agent-workspace-test-decide--one
                                 (agent-workspace-test-decide--row "builder" :running 0 :ready 1)
                                 :free 1 :exclude-roles '("builder")))))
  ;; One that may not take it, its role at its limit: the limit is said.
  (should (eq (nth 1 (agent-workspace-test-decide--one
                      (agent-workspace-test-decide--row "builder" :running 3 :ready 2 :waited 300 :left 40) :free 1))
              'max-per-role)))

(ert-deftest agent-workspace-scaling-decide/one-about-to-be-free-adds-nobody ()
  "An issue that a worker whose turn is ending can take adds nobody, until that
no longer counts; two issues and one such worker add one, within the limits.
Those free and starting take theirs first."
  (cl-flet ((roles (&rest options)
              (apply #'agent-workspace-test-decide--all
                     (list (agent-workspace-test-decide--row "builder" :running 0 :ready 1 :waited 300)
                           (agent-workspace-test-decide--row "reviewer" :running 0 :ready 1 :waited 300))
                     options))
            (actions (decisions) (mapcar (lambda (one) (plist-get one :action)) decisions)))
    (let ((decided (roles :ending '(0.4))))
      (should (equal (actions decided) '(stay add)))
      (should (equal (agent-workspace-test-decide--said (car decided))
                     '(stay nil "1 issue is ready, and a worker is about to be free: its turn is ending")))
      (should (= (plist-get (car decided) :until) (agent-workspace-test-decide--in 0.4))))
    (should (equal (mapcar (lambda (one) (plist-get one :limit)) (roles :ending '(0.4) :crew 8))
                   '(nil max-agents)))
    ;; Each its own; a role's, the first that no longer counts.
    (should (equal (mapcar (lambda (one) (plist-get one :until)) (roles :ending '(0.4 0.2)))
                   (list (agent-workspace-test-decide--in 0.4) (agent-workspace-test-decide--in 0.2))))
    (should (= (plist-get (car (agent-workspace-test-decide--all
                                (list (agent-workspace-test-decide--row "builder" :running 0 :ready 2))
                                :ending '(0.4 0.2)))
                          :until)
               (agent-workspace-test-decide--in 0.2)))
    (should (equal (mapcar (lambda (one) (plist-get one :why)) (roles :free 1 :ending '(0.4)))
                   '("1 issue is ready, and 1 worker is free to take the next"
                     "1 issue is ready, and a worker is about to be free: its turn is ending")))
    (should (equal (actions (roles)) '(add add)))))

;; ====== A ROLE'S RULES ======

(ert-deftest agent-workspace-scaling-decide/its-first-worker ()
  "An issue ready for a role no worker is busy with: one, however short its
wait, its history read or not; nothing ready, none."
  (dolist (waited '(nil 0 90))
    (should (equal (agent-workspace-test-decide--one
                    (agent-workspace-test-decide--row "builder" :running 0 :ready 1 :waited waited))
                   '(add nil "1 issue is ready for it, and no worker is busy with one"))))
  (should (equal (agent-workspace-test-decide--one (agent-workspace-test-decide--row "builder" :running 0))
                 '(stay nil "no issue is ready for it"))))

(ert-deftest agent-workspace-scaling-decide/one-more-after-a-wait ()
  "Its oldest issue waiting longer than add_after_minutes: one more.  Up to
it, a short burst however many issues, none; nor with the wait not known, a
worker free to take one, or one starting."
  (cl-flet ((one (options &rest keys)
              (apply #'agent-workspace-test-decide--one
                     (apply #'agent-workspace-test-decide--row "builder" :ready 3 keys) options)))
    (should (equal (one nil :waited 25)
                   '(add nil "3 issues are ready, the oldest for 25m, and they clear in ~1h with 2, not ~2h")))
    (should (equal (one nil :waited 25 :pace nil)
                   '(add nil "3 issues are ready, the oldest for 25m, and no worker is free")))
    (should (eq (car (one nil :waited 10.1)) 'add))
    (should (equal (one nil :waited 10)
                   '(stay nil "3 issues are ready, the oldest for 10m: one more comes after add_after_minutes (10)")))
    (should (eq (car (one nil :waited 1 :ready 30)) 'stay))
    (should (string-search "since when isn't known yet" (nth 2 (one nil))))
    (should (equal (one '(:free 1) :waited 25)
                   '(stay nil "3 issues are ready, and 1 worker is free to take the next")))
    (should (equal (one '(:starting 1) :waited 25)
                   '(stay nil "3 issues are ready, and a worker is starting already")))
    (should (eq (car (one '(:add-after-minutes 30) :waited 25)) 'stay))))

(ert-deftest agent-workspace-scaling-decide/clearly-sooner ()
  "One more only if its issues clear a quarter sooner, or an hour, and 5
minutes at least."
  (pcase-dolist (`(,left ,running ,pace ,sooner)
                 '((4 1 1080 t)
                   ;; 3 rounds, 3 with one more.
                   (9 3 1080 nil)
                   ;; 4 rounds, 3: a quarter. 5, 4: less.
                   (12 3 600 t) (12 3 nil t)
                   (20 4 600 nil) (20 4 nil nil)
                   ;; 10 rounds, 8, of 30m: an hour.
                   (40 4 1800 t) (40 4 1700 nil)
                   ;; A half, but of 4 minutes; of 5.
                   (2 1 240 nil) (2 1 300 t)
                   (2 0 240 t)))
    (should (eq (and (agent-workspace--scaling-sooner-p (list :left left :running running :pace pace)) t) sooner)))
  (should (equal (agent-workspace-test-decide--one
                  (agent-workspace-test-decide--row "builder" :running 3 :ready 6 :waited 25) :max-per-role 9)
                 '(stay nil "6 issues are ready, the oldest for 25m, but one more wouldn't clear them clearly sooner (~1h 30m with 4, ~1h 30m now)"))))

(ert-deftest agent-workspace-scaling-decide/the-bottleneck-first ()
  "One more goes to the role whose issues wait longest alone; to none before
a role its work goes on to that holds the work up, at its limit or left out
of scaling too; a role at its limit leaves the place to the next."
  (let ((builder (agent-workspace-test-decide--row "builder" :ready 3 :waited 300 :onward '("reviewer")))
        (tester (agent-workspace-test-decide--row "tester" :ready 2 :waited 30))
        (reviewer (lambda (&rest keys) (apply #'agent-workspace-test-decide--row "reviewer" :ready 2 keys))))
    (should (equal (agent-workspace-test-decide--actions (list tester builder)) '(stay add)))
    (should (equal (plist-get (car (agent-workspace-test-decide--all (list tester builder))) :why)
                   "2 issues are ready, but the builders come first: their issues have waited longer"))
    ;; The review holds the builders up, though their issues wait longer.
    (should (equal (agent-workspace-test-decide--actions (list builder (funcall reviewer :waited 25))) '(stay add)))
    (should (equal (plist-get (car (agent-workspace-test-decide--all (list builder (funcall reviewer :waited 25)))) :why)
                   "the work is held up after it: 2 issues are ready for the reviewers, the oldest for 25m"))
    (dolist (options '((:roles (("reviewer" :max 1))) (:exclude-roles ("reviewer"))))
      (should (equal (apply #'agent-workspace-test-decide--actions (list builder (funcall reviewer :waited 25)) options)
                     '(stay stay))))
    ;; A short burst there, or a worker free for it: nothing held up.
    (should (equal (agent-workspace-test-decide--actions (list builder (funcall reviewer :waited 5))) '(add stay)))
    (should (equal (agent-workspace-test-decide--actions (list builder (funcall reviewer :waited 25))
                                                         :free 1 :order '("reviewer" "builder" "builder" "builder" "reviewer"))
                   '(add stay)))
    ;; Not where the builders' work goes: at its limit, the next's turn.
    (should (equal (agent-workspace-test-decide--actions (list builder tester) :roles '(("builder" :max 1))) '(stay add)))
    ;; A first worker isn't held up.
    (should (equal (agent-workspace-test-decide--actions
                    (list (agent-workspace-test-decide--row "builder" :running 0 :ready 1 :waited 5 :onward '("reviewer"))
                          (funcall reviewer :waited 25)))
                   '(add add)))))

(ert-deftest agent-workspace-scaling-decide/woken-before-one-is-added ()
  "A worker that doesn't run is woken instead of a new one, whatever it did
before: at once for a role no worker is busy with, else once its issues
wait.  max_agents counts those that run then, as it adds nobody."
  (cl-flet ((one (options &rest keys)
              (car (apply #'agent-workspace-test-decide--all
                          (list (apply #'agent-workspace-test-decide--row "builder" (append keys '(:ready 3)))) options))))
    (should (equal (one '(:startable ("ken" "ada")) :running 0)
                   '(:role "builder" :action wake :why "3 issues are ready for it, and no worker is busy with one"
                     :limit nil :agent "ken")))
    (should (eq (plist-get (one '(:startable ("ken")) :waited 5) :action) 'stay))
    (should (equal (plist-get (one '(:startable ("ken")) :waited 25) :agent) "ken"))
    ;; As many agents as there may be, asleep ones too: woken all the same.
    (should (eq (plist-get (one '(:crew 8 :crew-up 5 :startable ("ken")) :running 0) :action) 'wake))
    (should (eq (plist-get (one '(:crew 8 :crew-up 5) :running 0) :limit) 'max-agents))
    (should (eq (plist-get (one '(:crew 9 :crew-up 8 :startable ("ken")) :running 0) :limit) 'max-agents))
    (let ((full (one '(:startable ("ken")) :running 3 :waited 25 :ready 40 :pace 36000)))
      (should (eq (plist-get full :limit) 'max-per-role))
      (should (string-suffix-p ", but 3 builders run already, and max_per_role is 3" (plist-get full :why)))))
  ;; Two roles, one asleep: the next one is added.
  (should (equal (agent-workspace-test-decide--actions
                  (list (agent-workspace-test-decide--row "builder" :running 0 :ready 1 :waited 5)
                        (agent-workspace-test-decide--row "reviewer" :running 0 :ready 1 :waited 1))
                  :startable '("ken"))
                 '(wake add))))

(ert-deftest agent-workspace-scaling-decide/a-try-that-failed ()
  "Its last one didn't start: none till its next try, saying when; the
bottleneck's place goes to the next role."
  (let* ((later (agent-workspace-test-decide--in 8))
         (builder (agent-workspace-test-decide--row "builder" :ready 3 :waited 300 :tried-until later))
         (tester (agent-workspace-test-decide--row "tester" :ready 3 :waited 30)))
    (should (equal (agent-workspace-test-decide--one
                    (agent-workspace-test-decide--row "builder" :running 0 :ready 1 :tried-until later))
                   '(stay nil "1 issue is ready for it, and no worker is busy with one, but the last one didn't start: the next try in 8m")))
    (should (equal (agent-workspace-test-decide--actions (list builder tester)) '(stay add)))))

(ert-deftest agent-workspace-scaling-decide/its-own-time ()
  "A role's own add_after_minutes, for it alone, named in the reason; the
crew's for the other roles.  Work held up further on: by that role's own, not
by the one waiting's."
  (cl-flet ((one (role &rest keys)
              (agent-workspace-test-decide--one (apply #'agent-workspace-test-decide--row role :ready 3 keys)
                                                :roles '(("builder" :add-after-minutes 2)))))
    (should (equal (one "builder" :waited 3)
                   '(add nil "3 issues are ready, the oldest for 3m, past its add_after_minutes in roles (2), and they clear in ~1h with 2, not ~2h")))
    (should (equal (one "builder" :waited 2)
                   '(stay nil "3 issues are ready, the oldest for 2m: one more comes after its add_after_minutes in roles (2)")))
    (should (equal (one "tester" :waited 3)
                   '(stay nil "3 issues are ready, the oldest for 3m: one more comes after add_after_minutes (10)"))))
  (let ((rows (list (agent-workspace-test-decide--row "builder" :ready 3 :waited 300 :onward '("reviewer"))
                    (agent-workspace-test-decide--row "reviewer" :ready 2 :waited 5))))
    (should (equal (agent-workspace-test-decide--actions rows :roles '(("builder" :add-after-minutes 1))) '(add stay)))
    (should (equal (agent-workspace-test-decide--actions rows :roles '(("reviewer" :add-after-minutes 3))) '(stay add)))
    (should (equal (plist-get (car (agent-workspace-test-decide--all rows :roles '(("reviewer" :add-after-minutes 3)))) :why)
                   "the work is held up after it: 2 issues are ready for the reviewers, the oldest for 5m, past its add_after_minutes in roles (3)"))))

;; ====== ONE FEWER ======

(ert-deftest agent-workspace-scaling-decide/down-once-idle ()
  "Idle for down_to_one_after_minutes, one of several goes, busy ones
counted; for down_to_zero_after_minutes, the last too.  None idle, or an
issue a worker takes soon: nobody."
  (cl-flet ((one (busy &rest options)
              (agent-workspace-test-decide--said (apply #'agent-workspace-test-decide--pool busy options))))
    (should (equal (one 2 :rests '(("ken" . 15)))
                   '(remove nil "ken has been idle for 15m, and it goes after down_to_one_after_minutes (15)")))
    (should (equal (one 2 :rests '(("ken" . 14)))
                   '(stay nil "ken has been idle for 14m: it goes after down_to_one_after_minutes (15)")))
    (should (equal (one 0 :rests '(("ken" . 59)))
                   '(stay nil "ken has been idle for 59m: it goes after down_to_zero_after_minutes (60)")))
    (should (equal (one 0 :rests '(("ken" . 60)))
                   '(remove nil "ken has been idle for 1h, and it goes after down_to_zero_after_minutes (60)")))
    (should (equal (one 0) '(stay nil "the crew has no worker")))
    (should (equal (one 1) '(stay nil "the crew's worker isn't idle")))
    (should (equal (one 2) '(stay nil "none of the workers is idle")))
    (should (equal (one 1 :rests '(("ken" . 90)) :free 1 :row '(:ready 1))
                   '(stay nil "an issue is ready for a worker")))
    ;; One held by a limit, or that nobody is added for: nobody takes it.
    (should (eq (car (one 3 :rests '(("ken" . 90)) :free 1 :row '(:ready 1 :waited 90 :left 40))) 'remove))
    ;; All pinned: nobody.
    (should (equal (one 0 :pinned 1) '(stay nil "the crew's worker is pinned")))
    (should (equal (one 0 :pinned 2) '(stay nil "the workers are all pinned")))
    (should (equal (one 1 :pinned 1) '(stay nil "the idle worker is pinned")))
    (should (equal (plist-get (agent-workspace-test-decide--pool 0 :pinned 1 :rests '(("ken" . 90) ("ada" . 90))) :agents)
                   '("ken" "ada")))
    ;; To 0 set before to 1: it holds for several too.
    (should (eq (car (one 1 :rests '(("ken" . 6)) :down-to-zero-after-minutes 5)) 'remove))))

(ert-deftest agent-workspace-scaling-decide/each-by-its-own-idle-time ()
  "One at work, or idle since later, keeps no other: grace works, linus has
been idle for 10 minutes and ivan for 4, so linus goes now, ivan in 6
minutes, and grace stays.  Then the last one, by the longer time.  Those
that may go say why each; one whose time isn't over isn't among them."
  (cl-flet ((one (busy rests &rest options)
              (let ((decision (apply #'agent-workspace-test-decide--pool busy :rests rests
                                     :down-to-one-after-minutes 10 :down-to-zero-after-minutes 30 options)))
                (mapcar (lambda (key) (plist-get decision key)) '(:action :agents :until :why)))))
    (should (equal (one 1 '(("linus" . 10) ("ivan" . 4)))
                   '(remove ("linus") nil
                            "linus has been idle for 10m, and it goes after down_to_one_after_minutes (10)")))
    (should (equal (one 1 '(("ivan" . 4)))
                   (list 'stay '("ivan") (agent-workspace-test-decide--in 6)
                         "ivan has been idle for 4m: it goes after down_to_one_after_minutes (10)")))
    ;; Alone, it's the last: the longer time.
    (should (equal (one 0 '(("ivan" . 10)))
                   (list 'stay '("ivan") (agent-workspace-test-decide--in 20)
                         "ivan has been idle for 10m: it goes after down_to_zero_after_minutes (30)")))
    (should (eq (car (one 0 '(("ivan" . 30)))) 'remove))
    ;; An issue ready: nobody, whoever's time is over.
    (let ((ready (one 1 '(("linus" . 90)) :free 1 :row '(:ready 1 :waited 1))))
      (should (eq (car ready) 'stay))
      (should-not (nth 1 ready))))
  (let ((both (agent-workspace-test-decide--pool 1 :rests '(("linus" . 40) ("ivan" . 20) ("joan" . 4)))))
    (should (equal (plist-get both :agents) '("linus" "ivan")))
    (should (equal (agent-workspace--scaling-why both "ivan")
                   "ivan has been idle for 20m, and it goes after down_to_one_after_minutes (15)"))
    (should (equal (agent-workspace--scaling-why both "linus") (plist-get both :why)))))

(ert-deftest agent-workspace-scaling-decide/a-minute-by-default ()
  "With the default options, a worker idle for less than a minute stays, one
idle for a minute goes: one of several, and the last one."
  (pcase-dolist (`(,busy ,key) '((1 "down_to_one_after_minutes") (0 "down_to_zero_after_minutes")))
    (cl-flet ((decided (seconds)
                (apply #'agent-workspace-test-decide--pool busy :rests (list (cons "ken" (/ seconds 60.0)))
                       (agent-workspace--scaling-settings #'ignore))))
      (ert-info (key)
        (let ((before (decided 59))
              (after (decided 60)))
          (should (eq (plist-get before :action) 'stay))
          (should (string-search (format "it goes after %s (1)" key) (plist-get before :why)))
          (should (equal (plist-get before :until) (agent-workspace-test-decide--in (/ 1 60.0))))
          (should (eq (plist-get after :action) 'remove))
          (should (equal (plist-get after :agents) '("ken")))
          (should (equal (plist-get after :why)
                         (format "ken has been idle for 1m, and it goes after %s (1)" key))))))))

;; ====== ITS MIN ======

(ert-deftest agent-workspace-scaling-decide/never-below-its-min ()
  "Idle however long, the pool keeps the sum of its roles' mins, those asleep
or pinned counted; one above it goes.  A role that never scales has none."
  (let ((rows (list (agent-workspace-test-decide--row "lead" :running 0 :leads t)
                    (agent-workspace-test-decide--row "builder" :running 0)
                    (agent-workspace-test-decide--row "reviewer" :running 0)))
        (roles '(("lead" :min 4) ("builder" :min 1) ("reviewer" :min 1))))
    (cl-flet ((pool (&rest options)
                (agent-workspace-test-decide--said
                 (car (last (apply #'agent-workspace-test-decide--decided rows :roles roles options))))))
      (should (equal (pool :rests '(("ken" . 900) ("ada" . 900)))
                     '(stay nil "the crew has 2 workers, and the mins in roles add up to 2")))
      (should (equal (pool :rests '(("ken" . 900)) :pinned 1)
                     '(stay nil "the crew has 2 workers, and the mins in roles add up to 2")))
      (should (eq (car (pool :rests '(("ken" . 900) ("ada" . 900)) :startable '("ken" "ada"))) 'stay))
      (should (eq (car (pool :rests '(("ken" . 900) ("ada" . 900) ("eve" . 900)))) 'remove))
      (should (eq (car (pool :rests '(("ken" . 900) ("ada" . 900)) :exclude-roles '("reviewer"))) 'remove)))))

(ert-deftest agent-workspace-scaling-decide/up-to-its-min ()
  "Fewer workers than its min: one more, with no issue ready and no wait, one
of its asleep left so; within max_agents, named; not while its last try
failed."
  (cl-flet ((one (min busy &rest options)
              (agent-workspace-test-decide--said
               (apply #'agent-workspace-test-decide--pool busy :roles `(("builder" :min ,min)) options))))
    (should (equal (one 1 0) '(add nil "the crew has no worker, and the mins in roles add up to 1")))
    (should (equal (one 2 1) '(add nil "the crew has 1 worker, and the mins in roles add up to 2")))
    ;; Asleep: it counts, and isn't woken.
    (should (eq (car (one 1 0 :startable '("ken"))) 'stay))
    (should (eq (car (one 2 0 :startable '("ken"))) 'add))
    (should (equal (one 1 0 :crew 8)
                   '(stay max-agents "the crew has no worker, and the mins in roles add up to 1, but the crew has 8 agents, and max_agents is 8")))
    (should (string-search "the last one didn't start"
                           (nth 2 (one 1 0 :tried (agent-workspace-test-decide--in 8)))))
    ;; One added for an issue counts up to it: one at a time.
    (should-not (memq (car (one 1 0 :row '(:ready 1))) '(add wake)))
    (dolist (out '((:leads t) (:labels nil)))
      (should (eq (car (one 1 0 :row out)) 'stay)))
    (should (eq (car (one 1 0 :exclude-roles '("builder"))) 'stay))))

(ert-deftest agent-workspace-scaling-decide/a-min-out-of-reach ()
  "A min that max_agents stops changes nothing else: an asleep worker is
woken for the waiting issues, as with no min."
  (let ((rows (list (agent-workspace-test-decide--row "builder" :ready 6 :waited 90))))
    (dolist (options '((:crew 8 :crew-up 5 :startable ("ken")) (:crew 8 :crew-up 5 :startable ("ken") :roles (("builder" :min 3)))))
      (let ((decided (apply #'agent-workspace-test-decide--decided rows options)))
        (should (eq (plist-get (car decided) :action) 'wake))
        (should (eq (plist-get (cadr decided) :limit) (and (plist-get options :roles) 'max-agents)))))))

;; ====== THE LIMITS ======

(ert-deftest agent-workspace-scaling-decide/each-limit ()
  "Each limit stops one more, named, when reached or passed, and not one
short of it; a role's own goes over max_per_role, its file's over none; a
role's first worker has max_agents to fit in too."
  (cl-flet ((one (running options &rest keys)
              (apply #'agent-workspace-test-decide--one
                     (apply #'agent-workspace-test-decide--row "builder" :running running :ready 40 :waited 25 :pace 36000 keys)
                     options)))
    (pcase-dolist (`(,running ,options ,keys ,limit ,why)
                   '((2 nil nil nil nil)
                     (3 nil nil max-per-role "3 builders run already, and max_per_role is 3")
                     ;; Yours, above it: no more.
                     (5 nil nil max-per-role "5 builders run already, and max_per_role is 3")
                     (1 (:roles (("builder" :max 2))) nil nil nil)
                     (2 (:roles (("builder" :max 2))) nil roles "2 builders run already, and its max in roles is 2")
                     (3 (:roles (("builder" :max 4))) nil nil nil)
                     (1 (:roles (("builder" :max 4))) (:max 2) nil nil)
                     (2 (:roles (("builder" :max 4))) (:max 2) max "2 builders run already, as many as the role allows")
                     (1 (:max-per-role 1) nil max-per-role "1 builder runs already, and max_per_role is 1")
                     (1 (:crew 7) nil nil nil)
                     (1 (:crew 8) nil max-agents "the crew has 8 agents, and max_agents is 8")
                     (1 (:crew 11) nil max-agents "the crew has 11 agents, and max_agents is 8")
                     (0 (:crew 7) nil nil nil)
                     (0 (:crew 8) nil max-agents "the crew has 8 agents, and max_agents is 8")))
      (let ((decided (apply #'one running options keys)))
        (should (equal (list running options (car decided) (cadr decided))
                       (list running options (if limit 'stay 'add) limit)))
        (when why (should (string-suffix-p (concat ", but " why) (nth 2 decided))))))))

(ert-deftest agent-workspace-scaling-decide/the-last-place ()
  "The pool's last place isn't for a role that has a worker busy: its next
issue waits and says so, while a role with none gets it at once.  A pool of
one place keeps none."
  (let ((builder (agent-workspace-test-decide--row "builder" :running 3 :ready 4 :waited 90))
        (options '(:max-per-role 8 :places 4 :crew 4)))
    (should (equal (agent-workspace-test-decide--said (car (apply #'agent-workspace-test-decide--all (list builder) options)))
                   '(stay last-place "4 issues are ready, the oldest for 1h 30m, and they clear in ~1h with 4, not ~1h 30m, but 3 of the pool's 4 places are taken, and the last is kept for a role with no worker busy")))
    (should (equal (apply #'agent-workspace-test-decide--actions
                          (list builder (agent-workspace-test-decide--row "reviewer" :running 0 :ready 1)) options)
                   '(stay add)))
    ;; Two places: the builder's one more, then none.
    (should (eq (car (apply #'agent-workspace-test-decide--one builder (append '(:places 5) options))) 'add)))
  (should (eq (car (agent-workspace-test-decide--one (agent-workspace-test-decide--row "builder" :running 0 :ready 1)
                                                     :places 1))
              'add)))

(ert-deftest agent-workspace-scaling-decide/one-place-left ()
  "Several roles wanting one, a place left in max_agents: the first workers
before one more, the longest wait first; those up to the pool's min between."
  (let ((rows (list (agent-workspace-test-decide--row "builder" :ready 3 :waited 300)
                    (agent-workspace-test-decide--row "tester" :running 0 :ready 1 :waited 5)
                    (agent-workspace-test-decide--row "designer" :running 0 :ready 1 :waited 20))))
    (should (equal (agent-workspace-test-decide--actions rows :crew 5) '(add add add)))
    (should (equal (agent-workspace-test-decide--actions rows :crew 6) '(stay add add)))
    (should (equal (agent-workspace-test-decide--actions rows :crew 7) '(stay stay add)))
    (should (equal (mapcar (lambda (decision) (plist-get decision :limit))
                           (agent-workspace-test-decide--all rows :crew 7))
                   '(max-agents max-agents nil))))
  (let ((decided (agent-workspace-test-decide--decided
                  (list (agent-workspace-test-decide--row "builder" :ready 3 :waited 300)) :crew 7
                  :roles '(("builder" :min 2)))))
    (should (equal (mapcar (lambda (decision) (plist-get decision :action)) decided) '(stay add)))))

(ert-deftest agent-workspace-scaling-decide/the-roles-left-out ()
  "The lead, a role without labels and those of exclude_roles: never one
more, each saying why; the same not left out does."
  (pcase-dolist (`(,keys ,options ,why)
                 '((nil nil nil)
                   ((:leads t) nil "it leads the crew, and no worker leads")
                   ((:labels nil) nil "it has no labels, so no issue is ever ready for it")
                   (nil (:exclude-roles ("builder")) "exclude_roles leaves it out: only a worker that's free takes its issues")))
    (dolist (figures '((:running 0 :ready 1) (:running 1 :ready 3 :waited 90)))
      (let ((decided (apply #'agent-workspace-test-decide--one
                            (apply #'agent-workspace-test-decide--row "builder" (append keys figures)) options)))
        (if why
            (should (equal decided (list 'stay nil why)))
          (should (eq (car decided) 'add)))))))

(ert-deftest agent-workspace-scaling-decide/until-when-it-waits ()
  "What stays only for now says when that's over: a wait's end, by the role's
own time too, a failure's next try; t where nobody knows; nil where it
waits for nothing.  It names the worker that goes then; a limit says itself."
  (cl-flet ((one (row &rest options) (car (apply #'agent-workspace-test-decide--all (list row) options)))
            (row (&rest keys) (apply #'agent-workspace-test-decide--row "builder" keys)))
    (let ((idle (agent-workspace-test-decide--pool 0 :rests '(("grace" . 6) ("ken" . 2)))))
      (should (equal (plist-get idle :until) (agent-workspace-test-decide--in 9)))
      (should (equal (plist-get idle :agents) '("grace"))))
    (should (equal (plist-get (one (row :ready 2 :waited 4)) :until) (agent-workspace-test-decide--in 6)))
    (should (equal (plist-get (one (row :ready 2 :waited 4) :roles '(("builder" :add-after-minutes 20))) :until)
                   (agent-workspace-test-decide--in 16)))
    (should (equal (plist-get (one (row :running 0 :ready 1 :tried-until (agent-workspace-test-decide--in 3))) :until)
                   (agent-workspace-test-decide--in 3)))
    (should (eq (plist-get (one (row :ready 2)) :until) t))
    (should (eq (plist-get (one (row :ready 2 :waited 25) :starting 1) :until) t))
    (dolist (none (list (one (row)) (one (row :ready 1) :free 1) (one (row :running 0)) (one (row :leads t))
                        (agent-workspace-test-decide--pool 0 :pinned 1)
                        (agent-workspace-test-decide--pool 0 :rests '(("ken" . 90)))))
      (should-not (plist-get none :until)))
    (let ((held (one (row :running 3 :ready 4 :waited 25))))
      (should (equal (plist-get held :held) "3 builders run already, and max_per_role is 3"))
      (should-not (plist-get held :until)))))

;; ====== WHAT IT KNOWS ======

(defconst agent-workspace-test-decide--roles
  '(("lead" :leads t) ("builder" :labels ("build") :max 5 :hands-to ("reviewer")) ("reviewer" :labels ("review")))
  "The project's roles.")

(defun agent-workspace-test-decide--agent (name role state &optional issue)
  "An agent NAME in STATE, of no crew, holding ISSUE: a worker, unless it leads.
ROLE: its issue's, or nil."
  (let ((agent (agent-workspace--make-agent :name name :role role :state state :issue issue :project "/p/")))
    (unless (equal role "lead") (agent-workspace--worker-set agent t))
    agent))

(defun agent-workspace-test-decide--iso (minutes)
  "MINUTES before the tests' time, as bd writes it."
  (format-time-string "%Y-%m-%dT%H:%M:%SZ" (agent-workspace-test-decide--ago minutes) t))

(defun agent-workspace-test-decide--issue (id role label minutes &optional assignee)
  "Issue ID of ROLE, LABEL its label, filed MINUTES ago, ASSIGNEE's."
  (list :id id :role role :labels (list label) :assignee assignee :created (agent-workspace-test-decide--iso minutes)))

;; What scaling makes of the coordinator's queue, made of these.
(defun agent-workspace-test-decide--rows (data agents closed history now)
  "The figures of /p/'s roles at NOW, by the coordinator's queue.
DATA, AGENTS, CLOSED and HISTORY: as `agent-workspace--queue-of' takes them."
  (plist-get (agent-workspace-test-decide--known data agents closed history now) :roles))

(defun agent-workspace-test-decide--known (data agents closed history now)
  "What `agent-workspace--scaling-facts' makes of the coordinator's queue.
DATA, AGENTS, CLOSED, HISTORY and NOW: as `agent-workspace--queue-of' takes
them.  No limit of scaling's options."
  (cl-letf (((symbol-function 'agent-workspace-coordinator-queue)
             (lambda (&rest _) (agent-workspace--queue-of "/p/" data agents closed history now)))
            ((symbol-function 'agent-workspace-agents) (lambda (&rest _) agents)))
    (agent-workspace--scaling-facts "/p/" nil now)))

(defun agent-workspace-test-decide--workers (data agents &rest keys)
  "KEYS of the workers' figures, by DATA and AGENTS, the history not read."
  (let ((workers (plist-get (agent-workspace-test-decide--known data agents nil nil agent-workspace-test-decide--now)
                            :workers)))
    (mapcar (lambda (key) (plist-get workers key)) keys)))

(defmacro agent-workspace-test-decide (flows &rest body)
  "BODY with the tests' roles and FLOWS, every loop on, none idle yet."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'agent-workspace-roles) (lambda (&optional _) agent-workspace-test-decide--roles))
             ((symbol-function 'agent-workspace-flows) (lambda (&optional _) ,flows))
             ((symbol-function 'agent-workspace--dispatch-active-p) #'agent-workspace-agent-loop)
             (agent-workspace--queue-rested (make-hash-table :test #'eq)))
     ,@body))

(ert-deftest agent-workspace-scaling-decide/its-figures ()
  "A role's queue is what a worker would take: one sent back, nobody's,
but not one assigned to an agent, nor one you hold.  A wait counts once its
history is read since it last changed.  Its workers are those busy with an
issue of it; the free ones are the pool's."
  (agent-workspace-test-decide nil
    (let* ((ken (agent-workspace-test-decide--agent "ken" nil 'nap))
           (agents (list (agent-workspace-test-decide--agent "ada" "lead" 'desk)
                         (agent-workspace-test-decide--agent "linus" "builder" 'working "b-1")
                         ken
                         (agent-workspace-test-decide--agent "sam" nil 'asleep)
                         (agent-workspace-test-decide--agent "eve" nil 'waking)))
           (data (list :ready (list (agent-workspace-test-decide--issue "r-0" "reviewer" "review" 9)
                                    (agent-workspace-test-decide--issue "b-2" "builder" "build" 500)
                                    (agent-workspace-test-decide--issue "b-3" "builder" "build" 400 "")
                                    (agent-workspace-test-decide--issue "b-4" "builder" "build" 600)
                                    (agent-workspace-test-decide--issue "b-5" "builder" "build" 900 "linus")
                                    (agent-workspace-test-decide--issue "r-1" "reviewer" "review" 900 "you"))
                       :doing (list (agent-workspace-test-decide--issue "b-1" nil "build" 900 "linus")
                                    (agent-workspace-test-decide--issue "b-6" nil "build" 900 "you"))
                       :updated '(("b-2" . "new") ("b-3" . "new") ("b-4" . "new"))))
           (history (make-hash-table :test #'equal))
           (row (lambda (role history)
                  (seq-find (lambda (row) (equal (plist-get row :role) role))
                            (agent-workspace-test-decide--rows data agents nil history
                                                             agent-workspace-test-decide--now)))))
      (dolist (agent agents) (setf (agent-workspace-agent-loop agent) t))
      ;; b-2 handed on, or sent back, 20 minutes ago; b-3 never; b-4 changed since read.
      (puthash "b-2" (list :updated "new" :ready (list :labelled (list (cons "build" (agent-workspace-test-decide--ago 20)))))
               history)
      (puthash "b-4" (list :updated "old") history)
      (let ((builder (funcall row "builder" history)))
        (should (equal (mapcar (lambda (key) (plist-get builder key)) '(:running :ready :left :max :onward :pace))
                       '(1 3 4 5 ("reviewer") nil)))
        (should (= (plist-get builder :since) (agent-workspace-test-decide--ago 20))))
      (puthash "b-3" (list :updated "new") history)
      (should (= (plist-get (funcall row "builder" history) :since) (agent-workspace-test-decide--ago 400)))
      (should-not (plist-get (funcall row "builder" nil) :since))
      (should (equal (mapcar (lambda (key) (plist-get (funcall row "reviewer" history) key)) '(:running :ready :left))
                     '(0 1 1)))
      (should (plist-get (funcall row "lead" history) :leads))
      ;; The lead isn't one of them.
      (should (equal (agent-workspace-test-decide--workers data agents :count :free :starting :startable :idle)
                     '(4 1 1 ("sam") 2)))
      (should (equal (plist-get (agent-workspace-test-decide--known data agents nil nil agent-workspace-test-decide--now)
                                :ready)
                     '("reviewer" "builder" "builder" "builder"))))))

(ert-deftest agent-workspace-scaling-decide/free-to-take-one ()
  "Free is a worker that would be given an issue now.  Not one whose turn
ended with its issue still in progress, by its own or by bd's, nor one with
something typed, queued, in the background or given."
  (agent-workspace-test-decide nil
    (let* ((agent-workspace--given (make-hash-table :test #'eq))
           (held nil)
           (ken (agent-workspace-test-decide--agent "ken" nil 'desk))
           (data (list :ready (list (agent-workspace-test-decide--issue "b-2" "builder" "build" 90))))
           (free (lambda (&rest more) (car (agent-workspace-test-decide--workers (append more data) (list ken) :free))))
           (doing (list (agent-workspace-test-decide--issue "b-1" nil "build" 900 "ken"))))
      (cl-letf (((symbol-function 'agent-workspace--idle-p) (lambda (_) (not held))))
        (should (= (funcall free) 0))
        (setf (agent-workspace-agent-loop ken) t)
        (dolist (state '(desk done nap))
          (setf (agent-workspace-agent-state ken) state)
          (should (= (funcall free) 1))
          ;; By bd's, then by its own.
          (should (= (funcall free :doing doing) 0))
          (setf (agent-workspace-agent-issue ken) "b-1")
          (should (= (funcall free) 0))
          (setf (agent-workspace-agent-issue ken) nil)
          (setq held t)
          (should (= (funcall free) 0))
          (setq held nil)
          (puthash ken '("b-9" "Given" nil) agent-workspace--given)
          (should (= (funcall free) 0))
          (clrhash agent-workspace--given))
        ;; Handed back to it: it takes that one, not the queue's next.
        (push (agent-workspace-test-decide--issue "b-7" "builder" "build" 900 "ken") (plist-get data :ready))
        (should (= (funcall free) 0))))))

(ert-deftest agent-workspace-scaling-decide/one-that-doesn-t-run ()
  "Asleep, or stuck without an issue, its loop on: one to start again.  Its
loop off, or holding an issue: not one.  About to be tried again: starting.
An issue a worker just took isn't ready any more, though the issues were
fetched before."
  (agent-workspace-test-decide nil
    (let* ((agent-workspace--dispatch-runs (make-hash-table :test #'eq))
           (ada (agent-workspace-test-decide--agent "ada" nil 'stuck))
           (ken (agent-workspace-test-decide--agent "ken" nil 'asleep))
           (data (list :ready (list (agent-workspace-test-decide--issue "b-1" "builder" "build" 90)
                                    (agent-workspace-test-decide--issue "b-2" "builder" "build" 90))))
           (figures (lambda () (agent-workspace-test-decide--workers data (list ada ken) :startable :starting :count))))
      (should (equal (funcall figures) '(nil 0 2)))
      (setf (agent-workspace-agent-loop ada) t
            (agent-workspace-agent-loop ken) t)
      (should (equal (funcall figures) '(("ken" "ada") 0 2)))
      (agent-workspace--dispatch-put ada :timer 'soon)
      (should (equal (funcall figures) '(("ken") 1 2)))
      (agent-workspace--dispatch-put ada :timer nil)
      (setf (agent-workspace-agent-issue ada) "b-1"
            (agent-workspace-agent-role ada) "builder")
      (should (equal (funcall figures) '(("ken") 0 2)))
      (should (= (plist-get (seq-find (lambda (row) (equal (plist-get row :role) "builder"))
                                      (agent-workspace-test-decide--rows data (list ada ken) nil nil
                                                                         agent-workspace-test-decide--now))
                            :ready)
                 1)))))

(ert-deftest agent-workspace-scaling-decide/idle-since ()
  "An agent is idle since it came to rest itself, whatever another does: a
session started again doesn't begin it anew, a turn or an issue taken from
it does.  Not at work, or holding an issue."
  (agent-workspace-test-decide nil
    (let* ((ada (agent-workspace-test-decide--agent "ada" "builder" 'working))
           (ken (agent-workspace-test-decide--agent "ken" "builder" 'working))
           (time 0)
           (data nil)
           (idle (lambda ()
                   (mapcar (lambda (agent) (agent-workspace--queue-idle-since agent data 1000)) (list ada ken))))
           (goes (lambda (agent at state)
                   (setq time at)
                   (agent-workspace--set-state agent state))))
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) time))
                ;; Its own handler alone, where the parts' are called.
                (agent-workspace--state-change-handlers nil)
                (agent-workspace--change-handlers
                 (seq-filter (lambda (handler) (eq handler 'agent-workspace--queue-changed-h))
                             agent-workspace--change-handlers)))
        (should agent-workspace--change-handlers)
        (funcall goes ada 100 'done)
        (should (equal (funcall idle) '(100 nil)))
        (funcall goes ken 200 'desk)
        (should (equal (funcall idle) '(100 200)))
        (dolist (state '(nap waking desk asleep waking desk))
          (funcall goes ada 300 state))
        (should (equal (funcall idle) '(100 200)))
        (dolist (busy '(working hand waiting stuck))
          (funcall goes ken 400 busy)
          (should (equal (funcall idle) '(100 nil))))
        (funcall goes ken 500 'nap)
        (should (equal (funcall idle) '(100 500)))
        (setq time 600)
        (agent-workspace--note-issue ada "b-1")
        (should (equal (funcall idle) '(nil 500)))
        (setq time 700)
        (agent-workspace--note-issue ada nil)
        (should (equal (funcall idle) '(700 500)))
        ;; In progress its own, or handed back to it, by bd.
        (dolist (key '(:doing :ready))
          (setq data (list key (list (list :id "b-2" :assignee "ken"))))
          (should (equal (funcall idle) '(700 nil))))
        (setq data (list :ready (list (list :id "b-2" :assignee "you"))))
        (should (equal (funcall idle) '(700 500)))
        ;; Never seen coming to rest: from now on.
        (clrhash agent-workspace--queue-rested)
        (should (equal (funcall idle) '(1000 1000)))))))

(ert-deftest agent-workspace-scaling-decide/who-goes ()
  "The idle workers, each with since when, the longest first; not one at
work, holding an issue, or pinned, nor an agent with a role of its own.  One
whose issue is in review, nobody's or another's, is idle."
  (agent-workspace-test-decide nil
    (let* ((agents (mapcar (pcase-lambda (`(,name ,state ,since))
                             (let ((agent (agent-workspace-test-decide--agent name (and (equal name "ada") "lead") state)))
                               (puthash agent since agent-workspace--queue-rested)
                               agent))
                           '(("ada" nap 10) ("grace" working 1) ("ivan" nap 400) ("linus" asleep 100) ("joan" desk 200)
                             ("ken" nap 50))))
           (figures (lambda (&rest data) (agent-workspace-test-decide--workers data agents :going :count :idle :pinned))))
      (cl-letf (((symbol-function 'agent-workspace-pinned-p)
                 (lambda (agent) (equal (agent-workspace-agent-name agent) "ken"))))
        (should (equal (funcall figures :doing (list (agent-workspace-test-decide--issue "b-1" nil "build" 900 "joan")))
                       '((("linus" . 100) ("ivan" . 400)) 5 3 1)))
        (dolist (reviewer '(nil "eve"))
          (should (equal (car (funcall figures :ready (list (agent-workspace-test-decide--issue
                                                             "b-1" "reviewer" "review" 900 reviewer))))
                         '(("linus" . 100) ("joan" . 200) ("ivan" . 400)))))))))

(ert-deftest agent-workspace-scaling-decide/one-held-or-looked-at-stays ()
  "A worker you hold, or in its minute to look, isn't one that goes, however
long it's idle; why nobody goes says it.  An issue ready while one is in its
minute: nobody is added until that's over, that worker taking it then; once
it's held, one is."
  (agent-workspace-test-decide nil
    (let* ((now agent-workspace-test-decide--now)
           (ivan (agent-workspace-test-decide--agent "ivan" nil 'desk))
           (ken (agent-workspace-test-decide--agent "ken" nil 'nap))
           (agents (list ivan ken))
           (data (list :ready (list (agent-workspace-test-decide--issue "b-1" "builder" "build" 900))))
           (options '(:add-after-minutes 10 :down-to-one-after-minutes 15 :down-to-zero-after-minutes 60
                      :max-per-role 3 :max-agents 8))
           (figures (lambda (&rest keys) (apply #'agent-workspace-test-decide--workers nil agents keys)))
           (builders (lambda ()
                       (let ((facts (agent-workspace-test-decide--known data agents nil nil now)))
                         (agent-workspace-test-decide--said
                          (seq-find (lambda (decision) (equal (plist-get decision :role) "builder"))
                                    (agent-workspace--scaling-decide facts options now)))))))
      (dolist (agent agents)
        (setf (agent-workspace-agent-loop agent) t)
        (puthash agent 1 agent-workspace--queue-rested))
      ;; Its loop alone stands in for this one elsewhere here.
      (cl-letf (((symbol-function 'agent-workspace--dispatch-active-p)
                 (lambda (agent) (and (agent-workspace-agent-loop agent) (not (agent-workspace-on-hold-p agent))))))
        (should (equal (funcall figures :going :kept) '((("ivan" . 1) ("ken" . 1)) nil)))
        (agent-workspace--hold-set ken t "builder")
        (puthash ivan (list :until (+ now 40)) agent-workspace--looks)
        (unwind-protect
            (progn
              (should (equal (funcall figures :going :looks :free) (list nil (list (+ now 40)) 0)))
              (should (equal (sort (car (funcall figures :kept)) #'string<) '(held look)))
              (should (equal (funcall builders)
                             '(stay nil "1 issue is ready, and a worker is about to be free: its step has just ended, and its chat is on screen"))))
          (remhash ivan agent-workspace--looks))
        (agent-workspace--hold-set ivan t)
        (should (equal (funcall figures :going :kept :startable) '(nil (held held) nil)))
        (should (equal (funcall builders) '(add nil "1 issue is ready for it, and no worker is busy with one"))))))
  (cl-flet ((why (&rest workers) (cdr (agent-workspace--scaling-judge-kept workers))))
    (should (equal (why :count 1 :idle 1 :pinned 0 :kept '(held)) '("the crew's worker is held")))
    (should (equal (why :count 3 :idle 1 :pinned 0 :kept '(held)) '("the idle worker is held")))
    (should (equal (why :count 3 :idle 2 :pinned 0 :kept '(held held)) '("the idle workers are held")))
    (should (equal (why :count 3 :idle 2 :pinned 1 :kept '(held pinned)) '("the idle workers are pinned or held")))
    (should (equal (why :count 3 :idle 2 :pinned 0 :kept '(held look) :looks '(90 60))
                   '("the step of an idle worker has just ended, and its chat is on screen" 60)))))

(ert-deftest agent-workspace-scaling-decide/where-its-work-goes-on ()
  "By the flows' steps after a role's, not back; without flows, by
hands-to, and theirs, \"any\" aside; not two that go on to each other."
  (let ((flows '(("build" :name "build"
                  :jobs (("open" :name "open" :role "user" :outcomes (("done" . continue)))
                         ("build" :name "build" :needs ("open") :role "builder" :outcomes (("done" . continue)))
                         ("test" :name "test" :needs ("build") :role "tester" :outcomes (("done" . continue)))
                         ("review" :name "review" :needs ("test") :role "reviewer"
                          :outcomes (("merged" . end) ("changes" rerun "build"))))))))
    (cl-letf (((symbol-function 'agent-workspace-roles)
               (lambda (&optional _) '(("builder" :hands-to ("tester")) ("tester" :hands-to ("reviewer"))
                                       ("reviewer") ("planner" :hands-to ("any"))
                                       ("writer" :hands-to ("editor")) ("editor" :hands-to ("writer" "reviewer"))))))
      (cl-letf (((symbol-function 'agent-workspace-flows) (lambda (&optional _) flows)))
        (should (equal (agent-workspace--scaling-onward "/p/")
                       '(("builder" "tester" "reviewer") ("tester" "reviewer") ("reviewer") ("planner")
                         ("writer") ("editor")))))
      (cl-letf (((symbol-function 'agent-workspace-flows) #'ignore))
        (should (equal (agent-workspace--scaling-onward "/p/")
                       '(("builder" "tester" "reviewer") ("tester" "reviewer") ("reviewer") ("planner")
                         ("writer" "reviewer") ("editor" "reviewer"))))))))

(ert-deftest agent-workspace-scaling-decide/a-project-s-decisions ()
  "A project's, from its issue list, its pulse and its crew: a decision a
role, then the pool's, no process run, the crew as it was.  Its app not open, its issues not
fetched or bd failing: every role stays, saying so."
  (agent-workspace-test-decide nil
    (let* ((app nil)
           (issues (generate-new-buffer " issues"))
           (pulse (generate-new-buffer " pulse"))
           (project (file-name-as-directory (file-truename agent-workspace-test-tmp)))
           (agent-workspace--crews (make-hash-table :test #'equal))
           (crew (list (agent-workspace-test-decide--agent "ada" "lead" 'desk)
                       (agent-workspace-test-decide--agent "linus" "builder" 'working "b-1")
                       ;; Its process ended: not there.
                       (agent-workspace-test-decide--agent "rex" "reviewer" 'home)))
           (history (make-hash-table :test #'equal))
           (ready (lambda (id role label)
                    (list :id id :role role :labels (list label)
                          :created (format-time-string "%Y-%m-%dT%H:%M:%SZ" (- (float-time) 1500) t))))
           (whys (lambda () (seq-uniq (mapcar (lambda (decision)
                                                (should (eq (plist-get decision :action) 'stay))
                                                (plist-get decision :why))
                                              (agent-workspace-scaling-decisions project))))))
      (puthash (agent-workspace--root project) crew agent-workspace--crews)
      (unwind-protect
          (cl-letf (((symbol-function 'agent-workspace--app) (lambda (&rest _) app))
                    ((symbol-function 'agent-workspace--issues-buffer) (lambda (&rest _) issues))
                    ((symbol-function 'agent-workspace--pulse-buffer) (lambda (&rest _) pulse))
                    ((symbol-function 'make-process) (lambda (&rest _) (error "A process run")))
                    ((symbol-function 'call-process) (lambda (&rest _) (error "A process run")))
                    ((symbol-function 'agent-workspace--start) (lambda (&rest _) (error "An agent started")))
                    ((symbol-function 'agent-workspace--stop) (lambda (&rest _) (error "An agent stopped"))))
            (should (equal (funcall whys) '("its app isn't open in Emacs")))
            (setq app t)
            (should (equal (funcall whys) '("its issues aren't fetched yet")))
            (with-current-buffer issues (setq agent-workspace--issues-data '(:error "bd")))
            (should (equal (funcall whys) '("bd didn't give its issues")))
            (with-current-buffer issues
              (setq agent-workspace--issues-data
                    (list :ready (list (funcall ready "b-2" "builder" "build") (funcall ready "r-1" "reviewer" "review")))))
            (puthash "b-2" (list :updated "") history)
            (with-current-buffer pulse (setq agent-workspace--pulse-history history))
            (cl-flet ((decided () (mapcar (lambda (decision) (list (plist-get decision :role) (plist-get decision :action)))
                                          (agent-workspace-scaling-decisions project))))
              ;; The closed issues not fetched yet: no wait is known.
              (should (equal (decided) '(("lead" stay) ("builder" stay) ("reviewer" add) (nil stay))))
              (with-current-buffer pulse (setq agent-workspace--pulse-closed-day "2026-12-25"))
              (should (equal (decided) '(("lead" stay) ("builder" add) ("reviewer" add) (nil stay)))))
            (should (equal (agent-workspace-agents project) crew))
            (should (equal (mapcar #'agent-workspace-agent-state crew) '(desk working home))))
        (kill-buffer issues)
        (kill-buffer pulse)))))

(provide 'agent-workspace-scaling-decide-tests)

;;; agent-workspace-scaling-decide-tests.el ends here
