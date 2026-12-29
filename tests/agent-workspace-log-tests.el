;;; agent-workspace-log-tests.el --- Tests for Agent workspace: the crew's log  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-log.el: the crew's log.  Its lines written a moment
;; later (at once as its crew closes), read again in slices, trimmed to its
;; days; the crew's opening, its agents' states and its closing in it, not
;; what happens once it's closed; a turn's tokens and its cost's rise from
;; agent-shell's events, with the issue it was on; its figures (the hours
;; by role, closed time its own, the hands and how long they waited, the
;; tokens and cost by role, per issue, per day).

;;; Code:

(require 'agent-workspace-test-helper)

;; ====== HELPERS ======

(defun agent-workspace-test-log--dir (name)
  "A folder NAME in the temp folder, new: its true name, with a slash."
  (let ((dir (file-name-as-directory (expand-file-name (concat "awl/" name) agent-workspace-test-tmp))))
    (when (file-exists-p dir) (delete-directory dir t))
    (make-directory dir t)
    (file-name-as-directory (file-truename dir))))

(defun agent-workspace-test-log--project (name)
  "A git repository NAME in the temp folder, with a commit: its folder."
  (let ((dir (agent-workspace-test-log--dir name)))
    (let ((default-directory dir))
      (write-region "hello\n" nil "README")
      (dolist (args '(("init" "-q" "-b" "main") ("add" "README")
                      ("-c" "user.name=Test" "-c" "user.email=test@example.com" "commit" "-q" "-m" "first")))
        (with-temp-buffer
          (unless (eql 0 (apply #'call-process "git" nil t nil args))
            (error "git %S: %s" args (buffer-string))))))
    dir))

(defun agent-workspace-test-log--time (string)
  "STRING, \"2026-12-18 10:00\" (here), as seconds."
  (round (float-time (date-to-time (concat string ":00")))))

(defun agent-workspace-test-log--lines (file)
  "FILE's lines, each read as the log reads it (nil for a broken one)."
  (with-temp-buffer
    (insert-file-contents file)
    (mapcar #'agent-workspace--log-entry (split-string (buffer-string) "\n" t))))

(defun agent-workspace-test-log--kinds (entries)
  "ENTRIES' kinds, and an agent's state where they have one.
\(open (state \"ada\" working)...)."
  (mapcar (lambda (entry)
            (if (plist-get entry :state)
                (list (plist-get entry :kind) (plist-get entry :agent) (plist-get entry :state))
              (plist-get entry :kind)))
          entries))

(defmacro agent-workspace-test-log (&rest body)
  "BODY with logs of its own, their writes to come dropped after."
  (declare (indent 0))
  `(let ((agent-workspace--logs (make-hash-table :test #'equal))
         (agent-workspace--log-costs (make-hash-table :test #'eq :weakness 'key))
         (agent-workspace--log-turn-issues (make-hash-table :test #'eq :weakness 'key))
         (agent-workspace-log-days 14))
     (unwind-protect (progn ,@body)
       (dolist (log (hash-table-values agent-workspace--logs))
         (when (timerp (plist-get log :timer))
           (cancel-timer (plist-get log :timer)))))))

(defmacro agent-workspace-test-log-crew (name &rest body)
  "BODY in a new project NAME (`project'), with logs of its own; no crew
before or after, agents' sessions plain buffers (no agent runs), at the
desk once started."
  (declare (indent 1))
  `(agent-workspace-test-with-reset
     (agent-workspace-test-log
       (let* ((project (agent-workspace-test-log--project ,name))
              (default-directory project)
              (agent-workspace--crews (make-hash-table :test #'equal))
              (agent-workspace--apps (make-hash-table :test #'equal)))
         (cl-letf (((symbol-function 'agent-workspace--start)
                    (lambda (agent)
                      (let ((buffer (get-buffer-create (agent-workspace-buffer-name agent))))
                        (with-current-buffer buffer (setq agent-workspace--agent agent))
                        (setf (agent-workspace-agent-buffer agent) buffer)
                        (agent-workspace--set-state agent 'desk)
                        (agent-workspace--changed agent 'session)
                        buffer)))
                   ((symbol-function 'agent-workspace--stop)
                    (lambda (agent state &rest _)
                      (when (buffer-live-p (agent-workspace-agent-buffer agent))
                        (kill-buffer (agent-workspace-agent-buffer agent)))
                      (setf (agent-workspace-agent-buffer agent) nil)
                      (agent-workspace--set-state agent state)
                      nil))
                   ((symbol-function 'agent-shell-subscribe-to) #'ignore)
                   ((symbol-function 'agent-workspace--issues-refresh) #'ignore))
           (unwind-protect (progn ,@body)
             (agent-workspace-close-all)))))))

;; ====== ITS FILE ======

(ert-deftest agent-workspace-log/written-in-a-moment-and-read-again ()
  "A line in memory at once, in the file a moment later, a few at once;
read again (Emacs started again) the same, a slice at a time, what's
written meanwhile after it; 0 days kept: nothing written."
  (agent-workspace-test-log
    (let* ((dir (agent-workspace-test-log--dir "kept"))
           (file (agent-workspace--log-file dir)))
      (agent-workspace--log-write dir (list :kind 'open))
      (agent-workspace--log-write dir (list :kind 'state :agent "ada" :role "builder" :state 'working :issue "p-1"))
      (agent-workspace--log-write dir (list :kind 'usage :agent "ada" :role "builder" :issue "p-1" :cost 0.25
                                            :currency "USD"))
      ;; Its first write today: nothing to trim, its day noted.
      (agent-workspace--log-set dir :day nil)
      (should (equal (agent-workspace-test-log--kinds (agent-workspace-log-entries dir))
                     '(usage (state "ada" working) open)))
      (should-not (file-exists-p file))
      (should (agent-workspace-test-wait-for (lambda () (file-exists-p file)) 5))
      (let ((written (agent-workspace-log-entries dir)))
        (should (equal (agent-workspace-test-log--lines file) (reverse written)))
        ;; Its time first on each line, nothing nil written.
        (should (string-prefix-p "{\"time\":" (with-temp-buffer (insert-file-contents file) (buffer-string))))
        (should-not (string-search "null" (with-temp-buffer (insert-file-contents file) (buffer-string))))
        ;; Read again: a line at a time here, Emacs free between them.
        (let ((agent-workspace--logs (make-hash-table :test #'equal))
              (agent-workspace--log-slice 1))
          (should (agent-workspace--log-reading-p dir))
          (agent-workspace--log-write dir (list :kind 'close))
          (should (agent-workspace-test-wait-for (lambda () (not (agent-workspace--log-reading-p dir)))))
          (should (equal (cdr (agent-workspace-log-entries dir)) written))
          (should (eq (plist-get (car (agent-workspace-log-entries dir)) :kind) 'close))
          (agent-workspace--log-flush dir))))
    (let ((agent-workspace-log-days 0)
          (dir (agent-workspace-test-log--dir "none")))
      (should-not (agent-workspace--log-write dir (list :kind 'open)))
      (should-not (agent-workspace--log-open dir))
      (should-not (agent-workspace-log-entries dir)))))

(ert-deftest agent-workspace-log/trimmed-to-its-days ()
  "Read, what's before its days dropped, from the file too: 14 days, today
the last; a broken line read as none.  A day's first line written: what's
past its days by then dropped too, in memory and from the file."
  (agent-workspace-test-log
    (let* ((dir (agent-workspace-test-log--dir "trimmed"))
           (file (agent-workspace--log-file dir))
           (now (float-time))
           (old (round (- (agent-workspace--log-since now) 3600)))
           (first (round (+ (agent-workspace--log-since now) 3600))))
      (make-directory (file-name-directory file) t)
      (write-region (concat (format "{\"time\":%d,\"kind\":\"open\"}\n" (- old 86400))
                            (format "{\"time\":%d,\"kind\":\"close\"}\n" old)
                            (format "{\"time\":%d,\"kind\":\"open\"}\n" first)
                            "{\"time\":\n"
                            (format "{\"time\":%d,\"kind\":\"close\"}\n" (round now)))
                    nil file nil 'silent)
      (should (agent-workspace-test-wait-for (lambda () (not (agent-workspace--log-reading-p dir)))))
      (should (equal (agent-workspace-test-log--kinds (agent-workspace-log-entries dir)) '(close open)))
      (should (equal (mapcar (lambda (entry) (plist-get entry :kind)) (delq nil (agent-workspace-test-log--lines file)))
                     '(open close)))
      ;; A day later, its first line: the first day's gone.
      (cl-letf* ((float-time (symbol-function 'float-time))
                 ((symbol-function 'float-time)
                  (lambda (&optional time) (if time (funcall float-time time) (+ now 86400))))
                 (format-time-string (symbol-function 'format-time-string))
                 ((symbol-function 'format-time-string)
                  (lambda (format &optional time zone)
                    (funcall format-time-string format (or time (+ now 86400)) zone))))
        (agent-workspace--log-write dir (list :kind 'open))
        (agent-workspace--log-flush dir))
      (should (equal (agent-workspace-test-log--kinds (agent-workspace-log-entries dir)) '(open close)))
      (should (equal (mapcar (lambda (entry) (plist-get entry :kind)) (delq nil (agent-workspace-test-log--lines file)))
                     '(close open))))))

(ert-deftest agent-workspace-log/what-scaling-did ()
  "Scaling's lines: what each has, no agent left out; read again (Emacs
started again) the same.  No log kept: none."
  (agent-workspace-test-log
    (let ((dir (agent-workspace-test-log--dir "scaling")))
      (agent-workspace--scaling-log dir 'removed "reviewer" "joan" "it has been idle for 11m")
      (agent-workspace--scaling-log dir 'held "builder" nil "7 issues are ready, but max_per_role is 3")
      (agent-workspace--log-flush dir)
      (let ((written (agent-workspace-log-entries dir)))
        (should (string-match-p
                 (concat "\\`{\"time\":[0-9]+,\"kind\":\"scaling\",\"action\":\"removed\",\"agent\":\"joan\","
                         "\"role\":\"reviewer\",\"why\":\"it has been idle for 11m\"}\n"
                         "{\"time\":[0-9]+,\"kind\":\"scaling\",\"action\":\"held\",\"role\":\"builder\","
                         "\"why\":\"7 issues are ready, but max_per_role is 3\"}\n\\'")
                 (with-temp-buffer (insert-file-contents (agent-workspace--log-file dir)) (buffer-string))))
        (clrhash agent-workspace--logs)
        (agent-workspace-log-entries dir)
        (should (agent-workspace-test-wait-for (lambda () (not (agent-workspace--log-reading-p dir)))))
        (let ((read (agent-workspace-log-entries dir)))
          (should (equal (mapcar (lambda (entry) (plist-get entry :action)) read) '(held removed)))
          (dolist (key '(:time :kind :action :agent :role :why))
            (should (equal (mapcar (lambda (entry) (plist-get entry key)) read)
                           (mapcar (lambda (entry) (plist-get entry key)) written)))))))
    (let ((agent-workspace-log-days 0)
          (dir (agent-workspace-test-log--dir "scaling-none")))
      (agent-workspace--scaling-log dir 'added "builder" "ada" "1 issue is ready for it")
      (should-not (agent-workspace-log-entries dir)))))

;; ====== WHAT'S WRITTEN ======

(ert-deftest agent-workspace-log/the-crew-s-states-open-to-close ()
  "The crew opening (its first agent), each agent's state as it's made and
as it changes, with its role and issue; closed at once as the crew closes
(in the file then), its agents stopping after not written; its next
agent opening it again."
  (agent-workspace-test-log-crew "crew"
    (let ((ada (agent-workspace-create :role "builder" :name "ada"))
          (file (agent-workspace--log-file project)))
      (agent-workspace-create :role "reviewer" :name "rex")
      (setf (agent-workspace-agent-issue ada) "p-1")
      (agent-workspace--set-state ada 'working)
      (agent-workspace--set-state ada 'hand)
      (agent-workspace--set-state ada 'done)
      (let ((kinds (agent-workspace-test-log--kinds (reverse (agent-workspace-log-entries project)))))
        (should (eq (car kinds) 'open))
        (should (equal (last kinds 3) '((state "ada" working) (state "ada" hand) (state "ada" done))))
        (should (member '(state "rex" desk) kinds)))
      (let ((working (seq-find (lambda (entry) (eq (plist-get entry :state) 'working))
                               (agent-workspace-log-entries project))))
        (should (equal (plist-get working :role) "builder"))
        (should (equal (plist-get working :issue) "p-1")))
      (agent-workspace-close project)
      ;; At once, nothing waited for.
      (should (eq (plist-get (car (last (agent-workspace-test-log--lines file))) :kind) 'close))
      (should (eq (plist-get (car (agent-workspace-log-entries project)) :kind) 'close))
      (agent-workspace-create :role "builder" :name "bea")
      (should (equal (seq-take (agent-workspace-test-log--kinds (agent-workspace-log-entries project)) 3)
                     '((state "bea" desk) (state "bea" waking) open))))))

(ert-deftest agent-workspace-log/a-turn-s-tokens-and-cost ()
  "From agent-shell's events: a turn's tokens at its end; its session's
running cost's rise as it reports it (from nothing at first, none if it
didn't rise, all of it once it went down); each with its agent's role
and the issue its turn was on, though the agent has none now."
  (agent-workspace-test-log
    (let* ((dir (agent-workspace-test-log--dir "usage"))
           (ada (agent-workspace--make-agent :name "ada" :role "builder" :project dir :issue "p-1" :state 'desk))
           (buffer (generate-new-buffer " ada"))
           (event (lambda (kind usage) (list (cons :event kind) (cons :data (list (cons :usage usage))))))
           (usage (lambda () (seq-keep (lambda (entry)
                                         (when (eq (plist-get entry :kind) 'usage)
                                           (list (plist-get entry :tokens) (plist-get entry :cost)
                                                 (plist-get entry :issue))))
                                       (reverse (agent-workspace-log-entries dir))))))
      (unwind-protect
          (progn
            (agent-workspace--log-state-h ada 'desk 'working)
            (agent-workspace--log-usage ada buffer (funcall event 'usage-update '((:cost-amount . 0.5) (:cost-currency . "USD"))))
            (agent-workspace--log-usage ada buffer (funcall event 'turn-complete '((:total-tokens . 1200))))
            ;; Its issue closed during the turn: the turn's still.
            (setf (agent-workspace-agent-issue ada) nil)
            (agent-workspace--log-usage ada buffer (funcall event 'usage-update '((:cost-amount . 0.75))))
            (agent-workspace--log-usage ada buffer (funcall event 'usage-update '((:cost-amount . 0.75) (:context-used . 9))))
            (agent-workspace--log-usage ada buffer (funcall event 'usage-update '((:cost-amount . 0.2))))
            (agent-workspace--log-usage ada buffer (funcall event 'turn-complete '((:total-tokens . 0))))
            (should (equal (funcall usage) '((nil 0.5 "p-1") (1200 nil "p-1") (nil 0.25 "p-1") (nil 0.2 "p-1"))))
            (should (equal (plist-get (seq-find (lambda (entry) (eq (plist-get entry :kind) 'usage))
                                                (agent-workspace-log-entries dir))
                                      :role)
                           "builder"))
            ;; A session started before the log was: from what it cost then.
            (with-current-buffer buffer
              (setq-local agent-shell--state (list (cons :usage (list (cons :cost-amount 7.0))))))
            (cl-letf (((symbol-function 'agent-shell-subscribe-to) #'ignore))
              (agent-workspace--log-watch ada buffer))
            (agent-workspace--log-usage ada buffer (funcall event 'usage-update '((:cost-amount . 7.5))))
            (should (equal (car (last (funcall usage))) '(nil 0.5 "p-1"))))
        (kill-buffer buffer)))))

;; ====== ITS FIGURES ======

(defun agent-workspace-test-log--entries ()
  "A crew's log over four days to 2026-12-18 18:30, newest first.
The 16th: cy and ada, ada's hand answered in an hour.  The 17th: ada's
hand ended stuck.  The 18th: ada working 9:10 to 9:50, a hand till 10:10,
done at 10:30; the crew closed 11:00 to 13:00; ben's hand at 13:20, Emacs
stopped after 13:40 (opened again at 15:00, no close); ada's hand as it
opened, answered 15:10; ben renamed bea, working 15:30, asleep at
16:00.  Usage on the 3rd (past the 14 days), the 15th and the 18th."
  (let ((at #'agent-workspace-test-log--time))
    (cl-flet ((state (time name role state &rest more)
                (append (list :time (funcall at time) :kind 'state :agent name :role role :state state) more))
              (usage (time name role issue &rest more)
                (append (list :time (funcall at time) :kind 'usage :agent name :role role :issue issue) more))
              (mark (time kind) (list :time (funcall at time) :kind kind)))
      (reverse
       (list (usage "2026-12-03 10:00" "ada" "builder" "p-9" :cost 9.0 :currency "USD")
             (usage "2026-12-15 10:00" "ada" "builder" "p-1" :tokens 5000 :cost 2.0 :currency "USD")
             (mark "2026-12-16 09:00" 'open)
             (state "2026-12-16 09:00" "ada" "builder" 'desk)
             (state "2026-12-16 09:00" "cy" "tester" 'desk)
             (state "2026-12-16 10:00" "ada" "builder" 'hand)
             (state "2026-12-16 11:00" "ada" "builder" 'working)
             (mark "2026-12-16 12:00" 'close)
             (mark "2026-12-17 09:00" 'open)
             (state "2026-12-17 09:00" "ada" "builder" 'desk)
             (state "2026-12-17 09:00" "ben" "reviewer" 'nap)
             (state "2026-12-17 10:00" "ada" "builder" 'hand)
             (state "2026-12-17 10:30" "ada" "builder" 'stuck)
             (mark "2026-12-17 12:00" 'close)
             (mark "2026-12-18 09:00" 'open)
             (state "2026-12-18 09:00" "ada" "builder" 'desk)
             (state "2026-12-18 09:00" "ben" "reviewer" 'nap)
             (state "2026-12-18 09:10" "ada" "builder" 'working :issue "p-1")
             (state "2026-12-18 09:50" "ada" "builder" 'hand :issue "p-1")
             (state "2026-12-18 10:10" "ada" "builder" 'working :issue "p-1")
             (state "2026-12-18 10:30" "ada" "builder" 'done)
             (usage "2026-12-18 10:30" "ada" "builder" "p-1" :tokens 1000)
             (usage "2026-12-18 10:30" "ada" "builder" "p-1" :cost 0.5 :currency "USD")
             (mark "2026-12-18 11:00" 'close)
             (mark "2026-12-18 13:00" 'open)
             (state "2026-12-18 13:00" "ada" "builder" 'desk)
             (state "2026-12-18 13:00" "ben" "reviewer" 'nap)
             (state "2026-12-18 13:10" "ben" "reviewer" 'working :issue "p-2")
             (state "2026-12-18 13:20" "ben" "reviewer" 'hand :issue "p-2")
             (usage "2026-12-18 13:40" "ben" "reviewer" "p-2" :tokens 2000 :cost 1.0)
             (mark "2026-12-18 15:00" 'open)
             (state "2026-12-18 15:00" "ada" "builder" 'hand)
             (state "2026-12-18 15:00" "ben" "reviewer" 'desk)
             (state "2026-12-18 15:10" "ada" "builder" 'desk)
             (list :time (funcall at "2026-12-18 15:20") :kind 'renamed :agent "bea" :from "ben")
             (state "2026-12-18 15:30" "bea" "reviewer" 'working)
             (usage "2026-12-18 15:45" "bea" "reviewer" nil :cost 0.25)
             (state "2026-12-18 16:00" "bea" "reviewer" 'asleep))))))

(ert-deftest agent-workspace-log/its-figures ()
  "The last 24 hours a role a row: how many of its agents were at work on
average in each, and which (ben by the name he was given since); the
hands raised, an hour's several added up; the hours the crew was closed
for the most of (from its last line when Emacs stopped).  The hands
raised today and over 7 days, answered in (median, p90) those answered over the week (not one ended by
the crew closing or its agent stuck).  The tokens and cost: today's, by
role (today, 7 days), per issue (7 days, on none too), a day over 14."
  (let* ((now (agent-workspace-test-log--time "2026-12-18 18:30"))
         (figures (agent-workspace--log-figures (agent-workspace-test-log--entries) now '("ada" "bea")))
         (hours (plist-get figures :hours))
         (row (lambda (cells) (mapcar (lambda (cell) (and cell (cons (round (* 60 (car cell))) (cdr cell)))) (last cells 10)))))
    (should (equal (plist-get hours :columns)
                   '("19" "20" "21" "22" "23" "00" "01" "02" "03" "04" "05" "06"
                     "07" "08" "09" "10" "11" "12" "13" "14" "15" "16" "17" "18")))
    (should-not (plist-get hours :since))
    ;; From 09:00, in minutes an hour: ada works 9:10 to 9:50 and 10:10 to
    ;; 10:30; ben, bea since, 13:10 to 13:20 and 15:30 to 16:00.
    (should (equal (mapcar #'car (plist-get hours :rows)) '("builder" "reviewer")))
    (should (equal (funcall row (cdr (assoc "builder" (plist-get hours :rows))))
                   '((40 "ada") (20 "ada") nil nil nil nil nil nil nil nil)))
    (should (equal (funcall row (cdr (assoc "reviewer" (plist-get hours :rows))))
                   '(nil nil nil nil (10 "bea") nil (30 "bea") nil nil nil)))
    ;; Ben's hand ends as Emacs stopped, 13:40.
    (should (equal (funcall row (plist-get hours :you))
                   '((10 "ada") (10 "ada") nil nil (20 "bea") nil (10 "ada") nil nil nil)))
    (should-not (seq-some #'identity (plist-get hours :coordinator)))
    (should (equal (plist-get hours :closed)
                   (append (make-list 14 t) '(nil nil t t nil t nil nil nil nil))))
    ;; Hands: today ada's two and ben's, the week two more; answered in
    ;; 10m, 20m and 1h.
    (let ((hands (plist-get figures :hands)))
      (should (= (plist-get hands :today) 3))
      (should (= (plist-get hands :week) 5))
      (should (equal (plist-get hands :answered) (cons 1200.0 3120.0))))
    (let ((usage (plist-get figures :usage)))
      (should (equal (plist-get usage :today) '(3000 . 1.75)))
      (should (equal (plist-get usage :roles) '(("builder" 1000 0.5 6000 2.5 ("ada"))
                                                 ("reviewer" 2000 1.25 2000 1.25 ("bea")))))
      (should (equal (plist-get usage :issues) '(("p-1" 6000 2.5 ("ada")) ("p-2" 2000 1.0 ("bea")) (nil 0 0.25 ("bea")))))
      (should (equal (plist-get usage :issue-roles) '(("p-1" "builder") ("p-2" "reviewer") (nil "reviewer"))))
      (should (equal (plist-get usage :days) '(("2026-12-15" . 2.0) ("2026-12-18" . 1.75))))
      (should (equal (plist-get usage :currency) "USD")))
    ;; Today's alone, from the newest: tokens, cost, its currency.
    (should (equal (agent-workspace--log-today (agent-workspace-test-log--entries) now) '(3000 1.75 "USD")))
    ;; The crew not open now (Emacs stopped after 16:00): closed from then.
    (let ((hours (plist-get (agent-workspace--log-figures (agent-workspace-test-log--entries) now) :hours)))
      (should (equal (last (plist-get hours :closed) 3) '(t t t))))))

(ert-deftest agent-workspace-log/its-figures-without-scaling ()
  "What scaling did changes no figure: a line of it after each other one,
before the first and after the last too, the crew open now or Emacs stopped."
  (let* ((now (agent-workspace-test-log--time "2026-12-18 18:30"))
         (entries (agent-workspace-test-log--entries))
         (scaling (lambda (time)
                    (list :time time :kind 'scaling :action 'removed :agent "zed" :role "builder" :why "idle")))
         (with (append (list (funcall scaling (- now 60)))
                       (mapcan (lambda (entry) (list (funcall scaling (+ (plist-get entry :time) 30)) entry))
                               (copy-sequence entries))
                       (list (funcall scaling (- (plist-get (car (last entries)) :time) 7200))))))
    (dolist (crew '(("ada" "bea") nil))
      (should (equal (agent-workspace--log-figures with now crew) (agent-workspace--log-figures entries now crew))))
    (should (equal (agent-workspace--log-today with now) (agent-workspace--log-today entries now)))))

(ert-deftest agent-workspace-log/its-hours-since-it-began ()
  "A log begun less than 24 hours ago: its hours from its first line's
\(the hours before it, nothing logged, looked idle), SINCE that hour's
start.  The hour now over what there's been of it: at work all of its
half hour, 1."
  (let* ((at #'agent-workspace-test-log--time)
         (entries (reverse (list (list :time (funcall at "2026-12-17 21:40") :kind 'open)
                                 (list :time (funcall at "2026-12-17 21:40") :kind 'state :agent "ada"
                                       :role "builder" :state 'desk)
                                 (list :time (funcall at "2026-12-17 22:10") :kind 'state :agent "ada"
                                       :role "builder" :state 'working))))
         (hours (plist-get (agent-workspace--log-figures entries (funcall at "2026-12-18 00:30") '("ada")) :hours)))
    (should (equal (plist-get hours :columns) '("21" "22" "23" "00")))
    (should (equal (mapcar (lambda (cell) (and cell (round (* 60 (car cell))))) (cdar (plist-get hours :rows)))
                   '(nil 50 60 60)))
    (should (= (plist-get hours :since) (funcall at "2026-12-17 21:00")))
    ;; Nothing logged: its 24 hours, nothing in them.
    (let ((none (plist-get (agent-workspace--log-figures nil (funcall at "2026-12-18 00:30") '("ada")) :hours)))
      (should (= (length (plist-get none :columns)) 24))
      (should-not (plist-get none :rows))
      (should-not (seq-some #'identity (plist-get none :closed)))
      (should-not (plist-get none :since)))))

(defun agent-workspace-test-log--lines-of (lines)
  "LINES, ((TIME KIND . KEYS)...), oldest first, as a log's entries.
TIME \"10:00\", of 2026-12-18; for a state, KEYS (AGENT ROLE STATE ISSUE);
for a step, (ISSUE STEP STATE . MORE); else a plist.  Newest first."
  (reverse
   (mapcar (pcase-lambda (`(,time ,kind . ,keys))
             (append (list :time (agent-workspace-test-log--time (concat "2026-12-18 " time)) :kind kind)
                     (pcase kind
                       ('state (list :agent (nth 0 keys) :role (nth 1 keys) :state (nth 2 keys) :issue (nth 3 keys)))
                       ('step (append (list :agent "coordinator" :issue (nth 0 keys) :step (nth 1 keys) :state (nth 2 keys))
                                      (nthcdr 3 keys)))
                       (_ keys))))
           lines)))

(ert-deftest agent-workspace-log/its-issues-roles ()
  "The roles an issue's turns were done in, from its lines, each once, in
the order they came: two agents', one worker's in both; the turns on no
issue too; a turn over 7 days old not counted.  The issues' rows as they
were, by agent."
  (let* ((usage (lambda (time agent role issue)
                  (list :time (agent-workspace-test-log--time time) :kind 'usage :agent agent :role role :issue issue
                        :tokens 1000 :cost 1.0)))
         ;; Newest first, as a log's.
         (entries (reverse (list (funcall usage "2026-12-01 10:00" "ada" "planner" "p-1")
                                 (funcall usage "2026-12-18 10:00" "ada" "builder" "p-1")
                                 (funcall usage "2026-12-18 11:00" "bea" "reviewer" "p-1")
                                 (funcall usage "2026-12-18 12:00" "ada" "builder" "p-1")
                                 (funcall usage "2026-12-18 13:00" "ken" "builder" "p-2")
                                 (funcall usage "2026-12-18 14:00" "ken" "reviewer" "p-2")
                                 (funcall usage "2026-12-18 15:00" "ken" "reviewer" nil)
                                 (funcall usage "2026-12-18 16:00" "ada" "lead" nil))))
         ;; None of them in the crew now.
         (figures (plist-get (agent-workspace--log-figures entries (agent-workspace-test-log--time "2026-12-18 18:30") nil)
                             :usage)))
    (should (equal (plist-get figures :issue-roles)
                   '(("p-1" "builder" "reviewer") ("p-2" "builder" "reviewer") (nil "reviewer" "lead"))))
    (should (equal (assoc "p-1" (plist-get figures :issues)) '("p-1" 3000 3.0 ("ada" "bea"))))
    (should (equal (assoc "p-2" (plist-get figures :issues)) '("p-2" 2000 2.0 ("ken"))))))

(ert-deftest agent-workspace-log/its-hours-by-role ()
  "Two builders at work all hour, 2, the longest at work first; an agent's
time in the role it had then; the coordinator's steps, two at once added
up, one asked about as it goes on at work still, one the crew closed on
ended there; an hour closed for the most of it closed, whatever was done
in the rest."
  (let* ((entries (agent-workspace-test-log--lines-of
                   '(("10:00" open)
                     ("10:00" state "ada" "builder" working "p-1") ("10:00" state "ken" "builder" waiting "p-2")
                     ("10:45" state "ken" "reviewer" working "p-3") ("11:00" state "ken" "reviewer" desk)
                     ("11:00" step "p-4" "merge" started) ("11:15" step "p-5" "publish" "started")
                     ("11:20" step "p-4" "merge" asked :running t)
                     ("11:30" step "p-4" "merge" done) ("11:30" step "p-5" "publish" "failed")
                     ("12:00" state "ada" "builder" desk) ("12:10" step "p-4" "load" started)
                     ("12:20" close) ("13:50" open) ("13:50" state "ada" "builder" desk))))
         (hours (plist-get (agent-workspace--log-figures entries (agent-workspace-test-log--time "2026-12-18 14:00") '("ada"))
                           :hours))
         (row (lambda (cells) (mapcar (lambda (cell) (and cell (cons (round (* 60 (car cell))) (cdr cell)))) cells))))
    (should (equal (plist-get hours :columns) '("10" "11" "12" "13" "14")))
    (should (equal (mapcar (lambda (role) (cons (car role) (funcall row (cdr role)))) (plist-get hours :rows))
                   '(("builder" (105 "ada" "ken") (60 "ada") nil nil nil)
                     ("reviewer" (15 "ken") nil nil nil nil))))
    (should (equal (funcall row (plist-get hours :coordinator)) '(nil (45 "merge" "publish") (10 "load") nil nil)))
    (should (equal (plist-get hours :closed) '(nil nil t t nil)))))

(ert-deftest agent-workspace-log/each-agent-s-state-since-and-usage-today ()
  "Each agent, by its name now: its last state, since when it has been in
it, its tokens and cost today (ben's before he was renamed bea his too);
none today, nil.  A restart doesn't start it again: the crew opened
again, its state written again the same; woken (its session started
again: the crew opened again, a new issue), back at the desk or napping
as it was.  Another state after, or before (asleep, done): since then."
  (let* ((at #'agent-workspace-test-log--time)
         (now (funcall at "2026-12-18 18:30"))
         (since (lambda (lines)
                  ;; LINES: (TIME KIND STATE), oldest first, ada's.
                  (let ((entries (mapcar (pcase-lambda (`(,time ,kind ,state))
                                           (append (list :time (funcall at (concat "2026-12-18 " time)) :kind kind)
                                                   (and state (list :agent "ada" :state state))))
                                         (reverse lines))))
                    (format-time-string "%H:%M" (plist-get (cdr (assoc "ada" (plist-get (agent-workspace--log-figures
                                                                                         entries now '("ada"))
                                                                                        :agents)))
                                                           :since))))))
    (should (equal (plist-get (agent-workspace--log-figures (agent-workspace-test-log--entries) now '("ada" "bea"))
                              :agents)
                   (list (list "ada" :state 'desk :since (funcall at "2026-12-18 15:10") :tokens 1000 :cost 0.5)
                         (list "bea" :state 'asleep :since (funcall at "2026-12-18 16:00") :tokens 2000 :cost 1.25)
                         (list "cy" :state 'desk :since (funcall at "2026-12-16 09:00") :tokens nil :cost nil))))
    ;; At the desk at 10:00, closed at 12:00, the same as it opened at 13:00.
    (should (equal (funcall since '(("09:00" open) ("09:00" state working) ("10:00" state desk) ("12:00" close)
                                    ("13:00" open) ("13:00" state desk)))
                   "10:00"))
    ;; Its session started again as it opened: waking, then at the desk.
    (should (equal (funcall since '(("09:00" open) ("10:00" state desk) ("12:00" close)
                                    ("13:00" open) ("13:00" state waking) ("13:01" state desk)))
                   "10:00"))
    ;; Napping (it loops), the same: waking, at the desk, napping again.
    (should (equal (funcall since '(("09:00" open) ("10:00" state nap) ("12:00" close) ("13:00" open)
                                    ("13:00" state waking) ("13:01" state desk) ("13:01" state nap)))
                   "10:00"))
    ;; Then working: since then.
    (should (equal (funcall since '(("10:00" state desk) ("13:00" state waking) ("13:01" state desk)
                                    ("14:00" state working)))
                   "14:00"))
    ;; Done, given a new issue (woken), at the desk: since then.
    (should (equal (funcall since '(("10:00" state done) ("13:00" state waking) ("13:01" state desk)))
                   "13:01"))
    ;; Asleep, woken, at the desk, asleep again: since then.
    (should (equal (funcall since '(("10:00" state asleep) ("13:00" state waking) ("13:01" state desk)
                                    ("13:05" state asleep)))
                   "13:05"))))

(ert-deftest agent-workspace-log/waiting-on-background-work-is-working ()
  "An agent waiting on its background work after its turn works in its
role's hours, as at work as in its turn."
  (let* ((at #'agent-workspace-test-log--time)
         (now (funcall at "2026-12-18 13:30"))
         (entries (mapcar (pcase-lambda (`(,time ,state))
                            (list :time (funcall at time) :kind 'state :agent "ada" :role "builder" :state state))
                          '(("2026-12-18 13:00" desk) ("2026-12-18 11:10" waiting)
                            ("2026-12-18 11:00" working) ("2026-12-18 10:00" desk))))
         (hours (plist-get (agent-workspace--log-figures
                            (append entries (list (list :time (funcall at "2026-12-18 10:00") :kind 'open)))
                            now '("ada"))
                           :hours)))
    ;; 10:00 at the desk; 11:00 working, then waiting; 12:00 waiting; 13:00
    ;; at the desk.
    (should (equal (mapcar (lambda (cell) (and cell (round (* 60 (car cell))))) (cdar (plist-get hours :rows)))
                   '(nil 60 60 nil)))))

(provide 'agent-workspace-log-tests)

;;; agent-workspace-log-tests.el ends here
