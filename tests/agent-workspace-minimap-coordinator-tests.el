;;; agent-workspace-minimap-coordinator-tests.el --- Tests for Agent workspace: the coordinator's lane  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-minimap-coordinator.el: the coordinator's lane, the last
;; of the minimap.  Its state and words for each thing it does; its cells
;; from the crew's log, or memory with no log kept; its columns the agents';
;; drawn again as it does things; its keys.  What the coordinator does stands
;; in here: coordinator-steps-tests.el has the lane while a real merge runs.

;;; Code:

(require 'agent-workspace-test-helper)
(require 'agent-workspace-minimap-helper)

;; ====== HELPERS ======

(defvar agent-workspace-test-lane--does nil
  "What the coordinator does, stood in for: a plist.
:steps, :to-come, those that wait for theirs, :questions, :waiting, as its
functions say them; :paused; :unknown.")

(defmacro agent-workspace-test-lane (name &rest body)
  "BODY in a new project NAME, as `agent-workspace-test-minimap'.
What the coordinator does is `agent-workspace-test-lane--does'; its issues'
prefix is demo-."
  (declare (indent 1))
  `(let ((agent-workspace-test-lane--does nil)
         (agent-workspace--logs (make-hash-table :test #'equal))
         (agent-workspace--log-unkept (make-hash-table :test #'equal)))
     (agent-workspace-test-minimap ,name
       (cl-letf (((symbol-function 'agent-workspace-steps-going)
                  (lambda (_) (plist-get agent-workspace-test-lane--does :steps)))
                 ((symbol-function 'agent-workspace-steps-waiting)
                  (lambda (_) (plist-get agent-workspace-test-lane--does :to-come)))
                 ((symbol-function 'agent-workspace-questions)
                  (lambda (_) (plist-get agent-workspace-test-lane--does :questions)))
                 ((symbol-function 'agent-workspace-coordinator-waiting)
                  (lambda (_) (plist-get agent-workspace-test-lane--does :waiting)))
                 ((symbol-function 'agent-workspace-paused-p)
                  (lambda (_) (plist-get agent-workspace-test-lane--does :paused)))
                 ((symbol-function 'agent-workspace--queue-unknown)
                  (lambda (_) (plist-get agent-workspace-test-lane--does :unknown)))
                 ((symbol-function 'agent-workspace-issues-data) (lambda (_) '(:prefix "demo-"))))
         ,@body))))

(defun agent-workspace-test-lane--step (id job title &optional since)
  "The step JOB of issue ID, TITLE, going since SINCE."
  (list :id id :title (format "%s (%s)" id title) :job job :since (or since (float-time)) :does 'run))

(defun agent-workspace-test-lane--waits (why &rest ids)
  "The issues IDS that wait, WHY."
  (mapcar (lambda (id) (list :issue (list :id id) :why why)) ids))

(defun agent-workspace-test-lane--cells (project now &rest entries)
  "The coordinator's cells at NOW, 15 minutes, as text.
ENTRIES, the log's, the oldest first: (MINUTES-AGO . KEYS) each."
  (puthash (agent-workspace--root project)
           (list :entries (reverse (mapcar (lambda (entry) (append (list :time (- now (* 60 (car entry)))) (cdr entry)))
                                           entries)))
           agent-workspace--logs)
  (mapconcat (lambda (kinds) (substring-no-properties (agent-workspace--minimap-cell-in '(:foreground "#888888") kinds)))
             (agent-workspace--coordinator-minutes project now 15) ""))

;; ====== WHAT IT DOES NOW ======

(ert-deftest agent-workspace-minimap-coordinator/its-state-and-words ()
  "The state glyph and the words for each thing it does, their face, and
all of it on hover.  A question comes before a step, a step before a pause:
it goes on to its end."
  (agent-workspace-test-lane "words"
    (cl-flet ((lane (glyph words face hover &rest does)
                (setq agent-workspace-test-lane--does does)
                (let ((lane (agent-workspace--coordinator-lane project 120)))
                  (should (string-match-p (format " │ %s +%s\\'" (regexp-quote glyph) (regexp-quote words)) lane))
                  (should (eq (get-text-property (1- (length lane)) 'face lane) face))
                  (should (eq (get-text-property (+ 2 (string-search "│" lane)) 'face lane) face))
                  (dolist (at (list 0 (1- (length lane))))
                    (should (equal (get-text-property at 'help-echo lane) hover))
                    (should (get-text-property at 'agent-workspace-minimap-coordinator lane))))))
      (let ((publish (agent-workspace-test-lane--step "demo-k4cr" "publish" "Lexer"))
            (load (agent-workspace-test-lane--step "demo-7thv" "load" "Parser"))
            (question '(:issue "demo-k4cr" :issues ("demo-k4cr") :short "no outcome" :text "ada holds demo-k4cr. What now?"))
            (publishes "k4cr at publish"))
        (lane "▶" "k4cr at publish" nil publishes :steps (list publish))
        (lane "▶" "k4cr at publish, 7thv at load" nil
              (concat publishes "\n7thv at load")
              :steps (list publish load))
        (lane "!" "asks you: k4cr, no outcome" 'warning
              (concat "The coordinator asks you: ada holds demo-k4cr. What now?\n" publishes)
              :questions (list question) :steps (list publish) :paused t)
        ;; With no short words, or about no issue.
        (lane "!" "asks you: Go on? Or not?" 'warning "The coordinator asks you: Go on?\n\nOr not?"
              :questions '((:text "Go on?\n\nOr not?")))
        (lane "▶" "k4cr at publish" nil publishes :steps (list publish) :paused t))
      (lane "○" "3 issues wait: no worker is free" 'shadow
            "The coordinator: 3 issues wait: no worker is free (a, b, c)"
            :waiting (agent-workspace-test-lane--waits "no worker is free" "demo-a" "demo-b" "demo-c"))
      (lane "○" "1 issue waits: its branch is ada's; 2 issues wait: no worker is free" 'shadow
            "The coordinator: 1 issue waits: its branch is ada's (a); 2 issues wait: no worker is free (b, c)"
            :waiting (append (agent-workspace-test-lane--waits "its branch is ada's" "demo-a")
                             (agent-workspace-test-lane--waits "no worker is free" "demo-b" "demo-c")))
      (lane "○" "nothing to do" 'shadow "The coordinator: nothing to do")
      (lane "○" "issues unknown" 'shadow "The coordinator: what waits isn't known: bd didn't give its issues"
            :unknown "bd didn't give its issues")
      (lane "⏸" "paused" 'shadow "The coordinator: paused"
            :paused t :waiting (agent-workspace-test-lane--waits "the crew is paused" "demo-a")))))

(ert-deftest agent-workspace-minimap-coordinator/its-questions-short-words ()
  "A question's :short is kept, for the lane."
  (agent-workspace-test-minimap "short"
    (let ((agent-workspace--questions nil))
      (agent-workspace-question-open project "What now?" nil :issue "demo-1" :short "no outcome")
      (should (string-match-p "│ ! +asks you: demo-1, no outcome\\'" (agent-workspace--coordinator-lane project 80))))))

(defun agent-workspace-test-lane--batch (job holds &rest ids)
  "The steps JOB of issues IDS that one command runs for, each holding HOLDS."
  (mapcar (lambda (id) (append (list :with (remove id ids) :holds holds) (agent-workspace-test-lane--step id job id))) ids))

(ert-deftest agent-workspace-minimap-coordinator/its-words-that-fit ()
  "One issue as ever; a batch, how many and where; several steps in turn; more
than fits its columns, how many of each kind, a batch once.  Never cut for
several steps that fit so."
  (agent-workspace-test-lane "fits"
    (let ((batch (agent-workspace-test-lane--batch "publish" '("/dev/ui/") "demo-8ma4" "demo-k5pu" "demo-kcmd"))
          (merge (agent-workspace-test-lane--batch "merge" nil "demo-fyn5"))
          (other (agent-workspace-test-lane--batch "publish" '("/dev/lib/") "demo-a1" "demo-a2"))
          (load (agent-workspace-test-lane--batch "load" nil "demo-7thv")))
      (pcase-dolist (`(,steps ,room ,words)
                     `((,merge 40 "fyn5 at merge") (,merge 8 "fyn5 at merge")
                       (,batch 40 "3 at publish") (,batch nil "3 at publish")
                       (,(append batch merge) 40 "3 at publish, fyn5 at merge")
                       (,(append batch merge) 27 "3 at publish, fyn5 at merge")
                       (,(append batch merge) 26 "publish 1, merge 1")
                       (,(append batch other merge load) 40 "publish 2, merge 1, load 1")
                       (,(append batch other merge load) nil "3 at publish, 2 at publish, fyn5 at merge, 7thv at load")))
        (setq agent-workspace-test-lane--does (list :steps steps))
        (should (equal (nth 2 (agent-workspace--coordinator-now project room)) words)))
      ;; As drawn, one lane whatever runs.
      (setq agent-workspace-test-lane--does (list :steps (append batch other merge load)))
      (should (string-match-p "│ ▶ +publish 2, merge 1, load 1\\'" (agent-workspace--coordinator-lane project 80)))
      (should-not (string-search "\n" (agent-workspace--coordinator-lane project 80)))
      ;; As wide as treemacs: its glyph alone, each step on hover.
      (let ((lane (agent-workspace--coordinator-lane project 35)))
        (should (<= (string-width lane) 35))
        (should (string-suffix-p "▶" (string-trim-right lane)))
        (should (equal (get-text-property 0 'help-echo lane)
                       "ui: 8ma4, k5pu, kcmd at publish\nlib: a1, a2 at publish\nfyn5 at merge\n7thv at load"))))))

(ert-deftest agent-workspace-minimap-coordinator/each-repository-on-hover ()
  "A line for each repository: the issues that run there with their step, and
those that wait; a step that holds none has its own.  What it asks you first."
  (agent-workspace-test-lane "hover"
    (cl-flet ((hover (&rest does)
                (setq agent-workspace-test-lane--does does)
                (split-string (nth 3 (agent-workspace--coordinator-now project 40)) "\n"))
              (waits (id &rest holds) (list :issue (list :id id) :job "publish" :holds (if (equal holds '(t)) t holds))))
      (let ((steps (append (agent-workspace-test-lane--batch "publish" '("/dev/agent-workspace/") "demo-8ma4" "demo-k5pu" "demo-kcmd")
                           (agent-workspace-test-lane--batch "merge" nil "demo-x1")
                           (agent-workspace-test-lane--batch "load" '("/dev/doom/" "/dev/ui/") "demo-7thv"))))
        (should (equal (hover :steps steps
                              :to-come (list (waits "demo-fyn5" "/dev/agent-workspace/") (waits "demo-b2" "/dev/ui/" "/dev/lib/")
                                             (waits "demo-b3" "/dev/ui/") (waits "demo-b4")))
                       '("agent-workspace: 8ma4, k5pu, kcmd at publish; fyn5 waits" "x1 at merge" "doom: 7thv at load"
                         "ui: 7thv at load; b2, b3 wait" "lib: b2 waits" "b4 waits")))
        (should (equal (hover :steps (agent-workspace-test-lane--batch "any" t "demo-1") :to-come (list (waits "demo-2" t)))
                       '("every repository: 1 at any; 2 waits")))
        (should (equal (hover :steps (last steps) :questions '((:issues ("demo-8ma4" "demo-k5pu") :text "What now?")))
                       '("The coordinator asks you: What now?" "doom: 7thv at load" "ui: 7thv at load")))
        (should (equal (nth 2 (agent-workspace--coordinator-now project 40)) "asks you: 2 issues, What now?"))))))

;; ====== ITS CELLS ======

(ert-deftest agent-workspace-minimap-coordinator/its-cells ()
  "A minute it ran a step in, gave an issue in or asked you in; a step of
several minutes fills each.  From the log's lines, as written (a string) or
read from its file (a symbol)."
  (agent-workspace-test-lane "cells"
    (let ((now (+ (* 60 (ffloor (/ (float-time) 60))) 30)))
      (cl-flet ((cells (&rest entries) (apply #'agent-workspace-test-lane--cells project now entries)))
        (should (equal (cells) "···············"))
        (should (equal (cells '(9 :kind coordinator :action gave :issue "a")
                              '(5 :kind step :state "started" :issue "a")
                              '(2 :kind step :state "done" :issue "a"))
                       "·····→···>>>>··"))
        ;; Two at once, one failing; what else it did, not a cell.
        (should (equal (cells '(8 :kind step :state started :issue "a")
                              '(7 :kind step :state started :issue "b")
                              '(6 :kind step :state failed :issue "a")
                              '(4 :kind step :state done :issue "b")
                              '(2 :kind coordinator :action reminded :issue "c")
                              '(1 :kind move :issue "c")
                              '(0 :kind coordinator :action asked :issue "c"))
                       "······>>>>>···!"))
        ;; In one minute: asked over a step, a step over an issue given.
        (should (equal (cells '(3 :kind step :state started :issue "a")
                              '(3 :kind coordinator :action gave :issue "b")
                              '(2 :kind step :state asked :issue "a"))
                       "···········>!··"))
        ;; One begun before the lane's first minute.
        (should (equal (cells '(40 :kind step :state started :issue "a")
                              '(30 :kind coordinator :action gave :issue "b")
                              '(12 :kind step :state done :issue "a"))
                       ">>>············"))
        ;; Done at once, with nothing to run: that minute alone, not since
        ;; another step's start, nor an earlier Emacs's.
        (should (equal (cells '(9 :kind step :state started :issue "a")
                              '(8 :kind open)
                              '(3 :kind step :state done :issue "a"))
                       "·····>·····>···"))
        ;; Nor since the start of the issue's step before it, that ended.
        (dolist (end '("done" "failed"))
          (should (equal (cells '(13 :kind step :state "started" :issue "a" :step "publish")
                                `(12 :kind step :state ,end :issue "a" :step "publish")
                                '(3 :kind step :state "done" :issue "a" :step "merge"))
                         "·>>········>···")))
        ;; Asked with no start, after another step, or once that one asked.
        (should (equal (cells '(13 :kind step :state "started" :issue "a" :step "publish")
                              '(12 :kind step :state "done" :issue "a" :step "publish")
                              '(3 :kind step :state "asked" :issue "a" :step "merge"))
                       "·>>········!···"))
        (should (equal (cells '(13 :kind step :state "started" :issue "a" :step "publish")
                              '(12 :kind step :state "asked" :issue "a" :step "publish")
                              '(3 :kind step :state "done" :issue "a" :step "merge"))
                       "·>!········>···"))
        ;; Asked about while it runs on: till its own end.
        (should (equal (cells '(9 :kind step :state "started" :issue "a" :step "publish")
                              '(6 :kind step :state "asked" :issue "a" :step "publish")
                              '(3 :kind step :state "done" :issue "a" :step "publish"))
                       "·····>>>!>>>···"))
        ;; Going now: from its start, long asked about too.
        (setq agent-workspace-test-lane--does
              (list :steps (list (agent-workspace-test-lane--step "a" "publish" "Lexer" (- now 240)))))
        (should (equal (cells '(4 :kind step :state "started" :issue "a")
                              '(1 :kind step :state "asked" :issue "a"))
                       "··········>>>!>"))
        (should (equal (cells) "··········>>>>>"))))))

(ert-deftest agent-workspace-minimap-coordinator/its-cells-with-no-log ()
  "With no log kept, what it did is in memory: its cells all the same, no
file written, and at most so many lines."
  (agent-workspace-test-lane "unkept"
    (let ((agent-workspace-log-days 0)
          (agent-workspace--log-unkept-most 2)
          (now (+ (* 60 (ffloor (/ (float-time) 60))) 30)))
      (cl-letf (((symbol-function 'float-time) (lambda (&rest _) now)))
        (dotimes (_ 3) (agent-workspace--coordinator-log project 'gave :issue "demo-1"))
        (agent-workspace--log-write project '(:kind move :issue "demo-1")))
      (should (= (length (agent-workspace--log-recent project)) 2))
      (should (equal (car (last (agent-workspace--coordinator-minutes project now))) '(gave)))
      (should-not (agent-workspace-log-entries project))
      (should-not (file-exists-p (agent-workspace--log-file project))))))

(ert-deftest agent-workspace-minimap-coordinator/its-cell-at-a-minute-s-end ()
  "What it did in a minute's last half second is in that minute's cell at
once, not the next one's: with a log kept, and with none."
  (dolist (days '(30 0))
    (agent-workspace-test-lane (format "minute-%d" days)
      (let ((agent-workspace-log-days days)
            (now (+ (* 60 (ffloor (/ (float-time) 60))) 59.7)))
        (cl-letf (((symbol-function 'float-time) (lambda (&rest _) now)))
          (agent-workspace--coordinator-log project 'gave :issue "demo-1"))
        (should (equal (car (last (agent-workspace--coordinator-minutes project now))) '(gave)))))))

(ert-deftest agent-workspace-minimap-coordinator/nothing-read-to-draw-it ()
  "Drawing it reads no log from disk: a log nothing read yet has no lines."
  (agent-workspace-test-lane "unread"
    (cl-letf (((symbol-function 'agent-workspace--log-read) (lambda (&rest _) (ert-fail "The log read"))))
      (should (string-search "·· │ ○" (agent-workspace--coordinator-lane project 80))))))

;; ====== ITS COLUMNS ======

(ert-deftest agent-workspace-minimap-coordinator/in-the-agents-columns ()
  "Its avatar a robot in its grey, a console in it where a role's icon is,
no ↻; its cells and its │ in the agents' columns, wide and narrow, never
wider than the window.  Too narrow, no words, as many more minutes as an
agent's."
  (agent-workspace-test-lane "columns"
    (let ((ada (agent-workspace-create :role "builder" :name "ada")))
      (setq agent-workspace-test-lane--does
            (list :steps (list (agent-workspace-test-lane--step "demo-k4cr" "publish" "Lexer"))))
      (dolist (width '(120 80 48 41 40 33 14))
        (let ((lane (agent-workspace--coordinator-lane project width))
              (agent (agent-workspace--minimap-lane ada width)))
          (should (string-match-p "\\` ▌☻ >   [·>]" lane))
          (should (<= (string-width lane) width))
          (when (string-search "│" agent)
            (should (equal (agent-workspace-test-minimap--bar lane) (agent-workspace-test-minimap--bar agent)))
            (should (= (string-search "│" lane) (string-search "│" agent))))))
      (let ((lane (agent-workspace--coordinator-lane project 33)))
        (should (string-match-p "·> │ ▶ ?\\'" lane))
        (should (string-search "k4cr at publish" (get-text-property (string-search "│" lane) 'help-echo lane)))
        ;; Its colour, its own.
        (let ((grey (list :foreground (face-foreground 'agent-workspace-coordinator nil t))))
          (should (equal (get-text-property 1 'face lane) grey))
          (should (equal (get-text-property 2 'face lane) grey))
          (should (equal (get-text-property (string-search ">" lane) 'face lane) grey))
          (should (member grey (get-text-property (1+ (string-search "·>" lane)) 'face lane))))))))

(ert-deftest agent-workspace-minimap-coordinator/its-avatar-in-the-gui ()
  "In the GUI its robot on a box in its grey, drawn in the icons' font, a
dot while it asks; without that font its glyph for a terminal, in the
text's."
  (let ((boxes nil))
    (cl-letf (((symbol-function 'agent-workspace--graphic-p) #'always)
              ((symbol-function 'agent-workspace--nerd) (lambda (_) "R"))
              ((symbol-function 'agent-workspace--avatar-box)
               (lambda (text &rest args) (push (cons (substring-no-properties text) args) boxes) text)))
      (should (= (string-width (agent-workspace--coordinator-who nil)) 7))
      (should (equal (pop boxes) (list "▌R" "R" 'agent-workspace-coordinator nil nil (agent-workspace--nerd-family))))
      (agent-workspace--coordinator-who t)
      (should (eq (nth 4 (pop boxes)) 'warning))
      (cl-letf (((symbol-function 'agent-workspace--nerd) #'ignore))
        (should (= (string-width (agent-workspace--coordinator-who nil)) 7))
        (should (equal (pop boxes) (list "▌☻" "☻" 'agent-workspace-coordinator nil nil nil)))))))

(ert-deftest agent-workspace-minimap-coordinator/under-a-conflict ()
  "The last line, under a file two agents change: j and k reach both."
  (agent-workspace-test-lane "conflict"
    (let ((ada (agent-workspace-create :role "builder" :name "ada"))
          (ken (agent-workspace-create :role "builder" :name "ken")))
      (agent-workspace--add-changed ada '("src/a.el"))
      (agent-workspace--add-changed ken '("src/a.el"))
      (agent-workspace-open t)
      (should (equal (mapcar (lambda (line) (substring line 0 2)) (seq-drop (agent-workspace-minimap-text project 80) 2))
                     '(" ⚠" " ▌")))
      (agent-workspace-test-minimap--goto project "▌K")
      (agent-workspace-minimap-next)
      (should (get-text-property (point) 'agent-workspace-minimap-conflict))
      (agent-workspace-minimap-next)
      (should (get-text-property (point) 'agent-workspace-minimap-coordinator))
      (agent-workspace-minimap-previous)
      (should (get-text-property (point) 'agent-workspace-minimap-conflict)))))

;; ====== DRAWN AGAIN ======

(ert-deftest agent-workspace-minimap-coordinator/drawn-as-it-does-things ()
  "Drawn again, in the minimap and under treemacs, as a step starts or
ends, an issue is given, a question opens or closes, the crew is paused, the
issues are fetched, and its log is read; at the next minute while it has a
cell."
  (agent-workspace-test-lane "drawn"
    (let ((minimap nil) (sidebar nil))
      (agent-workspace-open t)
      (should-not (gethash project agent-workspace--minimap-timers))
      (cl-letf (((symbol-function 'agent-workspace--minimap-soon) (lambda (project) (push project minimap)))
                ((symbol-function 'agent-workspace--sidebar-soon) (lambda (project) (push project sidebar)))
                ((symbol-function 'agent-workspace--issues-refresh-soon) #'ignore))
        (cl-flet ((drawn (function &rest args)
                    (setq minimap nil sidebar nil)
                    (apply function args)
                    (should minimap)
                    (should sidebar)))
          (drawn #'agent-workspace--steps-drawn project)
          (drawn #'agent-workspace--steps-say project "demo-1" "publish" "started" "running it")
          (drawn #'agent-workspace--coordinator-log project 'gave :issue "demo-1")
          (let ((agent-workspace--questions nil))
            (drawn #'agent-workspace-question-open project "What now?" nil)
            (drawn #'agent-workspace--question-close (car agent-workspace--questions)))
          (drawn #'agent-workspace--pause-show project)
          (drawn #'agent-workspace--run-hook agent-workspace--issues-fetched-handlers
                 'agent-workspace-issues-fetched-functions project nil)
          (agent-workspace--log-flush project)
          (remhash (agent-workspace--root project) agent-workspace--logs)
          (drawn #'agent-workspace--log-read (agent-workspace--root project))))
      ;; It gave an issue: its cells move on.
      (agent-workspace--log-set project :entries nil)
      (agent-workspace--coordinator-log project 'gave :issue "demo-1")
      (agent-workspace--minimap-draw project)
      (should (string-search "→" (agent-workspace-test-minimap--text project)))
      (should (timerp (gethash project agent-workspace--minimap-timers))))))

;; ====== ITS KEYS ======

(ert-deftest agent-workspace-minimap-coordinator/no-pane-why ()
  "RET with no flow's pane to open says why: no agent in the crew yet, in a
project with flows or scaling on; no flows, with agents or none."
  (agent-workspace-test-lane "why"
    (agent-workspace-open t)
    (set-buffer (agent-workspace--minimap-buffer project))
    (agent-workspace-test-minimap--goto project "▌☻")
    (let ((flows nil) (problems nil) (scaling nil))
      (cl-letf (((symbol-function 'agent-workspace-flows) (lambda (&rest _) flows))
                ((symbol-function 'agent-workspace-flow-problems) (lambda (&rest _) problems))
                ((symbol-function 'agent-workspace--scaling-on-p) (lambda (&rest _) scaling)))
        (cl-flet ((why () (cadr (should-error (agent-workspace-minimap-select) :type 'user-error))))
          (should (string-search "this project has no flows" (why)))
          (pcase-dolist (`(,f ,p ,s) '((t nil nil) (nil t nil) (nil nil t)))
            (setq flows f problems p scaling s)
            (should (string-search "the crew has no agents yet" (why)))
            (should-not (string-search "no flows" (why))))
          (setq flows nil problems nil scaling nil)
          (agent-workspace-create :worker t :name "ada")
          (agent-workspace-test-minimap--goto project "▌☻")
          (should (string-search "this project has no flows" (why))))))))

(ert-deftest agent-workspace-minimap-coordinator/its-keys ()
  "With no agents: j reaches it.  RET opens the flow's pane, and says so in
a project with no flow; o, d, and the keys that act on an agent (L) say
they don't apply, the selected agent left alone; A goes to the next hand."
  (agent-workspace-test-lane "keys"
    (agent-workspace-open t)
    (set-buffer (agent-workspace--minimap-buffer project))
    (should (string-prefix-p "  No agents yet.\n ▌☻ " (buffer-string)))
    (goto-char (point-min))
    (agent-workspace-minimap-next)
    (should (get-text-property (point) 'agent-workspace-minimap-coordinator))
    (let ((ada (agent-workspace-create :worker t :name "ada"))
          (flows nil) (opened nil) (hands 0))
      (agent-workspace-select ada)
      (agent-workspace-test-minimap--goto project "▌☻")
      (cl-letf (((symbol-function 'agent-workspace--flow-pane-on-p) (lambda (_) flows))
                ((symbol-function 'agent-workspace--flow-pane-open) (lambda (app &rest _) (setq opened app)))
                ((symbol-function 'agent-workspace-next-hand) (lambda () (cl-incf hands))))
        (cl-flet ((says (text command)
                    (should (string-search text (cadr (should-error (funcall command) :type 'user-error))))))
          (says "no flows" #'agent-workspace-minimap-select)
          (should-not opened)
          (says "in no file" #'agent-workspace-minimap-open)
          (says "no branch" #'agent-workspace-minimap-diff)
          (let ((loop (agent-workspace-agent-loop ada)))
            (says "The coordinator isn" #'agent-workspace-loop-here)
            (should (eq (agent-workspace-agent-loop ada) loop)))
          (should-error (agent-workspace-answer) :type 'user-error)
          (should (= hands 1)))
        (setq flows t)
        (agent-workspace-minimap-select)
        (should (eq opened (agent-workspace--app project)))))))

(provide 'agent-workspace-minimap-coordinator-tests)

;;; agent-workspace-minimap-coordinator-tests.el ends here
