;;; agent-workspace-flow-move-tests.el --- Tests for Agent workspace: an issue moved on by you  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-flow-move.el: x on an issue at a step of yours, in the
;; flow's pane, the issue list and the reader: one outcome confirmed, one of
;; several picked, each as the agents' commands move it; refused, with why,
;; elsewhere; declined, nothing changed.  bd asked in the background, you asked
;; only if you're still there.  Issues on the stand-in bd.

;;; Code:

(require 'agent-workspace-test-helper)
(require 'agent-workspace-coordinator-dispatch-helper)

;; ====== HELPERS ======

(defvar agent-workspace-test-flow-move--minute 0 "The minutes past 9:00 of the last bd command run.")

(defun agent-workspace-test-flow-move--bd (actor &rest args)
  "Bd run with ARGS as ACTOR, a minute after the one before."
  (let ((process-environment
         (append (list (concat "BEADS_ACTOR=" actor)
                       (format-time-string "STAND_IN_BD_NOW=%FT%TZ"
                                           (+ (float-time (date-to-time "2026-12-24T09:00:00Z"))
                                              (* 60 (cl-incf agent-workspace-test-flow-move--minute)))
                                           t))
                 process-environment)))
    (apply #'agent-workspace-test--call "bd" args)))

(defun agent-workspace-test-flow-move--file (labels &optional status)
  "An issue of LABELS filed by sam, STATUS (default: blocked)."
  (agent-workspace-test-flow-move--bd "sam" "create" "--title" "Lexer" "--labels" labels)
  (agent-workspace-test-flow-move--bd "sam" "update" "demo-1" "--status" (or status "blocked")))

(defun agent-workspace-test-flow-move--shown (&rest ids)
  "What bd show says of IDS (default: demo-1), alists."
  (json-parse-string (with-output-to-string
                       (with-current-buffer standard-output
                         (apply #'call-process "bd" nil t nil "show" "--json" (or ids '("demo-1")))))
                     :object-type 'alist :array-type 'list))

(defun agent-workspace-test-flow-move--issue ()
  "Issue demo-1 now: its status, its assignee, its labels sorted."
  (let ((issue (car (agent-workspace-test-flow-move--shown))))
    (list (alist-get 'status issue) (alist-get 'assignee issue)
          (sort (copy-sequence (alist-get 'labels issue)) #'string<))))

(defmacro agent-workspace-test-flow-move (flows &rest body)
  "BODY in a project, `project', with FLOWS, its issues on the stand-in bd.
Its crew: ken, a builder, and ada, a reviewer (records, no session).  What
you're asked goes to `asked', what's said to `said', the latest first;
`yes' answers a yes or no, `pick' a choice (a prefix of it), `text' a line."
  (declare (indent 1))
  `(agent-workspace-test-with-stand-in-bd
     (let* ((project (file-name-as-directory
                      (file-truename (make-temp-file (agent-workspace-test-tmp-file "flow-move-") t))))
            (default-directory project)
            (agent-workspace--crews (make-hash-table :test #'equal))
            (agent-workspace--logs (make-hash-table :test #'equal))
            (ken (agent-workspace--make-agent :name "ken" :role "builder" :project project :state 'desk))
            (ada (agent-workspace--make-agent :name "ada" :role "reviewer" :project project :state 'desk))
            (agent-workspace--flow-moving nil)
            (yes t) (pick nil) (text "") (asked nil) (said nil) (offered nil))
       (ignore pick text offered)
       (puthash project (list ken ada) agent-workspace--crews)
       (agent-workspace-test--call "git" "init" "-q")
       (agent-workspace-test-git-user)
       (agent-workspace-test-stand-in-bd-init)
       (agent-workspace-test-flows ,flows
         (cl-letf (((symbol-function 'y-or-n-p) (lambda (prompt) (push prompt asked) yes))
                   ((symbol-function 'completing-read)
                    (lambda (prompt collection &rest _)
                      (push prompt asked)
                      (setq offered (all-completions "" collection))
                      (or (seq-find (lambda (choice) (string-prefix-p pick choice)) offered)
                          (ert-fail (format "%s not offered: %S" pick offered)))))
                   ((symbol-function 'read-string)
                    (lambda (prompt &optional _ _ default)
                      (push prompt asked)
                      (if (string-empty-p text) (or default "") text)))
                   ((symbol-function 'agent-workspace--flow-move-here) (lambda () (cons project "demo-1")))
                   ((symbol-function 'agent-workspace--reader-prefix) (lambda (&rest _) "demo-"))
                   ((symbol-function 'message)
                    (lambda (format &rest args) (when format (push (apply #'format format args) said)))))
           ,@body)))))

(defvar agent-workspace-test-flow-move--waited nil "The bd commands x waited for.")

(defun agent-workspace-test-flow-move--over ()
  "Wait until no issue is being moved on."
  (should (agent-workspace-test-wait-for (lambda () (null agent-workspace--flow-moving)) 20)))

(defun agent-workspace-test-flow-move--follow ()
  "The key x, until the move is over: made or not.  No bd waited for."
  (let ((agent-workspace-test-flow-move--waited nil)
        (now (symbol-function 'agent-workspace--bd-now)))
    (cl-letf (((symbol-function 'agent-workspace--bd-now)
               (lambda (project actor args)
                 (push args agent-workspace-test-flow-move--waited)
                 (funcall now project actor args))))
      (agent-workspace-flow-follow)
      (agent-workspace-test-flow-move--over))
    (should-not agent-workspace-test-flow-move--waited)))

(defmacro agent-workspace-test-flow-move--refused ()
  "Why x is refused, as it's said; nothing changed."
  `(let ((before (agent-workspace-test-flow-move--shown)))
     (agent-workspace-test-flow-move--follow)
     (should (equal (agent-workspace-test-flow-move--shown) before))
     (car said)))

(defun agent-workspace-test-flow-move--starters ()
  "The starter build flows, as they ship: their open and build steps."
  (mapcar (lambda (name)
            (with-temp-buffer
              (insert-file-contents (expand-file-name (concat "starters/flows/" name ".yml") agent-workspace-test-root))
              (should (re-search-forward "^  open:\n    role: user\n  build:\n    needs: open\n    role: builder\n" nil t)))
            (cons name (list :name name
                             :jobs '(("open" :name "open" :role "user" :outcomes (("done" . continue)))
                                     ("build" :name "build" :needs ("open") :role "builder"
                                      :outcomes (("done" . end)))))))
          '("build" "build-with-approval" "build-alone")))

;; ====== MOVED ON ======

(ert-deftest agent-workspace-flow-move/a-fix-at-open ()
  "In each starter build flow: x and a yes, and it's a builder's to take,
as you, open and nobody's."
  (dolist (flow (agent-workspace-test-flow-move--starters))
    (agent-workspace-test-flow-move (list flow)
      (agent-workspace-test-flow-move--file (format "flow:%s,step:open" (car flow)))
      (agent-workspace-test-flow-move--follow)
      (should (equal asked '("Move 1 on to build, for the builders? ")))
      (should (equal (agent-workspace-test-flow-move--issue)
                     (list "open" nil (sort (list "build" (concat "flow:" (car flow))) #'string<))))
      (should (equal (reverse said) '("Asking bd about 1..." "Moving 1..." "1 is at build now, for the builders")))
      ;; No more among those waiting for you.
      (should (eq (agent-workspace--flow-pane-kind
                   (agent-workspace-issue-flow
                    project (agent-workspace--issue (car (agent-workspace-test-flow-move--shown)))))
                  'queued))
      ;; Taken by ken meanwhile.
      (agent-workspace-test-flow-move--bd "ken" "ready" "--label-any" "build" "--claim")
      (should (equal (seq-take (agent-workspace-test-flow-move--issue) 2) '("in_progress" "ken"))))))

(ert-deftest agent-workspace-flow-move/gone-from-those-waiting-in-the-list ()
  "In the issue list, under WAITING FOR YOU till it's moved on: then ready."
  (agent-workspace-test-flow-move agent-workspace-test-flows--data
    (agent-workspace-test-flow-move--file "flow:ticket,step:open")
    (cl-flet ((sections ()
                (let ((data (agent-workspace--issues-parse
                             project (list :all (agent-workspace--flow-bd project nil "list" "--json" "--limit" "0")
                                           :ready (agent-workspace--flow-bd project nil "ready" "--json" "--limit" "0")
                                           :done nil))))
                  (mapcar (lambda (key) (length (plist-get data key))) '(:yours :ready :blocked)))))
      (should (equal (sections) '(1 0 0)))
      (agent-workspace-test-flow-move--follow)
      (should (equal (sections) '(0 1 0))))))

(ert-deftest agent-workspace-flow-move/declined ()
  "No: nothing changes."
  (agent-workspace-test-flow-move agent-workspace-test-flows--data
    (agent-workspace-test-flow-move--file "flow:ticket,step:open")
    (setq yes nil)
    (let ((before (agent-workspace-test-flow-move--shown)))
      (agent-workspace-test-flow-move--follow)
      (should (equal (agent-workspace-test-flow-move--shown) before)))
    (should (equal (car said) "1 stays at open"))))

(ert-deftest agent-workspace-flow-move/one-of-several ()
  "Several outcomes: which, each with where it leads; the changes go back to
the builders, with a note, the reviewer's label gone."
  (agent-workspace-test-flow-move agent-workspace-test-flows--data
    (agent-workspace-test-flow-move--file "flow:ticket,build" "open")
    (agent-workspace-test-flow-move--bd "ken" "update" "demo-1" "--claim")
    (agent-workspace-test-flow-move--bd "ken" "update" "demo-1" "--remove-label" "build" "--add-label" "review"
                                        "--status" "open" "--assignee" "")
    (agent-workspace-test-flow-move--bd "ada" "update" "demo-1" "--add-label" "step:approve" "--status" "blocked")
    (setq pick "changes" text "Misses the escapes.")
    (agent-workspace-test-flow-move--follow)
    (should (equal offered '("approved: on to publish, for the reviewers" "changes: back to build, for the builders")))
    (should (equal (agent-workspace-test-flow-move--issue) '("open" nil ("build" "flow:ticket"))))
    (should (equal (alist-get 'notes (car (agent-workspace-test-flow-move--shown))) "Misses the escapes."))
    ;; On: the reviewers', at their other step.
    (agent-workspace-test-flow-move--bd "ken" "update" "demo-1" "--remove-label" "build" "--add-label" "review,step:approve"
                                        "--status" "blocked" "--assignee" "")
    (setq pick "approved")
    (agent-workspace-test-flow-move--follow)
    (should (equal (agent-workspace-test-flow-move--issue) '("open" nil ("flow:ticket" "review" "step:publish"))))))

(ert-deftest agent-workspace-flow-move/said ()
  "Your move, in the room and in the log, with why."
  (agent-workspace-test-flow-move agent-workspace-test-flows--data
    (agent-workspace-test-flow-move--file "flow:ticket,step:open" "blocked")
    (let ((moves nil) (posts nil))
      (cl-letf (((symbol-function 'agent-workspace--log-write) (lambda (_project entry) (push entry moves)))
                ((symbol-function 'agent-workspace-room-post) (lambda (_project &rest entry) (push entry posts))))
        (agent-workspace-test-flow-move--follow))
      (should (equal (mapcar (lambda (entry) (plist-get entry :text)) posts)
                     '("handed demo-1 to the builders: done at open, of the flow ticket, leads on to build, \
for the builders")))
      (should (equal (plist-get (car posts) :agent) "you"))
      (should (equal (mapcar (lambda (move) (list (plist-get move :kind) (plist-get move :agent) (plist-get move :issue)
                                                  (plist-get move :from) (plist-get move :to)))
                             moves)
                     '((move "you" "demo-1" "open" "build")))))))

(ert-deftest agent-workspace-flow-move/an-end ()
  "An outcome that ends the flow closes the issue, with the reason asked."
  (agent-workspace-test-flow-move
      '(("alone" :name "alone"
         :jobs (("build" :name "build" :role "builder" :outcomes (("done" . continue)))
                ("review" :name "review" :needs ("build") :role "user"
                 :outcomes (("merged" . end) ("changes" rerun "build"))))))
    (agent-workspace-test-flow-move--file "flow:alone,step:review")
    (setq pick "merged" text "Merged in main.")
    (agent-workspace-test-flow-move--follow)
    (should (equal (car offered) "merged: close it"))
    (let ((issue (car (agent-workspace-test-flow-move--shown))))
      (should (equal (alist-get 'status issue) "closed"))
      (should (equal (alist-get 'close_reason issue) "Merged in main.")))
    (should (equal (car said) "1 closed"))))

(ert-deftest agent-workspace-flow-move/a-role-of-several-labels ()
  "The next role has several labels: the issue's own of them kept, else you
pick."
  (dolist (case '(("flow:ticket,step:open" ("Which of the builders' labels for 1: ") "app")
                  ("flow:ticket,step:open,app" nil "app")))
    (agent-workspace-test-flow-move agent-workspace-test-flows--data
      (cl-letf (((symbol-function 'agent-workspace-roles)
                 (lambda (&optional _) '(("builder" :labels ("build" "app")) ("reviewer" :labels ("review"))))))
        (agent-workspace-test-flow-move--file (car case))
        (setq pick "app")
        (agent-workspace-test-flow-move--follow)
        (should (equal (butlast asked) (nth 1 case)))
        (should (equal (agent-workspace-test-flow-move--issue) '("open" nil ("app" "flow:ticket"))))))))

(ert-deftest agent-workspace-flow-move/still-blocked ()
  "Blocked by an open issue too: moved, and said."
  (agent-workspace-test-flow-move agent-workspace-test-flows--data
    (agent-workspace-test-flow-move--file "flow:ticket,step:open")
    (cl-letf* ((read (symbol-function 'agent-workspace--flow-bd-read))
               ((symbol-function 'agent-workspace--flow-bd-read)
                (lambda (result)
                  (let ((json (funcall read result)))
                    (cons (cons '(dependencies . (((id . "demo-7") (status . "open") (dependency_type . "blocks"))
                                                  ((id . "demo-8") (status . "closed") (dependency_type . "blocks"))
                                                  ((id . "demo-9") (status . "open") (dependency_type . "related"))))
                                (car json))
                          (cdr json))))))
      (agent-workspace-test-flow-move--follow))
    (should (equal (car (agent-workspace-test-flow-move--issue)) "open"))
    (should (equal (car said) "1 is at build now, for the builders; still blocked by demo-7"))))

(ert-deftest agent-workspace-flow-move/your-step-again ()
  "An outcome that reruns your own step: still yours and waiting, a note
saying so, whatever you write in it, a round more."
  (dolist (case '(("" "Again at review") ("Look at the tests." "Again at review: Look at the tests.")))
    (agent-workspace-test-flow-move
        '(("alone" :name "alone"
           :jobs (("review" :name "review" :role "user" :outcomes (("merged" . end) ("later" rerun "review"))))))
      (agent-workspace-test-flow-move--file "flow:alone,step:review")
      (setq pick "later" text (car case))
      (agent-workspace-test-flow-move--follow)
      (should (equal (agent-workspace-test-flow-move--issue) '("blocked" nil ("flow:alone" "step:review"))))
      (let ((shown (car (agent-workspace-test-flow-move--shown))))
        (should (equal (alist-get 'notes shown) (cadr case)))
        (should (equal (plist-get (agent-workspace-issue-flow
                                   project (agent-workspace--issue shown)
                                   :events (agent-workspace--flow-bd project nil "history" "demo-1" "--events" "--json"))
                                  :round)
                       2))))))

;; ====== REFUSED ======

(ert-deftest agent-workspace-flow-move/refused ()
  "At an agent's step, in no flow, one that can't be followed, closed, or
held by an agent: why, nothing asked."
  (pcase-dolist (`(,labels ,status ,holder ,why)
                 '(("flow:ticket,build" "open" "" "1 is at build, a step of the builders: only")
                   ("build" "open" "" "1 is in no flow")
                   ("flow:ticket,step:nope" "open" "" "1's flow can't be followed: step:nope")
                   ("flow:ticket,step:open" "closed" "" "1 is closed")
                   ("flow:ticket,review,step:approve" "in_progress" "ada"
                    "ada has 1, and asks you at approve: answer ada")
                   ("flow:audit,step:scan" "open" "" "1 is at scan, a workflow's step")
                   ("flow:shipped,step:merge" "open" "" "1 is at merge, a step that code does: only")))
    (agent-workspace-test-flow-move (cons agent-workspace-test-flows--shipped agent-workspace-test-flows--data)
      (agent-workspace-test-flow-move--file labels status)
      (agent-workspace-test-flow-move--bd "sam" "update" "demo-1" "--assignee" holder)
      (should (string-prefix-p why (agent-workspace-test-flow-move--refused)))
      (should-not asked))))

(ert-deftest agent-workspace-flow-move/on-to-a-step-that-code-does ()
  "From your step on to a merge: open there, nobody's, its step: label on."
  (agent-workspace-test-flow-move
      '(("approved" :name "approved"
         :jobs (("approve" :name "approve" :role "user" :outcomes (("yes" . continue)))
                ("merge" :name "merge" :needs ("approve") :kind merge :outcomes (("done" . continue))))))
    (agent-workspace-test-flow-move--file "flow:approved,step:approve")
    (agent-workspace-test-flow-move--follow)
    (should (string-search "Move 1 on to merge, the merge, which the coordinator does?" (format "%s" asked)))
    (should (equal (agent-workspace-test-flow-move--issue) '("open" nil ("flow:approved" "step:merge"))))))

(ert-deftest agent-workspace-flow-move/to-another-flow ()
  "An outcome that leads to another flow: said, nothing changed; one of
several too, once picked."
  (agent-workspace-test-flow-move agent-workspace-test-flows--data
    (agent-workspace-test-flow-move--file "flow:ticket,step:check")
    (should (string-prefix-p "1 goes on from check as another issue, at ready of the flow ticket: file it or find it"
                             (agent-workspace-test-flow-move--refused)))
    (should-not asked))
  (agent-workspace-test-flow-move
      (cons '("mixed" :name "mixed"
              :jobs (("look" :name "look" :role "user" :outcomes (("fix" flow ("ticket" "open")) ("nothing" . end)))))
            agent-workspace-test-flows--data)
    (agent-workspace-test-flow-move--file "flow:mixed,step:look")
    (setq pick "fix")
    (should (string-search "Nothing changed" (agent-workspace-test-flow-move--refused)))
    (should (equal (car offered) "fix: another issue, at open of the flow ticket"))))

(ert-deftest agent-workspace-flow-move/taken-while-asked ()
  "An agent took it while you were asked: it stays that agent's."
  (agent-workspace-test-flow-move agent-workspace-test-flows--data
    (agent-workspace-test-flow-move--file "flow:ticket,step:open")
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (_) (agent-workspace-test-flow-move--bd "ken" "update" "demo-1" "--claim") t)))
      (agent-workspace-test-flow-move--follow)
      (should (equal (car said) "1 not moved: it changed while you were asked")))
    (should (equal (agent-workspace-test-flow-move--issue) '("in_progress" "ken" ("flow:ticket" "step:open"))))))

;; ====== IN THE BACKGROUND ======

(ert-deftest agent-workspace-flow-move/emacs-never-waits-for-bd ()
  "A bd that takes a second: x returns before it answers, you're asked once it
has, its history too, and the move is made after that, no bd waited for."
  (agent-workspace-test-flow-move agent-workspace-test-flows--data
    (agent-workspace-test-flow-move--file "flow:ticket,review,step:approve")
    (setq pick "changes" text "Misses the escapes.")
    (agent-workspace-test-dispatch--second
      (agent-workspace-flow-follow)
      (should agent-workspace--flow-moving)
      (should-not asked)
      (should (equal said '("Asking bd about 1...")))
      (should (agent-workspace-test-wait-for (lambda () asked) 20))
      ;; Asked, answered, and on its way: Emacs is yours meanwhile.
      (should agent-workspace--flow-moving)
      (should (equal (car said) "Moving 1..."))
      (agent-workspace-test-flow-move--over)
      (should-not waited)
      (should (= (asked "update" "demo-1") 1)))
    (should (equal (car said) "1 is at build now, for the builders"))
    (should (equal (agent-workspace-test-flow-move--issue) '("open" nil ("build" "flow:ticket"))))))

(ert-deftest agent-workspace-flow-move/gone-to-something-else ()
  "In another buffer, or in a minibuffer, as bd answers: you aren't asked,
and the issue isn't moved; x again asks."
  (agent-workspace-test-flow-move agent-workspace-test-flows--data
    (agent-workspace-test-flow-move--file "flow:ticket,step:open")
    (let ((before (agent-workspace-test-flow-move--shown)))
      (save-window-excursion
        (with-temp-buffer
          (agent-workspace-flow-follow)
          (set-window-buffer nil (current-buffer))
          (agent-workspace-test-flow-move--over)))
      (should (equal (car said) "1 not moved: you were in another buffer as bd answered; x asks again"))
      (cl-letf (((symbol-function 'minibuffer-depth) (lambda () 1)))
        (agent-workspace-test-flow-move--follow))
      (should (equal (car said) "1 not moved: you were in the minibuffer as bd answered; x asks again"))
      (should-not asked)
      (should (equal (agent-workspace-test-flow-move--shown) before)))
    (agent-workspace-test-flow-move--follow)
    (should (equal asked '("Move 1 on to build, for the builders? ")))))

(ert-deftest agent-workspace-flow-move/a-command-running ()
  "A command, or a search's keys, as bd answers: you're asked once it's over."
  (agent-workspace-test-flow-move agent-workspace-test-flows--data
    (agent-workspace-test-flow-move--file "flow:ticket,step:open")
    (let* ((tries 0)
           (soon (symbol-function 'agent-workspace--flow-move-ask-soon)))
      (cl-letf (((symbol-function 'agent-workspace--flow-move-ask-soon)
                 (lambda (&rest args) (cl-incf tries) (apply soon args))))
        (let ((this-command 'forward-char))
          (agent-workspace-flow-follow)
          (should (agent-workspace-test-wait-for (lambda () (> tries 1)))))
        (let ((overriding-terminal-local-map (make-sparse-keymap))
              (before tries))
          (should (agent-workspace-test-wait-for (lambda () (> tries (1+ before))))))
        (should-not asked)
        (agent-workspace-test-flow-move--over)))
    (should (equal asked '("Move 1 on to build, for the builders? ")))
    (should (equal (car said) "1 is at build now, for the builders"))))

(ert-deftest agent-workspace-flow-move/x-again-meanwhile ()
  "Until the move is over, x on the same issue is refused, as bd is asked and
as you are; not on another issue."
  (agent-workspace-test-flow-move agent-workspace-test-flows--data
    (agent-workspace-test-flow-move--file "flow:ticket,step:open")
    (agent-workspace-test-flow-move--bd "sam" "create" "--title" "Parser" "--labels" "build")
    (cl-flet ((again () (cadr (should-error (agent-workspace-flow-follow) :type 'user-error))))
      (let ((refused nil))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) (push (again) refused) t)))
          (agent-workspace-flow-follow)
          (push (again) refused)
          (cl-letf (((symbol-function 'agent-workspace--flow-move-here) (lambda () (cons project "demo-2"))))
            (agent-workspace-flow-follow))
          (agent-workspace-test-flow-move--over))
        (should (equal refused '("1 is being moved already" "1 is being moved already")))))
    (should (member "2 is in no flow" said))
    (should (member "1 is at build now, for the builders" said))
    ;; Over: x works on it again.
    (should (string-prefix-p "1 is at build, a step of the builders" (agent-workspace-test-flow-move--refused)))))

(ert-deftest agent-workspace-flow-move/quit-or-failed ()
  "\\`C-g' at a question, or bd failing: said, nothing changed, and x works
on the issue again."
  (agent-workspace-test-flow-move agent-workspace-test-flows--data
    (agent-workspace-test-flow-move--file "flow:ticket,step:open")
    (let ((inhibited 'unset))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) (setq inhibited inhibit-quit) (signal 'quit nil))))
        (should (equal (agent-workspace-test-flow-move--refused) "1 not moved: you quit")))
      (should-not inhibited))
    (cl-letf (((symbol-function 'agent-workspace--bd-ask)
               (lambda (_project _actor _args callback) (funcall callback '(1 . "Error: broken")) #'ignore)))
      (should (string-prefix-p (format-message "1 not moved: bd didn't answer: bd show demo-1")
                                (agent-workspace-test-flow-move--refused))))
    ;; Failing only as the move is made.
    (cl-letf* ((ask (symbol-function 'agent-workspace--bd-ask))
               ((symbol-function 'agent-workspace--bd-ask)
                (lambda (project actor args callback)
                  (if (equal (car args) "update")
                      (progn (funcall callback '(1 . "Error: broken")) #'ignore)
                    (funcall ask project actor args callback)))))
      (should (equal (agent-workspace-test-flow-move--refused) "1 not moved: Error: broken")))
    (agent-workspace-test-flow-move--follow)
    (should (equal (car said) "1 is at build now, for the builders"))))

;; ====== WHERE IT WORKS ======

(ert-deftest agent-workspace-flow-move/its-key-in-each-view ()
  "x in the flow's pane, the issue list and the reader, on the issue there,
and in the ? menu of each; not on a box, nor on no issue."
  (pcase-dolist (`(,mode ,map ,variable ,property ,value)
                 '((agent-workspace-flow-mode agent-workspace-flow-mode-map agent-workspace--flow-pane-of
                                              agent-workspace-flow-spot (issue "p-1"))
                   (agent-workspace-issues-mode agent-workspace-issues-mode-map agent-workspace--issues-project
                                                agent-workspace-issue (:id "p-1"))
                   (agent-workspace-reader-mode agent-workspace-reader-mode-map agent-workspace--reader-project nil nil)))
    (should (eq (lookup-key (symbol-value map) "x") 'agent-workspace-flow-follow))
    (should (member '((("x" . agent-workspace-flow-follow)) "move it on from a step of yours")
                    (cdr (assoc "Here" (agent-workspace--help-groups (symbol-value map))))))
    (with-temp-buffer
      (funcall mode)
      (set variable "/p/")
      (should-error (agent-workspace--flow-move-here) :type 'user-error)
      (let ((inhibit-read-only t))
        (insert (if property (propertize "p-1" property value) "p-1")))
      (goto-char (point-min))
      (when (eq mode 'agent-workspace-reader-mode)
        (setq agent-workspace--reader-id "p-1"))
      (should (equal (agent-workspace--flow-move-here) '("/p/" . "p-1")))
      (when (eq mode 'agent-workspace-flow-mode)
        (let ((inhibit-read-only t))
          (put-text-property (point-min) (point-max) 'agent-workspace-flow-spot '(fold "ticket")))
        (should-error (agent-workspace--flow-move-here) :type 'user-error)))))

(provide 'agent-workspace-flow-move-tests)

;;; agent-workspace-flow-move-tests.el ends here
