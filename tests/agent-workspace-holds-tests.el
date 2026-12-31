;;; agent-workspace-holds-tests.el --- Tests for Agent workspace: workers held  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-holds.el: a worker held, and the minute to look.  h and the
;; button, in a pane's line and a folded bar, at 120 and 60 columns, in each
;; state; the role it had; who can't be held; what's refused; what leaves its
;; session open; the minute: when it begins, what ends it, its countdown's
;; ticks.  Those on sessions that are plain buffers, bd not run.  Then crews of
;; stand-in agents, their issues the stand-in bd's: a step finished on hold, the
;; next one another's; a claim given back; a release.  Elsewhere: crew.json
;; (saved-tests.el), the shell (request-tests.el), the limits
;; (coordinator-pool-tests.el), scaling (scaling-decide-tests.el,
;; scaling-act-tests.el).

;;; Code:

(require 'agent-workspace-test-helper)
(require 'agent-workspace-coordinator-dispatch-helper)

;; ====== HELPERS ======

(defmacro agent-workspace-test-holds (name &rest body)
  "BODY in a new project NAME (`project'), a frame 160x40, its app open.
Its crew: ada and ken, workers, looping, and lea, the lead.  Their sessions
plain buffers, at the desk; bd not run: `looks', how many the coordinator was
asked for."
  (declare (indent 1))
  `(agent-workspace-test-with-stand-in-bd
    (agent-workspace-test-with-reset
     (let* ((project (agent-workspace-test-dispatch--project (concat "holds-" ,name)))
            (default-directory project)
            (agent-workspace--crews (make-hash-table :test #'equal))
            (agent-workspace--apps (make-hash-table :test #'equal))
            (agent-workspace-loop t)
            (agent-workspace-minimap nil)
            (agent-workspace-pulse nil)
            (looks 0))
       (ignore looks)
       (agent-workspace-test-frame-size 160 40)
       (cl-letf (((symbol-function 'agent-workspace--start)
                  (lambda (agent)
                    (let ((buffer (get-buffer-create (agent-workspace-buffer-name agent))))
                      (with-current-buffer buffer (setq agent-workspace--agent agent))
                      (setf (agent-workspace-agent-buffer agent) buffer
                            (agent-workspace-agent-state agent) 'desk)
                      (agent-workspace--changed agent 'session)
                      buffer)))
                 ((symbol-function 'agent-workspace--stop)
                  (lambda (agent state &rest _)
                    (when (buffer-live-p (agent-workspace-agent-buffer agent))
                      (kill-buffer (agent-workspace-agent-buffer agent)))
                    (setf (agent-workspace-agent-buffer agent) nil
                          (agent-workspace-agent-state agent) state)
                    nil))
                 ((symbol-function 'agent-workspace--dispatch-soon) (lambda (&rest _) (cl-incf looks)))
                 ((symbol-function 'agent-workspace--issues-refresh) #'ignore)
                 ((symbol-function 'agent-workspace--crew-save-soon) #'ignore))
         (unwind-protect
             (let ((ada (agent-workspace-create :worker t :name "ada"))
                   (ken (agent-workspace-create :worker t :name "ken"))
                   (lea (agent-workspace-create :role "lead" :name "lea")))
               (ignore ken lea)
               (agent-workspace-open t)
               (agent-workspace-select ada)
               ,@body)
           (dolist (project (hash-table-keys agent-workspace--apps))
             (agent-workspace--close-app project))
           (agent-workspace-close-all)
           (set-frame-parameter nil 'agent-workspace nil)))))))

(defun agent-workspace-test-holds--works (agent id &optional role)
  "AGENT works on issue ID, as a ROLE (a builder), in its session."
  (puthash agent (cons (or role "builder") id) agent-workspace--session-roles)
  (puthash agent (cons id (or role "builder")) agent-workspace--worker-taking)
  (agent-workspace--note-issue agent id "the lexer")
  (setf (agent-workspace-agent-since agent) (float-time))
  (agent-workspace--set-state agent 'working)
  (puthash agent (list (agent-workspace-agent-buffer agent) id) agent-workspace--turned))

(defun agent-workspace-test-holds--ends (agent)
  "AGENT's turn ends, its issue handed on."
  (agent-workspace--set-state agent 'desk)
  (agent-workspace--note-issue agent nil))

(defun agent-workspace-test-holds--step (agent id &optional role)
  "AGENT does its step of issue ID as a ROLE, from its start to its end."
  (agent-workspace-test-holds--works agent id role)
  (agent-workspace-test-holds--ends agent))

(defun agent-workspace-test-holds--rested (agent seconds)
  "AGENT came to rest SECONDS ago, its minute to look, if any, begun then."
  (puthash agent (- (float-time) seconds) agent-workspace--queue-rested)
  (when-let* ((look (gethash agent agent-workspace--looks)))
    (plist-put look :until (+ (- (float-time) seconds) agent-workspace--look-seconds))))

(defun agent-workspace-test-holds--line (agent &optional width folded)
  "AGENT's line, in WIDTH columns (120), FOLDED or its pane's."
  (agent-workspace-line agent (or width 120) (not folded) folded))

(defun agent-workspace-test-holds--says (agent text &optional button)
  "Check that AGENT's lines say TEXT, and that BUTTON is their only one.
Its pane's and its folded bar's, in 120 and 60 columns: each fits, the button
whole.  TEXT in the wide ones; BUTTON nil: none."
  (dolist (folded '(nil t))
    (dolist (width '(120 60))
      (let* ((line (agent-workspace-test-holds--line agent width folded))
             (plain (substring-no-properties line)))
        (should (<= (string-width plain) width))
        (when (= width 120) (should (string-search text plain)))
        (should (equal (agent-workspace-test-holds--buttons line) (and button (list button))))))))

(defun agent-workspace-test-holds--buttons (line)
  "LINE's buttons, their text each."
  (let ((pos 0) buttons)
    (while (setq pos (text-property-any pos (length line) 'agent-workspace-button t line))
      (let ((end (or (next-single-property-change pos 'agent-workspace-button line) (length line))))
        (push (substring-no-properties line pos end) buttons)
        (setq pos end)))
    (nreverse buttons)))

(defun agent-workspace-test-holds--click (agent folded)
  "Click the button in AGENT's line, its pane's (nil) or FOLDED, 60 columns."
  (let* ((line (agent-workspace-test-holds--line agent 60 folded))
         (at (text-property-any 0 (length line) 'agent-workspace-button t line)))
    (if folded
        ;; In a buffer's text: its command takes the click.
        (call-interactively (lookup-key (get-text-property at 'keymap line) [mouse-1]) nil
                            (vector (list 'mouse-1 (list (selected-window) (point) '(0 . 0) 0))))
      (call-interactively (lookup-key (get-text-property at 'local-map line) [header-line mouse-1])))))

(defun agent-workspace-test-holds--key (agent)
  "The h key in AGENT's session, after the prefix."
  (with-current-buffer (agent-workspace-agent-buffer agent)
    (call-interactively (lookup-key agent-workspace-session-map "h"))))

;; ====== ITS KEY, THE BUTTON ======

(ert-deftest agent-workspace-holds/h-holds-and-releases ()
  "The h key on a bar, in the issue list (the selected one) and in a session
after the prefix holds a worker, and releases it: said; its loop and its pin
as they were.  Named by ? and in the right click's menu."
  (agent-workspace-test-holds "key"
    (agent-workspace-pin ken t)
    (let ((said nil) (menu nil) (changes nil)
          (bar (get-buffer-window (agent-workspace--bar-buffer ken))))
      (cl-letf (((symbol-function 'message) (lambda (format &rest args) (push (apply #'format format args) said)))
                ((symbol-function 'x-popup-menu) (lambda (_event items) (setq menu items) nil)))
        (add-hook 'agent-workspace-change-functions
                  (lambda (agent what) (when (eq what 'hold) (push agent changes))))
        (unwind-protect
            (progn
              (with-selected-window bar
                (should (eq (key-binding "h") #'agent-workspace-hold-here))
                (call-interactively (key-binding "h")))
              (should (agent-workspace-on-hold-p ken))
              (should-not (agent-workspace-on-hold-p ada))
              (should (equal (car said) "ken is held: it takes no new issue, and its chat stays (h releases it)"))
              (agent-workspace-test-holds--key ken)
              (should-not (agent-workspace-on-hold-p ken))
              (should (equal (car said) "ken is released: once free, it may get the next issue, in a fresh session"))
              (should (equal changes (list ken ken))))
          (setq agent-workspace-change-functions nil)))
      (with-selected-window (get-buffer-window (agent-workspace--issues-buffer project))
        (call-interactively (key-binding "h")))
      (should (agent-workspace-on-hold-p ada))
      (dolist (agent (list ada ken))
        (should (agent-workspace-agent-loop agent)))
      (should (agent-workspace-pinned-p ken))
      (should-not (agent-workspace-pinned-p ada))
      (let ((groups (with-selected-window bar (agent-workspace--help-groups (agent-workspace--help-map)))))
        (should (member '((("h" . agent-workspace-hold-here)) "hold it, its chat kept / release it")
                        (cdr (assoc "The agent" groups)))))
      (cl-letf (((symbol-function 'x-popup-menu) (lambda (_event items) (setq menu items) nil)))
        (agent-workspace-line-menu `(mouse-3 (,bar 1 (0 . 0) 0))))
      (should (member '("Held or not" . agent-workspace-hold-here) (cdr (cadr menu)))))))

(ert-deftest agent-workspace-holds/only-a-worker ()
  "The lead, an agent with a role of its own, one made for one job: not held,
why said, nothing changed."
  (agent-workspace-test-holds "worker"
    (should (equal (cadr (should-error (agent-workspace-test-holds--key lea) :type 'user-error))
                   "lea has a role of its own, lead, so it gets only what you give it: only a worker is held"))
    (puthash ken (list :maker nil) agent-workspace--once)
    (should (string-search "ken was made for one job"
                           (cadr (should-error (agent-workspace-hold ken t) :type 'user-error))))
    (remhash ken agent-workspace--once)
    (dolist (agent (list lea ken))
      (should-not (agent-workspace-on-hold-p agent)))
    (should-not (agent-workspace-test-holds--buttons (agent-workspace-test-holds--line lea)))))

(ert-deftest agent-workspace-holds/the-button-does-what-h-does ()
  "[Hold], then [Release], clicked in the pane's line and on the folded bar."
  (agent-workspace-test-holds "button"
    (agent-workspace-test-holds--step ada "demo-1")
    (dolist (folded '(nil t))
      (agent-workspace-test-holds--click ada folded)
      (should (agent-workspace-on-hold-p ada))
      (should-not (agent-workspace--look-until ada))
      (agent-workspace-test-holds--click ada folded)
      (should-not (agent-workspace-on-hold-p ada)))))

;; ====== ITS LINE ======

(ert-deftest agent-workspace-holds/its-line-in-each-state ()
  "The words, the ↻ and the one button in each state, in the pane's line and on
its folded bar, each fitting in 120 columns and in 60."
  (agent-workspace-test-holds "line"
    ;; No issue yet: no button, though h holds it.
    (agent-workspace-test-holds--says ada "ada ↻ · worker · ")
    (agent-workspace-hold ada t)
    (agent-workspace-test-holds--says ada "ada · worker · ⏸ held · " "[Release]")
    (agent-workspace-hold ada nil)
    ;; Works, not held, then held.
    (agent-workspace-test-holds--works ada "demo-1")
    (agent-workspace-test-holds--says ada "ada ↻ · builder · ")
    (agent-workspace-hold ada t)
    (agent-workspace-test-holds--says ada "ada · builder · " "[Release]")
    (should (string-search "demo-1" (agent-workspace-test-holds--line ada)))
    ;; Held, its step over.
    (agent-workspace-test-holds--ends ada)
    (agent-workspace-test-holds--rested ada 250)
    (agent-workspace-test-holds--says ada "ada · builder · ⏸ held · 4m" "[Release]")
    ;; Released, its session has worked on one.
    (agent-workspace-hold ada nil)
    (agent-workspace-test-holds--says ada "ada ↻ · builder · " "[Hold]")
    ;; Just finished, on screen.
    (agent-workspace-test-holds--step ada "demo-2")
    (agent-workspace-test-holds--rested ada 17.5)
    (agent-workspace-test-holds--says ada "ada ↻ · builder · ✓ done, have a look · 17s" "[Hold · 0:43]")
    ;; The minute over: as any worker at rest.
    (agent-workspace--look-over ada)
    (agent-workspace-test-holds--says ada "ada ↻ · builder · " "[Hold]")
    (should-not (string-search "have a look" (agent-workspace-test-holds--line ada)))))

(ert-deftest agent-workspace-holds/its-lane-in-the-minimap ()
  "Held at work, a ⏸ for its ↻; at rest, one alone, its state's, beside
\"held\", the role it had on hover; released, as before,
that role still."
  (agent-workspace-test-holds "lane"
    (cl-flet ((lane () (seq-find (lambda (lane) (eq (get-text-property 0 'agent-workspace-minimap-agent lane) ada))
                                 (car (agent-workspace--minimap-parts project 100)))))
      (agent-workspace-test-holds--works ada "demo-1")
      (should (string-search "↻" (lane)))
      (agent-workspace-hold ada t)
      (should-not (string-search "↻" (lane)))
      (should (string-search "⏸" (lane)))
      (agent-workspace-test-holds--ends ada)
      (should-not (string-search "↻" (lane)))
      (should (string-match-p "\\`[^⏸]*⏸  ?held *\\'" (lane)))
      (should (equal (get-text-property 1 'help-echo (lane)) "ada · builder"))
      (agent-workspace-hold ada nil)
      (should (string-search "↻" (lane)))
      (should-not (string-search "held" (lane)))
      (should (equal (get-text-property 1 'help-echo (lane)) "ada · builder")))))

(defun agent-workspace-test-holds--shows (agent role dimmed)
  "Check that AGENT's lines and its lane say ROLE, DIMMED or not.
Its pane's line and its folded bar's; the lane on hover, and by ROLE's icon."
  (dolist (folded '(nil t))
    (let* ((line (agent-workspace-test-holds--line agent 120 folded))
           (at (string-search (format " · %s · " role) line)))
      (should at)
      (should (eq (null (memq 'agent-workspace-label (ensure-list (get-text-property (+ at 3) 'face line))))
                  dimmed))))
  (let* ((lane (seq-find (lambda (lane) (eq (get-text-property 0 'agent-workspace-minimap-agent lane) agent))
                         (car (agent-workspace--minimap-parts (agent-workspace-agent-project agent) 100))))
         ;; After a blank, its avatar (two columns) and a space.
         (icon (substring-no-properties
                (agent-workspace-role-glyph agent nil (and (not (equal role "worker")) role)))))
    (should (equal (get-text-property 1 'help-echo lane)
                   (format "%s · %s" (agent-workspace-agent-name agent) role)))
    (should (equal (substring-no-properties lane 4 (+ 4 (length icon))) icon))
    (should (eq (not (member (plist-get (agent-workspace--fg agent) :foreground)
                             (mapcar (lambda (face) (and (consp face) (plist-get face :foreground)))
                                     (let ((face (get-text-property 4 'face lane)))
                                       (if (keywordp (car-safe face)) (list face) (ensure-list face))))))
                dimmed))))

(ert-deftest agent-workspace-holds/the-role-it-last-had ()
  "A worker at rest, its chat not on screen: its line and its lane say the role
it last had, dimmed, napping too, after its minute to look, and held then
released.  Its next issue's, not dimmed, once it has one; \"worker\" in a session
with no turn on an issue.  A role of its own is never dimmed."
  (agent-workspace-test-holds "last"
    ;; Their icons differ: the lane's says which.
    (should-not (equal (agent-workspace-role-glyph ken) (agent-workspace-role-glyph ken nil "reviewer")))
    (agent-workspace-test-holds--shows ken "worker" nil)
    (agent-workspace-test-holds--shows lea "lead" nil)
    (agent-workspace-test-holds--works ken "demo-1" "reviewer")
    (agent-workspace-test-holds--shows ken "reviewer" nil)
    (agent-workspace-test-holds--ends ken)
    (should-not (agent-workspace--look-until ken))
    (agent-workspace-test-holds--shows ken "reviewer" t)
    (agent-workspace--set-state ken 'nap)
    (agent-workspace-test-holds--shows ken "reviewer" t)
    (agent-workspace-hold ken t)
    (agent-workspace-test-holds--shows ken "reviewer" t)
    (agent-workspace-hold ken nil)
    (agent-workspace-test-holds--shows ken "reviewer" t)
    (agent-workspace-test-holds--works ken "demo-2")
    (agent-workspace-test-holds--shows ken "builder" nil)
    ;; On screen: its minute to look, then over.
    (agent-workspace-test-holds--step ada "demo-3" "reviewer")
    (should (agent-workspace--look-until ada))
    (agent-workspace-test-holds--shows ada "reviewer" t)
    (agent-workspace--look-over ada)
    (agent-workspace-test-holds--shows ada "reviewer" t)
    ;; Started again, with no issue.
    (agent-workspace--stop ada 'waking)
    (puthash ada (list nil) agent-workspace--session-roles)
    (agent-workspace--start ada)
    (agent-workspace-test-holds--shows ada "worker" nil)
    ;; You talk to it: a turn, on no issue.
    (agent-workspace--note-turn ada)
    (agent-workspace-test-holds--shows ada "worker" nil)))

(ert-deftest agent-workspace-holds/its-last-role-is-only-shown ()
  "A reviewer before, at rest: it has no role, in `status' too, so no role's
max counts it, #reviewer isn't it, and it's free for a build."
  (agent-workspace-test-holds "shown"
    (agent-workspace-test-holds--step ken "demo-1" "reviewer")
    (should (equal (agent-workspace--shown-role-text ken) "reviewer"))
    (should-not (agent-workspace-agent-role ken))
    (should (equal (agent-workspace-role-text ken) "worker"))
    (let ((status (seq-find (lambda (agent) (equal (plist-get agent :name) "ken"))
                            (plist-get (agent-workspace--request-status project) :agents))))
      (should status)
      (should (eq (plist-get status :role) :null)))
    (should-not (assoc "reviewer" (plist-get (agent-workspace--pool project) :counts)))
    (should (string-search "Nobody in this crew is a reviewer"
                           (cadr (should-error (agent-workspace--inbox-targets project "#reviewer")
                                               :type 'user-error))))
    (should (memq ken (agent-workspace--coordinator-free project)))))

(ert-deftest agent-workspace-holds/a-permission-s-buttons-alone ()
  "Its hand raised, held or not: the permission's buttons, no other."
  (agent-workspace-test-holds "hand"
    (agent-workspace-test-holds--works ada "demo-1")
    (cl-letf (((symbol-function 'agent-workspace-hand-ask) (lambda (&rest _) t))
              ((symbol-function 'agent-workspace-hand-options) (lambda (&rest _) '(("Allow (y)") ("Reject (n)")))))
      (agent-workspace--set-state ada 'hand)
      (dolist (on '(nil t))
        (agent-workspace-hold ada on)
        (dolist (folded '(nil t))
          (should (equal (agent-workspace-test-holds--buttons (agent-workspace-test-holds--line ada 120 folded))
                         '("[Allow (y)]" "[Reject (n)]"))))))))

(ert-deftest agent-workspace-holds/its-role-is-only-shown ()
  "Held at rest, it has the role it had in its line alone: its own is gone, no
limit counts it, and a message to #builder isn't for it; one to it is.  A new
session keeps what's shown; released, that one has worked on nothing."
  (agent-workspace-test-holds "role"
    (agent-workspace-hold ada t)
    (agent-workspace-test-holds--step ada "demo-1")
    (should-not (agent-workspace-agent-role ada))
    (should (equal (agent-workspace--shown-role-text ada) "builder"))
    (should-not (assoc "builder" (plist-get (agent-workspace--pool project) :counts)))
    (should (string-search "Nobody in this crew is a builder"
                           (cadr (should-error (agent-workspace--inbox-targets project "#builder") :type 'user-error))))
    (should (equal (agent-workspace--inbox-targets project "ada") '("ada")))
    (agent-workspace--stop ada 'waking)
    (remhash ada agent-workspace--session-roles)
    (agent-workspace--start ada)
    (should (equal (agent-workspace--shown-role-text ada) "builder"))
    (agent-workspace-hold ada nil)
    (should (equal (agent-workspace--shown-role-text ada) "worker"))))

;; ====== ITS CHAT STAYS ======

(ert-deftest agent-workspace-holds/nothing-is-given-to-it ()
  "The coordinator doesn't count it as free, nor offers it an issue; one you
give is refused, bd not asked.  Released, its idle time from zero, it's free,
and the coordinator looks."
  (agent-workspace-test-holds "given"
    (agent-workspace-test-holds--rested ada 7200)
    (should (memq ada (agent-workspace--coordinator-free project)))
    (agent-workspace-hold ada t)
    (should-not (memq ada (agent-workspace--coordinator-free project)))
    (should-not (agent-workspace--dispatch-active-p ada))
    (should-not (agent-workspace--dispatch-free-p ada))
    (should-not (agent-workspace--queue-startable-p ada nil))
    (agent-workspace-loop-set ada nil)
    (should (agent-workspace--run-hook-until-success agent-workspace--offer-skip-handlers
                                                     'agent-workspace-offer-skip-functions ada))
    (agent-workspace-loop-set ada t)
    (cl-letf (((symbol-function 'agent-workspace--bd-ask) (lambda (&rest _) (error "Asked"))))
      (should (equal (cadr (should-error (agent-workspace-give-issue ada "demo-9" "the lexer" "task") :type 'user-error))
                     "demo-9 not given: ada is held: release it first (h)")))
    (should (equal (agent-workspace-coordinator-stays ada) "it's held"))
    (setq looks 0)
    (agent-workspace-hold ada nil)
    (should (> looks 0))
    (should (memq ada (agent-workspace--coordinator-free project)))
    (should (< (- (float-time) (agent-workspace--queue-rested-since ada (float-time))) 5))))

(ert-deftest agent-workspace-holds/nothing-else-ends-its-session ()
  "Held at rest, a monitor's restart does nothing and says so, the way back
from a borrowed worktree waits for the release, a pause leaves it; in its
minute to look the first two wait too.  Held at work, a pause isn't for it to
skip, until it has finished."
  (agent-workspace-test-holds "stays"
    (let ((started nil))
      (cl-letf (((symbol-function 'agent-workspace-restart) (lambda (agent &rest _) (push agent started)))
                ((symbol-function 'agent-workspace--borrow-misplaced-p) #'always)
                ((symbol-function 'agent-workspace--give-ready-p) #'always)
                (event (list :agent ada :kind 'rest)))
        (puthash ada t agent-workspace--borrow-sessions)
        (unwind-protect
            (progn
              (agent-workspace-test-holds--works ada "demo-1")
              (agent-workspace-hold ada t)
              (should-not (agent-workspace--pause-exempt-p ada))
              (agent-workspace-test-holds--ends ada)
              (should (agent-workspace--pause-exempt-p ada))
              (should (equal (agent-workspace--monitor-restart event)
                             '(:did "not started again: it's held" :settled t)))
              (agent-workspace--borrow-leave ada)
              (should-not started)
              (agent-workspace-hold ada nil)
              (should (agent-workspace-test-wait-for (lambda () started) 5))
              (setq started nil)
              (agent-workspace-test-holds--step ada "demo-2")
              (should (equal (plist-get (agent-workspace--monitor-restart event) :did)
                             "not started again: its step has just ended, and its chat is on screen"))
              (agent-workspace--borrow-leave ada)
              (should-not started)
              (agent-workspace--look-over ada)
              (should started))
          (remhash ada agent-workspace--borrow-sessions))))))

;; ====== THE MINUTE TO LOOK ======

(ert-deftest agent-workspace-holds/a-minute-for-one-on-screen ()
  "Its step over with its chat on screen, a looping worker gets no issue for a
minute: not free, its idle time running, about to be free for the queue, and
not removed.  Looking away, or a turn you start, doesn't change when it's
over.  Then it's free, and the coordinator looks."
  (agent-workspace-test-holds "minute"
    (agent-workspace-test-holds--step ada "demo-1")
    (let ((until (agent-workspace--look-until ada)))
      (should (< 55 (- until (float-time)) 60.01))
      (should-not (memq ada (agent-workspace--coordinator-free project)))
      (should-not (agent-workspace--dispatch-free-p ada))
      (should-not (agent-workspace--queue-free-p ada nil))
      (should (equal (agent-workspace--queue-ending-until ada nil (float-time)) until))
      (should (equal (agent-workspace-coordinator-stays ada) "its step has just ended, and its chat is on screen"))
      (agent-workspace-select lea)
      (setf (agent-workspace-agent-since ada) (float-time))
      (agent-workspace--set-state ada 'working)
      (agent-workspace--set-state ada 'desk)
      (should (equal (agent-workspace--look-until ada) until)))
    (setq looks 0)
    (let ((timer (plist-get (gethash ada agent-workspace--looks) :timer)))
      (should (memq timer timer-list))
      (apply (timer--function timer) (timer--args timer))
      (should-not (memq timer timer-list)))
    (should-not (agent-workspace--look-until ada))
    (should (> looks 0))
    (should (memq ada (agent-workspace--coordinator-free project)))))

(ert-deftest agent-workspace-holds/no-minute ()
  "None for one whose chat isn't on screen, whose loop is off, that's held,
that had no issue; its loop turned off, its session started again, or a hold
ends it."
  (agent-workspace-test-holds "no-minute"
    (cl-flet ((looks-p () (and (agent-workspace--look-until ada) t)))
      (agent-workspace--set-state ada 'working)
      (agent-workspace--set-state ada 'desk)
      (should-not (looks-p))
      (cl-letf (((symbol-function 'agent-workspace--looked-at-p) #'ignore))
        (agent-workspace-test-holds--step ada "demo-1"))
      (should-not (looks-p))
      ;; Seen afterwards: no.
      (agent-workspace--changed ada 'state)
      (should-not (looks-p))
      (agent-workspace-loop-set ada nil)
      (agent-workspace-test-holds--step ada "demo-2")
      (should-not (looks-p))
      (agent-workspace-loop-set ada t)
      (agent-workspace-hold ada t)
      (agent-workspace-test-holds--step ada "demo-3")
      (should-not (looks-p))
      (agent-workspace-hold ada nil)
      (dolist (end (list (lambda () (agent-workspace-loop-set ada nil) (agent-workspace-loop-set ada t))
                         (lambda () (agent-workspace--start ada))
                         (lambda () (agent-workspace-test-holds--key ada) (agent-workspace-hold ada nil))))
        (agent-workspace-test-holds--step ada "demo-4")
        (should (looks-p))
        (funcall end)
        (should-not (looks-p))))))

(ert-deftest agent-workspace-holds/a-minute-once-its-background-work-is-over ()
  "Its turn over, then found to wait on its background work: its minute begins
once that's over, whole."
  (agent-workspace-test-holds "background"
    (agent-workspace-test-holds--step ada "demo-1")
    (should (agent-workspace--look-until ada))
    (agent-workspace--set-state ada 'waiting)
    (should-not (agent-workspace--look-until ada))
    (agent-workspace--set-state ada 'desk)
    (should (< 55 (- (agent-workspace--look-until ada) (float-time))))))

(ert-deftest agent-workspace-holds/the-countdown-s-ticks ()
  "In its minute, its line drawn again by the second; held, by the minute after
the first; at rest, not held, never; the app not shown, no timer at all."
  (agent-workspace-test-holds "ticks"
    (should-not (agent-workspace--tick-next))
    (agent-workspace-test-holds--step ada "demo-1")
    (should (timerp agent-workspace--timer))
    (agent-workspace-test-holds--rested ada 17.25)
    (should (<= 0.05 (agent-workspace--tick-next) 1))
    (cl-letf (((symbol-function 'agent-workspace--shown-p) #'ignore))
      (should-not (agent-workspace--tick-next))
      (agent-workspace--tick-schedule)
      (should-not agent-workspace--timer))
    (agent-workspace-hold ada t)
    (should (timerp agent-workspace--timer))
    (agent-workspace-test-holds--rested ada 70)
    (should (< 45 (agent-workspace--tick-next) 50.01))
    (agent-workspace-hold ada nil)
    (should-not (agent-workspace--tick-next))
    (should-not agent-workspace--timer)))

;; ====== IN A CREW AT WORK ======

(defun agent-workspace-test-holds--until (predicate)
  "Wait until PREDICATE returns non-nil, 30 seconds at most; fail if it doesn't."
  (should (agent-workspace-test-dispatch--wait predicate 30)))

(ert-deftest agent-workspace-holds/its-step-finished-the-next-another-s ()
  "ada held while she works: not interrupted, she closes her issue, and keeps
her session; the next one is bob's.  Released, she's given one, in a fresh
session."
  (agent-workspace-test-dispatch--with-crew "holds-step"
    (let* ((first (agent-workspace-test-dispatch--issue project "close: first" "build" 0))
           (ada (agent-workspace-test-dispatch--create "ada"))
           (bob (agent-workspace-test-dispatch--create "bob"))
           (held nil)
           (hold (lambda (agent what)
                   (when (and (eq agent ada) (eq what 'state) (not held) (agent-workspace-agent-issue ada)
                              (eq (agent-workspace-agent-state ada) 'working))
                     (setq held (agent-workspace-agent-buffer ada))
                     (agent-workspace-hold ada t)
                     (should (eq (agent-workspace-agent-state ada) 'working))))))
      (add-hook 'agent-workspace-change-functions hold)
      (unwind-protect
          (progn
            (agent-workspace-loop-set ada t)
            (should (equal (agent-workspace-test-dispatch--closed project first) "closed")))
        (remove-hook 'agent-workspace-change-functions hold))
      (should held)
      (agent-workspace-test-holds--until
       (lambda () (and (not (agent-workspace-agent-issue ada)) (memq (agent-workspace-agent-state ada) '(desk done nap)))))
      (let ((next (agent-workspace-test-dispatch--issue project "close: next" "build" 0)))
        (agent-workspace--dispatch-look-all project)
        (agent-workspace-test-dispatch--quiet ada)
        (should (equal (agent-workspace-test-dispatch--status project next) "open"))
        (agent-workspace-loop-set bob t)
        (should (equal (agent-workspace-test-dispatch--closed project next) "closed"))
        (should (agent-workspace-test-dispatch--prompts "bob"))
        ;; His until it's looked at: a place of the pool's.
        (agent-workspace-test-holds--until (lambda () (not (agent-workspace-agent-issue bob)))))
      (should (eq (agent-workspace-agent-buffer ada) held))
      (should (buffer-live-p held))
      (should (equal (agent-workspace--shown-role-text ada) "builder"))
      (should (= (length (agent-workspace-test-dispatch--prompts "ada")) 1))
      (agent-workspace-loop-set bob nil)
      (let ((another (agent-workspace-test-dispatch--issue project "close: another" "build" 0)))
        (agent-workspace-hold ada nil)
        (should (equal (agent-workspace-test-dispatch--closed project another) "closed"))
        (should (equal (car (last (agent-workspace-test-dispatch--sessions "ada")))
                       (list (format "Work on %s: close: another" another))))))))

(ert-deftest agent-workspace-holds/a-build-after-a-review ()
  "ken, shown as the reviewer he was, is given the build that's ready next, and
is a builder."
  (agent-workspace-test-dispatch--with-crew "holds-another-role"
    (let* ((review (agent-workspace-test-dispatch--issue project "close: review" "review" 0))
           (ken (agent-workspace-test-dispatch--create "ken"))
           (shown nil)
           (note (lambda (agent what)
                   (when (and (eq agent ken) (eq what 'issue) (agent-workspace-agent-issue ken))
                     (push (agent-workspace--shown-role-text ken) shown)))))
      (add-hook 'agent-workspace-change-functions note)
      (unwind-protect
          (progn
            (agent-workspace-loop-set ken t)
            (should (equal (agent-workspace-test-dispatch--closed project review) "closed"))
            (agent-workspace-test-holds--until
             (lambda () (and (not (agent-workspace-agent-issue ken)) (memq (agent-workspace-agent-state ken) '(desk done nap)))))
            (should (equal (agent-workspace--last-role ken) "reviewer"))
            (let ((build (agent-workspace-test-dispatch--issue project "close: build" "build" 0)))
              (agent-workspace--dispatch-look-all project)
              (should (equal (agent-workspace-test-dispatch--closed project build) "closed"))))
        (remove-hook 'agent-workspace-change-functions note))
      (should (equal (seq-uniq (reverse shown)) '("reviewer" "builder"))))))

(ert-deftest agent-workspace-holds/a-claim-on-its-way-goes-back ()
  "The h key while an issue is being claimed for ada, at rest: it's open
again, and her session isn't started again."
  (agent-workspace-test-dispatch--with-crew "holds-claim"
    (let* ((id (agent-workspace-test-dispatch--issue project "hold: it" "build" 0))
           (ada (agent-workspace-test-dispatch--create "ada"))
           (buffer (agent-workspace-agent-buffer ada))
           (ask (symbol-function 'agent-workspace--bd-ask))
           (claimed nil))
      (cl-letf (((symbol-function 'agent-workspace--bd-ask)
                 (lambda (project actor args callback)
                   (funcall ask project actor args
                            (if (not (member "--claim" args)) callback
                              (lambda (result)
                                (setq claimed t)
                                (agent-workspace-hold ada t)
                                (funcall callback result)))))))
        (agent-workspace-loop-set ada t)
        (agent-workspace-test-holds--until (lambda () claimed))
        (agent-workspace-test-dispatch--quiet ada)
        (agent-workspace-test-holds--until
         (lambda () (equal (agent-workspace-test-dispatch--status project id) "open"))))
      (should-not (agent-workspace-agent-issue ada))
      (should (eq (agent-workspace-agent-buffer ada) buffer))
      (should-not (agent-workspace-test-dispatch--prompts "ada")))))

(ert-deftest agent-workspace-holds/one-given-before-goes-on ()
  "An issue you gave ada while she worked, then H: she gets it once her turn is
over, though she's held; the one after is refused."
  (agent-workspace-test-dispatch--with-crew "holds-before"
    (let ((id (agent-workspace-test-dispatch--issue project "hold: given" "build" 0))
          (ada (agent-workspace-test-dispatch--create "ada")))
      (agent-workspace-send ada "hold, please" :submit t)
      (agent-workspace-test-dispatch--all-in (list ada) 'working)
      (agent-workspace-give-issue ada id "hold: given" "task")
      (agent-workspace-hold ada t)
      (agent-workspace-interrupt ada)
      (agent-workspace-test-holds--until
       (lambda () (seq-some (lambda (prompt) (string-prefix-p (format "Work on %s" id) prompt))
                            (agent-workspace-test-dispatch--prompts "ada"))))
      (should (agent-workspace-on-hold-p ada))
      (should (equal (agent-workspace--shown-role-text ada) "builder"))
      (should-error (agent-workspace-give-issue ada "demo-99" "another" "task") :type 'user-error))))

(ert-deftest agent-workspace-holds/a-failure-s-retries-go-on ()
  "Held with an issue whose turn fails, ada is tried again as any worker is:
three times, then she stops."
  (agent-workspace-test-dispatch--with-crew "holds-fails"
    (let* ((id (agent-workspace-test-dispatch--issue project "fail: always" "build" 1))
           (ada (agent-workspace-test-dispatch--create "ada")))
      (agent-workspace-loop-set ada t)
      (agent-workspace-test-holds--until (lambda () (equal (agent-workspace-agent-issue ada) id)))
      (agent-workspace-hold ada t)
      (agent-workspace-test-holds--until (lambda () (agent-workspace--dispatch-get ada :stopped)))
      (should (= (length (agent-workspace-test-dispatch--prompts "ada")) 3))
      (should (agent-workspace-on-hold-p ada)))))

(ert-deftest agent-workspace-holds/another-takes-it-during-the-minute ()
  "ada in her minute to look, an issue ready: ken, free, takes it at once.  The
next waits, ada its reason, until her minute is over: then it's hers."
  (agent-workspace-test-dispatch--with-crew "holds-minute"
    (let* ((ada (agent-workspace-test-dispatch--create "ada"))
           (ken (agent-workspace-test-dispatch--create "ken"))
           (one (agent-workspace-test-dispatch--issue project "close: one" "build" 0)))
      (cl-letf (((symbol-function 'agent-workspace--looked-at-p) (lambda (agent) (eq agent ada))))
        (agent-workspace-loop-set ada t)
        (should (equal (agent-workspace-test-dispatch--closed project one) "closed"))
        (agent-workspace-test-holds--until (lambda () (agent-workspace--look-until ada)))
        (let ((two (agent-workspace-test-dispatch--issue project "hold: two" "build" 0)))
          (agent-workspace-loop-set ken t)
          (agent-workspace-test-holds--until (lambda () (equal (agent-workspace-agent-issue ken) two))))
        (let ((three (agent-workspace-test-dispatch--issue project "hold: three" "test" 0)))
          (agent-workspace--dispatch-look-all project)
          (agent-workspace-test-dispatch--quiet ada)
          (should (equal (agent-workspace-test-dispatch--status project three) "open"))
          (should (string-search "ada's step has just ended, and its chat is on screen"
                                 (cdr (agent-workspace--coordinator-no-worker project "tester"
                                                                              (agent-workspace--pool project)))))
          (agent-workspace--look-over ada)
          (agent-workspace-test-holds--until (lambda () (equal (agent-workspace-agent-issue ada) three))))))))

(provide 'agent-workspace-holds-tests)

;;; agent-workspace-holds-tests.el ends here
