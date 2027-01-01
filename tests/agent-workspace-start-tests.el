;;; agent-workspace-start-tests.el --- Tests for Agent workspace: a start, watched  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-start.el: an agent's start cut short or hung, tried again,
;; a few times; a slow one left alone; what it's sent meanwhile.  On the
;; stand-in agent's sessions (agent-workspace-coordinator-dispatch-helper.el),
;; `agent-shell--start' made to fail as each test wants.

;;; Code:

(require 'agent-workspace-test-helper)
(require 'agent-workspace-coordinator-dispatch-helper)

(defvar agent-shell-remember-sessions)
(defvar agent-shell-mock-agent-acp-command)

;; ====== HELPERS ======

(defmacro agent-workspace-test-start (name starts &rest body)
  "BODY in a new project NAME, ada at the desk, then its next starts as STARTS.
STARTS: a list of functions, each called in place of `agent-shell--start' with
a function that does what it does; the last one's for those after it too, nil:
as it is.  `started': how many there were.  A start isn't taken for hung while
the test runs, its stand-in slow to come up on a busy machine: a test of one
that is makes its looks few (`agent-workspace--start-ticks')."
  (declare (indent 2))
  `(agent-workspace-test-dispatch--with-crew ,name
     (let* ((agent-workspace--start-tick 0.2)
            (agent-workspace--start-ticks 100)
            (agent-workspace--start-again-after 0.05)
            (ada (agent-workspace-test-dispatch--create "ada"))
            (start (symbol-function 'agent-shell--start))
            (starts ,starts)
            (started 0))
       (cl-letf (((symbol-function 'agent-shell--start)
                  (lambda (&rest args)
                    (cl-incf started)
                    (let ((how (if (cdr starts) (pop starts) (car starts)))
                          (go (lambda () (apply start args))))
                      (if how (funcall how go) (funcall go))))))
         ,@body))))

(defun agent-workspace-test-start--pump (seconds)
  "Emacs's timers and processes run for SECONDS, as in a start that waits."
  (let ((end (+ (float-time) seconds)))
    (while (< (float-time) end)
      (accept-process-output nil 0.02))))

(defun agent-workspace-test-start--forever (_go)
  "A start that waits for ever."
  (agent-workspace-test-start--pump 60)
  (error "Never cut"))

(defun agent-workspace-test-start--state (agent state)
  "Wait for AGENT to be in STATE."
  (should (agent-workspace-test-dispatch--wait (lambda () (eq (agent-workspace-agent-state agent) state)) 20)))

(defun agent-workspace-test-start--got (text)
  "How many times ada was sent TEXT."
  (cl-count text (agent-workspace-test-dispatch--prompts "ada") :test #'equal))

;; ====== CUT SHORT ======

(ert-deftest agent-workspace-start/cut-by-a-quit ()
  "A quit as its session is made: started again by itself, said in the room;
what waited for its start called once it did."
  (agent-workspace-test-start "start-quit" (list (lambda (_go) (signal 'quit nil)) nil)
    (let ((then 0))
      (should (eq (condition-case nil
                      (agent-workspace-restart ada nil (lambda (_agent) (cl-incf then)))
                    (quit 'quit))
                  'quit))
      (should (eq (agent-workspace-agent-state ada) 'waking))
      (agent-workspace-test-start--state ada 'desk)
      (should (= started 2))
      (should (= then 1))
      (should (= (length (agent-shell-buffers)) 1))
      (should (member '("note" . "its start was cut short: starting it again (try 2 of 3)")
                      (agent-workspace-test-dispatch--room project "ada")))
      ;; Awake: nothing counted, nothing watched.
      (should-not (gethash ada agent-workspace--start-cuts))
      (should-not (gethash ada agent-workspace--start-watches)))))

(ert-deftest agent-workspace-start/cut-by-a-throw ()
  "A throw past it, its session made already: that one's gone, and it's
started again."
  (agent-workspace-test-start "start-throw" (list (lambda (go) (funcall go) (throw 'out 'thrown)) nil)
    (should (eq (catch 'out (agent-workspace-restart ada)) 'thrown))
    (agent-workspace-test-start--state ada 'desk)
    (should (= started 2))
    (should (equal (agent-shell-buffers) (list (agent-workspace-agent-buffer ada))))))

(ert-deftest agent-workspace-start/cut-each-time ()
  "Cut short each time: stuck after its tries, saying why; woken, it has as
many again."
  (agent-workspace-test-start "start-cut" (list (lambda (_go) (throw 'out nil)))
    (cl-letf* ((again (symbol-function 'agent-workspace--start))
               ((symbol-function 'agent-workspace--start) (lambda (agent) (catch 'out (funcall again agent)))))
      (agent-workspace-restart ada)
      (agent-workspace-test-start--state ada 'stuck)
      (should (= started 3))
      (should (equal (agent-workspace-agent-error ada) "its session: its start was cut short (started 3 times)"))
      (setq starts (list (lambda (_go) (throw 'out nil)) nil))
      (agent-workspace-wake ada)
      (agent-workspace-test-start--state ada 'desk)
      (should (= started 5)))))

(ert-deftest agent-workspace-start/asleep-before-it-s-tried-again ()
  "Put to sleep before its next try: it stays asleep."
  (agent-workspace-test-start "start-asleep" (list (lambda (_go) (throw 'out nil)) nil)
    (let ((agent-workspace--start-again-after 0.2))
      (catch 'out (agent-workspace-restart ada))
      (agent-workspace-sleep ada)
      (agent-workspace-test-start--pump 0.5)
      (should (eq (agent-workspace-agent-state ada) 'asleep))
      (should (= started 1)))))

;; ====== HUNG ======

(ert-deftest agent-workspace-start/never-finishing ()
  "Its start waits for ever: cut and tried again, then stuck, saying why;
its caller goes on.  What it was sent meanwhile isn't: said once."
  (agent-workspace-test-start "start-hung" (list #'agent-workspace-test-start--forever)
    (let ((agent-workspace--start-ticks 4)
          (late nil))
      (run-at-time 0.1 nil (lambda ()
                             (should (eq (agent-workspace-send ada "hello" :submit t
                                                               :late (lambda (why) (push why late)))
                                         'sent))))
      (should-not (agent-workspace-restart ada))
      (agent-workspace-test-start--state ada 'stuck)
      (should (= started 3))
      (should (string-match-p "\\`its session: nothing came of its start for .* (started 3 times)\\'"
                              (agent-workspace-agent-error ada)))
      (should (agent-workspace-test-dispatch--wait (lambda () late)))
      (agent-workspace-test-start--pump 0.2)
      (should (= (length late) 1))
      (should (string-match-p "\\`ada is stuck (its session: nothing came of its start" (car late)))
      (should (= (agent-workspace-test-start--got "hello") 0)))))

(ert-deftest agent-workspace-start/its-agent-silent ()
  "Its session there, its agent saying nothing: stopped and started again; what
that session was sent goes to the next, once."
  (agent-workspace-test-start "start-silent"
      (list (lambda (go) (let ((agent-shell-mock-agent-acp-command '("sleep" "60"))) (funcall go)))
            ;; This one may take its time.
            (lambda (go) (setq agent-workspace--start-ticks 100) (funcall go)))
    (let* ((agent-workspace--start-ticks 4)
           (first (agent-workspace-restart ada)))
      (should (buffer-live-p first))
      (agent-workspace-send ada "hello" :submit t)
      (agent-workspace-test-start--state ada 'done)
      (should-not (buffer-live-p first))
      (should (= started 2))
      (should (= (agent-workspace-test-start--got "hello") 1)))))

(ert-deftest agent-workspace-start/slow-but-going ()
  "Slow, on the stack or its agent's steps far apart: neither cut nor started
twice."
  (agent-workspace-test-start "start-slow"
      (list (lambda (go)
              (agent-workspace-test-start--pump 0.5)
              (let ((agent-shell-mock-agent-acp-command '("sleep" "60"))) (funcall go))))
    (let* ((agent-workspace--start-ticks 4)
           (buffer (agent-workspace-restart ada)))
      (dotimes (_ 6)
        (agent-workspace-test-start--pump 0.3)
        (with-current-buffer buffer (agent-shell--emit-event :event 'init-client)))
      (should (eq (agent-workspace-agent-buffer ada) buffer))
      (should (eq (agent-workspace-agent-state ada) 'waking))
      (should (= started 1)))))

;; ====== SENT MEANWHILE, STARTED AGAIN MEANWHILE ======

(ert-deftest agent-workspace-start/sent-before-its-session-is-there ()
  "Sent something while its session is made: it gets it, once."
  (agent-workspace-test-start "start-sent"
      (list (lambda (go) (agent-workspace-test-start--pump 0.4) (funcall go)))
    (let ((late nil))
      (run-at-time 0.1 nil (lambda ()
                             (should-not (agent-workspace-live-p ada))
                             (agent-workspace-send ada "hello" :submit t :late (lambda (why) (push why late)))))
      (agent-workspace-restart ada)
      (agent-workspace-test-start--state ada 'done)
      (agent-workspace-test-start--pump 0.2)
      (should (= (agent-workspace-test-start--got "hello") 1))
      (should (equal late '(nil))))))

(ert-deftest agent-workspace-start/started-again-while-it-waits ()
  "Reset while its start waits: a session, with what it was sent; the start
that waited, over at last, leaves it alone, and its own session goes."
  (agent-workspace-test-start "start-reset"
      (list (lambda (go) (agent-workspace-test-start--pump 0.5) (funcall go)) nil)
    (let ((reset nil))
      (run-at-time 0.1 nil (lambda () (agent-workspace-send ada "hello" :submit t)))
      (run-at-time 0.2 nil (lambda () (setq reset (agent-workspace-restart ada))))
      (should-not (agent-workspace-restart ada))
      (should (buffer-live-p reset))
      (agent-workspace-test-start--state ada 'done)
      (should (= started 2))
      (should (equal (agent-shell-buffers) (list reset)))
      (should (eq (agent-workspace-agent-buffer ada) reset))
      (should (= (agent-workspace-test-start--got "hello") 1)))))

;; An agent's first prompt, or its issue's, is what its start calls once it's
;; there (`agent-workspace--create-start').
(ert-deftest agent-workspace-start/started-again-its-first-prompt-kept ()
  "Reset while its start waits: what that start was to call once it's there is
called by the one that took its place, once, though it's reset again after."
  (agent-workspace-test-start "start-then"
      (list (lambda (go) (agent-workspace-test-start--pump 0.8) (funcall go)) nil)
    (let ((then 0)
          (before nil))
      (run-at-time 0.1 nil (lambda () (agent-workspace-restart ada)))
      (run-at-time 0.5 nil (lambda ()
                             (setq before then)
                             (agent-workspace-restart ada)))
      (should-not (agent-workspace-restart ada nil (lambda (agent)
                                                     (cl-incf then)
                                                     (agent-workspace-send agent "first" :submit t))))
      (agent-workspace-test-start--pump 0.3)
      (should (= started 3))
      (should (equal before 1))
      (should (= then 1))
      (should (= (length (agent-shell-buffers)) 1)))))

(ert-deftest agent-workspace-start/started-again-with-another-to-call ()
  "Started again with something else to call, while its start waits, and cut:
that's called, once, not the first's, though the first ends in between."
  (agent-workspace-test-start "start-thens"
      (list (lambda (go) (agent-workspace-test-start--pump 0.3) (funcall go)) (lambda (_go) (throw 'out nil)) nil)
    (let ((agent-workspace--start-again-after 0.6)
          (called nil))
      (run-at-time 0.1 nil (lambda ()
                             (catch 'out (agent-workspace-restart ada nil (lambda (_) (push 'second called))))))
      (should-not (agent-workspace-restart ada nil (lambda (_) (push 'first called))))
      (should-not called)
      (agent-workspace-test-start--state ada 'desk)
      (should (= started 3))
      (should (equal called '(second))))))

(ert-deftest agent-workspace-start/given-an-issue-reset-while-it-waits ()
  "Given an issue, its fresh session's start waits, and it's reset: the issue
stays its, sent once to the session it has."
  (agent-workspace-test-start "start-given"
      (list (lambda (go) (agent-workspace-test-start--pump 0.5) (funcall go)) nil)
    (let ((id (agent-workspace-test-dispatch--issue project "the lexer" "build" 1)))
      (agent-workspace-send ada "hello" :submit t)
      (agent-workspace-test-start--state ada 'done)
      (setf (agent-workspace-agent-issue ada) id)
      (run-at-time 0.2 nil (lambda () (agent-workspace-restart ada)))
      (agent-workspace--give-start ada id "the lexer" t)
      (let ((prompt (format "Work on %s: the lexer" id)))
        (should (agent-workspace-test-dispatch--wait (lambda () (> (agent-workspace-test-start--got prompt) 0)) 20))
        (agent-workspace-test-start--pump 0.2)
        (should (= (agent-workspace-test-start--got prompt) 1)))
      (should (= started 2))
      (should (equal (agent-workspace-agent-issue ada) id)))))

(ert-deftest agent-workspace-start/no-session-offered ()
  "agent-shell never asks, as an agent starts, whether to restore the sessions
it saved: nobody may be there to answer."
  (skip-unless (progn (require 'agent-shell) (boundp 'agent-shell-remember-sessions)))
  (let ((agent-shell-remember-sessions t)
        (remember nil))
    (agent-workspace-test-start "start-offer" (list nil)
      (cl-letf (((symbol-function 'agent-shell--offer-saved-sessions)
                 (lambda () (push agent-shell-remember-sessions remember) nil)))
        (agent-workspace-restart ada)
        (agent-workspace-test-start--state ada 'desk)
        (should (equal remember '(nil)))
        (should agent-shell-remember-sessions)))))

(provide 'agent-workspace-start-tests)

;;; agent-workspace-start-tests.el ends here
