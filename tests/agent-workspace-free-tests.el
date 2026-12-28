;;; agent-workspace-free-tests.el --- Tests for Agent workspace: whether an agent is free  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-free.el: whether an agent is at rest, what its session
;; would lose, and whether that had a turn.  What takes it into account has
;; its own tests (loops, give, background, monitors, scaling, pause).

;;; Code:

(require 'agent-workspace-test-helper)
(require 'agent-workspace-dispatch-helper)

(ert-deftest agent-workspace-free/what-s-typed-asked-of-a-shell-only ()
  "An agent whose session buffer isn't agent-shell's (the tests' stand-in
buffers): nothing asked of agent-shell for its prompt's text, which would
offer to make a shell, and wait for the answer (the GUI's end-to-end tests
hung on it)."
  (let* ((buffer (generate-new-buffer "ada · builder"))
         (ada (agent-workspace--make-agent :name "ada" :role "builder" :state 'nap :buffer buffer))
         (asked nil))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--input) (lambda () (setq asked t) "typed")))
          (should-not (agent-workspace--typed-p ada))
          (should-not asked))
      (kill-buffer buffer))))

(ert-deftest agent-workspace-free/loaded-over-an-older-version ()
  "Loaded into an Emacs whose crew is at work, an older version having had its table
of the sessions that had a turn: the same table, ada's session still used."
  (let* ((buffer (generate-new-buffer "ada · builder"))
         (ada (agent-workspace--make-agent :name "ada" :role "builder" :state 'done :buffer buffer))
         (turned (make-hash-table :test #'eq :weakness 'key)))
    (unwind-protect
        (progn
          (puthash ada (list buffer "demo-1") turned)
          (let ((agent-workspace--turned (agent-workspace-test-dispatch--load-over
                                          "agent-workspace-free" 'agent-workspace--turned
                                          'agent-workspace--loop-turned turned)))
            (should (eq agent-workspace--turned turned))
            (should (agent-workspace--used-p ada))
            (should-not (agent-workspace--needs-fresh-p ada "demo-1"))
            (should (agent-workspace--needs-fresh-p ada "demo-2"))))
      (kill-buffer buffer))))

(provide 'agent-workspace-free-tests)

;;; agent-workspace-free-tests.el ends here
