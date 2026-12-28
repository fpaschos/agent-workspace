;;; agent-workspace-free-tests.el --- Tests for Agent workspace: whether an agent is free  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-free.el: whether an agent is at rest, what its session
;; would lose, and whether that had a turn.  What takes it into account has
;; its own tests (dispatch, give, background, monitors, scaling, pause).

;;; Code:

(require 'agent-workspace-test-helper)
(require 'agent-workspace-coordinator-dispatch-helper)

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

(provide 'agent-workspace-free-tests)

;;; agent-workspace-free-tests.el ends here
