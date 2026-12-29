;;; agent-workspace-extra-pane-tests.el --- Tests for Agent workspace: another package's pane  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-extra-pane.el and `agent-workspace-pane-add': a pane
;; another package adds to the stage.  Its bar after the monitors', before
;; the Activity panel's; its pane opened with its key from anywhere in the
;; app, with RET, TAB or a click on its bar, folded with TAB; j/k reaching
;; it; its line and its components, drawn again as they change; its package
;; told as it's shown and as it's no longer, however that happens; its keys
;; under the app's, ? listing them; removed, nothing of it left.

;;; Code:

(require 'agent-workspace-test-helper)

;; ====== HELPERS ======

(defvar agent-workspace-test-extra-pane-gauges-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "x") #'agent-workspace-test-extra-pane-reset)
    (define-key map (kbd "gr") #'agent-workspace-test-extra-pane-read)
    map)
  "The test's pane's own keys: x and gr, which the app has too (gr).")

(define-derived-mode agent-workspace-test-extra-pane-gauges-mode special-mode "Gauges"
  "The test's pane.")

(defun agent-workspace-test-extra-pane-reset ()
  "The test's pane's x."
  (interactive))

(defun agent-workspace-test-extra-pane-read ()
  "The test's pane's gr."
  (interactive))

(defun agent-workspace-test-extra-pane-gauges ()
  "The test's pane's command."
  (interactive)
  (agent-workspace-pane-open 'gauges))

(defvar agent-workspace-test-extra-pane-line '("3 up" . "⚠ atlas: disk 94% full")
  "What the test's pane's line says.")

(defvar agent-workspace-test-extra-pane-text "first\nsecond\nthird"
  "What the test's pane shows.")

(defvar agent-workspace-test-extra-pane-told nil
  "What the test's pane was told: `shown', `hidden', the latest first.")

(defun agent-workspace-test-extra-pane--add ()
  "The test's pane added."
  (agent-workspace-pane-add 'gauges
    :title "Gauges" :icon "G" :mode 'agent-workspace-test-extra-pane-gauges-mode
    :key "H" :command 'agent-workspace-test-extra-pane-gauges :label "the gauges"
    :labels '((agent-workspace-test-extra-pane-reset . "reset it")
              (agent-workspace-test-extra-pane-read . "read them"))
    :line (lambda (_project) agent-workspace-test-extra-pane-line)
    :components (lambda (_project _ctx) (list (list :type "text" :text agent-workspace-test-extra-pane-text)))
    :shown (lambda (_project) (push 'shown agent-workspace-test-extra-pane-told))
    :hidden (lambda (_project) (push 'hidden agent-workspace-test-extra-pane-told))))

(defmacro agent-workspace-test-extra-pane (name &rest body)
  "BODY in a new project NAME (`project'), the test's pane added.
A crew of ada and ken, their sessions plain buffers, its app open in a
frame 160x40 (`app'), the pulse and the monitors off, the minimap too."
  (declare (indent 1))
  `(agent-workspace-test-with-reset
     (let* ((project (file-name-as-directory (expand-file-name (concat "awxp/" ,name) agent-workspace-test-tmp)))
            (agent-workspace--crews (make-hash-table :test #'equal))
            (agent-workspace--apps (make-hash-table :test #'equal))
            (agent-workspace--extra-opened (make-hash-table :test #'eq :weakness 'key))
            (agent-workspace--extra-panes nil)
            (agent-workspace-test-extra-pane-line '("3 up" . "⚠ atlas: disk 94% full"))
            (agent-workspace-test-extra-pane-text "first\nsecond\nthird")
            (agent-workspace-test-extra-pane-told nil)
            (agent-workspace-pulse nil)
            (agent-workspace-monitors-bar nil)
            (agent-workspace-minimap nil))
       (when (file-exists-p project) (delete-directory project t))
       (make-directory project t)
       (let ((default-directory project))
         (call-process "git" nil nil nil "init" "-q" "-b" "main")
         (call-process "git" nil nil nil "-c" "user.name=T" "-c" "user.email=t@t"
                       "commit" "-q" "--allow-empty" "-m" "first")
         (setq project (file-name-as-directory (file-truename project))
               default-directory project)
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
                   ((symbol-function 'agent-workspace--issues-refresh) #'ignore))
           (unwind-protect
               (progn
                 (agent-workspace-test-extra-pane--add)
                 (agent-workspace-create :role "builder" :name "ada")
                 (agent-workspace-create :role "builder" :name "ken")
                 (let ((app (agent-workspace-open t)))
                   (ignore app)
                   ,@body))
             (agent-workspace-pane-remove 'gauges)
             (dolist (project (hash-table-keys agent-workspace--apps))
               (agent-workspace--close-app project))
             (agent-workspace-close-all)
             (set-frame-parameter nil 'agent-workspace nil)))))))

(defun agent-workspace-test-extra-pane--stage ()
  "The stage's windows, top down: their buffers' names."
  (mapcar (lambda (window) (buffer-name (window-buffer window)))
          (seq-remove (lambda (window) (window-parameter window 'window-side))
                      (window-list nil 'nomini (frame-first-window)))))

(defun agent-workspace-test-extra-pane--on (buffer key)
  "KEY typed in BUFFER, its window selected: its command run."
  (select-window (get-buffer-window buffer))
  (with-current-buffer buffer
    (call-interactively (key-binding (kbd key)))))

(defun agent-workspace-test-extra-pane--soon ()
  "What a pane's change has drawn in a moment, drawn now."
  (sleep-for (+ agent-workspace--extra-soon 0.02))
  (agent-workspace-test-due-timers))

;; ====== ON THE STAGE ======

(ert-deftest agent-workspace-extra-pane/its-bar-and-its-pane ()
  "Its bar after the agents'; its key, RET, TAB or a click opens its pane,
its line its header line; TAB there folds it, an agent selected too; j
and k reach it.  The keys that act on an agent say it isn't one."
  (agent-workspace-test-extra-pane "stage"
    (let ((bar " *bar · gauges · stage*")
          (pane "*gauges · stage*"))
      (should (equal (agent-workspace-test-extra-pane--stage) (list "ada · builder" " *bar · ken · stage*" bar)))
      (should (string-match-p "\\`▸ ▌G gauges · 3 up +⚠ atlas: disk 94% full *\\'"
                              (with-current-buffer bar (substring-no-properties (buffer-string)))))
      ;; Its key, from the issues.
      (agent-workspace-test-extra-pane--on (agent-workspace--issues-buffer project) "H")
      (should (equal (agent-workspace-test-extra-pane--stage)
                     (list " *bar · ada · stage*" " *bar · ken · stage*" pane)))
      (should (eq (window-buffer) (get-buffer pane)))
      (should (eq (agent-workspace--stage-open app) 'gauges))
      (should (string-prefix-p "▾ ▌G gauges · 3 up" (with-current-buffer pane
                                                 (substring-no-properties (agent-workspace--extra-header-line)))))
      (should (string-search "second" (with-current-buffer pane (buffer-string))))
      ;; It isn't an agent.
      (should (string-match-p "Gauges isn.t an agent"
                              (cadr (should-error (agent-workspace-test-extra-pane--on pane "i") :type 'user-error))))
      ;; Folded, the cursor on its bar; opened from it.
      (agent-workspace-test-extra-pane--on pane "TAB")
      (should (eq (window-buffer) (get-buffer bar)))
      (should-not (agent-workspace--stage-open app))
      (agent-workspace-test-extra-pane--on bar "RET")
      (should (eq (window-buffer) (get-buffer pane)))
      (agent-workspace-select (agent-workspace-agent "ada" project) t)
      (should-not (get-buffer-window pane))
      (agent-workspace-line-click (list 'mouse-1 (list (get-buffer-window bar) 3 '(0 . 0) 0)))
      (should (eq (window-buffer) (get-buffer pane)))
      ;; j and k: after the last agent, before the first.
      (agent-workspace-test-extra-pane--on pane "TAB")
      (agent-workspace-test-extra-pane--on " *bar · ken · stage*" "j")
      (should (eq (window-buffer) (get-buffer pane)))
      (agent-workspace-test-extra-pane--on pane "TAB")
      (agent-workspace-test-extra-pane--on bar "k")
      (should (equal (buffer-name (window-buffer)) "ken · builder")))))

(ert-deftest agent-workspace-extra-pane/its-icon-in-the-text-s-colour ()
  "Its icon, on its bar and on its header line: a box in the text's colour,
as the pulse's, not the grey of an agent's that left; in a terminal its
letter in bold, not in grey."
  (agent-workspace-test-extra-pane "icon"
    (let ((lines (lambda ()
                   (list (agent-workspace--extra-line-of 'gauges project 100 nil t)
                         (agent-workspace--extra-line-of 'gauges project 100 t)))))
      (dolist (line (funcall lines))
        (let ((face (ensure-list (get-text-property (string-search "G" line) 'face line))))
          (should (memq 'bold face))
          (should-not (memq 'shadow face))))
      (when (image-type-available-p 'svg)
        (cl-letf (((symbol-function 'agent-workspace--graphic-p) #'always)
                  ((symbol-function 'agent-ui-color)
                   (lambda (face) (pcase face ('default "#bbc2cf") ('shadow "#5b6268") (_ "#888888")))))
          (let ((fill (lambda (text at)
                        (let ((svg (plist-get (cdr (get-text-property at 'display text)) :data)))
                          (and (string-match "<rect[^>]* fill=\"\\([^\"]+\\)\"" svg)
                               (match-string 1 svg))))))
            (dolist (line (funcall lines))
              (should (equal (funcall fill line (string-search "G" line)) "#bbc2cf")))
            (should (equal (funcall fill (agent-workspace--pulse-avatar) 0) "#bbc2cf"))
            (should (equal (funcall fill (agent-workspace--gone-avatar "zed") 0) "#5b6268"))))))))

(ert-deftest agent-workspace-extra-pane/before-the-activity-panel ()
  "In view when the bars are more than fit: after the monitors', before
the Activity panel's, the agents past the rows left out."
  (agent-workspace-test-extra-pane "order"
    (cl-letf (((symbol-function 'agent-workspace--monitors-on-p) #'always)
              ((symbol-function 'agent-workspace--activity-pane-on-p) #'always))
      (let ((agents (agent-workspace-agents project)))
        (should (equal (agent-workspace--stack-entries agents 4)
                       (list (car agents) :monitors 'gauges :activity)))))))

(ert-deftest agent-workspace-extra-pane/drawn-again-as-it-changes ()
  "Changed: its bar, its header line and its pane drawn again in a moment,
once for several changes, the cursor on its line."
  (agent-workspace-test-extra-pane "drawn"
    (let ((bar " *bar · gauges · drawn*")
          (pane "*gauges · drawn*"))
      (setq agent-workspace-test-extra-pane-line '("2 up"))
      (agent-workspace-pane-changed project 'gauges)
      (should (string-search "3 up" (with-current-buffer bar (buffer-string))))
      (agent-workspace-test-extra-pane--soon)
      (should (string-match-p "gauges · 2 up *\\'" (with-current-buffer bar (substring-no-properties (buffer-string)))))
      (agent-workspace-test-extra-pane--on bar "RET")
      (with-current-buffer pane
        (goto-char (point-min))
        (search-forward "sec")
        (set-window-point (get-buffer-window pane) (point)))
      (setq agent-workspace-test-extra-pane-text "a longer first line\nsecond\nthird")
      (let ((draws 0))
        (cl-letf* ((draw (symbol-function 'agent-workspace--extra-draw))
                   ((symbol-function 'agent-workspace--extra-draw)
                    (lambda (buffer) (cl-incf draws) (funcall draw buffer))))
          (dotimes (_ 3) (agent-workspace-pane-changed project 'gauges))
          (agent-workspace-test-extra-pane--soon)
          (should (= draws 1))))
      (with-current-buffer pane
        (should (string-search "a longer first line" (buffer-string)))
        (goto-char (window-point (get-buffer-window pane)))
        (should (looking-at-p "ond"))))))

;; ====== ITS PACKAGE TOLD ======

(ert-deftest agent-workspace-extra-pane/told-shown-and-hidden ()
  "Its package is told once as its pane is shown, once as it isn't any
more: folded, another pane opened, its buffer killed, its window given to
something else, its app closed."
  (agent-workspace-test-extra-pane "told"
    (let ((bar " *bar · gauges · told*")
          (pane "*gauges · told*"))
      (cl-flet ((told () (prog1 (reverse agent-workspace-test-extra-pane-told)
                           (setq agent-workspace-test-extra-pane-told nil))))
        (should-not (told))
        (should-not (agent-workspace-pane-shown-p project 'gauges))
        (agent-workspace-test-extra-pane--on bar "RET")
        (should (equal (told) '(shown)))
        (should (agent-workspace-pane-shown-p project 'gauges))
        (agent-workspace-layout app)
        (should-not (told))
        (agent-workspace-test-extra-pane--on pane "TAB")
        (should (equal (told) '(hidden)))
        (should-not (agent-workspace-pane-shown-p project 'gauges))
        (agent-workspace-test-extra-pane--on bar "RET")
        (agent-workspace-select (agent-workspace-agent "ada" project))
        (should (equal (told) '(shown hidden)))
        ;; Killed: folded.
        (agent-workspace-test-extra-pane--on bar "RET")
        (kill-buffer pane)
        (agent-workspace-test-due-timers)
        (should (equal (told) '(shown hidden)))
        (should-not (agent-workspace--stage-open app))
        ;; Its window gone without the stage knowing: Emacs says so.
        (agent-workspace-test-extra-pane--on bar "RET")
        (should (memq #'agent-workspace--extra-sync window-buffer-change-functions))
        (set-window-buffer (get-buffer-window pane) (get-buffer-create "*scratch*"))
        (run-hook-with-args 'window-buffer-change-functions (selected-frame))
        (should (equal (told) '(shown hidden)))
        (should-not (memq #'agent-workspace--extra-sync window-buffer-change-functions))
        ;; Its app closed.
        (agent-workspace-layout app)
        (should (equal (told) '(shown)))
        (agent-workspace--close-app project)
        (should (equal (told) '(hidden)))))))

;; ====== ITS KEYS ======

(ert-deftest agent-workspace-extra-pane/its-keys ()
  "Its key is bound anywhere in the app and in a session's prefix map; its
pane has the app's keys under its own; ? names them all.  Removed, its key
and its bar are gone."
  (agent-workspace-test-extra-pane "keys"
    (dolist (map (list agent-workspace-issues-mode-map agent-workspace-bar-mode-map agent-workspace-pulse-mode-map
                       agent-workspace-minimap-mode-map agent-workspace-room-mode-map agent-workspace-inbox-mode-map
                       agent-workspace-session-map))
      (should (eq (lookup-key map "H") #'agent-workspace-test-extra-pane-gauges)))
    (let ((map agent-workspace-test-extra-pane-gauges-mode-map))
      (should (memq 'agent-workspace-test-extra-pane-gauges-mode-map agent-workspace-keymaps))
      (should (eq (lookup-key map "x") #'agent-workspace-test-extra-pane-reset))
      (should (eq (lookup-key map "gr") #'agent-workspace-test-extra-pane-read))
      (should (eq (lookup-key map "q") #'agent-workspace-leave))
      (should (eq (lookup-key map (kbd "TAB")) #'agent-workspace-toggle))
      (let ((groups (agent-workspace--help-groups map)))
        (should (member '((("x" . agent-workspace-test-extra-pane-reset)) "reset it") (cdr (assoc "Here" groups))))
        (should (member '((("H" . agent-workspace-test-extra-pane-gauges)) "the gauges")
                        (cdr (assoc "The app" groups))))))
    (agent-workspace-pane-remove 'gauges)
    (should-not (lookup-key agent-workspace-issues-mode-map "H"))
    (should-not (memq 'agent-workspace-test-extra-pane-gauges-mode-map agent-workspace-keymaps))
    (should (equal (agent-workspace-test-extra-pane--stage) (list "ada · builder" " *bar · ken · keys*")))))

(ert-deftest agent-workspace-extra-pane/says-its-keys-are-bound ()
  "Added with the app loaded, `agent-workspace-keys-bound-hook' is run once,
its key and its map's keys bound by then: Vim's states are given them there."
  (agent-workspace-test-with-reset
    (let* ((agent-workspace--extra-panes nil)
           (map agent-workspace-test-extra-pane-gauges-mode-map)
           (bound nil)
           (agent-workspace-keys-bound-hook
            (list (lambda ()
                    (push (list (lookup-key agent-workspace-issues-mode-map "H")
                                (lookup-key map "q")
                                (and (memq 'agent-workspace-test-extra-pane-gauges-mode-map agent-workspace-keymaps) t))
                          bound)))))
      (unwind-protect
          (progn
            (agent-workspace-test-extra-pane--add)
            (should (equal bound '((agent-workspace-test-extra-pane-gauges agent-workspace-leave t)))))
        (agent-workspace-pane-remove 'gauges)))))

(ert-deftest agent-workspace-extra-pane/keymaps-made-again ()
  "The app's keys loaded again, over an older list of its maps (an upgrade):
every view's map is in it, and the pane's, once each."
  (agent-workspace-test-with-reset
    (let ((agent-workspace--extra-panes nil)
          (views (mapcar #'car agent-workspace--view-keys)))
      (unwind-protect
          (progn
            (agent-workspace-test-extra-pane--add)
            (setq agent-workspace-keymaps (cdr agent-workspace-keymaps))
            (load "agent-workspace-app-keys" nil t)
            (should (equal agent-workspace-keymaps
                           (append views '(agent-workspace-test-extra-pane-gauges-mode-map)))))
        (agent-workspace-pane-remove 'gauges))
      (should (equal agent-workspace-keymaps views)))))

(ert-deftest agent-workspace-extra-pane/no-agent-yet ()
  "With no agent on the stage it has no bar, and its key says why."
  (agent-workspace-test-extra-pane "none"
    (cl-letf (((symbol-function 'agent-workspace-agents) #'ignore))
      (should-not (agent-workspace--extra-on project))
      (should (string-match-p "No agent on the stage yet"
                              (cadr (should-error (agent-workspace--extra-open app 'gauges) :type 'user-error)))))))

;;; agent-workspace-extra-pane-tests.el ends here
