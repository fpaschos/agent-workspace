;;; agent-workspace-flow-pane-scaling-helper.el --- A crew's flow's pane, for the tests of its parts  -*- lexical-binding: t; -*-

;;; Commentary:

;; What the tests of scaling's and the coordinator's parts of the flow's
;; pane share: a throwaway project whose app is open, its crew of plain
;; buffers, bd not run, the pane's parts and its text.

;;; Code:

(require 'agent-workspace-test-helper)

(defun agent-workspace-test-flow-scaling--project (name)
  "A git repository NAME in the temp folder, with a commit: its folder."
  (let ((dir (file-name-as-directory (expand-file-name (concat "awsp/" name) agent-workspace-test-tmp))))
    (when (file-exists-p dir) (delete-directory dir t))
    (make-directory dir t)
    (let ((default-directory dir))
      (call-process "git" nil nil nil "init" "-q" "-b" "main")
      (write-region "hello\n" nil "README")
      (call-process "git" nil nil nil "add" "README")
      (call-process "git" nil nil nil "-c" "user.name=T" "-c" "user.email=t@t" "commit" "-q" "-m" "first"))
    (file-name-as-directory (file-truename dir))))

(defmacro agent-workspace-test-flow-scaling (name &rest body)
  "BODY in a new project NAME (`project'), its app open (`app'), scaling on.
Its crew lea, a lead (a favourite: a blank before every name on the bars)
and ken, a builder, their sessions plain buffers (no
agent runs), at the desk.  Its looks only when called, their figures
`rows', the roles' (nil: none), and `workers', the pool's; its flows `flows'
\(nil: none); bd not run, the minimap and the monitors' bar off."
  (declare (indent 1))
  `(agent-workspace-test-with-reset
     (let* ((project (agent-workspace-test-flow-scaling--project ,name))
            (default-directory project)
            (agent-workspace--crews (make-hash-table :test #'equal))
            (agent-workspace--apps (make-hash-table :test #'equal))
            (agent-workspace--pauses (make-hash-table :test #'equal))
            (agent-workspace--logs (make-hash-table :test #'equal))
            (agent-workspace--crew-settings (make-hash-table :test #'equal))
            (agent-workspace--crew-project-settings (make-hash-table :test #'equal))
            (agent-workspace--scaling-runs (make-hash-table :test #'equal))
            (agent-workspace--flow-pane-opened (make-hash-table :test #'eq :weakness 'key))
            (agent-workspace--flow-pane-folded (make-hash-table :test #'equal))
            (agent-workspace--scaling-moment 3600)
            (agent-workspace--scaling-every 3600)
            (agent-workspace-pulse t)
            (agent-workspace-monitors-bar nil)
            (agent-workspace-minimap nil)
            (agent-workspace-loop nil)
            (rows nil)
            (workers (agent-workspace-test-flow-scaling--workers))
            (pool (symbol-function 'agent-workspace--pool))
            (flows nil)
            (app nil))
       (ignore rows workers flows app)
       (agent-workspace-test-frame-size 180 45)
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
                 ((symbol-function 'agent-workspace--issues-refresh) #'ignore)
                 ;; One being removed stays so: bd doesn't answer.
                 ((symbol-function 'agent-workspace--bd-ask) #'ignore)
                 ((symbol-function 'agent-workspace-flows) (lambda (&optional _) flows))
                 ((symbol-function 'agent-workspace--pulse-read) #'ignore)
                 ((symbol-function 'agent-workspace--scaling-rows) (lambda (&rest _) rows))
                 ((symbol-function 'agent-workspace--scaling-workers) (lambda (&rest _) workers))
                 ;; Its workers at work are the figures'.
                 ((symbol-function 'agent-workspace--pool)
                  (lambda (&rest args)
                    (let ((busy (mapcar (lambda (row) (cons (plist-get row :role) (plist-get row :running))) rows)))
                      (append (and rows (list :counts busy :working busy)) (apply pool args)))))
                 ((symbol-function 'agent-workspace--queue-unknown) #'ignore))
         (unwind-protect
             (progn
               (agent-workspace-create :role "lead" :name "lea")
               (agent-workspace-create :role "builder" :name "ken")
               (setq app (agent-workspace-open t))
               (agent-workspace-crew-setting-set project 'scaling 'enabled t)
               ,@body)
           (dolist (project (hash-table-keys agent-workspace--apps))
             (agent-workspace--close-app project))
           (agent-workspace-close-all)
           (set-frame-parameter nil 'agent-workspace nil))))))

(defun agent-workspace-test-flow-scaling--row (role &rest keys)
  "ROLE's figures: a worker busy with it, nothing ready, with KEYS instead."
  (append keys (list :role role :labels (list role) :running 1 :ready 0 :left 1 :pace 1800)))

(defun agent-workspace-test-flow-scaling--workers (&rest keys)
  "The pool's figures: a worker, busy, with KEYS instead."
  (append keys (list :count 1 :free 0 :starting 0 :startable nil :idle (length (plist-get keys :going)) :pinned 0)))

(defun agent-workspace-test-flow-scaling--stage ()
  "The stage's windows, top down: their buffers' names."
  (mapcar (lambda (window) (buffer-name (window-buffer window)))
          (seq-remove (lambda (window) (window-parameter window 'window-side))
                      (window-list nil 'nomini (frame-first-window)))))

(defun agent-workspace-test-flow-scaling--on (buffer key)
  "KEY typed in BUFFER, its window selected: its command run."
  (select-window (get-buffer-window buffer))
  (with-current-buffer buffer
    (call-interactively (key-binding (kbd key)))))

(defun agent-workspace-test-flow-scaling--text (buffer)
  "BUFFER's text, its blanks and a table's borders each as one space.
A cell wrapped onto several lines isn't joined."
  (with-current-buffer buffer
    (replace-regexp-in-string "[ │]+" " " (buffer-substring-no-properties (point-min) (point-max)))))

(defun agent-workspace-test-flow-scaling--now (project)
  "What PROJECT's scaling waits for, by its pane: (ROLE AGENT WHY UNTIL) each."
  (mapcar (lambda (wait) (mapcar (lambda (key) (plist-get wait key)) '(:role :agent :why :until)))
          (agent-workspace--flow-scaling-waits project (float-time))))

(defun agent-workspace-test-flow-scaling--log (project entries)
  "ENTRIES, plists, the oldest first, as PROJECT's log's file, not read yet."
  (let ((file (agent-workspace--log-file project)))
    (make-directory (file-name-directory file) t)
    (write-region (mapconcat (lambda (entry) (concat (agent-workspace--log-line entry) "\n")) entries "")
                  nil file nil 'silent)
    (remhash (agent-workspace--root project) agent-workspace--logs)))

(defun agent-workspace-test-flow-scaling--parts (buffer)
  "The keys of the parts BUFFER, a flow's pane, shows, top down."
  (with-current-buffer buffer
    (let ((keys nil) (pos (point-min)))
      (while (< pos (point-max))
        (when-let* ((key (get-text-property pos 'agent-workspace-flow-part)))
          (push key keys))
        (setq pos (next-single-property-change pos 'agent-workspace-flow-part nil (point-max))))
      (nreverse keys))))

(defun agent-workspace-test-flow-scaling--header (pane)
  "PANE's header line, a flow's."
  (with-selected-window (get-buffer-window pane)
    (agent-workspace--flow-pane-header-line)))

(defun agent-workspace-test-flow-scaling--fold (pane &optional part)
  "What scaling did folded in PANE, a flow's, or listed: RET on its line.
PART, another part's line."
  (select-window (get-buffer-window pane))
  (goto-char (text-property-any (point-min) (point-max) 'agent-workspace-flow-part (or part 'scaling-did)))
  (call-interactively (key-binding (kbd "RET"))))

(provide 'agent-workspace-flow-pane-scaling-helper)

;;; agent-workspace-flow-pane-scaling-helper.el ends here
