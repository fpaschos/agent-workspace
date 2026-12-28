;;; agent-workspace-minimap-helper.el --- What the minimap's tests share  -*- lexical-binding: t; -*-

;;; Commentary:

;; For the tests of the crew's minimap and of the coordinator's lane in it: a
;; project whose agents' sessions are plain buffers (no agent runs; bd not
;; run), its agents' tool calls, its minimap's lines as they're drawn.  No
;; tests of its own.

;;; Code:

(require 'agent-workspace-test-helper)

(setenv "GIT_CONFIG_GLOBAL" "/dev/null")
(setenv "GIT_CONFIG_NOSYSTEM" "1")

(defun agent-workspace-test-minimap--git (&rest args)
  (with-temp-buffer
    (unless (eql 0 (apply #'call-process "git" nil t nil args))
      (error "git %S: %s" args (buffer-string)))
    (string-trim (buffer-string))))

(defun agent-workspace-test-minimap--project (name)
  "A git repository NAME in the temp folder, with a commit (README,
src/a.el): its folder."
  (let ((dir (file-name-as-directory (expand-file-name (concat "awm/" name) agent-workspace-test-tmp))))
    (when (file-exists-p dir) (delete-directory dir t))
    (make-directory (expand-file-name "src" dir) t)
    (let ((default-directory dir))
      (agent-workspace-test-minimap--git "init" "-q" "-b" "main")
      (write-region "hello\n" nil "README")
      (write-region "(a)\n(b)\n(c)\n(d)\n" nil "src/a.el")
      (agent-workspace-test-minimap--git "add" ".")
      (agent-workspace-test-minimap--git "-c" "user.name=Test" "-c" "user.email=test@example.com" "commit" "-q" "-m" "first"))
    (file-name-as-directory (file-truename dir))))

(defmacro agent-workspace-test-minimap (name &rest body)
  "BODY in a new project NAME (`project'), a frame 220x40, no app or crew
before or after; agents' sessions plain buffers, at the desk; bd not run;
the minimap shown (as by default)."
  (declare (indent 1))
  `(agent-workspace-test-with-reset
     (let* ((project (agent-workspace-test-minimap--project ,name))
            (default-directory project)
            (agent-workspace--crews (make-hash-table :test #'equal))
            (agent-workspace--apps (make-hash-table :test #'equal))
            (agent-workspace--activity (make-hash-table :test #'eq :weakness 'key))
            (agent-workspace--minimap-shown (make-hash-table :test #'equal))
            (agent-workspace--minimap-measured (make-hash-table :test #'eq :weakness 'key))
            (agent-workspace-minimap t))
       (agent-workspace-test-frame-size 220 40)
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
         (unwind-protect (progn ,@body)
           (when (agent-workspace--app project) (agent-workspace--close-app project))
           (agent-workspace-close-all))))))

(defun agent-workspace-test-minimap--windows ()
  "The frame's windows: (BUFFER-NAME WIDTH HEIGHT), from its first."
  (mapcar (lambda (window) (list (buffer-name (window-buffer window))
                                 (window-total-width window) (window-total-height window)))
          (window-list nil 'nomini (frame-first-window))))

(defun agent-workspace-test-minimap--text (project)
  "PROJECT's minimap as drawn, without properties."
  (with-current-buffer (agent-workspace--minimap-buffer project)
    (buffer-substring-no-properties (point-min) (point-max))))

(defun agent-workspace-test-minimap--tool (agent kind &optional file line)
  "AGENT's tool call of KIND (ACP's), at FILE (in its worktree) and LINE."
  (agent-workspace--activity-event
   agent `((:event . tool-call-update)
           (:data . ((:tool-call . ((:kind . ,kind)
                                    (:locations . ,(and file (vector `((path . ,(expand-file-name
                                                                                 file (agent-workspace-agent-worktree agent)))
                                                                       (line . ,line))))))))))))

(defun agent-workspace-test-minimap--turn (agent &optional since)
  "AGENT at work, its turn started SINCE (a `float-time', default now), as a
prompt sent starts it: its tool calls' files from then on shown."
  (agent-workspace--set-state agent 'working)
  (setf (agent-workspace-agent-since agent) (or since (float-time))))

(defun agent-workspace-test-minimap--event (agent event &optional data)
  "AGENT's session emits EVENT (agent-shell's) with DATA: its state follows
\(core.el's handler: a prompt sent starts its turn)."
  (agent-workspace--event agent `((:event . ,event) (:data . ,data))))

(defmacro agent-workspace-test-minimap--wide (&rest body)
  "BODY with ✎ drawn a column wider than it is (a font without it: another
font's, wider), its cells' glyphs measured afresh."
  (declare (indent 0))
  `(let ((agent-workspace--minimap-measured (make-hash-table :test #'eq :weakness 'key)))
     (cl-letf* ((width (symbol-function 'string-pixel-width))
                ((symbol-function 'string-pixel-width)
                 (lambda (text &rest args)
                   (+ (apply width text args) (* (frame-char-width) (cl-count ?✎ text))))))
       ,@body)))

(defun agent-workspace-test-minimap--bar (lane)
  "LANE's │: how far in it's drawn (the space before it aligned), and that
space's display."
  (let ((at (string-search "│" lane)))
    (list (string-pixel-width (substring lane 0 at)) (get-text-property (1- at) 'display lane))))

(defun agent-workspace-test-minimap--goto (project text)
  "Point (and the minimap's window's) at the line with TEXT in PROJECT's
minimap; its buffer current."
  (set-buffer (agent-workspace--minimap-buffer project))
  (goto-char (point-min))
  (should (search-forward text nil t))
  (beginning-of-line)
  (when-let* ((window (get-buffer-window (current-buffer))))
    (set-window-point window (point))))

(defconst agent-workspace-test-minimap--twelve
  '(("ada" "builder") ("sam" "investigator") ("kim" "reviewer") ("bo" "builder")
    ("cy" "builder") ("di" "builder") ("ed" "investigator") ("fay" "reviewer")
    ("gus" "tester") ("hal" "tester") ("ivy" "designer") ("jo" "planner"))
  "Twelve agents (NAME ROLE), no role past its most.")

(defun agent-workspace-test-minimap--crew (n &optional from)
  "The first N of `agent-workspace-test-minimap--twelve' made, but the
FROM first (made already): the agents made."
  (mapcar (lambda (spec) (agent-workspace-create :role (cadr spec) :name (car spec)))
          (nthcdr (or from 0) (seq-take agent-workspace-test-minimap--twelve n))))

(defun agent-workspace-test-minimap--rows (project)
  "The rows of PROJECT's minimap's window."
  (window-total-height (get-buffer-window (agent-workspace--minimap-buffer project))))

(defun agent-workspace-test-minimap--shown (project)
  "PROJECT's minimap's lines as drawn: a lane its agent's name, the
coordinator's its own word, the cursor's in capitals; any other line not
blank, trimmed (an axis or a legend under the lanes)."
  (with-current-buffer (agent-workspace--minimap-buffer project)
    (let ((at (window-point (get-buffer-window (current-buffer))))
          (lines nil))
      (save-excursion
        (goto-char (point-min))
        (while (not (eobp))
          (let* ((agent (get-text-property (point) 'agent-workspace-minimap-agent))
                 (name (cond (agent (agent-workspace-agent-name agent))
                             ((get-text-property (point) 'agent-workspace-minimap-coordinator) "coordinator")))
                 (text (string-trim (buffer-substring-no-properties (point) (line-end-position)))))
            (cond (name (push (if (= (line-number-at-pos at) (line-number-at-pos)) (upcase name) name) lines))
                  ((not (string-empty-p text)) (push text lines))))
          (forward-line 1)))
      (nreverse lines))))

(provide 'agent-workspace-minimap-helper)

;;; agent-workspace-minimap-helper.el ends here
