;;; agent-workspace-place-tests.el --- Tests for Agent workspace: an agent on another machine  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-place.el: an agent whose role has a runs-on:, its place
;; prepared by an extension's function.  Here the function's command is a
;; script that runs the agent's program in another folder of this machine,
;; the project's folder there: a real session of the stand-in agent, on the
;; stand-in bd's issues (agent-workspace-coordinator-dispatch-helper.el).

;;; Code:

(require 'agent-workspace-test-helper)
(require 'agent-workspace-coordinator-dispatch-helper)

(defvar agent-shell-mcp-servers)
(defvar agent-shell-system-prompt)
(defvar agent-shell-text-file-capabilities)

;; ====== HELPERS ======

(defun agent-workspace-test-place--roles (project)
  "PROJECT's own roles: a builder that runs on heavy, a reviewer that runs here."
  (let ((dir (expand-file-name ".agent-workspace/roles/" project)))
    (make-directory dir t)
    (write-region (concat "---\ndescription: builds\nlabels: build\nhands-to: reviewer\nkind: mock-claude\n"
                          "runs-on: heavy\ntools: Read, Bash(make -C {main}/.agent-shell/worktrees/{name}:*)\ndeny: Edit(/{main}/**)\n"
                          "---\nYou build in {main}/.agent-shell/worktrees/{name}, never in {main}.\n")
                  nil (expand-file-name "builder.md" dir))
    (write-region (concat "---\ndescription: reviews\nlabels: review\nreturns-to: builder\nkind: mock-claude\n"
                          "tools: Read\n---\nYou review things.\n")
                  nil (expand-file-name "reviewer.md" dir))))

(defun agent-workspace-test-place--there (project)
  "The folder that's PROJECT on the other machine: a copy's, made as it's asked."
  (concat (directory-file-name project) "-there"))

(defun agent-workspace-test-place--carrier (project)
  "A script that carries an agent's program to PROJECT's folder there.
It runs its arguments after the first in that folder, its first."
  (let ((file (expand-file-name "carry.sh" (agent-workspace-test-place--there project))))
    (make-directory (file-name-directory file) t)
    (write-region "#!/bin/sh\ncd \"$1\" || exit 1\nshift\nCARRIED=yes exec \"$@\"\n" nil file)
    (set-file-modes file #o755)
    file))

(defun agent-workspace-test-place--place (agent &rest more)
  "AGENT's place, its project's folder there for the one here, and MORE of it."
  (let* ((project (agent-workspace-agent-project agent))
         (there (agent-workspace-test-place--there project))
         (worktree (concat (file-name-as-directory there)
                           (file-relative-name (agent-workspace-agent-worktree agent) project))))
    (make-directory worktree t)
    (append (list :command (list (agent-workspace-test-place--carrier project) worktree)
                  :folders (list (cons project there)))
            more)))

(defmacro agent-workspace-test-place (name &rest body)
  "BODY in a new project NAME (`project'), its builder's agents run elsewhere.
`asked': each time an agent's place was asked for, the latest first, (AGENT
LABEL ANSWER) each; `called-off': the agents no longer needing theirs.  It's
answered at once, unless `answers' is nil."
  (declare (indent 1))
  `(agent-workspace-test-with-four-starters
     (agent-workspace-test-dispatch--with-crew ,name
       (agent-workspace-test-place--roles project)
       (let* ((asked nil)
              (called-off nil)
              (answers t)
              (agent-workspace-agent-runs-on-function
               (lambda (agent label answer)
                 (push (list agent label answer) asked)
                 (when answers (funcall answer (agent-workspace-test-place--place agent)))
                 (lambda () (push agent called-off)))))
         (ignore called-off)
         ,@body))))

(defun agent-workspace-test-place--logged (name method)
  "The params of each METHOD the agent NAME's stand-in got, in order."
  (cl-loop for entry in (agent-workspace-test-dispatch--log-entries)
           when (and (equal (plist-get entry :agent) name) (equal (plist-get entry :method) method))
           collect (plist-get entry :params)))

(defun agent-workspace-test-place--starts (name)
  "The folder each of the agent NAME's sessions ran in, in order."
  (cl-loop for entry in (agent-workspace-test-dispatch--log-entries)
           when (and (equal (plist-get entry :agent) name) (plist-get entry :start))
           collect (directory-file-name (plist-get entry :cwd))))

(defun agent-workspace-test-place--told (params)
  "The system prompt of a session/new's PARAMS."
  (mapconcat (lambda (block) (plist-get block :text)) (plist-get (plist-get params :systemPrompt) :content) ""))

(defun agent-workspace-test-place--options (params)
  "Claude Code's options in a session/new's PARAMS."
  (plist-get (plist-get (plist-get params :_meta) :claudeCode) :options))

(defun agent-workspace-test-place--in (agent state)
  "Wait for AGENT to be in STATE."
  (agent-workspace-test-dispatch--all-in (list agent) state 30))

(defun agent-workspace-test-place--wait (predicate)
  "Wait for PREDICATE to be true; fail if it isn't in time."
  (should (agent-workspace-test-dispatch--wait predicate 30)))

;; ====== ITS SESSION THERE ======

(ert-deftest agent-workspace-place/runs-there ()
  "An agent whose role runs on another machine: its program carried there,
its session's folder, what it's told, its rules and its messages with the
folders there; no MCP server that's a command here, no files offered.
Another agent's session keeps those."
  (agent-workspace-test-place "place-runs"
    (let* ((agent-shell-mcp-servers '(((name . "here") (command . "/bin/cat") (args . []) (env . []))
                                      ((name . "web") (type . "http") (url . "http://localhost:1/mcp") (headers . []))))
           (agent-shell-text-file-capabilities t)
           (agent-shell-system-prompt (format "Notes: %sNOTES." project))
           (there (agent-workspace-test-place--there project))
           (ada (agent-workspace-create :role "builder" :name "ada")))
      (should (eq (agent-workspace-agent-state ada) 'waking))
      (agent-workspace-test-place--in ada 'desk)
      (should (equal (mapcar (lambda (ask) (seq-take ask 2)) asked) (list (list ada "heavy"))))
      (should-not called-off)
      (let* ((worktree (concat there "/.agent-shell/worktrees/ada"))
             (session (car (agent-workspace-test-place--logged "ada" "session/new")))
             (told (agent-workspace-test-place--told session))
             (options (agent-workspace-test-place--options session)))
        (should (equal (mapcar #'file-truename (agent-workspace-test-place--starts "ada"))
                       (list (file-truename worktree))))
        (should (equal (directory-file-name (plist-get session :cwd)) worktree))
        (should (string-search (format "You build in %s" worktree) told))
        (should (string-search (format "never in %s" there) told))
        (should (string-search (format "Notes: %s/NOTES." there) told))
        (should-not (string-search project told))
        (should (member (format "Bash(make -C %s:*)" worktree) (plist-get options :allowedTools)))
        (should (member (format "Edit(/%s/**)" there) (plist-get options :disallowedTools)))
        (should-not (string-search project (format "%S" options)))
        (should (equal (mapcar (lambda (server) (plist-get server :name)) (plist-get session :mcpServers)) '("web")))
        ;; A prompt, and its answer.
        (agent-workspace-send ada (format "See %ssrc/lexer.el" project) :submit t)
        (agent-workspace-test-place--in ada 'done)
        (should (equal (agent-workspace-test-dispatch--prompts "ada") (list (format "See %s/src/lexer.el" there)))))
      (let ((fs (lambda (name)
                  (plist-get (plist-get (car (agent-workspace-test-place--logged name "initialize")) :clientCapabilities) :fs)))
            (ken (agent-workspace-create :role "reviewer" :name "ken")))
        (agent-workspace-test-place--in ken 'desk)
        (should (= (length asked) 1))
        (should-not (eq (plist-get (funcall fs "ada") :readTextFile) t))
        (should-not (eq (plist-get (funcall fs "ada") :writeTextFile) t))
        (should (eq (plist-get (funcall fs "ken") :readTextFile) t))
        (let ((session (car (agent-workspace-test-place--logged "ken" "session/new"))))
          (should (equal (mapcar (lambda (server) (plist-get server :name)) (plist-get session :mcpServers))
                         '("here" "web")))
          (should (equal (directory-file-name (plist-get session :cwd))
                         (directory-file-name (agent-workspace-agent-worktree ken)))))))))

(ert-deftest agent-workspace-place/no-server-of-its-own ()
  "Its only MCP servers commands here: none, not Emacs's own again."
  (agent-workspace-test-place "place-servers"
    (let* ((agent-shell-mcp-servers '(((name . "here") (command . "/bin/cat") (args . []) (env . []))))
           (ada (agent-workspace-create :role "builder" :name "ada")))
      (agent-workspace-test-place--in ada 'desk)
      (should-not (plist-get (car (agent-workspace-test-place--logged "ada" "session/new")) :mcpServers)))))

;; ====== A WORKER'S ISSUE ======

(ert-deftest agent-workspace-place/a-worker-s-issue ()
  "A worker takes the runs-on of its issue's role in the fresh session the
issue starts, and is sent the issue there; the next issue, of a role
without one: here again."
  (agent-workspace-test-place "place-worker"
    (let ((build (agent-workspace-test-dispatch--issue project "close: the lexer" "build" 1))
          (review (agent-workspace-test-dispatch--issue project "close: the parser" "review" 2))
          (bob (agent-workspace-test-dispatch--create "bob")))
      (should-not asked)
      (agent-workspace-loop-set bob t)
      (should (equal (agent-workspace-test-dispatch--closed project build) "closed"))
      (should (equal (agent-workspace-test-dispatch--closed project review) "closed"))
      (agent-workspace-test-dispatch--all-in (list bob) 'nap)
      (should (equal (mapcar (lambda (ask) (seq-take ask 2)) asked) (list (list bob "heavy"))))
      (should (equal (mapcar #'length (agent-workspace-test-dispatch--sessions "bob")) '(0 1 1)))
      (let ((here (directory-file-name (agent-workspace-agent-worktree bob))))
        (should (equal (mapcar (lambda (session) (directory-file-name (plist-get session :cwd)))
                               (agent-workspace-test-place--logged "bob" "session/new"))
                       (list here
                             (concat (agent-workspace-test-place--there project) "/.agent-shell/worktrees/bob")
                             here)))))))

(ert-deftest agent-workspace-place/an-issue-you-give ()
  "An issue you give a worker, no place for it: given back, the worker
stuck; its place prepared later: sent once its session is there."
  (agent-workspace-test-place "place-given"
    (let ((one (agent-workspace-test-dispatch--issue project "the lexer" "build" 1))
          (two (agent-workspace-test-dispatch--issue project "the parser" "build" 1))
          (bob (agent-workspace-test-dispatch--create "bob"))
          (cid (agent-workspace-test-dispatch--create "cid")))
      (setq answers nil)
      ;; No place for this one.
      (agent-workspace-give-issue cid two "the parser" "task")
      (agent-workspace-test-place--wait (lambda () asked))
      (funcall (nth 2 (car asked)) "its machine is off")
      (agent-workspace-test-place--wait (lambda () (not (agent-workspace-agent-issue cid))))
      (should (eq (agent-workspace-agent-state cid) 'stuck))
      (agent-workspace-test-place--wait
       (lambda () (equal (agent-workspace-test-dispatch--holder project two) '("open"))))
      (should-not (agent-workspace-test-dispatch--prompts "cid"))
      ;; One for this one, later.
      (setq asked nil)
      (agent-workspace-give-issue bob one "the lexer" "task")
      (agent-workspace-test-place--wait (lambda () asked))
      (should (eq (agent-workspace-agent-state bob) 'waking))
      (should-not (agent-workspace-test-dispatch--prompts "bob"))
      (funcall (nth 2 (car asked)) (agent-workspace-test-place--place bob))
      (agent-workspace-test-place--wait (lambda () (agent-workspace-test-dispatch--prompts "bob")))
      (should (string-prefix-p (format "Work on %s: the lexer" one) (car (agent-workspace-test-dispatch--prompts "bob"))))
      (should (equal (agent-workspace-agent-issue bob) one)))))

;; ====== WHILE IT'S PREPARED ======

(ert-deftest agent-workspace-place/waking-until-it-s-there ()
  "Its place asked for, not there yet: waking, saying what it waits for,
Emacs waiting for nothing; a first message sent once its session starts."
  (agent-workspace-test-place "place-waking"
    (setq answers nil)
    (let* ((agent-workspace--giving-slow 0.1)
           (ada (agent-workspace-create :role "builder" :name "ada" :prompt "hi")))
      (agent-workspace-test-place--wait (lambda () asked))
      (agent-workspace-test-dispatch--sleep 0.4)
      (should (eq (agent-workspace-agent-state ada) 'waking))
      (should (string-search "waiting for a machine with the label heavy" (agent-workspace-state-text ada)))
      (should-not (agent-workspace-agent-buffer ada))
      (funcall (nth 2 (car asked)) (agent-workspace-test-place--place ada))
      ;; A second answer: nothing more.
      (funcall (nth 2 (car asked)) "no")
      (agent-workspace-test-place--wait (lambda () (agent-workspace-test-dispatch--prompts "ada")))
      (agent-workspace-test-place--in ada 'done)
      (should (equal (agent-workspace-test-dispatch--sessions "ada") '(("hi"))))
      (should (= (length asked) 1))
      (should-not called-off))))

(ert-deftest agent-workspace-place/left-meanwhile ()
  "Killed or put to sleep while its place is prepared: called off, no session
starts once it's there.  Woken again: its place asked for anew."
  (agent-workspace-test-place "place-left"
    (setq answers nil)
    (pcase-dolist (`(,name ,leave ,state) '(("ada" agent-workspace-kill home) ("ken" agent-workspace-sleep asleep)))
      (setq asked nil called-off nil)
      (let ((agent (agent-workspace-create :role "builder" :name name)))
        (agent-workspace-test-place--wait (lambda () asked))
        (funcall leave agent)
        (should (eq (agent-workspace-agent-state agent) state))
        (should (equal called-off (list agent)))
        (funcall (nth 2 (car asked)) (agent-workspace-test-place--place agent))
        (agent-workspace-test-dispatch--sleep 0.5)
        (should (eq (agent-workspace-agent-state agent) state))
        (should-not (agent-workspace-agent-buffer agent))
        (should-not (agent-workspace-test-place--starts name))
        (agent-workspace-wake agent)
        (agent-workspace-test-place--wait (lambda () (= (length asked) 2)))
        ;; The first's answer isn't the second's.
        (funcall (nth 2 (cadr asked)) "too late")
        (agent-workspace-test-dispatch--sleep 0.2)
        (should (eq (agent-workspace-agent-state agent) 'waking))
        (funcall (nth 2 (car asked)) (agent-workspace-test-place--place agent))
        (agent-workspace-test-place--in agent 'desk)
        (should (= (length (agent-workspace-test-place--starts name)) 1))))))

;; ====== ITS SESSION ENDED BY ITSELF ======

(defun agent-workspace-test-place--room (project)
  "What PROJECT's room kept: its entries' texts, in order."
  (with-temp-buffer
    (insert-file-contents (expand-file-name ".agent-shell/agent-workspace/room.jsonl" project))
    (mapcar (lambda (line) (plist-get (json-parse-string line :object-type 'plist) :text))
            (split-string (buffer-string) "\n" t))))

(ert-deftest agent-workspace-place/ended-saying-why ()
  "Its program ended by itself: gone home, saying why as its place does, on
its bar and in the room; started again, that's gone.  A place that can't say,
or fails: gone home all the same.  You kill it: nothing is asked."
  (agent-workspace-test-place "place-ended"
    (setq answers nil)
    (let* ((says (lambda () "the connection to buildbox was lost\nits last work may be there"))
           (calls 0)
           (start (lambda (agent)
                    (agent-workspace-test-place--wait (lambda () asked))
                    (funcall (nth 2 (pop asked))
                             (agent-workspace-test-place--place agent :ended (lambda () (cl-incf calls) (funcall says))))
                    (agent-workspace-test-place--in agent 'desk)))
           (end (lambda (agent)
                  (delete-process (agent-workspace--session-process (agent-workspace-agent-buffer agent)))
                  (agent-workspace-test-place--in agent 'home)))
           (ada (agent-workspace-create :role "builder" :name "ada")))
      (funcall start ada)
      (funcall end ada)
      (should (equal (substring-no-properties (agent-workspace-state-words ada))
                     "gone home: the connection to buildbox was lost"))
      (should (string-search "its last work may be there" (agent-workspace-agent-error ada)))
      (should (member "went home: the connection to buildbox was lost" (agent-workspace-test-place--room project)))
      (dolist (other (list #'ignore (lambda () "")))
        (setq says other)
        (agent-workspace-wake ada)
        (funcall start ada)
        (should-not (agent-workspace-agent-error ada))
        (funcall end ada)
        (should (equal (substring-no-properties (agent-workspace-state-words ada)) "gone home")))
      (setq says (lambda () (error "No such file")))
      (agent-workspace-wake ada)
      (funcall start ada)
      (funcall end ada)
      (should (equal (agent-workspace-agent-error ada) "No such file"))
      (agent-workspace-wake ada)
      (funcall start ada)
      (setq calls 0)
      (agent-workspace-kill ada)
      (should (eq (agent-workspace-agent-state ada) 'home))
      (should (= calls 0))
      (should-not (agent-workspace-agent-error ada)))))

;; ====== NO PLACE ======

(ert-deftest agent-workspace-place/no-place-stuck ()
  "No function, a reason why not, an error or a wrong answer: stuck, saying
why, and no agent starts here."
  (agent-workspace-test-place "place-none"
    (cl-flet ((stuck (name function)
                (let* ((agent-workspace-agent-runs-on-function function)
                       (agent (agent-workspace-create :role "builder" :name name)))
                  (agent-workspace-test-place--in agent 'stuck)
                  (agent-workspace-test-dispatch--sleep 0.2)
                  (should-not (agent-workspace-agent-buffer agent))
                  (should-not (agent-workspace-test-place--starts name))
                  (agent-workspace-agent-error agent))))
      (should (string-search "a machine with the label heavy, and nothing in this Emacs" (stuck "ada" nil)))
      (should (string-search "no machine has the label heavy"
                             (stuck "ken" (lambda (_agent label answer)
                                            (funcall answer (concat "no machine has the label " label))))))
      (should (string-search "Boom" (stuck "liz" (lambda (&rest _) (error "Boom")))))
      (should (string-search "isn't a list of strings"
                             (stuck "sam" (lambda (_agent _label answer) (funcall answer '(:command "ssh box"))))))
      (should (string-search "its place there isn't known"
                             (stuck "sue" (lambda (_agent _label answer) (funcall answer nil)))))
      (should (string-search "aren't pairs of full paths"
                             (stuck "tom" (lambda (_agent _label answer)
                                            (funcall answer '(:command ("env") :folders (("~/a" . "/b")))))))))))

(ert-deftest agent-workspace-place/its-role-s-file-wrong ()
  "Its role left out for an error in its file, which has a runs-on: stuck,
not run here as an agent of no role would be."
  (agent-workspace-test-place "place-wrong-role"
    (let ((ada (agent-workspace-create :role "builder" :name "ada"))
          (file (expand-file-name ".agent-workspace/roles/builder.md" project)))
      (agent-workspace-test-place--in ada 'desk)
      (agent-workspace-sleep ada)
      (write-region "---\ndescription: builds\nmax: many\nruns-on: heavy\n---\nDo.\n" nil file)
      (setq agent-workspace--roles-cache (make-hash-table :test #'equal))
      (agent-workspace-wake ada)
      (agent-workspace-test-place--in ada 'stuck)
      (should (string-search "builder.md:3: max many" (agent-workspace-agent-error ada)))
      (should (= (length (agent-workspace-test-place--starts "ada")) 1)))))

;; ====== ITS FOLDERS THERE ======

(ert-deftest agent-workspace-place/paths-in-text ()
  "A folder here is the one there wherever a text names it, whole; the
longest first; quoted as it was."
  (let* ((home (directory-file-name (expand-file-name "~")))
         (place `(:folders (("/x/demo/" . "/srv/demo/") ("/x/demo/lib" . "/opt/lib")
                            (,(concat home "/my app") . "/srv/my app")))))
    (pcase-dolist (`(,here . ,there)
                   `(("cd /x/demo" . "cd /srv/demo")
                     ("cd /x/demo/src && ls /x/demo/." . "cd /srv/demo/src && ls /srv/demo/.")
                     ("See /x/demo. Then" . "See /srv/demo. Then")
                     ("`/x/demo/lib/a.el', /x/demo/libs" . "`/opt/lib/a.el', /srv/demo/libs")
                     ("/x/demo-2 /x/demo.git /mnt/x/demo /x/demos" . "/x/demo-2 /x/demo.git /mnt/x/demo /x/demos")
                     ("ls ~/my\\ app/src" . "ls /srv/my\\ app/src")
                     ("ls \"~/my app\"" . "ls \"/srv/my app\"")
                     (,(concat "in " home "/my app") . "in /srv/my app")
                     ("nothing" . "nothing")))
      (should (equal (agent-workspace--place-text place here) there)))
    (should (equal (agent-workspace--place-text nil "/x/demo") "/x/demo"))
    (should-not (agent-workspace--place-text place nil))
    (should (equal (agent-workspace--place-path place "/x/demo/lib/") "/opt/lib/"))
    (should (equal (agent-workspace--place-path place "/x/demos/a") "/x/demos/a"))
    ;; The home folder itself.
    (let ((place `(:folders ((,home . "/home/me")))))
      (should (equal (agent-workspace--place-text place "~/a, a~/b, ~x") "/home/me/a, a~/b, ~x")))))

(ert-deftest agent-workspace-place/paths-in-text-for-an-agent ()
  "A text for an agent has the folders of its session's place; here, or with
no session, as it is."
  (with-temp-buffer
    (let ((agent (agent-workspace--make-agent :name "ada" :buffer (current-buffer))))
      (should (equal (agent-workspace-place-text agent "in /x/demo") "in /x/demo"))
      (setq agent-workspace--session-place '(:folders (("/x/demo" . "/srv/demo"))))
      (should (equal (agent-workspace-place-text agent "in /x/demo") "in /srv/demo"))
      (setf (agent-workspace-agent-buffer agent) nil)
      (should (equal (agent-workspace-place-text agent "in /x/demo") "in /x/demo")))))

(ert-deftest agent-workspace-place/paths-in-rules ()
  "A rule's folders, as Claude Code writes a tool's path and a command's."
  (let ((place `(:folders (("/x/demo" . "/srv/demo") (,(expand-file-name "~/app") . "/srv/app")))))
    (pcase-dolist (`(,here . ,there)
                   '(("Read" . "Read")
                     ("Read(//x/demo/**)" . "Read(//srv/demo/**)")
                     ("Edit(~/app/**)" . "Edit(//srv/app/**)")
                     ("Edit(~/other/**)" . "Edit(~/other/**)")
                     ("Read(src/**)" . "Read(src/**)")
                     ("Bash(make -C /x/demo:*)" . "Bash(make -C /srv/demo:*)")
                     ("Bash(ls ~/app)" . "Bash(ls /srv/app)")))
      (should (equal (agent-workspace--place-rule place here) there)))
    (should (equal (agent-workspace--place-rules place '(:tools ("Read(//x/demo/a)") :deny nil))
                   '(:tools ("Read(//srv/demo/a)") :deny nil)))
    (should (equal (agent-workspace--place-rules nil '(:tools ("Read(//x/demo/a)"))) '(:tools ("Read(//x/demo/a)"))))))

(ert-deftest agent-workspace-place/denied-in-a-file-here ()
  "Gemini CLI, what its role is denied in a file here: refused elsewhere,
not run without it."
  (let ((agent-workspace--place '(:command ("env")))
        (file nil))
    (cl-letf (((symbol-function 'write-region) (lambda (&rest _) (setq file t))))
      (should (string-search "run on another machine"
                             (cadr (should-error (agent-workspace--gemini-cli-rules nil '(:deny ("Bash(git push:*)")))))))
      (should-not file))))

;; ====== ITS COMMANDS THERE ======

(ert-deftest agent-workspace-place/its-background-commands ()
  "The count its place gives is its background work's: not known yet, it
isn't free; some, it waits on them; none, it rests, and a crew's
commands are none of it."
  (agent-workspace-test-place "place-background"
    (let* ((count nil)
           (looks 0)
           (agent-workspace--background-every '(0.1))
           (agent-workspace-agent-runs-on-function
            (lambda (agent _label answer)
              (funcall answer (agent-workspace-test-place--place
                               agent :background-commands (lambda (say)
                                                            (cl-incf looks)
                                                            (run-at-time 0.05 nil say count))))))
           (ada (agent-workspace-create :role "builder" :name "ada")))
      (agent-workspace-test-place--in ada 'desk)
      (agent-workspace-send ada "hi" :submit t)
      (agent-workspace-test-place--in ada 'done)
      (agent-workspace-test-place--wait (lambda () (> looks 2)))
      (should (eq (agent-workspace-agent-state ada) 'done))
      (should-not (agent-workspace--at-rest-p ada))
      (setq count 2)
      (agent-workspace-test-place--in ada 'waiting)
      (should (equal (agent-workspace-state-text ada) "waiting on 2 commands"))
      (should-not (agent-workspace--at-rest-p ada))
      (should (= (agent-workspace-background-commands project) 2))
      ;; Not known for a while: the last count.
      (setq count nil looks 0)
      (agent-workspace-test-place--wait (lambda () (> looks 2)))
      (should (eq (agent-workspace-agent-state ada) 'waiting))
      (setq count 0)
      (agent-workspace-test-place--in ada 'done)
      (should-not (agent-workspace--background-p ada))
      (should (= (agent-workspace-background-commands project) 0)))))

;;; agent-workspace-place-tests.el ends here
