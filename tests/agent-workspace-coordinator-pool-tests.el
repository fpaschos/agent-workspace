;;; agent-workspace-coordinator-pool-tests.el --- Tests for Agent workspace: how many workers at once  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-coordinator-pool.el: each limit, alone, reached and not, for
;; a worker given an issue, one added and one started again; which holds where
;; two are reached; the places of a pool, scaling on and off; the last one's for
;; a role with no worker busy.  Then who asks it: the coordinator as it gives a
;; ready issue, a worker as it takes one, scaling as it adds one.  Records and
;; options in memory: no session, no bd.

;;; Code:

(require 'agent-workspace-test-helper)

;; ====== HELPERS ======

(defconst agent-workspace-test-pool--roles
  '(("lead" :name "lead" :labels ("crew") :leads t)
    ("builder" :name "builder" :labels ("build"))
    ("reviewer" :name "reviewer" :labels ("review"))
    ("tester" :name "tester" :labels ("test"))
    ("scribe" :name "scribe"))
  "The roles of the tests' project.")

(defmacro agent-workspace-test-pool (crew options &rest body)
  "BODY in the project \"/p/\" of CREW, (NAME ROLE . SLOTS) each, at the desk.
With :worker t in SLOTS, a worker, its loop on; with ROLE, busy with an issue
of it.  OPTIONS, scaling's in place of the defaults, a plist; nil: it's off.
`maxes', ((ROLE . MAX)...): the role files'."
  (declare (indent 2))
  `(let* ((project "/p/")
          (maxes nil)
          (options ,options)
          (agent-workspace--crews (make-hash-table :test #'equal))
          (agent-workspace--worker-taking (make-hash-table :test #'eq :weakness 'key)))
     (ignore maxes)
     (cl-letf (((symbol-function 'agent-workspace-flows) #'ignore)
               ((symbol-function 'agent-workspace--root) #'identity)
               ((symbol-function 'agent-workspace-live-p) #'always)
               ((symbol-function 'agent-workspace--idle-p) #'always)
               ((symbol-function 'agent-workspace-roles)
                (lambda (&optional _)
                  (mapcar (pcase-lambda (`(,role . ,spec))
                            (cons role (append (and (assoc role maxes) (list :max (cdr (assoc role maxes)))) spec)))
                          agent-workspace-test-pool--roles)))
               ((symbol-function 'agent-workspace--scaling-on-p) (lambda (&rest _) (and options t)))
               ((symbol-function 'agent-workspace--scaling-read)
                (lambda (&rest _) (list (append options '(:max-per-role 3 :max-agents 8 :add-after-minutes 10
                                           :down-to-one-after-minutes 15 :down-to-zero-after-minutes 60))))))
       (puthash project
                (mapcar (pcase-lambda (`(,name ,role . ,slots))
                          (let ((worker (plist-get slots :worker)))
                            (cl-remf slots :worker)
                            (let ((agent (apply #'agent-workspace--make-agent :name name :role role :project project
                                                (append slots (and worker role (list :issue (concat "p-" name)))
                                                        (list :state (if (and worker role) 'working 'desk) :loop worker)))))
                              (agent-workspace--worker-set agent worker)
                              agent)))
                        ,crew)
                agent-workspace--crews)
       ,@body)))

(defun agent-workspace-test-pool--busy (&rest roles)
  "A worker busy with an issue of each of ROLES, a crew's entries."
  (cl-loop for role in roles for n from 1 collect (list (format "w%d" n) role :worker t)))

(defun agent-workspace-test-pool--full (role &optional how)
  "Why the project's ROLE can't have one more worker, HOW as the pool has it."
  (agent-workspace--pool-full (agent-workspace--pool "/p/") role how))

(defun agent-workspace-test-pool--match (&rest roles)
  "A ready issue of each of ROLES given out: (PAIRS WAITING).
PAIRS: (ID AGENT) each; WAITING: (ID REASON WHY) each."
  (let ((match (agent-workspace-coordinator-match
                "/p/" (cl-loop for role in roles for n from 1
                               collect (list :id (format "i%d" n) :type "task" :status 'open :ready t
                                             :labels (plist-get (cdr (assoc role agent-workspace-test-pool--roles)) :labels))))))
    (list (mapcar (pcase-lambda (`(,issue . ,agent)) (list (plist-get issue :id) (agent-workspace-agent-name agent)))
                  (plist-get match :pairs))
          (mapcar (lambda (wait)
                    (list (plist-get (plist-get wait :issue) :id) (plist-get wait :reason) (plist-get wait :why)))
                  (plist-get match :waiting)))))

;; ====== EACH LIMIT ======

(ert-deftest agent-workspace-coordinator-pool/each-limit ()
  "Reached or passed, each is said with its number, giving an issue and adding
one; one below it, none.  Another role isn't held by a role's."
  (pcase-dolist
      (`(,limit ,options ,maxes-now ,why)
       '((max (:max-agents 9) (("builder" . 2)) "2 builders run already, as many as the role allows")
         (max nil (("builder" . 2)) "2 builders run already, as many as the role allows")
         (roles (:max-agents 9 :roles (("builder" :max 2))) nil "2 builders run already, and its max in roles is 2")
         (max-per-role (:max-agents 9 :max-per-role 2) nil "2 builders run already, and max_per_role is 2")))
    (dolist (how '(nil add wake))
      (agent-workspace-test-pool (append (agent-workspace-test-pool--busy "builder" "builder" "reviewer")
                                         '(("f1" nil :worker t) ("f2" nil :worker t)))
          options
        (setq maxes maxes-now)
        (should (equal (agent-workspace-test-pool--full "builder" how) (cons limit why)))
        (should-not (agent-workspace-test-pool--full "reviewer" how)))
      (agent-workspace-test-pool (append (agent-workspace-test-pool--busy "builder" "reviewer")
                                         '(("f1" nil :worker t) ("f2" nil :worker t)))
          options
        (setq maxes maxes-now)
        (should-not (agent-workspace-test-pool--full "builder" how)))))
  ;; Yours, above it: no more.
  (agent-workspace-test-pool (agent-workspace-test-pool--busy "builder" "builder" "builder") '(:max-agents 9 :max-per-role 2)
    (should (equal (agent-workspace-test-pool--full "builder" 'add)
                   '(max-per-role . "3 builders run already, and max_per_role is 2")))))

(ert-deftest agent-workspace-coordinator-pool/the-lowest-holds ()
  "A role file's max and scaling's: the lower, whichever it is; a role's own in
the options over max_per_role, higher or lower.  Scaling off: the file's alone."
  (pcase-dolist (`(,file ,own ,per-role ,most)
                 '((1 nil 3 (max . 1)) (5 nil 3 (max-per-role . 3)) (5 2 3 (roles . 2)) (1 2 3 (max . 1))
                   (nil 4 3 (roles . 4)) (nil nil 3 (max-per-role . 3))))
    (agent-workspace-test-pool nil (list :max-per-role per-role :roles (and own `(("builder" :max ,own))))
      (setq maxes (and file `(("builder" . ,file))))
      (should (equal (agent-workspace--pool-most (agent-workspace--pool project) "builder") most))))
  (agent-workspace-test-pool nil nil
    (setq maxes '(("builder" . 5)))
    (should (equal (agent-workspace--pool-most (agent-workspace--pool project) "builder") '(max . 5)))
    (should-not (agent-workspace--pool-most (agent-workspace--pool project) "reviewer"))))

(ert-deftest agent-workspace-coordinator-pool/max-agents-everyone-counted ()
  "max_agents: the lead, a scribe and a worker asleep count for one more agent;
for one started again, those that run; giving a free one an issue, nobody."
  (let ((crew '(("lea" "lead") ("sue" "scribe") ("w1" "builder" :worker t) ("w2" nil :worker t)
                ("w3" nil :worker t :state asleep) ("gone" "scribe" :state home))))
    (agent-workspace-test-pool crew '(:max-agents 5)
      (should (equal (agent-workspace-test-pool--full "reviewer" 'add)
                     '(max-agents . "the crew has 5 agents, and max_agents is 5")))
      (should-not (agent-workspace-test-pool--full "reviewer" 'wake))
      (should-not (agent-workspace-test-pool--full "reviewer")))
    (agent-workspace-test-pool crew '(:max-agents 4)
      (should (equal (agent-workspace-test-pool--full "reviewer" 'add)
                     '(max-agents . "the crew has 5 agents, and max_agents is 4")))
      (should (equal (agent-workspace-test-pool--full "reviewer" 'wake)
                     '(max-agents . "the crew has 4 agents running, and max_agents is 4"))))
    (agent-workspace-test-pool crew '(:max-agents 6)
      (should-not (agent-workspace-test-pool--full "reviewer" 'add)))))

(ert-deftest agent-workspace-coordinator-pool/those-held ()
  "A worker you hold, at rest: counted in max_agents, said in the reason, and
none of the pool's places; at work, it has one."
  (let ((crew '(("lea" "lead") ("w1" "builder" :worker t) ("w2" nil :worker t) ("w3" nil :worker t)
                ("w4" nil :worker t :state asleep))))
    (agent-workspace-test-pool crew '(:max-agents 5)
      (let ((places (lambda () (plist-get (agent-workspace--pool project) :places))))
        (should (= (funcall places) 4))
        (dolist (name '("w2" "w4"))
          (agent-workspace--hold-set (agent-workspace-agent name project) t "builder"))
        (should (= (funcall places) 2))
        (should (equal (agent-workspace-test-pool--full "reviewer" 'add)
                       '(max-agents . "the crew has 5 agents, and max_agents is 5, 2 of them held")))
        (agent-workspace--hold-set (agent-workspace-agent "w1" project) t)
        (should (= (funcall places) 2))))
    (agent-workspace-test-pool crew '(:max-agents 4)
      (agent-workspace--hold-set (agent-workspace-agent "w4" project) t)
      (should (equal (agent-workspace-test-pool--full "reviewer" 'wake)
                     '(max-agents . "the crew has 4 agents running, and max_agents is 4"))))))

;; ====== THE LAST PLACE ======

(ert-deftest agent-workspace-coordinator-pool/its-places ()
  "Scaling on: max_agents less those that aren't workers, and the workers whose
loop is off with no issue.  Off: the workers that can have an issue, or do."
  (let ((crew '(("lea" "lead") ("sue" "scribe") ("w1" "builder" :worker t) ("w2" nil :worker t)
                ("w3" nil :worker t :state asleep))))
    (agent-workspace-test-pool crew '(:max-agents 8)
      (should (= (plist-get (agent-workspace--pool project) :places) 6))
      (setf (agent-workspace-agent-loop (agent-workspace-agent "w2" project)) nil)
      (should (= (plist-get (agent-workspace--pool project) :places) 5))
      ;; Busy with one you gave it, it has a place.
      (setf (agent-workspace-agent-loop (agent-workspace-agent "w1" project)) nil)
      (should (= (plist-get (agent-workspace--pool project) :places) 5)))
    (agent-workspace-test-pool crew nil
      (should (= (plist-get (agent-workspace--pool project) :places) 2)))))

(ert-deftest agent-workspace-coordinator-pool/the-last-place ()
  "One place left: none for a role with a worker busy, whose reason says so;
one with none busy has it.  Two left, or a pool of one: no matter."
  (let ((why "2 of the pool's 3 places are taken, and the last is kept for a role with no worker busy"))
    (dolist (how '(nil add wake))
      (agent-workspace-test-pool (cons '("lea" "lead") (agent-workspace-test-pool--busy "builder" "builder")) '(:max-agents 4)
        (should (equal (agent-workspace-test-pool--full "builder" how) (cons 'last-place why)))
        (should-not (agent-workspace-test-pool--full "reviewer" how))))
    (agent-workspace-test-pool (cons '("lea" "lead") (agent-workspace-test-pool--busy "builder")) '(:max-agents 4)
      (should-not (agent-workspace-test-pool--full "builder")))
    (agent-workspace-test-pool '(("lea" "lead")) '(:max-agents 2)
      (should-not (agent-workspace-test-pool--full "builder" 'add)))
    ;; Scaling off: the workers there.
    (agent-workspace-test-pool (append (agent-workspace-test-pool--busy "builder" "builder") '(("w3" nil :worker t))) nil
      (should (equal (agent-workspace-test-pool--full "builder") (cons 'last-place why)))
      (should-not (agent-workspace-test-pool--full "reviewer")))))

;; ====== WHO ASKS IT ======

(ert-deftest agent-workspace-coordinator-pool/given-out-within-each-limit ()
  "A worker free, and its issue's role at a limit: it waits, saying which; the
next one, of another role, is given.  Each given counts for the next."
  (pcase-dolist (`(,options ,maxes-now ,why)
                 '(((:max-agents 9) (("builder" . 1)) "1 builder runs already, as many as the role allows")
                   ((:max-agents 9 :roles (("builder" :max 1))) nil "1 builder runs already, and its max in roles is 1")
                   ((:max-agents 9 :max-per-role 1) nil "1 builder runs already, and max_per_role is 1")
                   ((:max-agents 2) nil "all 2 of the pool's places are taken")
                   (nil nil "all 2 of the pool's places are taken")))
    (agent-workspace-test-pool '(("w1" "builder" :worker t) ("w2" nil :worker t)) options
      (setq maxes maxes-now)
      (should (equal (agent-workspace-test-pool--match "builder" "reviewer") `((("i2" "w2")) (("i1" limit ,why))))))
    ;; Both free: the first build taken, the second not.
    (agent-workspace-test-pool '(("w1" nil :worker t) ("w2" nil :worker t)) options
      (setq maxes maxes-now)
      (should (equal (agent-workspace-test-pool--match "builder" "builder" "reviewer")
                     `((("i1" "w1") ("i3" "w2")) (("i2" limit ,why))))))))

(ert-deftest agent-workspace-coordinator-pool/taken-within-each-limit ()
  "An issue you give a worker, or that it takes: refused at each limit, its role
unchanged; the place it has itself doesn't count."
  (pcase-dolist (`(,options ,maxes-now ,why)
                 '(((:max-agents 9) (("builder" . 1)) "1 builder runs already, as many as the role allows")
                   ((:max-agents 9 :max-per-role 1) nil "1 builder runs already, and max_per_role is 1")
                   ((:max-agents 2) nil "1 of the pool's 2 places is taken, and the last is kept for a role with no worker busy")))
    (agent-workspace-test-pool '(("w1" "builder" :worker t) ("w2" nil :worker t)) options
      (setq maxes maxes-now)
      (let ((worker (agent-workspace-agent "w2" project)))
        (should (equal (agent-workspace--worker-take worker '((id . "i1") (issue_type . "task") (labels . ("build")))) why))
        (should-not (agent-workspace--pool-role worker))
        (should-not (agent-workspace--worker-take worker '((id . "i2") (issue_type . "task") (labels . ("review"))))))
      ;; The builder itself, given another build.
      (should-not (agent-workspace--worker-take (agent-workspace-agent "w1" project)
                                                '((id . "i3") (issue_type . "task") (labels . ("build"))))))))

(ert-deftest agent-workspace-coordinator-pool/added-within-each-limit ()
  "Scaling adds nobody for an issue at a limit, and says the same of it."
  (pcase-dolist (`(,options ,maxes-now ,limit ,why)
                 '(((:max-agents 9) (("builder" . 1)) max "1 builder runs already, as many as the role allows")
                   ((:max-agents 9 :roles (("builder" :max 1))) nil roles "1 builder runs already, and its max in roles is 1")
                   ((:max-agents 9 :max-per-role 1) nil max-per-role "1 builder runs already, and max_per_role is 1")
                   ((:max-agents 1) nil max-agents "the crew has 1 agent, and max_agents is 1")
                   ((:max-agents 2) nil last-place
                    "1 of the pool's 2 places is taken, and the last is kept for a role with no worker busy")))
    (agent-workspace-test-pool '(("w1" "builder" :worker t)) options
      (setq maxes maxes-now)
      (let* ((options (car (agent-workspace--scaling-read project)))
             (row (lambda (role running ready)
                    (list :role role :labels (list role) :running running :ready ready :left (+ running ready) :pace nil
                          :since 0.0 :max (cdr (assoc role maxes)))))
             (decided (agent-workspace--scaling-decide
                       (list :roles (list (funcall row "builder" 1 2)) :agents 1
                             :ready '("builder" "builder") :pool (agent-workspace--pool project)
                             :workers '(:count 1 :free 0 :starting 0 :startable nil :idle 0 :pinned 0 :going nil))
                       options 1000000.0))
             (builder (car decided)))
        (should (eq (plist-get builder :action) 'stay))
        (should (string-suffix-p why (plist-get builder :why)))
        (should (eq (plist-get builder :limit) limit))
        (should (equal (plist-get builder :held) why))))))

(provide 'agent-workspace-coordinator-pool-tests)

;;; agent-workspace-coordinator-pool-tests.el ends here
