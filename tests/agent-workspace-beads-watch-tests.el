;;; agent-workspace-beads-watch-tests.el --- Tests for Agent workspace: .beads watched  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-beads-watch.el: one watch of a project's .beads for its app
;; and its agents' loops, the app's issue list fetched again as it changes.  Batch
;; Emacs gets no file-notify events: a change to .beads is the watch's
;; callback, called.

;;; Code:

(require 'agent-workspace-test-helper)
(require 'agent-workspace-dispatch-helper)

;; An older version's, as its test has it.
(declare-function agent-workspace--loop-notify-event "agent-workspace-dispatch")

(ert-deftest agent-workspace-beads-watch/one-watch-for-the-app-and-the-loops ()
  "A project's .beads watched while its app is open or an agent of it loops,
one watch for both; its look every few minutes only while one loops; not
watched once neither, its look cancelled."
  (let* ((agent-workspace--beads-watches (make-hash-table :test #'equal))
         (agent-workspace-loop-check 5)
         (root (agent-workspace--root agent-workspace-test-tmp))
         (looping nil)
         (open nil)
         (notified 0)
         (watch (lambda () (gethash root agent-workspace--beads-watches))))
    (cl-letf (((symbol-function 'agent-workspace-agents) (lambda (_project) (list 'ada)))
              ((symbol-function 'agent-workspace--dispatch-active-p) (lambda (_agent) looping))
              ((symbol-function 'agent-workspace--app) (lambda (_project) open))
              ((symbol-function 'agent-workspace--beads-notify) (lambda (&rest _) (cl-incf notified))))
      (agent-workspace--beads-watch-update root)
      (should-not (funcall watch))
      ;; The app open: watched, no look.
      (setq open t)
      (agent-workspace--beads-watch-update root)
      (should (funcall watch))
      (should-not (plist-get (funcall watch) :timer))
      (should (= notified 1))
      ;; An agent looping too: the same watch, its look every few minutes.
      (setq looping t)
      (agent-workspace--beads-watch-update root)
      (let ((timer (plist-get (funcall watch) :timer)))
        (should (timerp timer))
        (should (= notified 1))
        ;; The app closed: still watched, for the loop.
        (setq open nil)
        (agent-workspace--beads-watch-update root)
        (should (eq (plist-get (funcall watch) :timer) timer))
        ;; Its loop off, the app open again: watched, no look.
        (setq open t looping nil)
        (agent-workspace--beads-watch-update root)
        (should (funcall watch))
        (should-not (plist-get (funcall watch) :timer))
        (should-not (memq timer timer-list))
        ;; Neither: not watched.
        (setq open nil)
        (agent-workspace--beads-watch-update root)
        (should-not (funcall watch))
        (should (= notified 1))))))

(ert-deftest agent-workspace-beads-watch/a-watch-s-descriptor-reused ()
  "Two projects' last-touched replaced, their watches ended: one's new watch
given the other's old descriptor, each still watches its own file."
  (agent-workspace-test-with-watches
    (let* ((agent-workspace--beads-watches (make-hash-table :test #'equal))
           (open t)
           (roots (mapcar (lambda (name)
                            (agent-workspace--root
                             (file-name-directory (agent-workspace-test-tmp-file (concat name "/project")))))
                          '("beads-reused" "beads-reused-2")))
           (files (mapcar (lambda (root) (expand-file-name ".beads/last-touched" root)) roots))
           (watches (lambda (file) (agent-workspace-test-watches live file))))
      (dolist (file files)
        (make-directory (file-name-directory file) t)
        (write-region "" nil file nil 'silent))
      (cl-letf (((symbol-function 'agent-workspace--app) (lambda (_project) open))
                ((symbol-function 'agent-workspace--issues-refresh-soon) #'ignore))
        (unwind-protect
            (progn
              (mapc #'agent-workspace--beads-watch-update roots)
              ;; The second's first: its new watch is given the first one's
              ;; descriptor, the lowest.
              (let ((ended (seq-mapcat watches (reverse files))))
                (should (= (length ended) 2))
                (should (> (car (nth 0 ended)) (car (nth 1 ended))))
                (agent-workspace-test-watches-tell ended 'deleted)
                (setq live (seq-difference live ended))
                (agent-workspace-test-watches-tell ended 'stopped))
              (agent-workspace-test-due-timers)
              (dolist (file files)
                (should (= (length (funcall watches file)) 1))))
          (setq open nil)
          (mapc #'agent-workspace--beads-watch-update roots))
        (should-not live)))))

(ert-deftest agent-workspace-beads-watch/the-app-s-list-follows-beads ()
  "The app open, no agent looping: its .beads watched; an issue filed from a
shell (the watch's callback, called) in its issue list a moment later, no
gr, no agent's turn; a burst of changes, one fetch; an agent's bd command
in the burst, one fetch, noted as that agent's.  The app closed (its crew
empty): not watched, its file watches removed."
  (agent-workspace-test-dispatch--with-crew "app-list"
    (agent-workspace-test-frame-size 220 40)
    (let* ((agent-workspace--apps (make-hash-table :test #'equal))
           ;; Its debounce, as it is: what's tested.
           (agent-workspace--beads-debounce 1.0)
           (agent-workspace-minimap nil)
           (root (agent-workspace--root project))
           (made nil)
           (removed nil)
           (fetches nil)
           (refresh (symbol-function 'agent-workspace--issues-refresh))
           (data (lambda (key) (plist-get (buffer-local-value 'agent-workspace--issues-data
                                                              (agent-workspace--issues-buffer project))
                                          key)))
           (ids (lambda () (mapcar (lambda (issue) (plist-get issue :id)) (funcall data :issues)))))
      (cl-letf (((symbol-function 'file-notify-add-watch)
                 (lambda (file &rest _) (push file made) (length made)))
                ((symbol-function 'file-notify-valid-p) (lambda (descriptor) (not (memql descriptor removed))))
                ((symbol-function 'file-notify-rm-watch) (lambda (descriptor) (push descriptor removed)))
                ((symbol-function 'agent-workspace--issues-refresh)
                 (lambda (project)
                   (push (buffer-local-value 'agent-workspace--issues-actor (agent-workspace--issues-buffer project))
                         fetches)
                   (funcall refresh project))))
        (unwind-protect
            (progn
              (agent-workspace-open t)
              (should (gethash root agent-workspace--beads-watches))
              (should (member ".beads" (mapcar #'file-name-nondirectory made)))
              ;; Its first fetch, as it opened: no issue yet.
              (should (agent-workspace-test-dispatch--wait
                       (lambda () (let ((buffer (agent-workspace--issues-buffer project)))
                                    (and (buffer-local-value 'agent-workspace--issues-data buffer)
                                         (not (buffer-local-value 'agent-workspace--issues-pending buffer)))))
                       20))
              (should-not (funcall data :error))
              (should-not (funcall ids))
              ;; Filed from a shell, a burst of changes: fetched once, after
              ;; the watch's debounce.
              (setq fetches nil)
              (let ((id (agent-workspace-test-dispatch--issue project "filed from a shell" "build" 2)))
                (dotimes (_ 3) (agent-workspace--beads-changed root))
                (agent-workspace-test-dispatch--sleep 0.5)
                (should-not fetches)
                (should (agent-workspace-test-dispatch--wait (lambda () (member id (funcall ids))) 20))
                (agent-workspace-test-dispatch--sleep 1.5)
                (should (equal fetches '(nil))))
              ;; An agent's bd command in the burst: one fetch, its.
              (setq fetches nil)
              (agent-workspace--beads-changed root)
              (agent-workspace--issues-refresh-soon project "ada")
              (agent-workspace--beads-changed root)
              (should (agent-workspace-test-dispatch--wait (lambda () fetches) 5))
              (agent-workspace-test-dispatch--sleep 1.5)
              (should (equal fetches '("ada"))))
          (agent-workspace--close-app project))
        (should-not (gethash root agent-workspace--beads-watches))
        (should made)
        (should (seq-set-equal-p removed (number-sequence 1 (length made))))))))

(ert-deftest agent-workspace-beads-watch/loaded-over-an-older-version ()
  "Loaded into an Emacs whose crew is at work, an older version having watched its
project: the same watch, none made beside it.  Its events, the older
version's function called, are this one's: a look to come, its file
replaced watched again, once.  Its app closed: nothing watched."
  (agent-workspace-test-with-watches
    (let* ((root (agent-workspace--root
                  (file-name-directory (agent-workspace-test-tmp-file "beads-older/project"))))
           (beads (expand-file-name ".beads" root))
           (file (expand-file-name "last-touched" beads))
           (watches (make-hash-table :test #'equal))
           (open t))
      (make-directory beads t)
      (write-region "" nil file nil 'silent)
      ;; As the older version made them.
      (puthash root
               (list :timer nil
                     :notify (mapcar (lambda (file)
                                       (let ((entry (cons nil file)))
                                         (setcar entry (file-notify-add-watch
                                                        file '(change)
                                                        (lambda (event)
                                                          (funcall 'agent-workspace--loop-notify-event root entry event))))
                                         entry))
                                     (list beads file)))
               watches)
      (cl-letf (((symbol-function 'agent-workspace--app) (lambda (_project) open))
                ((symbol-function 'agent-workspace--issues-refresh-soon) #'ignore))
        (unwind-protect
            (let ((agent-workspace--beads-watches
                   (agent-workspace-test-dispatch--load-over
                    "agent-workspace-beads-watch" 'agent-workspace--beads-watches 'agent-workspace--loop-watches watches
                    'agent-workspace--loop-notify-event 'agent-workspace--loop-changed)))
              (should (eq agent-workspace--beads-watches watches))
              (agent-workspace--beads-watch-update root)
              (should (= (length live) 2))
              (let ((ended (agent-workspace-test-watches live file)))
                (agent-workspace-test-watches-tell ended 'changed)
                (should (plist-get (gethash root watches) :soon))
                (setq live (seq-difference live ended))
                (agent-workspace-test-watches-tell ended 'stopped))
              (agent-workspace-test-due-timers)
              (should (= (length live) 2))
              (should (= (length (agent-workspace-test-watches live file)) 1))
              (setq open nil)
              (agent-workspace--beads-watch-update root)
              (should-not live)
              (should-not (gethash root watches)))
          (agent-workspace-test-dispatch--forget 'agent-workspace--loop-notify-event 'agent-workspace--loop-changed))))))

(provide 'agent-workspace-beads-watch-tests)

;;; agent-workspace-beads-watch-tests.el ends here
