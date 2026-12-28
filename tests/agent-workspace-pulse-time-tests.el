;;; agent-workspace-pulse-time-tests.el --- Tests for Agent workspace: the pulse's hours and an issue's time  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-pulse-time.el: the pulse's heatmap by role (its rows in the
;; roles' order, the coordinator's, the hands', closed hours, what a tile
;; says on hover) and the table of where an issue's time goes (its bars, its
;; shares, narrow), each in its box; nothing to show, a line saying so.

;;; Code:

(require 'agent-workspace-test-helper)
(require 'agent-workspace-pulse-time)

(defconst agent-workspace-test-time--log
  '(:hours (:columns ("20" "21" "22" "23") :closed (nil t nil nil)
            :rows (("old" (0.5 "zed") nil nil nil) ("reviewer" (0.5 "rex") nil nil (0.01 "rex"))
                   ("builder" (1.8 "ada" "ken") nil (1.0 "ada") nil))
            :coordinator ((0.25 "merge" "load") nil nil nil) :you (nil nil (1.0 "rex") nil))
    :issue-times (:issues 27 :seconds 3840.0 :steps ("publish" "merge" "load")
                  :parts (((wait . "builder") . 1500.0) ((work . "builder") . 1200.0) (nobody . 540.0)
                          (coordinator . 540.0) (you . 58.0) ((work . "reviewer") . 2.0))))
  "A log's figures: 4 hours by role, one closed; an issue's time.")

(defun agent-workspace-test-time--figures (&optional log)
  "A pulse's figures: two roles, LOG's (default the constant's)."
  (list :specs '(("builder" :glyph "▶" :colour "yellow") ("reviewer" :glyph "◉"))
        :log (or log agent-workspace-test-time--log)))

(defun agent-workspace-test-time--draw (component width)
  "COMPONENT drawn WIDTH wide, its lines."
  (split-string (agent-ui-render component (agent-ui-context :width width)) "\n"))

(ert-deftest agent-workspace-pulse-time/at-work-by-role ()
  "A role a row in the roles' order, one gone from them after, then the
coordinator, then waiting on you in the warning colour; every third hour
named; one scale from 0; an hour closed a dash, one with nothing dots;
none by agent."
  (let* ((box (agent-workspace--pulse-hours-box (agent-workspace-test-time--figures)))
         (map (car (plist-get box :children)))
         (lines (mapcar #'substring-no-properties (agent-workspace-test-time--draw map 80))))
    (should (equal (plist-get box :title) "At work by role · the last 24 hours"))
    (should (equal lines '("                      21"
                           "▶ builder         ███ ╌╌╌ ▓▓▓ ··· "
                           "◉ reviewer        ▒▒▒ ╌╌╌ ··· ░░░ "
                           "old               ▒▒▒ ╌╌╌ ··· ··· "
                           "⚙ coordinator     ░░░ ╌╌╌ ··· ··· "
                           "! waiting on you  ··· ╌╌╌ ▓▓▓ ··· "
                           "                  0 ░ ▒ ▓ █  2 at work  ╌  closed")))
    (should (equal (plist-get map :row-colors) '(nil nil nil nil "warning")))))

(ert-deftest agent-workspace-pulse-time/a-tile-on-hover ()
  "A tile says its hour, its role, its value and who worked."
  (let ((help (plist-get (agent-workspace--pulse-hours-map (agent-workspace-test-time--figures)) :help)))
    (should (equal (car help) '("20:00 · builder: 1.8 at work on average: ada, ken" "21:00 · the crew was closed"
                                "22:00 · builder: 1.0 at work on average: ada" "23:00 · builder: nobody at work")))
    (should (equal (nth 3 (nth 1 help)) "23:00 · reviewer: under 0.1 at work on average: rex"))
    (should (equal (car (nth 3 help)) "20:00 · coordinator: 0.2 steps at once on average: merge, load"))
    (should (equal (nth 2 (nth 4 help)) "22:00 · waiting on you: 1.0 hands raised on average: rex"))))

(ert-deftest agent-workspace-pulse-time/its-scale ()
  "The scale ends at the most agents of a role at once, to the half above:
the hands and the steps don't stretch it; a quiet day's at 1."
  (cl-flet ((most (rows you)
              (plist-get (agent-workspace--pulse-hours-map
                          (agent-workspace-test-time--figures
                           (list :hours (list :columns '("20") :closed '(nil) :rows rows :coordinator '(nil) :you you))))
                         :max)))
    (should (= (most '(("builder" (1.8 "ada"))) '(nil)) 2))
    (should (= (most '(("builder" (2.1 "ada"))) '(nil)) 2.5))
    (should (= (most '(("builder" (0.2 "ada"))) '((3.0 "rex"))) 1))
    (should (= (most nil '((3.0 "rex"))) 1))))

(ert-deftest agent-workspace-pulse-time/no-hours ()
  "Nothing in the last 24 hours: a line; the log not read yet: …; a log
begun since: since when."
  (cl-flet ((text (log) (plist-get (car (plist-get (agent-workspace--pulse-hours-box (list :log log)) :children)) :text)))
    (should (equal (text (agent-workspace--log-figures nil 1000000)) "No agent at work in the last 24 hours."))
    (should (equal (text nil) "…")))
  (should (equal (plist-get (agent-workspace--pulse-hours-box
                             (list :log (list :hours (list :since (encode-time (list 0 0 21 17 12 2026 nil -1 nil))))
                                   :log-reading t))
                            :title)
                 "At work by role · since 21:00 · reading the log…")))

(ert-deftest agent-workspace-pulse-time/shares-add-up ()
  "Whole percents that add up to 100, whatever's rounded."
  (should (equal (agent-workspace--pulse-shares '(1 1 1)) '(34 33 33)))
  (should (equal (agent-workspace--pulse-shares '(5)) '(100)))
  (should (equal (agent-workspace--pulse-shares '(995 4 1)) '(100 0 0)))
  (dolist (values '((25 20 9 9 1 0.03) (1 2 3 4 5 6 7) (0.1 0.1 0.1 99)))
    (should (= (apply #'+ (agent-workspace--pulse-shares values)) 100))))

(ert-deftest agent-workspace-pulse-time/where-an-issue-s-time-goes ()
  "A part a row, the longest first: what, its average, its share, a bar in
its role's colour, both of a role's the same; how many issues and how long
one takes in its title."
  (let* ((box (agent-workspace--pulse-time-box (agent-workspace-test-time--figures) 100))
         (table (car (plist-get box :children)))
         (rows (plist-get table :rows)))
    (should (equal (plist-get box :title) "Where an issue's time goes · 27 issues in 7 days · 1h 4m each"))
    (should (equal (mapcar (lambda (row) (mapcar #'substring-no-properties (seq-take row 3))) rows)
                   '(("▶ builder waits on its commands" "25m" "39%") ("▶ builder works" "20m" "31%")
                     ("○ nobody on it" "9m" "14%") ("⚙ publish, merge and load" "9m" "14%")
                     ("! waiting on you" "1m" "2%") ("◉ reviewer works" "<1m" "<1%"))))
    (let ((bars (mapcar (lambda (row) (nth 3 row)) rows)))
      (should (= (string-width (nth 0 bars)) 43))
      (should (= (string-width (nth 1 bars)) 35))
      (should (= (string-width (nth 5 bars)) 1))
      (should (get-text-property 0 'face (nth 0 bars)))
      (should (equal (get-text-property 0 'face (nth 0 bars)) (get-text-property 0 'face (nth 1 bars))))
      (should (equal (get-text-property 0 'face (nth 4 bars)) 'warning)))))

(ert-deftest agent-workspace-pulse-time/holds-when-narrow ()
  "At any width a row a line, no wider than the box, none cut: fewer words
in a narrow pane, then no bars."
  (let ((figures (agent-workspace-test-time--figures)))
    (dolist (width '(44 56 64 80 100 160))
      (dolist (box (list (agent-workspace--pulse-hours-box figures) (agent-workspace--pulse-time-box figures width)))
        (let ((lines (agent-workspace-test-time--draw box width)))
          (dolist (line lines)
            (should (= (string-width line) width)))
          (should-not (seq-some (lambda (line) (string-search "…" line)) (cdr lines)))
          ;; Its border, its header, its rows, a line under or over them,
          ;; two at most for a legend.
          (should (<= (length lines) 10)))))
    (should (string-search "builder waits " (nth 3 (agent-workspace-test-time--draw
                                                    (agent-workspace--pulse-time-box figures 50) 50))))))

(ert-deftest agent-workspace-pulse-time/no-issue-ended ()
  "No flow ended: a line saying so; the log not read yet, …."
  (cl-flet ((text (log) (plist-get (car (plist-get (agent-workspace--pulse-time-box (list :log log) 100) :children)) :text)))
    (should (equal (text '(:issue-times (:issues 0))) "No issue's flow ended in the last 7 days."))
    (should (equal (text nil) "…"))))

(ert-deftest agent-workspace-pulse-time/the-coordinator-s-steps-in-words ()
  "Its steps by name, up to three."
  (should (equal (mapcar #'agent-workspace--pulse-steps-text '(nil ("merge") ("merge" "load") ("a" "b" "c") ("a" "b" "c" "d")))
                 '("the coordinator's steps" "merge" "merge and load" "a, b and c" "the coordinator's steps"))))

(provide 'agent-workspace-pulse-time-tests)

;;; agent-workspace-pulse-time-tests.el ends here
