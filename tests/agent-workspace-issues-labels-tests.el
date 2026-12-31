;;; agent-workspace-issues-labels-tests.el --- Tests for Agent workspace: labels in the issue list  -*- lexical-binding: t; -*-

;;; Commentary:

;; agent-workspace-issues-labels.el: an issue's labels after its title in the
;; issue list: which show, in which sections, how they wrap, their colours,
;; the options.

;;; Code:

(require 'agent-workspace-test-helper)
(require 'agent-workspace-parts)

(defmacro agent-workspace-test-labels (&rest body)
  "BODY in a new project (`project') with the starter roles, no agents."
  (declare (indent 0))
  `(agent-workspace-test-with-reset
     (let* ((project (file-name-as-directory (make-temp-file "labels" t)))
            (default-directory project)
            (agent-workspace--crews (make-hash-table :test #'equal))
            (agent-workspace--apps (make-hash-table :test #'equal)))
       ,@body)))

(defmacro agent-workspace-test-labels--on (background dark &rest body)
  "BODY drawn on BACKGROUND, the faces' colours those for DARK or not.
Colours as they are: batch Emacs takes the nearest of 8."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'color-name-to-rgb)
              (lambda (colour &rest _)
                (mapcar (lambda (part) (/ part 65535.0)) (color-values-from-color-spec colour))))
             ((symbol-function 'color-defined-p) (lambda (colour &rest _) (color-values-from-color-spec colour)))
             ((symbol-function 'agent-ui-background) (lambda () ,background))
             ((symbol-function 'agent-ui-color)
              (lambda (face)
                (pcase face
                  ('ansi-color-green ,(if dark "#98be65" "#50a14f"))
                  ('ansi-color-red ,(if dark "#ff6c6b" "#e45649"))
                  (_ (plist-get (cdr (nth ,(if dark 1 0) (get face 'face-defface-spec))) :foreground))))))
     ,@body))

(defun agent-workspace-test-labels--rows (project issue &optional width)
  "ISSUE's rows in PROJECT's list, WIDTH (40) wide, without properties."
  (mapcar #'substring-no-properties
          (agent-workspace--issue-lines project (append issue '(:id "p-1" :type "task" :waited "2h")) (or width 40))))

(ert-deftest agent-workspace-issues-labels/after-the-title-in-three-sections ()
  "Waiting for you, in progress and ready: an issue's labels after its
title; in no other section, nor one with none to show, whose rows are the
same as before."
  (agent-workspace-test-labels
    (dolist (status '(yours in_progress ready blocked deferred closed))
      (ert-info ((symbol-name status))
        (let ((with (agent-workspace-test-labels--rows
                     project `(:title "Fix it" :status ,status :labels ("ci" "parser"))))
              (without (agent-workspace-test-labels--rows project `(:title "Fix it" :status ,status))))
          (if (memq status '(yours in_progress ready))
              (should (string-search "p-1 Fix it  ci  parser" (car with)))
            (should (equal with without)))
          (should (equal (agent-workspace-test-labels--rows
                          project `(:title "Fix it" :status ,status :labels ("build" "flow:build" "human")))
                         without)))))))

(ert-deftest agent-workspace-issues-labels/those-that-say-where-it-is-hidden ()
  "A flow's, a step's, human and the roles' labels don't show, a role's
added since neither; one that starts as the title does shows."
  (agent-workspace-test-labels
    (let ((issue '(:title "Parser: fix it" :status ready
                   :labels ("build" "flow:build" "human" "parser" "polish" "review" "step:merge" "workflow:quick"))))
      (should (equal (agent-workspace--labels-shown project issue) '("parser" "polish" "workflow:quick")))
      (make-directory ".agent-workspace/roles" t)
      (write-region "---\ndescription: polishes\nlabels: polish\n---\nPolish.\n" nil
                    ".agent-workspace/roles/polisher.md" nil 'silent)
      (should (equal (agent-workspace-label-role project "polish") "polisher"))
      (should (equal (agent-workspace--labels-shown project issue) '("parser" "workflow:quick"))))))

(ert-deftest agent-workspace-issues-labels/wrapped-whole-under-the-title ()
  "A label the row has no room for starts the next, whole; only one wider
than a row is split."
  (cl-flet ((after (rows labels first rest)
              (mapcar #'substring-no-properties (agent-workspace--labels-after rows labels first rest))))
    (should (equal (after '("Fix the" "lexer") '("parser" "ci") 10 14) '("Fix the" "lexer  parser" "ci")))
    ;; Exactly as wide as the row, then a column more.
    (should (equal (after '("Fix") '("parser") 11 20) '("Fix  parser")))
    (should (equal (after '("Fix") '("parser") 10 20) '("Fix" "parser")))
    (should (equal (after '("Fix") '("a-long-label" "ci") 10 8) '("Fix" "a-long-l" "abel  ci")))
    ;; Wide characters.
    (should (equal (after '("Fix") '("解析器错误") 10 7) '("Fix" "解析器" "错误")))
    (should (equal (after '("Fix" "it") nil 10 10) '("Fix" "it")))))

(ert-deftest agent-workspace-issues-labels/within-the-lists-edge ()
  "At any width, with or without something on the right, in the GUI and in a
terminal: no row past the list's edge, each other one under the title's
start, each label whole, and all of them there."
  (agent-workspace-test-labels
    (let ((labels '("agent-ui" "agent-workflow" "ci" "agent-workspace" "telegram")))
      (dolist (gui '(nil t))
        (cl-letf (((symbol-function 'agent-workspace--graphic-p) (lambda () gui))
                  ((symbol-function 'agent-workspace--nerd) #'ignore)
                  ((symbol-function 'string-pixel-width) (lambda (text &rest _) (string-width text))))
          (dolist (more '((:status ready) (:status ready :priority 1) (:status in_progress :assignee "zoe")
                          (:status yours :priority 0)))
            (cl-loop
             for width from 32 to 90
             do (ert-info ((format "%s, %d, gui %s" more width gui))
                  (let* ((rows (agent-workspace-test-labels--rows
                                project (append more (list :title "Fix the parser's recovery after a bad token"
                                                           :labels labels))
                                width))
                         (text (string-join rows "\n")))
                    (dolist (row rows)
                      (should (<= (string-width row) (if gui width (1- width)))))
                    (dolist (row (cdr rows))
                      (should (string-match-p (format "\\` \\{%d\\}[^ ]" (string-search "Fix" (car rows))) row)))
                    (dolist (label labels)
                      (should (string-match-p (concat "\\(?:^ +\\|  \\)" label "\\(?: \\|$\\)") text))))))))))))

(ert-deftest agent-workspace-issues-labels/after-a-title-cut ()
  "A title cut at `agent-workspace-issues-title-rows' has its labels after it."
  (agent-workspace-test-labels
    (let ((agent-workspace-issues-title-rows 1))
      (should (equal (agent-workspace-test-labels--rows
                      project '(:title "Fix the parser's recovery after a bad token" :status ready
                                :labels ("lexer" "parser" "agent-workspace" "ci")))
                     '("  t p-1 Fix the parser's recovery afte…"
                       "        lexer  parser  agent-workspace"
                       "        ci"))))))

(ert-deftest agent-workspace-issues-labels/its-rows-are-its-issues ()
  "A label's row carries its issue and its agent, as a title's: what a click
or a key there acts on."
  (agent-workspace-test-labels
    (let* ((issue '(:id "p-1" :title "Fix it" :type "task" :status ready :labels ("a-label-as-wide-as-its-row" "ci")))
           (lines (seq-filter (lambda (line) (get-text-property 0 'agent-workspace-issue line))
                              (agent-workspace--issues-lines project (list :ready (list issue)) 36))))
      (should (length= lines 3))
      (dolist (line lines)
        (should-not (text-property-not-all 0 (length line) 'agent-workspace-issue issue line))))))

(ert-deftest agent-workspace-issues-labels/a-colour-from-its-name ()
  "A label's colour is its name's: these, whatever the Emacs; never red,
yellow nor blue."
  (should-not (seq-intersection agent-workspace--label-colours '("red" "yellow" "blue" "lime" "rose" "sky")))
  (cl-letf (((symbol-function 'agent-ui-color) #'identity))
    (pcase-dolist (`(,label . ,colour) '(("agent-workspace" . "violet") ("agent-ui" . "teal")
                                         ("agent-workflow" . "green") ("telegram" . "orange")
                                         ("ci" . "pink") ("issues" . "brown")))
      (should (eq (agent-workspace--label-colour label) (agent-workspace-colour-face colour))))
    (should (agent-workspace--label-colour "修复"))))

(ert-deftest agent-workspace-issues-labels/muted-and-readable ()
  "A label's colour is muted, 58% of it on a dark background, and still
readable; on a light one more of it where it's needed.  With 256 colours,
whole; with fewer, shadow."
  (let ((labels '("agent-workspace" "agent-ui" "agent-workflow" "telegram" "ci" "issues")))
    (agent-workspace-test-labels--on "#282c34" t
      (dolist (label labels)
        (should (equal (agent-workspace--label-face label)
                       (list :foreground (agent-ui-blend "#282c34" (agent-workspace--label-colour label) 0.58)))))
      (cl-letf (((symbol-function 'display-color-cells) (lambda (&rest _) 256)))
        (should (equal (agent-workspace--label-face "agent-ui") '(:foreground "#56b9b6"))))
      (cl-letf (((symbol-function 'display-color-cells) (lambda (&rest _) 16)))
        (should (eq (agent-workspace--label-face "agent-ui") 'shadow))))
    (agent-workspace-test-labels--on "#fafafa" nil
      (dolist (label labels)
        (let ((colour (plist-get (agent-workspace--label-face label) :foreground)))
          (should (>= (agent-workspace--contrast colour "#fafafa") 2.5))
          (should (< (agent-workspace--contrast colour "#fafafa")
                     (agent-workspace--contrast (agent-workspace--label-colour label) "#fafafa"))))))))

(ert-deftest agent-workspace-issues-labels/the-colours-you-give ()
  "A label with a colour of yours, one of the agents' or any Emacs knows, has
it, muted; one Emacs doesn't know leaves it its own."
  (agent-workspace-test-labels--on "#282c34" t
    (let ((own (agent-workspace--label-colour "docs"))
          (agent-workspace-issues-label-colours '(("ci" . "red") ("docs" . "#c678dd") ("ui" . "no such"))))
      (should (equal (agent-workspace--label-colour "ci") "#ff6c6b"))
      (should (equal (agent-workspace--label-colour "docs") "#c678dd"))
      (should (equal (agent-workspace--label-face "docs")
                     (list :foreground (agent-ui-blend "#282c34" "#c678dd" 0.58))))
      (let ((given (agent-workspace--label-colour "ui"))
            (agent-workspace-issues-label-colours nil))
        (should (equal (agent-workspace--label-colour "ui") given))
        (should (equal (agent-workspace--label-colour "docs") own))))))

(ert-deftest agent-workspace-issues-labels/the-options-draw-the-list-again ()
  "`agent-workspace-issues-labels' nil: no labels.  Either option set with
`setopt': every open list is drawn again."
  (agent-workspace-test-labels
    (let ((issue '(:title "Fix it" :status ready :labels ("ci")))
          (draws 0))
      (cl-letf (((symbol-function 'agent-workspace--issues-redraw-all) (lambda () (cl-incf draws))))
        (unwind-protect
            (progn
              (setopt agent-workspace-issues-labels nil)
              (should (equal (agent-workspace-test-labels--rows project issue) '("  t p-1 Fix it")))
              (setopt agent-workspace-issues-labels t)
              (should (equal (agent-workspace-test-labels--rows project issue) '("  t p-1 Fix it  ci")))
              (setopt agent-workspace-issues-label-colours '(("ci" . "teal")))
              (should (= draws 3)))
          (setq agent-workspace-issues-labels t
                agent-workspace-issues-label-colours nil))))))

(provide 'agent-workspace-issues-labels-tests)

;;; agent-workspace-issues-labels-tests.el ends here
