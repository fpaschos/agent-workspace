;;; agent-workspace-issues-labels.el --- An issue's labels in the issue list  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Yorgos S.

;; Author: Yorgos S.  <https://github.com/smyrgeorge>
;; Assisted-by: Claude:claude-opus-5-6
;; URL: https://github.com/smyrgeorge/agent-workspace

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; An issue's labels after its title in the issue list (issues.el), in
;; WAITING FOR YOU, IN PROGRESS and READY: "Fix the lexer  parser  ci".
;; Those that say where it is aren't shown, as the list says it already: its
;; flow, its step, human, and the labels of the project's roles.
;;
;; Each is plain text in a muted colour of its own, worked out from its name
;; as it's drawn: the same in every row and every Emacs, with nothing to set
;; up, and in a new theme's colours once it's enabled.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-app-look)
(require 'agent-workspace-issues)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-ui-blend "agent-ui-core")
(declare-function agent-ui-color "agent-ui-core")
(declare-function agent-workspace-label-role "agent-workspace-handover")

(defcustom agent-workspace-issues-labels t
  "Non-nil: the issue list shows an issue's labels after its title.

In WAITING FOR YOU, IN PROGRESS and READY, but those that say where it is:
its flow's and its step's (\"flow:build\", \"step:merge\"), \"human\", and
the labels of the project's roles.  nil: none.  Set with `setopt' or
Customize while the app runs, its list is drawn again at once."
  :type 'boolean
  :initialize #'custom-initialize-default
  :set #'agent-workspace--issues-set-look
  :group 'agent-workspace)

(defcustom agent-workspace-issues-label-colours nil
  "The colours you give labels in the issue list: ((LABEL . COLOUR)...).

COLOUR is one of `agent-workspace-colours', or any colour Emacs knows:
\((\"ci\" . \"teal\") (\"docs\" . \"#c678dd\")).  It's muted as the others
are.  A label that isn't there has one worked out from its name.  Set with
`setopt' or Customize while the app runs, its list is drawn again at once."
  :type '(alist :key-type (string :tag "Label") :value-type (string :tag "Colour"))
  :initialize #'custom-initialize-default
  :set #'agent-workspace--issues-set-look
  :group 'agent-workspace)

(defconst agent-workspace--label-colours '("pink" "brown" "violet" "teal" "green" "orange")
  "The colours a label's name picks from, of `agent-workspace-colours'.
No red nor yellow, P0's and P1's, nor blue, the ids'; those left that are
told apart once muted, on a dark background and on a light one.")

(defun agent-workspace--labels-shown (project issue)
  "The labels of ISSUE that its row in PROJECT's issue list shows.
\(\"parser\" \"ci\") of (\"build\" \"flow:build\" \"parser\" \"ci\"), build a
role's."
  (when (and agent-workspace-issues-labels
             (memq (plist-get issue :status) '(yours in_progress ready)))
    (seq-remove (lambda (label)
                  (or (string-prefix-p "flow:" label)
                      (string-prefix-p "step:" label)
                      (equal label "human")
                      (agent-workspace-label-role project label)))
                (plist-get issue :labels))))

(defun agent-workspace--label-colour (label)
  "LABEL's colour before it's muted: yours, else the one its name picks.
By its MD5, which is the same in every Emacs (`sxhash' may not be)."
  (let ((yours (cdr (assoc label agent-workspace-issues-label-colours))))
    (if (and yours (not (member yours agent-workspace-colours)) (color-defined-p yours))
        yours
      (agent-ui-color
       (agent-workspace-colour-face
        (if (member yours agent-workspace-colours) yours
          (nth (mod (string-to-number (substring (md5 label nil nil 'utf-8) 6 12) 16)
                    (length agent-workspace--label-colours))
               agent-workspace--label-colours)))))))

(defun agent-workspace--label-face (label)
  "The face LABEL is drawn in: its colour, 58% of it on the background.
More of it where that can't be read, as in a light theme.  With 256 colours,
its whole colour, as a blend maps to another there (orange to red); with
fewer, where the colours themselves do, `shadow'."
  (cond ((< 0 (display-color-cells) 256) 'shadow)
        ((= (display-color-cells) 256) (list :foreground (agent-workspace--label-colour label)))
        (t (let ((background (agent-workspace--drawn-background))
                 (colour (agent-workspace--label-colour label)))
             (list :foreground
                   (or (cl-loop for share from 0.58 below 1 by 0.06
                                for muted = (agent-ui-blend background colour share)
                                when (>= (agent-workspace--contrast muted background) 2.5) return muted)
                       colour))))))

(defun agent-workspace--labels-after (rows labels first rest)
  "ROWS, a title's, with LABELS after its last word, two blanks before each.
FIRST: the columns the first row has, REST: those of each other one.  A
label the last row has no room for starts the next, whole; one wider than
a row goes on to the next.  (\"Fix the\" \"lexer\") with (\"parser\" \"ci\"),
10 and 14: (\"Fix the\" \"lexer  parser\" \"ci\")."
  (let ((rows (reverse rows)))
    (dolist (label labels)
      (let ((text (propertize label 'face (agent-workspace--label-face label))))
        (if (<= (+ (string-width (car rows)) 2 (string-width text)) (if (cdr rows) rest first))
            (setcar rows (concat (car rows) "  " text))
          (while (> (string-width text) rest)
            (let ((cut (max 1 (length (truncate-string-to-width text rest)))))
              (push (substring text 0 cut) rows)
              (setq text (substring text cut))))
          (push text rows))))
    (nreverse rows)))

(provide 'agent-workspace-issues-labels)

;;; agent-workspace-issues-labels.el ends here
