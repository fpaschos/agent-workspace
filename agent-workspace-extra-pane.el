;;; agent-workspace-extra-pane.el --- Another package's pane on the stage  -*- lexical-binding: t; -*-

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

;; A pane another package adds to every crew's stage (an extension's:
;; `agent-workspace-pane-add', agent-workspace.el), as the monitors' is
;; (monitors-pane.el): a bar after theirs, before the Activity panel's, that
;; opens into its pane.  The package says what it's called, which key opens
;; it, what its line says and which components it shows; the rest is here:
;; its buffers, its windows, its drawing, its folding.
;;
;; "▸ ▌M machines · 3 up", an icon with its letter where an agent's avatar
;; is.  RET, TAB or a click opens its pane in place, as its key does
;; anywhere in the app.  It isn't an agent: the keys that act on one say so
;; on it; j and k on the bars reach it, M-] and M-[ skip it.
;;
;; The package is told as its pane comes into a window (:shown) and as it's
;; in none any more (:hidden), however that happens: folded, another opened,
;; its buffer killed, the app left, another workspace shown.  What it reads
;; for its pane, it reads between the two.  It says when what it shows
;; changed (`agent-workspace-pane-changed'); its bar and its pane are drawn
;; again a moment later, once for a burst of changes.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'agent-workspace)
(require 'agent-workspace-core)
(require 'agent-workspace-app)
(require 'agent-workspace-app-look)
(require 'agent-workspace-app-stage)
(require 'agent-workspace-pulse)

;; Defined in its other parts, loaded with it (agent-workspace-parts.el).
(declare-function agent-workspace--extra-bind "agent-workspace-app-keys")
(declare-function agent-workspace--extra-unbind "agent-workspace-app-keys")
(declare-function agent-workspace--favourites "agent-workspace-favourites")

(declare-function agent-ui-render "agent-ui-core")
(declare-function agent-ui-even-glyphs "agent-ui-core")

;; ====== VARIABLES ======

(defconst agent-workspace--extra-soon 0.1
  "Seconds from a change of what a pane shows to its drawing.
Several machines answering at once are drawn once.")

(defvar-local agent-workspace--extra-drawn nil
  "In an extension's pane: what it shows, (WIDTH GRAPHIC COMPONENTS).
Drawn again only when that changes.")
(defvar-local agent-workspace--extra-header nil
  "In an extension's pane: its header line as made, (WIDTH . TEXT).")
(defvar-local agent-workspace--extra-timer nil
  "In an extension's pane: its drawing to come (a timer).")
(defvar-local agent-workspace--extra-shown nil
  "In an extension's pane: non-nil if its package was told it's shown.")

(defun agent-workspace--extra-get (name key)
  "The pane NAME's KEY (:title...), as it was added."
  (plist-get (alist-get name agent-workspace--extra-panes) key))

;; ====== ITS BUFFERS ======

(defun agent-workspace--extra-find (project name bar)
  "PROJECT's pane NAME's buffer if it's made: its BAR's, or its pane's."
  (let ((root (agent-workspace--root project)))
    (seq-find (lambda (buffer)
                (and (equal (buffer-local-value 'agent-workspace--extra-of buffer) root)
                     (eq (buffer-local-value 'agent-workspace--extra-name buffer) name)
                     (eq (eq (buffer-local-value 'major-mode buffer) 'agent-workspace-bar-mode) bar)))
              (agent-workspace--app-buffers project))))

(defun agent-workspace--extra-make (project name bar)
  "PROJECT's pane NAME's buffer, made: its BAR's, or its pane's."
  (let* ((root (agent-workspace--root project))
         (title (downcase (agent-workspace--extra-get name :title)))
         (folder (file-name-nondirectory (directory-file-name root))))
    (with-current-buffer (generate-new-buffer (format (if bar " *bar · %s · %s*" "*%s · %s*") title folder))
      (if bar
          (agent-workspace-bar-mode)
        (funcall (agent-workspace--extra-get name :mode))
        ;; Drawn again and again: no undo kept of it.
        (buffer-disable-undo)
        (setq-local truncate-lines t
                    mode-line-format nil
                    tab-line-exclude t
                    cursor-in-non-selected-windows nil)
        (setq default-directory root)
        (add-hook 'kill-buffer-hook #'agent-workspace--extra-killed-h nil t))
      (setq agent-workspace--extra-of root
            agent-workspace--extra-name name)
      (agent-workspace--app-buffer-add project (current-buffer))
      (current-buffer))))

(defun agent-workspace--extra-buffer (project name)
  "PROJECT's pane NAME (made the first time)."
  (or (agent-workspace--extra-find project name nil) (agent-workspace--extra-make project name nil)))

(defun agent-workspace--extra-bar-buffer (project name)
  "PROJECT's pane NAME's bar (made the first time): a bar, its keys a bar's."
  (or (agent-workspace--extra-find project name t) (agent-workspace--extra-make project name t)))

(defun agent-workspace--extra-killed-h ()
  "An extension's pane killed (\\[kill-buffer]): folded as TAB folds it.
The cursor, if it was in it, on its bar.  Its package told it's no longer
shown, its drawing to come dropped.  In its `kill-buffer-hook'."
  (when (timerp agent-workspace--extra-timer)
    (cancel-timer agent-workspace--extra-timer))
  (agent-workspace--extra-tell nil)
  (when-let* ((name agent-workspace--extra-name)
              (app (agent-workspace--app agent-workspace--extra-of))
              ((eq (agent-workspace--extra-open-in app) name))
              (project (agent-workspace--app-project app)))
    (remhash app agent-workspace--extra-opened)
    (agent-workspace--run-hook agent-workspace--layout-handlers 'agent-workspace-layout-functions project)
    (agent-workspace--view-killed app (agent-workspace--extra-bar-buffer project name))))

;; ====== ITS PACKAGE TOLD ======

(defun agent-workspace--extra-tell (shown)
  "The current buffer's package told its pane is SHOWN, or no longer.
Once each time that changes.  An error of its is said, not raised: the
stage goes on."
  (unless (eq (and shown t) agent-workspace--extra-shown)
    (setq agent-workspace--extra-shown (and shown t))
    (when-let* ((function (agent-workspace--extra-get agent-workspace--extra-name (if shown :shown :hidden))))
      (with-demoted-errors "Agent workspace: an extension's pane: %S"
        (funcall function agent-workspace--extra-of)))))

(defun agent-workspace--extra-made ()
  "Every extension's pane made, in any app."
  (seq-filter (lambda (buffer)
                (and (buffer-local-value 'agent-workspace--extra-of buffer)
                     (not (eq (buffer-local-value 'major-mode buffer) 'agent-workspace-bar-mode))))
              (mapcan (lambda (project) (copy-sequence (agent-workspace--app-buffers project)))
                      (hash-table-keys agent-workspace--apps))))

(defun agent-workspace--extra-sync (&rest _)
  "Each extension's package told if its pane came into a window, or left.
As the stage is laid out, and, while one is shown, in
`window-buffer-change-functions': its window may go without the stage
knowing (the app left, a workspace switched)."
  (let ((panes (agent-workspace--extra-made)))
    (dolist (pane panes)
      (with-current-buffer pane
        (agent-workspace--extra-tell (get-buffer-window pane t))))
    (if (seq-some (lambda (pane) (buffer-local-value 'agent-workspace--extra-shown pane)) panes)
        (add-hook 'window-buffer-change-functions #'agent-workspace--extra-sync)
      (remove-hook 'window-buffer-change-functions #'agent-workspace--extra-sync))))

;; ====== ITS LINE ======

(defun agent-workspace--extra-help (name)
  "What the pane NAME's line says on hover, where its parts say nothing."
  (format "%s: RET, TAB or a click opens it (%s anywhere in the app)"
          (agent-workspace--extra-get name :title) (agent-workspace--extra-get name :key)))

(defun agent-workspace--extra-line (name line width &optional open folded gutter)
  "The pane NAME's line, WIDTH columns, LINE its (LEFT . RIGHT).
OPEN: its pane's header line, tinted brighter; FOLDED: its bar, ▸.  GUTTER:
two blanks before its name, as the agents' names have with a favourite's
star among them.  \"▸ ▌M machines · 3 up            ⚠ atlas: disk 94% full\":
RIGHT cut to fit, left out with no room for 10 columns of it."
  (let* ((icon (agent-workspace--extra-get name :icon))
         (left (concat (if folded "▸" "▾") " "
                       ;; In the text's colour, as the pulse's: grey is an agent's that left.
                       (agent-workspace--avatar-box (concat (propertize "▌" 'face 'shadow)
                                                            (propertize icon 'face 'bold))
                                                    icon 'default)
                       " "
                       (if gutter "  " "")
                       (propertize (downcase (agent-workspace--extra-get name :title)) 'face 'bold)
                       (if (string-empty-p (or (car line) "")) ""
                         (concat (propertize " · " 'face 'agent-workspace-label) (car line)))))
         (room (- width (string-width left) 4))
         (right (if (and (cdr line) (>= room 10)) (agent-workspace--fit (cdr line) room) "")))
    (agent-ui-even-glyphs (agent-workspace--tint (agent-workspace--at-right left (concat right " ") width t)
                                                 'shadow (if open 0.3 0.14)))))

(defun agent-workspace--extra-line-of (name project width &optional open folded)
  "The pane NAME's line for PROJECT, WIDTH columns, as it is now.
See `agent-workspace--extra-line' (OPEN, FOLDED)."
  (agent-workspace--extra-line name (funcall (agent-workspace--extra-get name :line) project) width open folded
                               (and (fboundp 'agent-workspace--favourites)
                                    (agent-workspace--favourites project) t)))

(defun agent-workspace--extra-header-line ()
  "An extension's pane's header line: its line (in its window's width).
Made again once it's drawn again (`agent-workspace--extra-redraw')."
  (when-let* ((project agent-workspace--extra-of)
              (name agent-workspace--extra-name)
              (width (window-total-width)))
    (unless (eql (car agent-workspace--extra-header) width)
      (setq agent-workspace--extra-header
            (cons width (agent-workspace--percent-escaped
                         (agent-workspace--clickable (agent-workspace--extra-line-of name project width t)
                                                     agent-workspace-line-map t
                                                     (agent-workspace--extra-help name))))))
    (cdr agent-workspace--extra-header)))

;; ====== ITS PANE ======

(defun agent-workspace--extra-place (position)
  "POSITION's place in the current buffer: (LINE . COLUMN), from 0."
  (save-excursion
    (goto-char (min position (point-max)))
    (cons (count-lines (point-min) (line-beginning-position)) (- (point) (line-beginning-position)))))

(defun agent-workspace--extra-position (place)
  "The position of PLACE, (LINE . COLUMN), or the nearest there is."
  (save-excursion
    (goto-char (point-min))
    (forward-line (car place))
    (min (line-end-position) (+ (point) (cdr place)))))

(defun agent-workspace--extra-draw (buffer)
  "BUFFER, an extension's pane, drawn if a window shows it and it changed.
Its components, drawn by Agent UI in its window's width, a blank line
between them.  The cursor and the window's start stay on their line: a
bar that grew by a character moves neither."
  (with-current-buffer buffer
    (when-let* ((window (get-buffer-window buffer t)))
      (agent-workspace--in-drawing-frame
        (let* ((ctx (agent-workspace--pulse-context window))
               (components (funcall (agent-workspace--extra-get agent-workspace--extra-name :components)
                                    agent-workspace--extra-of ctx))
               (drawn (list (plist-get ctx :width) (plist-get ctx :graphic) components)))
          (unless (equal-including-properties drawn agent-workspace--extra-drawn)
            (let ((inhibit-read-only t)
                  (point (agent-workspace--extra-place (window-point window)))
                  (start (agent-workspace--extra-place (window-start window))))
              (erase-buffer)
              (insert "\n" (agent-ui-even-glyphs
                            (mapconcat (lambda (component) (agent-ui-render component ctx)) components "\n\n"))
                      "\n")
              (setq agent-workspace--extra-drawn drawn)
              (goto-char (agent-workspace--extra-position point))
              (set-window-start window (agent-workspace--extra-position start) t)
              (set-window-point window (point)))))))))

(defun agent-workspace--extra-redraw (app &optional name)
  "APP's extensions' panes (NAME's alone) drawn again where they're shown.
Their bars, and the open one with its header line."
  (when (agent-workspace--shown-p app)
    (dolist (window (window-list (agent-workspace--app-frame app) 'nomini))
      (let* ((buffer (window-buffer window))
             (its (buffer-local-value 'agent-workspace--extra-name buffer)))
        (when (and its (or (not name) (eq its name)) (alist-get its agent-workspace--extra-panes))
          (if (eq (buffer-local-value 'major-mode buffer) 'agent-workspace-bar-mode)
              (agent-workspace--bar-draw window)
            (with-current-buffer buffer
              (setq agent-workspace--extra-header nil))
            (agent-workspace--extra-draw buffer)
            (with-current-buffer buffer
              (force-mode-line-update))))))))

(defun agent-workspace-pane-changed (project name)
  "What PROJECT's pane NAME shows changed: drawn again in a moment.
Its bar too.  Nothing if its app isn't shown: it's drawn as it comes back."
  (when-let* ((app (agent-workspace--app project))
              ((not agent-workspace--closing))
              ((agent-workspace--shown-p app))
              ((memq name (agent-workspace--extra-on (agent-workspace--app-project app))))
              (pane (agent-workspace--extra-buffer project name)))
    (with-current-buffer pane
      (unless (timerp agent-workspace--extra-timer)
        (setq agent-workspace--extra-timer
              (run-at-time agent-workspace--extra-soon nil
                           (lambda ()
                             (when (buffer-live-p pane)
                               (with-current-buffer pane
                                 (setq agent-workspace--extra-timer nil))
                               (agent-workspace--extra-redraw app name)))))))))

(defun agent-workspace-pane-shown-p (project name)
  "Non-nil if a window shows PROJECT's pane NAME, open on its stage."
  (when-let* (((agent-workspace--app project))
              (pane (agent-workspace--extra-find project name nil)))
    (and (get-buffer-window pane t) t)))

;; ====== ON THE STAGE ======

(defun agent-workspace--extra-show (window name project open)
  "PROJECT's pane NAME in WINDOW, on its stage (`agent-workspace--stack').
OPEN: its pane, its line its header line; else its bar."
  (set-window-dedicated-p window nil)
  (set-window-parameter window 'agent-workspace-side nil)
  (set-window-display-table window nil)
  (dolist (parameter '(mode-line-format tab-line-format))
    (set-window-parameter window parameter 'none))
  (set-window-fringes window 0 0)
  (set-window-margins window 0 0)
  (if (not open)
      (progn (set-window-buffer window (agent-workspace--extra-bar-buffer project name))
             (set-window-parameter window 'header-line-format 'none)
             (agent-workspace--bar-draw window))
    (let ((buffer (agent-workspace--extra-buffer project name)))
      (set-window-buffer window buffer)
      (set-window-parameter window 'header-line-format '(:eval (agent-workspace--extra-header-line)))
      (with-current-buffer buffer
        (setq agent-workspace--extra-header nil))
      (agent-workspace--extra-draw buffer))))

(defun agent-workspace--extra-open (app name &optional go)
  "APP's pane NAME opened on its stage, every other pane folded.
The stage shown if something was in its place (the Activity panel full
size, the branches, an issue).  GO: the cursor in its pane."
  (let ((project (agent-workspace--app-project app)))
    (unless (alist-get name agent-workspace--extra-panes)
      (user-error "No pane named %s" name))
    (unless (memq name (agent-workspace--extra-on project))
      (user-error "No agent on the stage yet: c makes one, then %s opens" (agent-workspace--extra-get name :title)))
    (agent-workspace--fold-panels app)
    (puthash app name agent-workspace--extra-opened)
    (setf (agent-workspace--app-open app) nil)
    (agent-workspace--run-hook agent-workspace--layout-handlers 'agent-workspace-layout-functions project)
    (with-selected-frame (if (agent-workspace--shown-p app) (agent-workspace--app-frame app) (selected-frame))
      (if (eq (agent-workspace--app-view app) 'stage)
          (agent-workspace--retile app)
        (setf (agent-workspace--app-view app) 'stage)
        (agent-workspace-layout app))
      (agent-workspace--redraw app)
      (when-let* ((go)
                  (window (get-buffer-window (agent-workspace--extra-buffer project name))))
        (select-window window)))))

(defun agent-workspace--extra-toggle (app name)
  "APP's pane NAME opened (the cursor in it), or folded (all folded)."
  (if (not (eq (agent-workspace--extra-open-in app) name))
      (agent-workspace--extra-open app name (not (derived-mode-p 'agent-workspace-issues-mode)))
    (remhash app agent-workspace--extra-opened)
    (agent-workspace--run-hook agent-workspace--layout-handlers 'agent-workspace-layout-functions
                               (agent-workspace--app-project app))
    (agent-workspace--retile app)
    (when-let* ((window (get-buffer-window (agent-workspace--extra-bar-buffer (agent-workspace--app-project app) name))))
      (select-window window))))

(defun agent-workspace-pane-open (name)
  "Open the pane NAME on the stage of the app here, the cursor in it.
An extension's (`agent-workspace-pane-add'): its key's command calls this."
  (agent-workspace--extra-open (agent-workspace--here-or-error) name t))

;; ====== ADDED, REMOVED ======

(defun agent-workspace--extra-added (_name)
  "A pane added while the app is loaded: its keys bound, its bar there.
`agent-workspace-keys-bound-hook' run then: no file loads again to say so."
  (agent-workspace--extra-bind)
  (agent-workspace--pulse-relayout-all)
  (run-hooks 'agent-workspace-keys-bound-hook))

(defun agent-workspace--extra-removed (name pane)
  "PANE, named NAME, removed: its key unbound, its buffers killed, no bar."
  (agent-workspace--extra-unbind pane)
  (dolist (project (hash-table-keys agent-workspace--apps))
    (let ((app (agent-workspace--app project)))
      (when (eq (gethash app agent-workspace--extra-opened) name)
        (remhash app agent-workspace--extra-opened)))
    (dolist (bar '(nil t))
      (when-let* ((buffer (agent-workspace--extra-find project name bar)))
        ;; Its package told here: its :hidden is no longer known by its name.
        (when (buffer-local-value 'agent-workspace--extra-shown buffer)
          (funcall (or (plist-get pane :hidden) #'ignore) (agent-workspace--root project)))
        (kill-buffer buffer))))
  (agent-workspace--pulse-relayout-all))

(provide 'agent-workspace-extra-pane)

;;; agent-workspace-extra-pane.el ends here
