;;; org-conf.el --- Org mode config (straight.el version)  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Zhitao Gong

;; Author: Zhitao Gong <zhitaao.gong@gmail.com>
;; Keywords: internal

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

;; Org mode configuration using straight.el for package management.
;; Use with init2.el.

;;; Code:

;; Install org BEFORE loading other org-related packages.
;; This ensures the newer org is loaded before the built-in one.
(use-package org)

(defun me--init-org ()
  "Init orgmode."
  (turn-on-auto-fill)
  (org-num-mode)

  (defun me--org-show-context-advice (&rest ignore)
    (org-fold-show-context 'default))
  (advice-add 'ispell-highlight-spelling-error :before
              'me--org-show-context-advice)

  (make-local-variable 'ispell-skip-region-alist)
  (add-to-list 'ispell-skip-region-alist '(org-property-drawer-re))
  (add-to-list 'ispell-skip-region-alist '("~" "~"))
  (add-to-list 'ispell-skip-region-alist '("=" "="))
  (add-to-list 'ispell-skip-region-alist '("^#\\+BEGIN_SRC" . "^#\\+END_SRC")))

(defconst me--org-num-scale 0.85
  "Size of an `org-num' number relative to its heading.
The number inherits its level's `org-level-N' serif face (so it tracks
the heading's font and size) and is scaled by this factor -- just under
1.0 reads as a subtle prefix rather than competing with the heading.")

(defun me--org-num-zero-format (numbering)
  "Format `org-num' NUMBERING 0-indexed at every level.
Like `org-num-default-format' but the first heading of each level is
0 rather than 1.  `max' guards the empty counter a skipped level
leaves behind, so a stray `***' under a `*' shows 0 rather than -1.
In prose mode (`variable-pitch-mode' on) the number is rendered in the
heading serif at `me--org-num-scale' of the heading size so it matches;
otherwise it tracks the plain `org-level-N' face.  A `face' text
property here overrides `org-num-face'."
  (let* ((level (min (max (length numbering) 1) 8))
         (face (intern (format "org-level-%d" level)))
         (scale (cdr (assq face me--org-serif-heading-faces)))
         (str (concat (mapconcat (lambda (n) (number-to-string (max 0 (1- n))))
                                 numbering ".")
                      " ")))
    (propertize str 'face
                (if (and buffer-face-mode scale)
                    (list :family me--org-serif-heading-family
                          :height (me--org-serif-heading-height
                                   (* me--org-num-scale scale))
                          :inherit face)
                  (list :inherit face :height me--org-num-scale)))))

(use-package org
  :mode ("\\.org\\'" . org-mode)
  :custom
  ( org-adapt-indentation nil)
  ( org-agenda-tags-column 0)
  ( org-auto-align-tags nil)
  ( org-directory (file-name-as-directory (file-name-concat me-emacs-data-dir "notes")))
  ( org-display-remote-inline-images 'cache)
  ( org-ellipsis "…")
  ( org-export-backends '(ascii beamer html latex md))
  ( org-fold-catch-invisible-edits 'smart)
  ( org-hide-emphasis-markers t)
  ( org-hide-leading-stars nil)
  ( org-hide-macro-markers t)
  ( org-hierarchical-todo-statistics nil)
  ( org-image-actual-width nil)
  ( org-insert-heading-respect-content t)
  ( org-log-done 'time)
  ( org-modules '(ol-bbdb ol-bibtex ol-gnus org-clock org-tempo org-habit))
  ( org-num-format-function #'me--org-num-zero-format)
  ;; Numbers are styled per-level inside `me--org-num-zero-format' (its
  ;; `face' text property overrides this), so leave the global face nil.
  ( org-num-face nil)
  ( org-preview-latex-image-directory (file-name-as-directory (file-name-concat me-emacs-cache-dir "ltximg/")))
  ( org-special-ctrl-a/e t)
  ( org-src-preserve-indentation t)
  ( org-startup-folded 'content)
  ( org-startup-with-inline-images t)
  ( org-support-shift-select t)
  ( org-tags-column 0)
  ( org-time-stamp-custom-formats '("<%m/%d/%y %a>" . "<%Y-%m-%d %a %R %z>"))
  ( org-todo-keywords
   '((sequence "TODO(t!)" "NEXT(n)" "|" "DONE(d!)")
     (sequence "WAIT(w@/!)" "HOLD(h@/!)" "|" "KILL(k@)")))
  ( org-treat-S-cursor-todo-selection-as-state-change nil)
  ( org-treat-insert-todo-heading-as-state-change t)
  ( org-use-fast-tag-selection 'auto)
  ( org-use-fast-todo-selection t)

  :config
  (bind-keys :map org-mode-map
             ("C-J" . me/join-next-line)
             ("C-y" . me/org-yank))

  (add-hook 'org-mode-hook #'me--init-org)
  (define-key org-mode-map [remap fill-paragraph] #'org-fill-paragraph)
  (setopt org-format-latex-options (plist-put org-format-latex-options :scale 1.2))
  (define-key org-mode-map (kbd "C-c [") nil)
  (setf (alist-get "+" org-emphasis-alist) '((:strike-through "red"))))

(use-package org-capture
  :custom
  ( org-capture-templates
   `(
     ("l" "Log daily" plain
      (file+olp+datetree
       ,(file-name-concat me-emacs-data-dir
                          (format-time-string "time-machine/%Y.org")))
      "%?"
      :empty-lines 1
      :jump-to-captured t
      :tree-type week)

     ("t" "TODO" entry
      (file+headline
       ,(file-name-concat (format-time-string "%Y") "inbox") "Refile Me")
      (file "capture/todo.org")
      :empty-lines 1
      :jump-to-captured t)
     )))

(use-package org-appear
  :custom
  ( org-appear-autolinks t)
  :hook (org-mode . org-appear-mode))

(use-package org-refile
  :custom
  ( org-refile-targets '((org-agenda-files :maxlevel . 4)))
  ( org-refile-use-outline-path 'file)
  ( org-outline-path-complete-in-steps nil))

(defun me--org-skip-subtree-if-habit ()
  "Skip an agenda entry if it has a STYLE property equal to \"habit\"."
  (let ((subtree-end (save-excursion (org-end-of-subtree t))))
    (if (string= (org-entry-get nil "STYLE") "habit")
        subtree-end
      nil)))

(defun me--org-skip-subtree-if-priority (priority)
  "Skip an agenda subtree if it has a priority of PRIORITY.

PRIORITY may be one of the characters ?A, ?B, or ?C."
  (let ((subtree-end (save-excursion (org-end-of-subtree t)))
        (pri-value (* 1000 (- org-lowest-priority priority)))
        (pri-current (org-get-priority (thing-at-point 'line t))))
    (if (= pri-value pri-current)
        subtree-end
      nil)))

(use-package org-modern
  :custom
  ;; No decorative glyph before headings (`org-modern-star' nil).  Leave
  ;; star hiding to org itself (`org-hide-leading-stars', set on `org'):
  ;; org-modern's `hide-stars t' makes the fold-handle star invisible too,
  ;; which breaks visibility cycling.
  (org-modern-star nil)
  (org-modern-hide-stars nil)
  ;; Don't prettify list bullets by default -- raw `-'/`+' outside prose
  ;; mode.  Prose mode sets a buffer-local `org-modern-list' (central dots;
  ;; see `me--org-prose-list-bullets') on top of this.
  (org-modern-list nil)
  :config
  (global-org-modern-mode))

;;; ** Readable prose: variable-pitch body, fixed-pitch code

;; `variable-pitch-mode' (enabled in `me--init-org') renders prose in a
;; proportional font.  The faces below are forced back to `fixed-pitch'
;; so code blocks, tables, drawers and org-modern's pills keep their
;; monospaced alignment.  This replaces the unmaintained mixed-pitch
;; package, which did nothing more than curate this list against the
;; core faces.

(defconst me--org-fixed-pitch-faces
  '(org-block org-block-begin-line org-block-end-line
    org-code org-verbatim org-table org-formula
    org-meta-line org-document-info-keyword org-special-keyword
    org-drawer org-property-value org-date org-tag org-checkbox
    ;; org-modern decorations that must stay monospaced to align.
    org-modern-label org-modern-tag org-modern-done
    org-modern-date-active org-modern-date-inactive
    org-modern-time-active org-modern-time-inactive
    org-modern-block-name org-modern-horizontal-rule)
  "Org faces kept in a fixed-pitch font under `variable-pitch-mode'.")

(defun me--org-apply-fixed-pitch (&rest _)
  "Make `me--org-fixed-pitch-faces' inherit `fixed-pitch'.
`fixed-pitch' is appended to each face's existing inheritance so the
face's own colours survive.  Run on `enable-theme-functions' as well as
at load, since a theme switch resets inheritance to the face default."
  (dolist (face me--org-fixed-pitch-faces)
    (when (facep face)
      (let* ((cur (face-attribute face :inherit nil))
             (lst (cond ((eq cur 'unspecified) nil)
                        ((listp cur) cur)
                        (t (list cur)))))
        (unless (memq 'fixed-pitch lst)
          (set-face-attribute face nil
                              :inherit (append lst '(fixed-pitch))))))))

(with-eval-after-load 'org-modern (me--org-apply-fixed-pitch))
(add-hook 'enable-theme-functions #'me--org-apply-fixed-pitch)

;;; ** Serif display headings (Tiempos-Headline look), coupled to prose mode

;; Claude's artifact view pairs an elegant display serif on titles/headings
;; with a grotesque sans body.  The body sans comes from the `variable-pitch'
;; face (Inter; see `me/reset-font-size' in init.el), applied per-buffer by
;; `variable-pitch-mode'.  To keep the two in sync -- so turning prose mode
;; off reverts titles to the plain theme faces as well -- the heading serif
;; is a *buffer-local* face remap toggled alongside `variable-pitch-mode'
;; (see `me--org-sync-prose-mode'), not a global face override.

(defconst me--org-serif-heading-family "Source Serif 4"
  "Display serif for org titles/headlines -- a free stand-in for Tiempos.
Downloaded under ~/.local/share/fonts/claude-serif.  Swap for
\"Newsreader\" or \"Literata\" (also installed there), or \"Noto Serif
Display\" / \"PT Serif\" for a different feel.")

(defconst me--org-serif-heading-faces
  '((org-document-title . 2.4)
    (org-level-1 . 1.7)
    (org-level-2 . 1.45)
    (org-level-3 . 1.25)
    (org-level-4 . 1.1)
    (org-level-5 . 1.0)
    (org-level-6 . 1.0)
    (org-level-7 . 1.0)
    (org-level-8 . 1.0))
  "Alist of (FACE . SCALE) for serif headlines.
SCALE multiplies `me-variable-pitch-font-height' into an absolute size,
so the title reads large and headings taper down like a Claude artifact.")

(defun me--org-serif-heading-height (scale)
  "Absolute face `:height' for a heading SCALE.
An integer (absolute) height so the buffer-local remap replaces -- rather
than compounds with -- each face's theme height."
  (round (* me-variable-pitch-font-height scale)))

(defvar-local me--org-heading-remap-cookies nil
  "Active `face-remap' cookies for serif headings in this buffer.")

(defun me--org-serif-headings-on ()
  "Remap org titles/headlines to the display serif in this buffer."
  (me--org-serif-headings-off)
  (pcase-dolist (`(,face . ,scale) me--org-serif-heading-faces)
    (push (face-remap-add-relative
           face :family me--org-serif-heading-family
           :height (me--org-serif-heading-height scale))
          me--org-heading-remap-cookies)))

(defun me--org-serif-headings-off ()
  "Remove the serif heading remaps in this buffer."
  (mapc #'face-remap-remove-relative me--org-heading-remap-cookies)
  (setq me--org-heading-remap-cookies nil))

(defconst me--org-prose-list-bullets '((?- . "•") (?+ . "◦") (?* . "•"))
  "`org-modern-list' bullets used in prose mode.
`-' renders as a filled central dot and `+' as a hollow one.  org-modern
styles by bullet character, not nesting depth, so a hollow sub-bullet
means literally typing `+'.")

(defun me--org-modern-refresh ()
  "Rebuild org-modern's font-lock keywords from the current settings.
org-modern reads `org-modern-list' when the mode is enabled, so a toggle
is needed to pick up a buffer-local change."
  (when (bound-and-true-p org-modern-mode)
    (org-modern-mode -1)
    (org-modern-mode 1)))

(defun me--org-sync-prose-mode (&rest _)
  "Couple prose-mode styling to `variable-pitch-mode' in org buffers.
Added as `:after' advice on `variable-pitch-mode'; acts only in org
buffers.  When prose mode turns on it applies the buffer-local serif
heading remap, a narrow bar cursor, dot list bullets, no over-width
whitespace highlight, and Google-Docs-like soft wrapping at
`me--org-prose-width' (auto-fill off, `writeroom-mode' centers the column);
when it turns off it reverts to the plain faces, a block cursor, default
bullets, the `lines-tail' whitespace highlight, the default writeroom
width, and hard auto-fill.  Also refreshes org-num so its numbers re-read
the new state."
  (when (derived-mode-p 'org-mode)
    (cond
     (buffer-face-mode
      (me--org-serif-headings-on)
      (setq-local org-modern-list me--org-prose-list-bullets)
      (setq-local whitespace-style
                  (remq 'lines (remq 'lines-tail
                                     (default-value 'whitespace-style))))
      (auto-fill-mode -1)
      (visual-line-mode 1)
      (me--org-prose-width-apply))
     (t
      (me--org-serif-headings-off)
      (kill-local-variable 'org-modern-list)
      (kill-local-variable 'whitespace-style)
      (visual-line-mode -1)
      (auto-fill-mode 1)
      (kill-local-variable 'writeroom-width)
      (me--org-prose-width-refresh)))
    (setq-local cursor-type (if buffer-face-mode '(bar . 2) 'box))
    (me--org-modern-refresh)
    (when (bound-and-true-p whitespace-mode)
      (whitespace-mode -1) (whitespace-mode 1))
    (when (bound-and-true-p org-num-mode)
      (org-num-mode -1) (org-num-mode 1))))

(advice-add 'variable-pitch-mode :after #'me--org-sync-prose-mode)

;;; ** Prose page width (Google-Docs-like narrow / medium / wide)

;; Centering/margins are handled by `writeroom-mode' (globally on; see
;; init.el), which is itself built on `visual-fill-column'.  So the prose
;; width simply sets the buffer-local `writeroom-width'; writeroom centers
;; that column in the frame and the leftover frame space is the margin.  We
;; never enable `visual-fill-column-mode' ourselves -- that would fight
;; writeroom for the window margins.

(defconst me--org-prose-widths '((narrow . 80) (medium . 100) (wide . 120))
  "Prose page widths like Google Docs' narrow/medium/wide.
Each becomes `writeroom-width', a *visual* width in units of the default
(monospace) character; writeroom centers that column in the frame and the
space beyond it on each side is the margin.  The proportional body font
(Inter) packs more characters into that width, so these aim for roughly
72 / 90 / 110 *visible* characters, not that many columns.  Fine-tune live
with `writeroom-decrease-width' / `writeroom-increase-width'.")

(defvar me--org-prose-width 'medium
  "Current prose page-width key; a car of `me--org-prose-widths'.")

(defun me--org-prose-width-refresh ()
  "Re-center the writing area for the current `writeroom-width'.
`writeroom-adjust-width' with no argument recomputes the width from
`writeroom-width' and re-adjusts the window -- no full mode toggle."
  (when (and (bound-and-true-p writeroom-mode)
             (fboundp 'writeroom-adjust-width))
    (writeroom-adjust-width nil)))

(defun me--org-prose-width-apply ()
  "Set `writeroom-width' from `me--org-prose-width' and re-center."
  (setq-local writeroom-width
              (alist-get me--org-prose-width me--org-prose-widths))
  (me--org-prose-width-refresh))

(defun me/org-prose-width (width)
  "Set the prose page WIDTH (narrow, medium, or wide), like Google Docs.
Drives `writeroom-width'; most visible in prose mode (`variable-pitch-mode')."
  (interactive
   (list (intern (completing-read "Prose width: "
                                  (mapcar #'car me--org-prose-widths)
                                  nil t nil nil
                                  (symbol-name me--org-prose-width)))))
  (setq me--org-prose-width width)
  (me--org-prose-width-apply))

;;; ** Time related

(use-package org-habit
  :custom
  ( org-habit-following-days 1)
  ( org-habit-graph-column   100)
  ( org-habit-preceding-days 28))

(use-package org-clock
  :custom
  (org-clock-history-length 32)
  (org-clock-idle-time 10)
  (org-clock-in-resume t)
  (org-clock-into-drawer t)
  (org-clock-mode-line-total 'today)
  (org-clock-persist t)
  (org-clock-persist-file
   (file-name-concat me-emacs-cache-dir "org-clock-save.el"))
  (org-clock-sound "~/.local/share/sounds/casio-hour-chime.wav")
  (org-log-into-drawer t)

  :config
  (org-clock-persistence-insinuate))

(use-package org-timer
  :custom
  (org-timer-default-timer "0:25")
  (org-timer-display 'both))

(use-package appt
  :config
  (appt-activate 1)
  (add-hook 'org-finalize-agenda-hook 'org-agenda-to-appt))

;;; ** Agenda

(use-package org-agenda
  :custom
  (org-agenda-clockreport-parameter-plist
   '(:link t :maxlevel 2 :compact t :formula % :fileskip0 t :stepskip0 t))
  (org-agenda-columns-add-appointments-to-effort-sum t)
  (org-agenda-compact-blocks nil)
  (org-agenda-dim-blocked-tasks t)
  (org-agenda-files (file-name-concat org-directory
                                      (format-time-string "%Y") "agenda"))
  (org-agenda-include-diary nil)
  (org-agenda-prefix-format
   '((agenda   . " %-20:(me-org-agenda-category 20)%-13t%-20 s")
     (timeline . "  % s")
     (todo     . " %-20:(me-org-agenda-category 20)")
     (tags     . " %-20:(me-org-agenda-category 20)")
     (search   . " %-20:(me-org-agenda-category 20)")))
  (org-agenda-remove-tags t)
  (org-agenda-show-all-dates t)
  (org-agenda-skip-scheduled-if-deadline-is-shown 'not-today)
  (org-agenda-sorting-strategy
   '(( agenda habit-down time-up priority-down user-defined-down
       category-keep)
     ((todo priority-down category-keep))
     ((tags priority-down category-keep))
     (search category-keep)))
  (org-agenda-span 'day)
  (org-agenda-start-with-log-mode nil)
  (org-agenda-tags-column -130)

  :config
  (defun me--init-org-agenda ()
    (setq-local writeroom-width 150)
    (hl-line-mode))
  (add-hook 'org-agenda-mode-hook #'me--init-org-agenda)

  (setcar org-agenda-time-grid '(daily today))

  (advice-add 'org-agenda-goto :after
              (lambda (&rest args)
                (org-narrow-to-subtree)))

  (defun me--org-agenda-cmp-user-defined (a b)
    "Compare the todo states of strings A and B."
    (let* ((todo-priority '(("NEXT" . 6)
                            ("TODO" . 5)
                            ("WAIT" . 4)
                            ("HOLD" . 3)
                            ("DONE" . 2)
                            ("KILL" . 1)))
           (ma (or (get-text-property 1 'org-marker a)
                   (get-text-property 1 'org-hd-marker a)))
           (mb (or (get-text-property 1 'org-marker b)
                   (get-text-property 1 'org-hd-marker b)))
           (fa (and ma (marker-buffer ma)))
           (fb (and mb (marker-buffer mb)))
           (ta (or (get-text-property 1 'todo-state a) "KILL"))
           (tb (or (get-text-property 1 'todo-state b) "KILL"))
           (la (cdr (assoc ta todo-priority)))
           (lb (cdr (assoc tb todo-priority))))
      (cond ((< la lb) -1)
            ((< lb la) +1))))

  (setopt org-agenda-cmp-user-defined #'me--org-agenda-cmp-user-defined)
  (setopt org-agenda-custom-commands
        '(("d" "Daily agenda and all TODOs"
           ((agenda "" ((org-agenda-span 'day)))
            (tags "+PRIORITY=\"A\""
                  ((org-agenda-skip-function
                    '(org-agenda-skip-entry-if 'todo 'done))
                   (org-agenda-overriding-header
                    "High-priority unfinished tasks")))
            (alltodo ""
                     ((org-agenda-skip-function
                       '(or (me--org-skip-subtree-if-habit)
                            (me--org-skip-subtree-if-priority ?A)
                            (org-agenda-skip-if nil '(scheduled deadline))))
                      (org-agenda-overriding-header
                       "ALL normal priority tasks:"))))
           ((org-agenda-compact-blocks nil))))))


;;; ** Roam notes as agenda sources

;; Notes live in `org-roam-directory'.  Any note that contains an active
;; (not-done) TODO is automatically tagged "project" on find-file/save,
;; and the agenda is rebuilt from the curated index plus those notes --
;; so TODOs can live inside notes without the agenda scanning thousands
;; of files.  Adapted from d12frosted's task-management-with-roam series.

(defun me-org-agenda-curated-index ()
  "Return the current year's curated agenda index file.
Mirrors the load-time value of `org-agenda-files' above."
  (file-name-concat org-directory (format-time-string "%Y") "agenda"))

(defun me-org-agenda-category (&optional width)
  "Return a display category for the agenda item at point.
Set a short label per note with a #+category keyword (or a subtree
:CATEGORY: property).  When none is set, `org-get-category' falls back to
the timestamped file name, so strip a leading org-roam timestamp for a
tidy default (e.g. 20260810090346-raas -> raas).  Truncate/pad to WIDTH
columns when it is a number."
  (let* ((result
          ;; Synthetic agenda entries (time grid, diary) are formatted in the
          ;; *Org Agenda* buffer with no source file; org-mode lookups warn
          ;; there, so only compute a category for real org buffers.
          (if (derived-mode-p 'org-mode)
              (let* ((file (and buffer-file-name
                                (file-name-sans-extension
                                 (file-name-nondirectory buffer-file-name))))
                     (category (org-get-category)))
                (if (and file (string-equal category file))
                    (replace-regexp-in-string "\\`[0-9]\\{12,14\\}-" "" file)
                  category))
            "")))
    (if (numberp width)
        (truncate-string-to-width result width 0 ?\s "…")
      result)))

(defun me-org-roam-project-p ()
  "Return non-nil if the current buffer holds any not-done TODO entry."
  (org-element-map (org-element-parse-buffer 'headline) 'headline
    (lambda (h) (eq (org-element-property :todo-type h) 'todo))
    nil 'first-match))

(defun me--org-roam-file-p ()
  "Return non-nil when the buffer visits a file under `org-roam-directory'.
Returns nil when org-roam has not been loaded yet (the variable is unbound),
so the find-file/save hooks stay inert until roam is actually in use."
  (and (bound-and-true-p org-roam-directory)
       (buffer-file-name)
       (string-prefix-p
        (expand-file-name (file-name-as-directory org-roam-directory))
        (expand-file-name (buffer-file-name)))))

(defun me--org-filetags ()
  "Return the buffer's #+filetags as a list of strings.
Accepts both colon- (:a:b:) and space-separated values."
  (org-with-wide-buffer
   (goto-char (point-min))
   (let ((case-fold-search t) (tags '()))
     (while (re-search-forward "^#\\+filetags:\\s-*\\(.*\\)$" nil t)
       (setq tags (nconc tags (split-string (match-string-no-properties 1)
                                            "[ \t:]+" t))))
     tags)))

(defun me--org-set-filetags (tags)
  "Rewrite the buffer's #+filetags line to TAGS, canonical colon form."
  (org-with-wide-buffer
   (goto-char (point-min))
   (let ((case-fold-search t)
         (value (and tags (concat ":" (string-join tags ":") ":"))))
     (cond
      ((re-search-forward "^#\\+filetags:.*$" nil t)
       (if value
           (replace-match (concat "#+filetags: " value) t t)
         (delete-region (line-beginning-position)
                        (min (point-max) (1+ (line-end-position))))))
      (value
       (goto-char (point-min))
       (if (re-search-forward "^#\\+title:.*$" nil t)
           (progn (end-of-line) (insert "\n#+filetags: " value))
         (insert "#+filetags: " value "\n")))))))

(defun me-org-roam-project-update-tag ()
  "Add or remove the \"project\" filetag on the current roam note.
A note is a project when it holds at least one not-done TODO.  Rewrites
the buffer only when the tag set actually changes."
  (when (and (not (active-minibuffer-window))
             (derived-mode-p 'org-mode)
             (me--org-roam-file-p))
    (let* ((tags (me--org-filetags))
           (new-tags (if (me-org-roam-project-p)
                         (seq-uniq (cons "project" tags))
                       (remove "project" tags))))
      (unless (equal (sort (copy-sequence tags) #'string-lessp)
                     (sort (copy-sequence new-tags) #'string-lessp))
        (me--org-set-filetags new-tags)))))

(add-hook 'find-file-hook   #'me-org-roam-project-update-tag)
(add-hook 'before-save-hook #'me-org-roam-project-update-tag)

(defun me-org-roam-project-files ()
  "Return note files that currently carry the \"project\" filetag."
  (when (fboundp 'org-roam-db-query)
    (seq-uniq
     (seq-map #'car
              (org-roam-db-query
               [:select [nodes:file]
                :from tags
                :left-join nodes :on (= tags:node-id nodes:id)
                :where (like tag (quote "%\"project\"%"))])))))

(defvar me-org-agenda-exclude-regexp
  (rx "/old/")
  "Files whose absolute name matches are kept out of `org-agenda-files'.")

(defun me-org-agenda-files-update (&rest _)
  "Rebuild `org-agenda-files' from curated files plus roam project notes.
Files matching `me-org-agenda-exclude-regexp' are dropped."
  (setq org-agenda-files
        (seq-remove
         (lambda (f) (string-match-p me-org-agenda-exclude-regexp
                                     (expand-file-name f)))
         (seq-uniq
          (append
           ;; Expand the curated index file through org's own reader.
           (let ((org-agenda-files (me-org-agenda-curated-index)))
             (ignore-errors (org-agenda-files t)))
           (me-org-roam-project-files))))))

(advice-add 'org-agenda    :before #'me-org-agenda-files-update)
(advice-add 'org-todo-list :before #'me-org-agenda-files-update)


;;; ** Presentation

(defun me--org-present-prepare-slide (buffer-name heading)
  ;; Show only top-level headlines
  (org-overview)

  ;; Unfold the current entry
  (org-show-entry)

  ;; Show only direct subheadings of the slide but don't expand them
  (org-show-children))

(defun me--org-present-start ()
  ;; Need this to remove the face remap.
  (setq-local me--org-present-cookies '())

  (dolist (face '((default . 1.3)
                  (header-line . 3.0)
                  (org-block . 0.95)
                  (org-block-begin-line . 0.55)
                  (org-code . 1.3)
                  (org-document-title . 2.25)
                  (org-level-1 . 2.05)
                  (org-level-2 . 1.85)
                  (org-level-3 . 1.7)
                  (org-verbatim . 1.3)))
    (add-to-list 'me--org-present-cookies
                 (face-remap-add-relative (car face) :height (cdr face))))

  ;; Distraction-free: hide mode line, disable writeroom, use centered layout
  (writeroom-mode -1)
  (setq-local me--org-present-saved-mode-line mode-line-format)
  (setq-local mode-line-format nil)
  (setq-local header-line-format " ")

  ;; Hide org markup for clean slide appearance
  (setq-local org-hide-emphasis-markers t)
  (org-present-hide-cursor)
  (org-present-read-only)

  ;; Display inline images automatically
  (org-display-inline-images)

  (setq-local visual-fill-column-width 90)
  (setq-local visual-fill-column-center-text t)
  (visual-fill-column-mode 1)
  (variable-pitch-mode 1)
  (org-appear-mode -1))

(defun me--org-present-end ()
  ;; Reset font customizations
  (when (boundp 'me--org-present-cookies)
      (dolist (cookie me--org-present-cookies)
        (face-remap-remove-relative cookie))
      (makunbound 'me--org-present-cookies))

  ;; Restore UI
  (setq-local header-line-format nil)
  (setq-local mode-line-format me--org-present-saved-mode-line)
  (setq-local org-hide-emphasis-markers nil)
  (org-present-show-cursor)
  (org-present-read-write)

  (visual-fill-column-mode -1)
  (variable-pitch-mode -1)
  (org-remove-inline-images)
  (org-appear-mode 1)
  (writeroom-mode 1))

;(add-hook 'org-present-after-navigate-functions #'me--org-present-prepare-slide)
;(add-hook 'org-present-mode-hook #'me--org-present-start)
;(add-hook 'org-present-mode-quit-hook #'me--org-present-end)

;;; ** Export

(use-package ox
  :custom
  (org-export-global-macros
   '(("tex" . "@@latex:$1@@")
     ("html" . "@@html:$1@@"))))

(use-package org-contrib)

(use-package ox-extra
  :after org-contrib
  :config (ox-extras-activate '(ignore-headlines)))

;;; *** HTML

(use-package ox-html
  :custom
  (org-html-allow-name-attribute-in-anchors t)
  (org-html-doctype "html5")
  (org-html-head-include-default-style nil)
  (org-html-head-include-scripts nil)
  (org-html-html5-fancy t)
  (org-html-htmlize-output-type 'css)
  (org-html-postamble t)
  (org-html-postamble-format
   '(("en" "<a class=\"author\"
           href=\"http://gongzhitaao.org\">%a</a> / <span
           class=\"date\">%T</span><span class=\"creator\">%c</span>"))))

;;; *** LaTeX

(use-package ox-bibtex
  :after org-contrib)

(use-package ox-latex
  :custom
  (org-latex-caption-above nil)
  (org-latex-hyperref-template "\\hypersetup{
      pdfauthor={%a},
      pdftitle={%t},
      pdfkeywords={%k},
      pdfsubject={%d},
      pdfcreator={%c},
      pdflang={%L},
      bookmarks=true,
      unicode=true,
      pdftoolbar=true,
      pdfmenubar=true,
      pdffitwindow=false,
      pdfstartview={FitH},
      pdfnewwindow=true,
      colorlinks=true,
      linkcolor=Maroon,
      citecolor=ForestGreen,
      filecolor=Mulberry,
      urlcolor=MidnightBlue}\n")
  (org-latex-pdf-process
   `(,(concat "PDFLATEX=%latex texi2dvi"
              " --shell-escape --pdf --tidy --verbose --batch %f")))
  (org-latex-prefer-user-labels t)
  (org-latex-src-block-backend 'minted)

  :config
  (add-to-list 'org-latex-packages-alist '("dvipsnames,svgnames,x11names,hyperref" "xcolor"))
  (add-to-list 'org-latex-packages-alist '("" "minted"))
  (add-to-list 'org-latex-packages-alist '("" "geometry"))

  (add-to-list 'org-latex-classes
               '("ctexart"
                 "\\documentclass[11pt]{ctexart} [NO-DEFAULT-PACKAGES] [NO-PACKAGES] [EXTRA]"
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                 ("\\paragraph{%s}" . "\\paragraph*{%s}")
                 ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))

  (add-to-list 'org-latex-classes
               '("IEEEtran"
                 "\\documentclass{IEEEtran} [NO-PACKAGES]"
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                 ("\\paragraph{%s}" . "\\paragraph*{%s}")
                 ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))

  (add-to-list 'org-latex-classes
               '("authesis"
                 "\\documentclass{report}"
                 ("\\chapter{%s}" . "\\chapter*{%s}")
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}"))))

(use-package ox-beamer
  :config
  (add-to-list 'org-beamer-environments-extra '("only" "o" "\\only%a{" "}"))
  (add-to-list 'org-beamer-environments-extra '("onlyenv" "O" "\\begin{onlyenv}%a" "\\end{onlyenv}"))
  (add-to-list 'org-beamer-environments-extra '("action" "A" "\\action%a{" "}")))

;; https://www.reddit.com/r/orgmode/comments/7u2n0h/tip_for_defining_latex_macros_for_use_in_both/
(use-package org-src
  :config
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((dot . t)))

  (add-to-list 'org-src-lang-modes '("latex-macro" . LaTeX))

  (defvar org-babel-default-header-args:latex-macro
    '((:results . "raw")
      (:exports . "results")))

  (defun me--prefix-all-lines (pre body)
    (with-temp-buffer
      (insert body)
      (string-insert-rectangle (point-min) (point-max) pre)
      (buffer-string)))

  (defun org-babel-execute:latex-macro (body _params)
    (concat
     (me--prefix-all-lines "#+LATEX_HEADER: " body)
     "\n#+HTML_HEAD_EXTRA: <div style=\"display: none\"> \\(\n"
     (me--prefix-all-lines "#+HTML_HEAD_EXTRA: " body)
     "\n#+HTML_HEAD_EXTRA: \\)</div>\n")))

;; Helper functions
;; -----------------------------------------------------------------------------

(use-package org-id)

(defun me--clean-up-heading (heading)
  "Clean up HEADING text."
  (replace-regexp-in-string "[^[:alpha:][:digit:][:space:]_-]" ""
                            (downcase heading)))

(defun me--preprocess-heading (heading sep)
  "Preprocessing on HEADING with SEP as separator."
  (let* ((words (split-string (me--clean-up-heading heading)))
         (words2 (seq-take words 2)))
    (replace-regexp-in-string "\\s-+" sep (mapconcat 'identity words2 " "))))

(defun me--org-id-from-heading (heading &optional level sep uniq)
  "Format HEADING to use as custom ID and return it.

LEVEL is provided, the level of heading is prefixed.  This
function normalize HEADING by replacing spaces with SEP.  SEP is
the separator used to glue different parts.  if UNIQ, append a 5
digit hash ID."
  (let ((sep (or sep "-")))
    (concat (when org-id-prefix (format "%s%s" org-id-prefix sep))
            (when level (format "h%d%s" level sep))
            (me--preprocess-heading heading sep)
            (when uniq (concat sep (substring (org-id-new) 0 5))))))

(defun me--org-id-hash (s &optional length)
  "Generate a unique string hash for S, truncated at LENGTH."
  (let ((length (or length 5))
        (hash (secure-hash 'sha1 s)))
    (substring-no-properties hash nil length)))

(defun me/org-custom-id-get (&optional pom create uniq)
  "Get the CUSTOM_ID property of the entry at point-or-marker POM.

If POM is nil, refer to the entry at point.  If the entry does
not have an CUSTOM_ID, the function returns nil.  However, when
CREATE is non nil, create a CUSTOM_ID if none is present already.
PREFIX will be passed through to `org-id-new'.  Append a 5-digit
hash if UNIQ is non nil.  In any case, the CUSTOM_ID of the entry
is returned."
  (interactive)
  (org-with-point-at pom
    (let ((id (if create nil
                (org-entry-get nil "CUSTOM_ID"))))
      (cond
       ((and id (stringp id) (string-match "\\S-" id))
        id)
       (t
        (setq id (me--org-id-from-heading (org-get-heading t t t t)
                                          (org-current-level)
                                          "-"
                                          uniq))
        (org-entry-put pom "CUSTOM_ID" id)
        (org-id-add-location id (buffer-file-name (buffer-base-buffer)))
        id)))))

(defun me/org-custom-id-get-create (&optional force)
  "Create an ID w/o a suffix for the current entry and return it.

If the entry already has an ID, just return it.  With optional
argument FORCE, force the creation of a new ID."
  (interactive "P")
  (when (derived-mode-p 'org-mode)
    (me/org-custom-id-get (point) force)))

(defun me/org-custom-id-get-create-hash (&optional force)
  "Create an ID w/o a suffix for the current entry and return it.

If the entry already has an ID, just return it.  With optional
argument FORCE, force the creation of a new ID."
  (interactive "P")
  (when (derived-mode-p 'org-mode)
    (me/org-custom-id-get (point) force 'uniq)))

(defun me/org-custom-id-get-create-all (&optional force)
  "Create custom ID for every heading.  Overwrite current if FORCE."
  (interactive "P")
  (when (derived-mode-p 'org-mode)
    (when force
      (org-entry-put (point) "CUSTOM_ID" nil))
    (let ((me--org-custom-id-get-wrapper
           (if force
               (lambda ()
                 (org-entry-put (point) "CUSTOM_ID" nil)
                 (me/org-custom-id-get (point) 'create))
             (lambda () (me/org-custom-id-get (point) 'create)))))
      (org-map-entries me--org-custom-id-get-wrapper))))

(defun me/org-custom-id-get-create-hash-all (&optional force)
  "Create custom ID for every heading.  Overwrite current if FORCE."
  (interactive "P")
  (when (derived-mode-p 'org-mode)
    (when force
      (org-entry-put (point) "CUSTOM_ID" nil))
    (let ((me--org-custom-id-get-wrapper
           (lambda () (me/org-custom-id-get (point) force 'uniq))))
      (org-map-entries me--org-custom-id-get-wrapper))))

;;; ** Clipboard image paste

(defun me--org-get-clipboard-image ()
  "Check if clipboard contains an image.
Returns one of:
  (:data TYPE DATA) — raw image data from clipboard
  (:file PATH)      — path to an image file from clipboard URI
  nil               — no image found."
  (let ((types '(png jpeg jpg gif bmp)))
    (catch 'found
      ;; Check for raw image data.
      (dolist (type types)
        (condition-case nil
            (let ((data (gui-get-selection 'CLIPBOARD (intern (format "image/%s" type)))))
              (when data
                (throw 'found (list :data type data))))
          (error nil)))
      ;; Check for file URI pointing to an image.
      (let ((uri (condition-case nil
                     (gui-get-selection 'CLIPBOARD 'text/uri-list)
                   (error nil))))
        (when (and uri (stringp uri))
          (let* ((line (car (split-string uri "\n" t)))
                 (path (when (string-prefix-p "file://" line)
                         (decode-coding-string
                         (url-unhex-string (substring line 7))
                         'utf-8))))
            (when (and path
                       (file-exists-p path)
                       (string-match-p "\\.\\(png\\|jpe?g\\|gif\\|bmp\\)\\'" path))
              (throw 'found (list :file path))))))
      nil)))

(defun me--org-next-available-image-number (directory)
  "Find the next available image number in DIRECTORY."
  (let ((n 0))
    (while (directory-files directory nil (format "^img%d\\." n))
      (setq n (1+ n)))
    n))

(defun me--org-image-extension-for-type (type)
  "Return the file extension for image TYPE."
  (pcase type
    ('png "png")
    ((or 'jpeg 'jpg) "jpg")
    ('gif "gif")
    ('bmp "bmp")
    (_ "png")))

(defun me/org-yank ()
  "Yank text or, if clipboard contains an image, save it and insert a link.
Creates a directory named after the current file's basename and saves
the image there with an auto-incrementing name."
  (interactive)
  (let ((image (me--org-get-clipboard-image)))
    (if (not image)
        (yank)
      (let* ((buffer-file (or (buffer-file-name)
                              (user-error "Buffer is not visiting a file")))
             (default-directory (file-name-directory buffer-file))
             (base-name (file-name-sans-extension
                         (file-name-nondirectory buffer-file)))
             (assets-dir (expand-file-name base-name default-directory))
             (_ (unless (file-exists-p assets-dir)
                  (make-directory assets-dir t)))
             (next-num (me--org-next-available-image-number assets-dir))
             (ext (pcase (car image)
                    (:data (me--org-image-extension-for-type (cadr image)))
                    (:file (file-name-extension (cadr image)))))
             (default-name (format "img%d.%s" next-num ext))
             (image-name (read-string
                          (format "Image name (default: %s): " default-name)
                          nil nil default-name))
             (image-path (expand-file-name image-name assets-dir)))
        (pcase (car image)
          (:data (with-temp-file image-path
                   (set-buffer-multibyte nil)
                   (insert (caddr image))))
          (:file (copy-file (cadr image) image-path t)))
        (insert (format "[[file:%s]]" image-path))
        (org-redisplay-inline-images)
        (message "Image saved to %s" image-path)))))

;; Snap repeating tasks to a calendar boundary instead of shifting by a
;; fixed interval.  A stock repeater cookie (`+1m', `++1m', `.+1m', ...)
;; is only needed to fire the repeat machinery; its prefix and count are
;; irrelevant.  Opt in per entry with the property REPEAT_SNAP = t, then
;; the SCHEDULED date snaps to the start of the cookie's unit, advanced
;; by the cookie's count:
;;
;;   .+1h -> top of the next hour        .+1m -> first of next month
;;   .+1d -> next day                    .+1y -> Jan 1 next year
;;   .+1w -> start of next week (per `org-agenda-start-on-weekday')
;;
;; A time-of-day in the stamp is preserved (`.+1d 20:00' -> tomorrow
;; 20:00); the `h' unit snaps to the top of the hour.

(defun me--org-snap-time (unit n hour min)
  "Return the time at the start of UNIT, advanced by N units.
HOUR and MIN set the time-of-day (nil means midnight); they are
ignored for the \"h\" unit, which snaps to the top of the hour."
  (let* ((now (decode-time))
         (mn  (or min 0))
         (hr  (or hour 0))
         (day (nth 3 now)) (mon (nth 4 now)) (year (nth 5 now)))
    (pcase unit
      ("h" (setq mn 0 hr (+ (nth 2 now) n)))
      ("d" (setq day (+ day n)))
      ("w" (let* ((dow   (nth 6 now))                    ; 0=Sun .. 6=Sat
                  (start (or org-agenda-start-on-weekday 1))
                  (delta (mod (- dow start) 7)))
             (setq day (+ (- day delta) (* n 7)))))
      ("m" (setq day 1 mon (+ mon n)))
      ("y" (setq day 1 mon 1 year (+ year n))))
    ;; `encode-time' normalizes out-of-range day/month/hour for us.
    (encode-time (list 0 mn hr day mon year nil -1 nil))))

(defun me--org-snap-repeat ()
  "Snap SCHEDULED to the start of its repeater's period after a repeat.
Opt in with the property REPEAT_SNAP = t.  Added to
`org-todo-repeat-hook', which runs after Org has shifted the
timestamp."
  (when (org-entry-get nil "REPEAT_SNAP")
    (let ((bound (save-excursion
                   (org-back-to-heading t) (outline-next-heading) (point))))
      (save-excursion
        (org-back-to-heading t)
        (when (re-search-forward org-scheduled-time-regexp bound t)
          (let ((inner (match-string 1)))
            (when (string-match "\\([.+]+\\)\\([0-9]+\\)\\([hdwmy]\\)" inner)
              (let* ((cookie   (match-string 0 inner))
                     (n        (string-to-number (match-string 2 inner)))
                     (unit     (match-string 3 inner))
                     (has-time (string-match "\\([0-9][0-9]\\):\\([0-9][0-9]\\)"
                                             inner))
                     (hour     (and has-time
                                    (string-to-number (match-string 1 inner))))
                     (min      (and has-time
                                    (string-to-number (match-string 2 inner))))
                     (fmt      (if (or (equal unit "h") has-time)
                                   "%Y-%m-%d %a %H:%M" "%Y-%m-%d %a"))
                     (new      (concat (format-time-string
                                        fmt (me--org-snap-time unit n hour min))
                                       " " cookie)))
                (replace-match new t t nil 1)))))))))

(add-hook 'org-todo-repeat-hook #'me--org-snap-repeat)

(provide 'org-conf)
;;; org-conf.el ends here
